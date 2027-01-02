from __future__ import annotations

import gc
import html
import itertools
import logging
import math
from collections.abc import Callable
from typing import TYPE_CHECKING, override

import numpy as np
import pyqtgraph as pg
from PyQt6.QtCore import QEvent, QEventLoop, QObject, Qt, QTimer, pyqtSignal
from PyQt6.QtGui import QColor, QCursor, QMatrix4x4, QOffscreenSurface, QOpenGLContext, QVector3D
from PyQt6.QtWidgets import QApplication, QFileDialog, QGraphicsItem, QGridLayout, QToolTip, QVBoxLayout, QWidget

from airfoileditor.base.artist          import Artist, Text_Button
from airfoileditor.base.diagram         import Diagram, Diagram_Item
from airfoileditor.base.panels          import Container_Panel, Edit_Panel, MessageBox
from airfoileditor.base.widgets         import (Button, CheckBox, Field, FieldF, Icon, Label, SpaceR, ToolButton,
                                                button_style, size, style)
from airfoileditor.model.geometry       import GeometryException
from airfoileditor.ui.match_dialogs     import Match_Bezier_Dialog

from ..app_model import App_Model
from ..model.VLM_wing import VLM_Wing
from ..model.wing_exports import Exporter_STEP
from ..model.wing_solid import BEZIER_DEV_WARN, Solid_Message, Status
from ..model.wing_solid_geometry import Airfoil_Solid
from .pc2_artists import Planform_Artist, Solid_Messages_Artist, Solid_Quality_Artist
from .pc2_artists_3d import (
    GL,
    Artist_3d,
    FlowArrow_Artist_3d,
    VLM_Panels_Artist_3d,
    WingSections_Artist_3d,
    Wing_Mesh_Artist_3d,
    Wing_Name_Artist_3d,
    Wing_Outline_Artist_3d,
    Wing_Solid_Artist_3d,
    Wing_STL_Artist_3d,
    Wing_Surface_Artist_3d,
    gl,
)

if TYPE_CHECKING:
    from pyqtgraph.opengl import GLViewWidget
    from ..model.wing_3d import Wing_3d
    from ..model.wing_exports import Exporter_STL
    from ..model.wing import Wing
    from ..model.planform import Planform
    from ..model.wing_solid import Wing_Solid

logger = logging.getLogger(__name__)


FOV_NEAR_CLIP = 60                                      # fov [deg] having pyqtgraph's near clip of 0.1% distance


if gl is not None:

    class GL_View(gl.GLViewWidget):
        """
        GLViewWidget with a near clip plane growing for small fields of view.

        pyqtgraph puts the near clip at 0.1% of the camera distance. For a (near) orthographic
        view the camera is far away, so the depth resolution gets too coarse for a thin wing -
        the lower surface shines through the upper one. Depth resolution scales with the near clip.
        """

        @override
        def paintGL(self):
            """Paint without garbage collection - deleting another GL view takes the current OpenGL context away."""
            gc_enabled = gc.isenabled()
            gc.disable()
            try:
                super().paintGL()
            finally:
                if gc_enabled:
                    gc.enable()


        def projectionMatrix(self, region, viewport):
            x0, y0, w, h = viewport
            dist = self.opts['distance']
            fov  = self.opts['fov']

            near = dist * 0.001 * max(1.0, FOV_NEAR_CLIP / fov)    # 1° fov: 6% of distance - data is far away
            far  = dist * 1000.0

            r = near * math.tan(0.5 * math.radians(fov))
            t = r * h / w

            left   = r * ((region[0] - x0) * (2.0 / w) - 1)
            right  = r * ((region[0] + region[2] - x0) * (2.0 / w) - 1)
            bottom = t * ((region[1] - y0) * (2.0 / h) - 1)
            top    = t * ((region[1] + region[3] - y0) * (2.0 / h) - 1)

            tr = QMatrix4x4()
            tr.frustum(left, right, bottom, top, near, far)
            return tr



class Diagram_Item_3D(Diagram_Item):
    """
    Diagram_Item with a 3D view - placed in the grid of its Diagram like any 2D item.

    A GLViewWidget, child of the diagram's graphics view, covers the empty ViewBox of self.
    Self defines the view (camera, axis, grid) - its artists paint into it.
    """

    show_coords = False                                 # no 2D mouse coordinates in 3D

    elevation   = 25                                    # initial camera elevation in degrees
    azimuth     = -45                                   # initial camera azimuth in degrees
    fit_factor  = 1.1                                   # margin around the data in the view
    fov         = 60                                    # field of view in degrees - perspective
    fov_ortho   = 1                                     # field of view for (near) orthographic views
    initial_view : tuple[float, float, float] | None = None   # (elevation, azimuth, fov) of the first fit - None: as above
    grid_min_elevation = 3                              # hide grid below - it would be a line
    TIP_VIEW    = (10, 80, 30)                          # tip close-up: (elevation, azimuth, fov) - behind, above, outboard
    TIP_LENGTH  = 1.2                                   # tip close-up: span length shown in chord extents near the tip
    ROTATION_INTERVAL  = 16                             # auto rotation: ms between steps
    ROTATION_STEP      = 0.4                            # auto rotation: degrees per step

    ready       : bool | None = None                    # 3D via OpenGL is usable - None until check_ready was called
    ready_msg   : str = "3D availability not checked"   # reason if not ready
    GL_MIN_VERSION = (2, 1)                             # shaders of the 3D view need GLSL 1.20


    @classmethod
    def check_ready(cls) -> bool:
        """
        Check once if 3D via OpenGL is usable - needs a QApplication. The result is in
        'ready' and 'ready_msg'.
        """
        if cls.ready is None:
            cls.ready, cls.ready_msg = cls._probe_opengl()
            if not cls.ready:
                logger.warning(f"3D view not available: {cls.ready_msg}")
        return cls.ready


    @classmethod
    def _probe_opengl(cls) -> tuple[bool, str]:
        """Try to create and activate an OpenGL context - returns (ready, message)."""
        if gl is None:
            return False, "PyOpenGL or pyqtgraph.opengl is not installed."

        try:
            context = QOpenGLContext()
            if not context.create() or not context.isValid():
                return False, "No OpenGL context could be created - check the graphics driver."

            surface = QOffscreenSurface()
            surface.setFormat(context.format())
            surface.create()
            if not surface.isValid() or not context.makeCurrent(surface):
                return False, "The OpenGL context could not be activated - check the graphics driver."

            try:
                version = context.format().version()
                if not context.isOpenGLES() and tuple(version) < cls.GL_MIN_VERSION:
                    return False, (f"OpenGL {version[0]}.{version[1]} is too old - "
                                   f"at least {cls.GL_MIN_VERSION[0]}.{cls.GL_MIN_VERSION[1]} is needed.")
            finally:
                context.doneCurrent()

        except (RuntimeError, AttributeError, TypeError) as error:
            return False, f"OpenGL check failed: {error}"

        return True, ""


    def __init__(self, parent=None, dataObject=None, **kwargs):

        # GL view is needed by setup_artists and setup_axis in Diagram_Item.__init__
        viewport = parent._graph_widget.viewport() if parent is not None else None
        self.gl_view       = self._create_gl_view(viewport)
        self._axis_item    = None
        self._grid_item    = None
        self._view_buttons : list[Text_Button] = []
        self._gl_hovered   = False                      # mouse is over the GL view
        self._refit_args   = None                       # view args of the last automatic fit - None if user moved the camera
        self._fit_size     = None                       # GL view size of the last automatic fit
        self._initial_view_pending = self.initial_view is not None
        self._show_grid    = True
        self._show_axis    = True

        super().__init__(parent, dataObject, **kwargs)

        self.setContentsMargins(0, 70, 0, 30)           # title and two-line subtitle above and buttons below the GL view
        self.viewBox.setMouseEnabled(False, False)
        self.updateButtons()

        self.gl_view.installEventFilter(self)           # camera rotation and hover by mouse
        self.viewBox.geometryChanged.connect(self._sync_gl_view)
        self.geometryChanged.connect(self._sync_gl_view)

        self._rotation_timer = QTimer(self)             # auto rotation of the camera around the data
        self._rotation_timer.setInterval(self.ROTATION_INTERVAL)
        self._rotation_timer.timeout.connect(self._advance_rotation)


    @property
    def auto_rotate(self) -> bool:
        """Whether the camera orbits around the data."""
        return self._rotation_timer.isActive()


    def set_auto_rotate(self, value: bool) -> None:
        """Start or stop the auto rotation."""
        if value:
            self._rotation_timer.start()
        else:
            self._rotation_timer.stop()


    def _advance_rotation(self) -> None:
        if self.gl_view.isVisible():                    # nothing to do while hidden
            self.gl_view.orbit(self.ROTATION_STEP, 0)
            self._update_grid_visibility()


    @classmethod
    def _create_gl_view(cls, parent: QWidget | None) -> GLViewWidget:
        if not Diagram_Item_3D.check_ready():
            raise RuntimeError(f"The 3D view is not available: {Diagram_Item_3D.ready_msg}")

        return GL_View(parent=parent)


    # --- GL view placement ---------------------------------------------------


    def _sync_gl_view(self) -> None:
        """Place the GL view over the ViewBox of self - hide it if self is not shown."""
        scene = self.scene()
        views = scene.views() if scene is not None else []
        visible = self.isVisible() and bool(views)

        if visible:
            rect = views[0].mapFromScene(self.viewBox.sceneBoundingRect()).boundingRect()
            self.gl_view.setGeometry(rect)
        self.gl_view.setVisible(visible)

        if visible and self._refit_args is not None and self._fit_size != self._gl_size():
            self._refit()                               # fit was made for another size - e.g. while hidden


    def _refit(self) -> None:
        """Repeat the last automatic fit for a new size of the GL view."""
        self.setup_viewRange(*self._refit_args)


    def setVisible(self, visible: bool) -> None:
        super().setVisible(visible)
        self._sync_gl_view()


    def _gl_size(self) -> tuple[int, int]:
        """Current size of the GL view in pixels."""
        return (self.gl_view.width(), self.gl_view.height())


    def itemChange(self, change, value):
        # grid rebuild of Diagram removes and re-adds self to the scene - maybe without geometry change
        result = super().itemChange(change, value)
        if change == QGraphicsItem.GraphicsItemChange.ItemSceneHasChanged:
            self._sync_gl_view()
        return result


    def close(self) -> None:
        self.gl_view.setParent(None)
        self.gl_view.deleteLater()
        super().close()


    # --- artists and view ---------------------------------------------------

    @property
    def show_axis(self) -> bool:
        """Whether the GL axis is shown."""
        return self._show_axis

    @property
    def show_grid(self) -> bool:
        """Whether the GL grid is shown."""
        return self._show_grid  


    @property
    def data_bounds(self) -> np.ndarray | None:
        """Union of the data bounds of all shown artists - None if nothing is plotted."""
        artists : list[Artist_3d] = self._artists
        bounds = [artist.bounds for artist in artists
                  if artist.show and artist.bounds is not None]
        if not bounds:
            return None
        return np.array([np.min([b[0] for b in bounds], axis=0),
                         np.max([b[1] for b in bounds], axis=0)])


    def setup_axis(self) -> None:
        """Setup GL axis and grid - the 2D axes of the PlotItem are hidden."""

        self.hideAxis('left')
        self.hideAxis('bottom')

        if self.show_grid:
            self._grid_item = gl.GLGridItem()
            self._grid_item.setColor((255, 255, 255, 60))
            self.gl_view.addItem(self._grid_item)

        # no depth test and drawn before the data - no z-fighting with root chord and leading edge
        if self.show_axis:
            self._axis_item = gl.GLAxisItem(glOptions={GL.GL_DEPTH_TEST: False, GL.GL_BLEND: True,
                                                       'glBlendFunc': (GL.GL_SRC_ALPHA, GL.GL_ONE_MINUS_SRC_ALPHA)})
            self._axis_item.setDepthValue(-1)
            self.gl_view.addItem(self._axis_item)


    def setup_viewRange(self, elevation: float | None = None, azimuth: float | None = None,
                        fov: float | None = None) -> None:
        """Fit camera, axis and grid to the data bounds of the artists - can be overridden."""
        bounds = self.data_bounds
        if bounds is None:
            return

        if self._initial_view_pending and elevation is None and azimuth is None and fov is None:
            self._initial_view_pending = False
            elevation, azimuth, fov = self.initial_view

        fov    = self.fov if fov is None else fov
        elevation = self.elevation if elevation is None else elevation
        azimuth   = self.azimuth if azimuth is None else azimuth

        # keep the fit until the user moves the camera - refit if the GL view gets another size
        self._refit_args = (elevation, azimuth, fov)
        self._fit_size   = self._gl_size() if self.gl_view.isVisible() else None

        self._set_camera(bounds, elevation, azimuth, fov)
        self._fit_axis(bounds)
        self._update_grid_visibility()


    def tip_view(self) -> None:
        """
        Close-up of the wing tip from behind, above and slightly outboard - fits the camera to
        the plotted geometry of the outboard end (span y) - about TIP_LENGTH chord extents long.
        """
        bounds = self.data_bounds
        if bounds is None:
            return

        # chord extent near the tip - the span length shown scales with it

        y_tip      = float(bounds[1, 1])
        tip_bounds = self._bounds_outboard(y_tip - 0.05 * float(bounds[1, 1] - bounds[0, 1]))
        if tip_bounds is None:
            return
        extent_x   = float(tip_bounds[1, 0] - tip_bounds[0, 0])

        # tight bounds of the geometry within the shown span length - margin outboard

        tip_bounds = self._bounds_outboard(y_tip - extent_x * self.TIP_LENGTH)
        tip_bounds[1, 1] = y_tip + extent_x * self.TIP_LENGTH * 0.2

        self._refit_args = None                         # a close-up - keep it on resize
        self._set_camera(tip_bounds, *self.TIP_VIEW)
        self._update_grid_visibility()


    def _bounds_outboard(self, y_min: float) -> np.ndarray | None:
        """Union of the bounds of the plotted points of all shown artists with span y >= y_min."""
        artists : list[Artist_3d] = self._artists
        bounds = [artist.bounds_outboard(y_min) for artist in artists if artist.show]
        bounds = [b for b in bounds if b is not None]
        if not bounds:
            return None
        return np.array([np.min([b[0] for b in bounds], axis=0),
                         np.max([b[1] for b in bounds], axis=0)])


    def _set_camera(self, bounds: np.ndarray, elevation: float, azimuth: float, fov: float) -> None:
        """Camera looking at the center of bounds - at a distance showing them completely."""
        center = (bounds[0] + bounds[1]) / 2.0

        self.gl_view.opts["fov"] = fov
        self.gl_view.setCameraPosition(pos=QVector3D(*(float(c) for c in center)),
                                       distance=self._fit_distance(bounds, elevation, azimuth, fov),
                                       elevation=elevation,
                                       azimuth=azimuth)


    def _fit_distance(self, bounds: np.ndarray, elevation: float, azimuth: float, fov: float) -> float:
        """Camera distance showing the data bounds completely - depends on the aspect of the GL view."""
        el, az  = math.radians(elevation), math.radians(azimuth)
        to_cam  = np.array([math.cos(el) * math.cos(az), math.cos(el) * math.sin(az), math.sin(el)])
        right   = np.array([-math.sin(az), math.cos(az), 0.0])
        up      = np.cross(to_cam, right)

        half    = (bounds[1] - bounds[0]) / 2.0
        corners = np.array(list(itertools.product((-1.0, 1.0), repeat=3))) * half

        # pyqtgraph: fov is the horizontal angle, the vertical one follows the aspect
        width, height = self.gl_view.width(), self.gl_view.height()
        aspect = height / width if width > 0 and height > 0 else 0.75
        tan_h  = math.tan(math.radians(fov) / 2)
        tan_v  = tan_h * aspect

        depth  = corners @ to_cam                       # towards the camera
        needed = np.maximum(np.abs(corners @ right) / tan_h, np.abs(corners @ up) / tan_v)
        return max(float(np.max(depth + needed * self.fit_factor)), 1e-3)


    def fit_view(self) -> None:
        """Fit camera to the data keeping the current viewing angle and projection."""
        self.setup_viewRange(elevation=self.gl_view.opts["elevation"],
                             azimuth=self.gl_view.opts["azimuth"],
                             fov=self.gl_view.opts["fov"])


    def _update_grid_visibility(self) -> None:
        """Hide grid when the camera looks at it edge-on."""
        if self._grid_item is not None:
            edge_on = abs(self.gl_view.opts["elevation"]) < self.grid_min_elevation
            self._grid_item.setVisible(not edge_on)


    def _fit_axis(self, bounds: np.ndarray) -> None:
        """Scale grid and axis to the data bounds."""
        extent_xy = max(float(np.max(bounds[1, :2] - bounds[0, :2])), 1e-3)
        z_below   = min(float(bounds[0, 2]), 0.0) - extent_xy * 0.01         # below data - avoid z-fighting

        if self._grid_item is not None:
            spacing = 10 ** math.floor(math.log10(extent_xy / 5))
            size    = math.ceil(extent_xy * 1.2 / spacing) * spacing
            center  = (bounds[0] + bounds[1]) / 2.0

            self._grid_item.setSpacing(spacing, spacing, spacing)
            self._grid_item.setSize(size, size, 0)
            self._grid_item.resetTransform()
            self._grid_item.translate(float(center[0]), float(center[1]), z_below)

        if self._axis_item is not None:
            length = extent_xy * 0.25
            self._axis_item.setSize(length, length, length)


    # --- view buttons ---------------------------------------------------


    def _setup_buttons(self) -> None:
        """View buttons in the lower left corner - replace Fit and Reset of Diagram_Item."""

        # azimuth 0: span to the right, leading edge up (top) - like the 2D view
        buttons = [("Fit",   "Fit view to show all data",              self.fit_view),
                   ("Iso",   "Reset to initial view",                  self.setup_viewRange),
                   ("Top",   "View from top",                          lambda: self.setup_viewRange(elevation=90, azimuth=0, fov=self.fov_ortho)),
                   ("Back",  "View from behind in flight direction",   lambda: self.setup_viewRange(elevation=0,  azimuth=0, fov=self.fov_ortho)),
                   ("Tip",   "Close-up of the wing tip from behind",   self.tip_view)]

        x = 5
        for text, tip, slot in buttons:
            button = Text_Button(text, parent=self, color=QColor(Artist.COLOR_LEGEND), size=f"{Artist.SIZE_NORMAL}pt",
                                 itemPos=(0, 0), parentPos=(0, 1), offset=(x, -20), frame_pad=-2)
            button.setToolTip(tip)
            button.clicked.connect(lambda _pos, slot=slot: slot())         # bind slot now, drop position
            button.hide()
            self._view_buttons.append(button)
            x += int(button.boundingRect().width()) + 5


    def updateButtons(self) -> None:
        super().updateButtons()                         # hides pyqtgraph's auto range button 'A'

        # PlotItem gets no hover events over the GL view - its enter/leave count as hover too
        hovered = self.mouseHovering or self._gl_hovered
        for button in self._view_buttons:
            button.setVisible(hovered)


    def eventFilter(self, obj: QObject, event: QEvent) -> bool:
        if obj is self.gl_view:
            event_type = event.type()
            if event_type in (QEvent.Type.Enter, QEvent.Type.Leave):
                self._gl_hovered = event_type == QEvent.Type.Enter
                self.updateButtons()
            elif event_type in (QEvent.Type.MouseButtonPress, QEvent.Type.Wheel):
                self._refit_args = None                 # user moves the camera - keep it on resize
            elif event_type in (QEvent.Type.MouseMove, QEvent.Type.MouseButtonRelease):
                # filter runs before the camera update - release catches the final angle
                self._update_grid_visibility()
        return super().eventFilter(obj, event)



class Item_VLM_panels_3d(Diagram_Item_3D):
    """3D item showing the VLM panel mesh of the current wing."""

    name = "Paneling 3D"


    def __init__(self, *args, **kwargs):
        super().__init__(*args, **kwargs)

        # new wing is handled by Diagram_Abstract - refresh incl. view range
        self.app_model.sig_planform_changed.connect  (self.refresh)
        self.app_model.sig_paneling_changed.connect  (self.refresh)
        self.app_model.sig_vlm_changed.connect       (self.refresh)
        self.app_model.sig_new_polars.connect        (self.refresh)


    @property
    def app_model(self) -> App_Model:
        return self._dataObject


    @property
    def vlm_wing(self) -> VLM_Wing | None:
        wing = self.app_model.wing
        return wing.vlm_wing if wing is not None else None


    @property
    def root_chord(self) -> float | None:
        """Root chord [m] of the current wing."""
        wing = self.app_model.wing
        return wing.chord_root / 1000.0 if wing is not None else None


    def plot_title(self, **kwargs) -> None:
        wing = self.app_model.wing
        subtitle = f"{wing.vlm_wing.n_panels} panels - {wing.planform_mesh.strategy_name}"

        features = []
        if wing.is_twisted:
            features.append("twisted")
        if wing.is_dihedral:
            features.append("dihedral")
        if features:
            subtitle += "<br>" + ", ".join(features)
        super().plot_title(subtitle=subtitle, **kwargs)


    def setup_artists(self) -> None:
        self._add_artist(VLM_Panels_Artist_3d(self, lambda: self.vlm_wing,
                                              opPoint_fn=lambda: self.app_model.cur_vlm_opPoint))
        self._add_artist(WingSections_Artist_3d(self, lambda: self.vlm_wing))
        self._add_artist(FlowArrow_Artist_3d(self, lambda: self.root_chord,
                                             opPoint_fn=lambda: self.app_model.cur_vlm_opPoint))


    @property
    def section_panel(self) -> Edit_Panel:
        """Section panel within view panel - switch self on/off."""
        if self._section_panel is None:
            self._section_panel = Edit_Panel(title=self.name, auto_height=True,
                                             switchable  = True,
                                             switched_on = lambda: self.show,
                                             on_switched = lambda aBool: self.set_show(aBool))
        return self._section_panel



class Item_Wing_3d(Diagram_Item_3D):
    """3D item showing the surface of the current wing."""

    name = "Wing 3D"
    initial_view = (90, 0, Diagram_Item_3D.fov_ortho)   # starts with the Top view - Iso button resets to default


    def __init__(self, *args, **kwargs):
        """Create the 3D wing item and connect it to geometry-change signals."""

        self._surface_artist = None
        self._mesh_artist    = None
        self._outline_artist = None
        self._name_artist    = None
        self._show_mirrored  = True                     # like 2D Item_Wing.show_full_wing

        super().__init__(*args, **kwargs)

        # wing_3d is reset in notify_paneling_changed (planform and wing section changes end there)
        # and in handle_airfoil_change - refreshing on earlier signals would replot the old mesh
        self.app_model.sig_paneling_changed.connect(self.refresh)
        self.app_model.sig_airfoil_changed.connect(self.refresh)
        self.app_model.sig_wing_meta_changed.connect(self._on_wing_meta_changed)


    def _on_wing_meta_changed(self) -> None:
        if self._name_artist is not None:
            self._name_artist.refresh()
        self.plot_title ()


    @override
    @property
    def show_axis(self) -> bool:
        return False


    @property
    def app_model(self) -> App_Model:
        return self._dataObject


    def _settings(self) -> dict:
        """No settings - show is controlled by Diagram_Wing (2D or 3D)."""
        return {}


    def _set_settings(self, aDict: dict) -> None:
        """Ignore a saved show state - show is controlled by Diagram_Wing (2D or 3D)."""
        pass


    @property
    def wing_3d(self) -> Wing_3d | None:
        """Return the current wing's 3D model, creating it lazily."""
        wing = self.app_model.wing
        return wing.wing_3d if wing is not None else None


    @property
    def root_chord(self) -> float | None:
        """Root chord [m] of the current wing."""
        wing = self.app_model.wing
        return wing.chord_root / 1000.0 if wing is not None else None


    def plot_title(self, **kwargs) -> None:
        """Wing name as title, description and 'Created with PC2' as subtitle."""

        wing        = self.app_model.wing
        title       = f'<span style="font-size: 18pt; color: whitesmoke">{wing.name}</span>'
        description = wing.description.replace("\n", "<br/>")       # label needs <br>
        powered     = "<span style='font-size: 8pt; color: #606060'>Created with PC2</span>"
        description = f"{description}{'<br/>' if description else ''}{powered}"

        super().plot_title(title=title, subtitle=description, **kwargs)


    def setup_artists(self) -> None:
        """Create the flow arrow, surface, mesh, outline and name artists."""
        options = dict(show_mirrored=self._show_mirrored,
                       fuselage_width_fn=lambda: self.app_model.wing.fuselage_width)
        self._surface_artist = Wing_Surface_Artist_3d(self, lambda: self.wing_3d, **options)
        self._mesh_artist    = Wing_Mesh_Artist_3d   (self, lambda: self.wing_3d, show=False, **options)
        self._outline_artist = Wing_Outline_Artist_3d(self, lambda: self.wing_3d, show=False, **options)
        arrow_artist         = FlowArrow_Artist_3d   (self, lambda: self.root_chord)
        self._name_artist    = Wing_Name_Artist_3d   (self, lambda: self.wing_3d, **options,
                                                      name_fn=lambda: self.app_model.wing.name)

        self._add_artist(arrow_artist)
        self._add_artist(self._surface_artist)
        self._add_artist(self._mesh_artist)
        self._add_artist(self._outline_artist)
        self._add_artist(self._name_artist)


    @property
    def show_mirrored(self) -> bool:
        """Whether both wing halves are shown."""
        return self._show_mirrored


    def set_show_mirrored(self, value: bool) -> None:
        """Show both wing halves or only the right one."""
        self._show_mirrored = bool(value)
        for artist in (self._surface_artist, self._mesh_artist, self._outline_artist, self._name_artist):
            artist.set_show_mirrored(self._show_mirrored)
        if self.isVisible_effective():
            self.setup_viewRange()                      # fit view to new extent - else done when shown


    @property
    def show_surface(self) -> bool:
        """Whether the wing surface is shown."""
        return self._surface_artist.show if self._surface_artist else True


    @property
    def show_mesh(self) -> bool:
        """Whether the structured mesh overlay is shown."""
        return self._mesh_artist.show if self._mesh_artist else False


    @property
    def show_outline(self) -> bool:
        """Whether the wing outlines are shown."""
        return self._outline_artist.show if self._outline_artist else True


    @property
    def show_name(self) -> bool:
        """Whether the wing name is printed on the surface."""
        return self._name_artist.show if self._name_artist else True


    def set_show_name(self, value: bool) -> None:
        """Set visibility of the wing name decal."""
        if self._name_artist is not None:
            self._name_artist.set_show(value)


    def set_show_surface(self, value: bool) -> None:
        """Set visibility of the wing surface."""
        if self._surface_artist is not None:
            self._surface_artist.set_show(value)


    def set_show_mesh(self, value: bool) -> None:
        """Set visibility of the structured mesh overlay."""
        if self._mesh_artist is not None:
            self._mesh_artist.set_show(value)


    def set_show_outline(self, value: bool) -> None:
        """Set visibility of the wing outlines."""
        if self._outline_artist is not None:
            self._outline_artist.set_show(value)



class Item_Making_Of_Wing_3d(Diagram_Item_3D):
    """Final step of the Making Of overview - the rotating 3D half wing."""

    name        = "Making Of 3D"
    title       = "5. Final Wing"
    subtitle    = "Airfoils, twist and dihedral make the 3D wing.<br>" + \
                  "Enjoy your new wing!"

    ROTATION_DURATION = 5760                            # ms of auto rotation while visible
    ROTATION_STEP     = 1.0                             # auto rotation: degrees per step


    def __init__(self, *args, **kwargs):
        self._rotated_ms = 0
        super().__init__(*args, **kwargs)

        self.setContentsMargins(20, 100, 20, 30)        # room for title and subtitle above and the view buttons below

        # like Item_Wing_3d - wing_3d is reset in notify_paneling_changed and handle_airfoil_change
        self.app_model.sig_paneling_changed.connect(self.refresh)
        self.app_model.sig_airfoil_changed.connect(self.refresh)
        self.app_model.sig_wing_meta_changed.connect(self._on_wing_meta_changed)

        self.set_auto_rotate(True)


    def _on_wing_meta_changed(self) -> None:

        name_artist : Wing_Name_Artist_3d | None = self._get_artist (Wing_Name_Artist_3d) [0]
        if name_artist is not None:
            name_artist.refresh()


    @property
    def app_model(self) -> App_Model:
        return self._dataObject


    @override
    @property
    def show_axis(self) -> bool:
        return True


    @property
    def wing_3d(self) -> Wing_3d | None:
        wing = self.app_model.wing
        return wing.wing_3d if wing is not None else None


    def _advance_rotation(self) -> None:
        if self.gl_view.isVisible():
            self._rotated_ms += self.ROTATION_INTERVAL
            if self._rotated_ms > self.ROTATION_DURATION:
                self.set_auto_rotate(False)
                return
        super()._advance_rotation()


    def _settings(self) -> dict:
        return {}


    def _set_settings(self, aDict: dict) -> None:
        pass


    def _on_help_message(self, aArtist, aMessage, anchor=None) -> None:
        """No user help messages - like the other Making Of items."""
        pass


    def setup_artists(self) -> None:
        self._add_artist(Wing_Surface_Artist_3d(self, lambda: self.wing_3d))
        self._add_artist(Wing_Name_Artist_3d(self, lambda: self.wing_3d,
                                               name_fn=lambda: self.app_model.wing.name))



class Item_Wing_STL_3d(Diagram_Item_3D):
    """3D item previewing the surface an Exporter_STL will write - data object is the exporter."""

    name = "STL 3D"


    def __init__(self, *args, **kwargs):

        self._stl_artist : Wing_STL_Artist_3d | None = None
        self._close_up    = False                       # fit to the root region
        self._in_close_up = False                       # the last fit was a close-up
        self._first_fit   = True                        # the first fit is a close-up
        super().__init__(*args, **kwargs)

        self.setContentsMargins(0, 50, 0, 20)           # title and subtitle above and buttons below the GL view


    @property
    def exporter(self) -> Exporter_STL:
        return self._dataObject


    @override
    @property
    def data_bounds(self) -> np.ndarray | None:
        """The root region for the first view - so the triangles are visible. Fit shows everything."""
        if self._close_up and self._stl_artist.root_bounds is not None:
            return self._stl_artist.root_bounds
        return super().data_bounds


    @override
    def setup_viewRange(self, elevation=None, azimuth=None, fov=None) -> None:
        self._close_up = self._first_fit and elevation is None and azimuth is None and fov is None
        super().setup_viewRange(elevation, azimuth, fov)
        if self._close_up and self.data_bounds is not None:
            self._first_fit = False
        self._in_close_up = self._close_up
        self._close_up    = False


    def refit_close_up(self) -> None:
        """Fit the root region again keeping the viewing angle - after the data changed its scale."""
        opts = self.gl_view.opts
        self._close_up = True
        super().setup_viewRange(opts["elevation"], opts["azimuth"], opts["fov"])
        self._in_close_up = True
        self._close_up    = False


    @override
    def _refit(self) -> None:
        """New size of the GL view - stay in the close-up."""
        if self._in_close_up:
            self.refit_close_up()
        else:
            super()._refit()


    def _settings(self) -> dict:
        return {}


    def _set_settings(self, aDict: dict) -> None:
        pass


    def setup_artists(self) -> None:
        self._stl_artist = Wing_STL_Artist_3d(self, lambda: self.exporter)
        self._add_artist(self._stl_artist)


    def plot_title(self, **kwargs) -> None:
        """Title with the dimensions of the exported body in the export unit."""

        subtitle = None
        bounds   = self._stl_artist.bounds if self._stl_artist else None
        if bounds is not None:
            unit = self.exporter.unit
            dec  = {"m": 2, "mm": 0, "inch": 1}.get(unit, 1)
            x, y, z = bounds[1] - bounds[0]
            subtitle = (f"Span {y:.{dec}f} x Depth {x:.{dec}f} x Height {z:.{dec}f} {unit}"
                        f" - {self._stl_artist.n_faces} triangles")

        title = '<span style="font-size: 12pt; color: whitesmoke">STL Preview</span>'
        super().plot_title(title=title, subtitle=subtitle, offset=(0,0), **kwargs)



class Item_Wing_Solid_3d(Diagram_Item_3D):
    """
    3D item showing the smooth solid of a Wing_Solid once it is built - data object is a
    callable returning the current Wing_Solid. Empty until the solid is generated.
    Shows the right half or the full wing with fuselage gap - as it will be exported.
    """

    name = "Solid Wing"


    def __init__(self, *args, exporter_fn: Callable[[], Exporter_STEP], **kwargs):
        """
        Args:
            exporter_fn: returns the Exporter_STEP with the settings of the full wing
        """
        self._exporter_fn  = exporter_fn
        self._fitted       = (None, None)               # solid the camera was fitted to and if it was the full wing
        self._shown_halves = None                       # settings of the full wing currently shown
        super().__init__(*args, **kwargs)

        self.setContentsMargins(20, 50, 20, 20)           # title and subtitle above and buttons below the GL view


    @property
    def wing_solid(self) -> Wing_Solid:
        return self._dataObject() if callable(self._dataObject) else self._dataObject


    @property
    def built_solid(self) -> Wing_Solid | None:
        """The Wing_Solid if it is built - else None."""
        solid = self.wing_solid
        return solid if solid is not None and solid.is_built else None


    def _settings(self) -> dict:
        return {}


    def _set_settings(self, aDict: dict) -> None:
        pass


    def setup_artists(self) -> None:
        self._solid_artist = Wing_Solid_Artist_3d(self, lambda: self.built_solid, exporter_fn=self._exporter_fn)
        self._add_artist(self._solid_artist)


    @property
    def show_zebra(self) -> bool:
        """Show zebra stripes on the solid to check its smoothness."""
        return self._solid_artist.show_zebra


    def set_show_zebra(self, value: bool) -> None:
        """Switch the zebra stripes on or off."""
        self._solid_artist.set_show_zebra(value)


    @property
    def _halves(self) -> tuple[bool, float]:
        """Settings of the full wing: both halves, fuselage width [mm]."""
        exporter = self._exporter_fn()
        return exporter.full_wing, exporter.fuselage_width


    def refresh_halves(self) -> None:
        """Refresh if the settings of the full wing changed."""
        if self._halves != self._shown_halves:
            self.refresh()


    @override
    def refresh_artists(self) -> None:
        """Refresh artists with the current settings of the full wing."""
        super().refresh_artists()
        self._shown_halves = self._halves


    @override
    def setup_viewRange(self, *args, **kwargs) -> None:
        """Fit the camera - and remember what it was fitted to."""
        super().setup_viewRange(*args, **kwargs)
        if self.data_bounds is not None:
            self._fitted = (self.built_solid, self._halves[0])


    @override
    def refresh(self) -> None:
        """Refresh - fit the camera to a newly built solid or if switched between half and full wing."""
        super().refresh()

        solid = self.built_solid
        if solid is None or self.data_bounds is None:
            return

        fitted_solid, fitted_full = self._fitted
        if solid is not fitted_solid:
            self.setup_viewRange()
        elif self._halves[0] != fitted_full:
            self.fit_view()                             # keep the viewing angle of the user


    def plot_title(self, **kwargs) -> None:
        """Title with the dimensions and the volume of the solid."""

        solid = self.built_solid
        if solid is not None and self.data_bounds is not None:
            x, y, z  = self.data_bounds[1] - self.data_bounds[0]
            is_full  = self._halves[0]
            volume   = solid.volume * (2 if is_full else 1) / 1000
            subtitle = f"{'Full' if is_full else 'Half'} wing {y:.0f} x {x:.0f} x {z:.1f} mm - volume {volume:.1f} cm³"
        else:
            subtitle = "Not generated yet"

        super().plot_title(title=self.name, subtitle=subtitle, offset=(50,0), **kwargs)




#-------------------------------------------------------------------------------
# Diagram STEP - build the solid of the wing and export it as STEP file 
#-------------------------------------------------------------------------------


class Item_Planform_Check (Diagram_Item):
    """ The planform with the messages of the solid at their location - green if everything is fine """

    name         = "Pre-Check"
    title        = "Pre-Check"
    subtitle     = None

    min_height   = 150 
    show_coords  = False

    def __init__(self, *args, solid_fn = None, **kwargs):
        self._solid_fn = solid_fn
        super().__init__(*args, **kwargs)


    @property
    def wing (self) -> Wing:
        return self._dataObject() if callable (self._dataObject) else self._dataObject


    @property
    def planform (self) -> Planform:
        return self.wing.planform


    @override
    def setup_artists (self):
        """ create and setup the artists of self"""
        self._add_artist (Planform_Artist       (self, lambda: self.planform, show_mouse_helper=False))
        self._add_artist (Solid_Messages_Artist (self, lambda: self.planform, solid_fn=self._solid_fn))


    @override
    def setup_viewRange (self):
        """ 
        define view range of this plotItem - like Item_Planform. But auto range stays on until the user zooms, 
        so the labels remain visible when the messages or the size of self change 
        """
        self.viewBox.setDefaultPadding (0.05)
        self.viewBox.enableAutoRange ()
        self.viewBox.setAspectLocked()
        self.viewBox.invertY(True)
        self.showGrid(x=True, y=True)



class Item_Solid_Deviation (Diagram_Item):
    """ 
    Deviation of the built solid from PC2's strak along the span
    This item is a child of the 3D solid - shown on request (like Item_VLM_Polar_Delta) 
    """

    name         = "Deviation"
    title        = "Deviation from design - positive is outwards"
    subtitle     = None

    min_height   = 150 
    show_coords  = True

    def __init__(self, *args, solid_fn = None, **kwargs):
        self._solid_fn     = solid_fn
        self._solid_fitted = None                                   # solid the view range was set for
        super().__init__(*args, **kwargs)

        self.setContentsMargins(0, 30, 10, 0)           # title and subtitle above and buttons below the GL view


    @property
    def solid (self) -> Wing_Solid:
        return self._solid_fn()


    @override
    def plot_title(self, **kwargs):
        """ small title as self is a child item """
        super().plot_title (title_size=Artist.SIZE_NORMAL, **kwargs)


    @override
    def setup_artists (self):
        """ create and setup the artists of self"""
        self._add_artist (Solid_Quality_Artist (self, lambda: self._dataObject().planform, solid_fn=self._solid_fn, 
                                                show_legend=True))


    @override
    def setup_viewRange (self):
        """ whole span - y range at least the range being fine """

        solid = self.solid
        self.viewBox.setXRange (0, solid.span, padding=0.05)
        if solid.quality is not None:
            y_limit = Solid_Quality_Artist.y_limit (solid)
            self.viewBox.setYRange (-y_limit, y_limit, padding=0.02)
            self._solid_fitted = solid
        self.showGrid (x=True, y=True)


    @override
    def setup_axis (self):
        """ setup axis of of this plotItem"""
        y_axis : pg.AxisItem = self.getAxis ("left")
        y_axis.enableAutoSIPrefix (False)                           # always mm - also for small values
        y_axis.setLabel (units="mm")
        y_axis.setWidth (55)


    @override
    def refresh (self):
        """ refresh - new view range for a newly built solid """
        super().refresh ()
        if self.solid.quality is not None and self.solid is not self._solid_fitted and self.isVisible_effective ():
            self.setup_viewRange ()



class Diagram_Step (Diagram):
    """ 
    Diagram to build the smooth closed solid of the wing and to export it as STEP file (mold making) - design §8.4

        - view panel: the panels Pre-Check, Solid Wing, Quality and Export 
        - items:      the planform with the check results, the 3D solid - if OpenGL is available - and as its
                      child the deviation from the design

    The Pre-Check runs when self is shown and again after a parameter of the solid changed, 
    Generate builds the solid. 
    The data object is the wing or a callable returning it.
    """

    name = "STEP"

    sig_state_changed = pyqtSignal()                            # the build state changed - e.g. now exportable

    VIEW_PANEL_WIDTH = 300
    HELP_WIDTH       = 235                                      # width of the help text in a panel

    MATCH_LIMIT_MAX  = 0.001                                    # max deviation of a Bezier airfoil being saved automatically

    INTRO            = ("Creates a high fidelity solid of your wing for CAD and molds. "
                        "It needs Bezier based airfoils, as only these are smooth and exact. "
                        "<a href='more'>More...</a>")
    INTRO_MORE       = ("The solid is the outer shape of the wing - one smooth body from root to tip, as designed in PC2.\n"
                        "Spars, servo bays or mold halves are added in your CAD program.\n\n"
                        "Not suited are wings with distinct corners in the outline or a dihedral changing along the span.\n"
                        "If airfoils are not Bezier based, the Pre-Check helps to create them - the original airfoils are kept.\n\n"
                        "If curvature or zebra stripes look rough in your CAD program, choose a finer display there\n"
                        "(e.g. Fusion: 'High Quality') - the exported surface itself is always smooth.")


    def __init__(self, *args, **kwargs):

        # attributes needed in create_diagram_items and create_view_panel of super

        self._item_planform    : Item_Planform_Check | None = None
        self._item_solid       : Item_Wing_Solid_3d | None  = None     # None if no OpenGL
        self._item_deviation   : Item_Solid_Deviation | None = None
        self._panel_pre_check  : Edit_Panel | None = None
        self._panel_generate   : Edit_Panel | None = None
        self._panel_quality    : Edit_Panel | None = None
        self._panel_export     : Edit_Panel | None = None

        self._show_quality     = False                              # Quality is switched on ...
        self._show_deviation   = False                              # ... and its views requested by the user
        self._show_zebra       = False

        self._was_shown        = False                              # self was already shown
        self._is_running       = False                              # the solid is being built
        self._pre_check_queued = False                              # Pre-Check is waiting for its timer
        self._step_filename    = ""
        self._solid_shown      : Wing_Solid | None = None           # solid self shows - to detect a new one

        super().__init__(*args, **kwargs)

        self.graph_layout.setContentsMargins (5,5,5,5)   
        self._solid_shown = self.solid


    @property
    def wing (self) -> Wing:
        return self.dataObject()

    @property
    def exporter_step (self) -> Exporter_STEP:
        """ the model step exporter"""
        return self.wing.exporter_step

    @property
    def solid (self) -> Wing_Solid:
        """ the Wing_Solid for the current parameters - a new one after a parameter of the solid changed """
        return self.exporter_step.wing_solid

    @property
    def is_running (self) -> bool:
        """ True while the solid is being built """
        return self._is_running

    @property
    def is_exportable (self) -> bool:
        """ True if the solid is built and good enough to be exported """
        return self.solid.is_exportable and not self.is_running


    # ----- items and panels -------------------------------------------------


    @override
    def create_diagram_items (self):
        """ create the planform, the solid - if 3D is available - and the deviation as child item """

        self._item_planform = Item_Planform_Check (self, lambda: self.wing, solid_fn=lambda: self.solid)
        self._add_item (self._item_planform, 0, 0, rowStretch=4)

        if Diagram_Item_3D.check_ready():
            try:
                self._item_solid = Item_Wing_Solid_3d (self, lambda: self.solid, exporter_fn=lambda: self.exporter_step, show=False)
                self._add_item (self._item_solid, 1, 0, rowStretch=4)
            except RuntimeError as error:
                logger.warning (f"Solid preview unavailable: {error}")

        self._item_deviation = Item_Solid_Deviation (self, lambda: self.wing, solid_fn=lambda: self.solid, show=False)
        self._add_item (self._item_deviation, 2, 0, rowStretch=2)


    # ----- quality views - shown on request --------------------------------


    @property
    def show_quality (self) -> bool:
        """ Quality is switched on """
        return self._show_quality

    def set_show_quality (self, aBool : bool):
        """ switch Quality on/off - with the views requested """
        self._show_quality = aBool is True
        self._update_quality_views ()


    @property
    def show_deviation (self) -> bool:
        """ show the diagram with the deviation from the design """
        return self._show_deviation

    def set_show_deviation (self, aBool : bool):
        """ show the deviation diagram - also for the next solids """
        self._show_deviation = aBool is True
        self._update_quality_views ()


    @property
    def show_zebra (self) -> bool:
        """ show zebra stripes on the 3D solid """
        return self._show_zebra

    def set_show_zebra (self, aBool : bool):
        """ show zebra stripes - also for the next solids """
        self._show_zebra = aBool is True
        self._update_quality_views ()
        if self._show_zebra and not self._item_solid.show:
            self.panel_generate.set_switched_on (True)


    def _update_quality_views (self):
        """ show the views requested - the deviation only if there is a solid """

        show = self._show_quality and self._show_deviation and self.solid.quality is not None
        if show != self._item_deviation.show:
            self._item_deviation.set_show (show)
        if self._item_solid is not None:
            self._item_solid.set_show_zebra (self._show_quality and self._show_zebra)


    @override
    def create_view_panel (self):
        """ creates the view panel with the panels of the build - export at bottom """

        l = QVBoxLayout()
        l.setContentsMargins (0, 0, 0, 0) 

        # introduction for users who don't export a wing that often

        intro = Label (l, get=self.INTRO, style=style.COMMENT, wordWrap=True, height=60)
        intro.setContentsMargins (10, 5, 10, 0)
        intro.linkActivated.connect (self._show_intro_more)

        panels = [self.panel_pre_check, self.panel_generate, self.panel_quality]
        for panel in panels:
            l.addWidget (panel, stretch=0)

        l.addStretch (1)
        l.addWidget (self.panel_export, stretch=0)

        self._viewPanel = Container_Panel (layout=l, width=self.VIEW_PANEL_WIDTH)

        self._viewPanel.set_background_color (darker_factor=100)

        # no app model - self handles the changes of its widgets 

        for panel in panels + [self.panel_export]:
            for w in panel.widgets:
                w.sig_changed.connect (self._on_widget_changed)


    def _show_intro_more (self, *_):
        """ show more about the scope of the export as tooltip - until the user clicks or leaves """
        QToolTip.showText (QCursor.pos(), self.INTRO_MORE, msecShowTime=60000)


    @property
    def panel_pre_check (self) -> Edit_Panel:
        """ panel with the result of the Pre-Check - switches the planform item """

        if self._panel_pre_check is None:

            result = self._create_result_widget (text     = self._pre_check_text,
                                                 show     = lambda: self.solid.is_pre_checked,
                                                 messages = lambda: self.solid.pre_check_messages)
            Button (result.layout (),2,1, text="Create Bezier airfoils", width=150, set=self.create_bezier_airfoils,
                    button_style=button_style.PRIMARY,
                    hide=lambda: not self.solid.airfoils_to_match,
                    toolTip="Match the airfoils which are not Bezier based with Bezier curves.\n"
                            "A new airfoil with the suffix '_bezier' is saved beside the original airfoil,\n"
                            "which is still used for everything but the solid.")
            l = QGridLayout()
            l.addWidget (result, 1, 0)

            self._panel_pre_check = Edit_Panel (title="Pre-Check", layout=l, auto_height=True,
                                                switchable=True, 
                                                switched_on=lambda: self._item_planform.show,
                                                on_switched=self._item_planform.set_show)
        return self._panel_pre_check


    @property
    def panel_generate (self) -> Edit_Panel:
        """ 
        panel with the settings of the solid, the Generate button and the result. 
        Switches the 3D solid item 
        """

        if self._panel_generate is None:

            l = QGridLayout()
            r = 0
            FieldF (l,r,0, lab="TE thickness", width=70, unit="mm", step=0.1, dec=1, lim=Exporter_STEP.TE_GAP_RANGE,
                    obj=lambda: self.exporter_step, prop=Exporter_STEP.te_gap,
                    toolTip="Absolute thickness of the trailing edge - constant up to the tip.\n"
                            "Typical for molds: 0.5 mm")
            r += 1
            FieldF (l,r,0, lab="TE blend", width=70, step=1, dec=0, unit="%",lim=(10,100),
                    obj=lambda: self.exporter_step, prop=Exporter_STEP.x_blend, 
                    toolTip="Chordwise range (x/c) running from TE over which the TE gap is blended into the airfoil.")
            r += 1
            CheckBox (l,r,0, colSpan=2, text="No dihedral at root section",
                      obj=lambda: self.exporter_step, prop=Exporter_STEP.flat,
                      hide=lambda: not self.wing.is_dihedral,
                      toolTip="Rotate the half wing back by its dihedral into the x-y plane (mold making).")
            r += 1
            CheckBox (l,r,0, colSpan=2, text="Smooth strak along span",
                      obj=lambda: self.exporter_step, prop=Exporter_STEP.smooth_strak, 
                      toolTip="Round the kinks of PC2's linear strak at the wing sections.\n"
                              "The section airfoils stay exact - the airfoils in between deviate\n"
                              "slightly from PC2's strak (see Quality).")
            l.setColumnMinimumWidth (0, 80)
            l.setColumnStretch (2, 1)

            r += 1
            SpaceR (l, r, height=10, stretch=0)
            r += 1
            Button (l,r,0, text="Generate", width=100, set=self.run_generate, 
                    button_style=lambda: button_style.SECONDARY if self.solid.is_built else button_style.PRIMARY,
                    disable=lambda: not self.solid.is_pre_check_ok or self.solid.is_built or self.is_running,
                    toolTip="Build the solid - span stations, span fit and B-rep - and assess its quality")
            r += 1

            l.addWidget (self._create_result_widget (text     = self._generate_text,
                                                     show     = lambda: bool (self._generate_text()),
                                                     messages = lambda: self.solid.build_messages), r, 0, 1, -1)

            item = self._item_solid
            if item is not None:
                self._panel_generate = Edit_Panel (title="Solid Wing", layout=l, auto_height=True,
                                                   switchable=True, switched_on=lambda: item.show,
                                                   on_switched=item.set_show)
            else:
                self._panel_generate = Edit_Panel (title="Solid Wing", layout=l, auto_height=True)
        return self._panel_generate


    @property
    def panel_quality (self) -> Edit_Panel:
        """ panel with the quality of the built solid - its views are shown on request """

        if self._panel_quality is None:

            l = QGridLayout()
            r = 0
            l.addWidget (self._create_result_widget (text     = self._quality_text,
                                                     show     = lambda: self.solid.is_built,
                                                     messages = lambda: self.solid.quality_messages), r, 0)
            r += 1
            Label (l,r,0, height=52, get=self._quality_values_text, style=style.COMMENT, 
                   hide=lambda: self.solid.quality is None,
                   toolTip="Deviation: largest distance of the solid from your design, normal to the surface. Up to 0.1 mm is fine.\n\n"
                           "LE radius: the smallest radius a cutter has to reach in the mold.\n\n"
                           "Parting line: leading and trailing edge, where the halves of a mold are parted.\n"
                           "They are in a plane if the wing has no twist. Dihedral isn't taken into account.")
            r += 1
            CheckBox (l,r,0, text="Zebra stripes", 
                      get=lambda: self.show_zebra, set=self.set_show_zebra,
                      hide=lambda: self._item_solid is None or not self.solid.is_built,
                      toolTip="Reflections of light strips on the surface to check its smoothness.\n"
                              "Rotate the wing - the stripes should flow evenly over the surface:\n\n"
                              "- stripes jump: there is an edge\n"
                              "- stripes have a kink: the curvature changes abruptly\n"
                              "- stripes are wavy: the surface has ripples")
            r += 1
            CheckBox (l,r,0, text="Deviation from design", fontSize=size.HEADER_SMALL,
                      get=lambda: self.show_deviation, set=self.set_show_deviation,
                      hide=lambda: self.solid.quality is None,
                      toolTip="Show a diagram with the deviation of upper and lower side along the span.")
            r += 1
            Label (l,r,0, get="Not generated yet", style=style.COMMENT, hide=lambda: self.solid.is_built)

            self._panel_quality = Edit_Panel (title="Quality", layout=l, auto_height=True, switchable=True,
                                              switched_on=lambda: self.show_quality,
                                              on_switched=self.set_show_quality)
        return self._panel_quality


    @property
    def panel_export (self) -> Edit_Panel:
        """ panel with the export settings and the build status """

        if self._panel_export is None:

            self._step_filename = self.exporter_step.step_filename

            l = QGridLayout()
            r = 0
            CheckBox (l,r,0, colSpan=3, text="Full wing",
                      obj=lambda: self.exporter_step, prop=Exporter_STEP.full_wing,
                      toolTip="Export both wing halves as two solids.")
            r += 1
            CheckBox (l,r,0, colSpan=3, text="Include fuselage gap",
                      obj=lambda: self.exporter_step, prop=Exporter_STEP.fuselage,
                      disable=lambda: not self.exporter_step.full_wing or self.wing.fuselage_width <= 0,
                      toolTip="Move the wing halves apart by the fuselage width.")
            r += 1
            SpaceR (l, r, stretch=0, height=10)
            r += 1
            Field  (l,r,0, lab="File Name", width=160, 
                    get=lambda: self._step_filename, set=self.set_step_filename,
                    toolTip="Enter a file name; .step is added automatically if omitted.")
            r += 1
            Field  (l,r,0, lab="Directory", width=160,  
                    get=lambda: self.exporter_step.export_dir)
            ToolButton (l,r,3, icon=Icon.OPEN, set=self._select_directory)
            r += 1
            SpaceR (l, r, stretch=0, height=10)
            l.setColumnMinimumWidth (0, 70)
            # l.setColumnMinimumWidth (2, 5)
            l.setColumnStretch (1, 1)

            self._panel_export = Edit_Panel (title="Export", layout=l, auto_height=True, 
                                             switched_on=False, 
                                             switchable=True)
        return self._panel_export 


    def _create_result_widget (self, text, show, messages) -> QWidget:
        """ 
        widget with the result of a stage (Pre-Check or Generate) - used in its panel

            - a row with the icon of the worst message and 'text' - hints as tooltip
            - if there are errors or warnings, what to do. Where it is, is shown in the diagram

        Args:
            text:     callable returning the text of the result row
            show:     callable - True if there is a result to show
            messages: callable returning the messages of the stage
        """

        hide      = lambda: not show()
        hide_help = lambda: self.is_running or not self._help_text (messages())

        l = QGridLayout()
        l.setContentsMargins (0, 0, 0, 0)
        Label (l,0,0, icon=lambda: self._result_icon (messages()), width=20, hide=hide)
        Label (l,0,1, get=text, hide=hide, toolTip=lambda: self._hint_text (messages()))
        Label (l,1,1, get=lambda: self._help_text (messages()), hide=hide_help, style=style.COMMENT,
               wordWrap=True, width=self.HELP_WIDTH, height=(None, None))
        l.setColumnStretch (1, 1)

        widget = QWidget()
        widget.setLayout (l)
        return widget


    # ----- result texts ----------------------------------------------------


    def _result_icon (self, messages : list[Solid_Message]) -> str | None:
        """ icon of the worst message - infos are only hints """
        if self.is_running:
            return None
        return {Status.ERROR   : Icon.ERROR,
                Status.WARNING : Icon.WARNING}.get (Solid_Message.worst_status (messages), Icon.SUCCESS)


    @staticmethod
    def _problems (messages : list[Solid_Message]) -> list[tuple[str, str]]:
        """ title and help of the errors or, if there are none, of the warnings. Equal problems only once """
        worst = Solid_Message.worst_status (messages)
        if worst not in (Status.ERROR, Status.WARNING):
            return []
        return list (dict.fromkeys ((m.title, m.help) for m in messages if m.status == worst))


    def _result_text (self, messages : list[Solid_Message], ok_text : str) -> str:
        """ header of a result - the problem itself, the number of problems if there are more, else ok_text """
        problems = self._problems (messages)
        if not problems:
            return ok_text
        if len (problems) == 1:
            return problems[0][0]
        is_error = Solid_Message.worst_status (messages) == Status.ERROR
        return f"{len (problems)} problems found" if is_error else f"Passed with {len (problems)} warnings"


    def _help_text (self, messages : list[Solid_Message]) -> str:
        """ what to do - with the title if there is more than one problem, as it's not in the header then """
        problems = self._problems (messages)
        if len (problems) == 1:
            return problems[0][1]
        return "\n".join (f"{title}. {todo}" for title, todo in problems)


    @staticmethod
    def _hint_text (messages : list[Solid_Message]) -> str | None:
        """ help of the infos """
        return "\n".join (dict.fromkeys (m.help for m in messages if m.status == Status.INFO)) or None


    def _pre_check_text (self) -> str:
        """ result of the Pre-Check """
        return self._result_text (self.solid.pre_check_messages, "All checks passed")


    def _generate_text (self) -> str:
        """ result of Generate - structure of the B-rep as it goes to CAD. Empty if not generated yet """
        if self.is_running:
            return "Generating ..."
        if not self.solid.is_built and not self.solid.build_messages:
            return ""
        ok_text = f"Solid with {len (self.solid.brep.faces)} faces, {self.solid.fit.n_knots} span knots" if self.solid.is_built else ""
        return self._result_text (self.solid.build_messages, ok_text)


    def _quality_text (self) -> str:
        """ result of the quality assessment """
        return self._result_text (self.solid.quality_messages, "Solid matches your design")


    def _quality_values_text (self) -> str:
        """ max. deviation, LE radius and parting line of a mold - a line for each """
        quality = self.solid.quality
        if quality is None:
            return ""
        parting = "is flat" if self.solid.parting_z < 0.01 else f"isn't flat - {self.solid.parting_z:.1f} mm by twist"
        return (f"Deviation max. {quality.dev_max:.2f} mm at y = {quality.dev_max_at:.0f} mm\n"
                f"LE radius {quality.le_radius[0]:.1f} mm at root, {quality.le_radius[-1]:.2f} mm at tip\n"
                f"Parting line {parting}")


    # ----- build ------------------------------------------------------------


    def run_pre_check (self):
        """ run the Pre-Check of the solid - silently as it is fast """

        self._pre_check_queued = False
        self.solid.pre_check ()
        self.refresh_all ()
        self._switch_panels_pre_checked ()


    def create_bezier_airfoils (self):
        """ 
        create the missing Bezier airfoils with the match dialog of AirfoilEditor - one after the other 

        A good match is saved automatically, so the user has to decide only on the others. Cancel ends it.
        """

        airfoils = self.solid.airfoils_to_match

        for i, (airfoil, chord) in enumerate (airfoils):
            path = Airfoil_Solid.bezier_path (airfoil)
            try:
                airfoil_bezier, _ = Match_Bezier_Dialog.match_airfoil (
                                        self.window (), airfoil, path,
                                        chord_mm = chord,
                                        auto     = not path.is_file (),         # else dialog asks to overwrite
                                        limit    = min (BEZIER_DEV_WARN / chord, self.MATCH_LIMIT_MAX),
                                        title    = f"Airfoil {i+1} of {len (airfoils)}")
            except (ValueError, GeometryException) as error:
                logger.error (f"{airfoil} can't be matched: {error}")
                MessageBox.error (self, "Create Bezier airfoils", f"<b>{airfoil.name}</b> can't be matched.<br><br>{html.escape (str (error))}")
                continue
            if airfoil_bezier is None:
                break

        self.run_pre_check ()


    def _switch_panels_pre_checked (self):
        """ switch on the panel needed after the Pre-Check """
        if self.solid.is_pre_check_ok:
            self.panel_generate.set_switched_on (True)
        else:
            self.panel_pre_check.set_switched_on (True)         # could be off after a former Generate


    def run_generate (self):
        """ build the solid - takes some seconds - so show that it is running """

        self._is_running = True
        QApplication.setOverrideCursor (Qt.CursorShape.WaitCursor)
        try:
            self._refresh_panels ()
            QApplication.processEvents (QEventLoop.ProcessEventsFlag.ExcludeUserInputEvents)
            self.solid.build ()
        finally:
            self._is_running = False
            QApplication.restoreOverrideCursor ()

        self.refresh_all ()
        self._switch_panels_generated ()


    def _switch_panels_generated (self):
        """ switch the panels after Generate """

        # the planform with the check results is not needed anymore - but to locate an error or without 3D

        self.panel_pre_check.set_switched_on (not self.solid.is_built or self._item_solid is None)
        self.panel_quality.set_switched_on   (self.solid.is_built)
        self.panel_export.set_switched_on    (self.solid.is_exportable)


    def _queue_pre_check (self, delay : int):
        """ run the Pre-Check after 'delay' ms - so the UI is shown first """
        if not self._pre_check_queued:
            self._pre_check_queued = True
            QTimer.singleShot (delay, self.run_pre_check)


    # ----- refresh ----------------------------------------------------------


    def _refresh_panels (self):
        """ refresh the view panel - signal the new state """
        if self._viewPanel is not None:
            self._viewPanel.refresh ()
        self.sig_state_changed.emit ()


    def refresh_all (self):
        """ refresh panels and diagram items """
        self._update_quality_views ()
        self.refresh (also_viewRange=False)
        self.sig_state_changed.emit ()


    @override
    def showEvent (self, ev):
        """ shown the first time or again - Pre-Check if not done (a former solid with the same parameters is still valid) """
        super().showEvent (ev)
        if not self.solid.is_pre_checked and not self.is_running:
            self._queue_pre_check (100)
        elif not self._was_shown:                               # dialog opened again - with the former solid
            self._switch_panels_pre_checked ()
            if self.solid.is_built:
                self._switch_panels_generated ()
        self._was_shown = True


    def _on_widget_changed (self, *_):
        """ slot a widget changed - a new solid if a parameter of the solid changed - run the Pre-Check """

        if self.solid is not self._solid_shown:
            self._solid_shown = self.solid
            self.run_pre_check ()                       # at once - no refresh with an unchecked solid
        else:
            self._refresh_panels ()
            if self._item_solid is not None:
                self._item_solid.refresh_halves ()      # full wing or fuselage gap could have changed


    # ----- export -----------------------------------------------------------


    @property
    def step_filename (self) -> str:
        """ file name of the STEP file as entered """
        return self._step_filename


    def set_step_filename (self, filename : str):
        """ set the file name of the STEP file """
        self._step_filename = filename


    def _select_directory (self):
        """ select directory for export"""

        directory = QFileDialog.getExistingDirectory(self, caption="Select Export Directory", directory=self.wing.workingDir)

        if directory: 
            self.exporter_step.set_export_dir (directory)                    
            self._refresh_panels ()
