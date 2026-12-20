from __future__ import annotations

import itertools
import logging
import math
from typing import TYPE_CHECKING, override

import numpy as np
from PyQt6.QtCore import QEvent, QObject, QTimer
from PyQt6.QtGui import QColor, QMatrix4x4, QOffscreenSurface, QOpenGLContext, QVector3D
from PyQt6.QtWidgets import QGraphicsItem, QWidget

from airfoileditor.base.artist import Artist, Text_Button
from airfoileditor.base.diagram import Diagram_Item
from airfoileditor.base.panels import Edit_Panel

from ..app_model import App_Model
from ..model.VLM_wing import VLM_Wing
from .pc2_artists_3d import (
    GL,
    Artist_3d,
    FlowArrow_Artist_3d,
    VLM_Panels_Artist_3d,
    WingSections_Artist_3d,
    Wing_Mesh_Artist_3d,
    Wing_Name_Artist_3d,
    Wing_Outline_Artist_3d,
    Wing_STL_Artist_3d,
    Wing_Surface_Artist_3d,
    gl,
)

if TYPE_CHECKING:
    from pyqtgraph.opengl import GLViewWidget
    from ..model.wing_3d import Wing_3d
    from ..model.wing_exports import Exporter_STL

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
            self.setup_viewRange(*self._refit_args)     # fit was made for another size - e.g. while hidden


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
        center = (bounds[0] + bounds[1]) / 2.0
        elevation = self.elevation if elevation is None else elevation
        azimuth   = self.azimuth if azimuth is None else azimuth

        # keep the fit until the user moves the camera - refit if the GL view gets another size
        self._refit_args = (elevation, azimuth, fov)
        self._fit_size   = self._gl_size() if self.gl_view.isVisible() else None

        self.gl_view.opts["fov"] = fov
        self.gl_view.setCameraPosition(pos=QVector3D(*(float(c) for c in center)),
                                       distance=self._fit_distance(bounds, elevation, azimuth, fov),
                                       elevation=elevation,
                                       azimuth=azimuth)
        self._fit_axis(bounds)
        self._update_grid_visibility()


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
                   ("Back",  "View from behind in flight direction",   lambda: self.setup_viewRange(elevation=0,  azimuth=0, fov=self.fov_ortho))]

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
        self._close_up   = False                        # fit to the root region
        self._first_fit  = True                         # the first fit is a close-up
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
        self._close_up = False


    def refit_close_up(self) -> None:
        """Fit the root region again keeping the viewing angle - after the data changed its scale."""
        opts = self.gl_view.opts
        self._close_up = True
        super().setup_viewRange(opts["elevation"], opts["azimuth"], opts["fov"])
        self._close_up = False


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
