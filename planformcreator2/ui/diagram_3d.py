from __future__ import annotations

import itertools
import logging
import math
from typing import TYPE_CHECKING

import numpy as np
from PyQt6.QtCore import QEvent, QObject
from PyQt6.QtGui import QColor, QVector3D
from PyQt6.QtWidgets import QGraphicsItem, QWidget

from airfoileditor.base.artist import Artist, Text_Button
from airfoileditor.base.diagram import Diagram_Item

from .artist_3d import GL, Artist_3D, gl

if TYPE_CHECKING:
    from pyqtgraph.opengl import GLViewWidget

logger = logging.getLogger(__name__)



class Diagram_Item_3D(Diagram_Item):
    """
    Diagram_Item with a 3D view - placed in the grid of its Diagram like any 2D item.

    A GLViewWidget, child of the diagram's graphics view, covers the empty ViewBox of self.
    Self defines the view (camera, axis, grid) - its artists paint into it.
    """

    min_width   = 320
    min_height  = 240

    show_coords = False                                 # no 2D mouse coordinates in 3D

    elevation   = 25                                    # initial camera elevation in degrees
    azimuth     = -45                                   # initial camera azimuth in degrees
    fit_factor  = 1.15                                  # margin around the data in the view
    fov         = 60                                    # field of view in degrees - perspective
    fov_ortho   = 1                                     # field of view for (near) orthographic views
    grid_min_elevation = 3                              # hide grid below - it would be a line


    def __init__(self, parent=None, dataObject=None, **kwargs):

        # GL view is needed by setup_artists and setup_axis in Diagram_Item.__init__
        viewport = parent._graph_widget.viewport() if parent is not None else None
        self.gl_view       = self._create_gl_view(viewport)
        self._axis_item    = None
        self._grid_item    = None
        self._view_buttons : list[Text_Button] = []
        self._gl_hovered   = False                      # mouse is over the GL view
        self._refit_args   = None                       # view args to fit again when the GL view gets its size

        super().__init__(parent, dataObject, **kwargs)

        self.setContentsMargins(0, 80, 0, 25)           # title and two-line subtitle above and buttons below the GL view
        self.viewBox.setMouseEnabled(False, False)
        self.updateButtons()

        self.gl_view.installEventFilter(self)           # camera rotation and hover by mouse
        self.viewBox.geometryChanged.connect(self._sync_gl_view)
        self.geometryChanged.connect(self._sync_gl_view)


    @staticmethod
    def _create_gl_view(parent: QWidget | None) -> GLViewWidget:
        if gl is None:
            raise RuntimeError("The 3D view requires PyOpenGL; install the PyOpenGL package.")

        return gl.GLViewWidget(parent=parent)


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

        if visible and self._refit_args is not None:   # first fit was made without the real size
            args, self._refit_args = self._refit_args, None
            self.setup_viewRange(*args)


    def setVisible(self, visible: bool) -> None:
        super().setVisible(visible)
        self._sync_gl_view()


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
    def data_bounds(self) -> np.ndarray | None:
        """Union of the data bounds of all shown artists - None if nothing is plotted."""
        artists : list[Artist_3D] = self._artists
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

        self._grid_item = gl.GLGridItem()
        self._grid_item.setColor((255, 255, 255, 40))
        self.gl_view.addItem(self._grid_item)

        # no depth test and drawn before the data - no z-fighting with root chord and leading edge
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

        fov    = self.fov if fov is None else fov
        center = (bounds[0] + bounds[1]) / 2.0
        elevation = self.elevation if elevation is None else elevation
        azimuth   = self.azimuth if azimuth is None else azimuth

        self._refit_args = None if self.gl_view.isVisible() else (elevation, azimuth, fov)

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
                   ("Back",  "View from behind in flight direction",   lambda: self.setup_viewRange(elevation=0, azimuth=0, fov=self.fov_ortho))]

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
            elif event_type in (QEvent.Type.MouseMove, QEvent.Type.MouseButtonRelease):
                # filter runs before the camera update - release catches the final angle
                self._update_grid_visibility()
        return super().eventFilter(obj, event)
