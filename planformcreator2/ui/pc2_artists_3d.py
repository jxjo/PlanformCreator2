from __future__ import annotations

from typing import TYPE_CHECKING, Callable

import numpy as np
import pyqtgraph as pg
from PyQt6.QtCore import Qt
from PyQt6.QtGui import QColor, QFont

from airfoileditor.base.artist import Artist

from .artist_3d import Artist_3D, gl
from .pc2_artists import COLOR_BOX, COLOR_EXTRA_SECTION, COLOR_SECTION, VLM_Panels_Artist

if TYPE_CHECKING:
    from ..model.VLM_wing import VLM_OpPoint, VLM_Panel, VLM_Wing



def is_valid_opPoint(opPoint: VLM_OpPoint | None) -> bool:
    """opPoint having a valid VLM solution - needed to show Cp and the flow direction."""
    return (opPoint is not None and opPoint.polar is not None and opPoint.polar.is_ready
            and not opPoint.has_vlm_error)



class VLM_Panels_Artist_3d(Artist_3D):
    """Paint VLM panels of a VLM_Wing from their 3D corner coordinates."""

    def __init__(self, *args, opPoint_fn: Callable[[], VLM_OpPoint | None] | None = None, **kwargs):

        self.panel_by_face : list[VLM_Panel] = []       # source panel of each rendered triangle
        self._opPoint_fn   = opPoint_fn                 # current opPoint for Cp
        self._show_cp      = False
        self._show_mesh    = True
        self._show_panels  = False
        self._mesh_item    = None
        self._panels_item  = None

        super().__init__(*args, **kwargs)


    @property
    def opPoint(self) -> VLM_OpPoint | None:
        return self._opPoint_fn() if self._opPoint_fn else None


    @property
    def show_cp_in_panels(self) -> bool:
        """Show Cp colored panels - only with a valid VLM solution."""
        op = self.opPoint
        return self._show_cp and is_valid_opPoint(op)


    def set_show_cp_in_panels(self, value: bool) -> None:
        self._show_cp = bool(value)
        self.refresh()


    def _face_colors(self, n_faces: int) -> np.ndarray | None:
        """Cp color of each triangle (two per panel) - None if Cp isn't shown."""
        if not self.show_cp_in_panels:
            return None

        cp         = np.asarray(self.opPoint.Cp_viscous_panels, dtype=float)
        low, high  = VLM_Panels_Artist._get_mesh_levels(cp, dynamic=True)
        norm       = np.nan_to_num((cp - low) / (high - low), nan=0.0)
        colors     = pg.colormap.get('viridis').map(np.clip(norm, 0.0, 1.0), mode='float')
        return np.repeat(colors, 2, axis=0)[:n_faces]


    @property
    def vlm_wing(self) -> VLM_Wing:
        return self.data_object


    @property
    def show_mesh(self) -> bool:
        return self._show_mesh


    def set_show_mesh(self, value: bool) -> None:
        self._show_mesh = bool(value)
        self._update_layer_visibility()


    @property
    def show_panels(self) -> bool:
        return self._show_panels


    def set_show_panels(self, value: bool) -> None:
        self._show_panels = bool(value)
        self._update_layer_visibility()


    def _update_layer_visibility(self) -> None:
        if self._mesh_item is not None:
            self._mesh_item.setVisible(self.show and self._show_mesh)
        if self._panels_item is not None:
            self._panels_item.setVisible(self.show and (self._show_panels or self.show_cp_in_panels))


    def clear(self) -> None:
        super().clear()
        self._mesh_item = None
        self._panels_item = None


    @staticmethod
    def mesh_arrays(x: np.ndarray, y: np.ndarray, z: np.ndarray) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
        """Vertices, triangle faces and line segments of a structured mesh with node grids of shape (ny, nx)."""
        ny, nx   = x.shape
        vertices = np.column_stack((x.ravel(), y.ravel(), z.ravel()))
        index    = np.arange(ny * nx).reshape(ny, nx)

        # quad corners in panel order p0..p3 - two triangles per quad, stripe-major like the panels
        p0, p1 = index[:-1, :-1].ravel(), index[:-1, 1:].ravel()
        p2, p3 = index[1:, 1:].ravel(),   index[1:, :-1].ravel()
        faces  = np.column_stack((p0, p1, p2, p0, p2, p3)).reshape(-1, 3).astype(np.int32)

        chord_lines = np.column_stack((index[:, :-1].ravel(), index[:, 1:].ravel()))
        span_lines  = np.column_stack((index[:-1, :].ravel(), index[1:, :].ravel()))
        edges       = vertices[np.concatenate((chord_lines, span_lines)).ravel()]

        return vertices, faces, edges


    def _plot(self) -> None:
        self.panel_by_face = []

        panels = self.vlm_wing.panels
        if not panels:
            return

        vertices, faces, edge_positions = self.mesh_arrays(*self.vlm_wing.mesh_coordinates(twisted=True))
        self.panel_by_face = [panel for panel in panels for _ in range(2)]

        face_colors = self._face_colors(len(faces))

        self._panels_item = gl.GLMeshItem(
            meshdata=gl.MeshData(vertexes=vertices, faces=faces, faceColors=face_colors),
            smooth=False,
            drawFaces=True,
            drawEdges=False,
            color=(0.24, 0.68, 0.76, 1.0),
            glOptions="opaque",
        )
        self._mesh_item = gl.GLLinePlotItem(
            pos=edge_positions,
            mode="lines",
            color=COLOR_BOX.getRgbF(),                  # same as 2D paneling mesh
            width=1.0,
            antialias=True,
            glOptions="opaque",
        )
        self._add_item(self._panels_item)
        self._add_item(self._mesh_item)
        self._update_layer_visibility()

        self._add_bounds(vertices)



class WingSections_Artist_3d(Artist_3D):
    """Paint the wing sections of the mesh with their names - like WingSections_Artist, not editable."""

    @property
    def vlm_wing(self) -> VLM_Wing:
        return self.data_object


    def _plot(self) -> None:
        vlm_wing  = self.vlm_wing
        span_tip  = vlm_wing.stations_y[-1]
        sections  = [s for s in vlm_wing.sections if s.x / 1000.0 <= span_tip + 1e-6]   # tip could be cut
        if not sections:
            return

        span = np.array([s.x / 1000.0 for s in sections])
        x_le_te = np.array([s.line()[1] for s in sections]) / 1000.0
        x, y, z = vlm_wing.chord_points_3d(span, x_le_te, twisted=True)

        colors = []
        for section in sections:
            if section.is_for_panels:
                color = QColor(COLOR_EXTRA_SECTION)
            else:
                color = QColor(COLOR_SECTION)
            if not (section.defines_cn or section.is_root_or_tip):
                color = color.darker(140)                   # 'flex' - 2D shows it dashed
            colors.append(color)

        positions = np.column_stack((x.ravel(), y.ravel(), z.ravel()))
        line_colors = np.repeat([c.getRgbF() for c in colors], 2, axis=0)

        # no depth test and drawn after the mesh - sections lie on mesh lines
        lines = gl.GLLinePlotItem(pos=positions, mode="lines", color=line_colors, width=2.0, antialias=True,
                                  glOptions=self.overlay_options())
        lines.setDepthValue(1)
        self._add_item(lines)

        font = QFont()
        font.setPointSize(Artist.SIZE_NORMAL)
        for i, section in enumerate(sections):
            x_text = x[i, 1] * 1.05
            label = gl.GLTextItem(pos=(x_text, y[i, 0], z[i, 0]), text=section.name_short, color=colors[i],
                                  font=font, alignment=Qt.AlignmentFlag.AlignHCenter | Qt.AlignmentFlag.AlignBottom)
            self._add_item(label)

        self._add_bounds(positions)



class FlowArrow_Artist_3d(Artist_3D):
    """Paint a flat outlined arrow in front of the root leading edge showing the flow direction - labeled with alpha if there is an opPoint."""

    LENGTH    = 0.3                                     # relative to root chord
    GAP       = 0.15                                    # tip of arrow to root leading edge
    WIDTH     = 0.045                                   # of shaft
    HEAD_LEN  = 0.13
    HEAD_WID  = 0.12
    LABEL_GAP = 0.1                                     # tail of arrow to label


    def __init__(self, *args, opPoint_fn: Callable[[], VLM_OpPoint | None] | None = None, **kwargs):

        self._opPoint_fn = opPoint_fn

        super().__init__(*args, **kwargs)


    @property
    def vlm_wing(self) -> VLM_Wing:
        return self.data_object


    def _plot(self) -> None:
        opPoint = self._opPoint_fn() if self._opPoint_fn else None
        has_opPoint = is_valid_opPoint(opPoint)

        x, y, z = self.vlm_wing.chord_points_3d(self.vlm_wing.stations_y[:1], self.vlm_wing.stations_x[:1])
        chord   = x[0, -1] - x[0, 0]
        length  = self.LENGTH * chord
        alpha   = np.radians(opPoint.alpha if has_opPoint else 0.0)
        flow    = np.array([np.cos(alpha), 0.0, np.sin(alpha)])             # flow direction in the wing system
        tip     = np.array([x[0, 0], y[0, 0], z[0, 0]]) - self.GAP * chord * flow   # ahead of root leading edge

        # flat ribbon spanned by the flow direction and the span axis: u along the flow, v spanwise
        u, v    = self._arrow_outline(length, chord)
        outline = tip + np.outer(u, flow) + np.outer(v, [0.0, 1.0, 0.0])

        color = QColor(Artist.COLOR_LEGEND)

        arrow = gl.GLLinePlotItem(pos=outline, mode="line_strip", color=color.getRgbF(),
                                  width=1.0, antialias=True, glOptions=self.overlay_options())
        arrow.setDepthValue(1)
        self._add_item(arrow)
        self._add_bounds(outline)

        if not has_opPoint:
            return

        font = QFont()
        font.setPointSize(Artist.SIZE_NORMAL)
        tail  = tip - (length + self.LABEL_GAP * chord) * flow
        label = gl.GLTextItem(pos=tuple(tail), text=f"alpha {opPoint.alpha:.1f}°", color=color, font=font,
                              alignment=Qt.AlignmentFlag.AlignRight | Qt.AlignmentFlag.AlignVCenter)
        self._add_item(label)
        self._add_bounds(tail.reshape(1, 3))


    def _arrow_outline(self, length: float, chord: float) -> tuple[np.ndarray, np.ndarray]:
        """Closed outline of an arrow pointing in +x with the tip at (0,0)."""
        head = self.HEAD_LEN * chord
        half = self.WIDTH * chord / 2
        wide = self.HEAD_WID * chord / 2

        u = np.array([-length, -length, -head, -head, 0.0, -head, -head, -length])
        v = np.array([-half,    half,    half,  wide, 0.0, -wide, -half, -half])
        return u, v
