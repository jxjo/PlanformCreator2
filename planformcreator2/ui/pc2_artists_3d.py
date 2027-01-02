from __future__ import annotations

from typing import TYPE_CHECKING, Any, Callable

import numpy as np
import pyqtgraph as pg
from PyQt6.QtCore import QObject, Qt, pyqtSignal
from PyQt6.QtGui import QColor, QFont, QFontMetrics, QImage, QPainter

try:                                                    # PyOpenGL may be missing - app runs without 3D view
    from OpenGL import GL
    from pyqtgraph import opengl as gl
    from pyqtgraph.opengl import shaders
except ImportError:
    GL = gl = shaders = None

from airfoileditor.base.artist import Artist

from ..model.wing_solid_geometry import shell_mesh
from .pc2_artists import (COLOR_BOX, COLOR_EXTRA_SECTION, COLOR_SECTION, COLOR_LE, 
                          random_colors, VLM_Panels_Artist)

if TYPE_CHECKING:
    from pyqtgraph.opengl import GLViewWidget
    from pyqtgraph.opengl.GLGraphicsItem import GLGraphicsItem
    from ..model.VLM_wing import VLM_OpPoint, VLM_Panel, VLM_Wing
    from ..model.wing_3d import Wing_3d
    from ..model.wing_exports import Exporter_STEP
    from ..model.wing_solid import Wing_Solid
    from .pc2_diagrams_3d import Diagram_Item_3D


SHADER_LIT       = "pc2Lit"                             # shader name for GLMeshItem(shader=...)
LIGHT_KEY        = (-1.0, 0.0, 0.5)                     # key light in world coordinates: from upstream (-x), grazing ~8°
LIGHT_KEY_SHARE  = 1.2                                  # share of the key light - high, as grazing light is weak
LIGHT_HEAD_SHARE = 0.3                                  # share of the head light from the camera
LIGHT_AMBIENT    = 0.2                                  # share of ambient light

SHADER_ZEBRA     = "pc2Zebra"                           # shader name of the zebra stripes
ZEBRA_DIRECTION  = (1.0, 1.0, 0.0)                      # the light strips are diagonal - so they show chord- and spanwise changes
ZEBRA_STRIPES    = 72.0                                 # number of strip pairs in 180° of the surrounding - 1.25° of the surface each
ZEBRA_SOFT       = 0.1                                  # softness of the edges of a strip
ZEBRA_FADE       = (2.3, 3.1)                           # strips fade into a shaded surface: from, to phase per pixel - 3.1 is a strip of 1 pixel


def _register_lit_shader () -> None:
    """
    Register a shader with a key light fixed to the model and a weak head light.

    The key light comes from upstream and low above, so the front part of a wing is light and
    the rear part dark - this shows the airfoil curvature. It is in world coordinates, so it
    doesn't move with the camera. The head light comes from the camera and keeps the
    lower side and the caps visible. (pyqtgraph's 'shaded' is lit from behind the object.)
    """
    shaders.ShaderProgram (SHADER_LIT, [
        shaders.VertexShader ("""
            uniform mat4 u_mvp;
            uniform mat3 u_normal;
            attribute vec4 a_position;
            attribute vec3 a_normal;
            attribute vec4 a_color;
            varying vec4 v_color;
            varying vec3 v_normal_world;
            varying vec3 v_normal_eye;
            void main() {
                v_normal_world = normalize(a_normal);
                v_normal_eye = normalize(u_normal * a_normal);
                v_color = a_color;
                gl_Position = u_mvp * a_position;
            }
        """),
        shaders.FragmentShader ("""
            #ifdef GL_ES
            precision mediump float;
            #endif
            uniform float u_light_key[3];
            uniform float u_shares[3];
            varying vec4 v_color;
            varying vec3 v_normal_world;
            varying vec3 v_normal_eye;
            void main() {
                vec3 key  = normalize(vec3(u_light_key[0], u_light_key[1], u_light_key[2]));
                float k   = max(dot(normalize(v_normal_world), key), 0.0);
                float h   = max(normalize(v_normal_eye).z, 0.0);
                vec3 rgb  = v_color.rgb * (u_shares[0] * k + u_shares[1] * h + u_shares[2]);
                gl_FragColor = vec4(rgb, v_color.a);
            }
        """),
    ], uniforms={"u_light_key": list (LIGHT_KEY),
                 "u_shares"   : [LIGHT_KEY_SHARE, LIGHT_HEAD_SHARE, LIGHT_AMBIENT]})


def _register_zebra_shader () -> None:
    """
    Register a shader for zebra stripes - reflections of parallel light strips on the surface.

    The strips are around the model at infinite distance. The pattern depends only on the direction of
    the reflection, so on the surface normal and the direction of the view. A kink in the surface is a
    jump of the stripes, a change of curvature a kink of the stripes, a ripple makes them wavy.
    """
    shaders.ShaderProgram (SHADER_ZEBRA, [
        shaders.VertexShader ("""
            uniform mat4 u_mvp;
            uniform mat3 u_normal;
            attribute vec4 a_position;
            attribute vec3 a_normal;
            varying vec3 v_normal;
            varying vec3 v_view;
            void main() {
                v_normal = a_normal;
                v_view = vec3(0.0, 0.0, -1.0) * u_normal;
                gl_Position = u_mvp * a_position;
            }
        """),
        shaders.FragmentShader ("""
            #ifdef GL_ES
              #ifdef GL_OES_standard_derivatives
                #extension GL_OES_standard_derivatives : enable
                #define HAS_DERIVATIVES
              #endif
              precision highp float;
            #else
              #define HAS_DERIVATIVES
            #endif
            uniform float u_direction[3];
            uniform float u_stripes[4];                     // number, softness, fade from, fade to
            varying vec3 v_normal;
            varying vec3 v_view;
            void main() {
                vec3 n      = normalize(v_normal);
                vec3 view   = normalize(v_view);
                vec3 dir    = normalize(vec3(u_direction[0], u_direction[1], u_direction[2]));
                float refl  = clamp(dot(reflect(view, n), dir), -1.0, 1.0);
                float phase = 2.0 * u_stripes[0] * asin(refl);
                float soft  = u_stripes[1];
                float fade  = 1.0;
                #ifdef HAS_DERIVATIVES
                // change of phase within a pixel by the change of the normal - fwidth(phase) is wrong at tiny triangles (LE)
                vec3 nx     = dFdx(v_normal);
                vec3 ny     = dFdy(v_normal);
                vec2 change = -2.0 * (dot(n, dir) * vec2(dot(view, nx), dot(view, ny)) +
                                      dot(view, n) * vec2(dot(nx, dir), dot(ny, dir)));
                float pixel = 2.0 * u_stripes[0] * length(change) / sqrt(max(1.0 - refl * refl, 1e-4));
                soft = max(soft, 0.5 * pixel);              // smooth edges - fade only if finer than the pixels
                fade = clamp((u_stripes[3] - pixel) / (u_stripes[3] - u_stripes[2]), 0.0, 1.0);
                // no single strip pixels where the surface turns by more than some degrees within a pixel
                fade *= 1.0 - smoothstep(0.05, 0.1, max(length(nx), length(ny)));
                #endif
                float facing = max(-dot(n, view), 0.0);
                float strip  = mix(0.08, 0.95, smoothstep(-soft, soft, sin(phase))) * (0.7 + 0.3 * facing);
                float shaded = 0.2 + 0.6 * facing;          // a nose too small for strips looks round and not flat gray
                gl_FragColor = vec4(vec3(mix(shaded, strip, fade)), 1.0);
            }
        """),
    ], uniforms={"u_direction": list (ZEBRA_DIRECTION),
                 "u_stripes"  : [ZEBRA_STRIPES, ZEBRA_SOFT, *ZEBRA_FADE]})


if shaders is not None:
    _register_lit_shader ()
    _register_zebra_shader ()


    class Mesh_Data_Normals (gl.MeshData):
        """MeshData with given vertex normals - instead of normals averaged from the triangles"""

        def __init__ (self, *args, normals: np.ndarray, **kwargs):
            self._normals_given = np.ascontiguousarray (normals, dtype=np.float32)
            super().__init__ (*args, **kwargs)


        def vertexNormals (self, indexed=None):
            """the given normals"""
            return self._normals_given if indexed is None else self._normals_given[self.faces()]



class Artist_3d (QObject):
    """
    Paints GL items of a data object into the view of a Diagram_Item_3D - 3D counterpart of Artist.
    The view itself (camera, axis, grid) is defined by the diagram item.
    """

    sig_help_message = pyqtSignal(object, str)          # like Artist - connected by Diagram_Item

    def __init__(self, item: Diagram_Item_3D,
                 getter: Callable[[], Any] | Any = None,
                 show: bool = True):
        super().__init__()

        self._item   = item                             # diagram item owning the view
        self._getter = getter                           # data object or callable returning it
        self._show   = bool(show)
        self._items  : list[Any] = []                   # GL items of self
        self._bounds : np.ndarray | None = None         # data bounds [[x,y,z min], [x,y,z max]]
        self._points : list[np.ndarray] = []            # points of the bounds - for partial bounds


    @property
    def item(self) -> Diagram_Item_3D:
        return self._item


    @property
    def view(self) -> GLViewWidget:
        return self._item.gl_view


    @property
    def data_object(self) -> Any:
        return self._getter() if callable(self._getter) else self._getter


    @property
    def show(self) -> bool:
        return self._show


    def set_show(self, value: bool, refresh: bool = True) -> None:
        self._show = bool(value)
        if self._show and refresh:
            self.refresh()
        elif not self._show:
            self.clear()
            self.set_help_message(None)


    def set_help_message(self, message: str | None) -> None:
        """Set a user help message - shown by the diagram item; None removes it."""
        self.sig_help_message.emit(self, message)


    @property
    def bounds(self) -> np.ndarray | None:
        """Bounds of the plotted data as [[x,y,z min], [x,y,z max]] - None if nothing plotted."""
        return self._bounds


    def bounds_outboard(self, y_min: float) -> np.ndarray | None:
        """Bounds of the plotted points with span y >= y_min - None if there are none."""
        points = [p[p[:, 1] >= y_min] for p in self._points]
        points = [p for p in points if len(p)]
        if not points:
            return None
        points = np.concatenate(points, axis=0)
        return np.array([points.min(axis=0), points.max(axis=0)])


    def _add_item(self, item: GLGraphicsItem) -> None:
        if item in self._items:
            return

        self.view.addItem(item)
        item.setVisible(self._show)
        self._items.append(item)


    @staticmethod
    def overlay_options() -> dict:
        """glOptions for lines drawn over the mesh - no depth test, blended."""
        return {GL.GL_DEPTH_TEST: False, GL.GL_BLEND: True,
                'glBlendFunc': (GL.GL_SRC_ALPHA, GL.GL_ONE_MINUS_SRC_ALPHA)}


    def _add_bounds(self, points) -> None:
        """Extend the data bounds of self by points with shape (n, 3)."""
        points = np.asarray(points, dtype=float).reshape((-1, 3))
        new = np.array([points.min(axis=0), points.max(axis=0)])
        self._points.append(points)

        if self._bounds is None:
            self._bounds = new
        else:
            self._bounds = np.array([np.minimum(self._bounds[0], new[0]),
                                     np.maximum(self._bounds[1], new[1])])


    def clear(self) -> None:
        for item in self._items:
            self.view.removeItem(item)
        self._items.clear()
        self._bounds = None
        self._points = []


    def plot(self) -> None:
        """(Re)plot - existing GL items are removed - only if the diagram item is visible."""
        if self.show and self._item.isVisible_effective():
            self.clear()
            if self.data_object is not None:
                self._plot()


    def refresh(self) -> None:
        """Refresh current GL items - only if the diagram item is visible."""
        self.plot()


    def _plot(self) -> None:
        """Create and register the artist's current GL items - must be implemented by subclass."""
        raise NotImplementedError



def is_valid_opPoint(opPoint: VLM_OpPoint | None) -> bool:
    """opPoint having a valid VLM solution - needed to show Cp and the flow direction."""
    return (opPoint is not None and opPoint.polar is not None and opPoint.polar.is_ready
            and not opPoint.has_vlm_error)



class VLM_Panels_Artist_3d(Artist_3d):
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



class WingSections_Artist_3d(Artist_3d):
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



class Wing_Artist_3d(Artist_3d):
    """
    Abstract artist of a Wing_3d - the right half wing or both halves, with the fuselage
    in between. 3D counterpart of the 2D modes WING_RIGHT and WING_LEFT (Wing.t_plan_to_wing_right).
    """

    def __init__(self, *args, show_mirrored: bool = False,
                 fuselage_width_fn: Callable[[], float] | None = None, **kwargs):
        """
        Args:
            show_mirrored: show both wing halves
            fuselage_width_fn: returns the fuselage width [mm] - the halves are moved apart by it
        """
        self._show_mirrored     = bool(show_mirrored)
        self._fuselage_width_fn = fuselage_width_fn
        super().__init__(*args, **kwargs)


    @property
    def wing_3d(self) -> Wing_3d:
        return self.data_object


    @property
    def show_mirrored(self) -> bool:
        """Whether to show both wing halves."""
        return self._show_mirrored


    def set_show_mirrored(self, value: bool) -> None:
        """Set whether to show both wing halves."""
        self._show_mirrored = bool(value)
        self.refresh()


    @property
    def fuselage_half(self) -> float:
        """Half of the fuselage width [m]."""
        return self._fuselage_width_fn() / 2000.0 if self._fuselage_width_fn else 0.0


    def _right(self, points: np.ndarray) -> np.ndarray:
        """Points (..., 3) of Wing_3d moved outboard by the half fuselage - the right wing."""
        points = np.array(points, dtype=float)
        points[..., 1] += self.fuselage_half
        return points


    @staticmethod
    def _left(right_points: np.ndarray) -> np.ndarray:
        """Points of the right wing mirrored to the left wing."""
        return right_points * np.array([1.0, -1.0, 1.0])



class Wing_Surface_Artist_3d(Wing_Artist_3d):
    """Paint the closed, shaded 3D surface of a Wing_3d."""

    COLOR_SURFACE        = (0.8, 0.8, 0.8, 1.0)         # plain surface
    COLOR_THICKNESS_LOW  = (0.5, 0.5, 0.5, 1.0)         # thickness colors: on the chord line (LE, TE)
    COLOR_THICKNESS_HIGH = (0.8, 0.8, 0.8, 1.0)         #    highest point of a profile side
    COLOR_CONTOUR        = (0.6, 0.6, 0.6, 0.8)         # thin antialiased silhouette edges

    def __init__(self, *args, **kwargs):
        """Create a surface artist colored by thickness."""
        self._show_thickness = True
        super().__init__(*args, **kwargs)


    @property
    def show_thickness(self) -> bool:
        """Whether the surface is colored by the local profile height."""
        return self._show_thickness


    def set_show_thickness(self, value: bool) -> None:
        """Set whether the surface is colored by the local profile height."""
        self._show_thickness = bool(value)
        self.refresh()


    def _plot(self) -> None:
        wing_3d = self.wing_3d
        vertices, faces, nodes = self._shading_mesh(wing_3d)
        vertices = self._right(vertices)

        if self.show_mirrored:                          # left half: mirrored, reversed winding - each half closed
            faces    = np.vstack((faces, faces[:, ::-1] + len(vertices)))
            vertices = np.vstack((vertices, self._left(vertices)))
            nodes    = np.concatenate((nodes, nodes))

        mesh_data = gl.MeshData (vertexes=vertices, faces=faces.astype(np.int32))
        if self.show_thickness:
            mesh_data.setVertexColors(self._thickness_colors(wing_3d)[nodes])

        item = gl.GLMeshItem(
            meshdata=mesh_data,
            smooth=True,
            shader=SHADER_LIT,
            color=self.COLOR_SURFACE,
            drawEdges=False,
            glOptions="opaque",
        )
        self._add_item(item)
        self._add_bounds(vertices)

        contour = self._right(self._contour_segments(wing_3d))
        if self.show_mirrored:
            contour = np.vstack((contour, self._left(contour)))
        self._add_item(gl.GLLinePlotItem(pos=contour, mode="lines", color=self.COLOR_CONTOUR,
                                         width=1.0, antialias=True, glOptions="translucent"))

        self.set_help_message("Drag to rotate, Scroll to zoom, Ctrl-Drag to pan")


    @staticmethod
    def _contour_segments(wing_3d: Wing_3d) -> np.ndarray:
        """Line segment end points of the silhouette edges - the smooth edge hides the jagged mesh border."""

        grid   = np.stack((wing_3d.x, wing_3d.y, wing_3d.z), axis=-1)

        lines = [wing_3d.le_line(), wing_3d.te_line(),
                 np.vstack((grid[0], grid[0, :1])), np.vstack((grid[-1], grid[-1, :1]))]
        return np.concatenate([np.stack((line[:-1], line[1:]), axis=1).reshape(-1, 3) for line in lines])


    @staticmethod
    def _shading_mesh(wing_3d: Wing_3d) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
        """
        Vertices, faces and the source mesh node of each vertex of the closed half wing for
        smooth shading - trailing edge and caps get their own vertices. Smooth shading averages
        the (area weighted) normals of all faces at a vertex, so shared vertices would round
        the sharp edges at root, tip and trailing edge.
        """
        groups      = wing_3d.face_groups
        parts_nodes = [np.arange(len(wing_3d.vertices))]
        parts_faces = [wing_3d.faces[groups["surface"]]]
        n_vertices  = len(wing_3d.vertices)

        for name in ("te", "tip_cap", "root_cap"):
            used, local_faces = np.unique(wing_3d.faces[groups[name]], return_inverse=True)
            parts_nodes.append(used)
            parts_faces.append(local_faces.reshape(-1, 3) + n_vertices)
            n_vertices += len(used)

        nodes = np.concatenate(parts_nodes)
        return wing_3d.vertices[nodes], np.vstack(parts_faces), nodes


    @classmethod
    def _thickness_colors(cls, wing_3d: Wing_3d) -> np.ndarray:
        """
        RGBA color of each mesh node (n_s * n_p, 4) by its local profile height - from the
        chord line (LE, TE) to the highest point of its profile side. Independent of twist and dihedral.
        """
        height    = np.abs(wing_3d.yn)
        i_le      = wing_3d.i_le
        upper_max = height[:, :i_le + 1].max(axis=1, keepdims=True)
        lower_max = height[:, i_le:].max(axis=1, keepdims=True)
        side_max  = np.where(np.arange(wing_3d.n_p) <= i_le, upper_max, lower_max)

        fraction  = (height / np.maximum(side_max, 1e-12)).reshape(-1, 1)
        low, high = np.array(cls.COLOR_THICKNESS_LOW), np.array(cls.COLOR_THICKNESS_HIGH)
        return (low + fraction * (high - low)).astype(np.float32)



class Wing_Mesh_Artist_3d(Wing_Artist_3d):
    """Paint the structured mesh lines of a Wing_3d - station profiles and spanwise lines."""

    def _plot(self) -> None:
        edges = self._right(self._wireframe_edges(self.wing_3d))
        if self.show_mirrored:
            edges = np.vstack((edges, self._left(edges)))

        item = gl.GLLinePlotItem(
            pos=edges,
            mode="lines",
            color=COLOR_BOX.getRgbF(),
            width=1.0,
            antialias=True,
            glOptions="opaque",
        )
        self._add_item(item)
        self._add_bounds(edges)


    @staticmethod
    def _wireframe_edges(wing_3d: Wing_3d) -> np.ndarray:
        """Line segment end points of the station profiles and the spanwise lines of the half wing."""
        grid = np.stack ((wing_3d.x, wing_3d.y, wing_3d.z), axis=-1)

        chord_edges = np.stack ((grid[:, :-1], grid[:, 1:]), axis=2).reshape (-1, 2, 3)
        te_edges    = np.stack ((grid[:, -1], grid[:, 0]), axis=1)
        span_edges  = np.stack ((grid[:-1], grid[1:]), axis=2).reshape (-1, 2, 3)
        return np.concatenate ((chord_edges, te_edges, span_edges), axis=0).reshape (-1, 3)



class Wing_Outline_Artist_3d(Wing_Artist_3d):
    """Paint leading/trailing edges and profile loops at real wing sections."""

    def _plot(self) -> None:

        wing_3d = self.wing_3d
        self._add_polyline(wing_3d.le_line(), COLOR_LE, width=2.0)
        self._add_polyline(wing_3d.te_line(), COLOR_LE, width=2.0)

        # plot colored wing sections

        airfoil_profiles = wing_3d.profile_lines()
        colors = random_colors (len(airfoil_profiles), h_start=0.4)

        for profile, color in zip(airfoil_profiles, colors):
            closed_profile = np.vstack ((profile, profile[0]))
            self._add_polyline(closed_profile, color, width=1.5)

        # plot airfoil names 

        font = QFont()
        font.setPointSize(Artist.SIZE_NORMAL)
        sections = wing_3d.sections
        use_nick = wing_3d.wing.airfoil_use_nick
        root_chord = wing_3d.stations_chord[0]

        index     = wing_3d.sections_station_index
        te_points = wing_3d.te_line()[index]
        te_points[:, 0] += 0.3 * root_chord         # gap behind the trailing edge
        te_points = self._right(te_points)

        for i, section in enumerate(sections):

            name = section.airfoil_nick_name if use_nick else section.airfoil.name

            label = gl.GLTextItem(pos=tuple(te_points[i]), text=name, color=colors[i], font=font,
                                  alignment=Qt.AlignmentFlag.AlignHCenter | Qt.AlignmentFlag.AlignBottom)
            self._add_item(label)


    def _add_polyline(self, points: np.ndarray, color, width: float) -> None:
        """Add a line of the right wing and, if mirrored, of the left wing."""
        color_rgba = QColor(color).getRgbF()
        right = self._right(points)
        lines = [right, self._left(right)] if self.show_mirrored else [right]

        for line in lines:
            item = gl.GLLinePlotItem(
                pos=line,
                mode="line_strip",
                color=color_rgba,
                width=width,
                antialias=True,
                glOptions=self.overlay_options(),
            )
            item.setDepthValue(1)
            self._add_item(item)
        self._add_bounds(np.concatenate(lines, axis=0))



class Wing_Name_Artist_3d(Wing_Artist_3d):
    """Paint the wing name as a flat decal above the upper surface close to the trailing edge of the right wing."""

    TEXT_COLOR = COLOR_SECTION.darker(140)
    HEIGHT     = 0.20                                   # text height relative to local chord
    SPAN_END   = 0.02                                   # right (outboard) end of text, relative to half span from root
    TE_GAP     = 0.04                                   # bottom of text to trailing edge, relative to local chord
    LIFT       = 0.004                                  # above the surface, relative to local chord
    IMAGE_PX   = 128                                    # text image height


    def __init__(self, *args, name_fn: Callable[[], str], **kwargs):
        """
        Args:
            name_fn: returns the text to print
        """
        self._name_fn = name_fn
        super().__init__(*args, **kwargs)


    def _text_image(self, text: str) -> np.ndarray:
        """RGBA image (h, w, 4) of text - dark on transparent."""
        font = QFont()
        font.setPixelSize(int(self.IMAGE_PX * 0.8))
        font.setBold(True)
        width  = QFontMetrics(font).horizontalAdvance(text) + self.IMAGE_PX // 4
        image  = QImage(width, self.IMAGE_PX, QImage.Format.Format_RGBA8888)
        image.fill(Qt.GlobalColor.transparent)

        painter = QPainter(image)
        painter.setRenderHint(QPainter.RenderHint.TextAntialiasing, True)
        painter.setFont(font)
        painter.setPen(self.TEXT_COLOR)
        painter.drawText(image.rect(), Qt.AlignmentFlag.AlignCenter, text)
        painter.end()

        pointer = image.constBits()
        pointer.setsize(image.sizeInBytes())
        rows = np.frombuffer(pointer, dtype=np.uint8).reshape(self.IMAGE_PX, image.bytesPerLine() // 4, 4)
        return rows[:, :width].copy()


    def _plot(self) -> None:
        text = self._name_fn()
        if not text:
            return

        wing_3d   = self.wing_3d
        s         = wing_3d.stations_s
        half_span = s[-1]
        i_c       = int(np.argmin(np.abs(s - self.SPAN_END * half_span)))
        s_end     = s[i_c]
        chord     = wing_3d.stations_chord[i_c]

        rows    = self._text_image(text)
        px_h, px_w = rows.shape[:2]
        height  = self.HEIGHT * chord
        width   = height * px_w / px_h
        if width > half_span - s_end:                   # long names: must stay on the wing
            width  = half_span - s_end
            height = width * px_h / px_w
        scale = height / px_h

        # decal plane through the upper surface at the footprint corners - follows dihedral, twist, sweep
        upper    = slice(0, wing_3d.i_le + 1)
        i_b      = int(np.argmin(np.abs(s - (s_end + width))))
        xn_low   = 1.0 - self.TE_GAP
        xn_high  = xn_low - height / chord

        def surface_point(i: int, xn_pos: float) -> np.ndarray:
            j = int(np.argmin(np.abs(wing_3d.xn[i, upper] - xn_pos)))
            return np.array([wing_3d.x[i, j], wing_3d.y[i, j], wing_3d.z[i, j]])

        p_low_a, p_high_a = surface_point(i_c, xn_low), surface_point(i_c, xn_high)
        p_low_b           = surface_point(i_b, xn_low)

        u_axis = p_low_b - p_low_a                      # text direction - along span
        u_axis /= np.linalg.norm(u_axis)
        normal = np.cross(u_axis, p_high_a - p_low_a)   # up, as the text top points to the leading edge
        normal /= np.linalg.norm(normal)
        v_axis = np.cross(normal, u_axis)

        # lift the plane above all surface points of the footprint
        in_span = (s >= s_end) & (s <= s_end + width)
        in_chord = (wing_3d.xn[:, upper] <= xn_low + 0.02) & (wing_3d.xn[:, upper] >= xn_high - 0.02)
        mask    = in_span[:, None] & in_chord
        points  = np.column_stack((wing_3d.x[:, upper][mask], wing_3d.y[:, upper][mask], wing_3d.z[:, upper][mask]))
        center  = (p_low_a + p_low_b) / 2 + v_axis * height / 2
        center  = center + normal * (np.max((points - center) @ normal) + self.LIFT * chord)

        # decal image: local x along u_axis, local y along v_axis (text top), origin at bottom left
        origin = self._right(center - scale * (px_w / 2 * u_axis + px_h / 2 * v_axis))
        matrix = pg.Transform3D(*(np.column_stack((scale * u_axis, scale * v_axis, normal, origin))).ravel(),
                                0.0, 0.0, 0.0, 1.0)

        data = np.ascontiguousarray(rows[::-1].transpose(1, 0, 2))      # (x, y, rgba), y upwards
        item = gl.GLImageItem(data, smooth=True)
        item.setTransform(matrix)
        item.setDepthValue(1)
        self._add_item(item)

        corners = self._right(np.array([center - u_axis * width / 2, center + u_axis * width / 2]))
        self._add_bounds(corners)



class Wing_STL_Artist_3d(Artist_3d):
    """Paint the triangles an Exporter_STL writes - shaded faces with their edges. Data object is the exporter."""

    COLOR_SURFACE = (0.3, 0.3, 0.3, 0.7)
    CLOSE_UP_SPAN = 0.8                                 # span of the root region, relative to the depth of the body

    def __init__(self, *args, **kwargs):
        self.n_faces = 0                                # number of triangles plotted
        self.root_bounds : np.ndarray | None = None     # bounds of the vertices close to the root
        super().__init__(*args, **kwargs)


    def _plot(self) -> None:
        vertices, faces = self.data_object.mesh()
        faces           = faces.astype(np.int32)
        self.n_faces    = len(faces)

        y_abs            = np.abs(vertices[:, 1])
        near_root        = vertices[y_abs <= y_abs.min() + self.CLOSE_UP_SPAN * np.ptp(vertices[:, 0])]
        self.root_bounds = np.array([near_root.min(axis=0), near_root.max(axis=0)])

        # faces pushed back - no z-fighting with the edges
        face_options = {GL.GL_DEPTH_TEST: True, GL.GL_BLEND: False, GL.GL_POLYGON_OFFSET_FILL: True,
                        'glPolygonOffset': (1.0, 1.0)}
        self._add_item(gl.GLMeshItem(
            meshdata=gl.MeshData(vertexes=vertices, faces=faces),
            smooth=False,
            shader=SHADER_LIT,
            color=self.COLOR_SURFACE,
            drawEdges=False,
            glOptions=face_options,
        ))

        edges = np.unique(np.sort(faces[:, [0, 1, 1, 2, 2, 0]].reshape(-1, 2), axis=1), axis=0)
        self._add_item(gl.GLLinePlotItem(
            pos=vertices[edges.ravel()],
            mode="lines",
            color=COLOR_BOX.getRgbF(),
            width=1.0,
            antialias=True,
            glOptions="opaque",
        ))
        self._add_bounds(vertices)



class Wing_Solid_Artist_3d(Artist_3d):
    """
    Paint the smooth closed solid of a Wing_Solid [mm] - shaded skins sampled from the fitted surfaces
    with the LE, TE and cap edges as contour. Data object is the built Wing_Solid (None: nothing to paint).

    Shows the right half or the full wing with its halves moved apart by the fuselage width - like the export.
    TE face, root and tip cap are colored to distinguish them from the skins.

    Optional with zebra stripes to check the smoothness. The normals are the exact ones of the surfaces,
    so the stripes don't depend on the triangles of the mesh. The colored faces are flat - they have no stripes.
    """

    COLOR_SURFACE = (0.8, 0.8, 0.8, 1.0)
    COLOR_FACES   = (1.0, 0.65, 0.3, 1.0)               # TE face and caps - bright, as they get no key light
    COLOR_CONTOUR = (0.6, 0.6, 0.6, 0.8)

    N_U           = 81                                  # chordwise points per side
    N_V           = 401                                 # spanwise points


    def __init__(self, *args, exporter_fn: Callable[[], Exporter_STEP] | None = None, **kwargs):
        """
        Args:
            exporter_fn: returns the Exporter_STEP with the settings of the full wing - None: right half only
        """
        self._exporter_fn = exporter_fn
        self._show_zebra  = False
        self._skin_items  : list = []                   # GLMeshItem of the skins of each half
        super().__init__(*args, **kwargs)


    @property
    def show_zebra(self) -> bool:
        """Show zebra stripes instead of the shaded surface."""
        return self._show_zebra


    def set_show_zebra(self, value: bool) -> None:
        """Switch the zebra stripes on or off."""
        self._show_zebra = bool(value)
        for item in self._skin_items:
            item.setShader(self._shader)


    @property
    def _shader(self) -> str:
        return SHADER_ZEBRA if self._show_zebra else SHADER_LIT


    @property
    def wing_solid(self) -> Wing_Solid:
        return self.data_object


    def _plot(self) -> None:
        u = (1.0 - np.cos(np.linspace(0.0, np.pi, self.N_U))) / 2.0        # cosine spacing like Wing_Solid.mesh
        v = (1.0 - np.cos(np.linspace(0.0, np.pi, self.N_V))) / 2.0

        fit   = self.wing_solid.fit
        upper = fit.upper.eval(u, v)
        lower = fit.lower.eval(u, v)
        vertices, faces, normals = self._shading_mesh(upper, lower, fit.upper.normals(u, v), -fit.lower.normals(u, v))

        contour = self._contour_segments(upper, lower)

        # right half - or both halves, the left one is mirrored

        exporter = self._exporter_fn() if self._exporter_fn is not None else None
        is_full  = exporter is not None and exporter.full_wing
        offset   = np.array([0.0, exporter.fuselage_width / 2.0 if is_full else 0.0, 0.0])

        n_skins  = 4 * (self.N_U - 1) * (self.N_V - 1)                      # triangles of the skins - they are the first

        self._skin_items = []
        for sign in (1.0, -1.0) if is_full else (1.0,):
            mirror    = np.array([1.0, sign, 1.0])
            points    = (vertices + offset) * mirror
            triangles = faces[:, ::int(sign)].astype(np.int32)              # left: reversed - outwards

            for is_skin in (True, False):
                item = gl.GLMeshItem(
                    meshdata=Mesh_Data_Normals(vertexes=points,
                                               faces=triangles[:n_skins] if is_skin else triangles[n_skins:],
                                               normals=normals * mirror),
                    smooth=True,
                    shader=self._shader if is_skin else SHADER_LIT,
                    color=self.COLOR_SURFACE if is_skin else self.COLOR_FACES,
                    drawEdges=False,
                    glOptions="opaque",
                )
                self._add_item(item)
                if is_skin:
                    self._skin_items.append(item)
            self._add_bounds(points)

            self._add_item(gl.GLLinePlotItem(pos=(contour + offset) * mirror, mode="lines",
                                             color=self.COLOR_CONTOUR, width=1.0, antialias=True,
                                             glOptions="translucent"))

        self.set_help_message("Drag to rotate, Scroll to zoom, Ctrl-Drag to pan")


    @staticmethod
    def _shading_mesh(upper: np.ndarray, lower: np.ndarray, normals_upper: np.ndarray,
                      normals_lower: np.ndarray) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
        """
        Vertices, faces and vertex normals of a closed panel for smooth shading - TE face and caps get their
        own vertices, so smooth shading doesn't round the sharp edges (see Wing_Surface_Artist_3d).
        The skins have the given normals. Relies on the vertex and triangle order of shell_mesh.
        """
        vertices, faces = shell_mesh(upper, lower)
        n_u, n_v = upper.shape[:2]
        n_skins  = 4 * (n_u - 1) * (n_v - 1)
        n_te     = 2 * (n_v - 1)
        n_cap    = 2 * n_u - 3
        ends     = np.cumsum([n_skins, n_te, n_cap, n_cap])

        parts_vertices = [vertices]
        parts_faces    = [faces[:n_skins]]
        parts_normals  = [normals_upper.reshape(-1, 3), normals_lower[1:].reshape(-1, 3)]
        n_vertices     = len(vertices)
        for i0, i1 in zip(ends[:-1], ends[1:]):                         # TE face, root cap, tip cap
            used, local_faces = np.unique(faces[i0:i1], return_inverse=True)
            local_faces = local_faces.reshape(-1, 3)
            parts_vertices.append(vertices[used])
            parts_faces.append(local_faces + n_vertices)
            n_vertices += len(used)

            # normals of the vertices - mean of their triangles weighted by area

            a, b, c = (vertices[used][local_faces[:, i]] for i in range(3))
            normals = np.zeros((len(used), 3))
            for i in range(3):
                np.add.at(normals, local_faces[:, i], np.cross(b - a, c - a))
            parts_normals.append(normals / np.maximum(np.linalg.norm(normals, axis=1), 1e-12)[:, None])

        return np.vstack(parts_vertices), np.vstack(parts_faces), np.vstack(parts_normals)


    @staticmethod
    def _contour_segments(upper: np.ndarray, lower: np.ndarray) -> np.ndarray:
        """Line segment end points of the LE, both TE edges and the root and tip outline of a panel."""
        lines = [upper[0], upper[-1], lower[-1]]
        for j in (0, -1):
            lines.append(np.vstack((upper[:, j], lower[::-1, j])))                      # LE - TE - LE
        return np.concatenate([np.stack((line[:-1], line[1:]), axis=1).reshape(-1, 3) for line in lines])



class FlowArrow_Artist_3d(Artist_3d):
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
    def chord(self) -> float:
        """Root chord [m] - the data object."""
        return self.data_object


    def _plot(self) -> None:
        opPoint = self._opPoint_fn() if self._opPoint_fn else None
        has_opPoint = is_valid_opPoint(opPoint)

        chord   = self.chord
        length  = self.LENGTH * chord
        alpha   = np.radians(opPoint.alpha if has_opPoint else 0.0)
        flow    = np.array([np.cos(alpha), 0.0, np.sin(alpha)])             # flow direction in the wing system
        tip     = -self.GAP * chord * flow                                  # ahead of root leading edge (origin)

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
