from __future__ import annotations

from typing import TYPE_CHECKING, Any, Callable

import numpy as np
from PyQt6.QtCore import QObject, pyqtSignal

try:                                                    # PyOpenGL may be missing - app runs without 3D view
    from OpenGL import GL
    from pyqtgraph import opengl as gl
    from pyqtgraph.opengl import shaders
except ImportError:
    GL = gl = shaders = None

if TYPE_CHECKING:
    from pyqtgraph.opengl import GLViewWidget
    from pyqtgraph.opengl.GLGraphicsItem import GLGraphicsItem
    from .diagram_3d import Diagram_Item_3D


SHADER_LIT       = "pc2Lit"                             # shader name for GLMeshItem(shader=...)
LIGHT_KEY        = (-1.0, 0.0, 0.5)                     # key light in world coordinates: from upstream (-x), grazing ~8°
LIGHT_KEY_SHARE  = 1.2                                  # share of the key light - high, as grazing light is weak
LIGHT_HEAD_SHARE = 0.3                                  # share of the head light from the camera
LIGHT_AMBIENT    = 0.2                                  # share of ambient light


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


if shaders is not None:
    _register_lit_shader ()



class Artist_3D(QObject):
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
