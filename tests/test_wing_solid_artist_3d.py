"""
Tests of the 3D preview of Wing_Solid - see doc/Wing_Solid_design.md §8.4
"""

from pathlib import Path
from types import SimpleNamespace
from unittest import mock

import numpy as np
import pytest

from planformcreator2.model.wing        import Wing
from planformcreator2.model.wing_solid  import Wing_Solid
from planformcreator2.model.wing_solid_geometry import mesh_volume
from planformcreator2.ui.pc2_artists_3d import Wing_Solid_Artist_3d, gl

pytestmark = pytest.mark.skipif (gl is None, reason="PyOpenGL not installed")


@pytest.fixture (scope="module")
def solid ():
    """Solid of a wing with a small tip."""
    solid = Wing_Solid (Wing (str (Path (__file__).resolve ().parent / "test_solid" / "small_tip.pc2")))
    assert solid.build ()
    return solid


@pytest.fixture (scope="module")
def shading_mesh (solid):
    """Vertices, faces and normals of the solid."""
    fit  = solid.fit
    u, w = np.linspace (0.0, 1.0, 21), np.linspace (0.0, 1.0, 41)
    return Wing_Solid_Artist_3d._shading_mesh (fit.upper.eval (u, w), fit.lower.eval (u, w),
                                               fit.upper.normals (u, w), -fit.lower.normals (u, w))


def test_normals_point_outwards (shading_mesh):
    vertices, faces, normals = shading_mesh
    assert len (normals) == len (vertices)
    assert np.allclose (np.linalg.norm (normals, axis=1), 1.0)

    a, b, c  = (vertices[faces[:, i]] for i in range (3))
    triangle = np.cross (b - a, c - a)
    area     = np.linalg.norm (triangle, axis=1)
    inner    = area > 1e-3 * area.max ()                                # without the slivers at LE and tip
    cos      = np.einsum ("ij,ij->i", triangle, normals[faces].mean (axis=1))[inner] / area[inner]
    assert cos.min () > 0.5


def test_mesh_data_uses_given_normals (shading_mesh):
    from planformcreator2.ui.pc2_artists_3d import Mesh_Data_Normals

    vertices, faces, normals = shading_mesh
    mesh_data = Mesh_Data_Normals (vertexes=vertices, faces=faces.astype (np.int32), normals=normals)
    assert np.allclose (mesh_data.vertexNormals (), normals, atol=1e-6)
    assert mesh_data.vertexNormals (indexed="faces").shape == (len (faces), 3, 3)


@pytest.mark.parametrize ("full_wing, width, n_halves, y_range", [(False, 0.0,  1, (0.0, 1000.0)),
                                                                  (True,  0.0,  2, (-1000.0, 1000.0)),
                                                                  (True,  60.0, 2, (-1030.0, 1030.0))])
def test_full_wing_with_fuselage_gap (solid, full_wing, width, n_halves, y_range):
    """The halves are shown like they are exported - the left one is mirrored with its faces still outwards"""
    exporter = SimpleNamespace (full_wing=full_wing, fuselage_width=width)
    item     = mock.Mock (wing_solid=solid)
    meshes   = []
    with (mock.patch.object (gl, "GLMeshItem", side_effect=lambda **kwargs: meshes.append (kwargs["meshdata"]) or mock.Mock ()),
          mock.patch.object (gl, "GLLinePlotItem")):
        artist = Wing_Solid_Artist_3d (item, lambda: solid, exporter_fn=lambda: exporter)
        artist.clear ()
        artist._plot ()

    assert len (meshes) == 2 * n_halves                                 # skins and colored faces of each half
    assert np.allclose (artist._bounds[:, 1], y_range, atol=0.01)
    for skins, flat in zip (meshes[::2], meshes[1::2]):
        faces = np.vstack ((skins.faces (), flat.faces ()))
        assert mesh_volume (skins.vertexes (), faces) == pytest.approx (solid.volume, rel=1e-3)
    for mesh in meshes:
        corners = mesh.vertexes ()[mesh.faces ()]
        normals = np.cross (corners[:, 1] - corners[:, 0], corners[:, 2] - corners[:, 0])
        assert np.einsum ("ij,ij->", normals, mesh.vertexNormals ()[mesh.faces ()].mean (axis=1)) > 0.0


def test_contour_has_no_line_across_the_caps (solid):
    """The outline of root and tip follows the airfoil - there is no segment from LE to TE"""
    u, v     = np.linspace (0.0, 1.0, 21), np.linspace (0.0, 1.0, 41)
    segments = Wing_Solid_Artist_3d._contour_segments (solid.fit.upper.eval (u, v), solid.fit.lower.eval (u, v)).reshape (-1, 2, 3)
    at_root  = segments[(np.abs (segments[:, :, 1]) < 1e-9).all (axis=1)]
    chord    = np.ptp (at_root[:, :, 0])
    assert len (at_root) == 41                                          # 20 of each side and the TE
    assert np.abs (np.diff (at_root[:, :, 0], axis=1)).max () < 0.2 * chord
