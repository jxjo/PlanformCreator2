"""
Tests of the 3D preview of Wing_Solid - see doc/Wing_Solid_design.md §8.4
"""

from pathlib import Path

import numpy as np
import pytest

from planformcreator2.model.wing        import Wing
from planformcreator2.model.wing_solid  import Wing_Solid
from planformcreator2.ui.pc2_artists_3d import Wing_Solid_Artist_3d, gl

pytestmark = pytest.mark.skipif (gl is None, reason="PyOpenGL not installed")


@pytest.fixture (scope="module")
def shading_mesh ():
    """Vertices, faces and normals of a wing with a small tip."""
    solid = Wing_Solid (Wing (str (Path (__file__).resolve ().parent / "test_solid" / "small_tip.pc2")))
    assert solid.build ()
    fit  = solid.panels[0].fit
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
