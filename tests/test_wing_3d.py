"""Tests for 3D wing geometry, topology, and its VLM mapping hook."""

import unittest
from collections import defaultdict
from types import SimpleNamespace

import numpy as np
from airfoileditor.model.geometry import Paneling

from planformcreator2.model.VLM_wing import VLM_Var
from planformcreator2.model.planform_mesh import stations_align_to_sections
from planformcreator2.model.wing import Wing
from planformcreator2.model.wing_3d import Wing_3d

from vlm_fixtures import TEMPLATE_PATH


def _assert_closed_and_oriented(test_case, vertices, faces):
    """Assert a triangular mesh is watertight and consistently oriented."""
    edge_directions = defaultdict(list)
    for face in faces:
        for start, end in ((face[0], face[1]), (face[1], face[2]), (face[2], face[0])):
            key = tuple(sorted((int(start), int(end))))
            edge_directions[key].append(1 if start < end else -1)

    for directions in edge_directions.values():
        test_case.assertEqual(len(directions), 2)
        test_case.assertEqual(sum(directions), 0)

    v0, v1, v2 = (vertices[faces[:, i]] for i in range(3))
    volume = np.einsum("ij,ij->i", v0, np.cross(v1, v2)).sum() / 6.0
    test_case.assertGreater(volume, 0.0)
    return volume



class TestWing3d(unittest.TestCase):

    def create_wing(self):
        return Wing(str(TEMPLATE_PATH))


    def test_stations_use_real_sections_and_ignore_paneling_side_effects(self):
        wing = self.create_wing()
        original_count = len(wing.planform.wingSections.without_for_panels)
        paneling_default = Paneling._nPanels

        mesh = wing.wing_3d

        self.assertIsNone(wing._vlm_wing)
        self.assertEqual(len(wing.planform.wingSections), original_count)
        self.assertEqual(Paneling._nPanels, paneling_default)
        self.assertLess(mesh.build_time, 0.05)
        self.assertEqual(mesh.stations_s[0], 0.0)
        self.assertAlmostEqual(mesh.stations_s[-1], wing.planform.span / 1000.0)
        self.assertTrue(np.all(np.diff(mesh.stations_s) > 0.0))
        for section in mesh.sections:
            self.assertAlmostEqual(mesh.stations_s[np.argmin(np.abs(mesh.stations_s - section.x / 1000.0))],
                                   section.x / 1000.0)

        wing.planform_mesh.create_mesh()
        mesh_after_paneling = Wing_3d(wing)
        np.testing.assert_array_equal(mesh.stations_s, mesh_after_paneling.stations_s)
        self.assertEqual(len(mesh.sections), original_count)


    def test_tip_is_not_cut_by_paneling_configuration(self):
        wing = self.create_wing()
        strategy = wing.planform_mesh.strategy_smooth
        strategy.set_cn_tip_min(0.5)

        mesh = wing.wing_3d

        self.assertAlmostEqual(mesh.stations_s[-1], wing.planform.span / 1000.0)


    def test_profiles_sample_defining_airfoils_on_the_station_grid(self):
        wing = self.create_wing()
        mesh = wing.wing_3d
        section_index = next(i for i, section in enumerate(mesh.sections) if section.defines_airfoil)
        section = mesh.sections[section_index]
        station = mesh.sections_station_index[section_index]
        upper, lower = section.airfoil.geo.upper, section.airfoil.geo.lower
        upper_y = np.interp(mesh.xn[station, mesh.i_le::-1], upper.x, upper.y)
        lower_y = np.interp(mesh.xn[station, mesh.i_le:], lower.x, lower.y)
        expected = np.concatenate((upper_y[::-1], lower_y[1:]))

        np.testing.assert_allclose(mesh.yn[station], expected, atol=1e-9)
        np.testing.assert_allclose(mesh.xn[:, mesh.i_le], 0.0)
        np.testing.assert_allclose(mesh.xn[:, 0], 1.0)
        np.testing.assert_allclose(mesh.xn[:, -1], 1.0)


    def test_chord_grid_is_bunched_at_le_only(self):
        mesh = self.create_wing().wing_3d
        grid = mesh.xn[0, mesh.i_le:]                               # lower side LE -> TE
        dx   = np.diff(grid)

        self.assertEqual(grid[0], 0.0)
        self.assertEqual(grid[-1], 1.0)
        self.assertTrue(np.all(dx > 0.0))
        self.assertLess(dx[0], dx[-1] / 5.0)                        # fine at the LE
        self.assertGreater(dx[-1], dx.max() * 0.8)                  # no bunching at the TE
        np.testing.assert_allclose(mesh.xn, np.broadcast_to(mesh.xn[0], mesh.xn.shape))


    def test_le_nodes_match_vlm_twist_and_dihedral_transforms(self):
        for geometry in ("twist", "dihedral"):
            with self.subTest(geometry=geometry):
                wing = self.create_wing()
                sections = wing.planform.wingSections
                if geometry == "twist":
                    sections[-1].set_twist(-3.0)
                else:
                    sections[0].set_dihedral(10.0)
                wing.vlm_wing_reset()
                mesh = wing.wing_3d
                vlm = wing.vlm_wing
                x_le_te = np.column_stack((mesh.stations_le_x,
                                           mesh.stations_le_x + mesh.stations_chord))
                expected = vlm.chord_points_3d(mesh.stations_s, x_le_te, twisted=True)
                actual = (mesh.x[:, mesh.i_le], mesh.y[:, mesh.i_le], mesh.z[:, mesh.i_le])
                for actual_axis, expected_axis in zip(actual, expected, strict=True):
                    np.testing.assert_allclose(actual_axis, expected_axis[:, 0], atol=1e-9)


    def test_dihedral_mapping_reaches_tip_and_bisects_breaks(self):
        wing = self.create_wing()
        sections = wing.planform.wingSections
        sections[0].set_dihedral(10.0)
        sections[1].set_dihedral(-4.0)
        wing.vlm_wing_reset()
        mesh = wing.wing_3d
        _, z_tip = sections.span_to_yz_3d(np.array([wing.planform.span]))

        self.assertGreater(mesh.stations_z[-1], 0.0)
        self.assertAlmostEqual(mesh.stations_z[-1], z_tip[0] / 1000.0)
        self.assertAlmostEqual(mesh.stations_s[mesh.sections_station_index[1]],
                               sections[1].x / 1000.0)
        np.testing.assert_array_equal(mesh.y[0], np.zeros(mesh.n_p))
        self.assertAlmostEqual(sections.dihedral_gamma_at(np.array([sections[1].x]))[0],
                               np.radians(3.0))


    def test_half_and_mirrored_meshes_are_closed_and_outward(self):
        wing = self.create_wing()
        sections = wing.planform.wingSections
        sections[0].set_dihedral(10.0)
        sections[-1].set_twist(-3.0)
        wing.vlm_wing_reset()
        mesh = wing.wing_3d

        faces = mesh.faces
        self.assertTrue(np.all(faces >= 0))
        self.assertTrue(np.all(faces < len(mesh.vertices)))
        self.assertTrue(np.all(faces[:, 0] != faces[:, 1]))
        self.assertTrue(np.all(faces[:, 1] != faces[:, 2]))
        self.assertTrue(np.all(faces[:, 2] != faces[:, 0]))

        previous = 0
        for group in ("surface", "te", "tip_cap", "root_cap"):
            group_slice = mesh.face_groups[group]
            self.assertEqual(group_slice.start, previous)
            previous = group_slice.stop
        self.assertEqual(previous, len(mesh.faces))

        half_volume = _assert_closed_and_oriented(self, mesh.vertices, mesh.faces)
        vertices, faces = mesh.triangles(mirrored=True)
        self.assertTrue(np.all(faces >= 0))
        self.assertTrue(np.all(faces < len(vertices)))
        self.assertFalse(np.any((faces >= len(mesh.vertices)) & (faces < len(mesh.vertices) + mesh.n_p)))
        full_volume = _assert_closed_and_oriented(self, vertices, faces)
        self.assertAlmostEqual(full_volume, 2.0 * half_volume, delta=abs(half_volume) * 1e-9)


    def test_requested_resolution_is_supported(self):
        wing = self.create_wing()
        mesh = Wing_3d(wing, n_stations_span=80, n_points_side=51)

        self.assertEqual(mesh.n_p, 101)
        self.assertGreaterEqual(mesh.n_s, 81)
        _assert_closed_and_oriented(self, mesh.vertices, mesh.faces)


    def test_cache_resets_with_vlm_and_airfoil_changes(self):
        wing = self.create_wing()
        _ = wing.wing_3d
        wing.vlm_wing_reset()
        self.assertIsNone(wing._wing_3d)

        _ = wing.wing_3d
        wing.handle_airfoil_change()
        self.assertIsNone(wing._wing_3d)


    def test_stripe_values_interpolate_to_mesh_stripes(self):
        wing = self.create_wing()
        mesh = wing.wing_3d
        vlm = wing.vlm_wing
        values = np.arange(len(vlm.stripes_y), dtype=float)
        op_point = SimpleNamespace(aero_results={VLM_Var.CL: values})

        actual = mesh.stripe_values(op_point, VLM_Var.CL)
        expected = np.interp(mesh.stripes_s, vlm.stripes_y, values,
                             left=values[0], right=np.nan)

        np.testing.assert_allclose(actual, expected, equal_nan=True)
        self.assertEqual(actual.shape, (mesh.n_s - 1,))


    def test_fixed_and_duplicate_rubber_band_anchors(self):
        cosine = (1.0 - np.cos(np.linspace(0.0, np.pi, 31))) / 2.0
        anchors = np.array([0.0, 0.68, 0.68, 1.0])

        aligned = stations_align_to_sections(cosine, anchors, indices=np.array([0, 20, 21, 30]))

        np.testing.assert_allclose(aligned[[0, 20, 21, 30]], anchors)
        self.assertTrue(np.all(np.diff(aligned) >= 0.0))
        self.assertFalse(np.any(np.isnan(aligned)))


    def test_face_builder_is_closed_for_duplicate_station_rows(self):
        faces, groups = Wing_3d._closed_grid_faces(n_s=4, n_points_side=3)
        stations = np.array([0.0, 1.0, 1.0, 2.0])
        profile_x = np.array([1.0, 0.5, 0.0, 0.5, 1.0])
        profile_z = np.array([0.0, 0.1, 0.0, -0.1, 0.0])
        vertices = np.array([(x, y, z)
                             for y in stations for x, z in zip(profile_x, profile_z, strict=True)])

        self.assertEqual(groups["surface"].start, 0)
        _assert_closed_and_oriented(self, vertices, faces)


if __name__ == "__main__":
    unittest.main()
