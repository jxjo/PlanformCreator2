"""
Tests for VLM_Wing's public polar-construction API: polar_T1_at / polar_T2_at / polar_at.
"""

import unittest

import numpy as np
from airfoileditor.model.polar_set import (Polar_Definition, polarType,
                                            re_from_v, re_sqrt_from_load, v_from_re)
from planformcreator2.model.VLM_wing import VLM_Polar, VLM_Wing

from vlm_fixtures import NEURALFOIL_TEMPLATE, real_vlm_wing


ROOT_CHORD_M = 0.2          # templates/Trapezoid.pc2's root chord



class TestVLMWingPolarApi (unittest.TestCase):

    def setUp (self):
        self.vlm_wing = real_vlm_wing ()
        self.template = NEURALFOIL_TEMPLATE.as_copy ()
        self.template.set_ncrit (9.0)


    def test_aerodynamic_reference_properties_use_projected_area (self):
        wing = self.vlm_wing
        projected_area = wing._wing.planform.calc_area() * 2.0 / 1_000_000.0
        span_3d = wing._wing.planform.span * 2.0 / 1000.0

        self.assertAlmostEqual (wing.wing_area_projected, projected_area)
        self.assertAlmostEqual (wing.wing_area_3d, projected_area)
        self.assertAlmostEqual (wing.wing_area_3d, projected_area)
        self.assertAlmostEqual (wing.wing_span_3d, span_3d)
        self.assertAlmostEqual (wing.wing_span_projected, span_3d)
        self.assertAlmostEqual (
            wing.wing_ar_projected, wing.wing_span_projected**2 / projected_area)
        self.assertAlmostEqual (
            wing.wing_loading, wing._wing.mass * 9.80665 / projected_area)


    def test_wing_flight_speed_defaults_and_updates (self):
        wing = self.vlm_wing._wing

        self.assertEqual (wing.flight_speed, 25.0)

        wing.set_flight_speed (33.4)
        self.assertEqual (wing.flight_speed, 33.4)

        wing.set_flight_speed (-1.0)
        self.assertEqual (wing.flight_speed, 0.1)


    def test_wing_flight_speed_is_saved (self):
        wing = self.vlm_wing._wing
        wing.set_flight_speed (31.7)

        saved = wing._save ()

        self.assertEqual (saved.get ("flight_speed"), 31.7)


    def test_stripes_twist_interpolates_from_defining_wing_sections (self):
        wing = self.vlm_wing._wing
        sections = wing.planform.wingSections
        sections[1].set_twist (4.0)
        sections[-1].set_twist (-2.0)
        wing.vlm_wing_reset ()
        vlm_wing = wing.vlm_wing

        expected = np.array ([sections.twist_at (y * 1000.0)
                              for y in vlm_wing.stripes_y])
        np.testing.assert_allclose (vlm_wing.stripes_twist, expected)
        self.assertIs (vlm_wing.stripes_twist, vlm_wing.stripes_twist)


    def test_span_to_yz_3d_preserves_master_planform_positions (self):
        positions = np.array ([0.0, 0.25, 0.5, 0.75, 1.0])

        y, z = self.vlm_wing._span_to_yz_3d (positions)

        np.testing.assert_allclose (y, positions)
        np.testing.assert_array_equal (z, np.zeros_like (positions))


    def test_span_to_yz_3d_handles_positive_dihedral (self):
        self.vlm_wing._wing.planform.wingSections[0].set_dihedral (30.0)
        positions = np.array ([0.0, 0.25, 0.75, 1.0])

        y, z = self.vlm_wing._span_to_yz_3d (positions)

        np.testing.assert_allclose (y, positions * np.cos (np.radians (30.0)))
        np.testing.assert_allclose (z, positions * 0.5, atol=1e-12)


    def test_span_to_yz_3d_changes_direction_at_defining_section (self):
        sections = self.vlm_wing._wing.planform.wingSections
        sections[0].set_dihedral (30.0)
        sections[1].set_dihedral (-30.0)
        positions = np.array ([0.0, 0.25, 0.5, 0.75, 1.0])

        y, z = self.vlm_wing._span_to_yz_3d (positions)

        np.testing.assert_allclose (y, positions * np.cos (np.radians (30.0)))
        np.testing.assert_allclose (z, [0.0, 0.125, 0.25, 0.125, 0.0], atol=1e-12)


    def test_span_to_yz_3d_integrates_breaks_between_input_positions (self):
        sections = self.vlm_wing._wing.planform.wingSections
        sections[0].set_dihedral (30.0)
        sections[1].set_dihedral (-30.0)
        sections.create_at (0.75, normed=True).set_dihedral (0.0)

        y, z = self.vlm_wing._span_to_yz_3d (np.array ([0.0, 1.0]))

        np.testing.assert_allclose (y, [0.0, 0.75 * np.cos (np.radians (30.0)) + 0.25])
        np.testing.assert_allclose (z, [0.0, 0.125], atol=1e-12)


    def test_span_to_yz_3d_rejects_invalid_positions (self):
        for position in (-0.01, 1.01, float ("nan"), float ("inf")):
            with self.subTest (position=position), self.assertRaises (ValueError):
                self.vlm_wing._span_to_yz_3d (np.array ([position]))


    def test_dihedral_panels_preserve_flat_geometry_at_zero_angle (self):
        wing = self.vlm_wing
        y_stations_3d, z_stations_3d = wing._span_to_yz_3d (wing.stations_y)
        stripes, distorted = wing._generate_panels (
            wing.stations_x, y_stations_3d, z_stations_3d)

        self.assertEqual (distorted, self.vlm_wing.has_distorted_panels)
        for flat_stripe, stripe in zip (self.vlm_wing.panels_by_stripe, stripes, strict=True):
            for flat_panel, panel in zip (flat_stripe, stripe, strict=True):
                for corner in ("p0", "p1", "p2", "p3"):
                    np.testing.assert_allclose (getattr (panel, corner), getattr (flat_panel, corner))


    def test_constructor_applies_dihedral_only_when_requested (self):
        wing = self.vlm_wing._wing
        wing.planform.wingSections[0].set_dihedral (30.0)

        flat_wing = VLM_Wing (wing)
        dihedral_wing = VLM_Wing (wing, apply_dihedral=True)

        flat_tip = flat_wing.panels_by_stripe[-1][0].p3
        tip = dihedral_wing.panels_by_stripe[-1][0].p3
        self.assertAlmostEqual (flat_tip[2], 0.0)
        self.assertGreater (tip[2], 0.0)
        y_edges = np.array (
            [stripe[0].p0[1] for stripe in dihedral_wing.panels_by_stripe] +
            [dihedral_wing.panels_by_stripe[-1][0].p3[1]])
        projected_area = np.sum (
            dihedral_wing.stripes_chord * np.diff (y_edges)) * 2.0
        span_projected = tip[1] * 2.0
        self.assertGreater (dihedral_wing.wing_area_3d, projected_area)
        self.assertAlmostEqual (dihedral_wing.wing_area_projected, projected_area)
        self.assertAlmostEqual (dihedral_wing.wing_span_projected, span_projected)
        self.assertAlmostEqual (
            dihedral_wing.wing_ar_projected, span_projected**2 / projected_area)
        np.testing.assert_allclose (dihedral_wing.stripes_width_y_3d, np.diff (y_edges))


    def test_wing_vlm_wing_applies_planform_dihedral (self):
        wing = self.vlm_wing._wing
        wing.planform.wingSections[0].set_dihedral (5.0)
        wing.vlm_wing_reset ()

        app_vlm_wing = wing.vlm_wing

        self.assertGreater (app_vlm_wing.panels_by_stripe[-1][0].p3[2], 0.0)


    def test_mesh_coordinates_untwisted_are_panel_corners (self):
        wing = self.vlm_wing._wing
        wing.planform.wingSections[0].set_dihedral (10.0)
        wing.planform.wingSections[-1].set_twist (-3.0)
        vlm_wing = VLM_Wing (wing, apply_dihedral=True)

        x, y, z = vlm_wing.mesh_coordinates ()

        for iy, stripe in enumerate (vlm_wing.panels_by_stripe):
            for ip, panel in enumerate (stripe):
                np.testing.assert_allclose (panel.p0, [x[iy, ip], y[iy, ip], z[iy, ip]])
                np.testing.assert_allclose (panel.p2, [x[iy+1, ip+1], y[iy+1, ip+1], z[iy+1, ip+1]])


    def test_mesh_coordinates_twisted_rotate_about_quarter_chord (self):
        wing = self.vlm_wing._wing
        wing.planform.wingSections[-1].set_twist (-3.0)
        vlm_wing = VLM_Wing (wing)

        x0, y0, z0 = vlm_wing.mesh_coordinates ()
        x, y, z = vlm_wing.mesh_coordinates (twisted=True)

        # root untwisted, tip washout: leading edge down, trailing edge up
        np.testing.assert_allclose ([x[0], z[0]], [x0[0], z0[0]], atol=1e-12)
        self.assertLess (z[-1, 0], 0.0)
        self.assertGreater (z[-1, -1], 0.0)

        # chord length is kept, quarter chord is the rotation axis
        chord0 = np.hypot (x0[-1, -1] - x0[-1, 0], z0[-1, -1] - z0[-1, 0])
        chord  = np.hypot (x[-1, -1] - x[-1, 0], z[-1, -1] - z[-1, 0])
        self.assertAlmostEqual (chord, chord0)
        self.assertAlmostEqual (np.degrees (np.arctan2 (z[-1, 0] - z[-1, -1], x[-1, -1] - x[-1, 0])), -3.0)

        x_c4 = x0[-1, 0] + 0.25 * (x0[-1, -1] - x0[-1, 0])
        dx = x[-1] - x_c4
        np.testing.assert_allclose (z[-1], -dx * np.tan (np.radians (-3.0)), atol=1e-12)
        np.testing.assert_allclose (y, y0)

    def test_dihedral_panels_join_at_section_break (self):
        wing = self.vlm_wing
        sections = wing._wing.planform.wingSections
        sections[0].set_dihedral (30.0)
        sections[1].set_dihedral (-30.0)

        y_stations_3d, z_stations_3d = wing._span_to_yz_3d (wing.stations_y)
        stripes, _ = wing._generate_panels (
            wing.stations_x, y_stations_3d, z_stations_3d)

        break_index = np.flatnonzero (np.isclose (wing.stations_y, 0.5))[0]
        expected_break = [0.5 * np.cos (np.radians (30.0)), 0.25]
        for inner, outer in zip (stripes[break_index - 1], stripes[break_index], strict=True):
            np.testing.assert_allclose (inner.p3[1:], expected_break)
            np.testing.assert_allclose (outer.p0, inner.p3)
            np.testing.assert_allclose (outer.p1, inner.p2)
            np.testing.assert_allclose (inner.N, [0.0, -0.5, np.cos (np.radians (30.0))])
            np.testing.assert_allclose (outer.N, [0.0, 0.5, np.cos (np.radians (30.0))])
        np.testing.assert_allclose (stripes[-1][0].p3[1:], [np.cos (np.radians (30.0)), 0.0], atol=1e-12)


    def test_stripe_positions_and_widths_stay_in_master_planform_with_dihedral (self):
        wing = self.vlm_wing
        sections = wing._wing.planform.wingSections
        sections[0].set_dihedral (30.0)
        sections[1].set_dihedral (-15.0)
        sections[1].set_twist (4.0)
        y_stations_3d, z_stations_3d = wing._span_to_yz_3d (wing.stations_y)
        wing._panels_by_stripe, _ = wing._generate_panels (
            wing.stations_x, y_stations_3d, z_stations_3d)

        expected_positions = (wing.stations_y[:-1] + wing.stations_y[1:]) / 2.0
        np.testing.assert_allclose (wing.stripes_y, expected_positions)
        np.testing.assert_allclose (wing.stripes_width, np.diff (wing.stations_y))
        np.testing.assert_allclose (wing.stripes_twist,
                                    [sections.twist_at (position * 1000.0) for position in expected_positions])
        physical_y = np.array ([stripe[0].offset_k[1] for stripe in wing.panels_by_stripe])
        self.assertFalse (np.allclose (physical_y, wing.stripes_y))


    def test_polar_T1_at_derives_re_from_vtas (self):
        vlm_polar = self.vlm_wing.polar_T1_at (20.0, self.template)

        expected_re = re_from_v (20.0, ROOT_CHORD_M, round_to=1000)
        self.assertEqual (vlm_polar._root_polar_def.type, polarType.T1)
        self.assertEqual (vlm_polar._root_polar_def.re, expected_re)
        self.assertEqual (vlm_polar._root_polar_def.ncrit, 9.0)          # template settings preserved
        self.assertTrue  (vlm_polar.is_T1)
        self.assertFalse (vlm_polar.is_T2)


    def test_polar_T2_at_derives_re_sqrt_cl_from_wing_load (self):
        vlm_polar = self.vlm_wing.polar_T2_at (8.0, self.template)

        expected_re = re_sqrt_from_load (8.0, ROOT_CHORD_M, round_to=1000)
        self.assertEqual (vlm_polar._root_polar_def.type, polarType.T2)
        self.assertEqual (vlm_polar._root_polar_def.re, expected_re)
        self.assertEqual (vlm_polar._root_polar_def.ncrit, 9.0)
        self.assertTrue  (vlm_polar.is_T2)
        self.assertFalse (vlm_polar.is_T1)


    def test_name_shows_vtas_for_a_t1_polar (self):
        vlm_polar = self.vlm_wing.polar_T1_at (20.0, self.template)

        self.assertEqual (vlm_polar.name, "T1-20.0")


    def test_name_shows_wing_load_for_a_t2_polar (self):
        vlm_polar = self.vlm_wing.polar_T2_at (8.0, self.template)       # 8.0 kg/m² - typical model wing load

        self.assertEqual (vlm_polar.name, "T2-80.0")


    def test_polar_at_uses_the_root_polar_def_as_is (self):
        root_polar_def = Polar_Definition ()
        root_polar_def.set_re (400_123.0)                      # deliberately not a round number

        vlm_polar = self.vlm_wing.polar_at (root_polar_def)

        self.assertEqual (vlm_polar._root_polar_def.type, polarType.T1)
        self.assertEqual (vlm_polar._root_polar_def.re, 400_123.0)


    def test_polar_at_uses_a_t2_root_polar_def_as_is (self):
        root_polar_def = Polar_Definition ({'type': 'T2', 're': 200_777.0})

        vlm_polar = self.vlm_wing.polar_at (root_polar_def)

        self.assertEqual (vlm_polar._root_polar_def.type, polarType.T2)


    def test_existing_polar_at_does_not_create_a_polar (self):
        root_polar_def = Polar_Definition ({'type': 'T2', 're': 200_777.0})

        self.assertIsNone (self.vlm_wing.existing_polar_at (root_polar_def))
        self.assertEqual (self.vlm_wing._polars, [])

        vlm_polar = self.vlm_wing.polar_at (root_polar_def)

        self.assertIs (self.vlm_wing.existing_polar_at (root_polar_def), vlm_polar)
        self.assertEqual (vlm_polar._root_polar_def.re, 200_777.0)


    def test_polar_at_and_polar_T1_at_share_the_same_cache_entry_for_the_implied_vtas (self):
        root_polar_def = Polar_Definition ()
        root_polar_def.set_re (400_000.0)

        via_polar_at = self.vlm_wing.polar_at (root_polar_def)

        vtas = v_from_re (400_000.0, ROOT_CHORD_M, round_dec=None)              # exact inverse
        via_polar_T1_at = self.vlm_wing.polar_T1_at (vtas, root_polar_def, round_to=None)

        self.assertIs (via_polar_at, via_polar_T1_at)


    def test_repeated_calls_reuse_the_cached_vlm_polar (self):
        first  = self.vlm_wing.polar_T1_at (20.0, self.template)
        second = self.vlm_wing.polar_T1_at (20.0, self.template)

        self.assertIs (first, second)
        self.assertEqual (len (self.vlm_wing._polars), 1)


    def test_is_T1_is_T2_fall_back_gracefully_when_root_polar_def_is_unset (self):
        # mirrors a common lightweight test stub pattern used elsewhere in the suite:
        # object.__new__(VLM_Polar) with only _root_polar_def set (possibly to None) -
        # the one case that genuinely can't be exercised through the real public API
        stub = object.__new__ (VLM_Polar)
        stub._root_polar_def = None

        self.assertTrue  (stub.is_T1)                    # defaults to T1 when unknown
        self.assertFalse (stub.is_T2)
