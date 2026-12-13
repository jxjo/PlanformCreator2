"""
Tests for VLM_Wing's public polar-construction API: polar_T1_at / polar_T2_at / polar_at.
"""

import unittest

import numpy as np
from airfoileditor.model.polar_set import (Polar_Definition, polarType,
                                            re_from_v, re_sqrt_from_load, v_from_re)
from planformcreator2.model.VLM_wing import VLM_Polar

from vlm_fixtures import NEURALFOIL_TEMPLATE, real_vlm_wing


ROOT_CHORD_M = 0.2          # templates/Trapezoid.pc2's root chord



class TestVLMWingPolarApi (unittest.TestCase):

    def setUp (self):
        self.vlm_wing = real_vlm_wing ()
        self.template = NEURALFOIL_TEMPLATE.as_copy ()
        self.template.set_ncrit (9.0)


    def test_aerodynamic_reference_properties_use_panel_area (self):
        span = self.vlm_wing._wing.planform.span * 2.0 / 1000.0
        panel_area = self.vlm_wing.wing_area_panels

        self.assertAlmostEqual (self.vlm_wing.wing_ar, span**2 / panel_area)
        self.assertAlmostEqual (
            self.vlm_wing.wing_loading,
            self.vlm_wing._wing.mass * 9.80665 / panel_area)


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
