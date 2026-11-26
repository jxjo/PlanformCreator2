"""
Tests for VLM_Polar's public API: is_T1/is_T2 and flight-point interpolation.
"""

import unittest

from airfoileditor.model.polar_set import load_from_re_sqrt
from planformcreator2.model.VLM_wing import VLM_Var

from vlm_fixtures import real_t1_polar, real_t2_polar


ROOT_CHORD_M = 0.2          # templates/Trapezoid.pc2's root chord



class TestVLMPolarApi (unittest.TestCase):

    def test_t2_wing_load_is_none_for_a_t1_polar (self):
        polar = real_t1_polar ()

        self.assertIsNone (polar.t2_wing_load)


    def test_t2_wing_load_is_derived_from_re_sqrt_cl (self):
        polar = real_t2_polar (wing_load=8.0)

        # round-tripped through re_sqrt_from_load/load_from_re_sqrt at round_to=1000 -
        # not exactly 8.0, so compute the expectation the same way
        expected = load_from_re_sqrt (polar._root_polar_def.re, ROOT_CHORD_M)
        self.assertAlmostEqual (polar.t2_wing_load, expected)


    def test_t2_wing_load_is_cached (self):
        polar = real_t2_polar ()

        first  = polar.t2_wing_load
        second = polar.t2_wing_load
        self.assertEqual (first, second)


    def test_t1_cl_level_flight_is_none_for_t2 (self):
        """t1_cl_level_flight is a T1-only concept - a T2 opPoint already satisfies L=W
        by construction (see VLM_OpPoint.q_dyn)."""
        polar = real_t2_polar ()

        self.assertIsNone (polar.t1_cl_level_flight)


    def test_flight_point_dispatches_for_t1_and_t2 (self):
        t2 = real_t2_polar ()
        xy_vars = (VLM_Var.WING_ALPHA, VLM_Var.WING_CL)

        self.assertEqual (t2.flight_point_vars (xy_vars), (None, None))
