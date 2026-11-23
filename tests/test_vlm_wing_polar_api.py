import unittest
from types import SimpleNamespace
from unittest.mock import Mock

from airfoileditor.model.polar_set import Polar_Definition, polarType, re_from_v, re_sqrt_from_load
from planformcreator2.model.VLM_wing import VLM_Wing, VLM_Polar



class TestVLMWingPolarApi (unittest.TestCase):

    ROOT_CHORD_MM = 1000.0          # 1.0 m - a round number keeps expected values simple

    def setUp (self):
        self.vlm_wing = object.__new__ (VLM_Wing)
        self.vlm_wing._sections = [SimpleNamespace (c=self.ROOT_CHORD_MM)]
        self.vlm_wing._sections_chord = None
        self.vlm_wing._polars = []
        self.vlm_wing._wing = SimpleNamespace (
            planform=SimpleNamespace (wingSections=SimpleNamespace (refresh_polar_sets=Mock ())))

        self.template = Polar_Definition ()
        self.template.set_ncrit (9.0)


    def test_polar_T1_at_derives_re_from_vtas (self):
        vlm_polar = self.vlm_wing.polar_T1_at (20.0, self.template)

        expected_re = re_from_v (20.0, 1.0, round_to=1000)
        self.assertEqual (vlm_polar._root_polar_def.type, polarType.T1)
        self.assertEqual (vlm_polar._root_polar_def.re, expected_re)
        self.assertEqual (vlm_polar._root_polar_def.ncrit, 9.0)          # template settings preserved
        self.assertTrue  (vlm_polar.is_T1)
        self.assertFalse (vlm_polar.is_T2)


    def test_polar_T2_at_derives_re_sqrt_cl_from_wing_load (self):
        vlm_polar = self.vlm_wing.polar_T2_at (0.05, self.template)

        expected_re = re_sqrt_from_load (0.05, 1.0, round_to=1000)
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

        self.assertEqual (vlm_polar.name, "T2-8.0")           # round-tripped through Re*sqrt(cl)


    def test_is_T1_is_T2_fall_back_gracefully_when_root_polar_def_is_unset (self):
        # mirrors a common lightweight test stub pattern used elsewhere in the suite:
        # object.__new__(VLM_Polar) with only _root_polar_def set (possibly to None)
        stub = object.__new__ (VLM_Polar)
        stub._root_polar_def = None

        self.assertTrue  (stub.is_T1)                    # defaults to T1 when unknown
        self.assertFalse (stub.is_T2)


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
        self.assertEqual (vlm_polar._root_polar_def.re, 200_777.0)


    def test_polar_at_and_polar_T1_at_share_the_same_cache_entry_for_the_implied_vtas (self):
        from airfoileditor.model.polar_set import v_from_re

        root_polar_def = Polar_Definition ()
        root_polar_def.set_re (400_000.0)

        via_polar_at = self.vlm_wing.polar_at (root_polar_def)

        vtas = v_from_re (400_000.0, 1.0, round_dec=None)                       # exact inverse
        via_polar_T1_at = self.vlm_wing.polar_T1_at (vtas, root_polar_def, round_to=None)

        self.assertIs (via_polar_at, via_polar_T1_at)


    def test_repeated_calls_reuse_the_cached_vlm_polar (self):
        first  = self.vlm_wing.polar_T1_at (20.0, self.template)
        second = self.vlm_wing.polar_T1_at (20.0, self.template)

        self.assertIs (first, second)
        self.assertEqual (len (self.vlm_wing._polars), 1)
