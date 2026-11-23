import unittest
from types import SimpleNamespace

from airfoileditor.model.polar_set import Polar, Polar_Definition
from planformcreator2.model.VLM_wing import VLM_Polar



class TestVLMPolarMatching(unittest.TestCase):

    def setUp(self):
        self.root = Polar_Definition()
        self.root.set_re(490000.0)
        self.polar = object.__new__(VLM_Polar)
        self.polar._root_polar_def = self.root
        self.candidate = Polar(None, self.root, re_scale=.1)
        self.polar_set = SimpleNamespace(
            polars_VLM=[self.candidate], polars_normal=[self.candidate])


    def test_scaled_rounding_boundary_is_inclusive(self):
        self.assertEqual(self.candidate.re, 49000.0)
        self.candidate.set_re(24500.0)
        for is_vlm in (False, True):
            with self.subTest(is_vlm=is_vlm):
                self.assertIs(self.polar._get_matching_polar(
                    self.polar_set, 25000.0, is_vlm, .1), self.candidate)


    def test_outside_rounding_allowance_is_rejected(self):
        self.candidate.set_re(24499.0)
        for is_vlm in (False, True):
            with self.subTest(is_vlm=is_vlm):
                self.assertIsNone(self.polar._get_matching_polar(
                    self.polar_set, 25000.0, is_vlm, .1))


    def test_tolerance_is_not_rounded_up(self):
        self.candidate.set_re(48000.0)
        self.assertIsNone(self.polar._get_matching_polar(
            self.polar_set, 49000.0, True, 1.0))
        self.candidate.set_re(99000.0)
        self.assertIs(self.polar._get_matching_polar(
            self.polar_set, 101000.0, True, 1.0), self.candidate)
        self.candidate.set_re(98979.0)
        self.assertIsNone(self.polar._get_matching_polar(
            self.polar_set, 101000.0, True, 1.0))


    def test_scaled_generation_uses_50k_boundary(self):
        for target_re, expected_re in ((49000.0, 49000.0), (49999.0, 50000.0),
                                       (50000.0, 50000.0), (51000.0, 52000.0)):
            with self.subTest(target_re=target_re):
                self.root.set_re(target_re * 10)
                self.assertEqual(Polar(None, self.root, re_scale=.1).re, expected_re)


    def test_upper_matching_limit_is_absolute(self):
        for candidate_re, expected_match in ((25500.0, True), (25501.0, False),
                                             (51000.0, True), (51001.0, False)):
            target_re = 25000.0 if candidate_re < 50000.0 else 50000.0
            self.candidate.set_re(candidate_re)
            for is_vlm in (False, True):
                with self.subTest(candidate_re=candidate_re, is_vlm=is_vlm):
                    result = self.polar._get_matching_polar(
                        self.polar_set, target_re, is_vlm, .1)
                    self.assertIs(result, self.candidate if expected_match else None)