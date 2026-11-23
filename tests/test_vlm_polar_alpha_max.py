import unittest
from types import SimpleNamespace
from unittest.mock import patch

from planformcreator2.model.VLM_wing import VLM_Polar



class TestVLMPolarAlphaMax(unittest.TestCase):

    def setUp(self):
        self.limit = 10.13
        self.lower_limit = -2.0
        self.error_alpha = None
        self.evaluated = []
        self.polar = object.__new__(VLM_Polar)
        self.polar._root_polar_def = None
        self.polar._vtas = 25.0
        self.polar._opPoints_dict = {}
        self.polar._is_polar_generated = False
        self.ready = patch.object(VLM_Polar, 'is_ready', new=property(lambda polar: True))
        self.ready.start()
        self.addCleanup(self.ready.stop)
        self.constructor = patch('planformcreator2.model.VLM_wing.VLM_OpPoint', side_effect=self.make_point)
        self.constructor.start()
        self.addCleanup(self.constructor.stop)


    def make_point(self, polar, alpha):
        self.evaluated.append(alpha)
        return SimpleNamespace(
            alpha=alpha, cl_max_reached=alpha < self.lower_limit or alpha > self.limit,
            cl_max_almost_reached=alpha > 9.0, has_vlm_error=alpha == self.error_alpha)


    def assert_boundary(self, point, precision=.10):
        self.assertIsNotNone(point)
        self.assertFalse(point.cl_max_reached)
        self.assertLessEqual(point.alpha, self.limit)
        upper = min(alpha for alpha in self.evaluated if alpha > self.limit)
        self.assertLessEqual(upper - point.alpha, precision + 1e-9)
        self.assertTrue(all(not point.cl_max_reached for point in self.polar.opPoints))


    def test_supplied_bracket_returns_valid_boundary(self):
        low_point = self.polar.opPoint_at(10.0)
        high_point = self.polar.opPoint_at(10.25)
        with patch.object(self.polar, 'opPoint_at', wraps=self.polar.opPoint_at) as lookup:
            point = self.polar._find_alpha_max(low_point, high_point)
        self.assertTrue(all(10.0 < call.args[0] < 10.25 for call in lookup.call_args_list))
        self.assert_boundary(point)
        self.assertGreater(point.alpha, 10.0)
        self.assertEqual(self.evaluated.count(10.25), 1)


    def test_ui_lookup_discovers_actual_limit(self):
        self.assert_boundary(self.polar.opPoint_at_alpha_max())


    def test_generation_refines_past_warning_and_skips_initial_lower_limit(self):
        self.polar.generate_polar()
        self.assert_boundary(self.polar.opPoints[-1])
        self.assertEqual(self.evaluated.count(10.25), 1)
        self.assertTrue(self.polar._is_polar_generated)
        evaluated = list(self.evaluated)
        self.polar.generate_polar()
        self.assertEqual(self.evaluated, evaluated)


    def test_generation_honors_scan_cap_without_crossing(self):
        self.polar.generate_polar(alpha_start=9.0, alpha_max=10.0)
        self.assertEqual(self.evaluated, [9.0, 9.25, 9.5, 9.75])
        self.assertTrue(self.polar._is_polar_generated)


    def test_exact_threshold_remains_valid(self):
        self.limit = 10.0
        self.assert_boundary(self.polar._find_alpha_max(
            self.polar.opPoint_at(10.0), self.polar.opPoint_at(10.25)))


    def test_minimum_precision_respects_cache_rounding(self):
        self.limit = 10.005
        self.assert_boundary(self.polar._find_alpha_max(
            self.polar.opPoint_at(10.0), self.polar.opPoint_at(10.02), precision=.01), precision=.01)


    def test_absent_bracket_returns_none(self):
        self.limit = 40.0
        self.assertIsNone(self.polar._find_alpha_max())
        self.lower_limit = 50.0
        self.assertIsNone(self.polar._find_alpha_max())


    def test_invalid_arguments_are_rejected(self):
        for arguments in ({'low_point': self.polar.opPoint_at(10.0)},
                  {'precision': .001}, {'precision': float('nan')},
                  {'low_point': self.polar.opPoint_at(11.0),
                   'high_point': self.polar.opPoint_at(10.0)},
                  {'low_point': self.polar.opPoint_at(9.0),
                   'high_point': self.polar.opPoint_at(10.0)}):
            with self.subTest(arguments=arguments), self.assertRaises(ValueError):
                self.polar._find_alpha_max(**arguments)


    def test_vlm_error_is_not_a_stall_boundary(self):
        self.error_alpha = 10.12
        self.assertIsNone(self.polar._find_alpha_max(
            self.polar.opPoint_at(10.0), self.polar.opPoint_at(10.25)))
        self.error_alpha = 9.5
        self.polar.generate_polar(alpha_start=9.0)
        self.assertFalse(self.polar._is_polar_generated)
        self.assertNotIn(9.5, self.polar._opPoints_dict)


    def test_missing_point_aborts_search_and_generation(self):
        with patch.object(self.polar, 'opPoint_at', return_value=None):
            self.assertIsNone(self.polar._find_alpha_max())
            self.polar.generate_polar()
        self.assertFalse(self.polar._is_polar_generated)


    def test_not_ready_does_not_start_search_or_generation(self):
        with patch.object(VLM_Polar, 'is_ready', new=property(lambda polar: False)):
            self.assertIsNone(self.polar.opPoint_at_alpha_max())
            self.polar.generate_polar()
        self.assertEqual(self.evaluated, [])
        self.assertFalse(self.polar._is_polar_generated)