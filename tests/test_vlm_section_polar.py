import unittest
import math
from types import SimpleNamespace
from unittest.mock import Mock

import numpy as np

from airfoileditor.model.polar_set import Polar, Polar_Definition, _compute_pre_stall_branch, var
from planformcreator2.model.VLM_wing import (
    T2_GRID_ALPHA_STEP, VLM_Polar, VLM_Section_Polar, RE_TOLERANCE)



def _make_vlm_polar(root_polar_def):
    vlm_polar = object.__new__(VLM_Polar)
    vlm_polar._root_polar_def = root_polar_def
    return vlm_polar


def _make_grid_polar(re, isLoaded=True, error=False):
    """Minimal stub supporting Polar_Interpolated.from_grid / ofVars, like a real T1 Polar."""
    alpha = np.array([-6, -5, -2, 0, 6, 11.2, 12.1])
    cl = np.array([-.4, -.5, 0, .2, .8, 1.24336, 1.2])
    polar = SimpleNamespace(
        re=re, isLoaded=isLoaded, error_occurred=error,
        error_reason='boom' if error else None,
        alpha=alpha, cl=cl, cd=.02 + .001 * alpha, cm=-.05 + .002 * alpha)
    polar._values = {var.ALPHA: polar.alpha, var.CL: polar.cl, var.CD: polar.cd, var.CM: polar.cm}
    polar._ofVar = lambda polar_var: Polar._ofVar(polar, polar_var)
    polar._pre_stall_branch = _compute_pre_stall_branch(polar)
    return polar



class TestVLMSectionPolarT1(unittest.TestCase):

    def setUp(self):
        self.root = Polar_Definition()
        self.root.set_re(400_000.0)
        self.vlm_polar = _make_vlm_polar(self.root)

        self.matching = Polar(None, self.root)                 # same re=400000, matches exactly
        self.polar_set = SimpleNamespace(
            polars_VLM=[], polars_normal=[self.matching],
            load_or_generate_polars=Mock(), ensure_polars_VLM=Mock())
        self.section = SimpleNamespace(
            cn=1.0, airfoil=SimpleNamespace(polarSet=self.polar_set), id='root')


    def test_finds_and_requests_loading_of_the_matching_polar(self):
        VLM_Section_Polar(self.vlm_polar, self.section)

        self.polar_set.load_or_generate_polars.assert_called_once_with(
            normal=True, VLM=False, only_polars=[self.matching])


    def test_is_ready_only_once_the_fixed_polar_is_loaded(self):
        section_polar = VLM_Section_Polar(self.vlm_polar, self.section)

        self.assertTrue(section_polar.is_generating)
        self.assertFalse(section_polar.is_ready)
        self.assertIsNone(section_polar.polar_at(123.0))

        self.matching._values = {var.ALPHA: np.array([1.0])}   # simulate loaded

        self.assertFalse(section_polar.is_generating)
        self.assertTrue(section_polar.is_ready)


    def test_polar_at_ignores_its_argument_and_returns_the_fixed_polar(self):
        section_polar = VLM_Section_Polar(self.vlm_polar, self.section)
        self.matching._values = {var.ALPHA: np.array([1.0])}

        self.assertIs(section_polar.polar_at(1.0), self.matching)
        self.assertIs(section_polar.polar_at(999_999.0), self.matching)


    def test_polar_at_wing_cl_ignores_cl_for_t1_same_as_polar_at(self):
        section_polar = VLM_Section_Polar(self.vlm_polar, self.section)
        self.matching._values = {var.ALPHA: np.array([1.0])}

        self.assertIs(section_polar.polar_at_wing_cl(0.5), self.matching)
        self.assertIs(section_polar.polar_at_wing_cl(-3.0), self.matching)


    def test_error_on_matching_polar_propagates(self):
        self.matching.set_error_reason("xfoil crashed")
        section_polar = VLM_Section_Polar(self.vlm_polar, self.section)

        self.assertEqual(section_polar.error_reason, "xfoil crashed")
        self.assertFalse(section_polar.is_ready)
        self.assertFalse(section_polar.is_generating)


    def test_no_matching_polar_sets_error_reason(self):
        self.polar_set.polars_normal = []                       # nothing matches
        section_polar = VLM_Section_Polar(self.vlm_polar, self.section)

        self.assertIn(f"\u00b1{RE_TOLERANCE:.0%}", section_polar.error_reason)
        self.assertFalse(section_polar.is_ready)
        self.polar_set.load_or_generate_polars.assert_not_called()


    def test_too_low_section_re_sets_error_reason(self):
        self.section.cn = 0.001                                  # 400000 * 0.001 = 400 <= 1000
        section_polar = VLM_Section_Polar(self.vlm_polar, self.section)

        self.assertIn("too low Re", section_polar.error_reason)


    def test_missing_polarset_sets_error_reason(self):
        self.section.airfoil.polarSet = None
        section_polar = VLM_Section_Polar(self.vlm_polar, self.section)

        self.assertIn("no polarSet", section_polar.error_reason)



class TestVLMSectionPolarT2(unittest.TestCase):

    def setUp(self):
        self.root = Polar_Definition({'type': 'T2', 're': 300_000.0})
        self.vlm_polar = _make_vlm_polar(self.root)


    @staticmethod
    def _polar_set(grid_polars):
        polar_set = Mock()
        polar_set.ensure_re_values = Mock(return_value=grid_polars)
        polar_set.load_or_generate_polars = Mock()
        return polar_set

    @staticmethod
    def _section(cn, polar_set):
        return SimpleNamespace(cn=cn, airfoil=SimpleNamespace(polarSet=polar_set), id='mid')


    def test_requires_cl_max_for_a_t2_root_definition(self):
        polar_set = self._polar_set([_make_grid_polar(100_000), _make_grid_polar(200_000)])
        section = self._section(1.0, polar_set)

        with self.assertRaises(ValueError):
            VLM_Section_Polar(self.vlm_polar, section, cl_max=None)


    def test_builds_a_t1_grid_template_scaled_by_section_cn(self):
        polar_set = self._polar_set([_make_grid_polar(100_000), _make_grid_polar(200_000)])
        section = self._section(0.5, polar_set)

        VLM_Section_Polar(self.vlm_polar, section, cl_max=1.3)

        template, re_values = polar_set.ensure_re_values.call_args.args
        self.assertEqual(template.type, "T1")                    # bracket polars are always T1, not T2
        self.assertEqual(template.specVar, var.ALPHA)
        self.assertEqual(template.valRange_step, T2_GRID_ALPHA_STEP)
        self.assertGreaterEqual(len(re_values), 2)
        self.assertEqual(re_values, sorted(re_values))

        polar_set.load_or_generate_polars.assert_called_once_with(
            normal=True, VLM=False, only_polars=polar_set.ensure_re_values.return_value)


    def test_t2_grid_alpha_step_reduces_sample_count(self):
        start, end, fine_step = Polar_Definition.VAL_RANGE_ALPHA
        fine_count = len(np.arange(start, end + fine_step, fine_step))
        coarse_count = len(np.arange(start, end + T2_GRID_ALPHA_STEP, T2_GRID_ALPHA_STEP))

        self.assertLess(coarse_count, fine_count)
        self.assertLessEqual(coarse_count / fine_count, 0.65)


    def test_is_vlm_grid_template_is_forced_transition_and_marked_vlm(self):
        """Grid polars must be flagged is_VLM_polar=True and VLM=True must be requested,
        otherwise Polar_Set._load_polars silently skips loading them (normal/VLM filter)."""
        polar_set = self._polar_set([_make_grid_polar(100_000), _make_grid_polar(200_000)])
        section = self._section(1.0, polar_set)

        VLM_Section_Polar(self.vlm_polar, section, is_vlm=True, cl_max=1.3)

        template, _ = polar_set.ensure_re_values.call_args.args
        self.assertTrue(template.is_VLM_polar)
        self.assertEqual(template.xtript, Polar_Definition.XTRIP_VLM)
        self.assertEqual(template.xtripb, Polar_Definition.XTRIP_VLM)

        polar_set.load_or_generate_polars.assert_called_once_with(
            normal=False, VLM=True, only_polars=polar_set.ensure_re_values.return_value)


    def test_is_generating_while_any_grid_polar_is_not_loaded(self):
        grid = [_make_grid_polar(100_000, isLoaded=True), _make_grid_polar(200_000, isLoaded=False)]
        polar_set = self._polar_set(grid)
        section = self._section(1.0, polar_set)

        section_polar = VLM_Section_Polar(self.vlm_polar, section, cl_max=1.3)

        self.assertTrue(section_polar.is_generating)
        self.assertFalse(section_polar.is_ready)
        self.assertIsNone(section_polar.polar_at(150_000.0))


    def test_polar_at_returns_interpolated_bracket_and_records_diagnostics(self):
        grid = [_make_grid_polar(100_000), _make_grid_polar(200_000), _make_grid_polar(400_000)]
        polar_set = self._polar_set(grid)
        section = self._section(1.0, polar_set)

        section_polar = VLM_Section_Polar(self.vlm_polar, section, cl_max=1.3)
        self.assertTrue(section_polar.is_ready)

        interpolated = section_polar.polar_at(150_000.0)

        self.assertIsNotNone(interpolated)
        self.assertEqual(section_polar.last_re_target, 150_000.0)
        self.assertEqual(section_polar.last_bracket, (grid[0], grid[1]))
        self.assertFalse(section_polar.last_clamped)


    def test_polar_at_records_clamped_when_re_is_outside_the_grid(self):
        grid = [_make_grid_polar(100_000), _make_grid_polar(200_000)]
        polar_set = self._polar_set(grid)
        section = self._section(1.0, polar_set)

        section_polar = VLM_Section_Polar(self.vlm_polar, section, cl_max=1.3)
        section_polar.polar_at(5_000_000.0)

        self.assertTrue(section_polar.last_clamped)


    def test_polar_at_wing_cl_derives_candidate_re_from_wing_cl(self):
        """candidate re = nominal_re / sqrt(wing_cl)."""
        grid = [_make_grid_polar(100_000), _make_grid_polar(200_000), _make_grid_polar(400_000)]
        polar_set = self._polar_set(grid)
        section = self._section(1.0, polar_set)          # nominal_re = root.re(300000) * 1.0

        section_polar = VLM_Section_Polar(self.vlm_polar, section, cl_max=1.3)
        section_polar.polar_at_wing_cl(0.75)

        expected_re = 300_000.0 / math.sqrt(0.75)
        self.assertAlmostEqual(section_polar.last_re_target, expected_re)


    def test_polar_at_wing_cl_rejects_non_positive_wing_cl(self):
        grid = [_make_grid_polar(100_000), _make_grid_polar(200_000), _make_grid_polar(400_000)]
        polar_set = self._polar_set(grid)
        section = self._section(1.0, polar_set)

        section_polar = VLM_Section_Polar(self.vlm_polar, section, cl_max=1.3)
        result = section_polar.polar_at_wing_cl(-0.75)

        self.assertIsNotNone(result)
        self.assertEqual(section_polar.last_re_target, 300_000.0)


    def test_polar_at_wing_cl_at_zero_does_not_crash(self):
        grid = [_make_grid_polar(100_000), _make_grid_polar(200_000), _make_grid_polar(400_000)]
        polar_set = self._polar_set(grid)
        section = self._section(1.0, polar_set)

        section_polar = VLM_Section_Polar(self.vlm_polar, section, cl_max=1.3)
        result = section_polar.polar_at_wing_cl(0.0)

        self.assertIsNotNone(result)
        self.assertEqual(section_polar.last_re_target, 300_000.0)


    def test_polar_at_wing_cl_falls_back_to_nominal_re_for_nan(self):
        grid = [_make_grid_polar(100_000), _make_grid_polar(200_000), _make_grid_polar(400_000)]
        polar_set = self._polar_set(grid)
        section = self._section(1.0, polar_set)          # nominal_re = root.re(300000) * 1.0

        section_polar = VLM_Section_Polar(self.vlm_polar, section, cl_max=1.3)
        result = section_polar.polar_at_wing_cl(float("nan"))

        self.assertIsNotNone(result)
        self.assertEqual(section_polar.last_re_target, 300_000.0)   # == nominal_re, not nan


    def test_error_on_a_grid_polar_propagates(self):
        grid = [_make_grid_polar(100_000), _make_grid_polar(200_000, error=True)]
        polar_set = self._polar_set(grid)
        section = self._section(1.0, polar_set)

        section_polar = VLM_Section_Polar(self.vlm_polar, section, cl_max=1.3)

        self.assertEqual(section_polar.error_reason, "boom")
        self.assertFalse(section_polar.is_ready)


    def test_missing_polarset_sets_error_reason(self):
        section = self._section(1.0, None)

        section_polar = VLM_Section_Polar(self.vlm_polar, section, cl_max=1.3)

        self.assertIn("no polarSet", section_polar.error_reason)


    def test_degenerate_single_grid_point_is_duplicated_for_a_valid_bracket(self):
        """When the section's range falls entirely outside RE_GRID_T2, only one grid point
        is available - self must still be able to bracket (degenerate: left == right)."""
        tiny_root = Polar_Definition({'type': 'T2', 're': 500.0})
        vlm_polar = _make_vlm_polar(tiny_root)
        grid = [_make_grid_polar(10_000)]
        polar_set = self._polar_set(grid * 2)                     # ensure_re_values echoes back 2 entries
        section = self._section(0.5, polar_set)

        section_polar = VLM_Section_Polar(vlm_polar, section, cl_max=1.3)

        template, re_values = polar_set.ensure_re_values.call_args.args
        self.assertEqual(re_values, [10_000, 10_000])
        self.assertTrue(section_polar.is_ready)
        self.assertIsNotNone(section_polar.polar_at(10_000.0))
