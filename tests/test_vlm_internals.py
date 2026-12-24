"""
Internal-implementation tests for the VLM model.

These test private methods and algorithmic details directly (bisection refinement,
Re-matching tolerances, formulas, convergence proofs) using synthetic/mocked data chosen
to hit precise edge cases that a real airfoil polar cannot deterministically produce.
They are expected to need rewriting whenever the corresponding internals are refactored -
unlike the API-focused test files (test_vlm_wing_api.py, test_vlm_polar_api.py,
test_vlm_oppoint_api.py, test_vlm_integration.py), which exercise the public surface and
should stay valid across internal refactors.
"""

import copy
import math
import unittest
from types import SimpleNamespace
from unittest.mock import Mock, patch

import numpy as np

from airfoileditor.model.polar_set import (Polar, Polar_Definition, Polar_Interpolated, _compute_pre_stall_branch,
                                           polarType, var)
from planformcreator2.model.VLM_wing import (POLAR_T1_STEP, VLM_OpPoint, VLM_Polar,
                                            VLM_Section_Polar, VLM_Wing)
from planformcreator2.model.VLM import calc_Ajj, calc_induced_velocities, calc_Qjj
from planformcreator2.model.wing import Wing

from vlm_fixtures import TEMPLATE_PATH


class TestVLMStripePolarResolution (unittest.TestCase):

    def test_t2_resolves_each_section_once_from_global_wing_cl (self):
        polar = object.__new__ (VLM_Polar)
        section_polars = [Mock (nominal_re=400_000.0),
                          Mock (nominal_re=200_000.0)]
        for section_polar in section_polars:
            section_polar.polar_at_wing_cl.return_value = object()

        polar._airfoil_polar_sections = section_polars
        polar._airfoil_polar_sections_normal = section_polars
        polar.vlm_wing = SimpleNamespace (
            sections=[SimpleNamespace (c=200.0), SimpleNamespace (c=100.0)],
            sections_y=np.array ([0.0, 1.0]),
            stripes_y=np.array ([0.1, 0.5, 0.9]),
            stripes_chord=np.array ([0.19, 0.15, 0.11]))

        with patch ('planformcreator2.model.VLM_wing.Polar_Interpolated',
                    side_effect=lambda *args: args):
            stripe_polars = polar._build_airfoil_polar_stripes (
                is_vlm=True, wing_cl=0.64)

        self.assertEqual (len (stripe_polars), 3)
        for section_polar in section_polars:
            section_polar.polar_at_wing_cl.assert_called_once_with (0.64)


class TestVLMTwist (unittest.TestCase):

    def test_t2_alpha_start_guess_accounts_for_stripe_twist (self):
        polar = SimpleNamespace (
            seed_alpha0_stripes=np.array ([-2.0, 0.0]),
            vlm_wing=SimpleNamespace (stripes_twist=np.array ([0.0, -3.0])))

        alpha_start = VLM_Polar._t2_alpha_start_guess (polar)
        expected = 3.0 + Polar_Definition.VAL_RANGE_CL_T2[0] / 0.1097 - 0.3

        self.assertAlmostEqual (alpha_start, expected)


class TestVLMOpPointResponseLimits (unittest.TestCase):

    @staticmethod
    def _section_polar (cl_min, cl_max):
        airfoil_polar = SimpleNamespace (
            alpha=np.array ([0.0, 1.0, 2.0]),
            cl=np.array ([0.0, 0.5, 1.0]),
            min_cl=SimpleNamespace (cl=cl_min),
            max_cl=SimpleNamespace (cl=cl_max))
        section_polar = Mock ()
        section_polar.polar_at_wing_cl.return_value = airfoil_polar
        return section_polar


    def test_response_limits_cover_both_vlm_and_normal_polars (self):
        vlm_sections = [self._section_polar (-1.0, 1.2),
                        self._section_polar (-0.9, 1.1)]
        normal_sections = [self._section_polar (-0.5, 1.0),
                           self._section_polar (-0.2, 1.3)]
        polar = SimpleNamespace (
            is_T2=False,
            _use_normal_polar_alpha0=False,
            airfoil_polar_sections=vlm_sections,
            airfoil_polar_sections_normal=normal_sections)
        wing = SimpleNamespace (
            stripes_y=np.array ([0.25, 0.75]),
            sections_y=np.array ([0.0, 1.0]),
            sections_chord=np.array ([1.0, 0.5]),
            stripes_chord=np.array ([0.875, 0.625]))
        op_point = object.__new__ (VLM_OpPoint)
        op_point.polar = polar
        op_point.polar.vlm_wing = wing

        _, cl_min, cl_max = op_point._airfoil_response_at_stripes (
            np.array ([1.0, 1.0]), wing_cl=0.6)

        np.testing.assert_allclose (cl_min, [-0.425, -0.275])
        np.testing.assert_allclose (cl_max, [1.025, 1.075])
        for section in vlm_sections + normal_sections:
            section.polar_at_wing_cl.assert_called_once_with (0.6)


    def test_normal_polar_mode_changes_only_alpha0_source (self):
        vlm = self._section_polar (-1.0, 1.2)
        normal = self._section_polar (-0.5, 1.0)
        vlm.polar_at_wing_cl.return_value.cl = np.array ([0.0, 0.5, 1.0])
        normal.polar_at_wing_cl.return_value.cl = np.array ([0.0, 0.7, 1.4])

        polar = SimpleNamespace (
            is_T2=False,
            _use_normal_polar_alpha0=True,
            airfoil_polar_sections=[vlm, vlm],
            airfoil_polar_sections_normal=[normal, normal])
        wing = SimpleNamespace (
            stripes_y=np.array ([0.25, 0.75]),
            sections_y=np.array ([0.0, 1.0]),
            sections_chord=np.array ([1.0, 0.5]),
            stripes_chord=np.array ([0.875, 0.625]))
        op_point = object.__new__ (VLM_OpPoint)
        op_point.polar = polar
        polar.vlm_wing = wing

        alpha0, cl_min, cl_max = op_point._airfoil_response_at_stripes (
            np.array ([1.0, 1.0]), wing_cl=0.6)

        np.testing.assert_allclose (alpha0, 1.0 - 0.7 / 0.1097)
        np.testing.assert_allclose (cl_min, -0.5)
        np.testing.assert_allclose (cl_max, 1.0)


# ---------------------------------------------------------------------------
# VLM_Polar._section_re_range - per-section Re/Re*sqrt(cl) range formula
# ---------------------------------------------------------------------------

class TestVLMSectionReRange (unittest.TestCase):

    def test_t1_range_is_the_fixed_section_re (self):
        root = Polar_Definition ()
        root.set_re (400_000.0)

        re_lower, re_upper = VLM_Polar._section_re_range (root, 0.4, cl_max=1.3)

        self.assertEqual (re_lower, re_upper)
        self.assertEqual (re_lower, 160_000.0)


    def test_t2_root_range_is_bounded_by_cl_max_and_cl_min (self):
        root = Polar_Definition ({"type": "T2", "re": 500_000.0})

        re_lower, re_upper = VLM_Polar._section_re_range (root, 1.0, cl_max=1.3)

        self.assertAlmostEqual (re_lower, 500_000.0 / math.sqrt (1.3))
        self.assertAlmostEqual (re_upper, 500_000.0 / math.sqrt (Polar_Definition.VAL_RANGE_CL_T2[0]))
        self.assertLess (re_lower, re_upper)


    def test_t2_range_scales_linearly_with_section_chord (self):
        root = Polar_Definition ({"type": "T2", "re": 500_000.0})

        root_lower, root_upper = VLM_Polar._section_re_range (root, 1.0, cl_max=1.3)
        tip_lower, tip_upper = VLM_Polar._section_re_range (root, 0.4, cl_max=1.3)

        self.assertAlmostEqual (tip_lower, 0.4 * root_lower)
        self.assertAlmostEqual (tip_upper, 0.4 * root_upper)


    def test_t2_custom_cl_min_floor_is_honored (self):
        root = Polar_Definition ({"type": "T2", "re": 500_000.0})

        re_lower, re_upper = VLM_Polar._section_re_range (root, 1.0, cl_max=1.3, cl_min=0.1)

        self.assertAlmostEqual (re_upper, 500_000.0 / math.sqrt (0.1))




# ---------------------------------------------------------------------------
# VLM_Polar._bootstrap_cl_max - root T2 cl_max bootstrap
# ---------------------------------------------------------------------------

class TestVLMBootstrapClMax (unittest.TestCase):

    def setUp (self):
        self.root_polar_def = Polar_Definition ()
        self.root_polar_def.set_re (300_000.0)


    def _polar_set (self, bootstrap_polar):
        polar_set = Mock ()
        polar_set.ensure_polar = Mock (return_value=bootstrap_polar)
        polar_set.load_or_generate_polars = Mock ()
        return polar_set


    @staticmethod
    def _loaded_polar (cl_max):
        """Stub mirroring the real Polar API: max_cl returns a Polar_Point-like object (or None)."""
        max_cl_point = SimpleNamespace (cl=cl_max) if cl_max is not None else None
        return SimpleNamespace (isLoaded=True, error_occurred=False, max_cl=max_cl_point)


    def test_requests_a_normal_t1_alpha_polar_at_the_root_defs_re (self):
        """A cheap T1 polar at Re*sqrt(cl) replaces a real T2 bootstrap polar, shared by
        the VLM and normal section polars - so it must be a normal (not VLM) polar."""
        self.root_polar_def.set_type (polarType.T2)
        bootstrap_polar = self._loaded_polar (1.3)
        polar_set = self._polar_set (bootstrap_polar)

        VLM_Polar._bootstrap_cl_max (polar_set, self.root_polar_def)

        requested_def, = polar_set.ensure_polar.call_args.args
        self.assertEqual (requested_def.type, polarType.T1)
        self.assertEqual (requested_def.specVar, var.ALPHA)
        self.assertEqual (requested_def.re, self.root_polar_def.re)
        self.assertFalse (requested_def.is_VLM_polar)
        self.assertEqual (self.root_polar_def.type, polarType.T2)  # the original def is left untouched
        polar_set.load_or_generate_polars.assert_called_once_with (
            normal=True, VLM=False, only_polars=[bootstrap_polar])


    def test_still_generating_returns_none (self):
        bootstrap_polar = SimpleNamespace (isLoaded=False, error_occurred=False, max_cl=None)
        polar_set = self._polar_set (bootstrap_polar)

        result = VLM_Polar._bootstrap_cl_max (polar_set, self.root_polar_def)

        self.assertIsNone (result)
        polar_set.load_or_generate_polars.assert_called_once_with (
            normal=True, VLM=False, only_polars=[bootstrap_polar])


    def test_error_during_generation_raises (self):
        bootstrap_polar = SimpleNamespace (
            isLoaded=True, error_occurred=True, error_reason="xfoil crashed", max_cl=None)
        polar_set = self._polar_set (bootstrap_polar)

        with self.assertRaises (ValueError) as ctx:
            VLM_Polar._bootstrap_cl_max (polar_set, self.root_polar_def)
        self.assertEqual (str (ctx.exception), "xfoil crashed")


    def test_loaded_returns_cl_max (self):
        bootstrap_polar = self._loaded_polar (1.42)
        polar_set = self._polar_set (bootstrap_polar)

        result = VLM_Polar._bootstrap_cl_max (polar_set, self.root_polar_def)

        self.assertEqual (result, 1.42)


    def test_loaded_but_invalid_cl_returns_none (self):
        """Polar.max_cl itself returns None when the cl array is empty/all-zero."""
        bootstrap_polar = self._loaded_polar (None)
        polar_set = self._polar_set (bootstrap_polar)

        result = VLM_Polar._bootstrap_cl_max (polar_set, self.root_polar_def)

        self.assertIsNone (result)



# ---------------------------------------------------------------------------
# VLM_Polar._get_matching_polar - Re rounding/tolerance boundaries
# ---------------------------------------------------------------------------

class TestVLMPolarMatching (unittest.TestCase):

    def setUp (self):
        self.root = Polar_Definition ()
        self.root.set_re (490000.0)
        self.polar = object.__new__ (VLM_Polar)
        self.polar._root_polar_def = self.root
        self.candidate = Polar (None, self.root, re_scale=.1)
        self.polar_set = SimpleNamespace (
            polars_VLM=[self.candidate], polars_normal=[self.candidate])


    def test_scaled_rounding_boundary_is_inclusive (self):
        self.assertEqual (self.candidate.re, 49000.0)
        self.candidate.set_re (24500.0)
        for is_vlm in (False, True):
            with self.subTest (is_vlm=is_vlm):
                self.assertIs (self.polar._get_matching_polar (
                    self.polar_set, 25000.0, is_vlm, .1), self.candidate)


    def test_outside_rounding_allowance_is_rejected (self):
        self.candidate.set_re (24499.0)
        for is_vlm in (False, True):
            with self.subTest (is_vlm=is_vlm):
                self.assertIsNone (self.polar._get_matching_polar (
                    self.polar_set, 25000.0, is_vlm, .1))


    def test_tolerance_is_not_rounded_up (self):
        self.candidate.set_re (48000.0)
        self.assertIsNone (self.polar._get_matching_polar (
            self.polar_set, 49000.0, True, 1.0))
        self.candidate.set_re (99000.0)
        self.assertIs (self.polar._get_matching_polar (
            self.polar_set, 101000.0, True, 1.0), self.candidate)
        self.candidate.set_re (98979.0)
        self.assertIsNone (self.polar._get_matching_polar (
            self.polar_set, 101000.0, True, 1.0))


    def test_scaled_generation_uses_50k_boundary (self):
        for target_re, expected_re in ((49000.0, 49000.0), (49999.0, 50000.0),
                                       (50000.0, 50000.0), (51000.0, 52000.0)):
            with self.subTest (target_re=target_re):
                self.root.set_re (target_re * 10)
                self.assertEqual (Polar (None, self.root, re_scale=.1).re, expected_re)


    def test_upper_matching_limit_is_absolute (self):
        for candidate_re, expected_match in ((25500.0, True), (25501.0, False),
                                             (51000.0, True), (51001.0, False)):
            target_re = 25000.0 if candidate_re < 50000.0 else 50000.0
            self.candidate.set_re (candidate_re)
            for is_vlm in (False, True):
                with self.subTest (candidate_re=candidate_re, is_vlm=is_vlm):
                    result = self.polar._get_matching_polar (
                        self.polar_set, target_re, is_vlm, .1)
                    self.assertIs (result, self.candidate if expected_match else None)



# ---------------------------------------------------------------------------
# VLM_Polar._find_alpha_max - bisection refinement of the stall boundary
#
# Kept together with its public entry points (opPoint_at_alpha_max, generate_polar)
# since they all exercise the same mocked-opPoint-construction algorithm test rig -
# splitting them would duplicate that rig without separating anything meaningful
# (none of this can be driven by a real airfoil polar to hit an *exact* alpha boundary).
# ---------------------------------------------------------------------------

class TestVLMPolarAlphaMax (unittest.TestCase):

    def setUp (self):
        self.limit = 10.13
        self.lower_limit = -2.0
        self.error_alpha = None
        self.evaluated = []
        self.polar = object.__new__ (VLM_Polar)
        self.polar._root_polar_def = None
        self.polar._vtas = 25.0
        self.polar._opPoints_dict = {}
        self.polar._is_polar_generated = False
        self.ready = patch.object (VLM_Polar, 'is_ready', new=property (lambda polar: True))
        self.ready.start ()
        self.addCleanup (self.ready.stop)
        self.constructor = patch ('planformcreator2.model.VLM_wing.VLM_OpPoint', side_effect=self.make_point)
        self.constructor.start ()
        self.addCleanup (self.constructor.stop)


    def make_point (self, polar, alpha):
        self.evaluated.append (alpha)
        return SimpleNamespace (
            alpha=alpha, cl_max_reached=alpha < self.lower_limit or alpha > self.limit,
            cl_max_almost_reached=alpha > 9.0, has_vlm_error=alpha == self.error_alpha)


    def assert_boundary (self, point, precision=.10):
        self.assertIsNotNone (point)
        self.assertFalse (point.cl_max_reached)
        self.assertLessEqual (point.alpha, self.limit)
        upper = min (alpha for alpha in self.evaluated if alpha > self.limit)
        self.assertLessEqual (upper - point.alpha, precision + 1e-9)
        self.assertTrue (all (not point.cl_max_reached for point in self.polar.opPoints))


    def test_supplied_bracket_returns_valid_boundary (self):
        low_point = self.polar.opPoint_at (10.0)
        high_point = self.polar.opPoint_at (10.25)
        with patch.object (self.polar, 'opPoint_at', wraps=self.polar.opPoint_at) as lookup:
            point = self.polar._find_alpha_max (low_point, high_point)
        self.assertTrue (all (10.0 < call.args[0] < 10.25 for call in lookup.call_args_list))
        self.assert_boundary (point)
        self.assertGreater (point.alpha, 10.0)
        self.assertEqual (self.evaluated.count (10.25), 1)


    def test_ui_lookup_discovers_actual_limit (self):
        self.assert_boundary (self.polar.opPoint_at_alpha_max ())


    def test_generation_refines_past_warning_and_skips_initial_lower_limit (self):
        self.polar.generate_polar ()
        self.assert_boundary (self.polar.opPoints[-1])
        # the coarse scan's first point past self.limit must be queried only once - the
        # following bisection refinement must reuse it, not re-evaluate it
        first_over_limit = min (alpha for alpha in self.evaluated if alpha > self.limit)
        self.assertEqual (self.evaluated.count (first_over_limit), 1)
        self.assertTrue (self.polar._is_polar_generated)
        evaluated = list (self.evaluated)
        self.polar.generate_polar ()
        self.assertEqual (self.evaluated, evaluated)


    def test_generation_honors_scan_cap_without_crossing (self):
        self.polar.generate_polar (alpha_start=9.0, alpha_max=10.0)
        expected = [round (float (alpha), 2) for alpha in np.arange (9.0, 10.0, POLAR_T1_STEP)]
        self.assertEqual (self.evaluated, expected)
        self.assertTrue (self.polar._is_polar_generated)


    def test_exact_threshold_remains_valid (self):
        self.limit = 10.0
        self.assert_boundary (self.polar._find_alpha_max (
            self.polar.opPoint_at (10.0), self.polar.opPoint_at (10.25)))


    def test_minimum_precision_respects_cache_rounding (self):
        self.limit = 10.005
        self.assert_boundary (self.polar._find_alpha_max (
            self.polar.opPoint_at (10.0), self.polar.opPoint_at (10.02), precision=.01), precision=.01)


    def test_absent_bracket_returns_none (self):
        self.limit = 40.0
        self.assertIsNone (self.polar._find_alpha_max ())
        self.lower_limit = 50.0
        self.assertIsNone (self.polar._find_alpha_max ())


    def test_invalid_arguments_are_rejected (self):
        for arguments in ({'low_point': self.polar.opPoint_at (10.0)},
                  {'precision': .001}, {'precision': float ('nan')},
                  {'low_point': self.polar.opPoint_at (11.0),
                   'high_point': self.polar.opPoint_at (10.0)},
                  {'low_point': self.polar.opPoint_at (9.0),
                   'high_point': self.polar.opPoint_at (10.0)}):
            with self.subTest (arguments=arguments), self.assertRaises (ValueError):
                self.polar._find_alpha_max (**arguments)


    def test_vlm_error_is_not_a_stall_boundary (self):
        self.error_alpha = 10.12
        self.assertIsNone (self.polar._find_alpha_max (
            self.polar.opPoint_at (10.0), self.polar.opPoint_at (10.25)))
        # the second point the coarse scan would evaluate - must trigger the vlm-error abort
        self.error_alpha = round (9.0 + POLAR_T1_STEP, 2)
        self.polar.generate_polar (alpha_start=9.0)
        self.assertFalse (self.polar._is_polar_generated)
        self.assertNotIn (self.error_alpha, self.polar._opPoints_dict)


    def test_missing_point_aborts_search_and_generation (self):
        with patch.object (self.polar, 'opPoint_at', return_value=None):
            self.assertIsNone (self.polar._find_alpha_max ())
            self.polar.generate_polar ()
        self.assertFalse (self.polar._is_polar_generated)


    def test_not_ready_does_not_start_search_or_generation (self):
        with patch.object (VLM_Polar, 'is_ready', new=property (lambda polar: False)):
            self.assertIsNone (self.polar.opPoint_at_alpha_max ())
            self.polar.generate_polar ()
        self.assertEqual (self.evaluated, [])
        self.assertFalse (self.polar._is_polar_generated)



# ---------------------------------------------------------------------------
# VLM_Section_Polar.polar_at_wing_cl - Re<->wing CL convergence proof
# ---------------------------------------------------------------------------

_A, _B = 0.3, 0.05
_TEST_ALPHA = 5.0
_NOMINAL_RE = 200_000.0
_GRID_RE = (100_000.0, 200_000.0, 400_000.0, 800_000.0)


def _cl_of_re (re: float) -> float:
    """The exact source relation each synthetic grid polar is built to reproduce at _TEST_ALPHA."""
    return _A + _B * np.log (re)


def _make_polar (re: float) -> SimpleNamespace:
    """A minimal pre-stall polar: cl(_TEST_ALPHA) = _cl_of_re(re) exactly, strictly increasing."""
    alpha = np.array ([0.0, _TEST_ALPHA, 2 * _TEST_ALPHA])
    cl_mid = _cl_of_re (re)
    cl = np.array ([0.0, cl_mid, cl_mid + 1.0])
    polar = SimpleNamespace (
        re=re, isLoaded=True, error_occurred=False, alpha=alpha, cl=cl,
        cd=0.01 + 0.0 * alpha, cm=-0.02 + 0.0 * alpha)
    polar._values = {var.ALPHA: alpha, var.CL: cl, var.CD: polar.cd, var.CM: polar.cm}
    polar._ofVar = lambda polar_var: Polar._ofVar (polar, polar_var)
    polar._pre_stall_branch = _compute_pre_stall_branch (polar)
    return polar


def _analytic_fixed_point (nominal_re: float) -> tuple[float, float]:
    """Independently derive (re*, cl*) satisfying cl* = _cl_of_re(nominal_re/sqrt(cl*))."""

    def residual (cl):
        re = nominal_re / np.sqrt (abs (cl))
        return _cl_of_re (re) - cl

    lo, hi = 0.1, 2.0
    for _ in range (200):
        mid = (lo + hi) / 2
        if residual (lo) * residual (mid) <= 0:
            hi = mid
        else:
            lo = mid
    cl_star = (lo + hi) / 2
    re_star = nominal_re / np.sqrt (cl_star)
    return re_star, cl_star


class TestPolarInterpolatedReproducesLogLinearSource (unittest.TestCase):
    """Sanity check the synthetic grid's core assumption before trusting the convergence test."""

    def test_bracket_interpolation_is_exact_for_a_log_linear_source (self):
        grid = [_make_polar (re) for re in _GRID_RE]
        for target_re in (150_000.0, 209_359.2, 300_000.0):
            interpolated = Polar_Interpolated.from_grid (grid, target_re)
            cl_at_test_alpha = np.interp (_TEST_ALPHA, interpolated.alpha, interpolated.cl)
            self.assertAlmostEqual (cl_at_test_alpha, _cl_of_re (target_re), places=9)



class TestOpPointReIteration (unittest.TestCase):
    """Validates VLM_Section_Polar.polar_at_wing_cl()'s role in the Re/CL iteration."""

    def setUp (self):
        self.grid = [_make_polar (re) for re in _GRID_RE]

        root_polar_def = Polar_Definition ({'type': 'T2', 're': _NOMINAL_RE})
        self.vlm_polar = object.__new__ (VLM_Polar)
        self.vlm_polar._root_polar_def = root_polar_def

        polar_set = SimpleNamespace (
            ensure_re_values=lambda template, re_values: self.grid,
            load_or_generate_polars=lambda **kwargs: None)
        section = SimpleNamespace (cn=1.0, airfoil=SimpleNamespace (polarSet=polar_set), id='test')

        self.section_polar = VLM_Section_Polar (self.vlm_polar, section, cl_max=2.0)
        self.assertTrue (self.section_polar.is_ready)


    def _iterate (self, n_iterations: int, cl_start: float = 1.0) -> tuple[float, float]:
        """Mirrors what VLM_OpPoint._airfoil_response_at_stripes does per pass: resolve
        polar_at_wing_cl(cl), read cl back off it at the fixed test alpha, repeat."""
        cl = cl_start
        for _ in range (n_iterations):
            polar = self.section_polar.polar_at_wing_cl (cl)
            cl = np.interp (_TEST_ALPHA, polar.alpha, polar.cl)
        return self.section_polar.last_re_target, cl


    def test_iteration_converges_to_the_analytic_fixed_point (self):
        re_star, cl_star = _analytic_fixed_point (_NOMINAL_RE)

        re_final, cl_final = self._iterate (n_iterations=10)

        self.assertAlmostEqual (re_final, re_star, places=3)
        self.assertAlmostEqual (cl_final, cl_star, places=6)


    def test_five_iterations_matching_the_viscous_loops_pass_cap_is_already_close (self):
        """The real outer viscous loop (VLM_OpPoint._viscous_loop) caps at 5 passes -
        confirm that's enough to get very close for a well-behaved case like this one."""
        re_star, cl_star = _analytic_fixed_point (_NOMINAL_RE)

        re_5, cl_5 = self._iterate (n_iterations=5)

        self.assertAlmostEqual (re_5, re_star, places=1)
        self.assertAlmostEqual (cl_5, cl_star, places=4)


    def test_converges_regardless_of_starting_guess (self):
        re_star, cl_star = _analytic_fixed_point (_NOMINAL_RE)

        for cl_start in (0.2, 0.5, 1.0, 1.8):
            with self.subTest (cl_start=cl_start):
                re_final, cl_final = self._iterate (n_iterations=15, cl_start=cl_start)
                self.assertAlmostEqual (re_final, re_star, places=2)
                self.assertAlmostEqual (cl_final, cl_star, places=5)


    def test_t1_polar_at_wing_cl_does_not_iterate_re_is_fixed_by_geometry (self):
        """For T1, polar_at_wing_cl() must ignore cl entirely."""
        root_polar_def_t1 = Polar_Definition ()
        root_polar_def_t1.set_re (_NOMINAL_RE)
        vlm_polar_t1 = object.__new__ (VLM_Polar)
        vlm_polar_t1._root_polar_def = root_polar_def_t1

        fixed_polar = Polar (None, root_polar_def_t1)          # same re - matches exactly
        fixed_polar._values = {var.ALPHA: np.array ([1.0])}   # mark as loaded
        polar_set = SimpleNamespace (
            polars_VLM=[], polars_normal=[fixed_polar],
            load_or_generate_polars=lambda **kwargs: None, ensure_polars_VLM=lambda: None)
        section = SimpleNamespace (cn=1.0, airfoil=SimpleNamespace (polarSet=polar_set), id='test')

        section_polar = VLM_Section_Polar (vlm_polar_t1, section)

        for cl in (0.1, 0.9, 1.5):
            self.assertIs (section_polar.polar_at_wing_cl (cl), fixed_polar)



class TestVLMSymmetricInfluence (unittest.TestCase):
    """ the mirrored left half of the xz-symmetric influence matrix must be an exact mirror image """

    @staticmethod
    def _explicit_full_wing_q (aerogrid: dict) -> np.ndarray:
        """ right-half influence of a full wing having a really reflected left half (bound vortex still +y) """
        n    = aerogrid['n']
        left = copy.deepcopy (aerogrid)
        for key in ('offset_j', 'offset_P1', 'offset_P3'):
            left[key][:, 1] = -left[key][:, 1]
        left['offset_P1'], left['offset_P3'] = left['offset_P3'].copy (), left['offset_P1'].copy ()
        left['N'][:, 1] = -aerogrid['N'][:, 1]

        full = {key: np.vstack ((aerogrid[key], left[key])) for key in ('offset_j', 'offset_P1', 'offset_P3', 'N')}
        full['A'] = np.hstack ((aerogrid['A'], left['A']))
        full['l'] = np.hstack ((aerogrid['l'], left['l']))
        full['n'] = 2 * n

        Ajj, _ = calc_Ajj (full, Ma=0.0)
        Q = -np.linalg.inv (Ajj)
        return Q[:n, :n] + Q[:n, n:]                            # same downwash on both halves


    def test_symmetric_matrix_equals_explicit_full_wing_with_dihedral (self):
        for dihedral in (0.0, 5.0, 30.0):
            with self.subTest (dihedral=dihedral):
                wing = Wing (str (TEMPLATE_PATH))
                wing.planform.wingSections[0].set_dihedral (dihedral)
                aerogrid = wing.vlm_wing.aerogrid

                q_symmetric, _ = calc_Qjj (aerogrid, Ma=0.0, xz_symmetry=True)

                np.testing.assert_allclose (q_symmetric, self._explicit_full_wing_q (aerogrid),
                                            rtol=1e-8, atol=1e-10)



class TestVLMInfluenceOfSmallPanels (unittest.TestCase):

    @staticmethod
    def _flat_aerogrid (panel_size: float) -> dict:
        """ 3 x 2 panels - all dimensions scale with panel_size [m] """
        y = np.arange (4) * panel_size
        x = np.tile (np.arange (3) * panel_size, (4, 1))
        panels, _ = VLM_Wing._generate_panels (x, y, np.zeros_like (y))
        return VLM_Wing._build_aeorogrid (None, panels)


    def test_influence_scales_with_inverse_panel_size (self):
        """ very small (tip) panels must not be dropped - D is proportional to 1 / length """
        small = calc_induced_velocities (self._flat_aerogrid (0.002), Ma=0.0)
        large = calc_induced_velocities (self._flat_aerogrid (2.0), Ma=0.0)

        for d_small, d_large in zip (small, large):
            np.testing.assert_allclose (d_small, d_large * 1000.0, rtol=1e-8)
