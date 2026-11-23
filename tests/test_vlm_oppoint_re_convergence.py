"""
Tests that iterating VLM_Section_Polar.polar_at_cl() (candidate cl -> candidate local
Re -> re-resolved polar -> refined cl -> ...) converges to the self-consistent fixed
point where Re = nominal_re / sqrt(cl) and cl = cl_of_the_polar_at_that_re(alpha).

The synthetic grid is built so cl(alpha_fixed, Re) = A + B*ln(Re) exactly for every grid
point - since Polar_Interpolated blends cl with a logarithmic fraction, bracket
interpolation reproduces this source function exactly (verified below), which lets the
true fixed point be derived independently (by bisection) and compared against what the
iteration actually converges to.
"""
import unittest
from types import SimpleNamespace

import numpy as np

from airfoileditor.model.polar_set import Polar, Polar_Definition, Polar_Interpolated, var
from planformcreator2.model.VLM_wing import VLM_Polar, VLM_Section_Polar


A, B = 0.3, 0.05
TEST_ALPHA = 5.0
NOMINAL_RE = 200_000.0
GRID_RE = (100_000.0, 200_000.0, 400_000.0, 800_000.0)


def _cl_of_re (re: float) -> float:
    """The exact source relation each synthetic grid polar is built to reproduce at TEST_ALPHA."""
    return A + B * np.log (re)


def _make_polar (re: float) -> SimpleNamespace:
    """A minimal pre-stall polar: cl(TEST_ALPHA) = _cl_of_re(re) exactly, strictly increasing."""
    alpha = np.array ([0.0, TEST_ALPHA, 2 * TEST_ALPHA])
    cl_mid = _cl_of_re (re)
    cl = np.array ([0.0, cl_mid, cl_mid + 1.0])
    polar = SimpleNamespace (
        re=re, isLoaded=True, error_occurred=False, alpha=alpha, cl=cl,
        cd=0.01 + 0.0 * alpha, cm=-0.02 + 0.0 * alpha)
    polar._values = {var.ALPHA: alpha, var.CL: cl, var.CD: polar.cd, var.CM: polar.cm}
    polar._ofVar = lambda polar_var: Polar._ofVar (polar, polar_var)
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
        grid = [_make_polar (re) for re in GRID_RE]
        for target_re in (150_000.0, 209_359.2, 300_000.0):
            interpolated = Polar_Interpolated.from_grid (grid, target_re)
            cl_at_test_alpha = np.interp (TEST_ALPHA, interpolated.alpha, interpolated.cl)
            self.assertAlmostEqual (cl_at_test_alpha, _cl_of_re (target_re), places=9)



class TestOpPointReIteration (unittest.TestCase):
    """Validates VLM_Section_Polar.polar_at_cl()'s role in VLM_OpPoint's Re<->cl iteration."""

    def setUp (self):
        self.grid = [_make_polar (re) for re in GRID_RE]

        root_polar_def = Polar_Definition ({'type': 'T2', 're': NOMINAL_RE})
        self.vlm_polar = object.__new__ (VLM_Polar)
        self.vlm_polar._root_polar_def = root_polar_def

        polar_set = SimpleNamespace (
            ensure_re_values=lambda template, re_values: self.grid,
            load_or_generate_polars=lambda **kwargs: None)
        section = SimpleNamespace (cn=1.0, airfoil=SimpleNamespace (polarSet=polar_set), id='test')

        self.section_polar = VLM_Section_Polar (self.vlm_polar, section, cl_max=2.0)
        self.assertTrue (self.section_polar.is_ready)


    def _iterate (self, n_iterations: int, cl_start: float = 1.0) -> tuple[float, float]:
        """Mirrors what VLM_OpPoint._get_alpha0_from_alpha_eff does per pass: resolve
        polar_at_cl(cl), read cl back off it at the fixed test alpha, repeat."""
        cl = cl_start
        for _ in range (n_iterations):
            polar = self.section_polar.polar_at_cl (cl)
            cl = np.interp (TEST_ALPHA, polar.alpha, polar.cl)
        return self.section_polar.last_re_target, cl


    def test_iteration_converges_to_the_analytic_fixed_point (self):
        re_star, cl_star = _analytic_fixed_point (NOMINAL_RE)

        re_final, cl_final = self._iterate (n_iterations=10)

        self.assertAlmostEqual (re_final, re_star, places=3)
        self.assertAlmostEqual (cl_final, cl_star, places=6)


    def test_five_iterations_matching_the_viscous_loops_pass_cap_is_already_close (self):
        """The real outer viscous loop (VLM_OpPoint._viscous_loop) caps at 5 passes -
        confirm that's enough to get very close for a well-behaved case like this one."""
        re_star, cl_star = _analytic_fixed_point (NOMINAL_RE)

        re_5, cl_5 = self._iterate (n_iterations=5)

        self.assertAlmostEqual (re_5, re_star, places=1)
        self.assertAlmostEqual (cl_5, cl_star, places=4)


    def test_converges_regardless_of_starting_guess (self):
        re_star, cl_star = _analytic_fixed_point (NOMINAL_RE)

        for cl_start in (0.2, 0.5, 1.0, 1.8):
            with self.subTest (cl_start=cl_start):
                re_final, cl_final = self._iterate (n_iterations=15, cl_start=cl_start)
                self.assertAlmostEqual (re_final, re_star, places=2)
                self.assertAlmostEqual (cl_final, cl_star, places=5)


    def test_t1_polar_at_cl_does_not_iterate_re_is_fixed_by_geometry (self):
        """For T1, polar_at_cl() must ignore cl entirely (Re depends only on section.cn)."""
        root_polar_def_t1 = Polar_Definition ()
        root_polar_def_t1.set_re (NOMINAL_RE)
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
            self.assertIs (section_polar.polar_at_cl (cl), fixed_polar)
