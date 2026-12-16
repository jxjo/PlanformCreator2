"""
End-to-end integration tests for VLM wing polar generation (T1 and T2) against a real
template wing - these prove the whole system works together, complementing the
API-focused and internals-focused test files.
"""

import tempfile
import unittest
from pathlib import Path

import numpy as np
import pytest

from planformcreator2.model.VLM_wing import VLM_Var, VLM_Wing

from vlm_fixtures import real_t1_polar, real_t2_polar, real_vlm_wing



class TestVLMT1Integration (unittest.TestCase):

    def test_flat_wing_geometry_and_aerodynamic_baseline (self):
        polar = real_t1_polar ()
        wing = polar.vlm_wing

        self.assertEqual ((wing.nx_panels, wing.ny_panels), (4, 16))
        np.testing.assert_allclose (wing.stations_y[[0, -1]], [0.0, 1.0])
        np.testing.assert_allclose (wing.panels_normal, np.tile ([0.0, 0.0, 1.0], (wing.n_panels, 1)))
        self.assertAlmostEqual (wing.wing_area_3d, 0.31)
        self.assertAlmostEqual (wing.wing_area_projected, 0.31)
        for panel in wing.panels:
            np.testing.assert_array_equal ([panel.p0[2], panel.p1[2], panel.p2[2], panel.p3[2]], 0.0)

        op_point = polar.opPoint_at (2.0)
        self.assertIsNotNone (op_point)
        results = op_point.aero_results

        np.testing.assert_allclose (
            [results[VLM_Var.WING_CL], results[VLM_Var.WING_CD],
             results[VLM_Var.WING_CD_IND], results[VLM_Var.WING_CM],
             results[VLM_Var.WING_LIFT]],
            [0.3409008456, 0.0094475868, 0.0027852968, -0.0501472828, 55.22795716],
            rtol=1e-5, atol=1e-8)
        np.testing.assert_allclose (results[VLM_Var.CL][[0, 8, -1]],
                                    [0.33695062, 0.33506653, 0.28833232], rtol=1e-5)


    def test_dihedral_wing_solves_with_projected_reference_area (self):
        flat_polar = real_t1_polar ()
        source_wing = flat_polar.vlm_wing._wing
        source_wing.planform.wingSections[0].set_dihedral (15.0)

        dihedral_wing = VLM_Wing (source_wing, apply_dihedral=True)
        polar = real_t1_polar (vlm_wing=dihedral_wing)
        op_point = polar.opPoint_at (2.0)

        self.assertIsNotNone (op_point)
        results = op_point.aero_results

        self.assertFalse (op_point.has_vlm_error)
        self.assertFalse (op_point.cl_max_reached)
        self.assertGreater (dihedral_wing.wing_area_3d,
                            dihedral_wing.wing_area_projected)
        self.assertLess (dihedral_wing.wing_span_projected,
                         dihedral_wing.wing_span_3d)
        self.assertAlmostEqual (
            results[VLM_Var.WING_LIFT],
            results[VLM_Var.WING_CL] * op_point.q_dyn * dihedral_wing.wing_area_projected)
        for result_var in (VLM_Var.WING_CL, VLM_Var.WING_CD, VLM_Var.WING_CM):
            self.assertTrue (np.isfinite (results[result_var]))


    def test_small_dihedral_scales_vertical_lift_and_projected_area (self):
        flat_polar = real_t1_polar ()
        flat_op_point = flat_polar.opPoint_at (2.0)
        flat_results = flat_op_point.aero_results

        gamma = np.radians (5.0)
        source_wing = real_vlm_wing ()._wing
        source_wing.planform.wingSections[0].set_dihedral (np.degrees (gamma))
        dihedral_wing = VLM_Wing (source_wing, apply_dihedral=True)
        dihedral_op_point = real_t1_polar (vlm_wing=dihedral_wing).opPoint_at (2.0)
        dihedral_results = dihedral_op_point.aero_results

        cosine = np.cos (gamma)
        self.assertAlmostEqual (
            dihedral_wing.wing_area_projected / flat_polar.vlm_wing.wing_area_projected,
            cosine, delta=1e-10)
        self.assertAlmostEqual (
            dihedral_results[VLM_Var.WING_LIFT] / flat_results[VLM_Var.WING_LIFT],
            cosine, delta=0.002)
        self.assertAlmostEqual (
            dihedral_results[VLM_Var.WING_CL] / flat_results[VLM_Var.WING_CL],
            1.0, delta=0.01)


    def test_zero_dihedral_matches_flat_wing (self):
        flat_polar = real_t1_polar ()
        flat_op_point = flat_polar.opPoint_at (2.0)
        flat_results = flat_op_point.aero_results

        zero_dihedral_wing = VLM_Wing (
            flat_polar.vlm_wing._wing, apply_dihedral=True)
        zero_dihedral_polar = real_t1_polar (vlm_wing=zero_dihedral_wing)
        zero_dihedral_op_point = zero_dihedral_polar.opPoint_at (2.0)
        zero_dihedral_results = zero_dihedral_op_point.aero_results

        for flat_panel, zero_dihedral_panel in zip (
                flat_polar.vlm_wing.panels, zero_dihedral_wing.panels, strict=True):
            for corner in ("p0", "p1", "p2", "p3"):
                np.testing.assert_allclose (
                    getattr (zero_dihedral_panel, corner), getattr (flat_panel, corner))

        result_vars = (VLM_Var.WING_CL, VLM_Var.WING_CD, VLM_Var.WING_CD_IND,
                       VLM_Var.WING_CM, VLM_Var.WING_LIFT, VLM_Var.WING_DRAG)
        np.testing.assert_allclose (
            [zero_dihedral_results[result_var] for result_var in result_vars],
            [flat_results[result_var] for result_var in result_vars])
        np.testing.assert_allclose (zero_dihedral_results[VLM_Var.CL], flat_results[VLM_Var.CL])


    def test_full_t1_wing_polar_generates_end_to_end (self):

        polar = real_t1_polar ()                   # pre-baked polars - no generation needed, fast
        polar.generate_polar (alpha_start=-2.0, alpha_max=8.0, step=2.0)

        self.assertTrue (polar.is_generated)
        self.assertTrue (polar.is_T1)
        self.assertGreater (len (polar.opPoints), 3)

        vtas_values = []
        for opPoint in polar.opPoints:
            self.assertFalse (opPoint.cl_max_reached)
            vtas_values.append (opPoint.vtas)

        # T1: vtas is fixed by Re alone - the same value at every opPoint, unlike T2
        self.assertEqual (len (set (vtas_values)), 1)

        with tempfile.TemporaryDirectory () as directory:
            path = str (Path (directory) / "t1_polar.csv")
            polar.export_to_csv (path)

            with open (path, encoding="utf-8") as csv_file:
                rows = csv_file.readlines ()

            self.assertEqual (len (rows), len (polar.opPoints) + 1)     # header + one row per opPoint
            self.assertIn ("T1", rows[1])



class TestVLMT2Integration (unittest.TestCase):

    @pytest.mark.slow
    def test_full_t2_wing_polar_generates_end_to_end (self):
        """Marked slow: drives real NeuralFoil generation for T2's Re-grid bootstrap and
        per-section grids, unlike T1 which reuses the wing's pre-baked polars."""

        polar = real_t2_polar (wing_load=8.0)
        polar.generate_polar (alpha_start=-2.0, alpha_max=10.0, step=1.0)

        self.assertTrue (polar.is_generated)
        self.assertTrue (polar.is_T2)
        self.assertGreater (len (polar.opPoints), 3)                   # some leading alphas are invalid for T2, skipped

        wing_area = polar.vlm_wing.wing_area_projected
        weight    = polar.t2_wing_load * wing_area * 9.81

        vtas_values     = []
        cl_max_values   = []
        for opPoint in polar.opPoints:
            results = opPoint.aero_results
            lift = results[VLM_Var.WING_LIFT]
            self.assertAlmostEqual (lift, weight, places=4)             # Lift == Weight, by construction
            vtas_values.append (opPoint.vtas)
            cl_max_values.append (results[VLM_Var.CL_MAX_AIRFOIL][0])   # airfoil cl_max of the root stripe

        # vtas must meaningfully decrease as alpha (and so cl) increases
        self.assertGreater (vtas_values[0] - vtas_values[-1], 1.0)
        self.assertEqual (vtas_values, sorted (vtas_values, reverse=True))

        # T2's local Re varies with cl, so the root stripe's airfoil cl_max must vary
        # across opPoints too - a flat/constant cl_max here means it was (wrongly)
        # resolved once at the polar's nominal Re instead of per-opPoint
        self.assertGreater (max (cl_max_values) - min (cl_max_values), 0.01)

        # the full export pipeline must also work without crashing
        with tempfile.TemporaryDirectory () as directory:
            path = str (Path (directory) / "t2_polar.csv")
            polar.export_to_csv (path)

            with open (path, encoding="utf-8") as csv_file:
                rows = csv_file.readlines ()

            self.assertEqual (len (rows), len (polar.opPoints) + 1)     # header + one row per opPoint
            self.assertIn ("T2", rows[1])
