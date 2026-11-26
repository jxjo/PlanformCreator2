"""
End-to-end integration tests for VLM wing polar generation (T1 and T2) against a real
template wing - these prove the whole system works together, complementing the
API-focused and internals-focused test files.
"""

import tempfile
import unittest
from pathlib import Path

import pytest

from planformcreator2.model.VLM_wing import VLM_Var

from vlm_fixtures import real_t1_polar, real_t2_polar



class TestVLMT1Integration (unittest.TestCase):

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

        wing_area = polar.vlm_wing.wing_area_panels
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
