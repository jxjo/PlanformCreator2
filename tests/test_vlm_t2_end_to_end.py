"""
End-to-end integration test for T2 VLM polar generation against a real template wing.

Marked slow because it drives real NeuralFoil airfoil polar generation (T2's Re-grid
bootstrap + per-section grids) rather than using lightweight stubs like the rest of
the test_vlm suite.
"""

import tempfile
import unittest
from pathlib import Path

import pytest

from airfoileditor.model.polar_set import Polar_Definition
from planformcreator2.model.wing import Wing
from planformcreator2.model.VLM_wing import VLM_Var


TEMPLATE_PATH = Path (__file__).resolve ().parents[1] / "templates" / "Trapezoid.pc2"



class TestVLMT2EndToEndGeneration (unittest.TestCase):

    @pytest.mark.slow
    def test_full_t2_wing_polar_generates_end_to_end (self):

        wing = Wing (str (TEMPLATE_PATH))
        vlm_wing = wing.vlm_wing

        template = Polar_Definition ({"nf_model_size": "xlarge"})      # force NeuralFoil - fast and deterministic
        wing_load = 8.0                                                # kg/m² - typical model glider wing load

        polar = vlm_wing.polar_T2_at (wing_load, template)
        polar.generate_polar (alpha_start=-2.0, alpha_max=10.0, step=1.0)

        self.assertTrue (polar.is_generated)
        self.assertTrue (polar.is_T2)
        self.assertGreater (len (polar.opPoints), 3)                   # some leading alphas are invalid for T2, skipped

        wing_area = vlm_wing.wing_area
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
