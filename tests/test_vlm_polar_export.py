import csv
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace

import numpy as np

from planformcreator2.model.VLM_wing import VLM_Polar, VLM_Var


CM_REF_X = 0.07
MAC      = 0.2


class TestVLMPolarExport(unittest.TestCase):

    def make_polar(self, generated=True):
        results = [
            {VLM_Var.WING_ALPHA: -1.0, VLM_Var.WING_CL: -0.1, VLM_Var.WING_CD_IND: 0.0002,
             VLM_Var.WING_CD_AIRFOIL: 0.008, VLM_Var.WING_CD: 0.0082, VLM_Var.WING_CM: -0.04,
             VLM_Var.WING_LIFT: -5.0, VLM_Var.WING_DRAG: 0.4, VLM_Var.WING_GLIDE: -12.2},
            {VLM_Var.WING_ALPHA: 0.0, VLM_Var.WING_CL: 0.0, VLM_Var.WING_CD_IND: 0.0,
             VLM_Var.WING_CD_AIRFOIL: 0.007, VLM_Var.WING_CD: 0.007, VLM_Var.WING_CM: -0.05,
             VLM_Var.WING_LIFT: 0.0, VLM_Var.WING_DRAG: 0.35, VLM_Var.WING_GLIDE: 0.0},
            # near stall: no drag and moment from the airfoil polars
            {VLM_Var.WING_ALPHA: 9.0, VLM_Var.WING_CL: 1.0, VLM_Var.WING_CD_IND: 0.02,
             VLM_Var.WING_LIFT: 50.0},
        ]

        polar = object.__new__(VLM_Polar)
        polar._root_polar_def = None
        polar._vtas = 25.4
        polar._use_viscous_loop = True
        polar._is_polar_generated = generated
        polar.vlm_wing = SimpleNamespace(_wing=SimpleNamespace(name="TestWing"),
                                         cm_ref_x=CM_REF_X, mac=MAC)
        polar._opPoints_dict = {r[VLM_Var.WING_ALPHA]: SimpleNamespace(aero_results=r, vtas=25.4) for r in results}
        return polar

    def export_rows(self, polar, **kwargs):
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / "polar.csv"
            polar.export_to_csv(str(path), **kwargs)
            with path.open(encoding="utf-8", newline="") as stream:
                return list(csv.reader(stream))

    def export_table(self, polar, **kwargs):
        """ the exported file as (header, list of rows as dict) """

        rows = self.export_rows(polar, **kwargs)
        return rows[0], [dict(zip(rows[0], row)) for row in rows[1:]]

    def test_meta_data_are_columns_of_the_table(self):
        header, rows = self.export_table(self.make_polar(), app_version="5.0.2")

        self.assertEqual(header,
                         ["Program", "Plane", "Polar type", "Polar name", "alpha [deg]", "CL", "CDi", "CDv", "CD",
                          "Cm", "QInf", "XCP", "Lift [N]", "Drag [N]", "CL/CD", "Cm ref x [m]", "MAC [m]"])
        self.assertEqual(len(rows), 2)                                # opPoint close to stall without cd, cm is skipped

        for row in rows:                                              # same meta data in every row
            self.assertEqual(row["Program"], "PC2 v5.0.2")
            self.assertEqual(row["Plane"], "TestWing")
            self.assertEqual(row["Polar type"], "T1")
            self.assertEqual(row["Polar name"], "T1-25.4")
            self.assertEqual(row["QInf"], "25.40")
            self.assertEqual(row["Cm ref x [m]"], "0.0700")
            self.assertEqual(row["MAC [m]"], "0.2000")

    def test_file_has_no_header_block(self):
        rows = self.export_rows(self.make_polar())

        self.assertEqual(rows[0][0], "Program")                        # table starts in the first line
        self.assertTrue(all(len(row) == len(rows[0]) for row in rows))
        self.assertFalse(any(not any(row) for row in rows))           # no empty lines

    def test_header_is_plain_ascii(self):
        """ no special characters like the degree sign - Excel guesses the encoding of a csv file """

        header = self.export_rows(self.make_polar())[0]

        self.assertTrue(all(name.isascii() for name in header))

    def test_app_name_and_version_in_column_program(self):
        polar = self.make_polar()

        self.assertEqual(self.export_table(polar, app_name="MyApp", app_version="1.2")[1][0]["Program"], "MyApp v1.2")
        self.assertEqual(self.export_table(polar, app_name="MyApp")[1][0]["Program"], "MyApp")
        self.assertEqual(self.export_table(polar)[1][0]["Program"], "PC2")


    def test_values_per_opPoint(self):
        _, rows = self.export_table(self.make_polar())
        first = rows[0]

        self.assertEqual(first["alpha [deg]"], "-1.00")
        self.assertEqual(first["CL"], "-0.100")
        self.assertEqual(first["CDv"], "0.00800")
        self.assertEqual(first["QInf"], "25.40")
        self.assertEqual(first["Lift [N]"], "-5.00")

    def test_empty_xcp_at_zero_lift(self):
        _, rows = self.export_table(self.make_polar())
        zero_cl = rows[1]

        self.assertEqual(zero_cl["CL"], "0.000")
        self.assertEqual(zero_cl["XCP"], "")                      # cl = 0: no centre of pressure
        self.assertEqual(zero_cl["CD"], "0.00700")                # other values are still written

    def test_opPoints_without_drag_and_moment_are_skipped(self):
        _, rows = self.export_table(self.make_polar())

        self.assertEqual([row["alpha [deg]"] for row in rows], ["-1.00", "0.00"])      # alpha 9.0 has CL, but no CD and Cm

    def test_xcp_follows_moment_reference(self):
        polar = self.make_polar()

        # nose-down moment (cm < 0) lies behind the reference point
        xcp = polar.xcp_of(np.array([-0.05, 0.0, 0.02]), np.array([0.5, 0.5, 0.5]))

        self.assertAlmostEqual(xcp[0], CM_REF_X + 0.05 * MAC / 0.5)
        self.assertAlmostEqual(xcp[1], CM_REF_X)
        self.assertAlmostEqual(xcp[2], CM_REF_X - 0.02 * MAC / 0.5)

    def test_xcp_not_finite_at_zero_lift(self):
        xcp = self.make_polar().xcp_of(np.array([-0.05]), np.array([0.0]))

        self.assertFalse(np.isfinite(xcp[0]))

    def test_not_generated_polar_is_generated_on_export(self):
        polar = self.make_polar(generated=False)
        polar.generate_polar = lambda: setattr(polar, "_is_polar_generated", True)

        rows = self.export_rows(polar)

        self.assertTrue(polar.is_generated)
        self.assertEqual(rows[0][0], "Program")
        self.assertEqual(len(rows), 3)

    def test_polar_which_cannot_be_generated_raises(self):
        polar = self.make_polar(generated=False)
        polar.generate_polar = lambda: None

        with tempfile.TemporaryDirectory() as directory:
            with self.assertRaises(ValueError):
                polar.export_to_csv(str(Path(directory) / "polar.csv"))
            self.assertFalse((Path(directory) / "polar.csv").exists())


if __name__ == "__main__":
    unittest.main()
