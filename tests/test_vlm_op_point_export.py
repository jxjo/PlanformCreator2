import csv
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace

import numpy as np

from planformcreator2.model.VLM_wing import VLM_OpPoint, VLM_Var


class TestVLMOpPointExport(unittest.TestCase):

    def make_op_point(self, transitions=True):
        values = {
            VLM_Var.Y: np.array([0.1, 0.3]),
            VLM_Var.CL: np.array([0.4, 0.5]),
            VLM_Var.ALPHA_IND: np.array([0.7, 0.8]),
            VLM_Var.CD_AIRFOIL: np.array([0.01, 0.02]),
            VLM_Var.CD_IND: np.array([0.003, 0.004]),
            VLM_Var.CM_VLM: np.array([-0.02, -0.03]),
            VLM_Var.CM_AIRFOIL: np.array([-0.04, -0.05]),
            VLM_Var.CL_VLM: np.array([0.41, 0.51]),
            VLM_Var.CL_VLM_LINEAR: np.array([0.39, 0.49]),
            VLM_Var.ALPHA: np.array([5.0, 5.0]),
            VLM_Var.ALPHA_EFF: np.array([4.3, 4.2]),
            VLM_Var.ALPHA0_AIRFOIL: np.array([-1.0, -1.1]),
            VLM_Var.CD: np.array([0.013, 0.024]),
            VLM_Var.LIFT_SPAN: np.array([20.0, 25.0]),
            VLM_Var.DRAG_IND_SPAN: np.array([0.2, 0.3]),
            VLM_Var.DRAG_AIRFOIL_SPAN: np.array([1.0, 1.2]),
            VLM_Var.MOMENT_SPAN: np.array([-0.5, -0.6]),
            VLM_Var.CM: np.array([-0.06, -0.08]),
            VLM_Var.XTRT: np.array([0.8, 0.7]) if transitions else np.full(2, np.nan),
            VLM_Var.XTRB: np.array([1.0, 0.9]) if transitions else np.full(2, np.nan),
            VLM_Var.ERROR_MASK: np.array([False, True]),
            VLM_Var.MAX_MASK: np.array([False, False]),
            VLM_Var.WING_CL: 0.6,
            VLM_Var.WING_CD: 0.02,
            VLM_Var.WING_CD_IND: 0.006,
            VLM_Var.WING_CD_AIRFOIL: 0.014,
            VLM_Var.WING_EFFICIENCY: 0.6**2 / (np.pi * 7.0 * 0.006),
            VLM_Var.WING_CM: -0.07,
            VLM_Var.WING_CM_VLM: -0.03,
            VLM_Var.WING_CM_AIRFOIL: -0.04,
            VLM_Var.WING_MOMENT: -2.0,
        }
        stripes = [
            SimpleNamespace(
                xtrt=np.array([0.8, 0.8]),
                xtrb=np.array([1.0, 1.0]),
                _interpolate_at_cl=lambda cl, values: float (np.interp (cl, [0.0, 1.0], values)),
            ),
            SimpleNamespace(
                xtrt=np.array([0.7, 0.7]),
                xtrb=np.array([0.9, 0.9]),
                _interpolate_at_cl=lambda cl, values: float (np.interp (cl, [0.0, 1.0], values)),
            ),
        ] if transitions else []
        polar = SimpleNamespace(
            vlm_wing=SimpleNamespace(
                _wing=SimpleNamespace(name="TestWing"),
                stripes_chord=np.array([0.2, 0.15]),
                wing_ar_projected=7.0,
            ),
            name="T1-test-VLM",
            vtas=25.5,
            q_dyn=1.225 / 2.0 * 25.5 ** 2,
            is_T1=True,
            is_T2=False,
            airfoil_polar_stripes=stripes,
        )
        op_point = object.__new__(VLM_OpPoint)
        op_point.polar = polar
        op_point.alpha = 5.0
        op_point._aero_results = values
        return op_point

    def export_rows(self, op_point, **kwargs):
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / "op_point.csv"
            op_point.export_to_csv(str(path), **kwargs)
            with path.open(encoding="utf-8", newline="") as stream:
                return list(csv.reader(stream))

    def export_table(self, op_point, **kwargs):
        """ the exported file as (header, list of rows as dict) """

        rows = self.export_rows(op_point, **kwargs)
        return rows[0], [dict(zip(rows[0], row)) for row in rows[1:]]

    def test_report_is_a_plain_table_with_meta_data_and_totals_in_columns(self):
        header, table = self.export_table(self.make_op_point(), app_name="PC2", app_version="5.0.2")
        rows = self.export_rows(self.make_op_point())

        self.assertEqual(header[:6], ["Program", "Plane", "Polar type", "Polar name", "QInf", "y-span [m]"])
        self.assertEqual(len(table), 2)                                        # one row per stripe
        self.assertTrue(all(len(row) == len(header) for row in rows))          # no header block
        self.assertFalse(any(not any(row) for row in rows))                    # no empty line

        for row in table:                                                      # same meta data and totals in every row
            self.assertEqual(row["Program"], "PC2 v5.0.2")
            self.assertEqual(row["Plane"], "TestWing")
            self.assertEqual(row["Polar type"], "T1")
            self.assertEqual(row["Polar name"], "T1-test-VLM")
            self.assertEqual(row["QInf"], "25.50")
            self.assertEqual(row["Wing CL"], "0.600")
            self.assertEqual(row["Wing CD"], "0.02000")
            self.assertEqual(row["Wing CD induced"], "0.00600")
            self.assertEqual(row["Wing CD airfoil"], "0.01400")
            self.assertEqual(row["Wing Cm"], "-0.070")
            self.assertEqual(row["Wing Cm VLM"], "-0.030")
            self.assertEqual(row["Wing Cm airfoil"], "-0.040")
            self.assertEqual(row["Wing Moment [N*m]"], "-2.00")
            self.assertEqual(row["e aero"], f"{self.make_op_point().aero_results[VLM_Var.WING_EFFICIENCY]:.3f}")

        self.assertEqual(table[0]["Alpha [deg]"], "5.00")

    def test_report_contains_right_half_strip_rows(self):
        header, table = self.export_table(self.make_op_point())

        self.assertEqual(table[0]["Ai [deg]"], "-0.700")
        self.assertEqual((table[0]["Xtr top"], table[0]["Xtr bottom"]), ("0.800", "1.000"))
        self.assertEqual(table[0]["Cl"], "0.400")
        self.assertNotIn("Ai Trefftz [deg]", header)
        self.assertEqual(len(header), len(set(header)))                        # no duplicate columns
        self.assertEqual(header, [name.strip() for name in header])            # no blanks around the names
        self.assertTrue(all(name.isascii() for name in header))                # no special characters like the degree sign
        self.assertIn("Lift [N/m]", header)

    def test_transition_values_are_exported_when_unavailable(self):
        header, _ = self.export_table(self.make_op_point(transitions=False))

        self.assertIn("Xtr top", header)
        self.assertIn("Xtr bottom", header)

    def test_elliptical_induced_drag_coefficient(self):
        op_point = self.make_op_point()

        self.assertAlmostEqual(op_point.Cd_ind_elliptical, 0.6**2 / (np.pi * 7.0))


    def test_zero_values_can_converge(self):
        self.assertTrue(VLM_OpPoint._converged(
            np.array([0.0, 0.0]), np.array([0.0, 0.0])))
        self.assertFalse(VLM_OpPoint._converged(
            np.array([0.0, np.nan]), np.array([0.01, np.nan])))


    def test_viscous_cp_masks_non_finite_stripes(self):
        op_point = object.__new__(VLM_OpPoint)
        op_point._cl_max_reached = True
        op_point._cp = np.arange(1.0, 5.0)
        op_point._aero_results = {
            VLM_Var.CL: np.array([np.nan, 0.3]),
        }
        op_point.polar = SimpleNamespace(
            vlm_wing=SimpleNamespace(n_panels=4, nx_panels=2))

        np.testing.assert_array_equal(
            op_point.Cp_viscous_panels,
            np.array([0.0, 0.0, 3.0, 4.0]))


    def test_lift_coefficient_uses_panel_reference_area(self):
        wing = SimpleNamespace(
            n_panels=1,
            nx_panels=1,
            panels_normal=np.array([[0.0, 0.0, 1.0]]),
            panels_area=np.array([0.4]),
            wing_area_3d=0.8,
            wing_area_projected=0.8,
            stripes_y=np.array([0.25]),
            stripes_width=np.array([0.5]),
            stripes_width_y_3d=np.array([0.5]),
            stripes_chord=np.array([0.8]),
            stripes_twist=np.zeros(1),
        )
        op_point = object.__new__(VLM_OpPoint)
        op_point.polar = SimpleNamespace(is_T1=True, q_dyn=10.0, vlm_wing=wing)
        op_point.alpha = 3.0
        op_point._cl_max_reached = False
        op_point._has_vlm_error = False

        results = op_point._calc_lift_coefficients(
            np.array([0.5]),
            np.zeros(1),
            np.array([-1.0]),
            np.array([1.0]),
        )

        self.assertAlmostEqual(results[VLM_Var.WING_CL], 0.5)
        np.testing.assert_allclose(results[VLM_Var.ALPHA], [3.0])
        self.assertNotIn(VLM_Var.WING_LIFT, results)


    def test_local_lift_coefficient_uses_projected_stripe_width(self):
        angle = np.radians(30.0)
        wing = SimpleNamespace(
            n_panels=1,
            nx_panels=1,
            panels_normal=np.array([[0.0, -np.sin(angle), np.cos(angle)]]),
            panels_area=np.array([0.4]),
            wing_area_3d=0.8,
            wing_area_projected=0.8 * np.cos(angle),
            stripes_y=np.array([0.25]),
            stripes_width=np.array([0.5]),
            stripes_width_y_3d=np.array([0.5 * np.cos(angle)]),
            stripes_chord=np.array([0.8]),
            stripes_twist=np.zeros(1),
        )
        op_point = object.__new__(VLM_OpPoint)
        op_point.polar = SimpleNamespace(is_T1=True, q_dyn=10.0, vlm_wing=wing)
        op_point.alpha = 3.0

        results = op_point._calc_lift_coefficients(
            np.array([0.5]), np.zeros(1), np.array([-1.0]), np.array([1.0]))

        self.assertAlmostEqual(results[VLM_Var.CL_VLM][0], 0.5)


    def test_wing_moment_coefficients_are_separated(self):
        wing = SimpleNamespace(
            n_panels=2,
            nx_panels=1,
            wing_area_projected=0.8,
            stripes_chord=np.array([0.8, 0.8]),
            stripes_width=np.array([0.5, 0.5]),
            stripes_width_y_3d=np.array([0.5, 0.5]),
            mac=0.2,
            cm_ref_x=0.1,
            aerogrid={"offset_l": np.array([[0.0, 0.1, 0.0],
                                             [0.1, 0.7, 0.0]])},
            panels_normal=np.array([[0.0, 0.0, 1.0],
                                    [0.0, 0.0, 1.0]]),
            panels_area=np.array([0.4, 0.4]),
        )
        polar = SimpleNamespace(
            vlm_wing=wing,
            cm_at_stripes=lambda cl, stripe_polars=None: np.full(cl.shape, -0.1),
        )
        op_point = object.__new__(VLM_OpPoint)
        op_point.polar = polar
        results = {VLM_Var.CL: np.array([0.4, 0.3])}

        moments = op_point._calc_moment(
            results, [], q_dyn=10.0, cp=np.array([0.5, 0.5]))

        self.assertAlmostEqual(moments[VLM_Var.WING_CM_VLM], 0.25)
        self.assertAlmostEqual(moments[VLM_Var.WING_CM_AIRFOIL], -0.8)
        self.assertAlmostEqual(
            moments[VLM_Var.WING_CM],
            moments[VLM_Var.WING_CM_VLM] + moments[VLM_Var.WING_CM_AIRFOIL])


    def test_airfoil_pitching_moment_uses_projected_stripe_width(self):
        angle = np.radians(30.0)
        wing = SimpleNamespace(
            n_panels=1,
            nx_panels=1,
            wing_area_projected=0.8 * np.cos(angle),
            stripes_chord=np.array([0.8]),
            stripes_width=np.array([0.5]),
            stripes_width_y_3d=np.array([0.5 * np.cos(angle)]),
            mac=0.2,
            cm_ref_x=0.1,
            aerogrid={"offset_l": np.array([[0.1, 0.2, 0.0]])},
            panels_normal=np.array([[0.0, -np.sin(angle), np.cos(angle)]]),
            panels_area=np.array([0.4]),
        )
        polar = SimpleNamespace(
            vlm_wing=wing,
            cm_at_stripes=lambda cl, stripe_polars=None: np.full(cl.shape, -0.1),
        )
        op_point = object.__new__(VLM_OpPoint)
        op_point.polar = polar

        moments = op_point._calc_moment(
            {VLM_Var.CL: np.array([0.4])}, [], q_dyn=10.0, cp=np.array([0.5]))

        self.assertAlmostEqual(
            moments[VLM_Var.WING_CM_AIRFOIL], -0.4)


    def test_trefftz_drag_matches_rectangular_xflr_reference(self):
        velocity = 31.8
        chord = 0.23
        strip_cl = np.array([
            0.471635, 0.469174, 0.463850, 0.454700,
            0.439779, 0.415015, 0.371290, 0.281956,
        ])
        y_edges = np.linspace(0.0, 1.0, len(strip_cl) + 1)
        panels_by_stripe = [
            [SimpleNamespace(
                p0=np.array([0.0, y_edges[index], 0.0]),
                p3=np.array([0.0, y_edges[index + 1], 0.0]),
            ) for _ in range(4)]
            for index in range(len(strip_cl))
        ]
        wing = SimpleNamespace(
            ny_panels=len(strip_cl),
            nx_panels=4,
            wing_area_projected=2.0 * chord,
            wing_ar_projected=2.0**2 / (2.0 * chord),
            stripes_chord=np.full(len(strip_cl), chord),
            stripes_y=(y_edges[:-1] + y_edges[1:]) / 2.0,
            stripes_width=np.diff(y_edges),
            panels_by_stripe=panels_by_stripe,
            aerogrid={"l": np.full(len(strip_cl) * 4, chord / 4.0)},
        )
        polar = SimpleNamespace(
            vlm_wing=wing,
            vtas=velocity,
            q_dyn=0.5 * 1.225 * velocity**2,
            is_T1=True,
            is_T2=False,
        )
        op_point = object.__new__(VLM_OpPoint)
        op_point.polar = polar
        op_point._cp = np.repeat(strip_cl, 4)
        op_point._aero_results = {
            VLM_Var.WING_CL: 0.421985,
            VLM_Var.WING_CD_IND: 0.007828,
        }

        trefftz = op_point._calc_drag_induced(
            polar.q_dyn, op_point._cp)

        self.assertAlmostEqual(trefftz[VLM_Var.WING_CD_IND], 0.006328, delta=0.0001)
        self.assertEqual(op_point._aero_results[VLM_Var.WING_CD_IND], 0.007828)
        self.assertEqual(len(trefftz[VLM_Var.ALPHA_IND]), len(strip_cl))

        flat_centers = wing.stripes_y.copy()
        dihedral = np.radians(30.0)
        for index, stripe in enumerate(panels_by_stripe):
            for panel in stripe:
                panel.p0[1:] = (y_edges[index] * np.cos(dihedral),
                                y_edges[index] * np.sin(dihedral))
                panel.p3[1:] = (y_edges[index + 1] * np.cos(dihedral),
                                y_edges[index + 1] * np.sin(dihedral))

        wing.stripes_y = flat_centers
        trefftz_with_flat_centers = op_point._calc_drag_induced(polar.q_dyn, op_point._cp)
        wing.stripes_y = flat_centers * np.cos(dihedral)
        trefftz_with_physical_centers = op_point._calc_drag_induced(polar.q_dyn, op_point._cp)
        self.assertAlmostEqual(
            trefftz_with_flat_centers[VLM_Var.WING_CD_IND],
            trefftz_with_physical_centers[VLM_Var.WING_CD_IND])

    def test_drag_uses_trefftz_results(self):
        velocity = 31.8
        chord = 0.23
        strip_cl = np.array([0.471635, 0.469174, 0.463850, 0.454700,
                             0.439779, 0.415015, 0.371290, 0.281956])
        y_edges = np.linspace(0.0, 1.0, len(strip_cl) + 1)
        wing = SimpleNamespace(
            ny_panels=len(strip_cl),
            nx_panels=4,
            wing_area_projected=2.0 * chord,
            wing_ar_projected=2.0**2 / (2.0 * chord),
            stripes_chord=np.full(len(strip_cl), chord),
            stripes_y=(y_edges[:-1] + y_edges[1:]) / 2.0,
            stripes_width=np.diff(y_edges),
            panels_by_stripe=[
                [SimpleNamespace(
                    p0=np.array([0.0, y_edges[index], 0.0]),
                    p3=np.array([0.0, y_edges[index + 1], 0.0]),
                ) for _ in range(4)]
                for index in range(len(strip_cl))
            ],
            aerogrid={"l": np.full(len(strip_cl) * 4, chord / 4.0)},
        )
        results = {
            VLM_Var.CL: strip_cl,
            VLM_Var.CL_VLM: strip_cl,
            VLM_Var.ALPHA_EFF: np.full(len(strip_cl), 2.0),
            VLM_Var.WING_CL: 0.421985,
        }

        polar = SimpleNamespace(
            vlm_wing=wing,
            vtas=velocity,
            q_dyn=0.5 * 1.225 * velocity**2,
            is_T1=True,
            is_T2=False,
            cd_at_stripes=lambda cl, stripe_polars=None: np.full(cl.shape, 0.01),
            xtr_at_stripes=lambda cl, stripe_polars=None: (
                np.full(cl.shape, np.nan), np.full(cl.shape, np.nan)),
        )
        op_point = object.__new__(VLM_OpPoint)
        op_point.polar = polar
        op_point._aero_results = results.copy()
        op_point._cp = np.repeat(strip_cl, 4)
        op_point.alpha = 5.0

        drag = op_point._calc_drag(results, [], polar.q_dyn, op_point._cp)

        self.assertAlmostEqual(drag[VLM_Var.WING_CD_IND], 0.006328, delta=0.0001)
        self.assertAlmostEqual(drag[VLM_Var.WING_CD],
                        drag[VLM_Var.WING_CD_IND] + drag[VLM_Var.WING_CD_AIRFOIL], delta=1e-10)
        self.assertAlmostEqual(drag[VLM_Var.WING_EFFICIENCY],
                               results[VLM_Var.WING_CL]**2 /
                               (np.pi * wing.wing_ar_projected * drag[VLM_Var.WING_CD_IND]))
        self.assertNotIn("alpha induced (Trefftz)", drag)
        self.assertNotIn("cd induced (Trefftz)", drag)


if __name__ == "__main__":
    unittest.main()
