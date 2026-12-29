"""
Tests of Wing_Solid, Exporter_STEP and the STEP writer - see doc/Wing_Solid_design.md §9, §10

Test wings in tests/test_solid:
    T1 simple_trapez   - trapezoid, one airfoil
    T2 simple_bezier   - Bezier chord distribution, one airfoil
    T3 simple_strak    - Bezier chord distribution, JX-MT-100 -> JX-MT-30, reference blends JX-MT-90 ... 40
    T4 simple_twisted  - like T3, twist -5° at the tip
    T5 thick_root      - 10% root airfoil, reduced to JX-MT-100 at 150 mm - strak kink
    T6 small_tip       - 1% tip chord - constant TE gap up to the tip, blended into a linear shear
"""

import re
import shutil
import tempfile
import unittest
from pathlib import Path
from unittest import mock

import numpy as np

from airfoileditor.base.spline              import Bezier
from airfoileditor.model.airfoil            import Airfoil
from planformcreator2.model.wing            import Wing
from planformcreator2.model.wing_solid      import (Wing_Solid, Status, Step_Status, SPAN_FIT_TOL, STEP_NAMES,
                                                    TIP_FOLD_TOL, TIP_SHEAR_FROM, TIP_SHEAR_TO)
from planformcreator2.model.wing_solid_geometry import (Airfoil_Solid, Station_Placement, bspline_basis,
                                                        clamped_knots, mesh_volume)
from planformcreator2.model.step_file       import Step_File, _real


SOLID_DIR  = Path (__file__).resolve ().parent / "test_solid"
TEST_WINGS = ("simple_trapez", "simple_bezier", "simple_strak", "simple_twisted")



def built_solid (name: str, **kwargs) -> Wing_Solid:
    """Wing_Solid of a test wing - built."""
    solid = Wing_Solid (Wing (str (SOLID_DIR / f"{name}.pc2")), **kwargs)
    solid.build ()
    return solid


def read_dat (path: Path) -> tuple[np.ndarray, np.ndarray]:
    """Upper and lower side (LE -> TE) of a .dat airfoil."""
    xy = np.loadtxt (path, skiprows=1)
    i  = int (np.argmin (xy[:, 0]))
    return xy[:i + 1][::-1], xy[i:]


def max_side_deviation (side: Bezier, ref: np.ndarray) -> float:
    """Max |y| deviation of a Bezier side from reference points (without LE and TE point)."""
    x, y = side.eval (np.linspace (0.0, 1.0, 2000), update_cache=False)
    mask = (ref[:, 0] > 0.002) & (ref[:, 0] < 0.998)
    return float (np.max (np.abs (np.interp (ref[mask, 0], x, y) - ref[mask, 1])))


def inflections (side: Bezier) -> int:
    """Number of inflection points of a Bezier side - sign changes of the curvature."""
    k = np.asarray (side.curvature (np.linspace (1e-4, 1.0 - 1e-4, 2001)))
    return int (np.count_nonzero (np.diff (np.sign (k))))



class BSplineHelperTests (unittest.TestCase):

    def test_basis_is_partition_of_unity (self):
        knots = clamped_knots ([0.2, 0.5, 0.55], 3)
        B     = bspline_basis (knots, 3, np.linspace (0.0, 1.0, 101))
        self.assertTrue (np.allclose (B.sum (axis=1), 1.0))
        self.assertEqual (B[0, 0], 1.0)
        self.assertEqual (B[-1, -1], 1.0)


    def test_single_span_basis_is_bernstein (self):
        bezier = Bezier ([0.0, 0.0, 0.3, 0.7, 1.0], [0.0, 0.05, 0.08, 0.03, 0.0])
        u      = np.linspace (0.0, 1.0, 37)
        B      = bspline_basis (clamped_knots ([], 4), 4, u)
        x, y   = bezier.eval (u, update_cache=False)
        self.assertTrue (np.allclose (B @ np.array (bezier.cpoints), np.column_stack ((x, y))))



class AirfoilSolidTests (unittest.TestCase):

    def setUp (self):
        self.airfoil = Airfoil_Solid ([(0, 0), (0, 0.03), (0.3, 0.08), (0.7, 0.04), (1, 0.001)],
                                      [(0, 0), (0, -0.02), (0.4, -0.03), (1, -0.001)], "test")


    def test_immutable (self):
        with self.assertRaises (ValueError):
            self.airfoil.upper_cpoints[1, 1] = 0.5


    def test_elevation_keeps_shape (self):
        elevated = self.airfoil.elevated (6, 7)
        self.assertEqual (elevated.degrees, (6, 7))
        u = np.linspace (0.0, 1.0, 50)
        for a, b in ((self.airfoil.upper, elevated.upper), (self.airfoil.lower, elevated.lower)):
            self.assertTrue (np.allclose (np.asarray (a.eval (u, update_cache=False)),
                                          np.asarray (b.eval (u, update_cache=False))))


    def test_blend (self):
        other = Airfoil_Solid (self.airfoil.upper_cpoints * [1, 0.5], self.airfoil.lower_cpoints * [1, 0.5])
        half  = Airfoil_Solid.blend (self.airfoil, other, 0.5)
        self.assertTrue (np.allclose (half.upper_cpoints[:, 1], self.airfoil.upper_cpoints[:, 1] * 0.75))
        self.assertIs (Airfoil_Solid.blend (self.airfoil, other, 0.0), self.airfoil)
        with self.assertRaises (ValueError):
            Airfoil_Solid.blend (self.airfoil, self.airfoil.elevated (5, 3), 0.5)


    def test_te_gap_exact_and_le_untouched (self):
        w_upper, w_lower = self.airfoil.te_gap_weights (0.8)
        gapped = self.airfoil.with_te_gap (0.01, w_upper, w_lower)
        self.assertAlmostEqual (gapped.te_gap, 0.02)
        self.assertTrue (np.allclose (gapped.upper_cpoints[:2], self.airfoil.upper_cpoints[:2]))
        self.assertTrue (np.allclose (gapped.lower_cpoints[:2], self.airfoil.lower_cpoints[:2]))
        self.assertAlmostEqual (self.airfoil.te_gap, 0.002)                 # original unchanged


    def test_te_gap_shear_keeps_shape (self):
        """Thin tip airfoil, gap 4 x thickness - the smoothstep ramp adds inflections, the shear keeps them and the LE."""
        upper   = [(0, 0), (0, 0.01), (0.05, 0.03), (0.4, 0.03), (0.6, 0.02), (0.8, 0.01), (1, 0)]
        thin    = Airfoil_Solid (upper, [(x, -y) for x, y in upper], "thin")
        ramped  = thin.with_te_gap (0.1, *thin.te_gap_weights (0.8))
        sheared = thin.with_te_gap (0.1, *thin.shear_weights ())
        self.assertAlmostEqual (sheared.te_gap, 0.2)
        for original, ramp, shear in ((thin.upper, ramped.upper, sheared.upper),
                                      (thin.lower, ramped.lower, sheared.lower)):
            self.assertEqual   (inflections (shear), inflections (original))
            self.assertGreater (inflections (ramp),  inflections (original))
        self.assertTrue (np.allclose (sheared.le_curvature, thin.le_curvature))
        self.assertTrue (np.allclose (sheared.upper_cpoints[:2], thin.upper_cpoints[:2]))


    def test_le_angle (self):
        self.assertAlmostEqual (self.airfoil.le_angle, 0.0)
        kinked = Airfoil_Solid (self.airfoil.upper_cpoints, [(0, 0), (0.01, -0.02), (0.4, -0.03), (1, -0.001)])
        self.assertAlmostEqual (kinked.le_angle, np.degrees (np.arctan (0.5)))



class StationPlacementTests (unittest.TestCase):

    def test_to_normalized_is_inverse (self):
        placement = Station_Placement (s=300, le_x=20, chord=150, twist=-3.5, gamma=0.1, y=298, z=30)
        points    = np.array ([[0.0, 0.0], [0.3, 0.07], [1.0, -0.01]])
        self.assertTrue (np.allclose (placement.to_normalized (placement.to_3d (points)), points))



class BezierBesideDatTests (unittest.TestCase):
    """A .dat airfoil with a .bez airfoil of the same name in its directory is Bezier based (P1)."""

    def test_dat_uses_bez_beside (self):
        bez = Airfoil.onFileType (str (SOLID_DIR / "simple_trapez_airfoils" / "JX-MT-100.bez"))
        bez.load ()
        ref = Airfoil_Solid.from_airfoil (bez)
        with tempfile.TemporaryDirectory () as tmp:
            dat_path = Path (tmp) / "JX-MT-100.dat"
            np.savetxt (dat_path, np.column_stack ((np.asarray (bez.x), np.asarray (bez.y))), header="JX-MT-100", comments="")
            dat = Airfoil.onFileType (str (dat_path))
            dat.load ()
            self.assertFalse (Airfoil_Solid.is_bezier_based (dat))                  # no .bez yet

            shutil.copy (SOLID_DIR / "simple_trapez_airfoils" / "JX-MT-100.bez", tmp)
            with self.assertLogs ("planformcreator2.model.wing_solid_geometry", level="DEBUG") as log:
                self.assertTrue (Airfoil_Solid.is_bezier_based (dat))
            self.assertIn ("JX-MT-100.bez", log.output[0])

            solid_airfoil = Airfoil_Solid.from_airfoil (dat)
            self.assertTrue (np.allclose (solid_airfoil.upper_cpoints, ref.upper_cpoints))
            self.assertTrue (np.allclose (solid_airfoil.lower_cpoints, ref.lower_cpoints))



class WingSolidTests (unittest.TestCase):

    @classmethod
    def setUpClass (cls):
        cls.solids = {name: built_solid (name) for name in TEST_WINGS}


    def test_builds_without_errors_within_fit_tolerance (self):
        for name, solid in self.solids.items ():
            with self.subTest (name):
                self.assertTrue (solid.is_ok, [str (m) for m in solid.messages])
                self.assertLess (solid.fit_max_dev, SPAN_FIT_TOL)
                self.assertEqual (solid.panels[0].brep.check (), [])


    def test_p4_warning_for_different_control_points (self):
        codes = [m.code for m in self.solids["simple_strak"].messages if m.status == Status.WARNING]
        self.assertIn ("P4_NCP_DIFFERENT", codes)
        self.assertEqual ([m for m in self.solids["simple_trapez"].messages if m.status != Status.INFO], [])


    def test_root_and_tip_airfoils_exact (self):
        for name, solid in self.solids.items ():
            for s, station in ((0.0, 0), (solid.span, -1)):
                with self.subTest (name, s=s):
                    a = solid.airfoil_at (s)
                    self.assertTrue (np.allclose (a.upper_cpoints, solid.panels[0].stations.airfoils[station].upper_cpoints, atol=1e-9))
                    self.assertTrue (np.allclose (a.lower_cpoints, solid.panels[0].stations.airfoils[station].lower_cpoints, atol=1e-9))


    def test_te_gap_along_span (self):
        solid = self.solids["simple_twisted"]
        for s in (0.0, 333.0, 777.0, 1000.0):
            a = solid.airfoil_at (s)
            chord = solid.placement_at (s).chord
            self.assertAlmostEqual (a.te_gap * chord, 0.5, delta=1e-3)


    def test_strak_matches_reference_blends (self):
        for name in ("simple_strak", "simple_twisted"):
            solid    = built_solid (name, te_gap=None)
            planform = solid.planform
            for pct in (90, 80, 70, 60, 50, 40):
                with self.subTest (name, cn=pct):
                    s = self._s_at_cn (planform, pct / 100)
                    upper, lower = read_dat (SOLID_DIR / f"{name}_airfoils" / f"JX-MT-{pct}.dat")
                    a = solid.airfoil_at (s)
                    deviation = max (max_side_deviation (a.upper, upper), max_side_deviation (a.lower, lower))
                    self.assertLess (deviation, 0.001)                      # < 0.1% chord


    def test_full_wing_step_file (self):
        solid = self.solids["simple_twisted"]
        with tempfile.TemporaryDirectory () as tmp:
            path = Path (tmp) / "wing.step"
            solid.write_step (path, full_wing=True, fuselage_width=80.0)
            text = path.read_text (encoding="ascii")

        self.assertTrue (text.startswith ("ISO-10303-21;"))
        self.assertEqual (text.count ("MANIFOLD_SOLID_BREP("), 2)
        self.assertEqual (text.count ("ADVANCED_FACE("), 10)
        self.assertEqual (text.count ("EDGE_CURVE("), 18)
        self.assertEqual (text.count ("SI_UNIT(.MILLI.,.METRE.)"), 1)
        self.assertEqual (text.count ("NEXT_ASSEMBLY_USAGE_OCCURRENCE("), 2)
        for name in ("Simple Twisted", "Simple Twisted right", "Simple Twisted left"):
            self.assertIn (f"PRODUCT('{name}','{name}'", text)

        defined    = set (map (int, re.findall (r"^#(\d+)=", text, flags=re.M)))
        referenced = set (map (int, re.findall (r"(?<!^)#(\d+)", text, flags=re.M)))
        self.assertTrue (referenced <= defined)


    def test_mirrored_brep_is_valid (self):
        solid = self.solids["simple_strak"]
        brep  = solid.breps ("left", 40.0)[0]
        self.assertEqual (brep.check (), [])
        self.assertTrue (np.all (brep.upper.cpoints[..., 1] <= -40.0 + 1e-9))
        # mirroring flips the orientation of the skins
        self.assertNotEqual (brep.faces[0].same_sense, solid.panels[0].brep.faces[0].same_sense)


    @staticmethod
    def _s_at_cn (planform, cn: float) -> float:
        """Span position of relative chord cn - bisection."""
        a, b = 0.0, planform.span
        for _ in range (60):
            m = (a + b) / 2
            a, b = (m, b) if planform.cn_at (m, fast=False) > cn else (a, m)
        return (a + b) / 2



class ThickRootTests (unittest.TestCase):
    """T5 - the span fit has to round the thickness kink at the end of the root transition."""

    @classmethod
    def setUpClass (cls):
        cls.solid = built_solid ("thick_root", te_gap=None)


    def test_builds_with_fit_warning_only (self):
        self.assertTrue (self.solid.is_ok, [str (m) for m in self.solid.messages])
        self.assertIn ("FIT_TOL", [m.code for m in self.solid.messages])
        self.assertEqual (self.solid.panels[0].brep.check (), [])


    def test_strak_kink_warning_at_section (self):
        kinks = [m for m in self.solid.messages if m.code == "STRAK_KINK"]
        self.assertEqual (len (kinks), 1)
        self.assertEqual (kinks[0].status, Status.WARNING)
        self.assertEqual (kinks[0].span_range, (150.0, 150.0))


    def test_thickness_close_to_strak (self):
        solid = self.solid
        for s in np.linspace (0.0, 400.0, 81):
            chord    = solid.placement_at (s).chord
            strak    = solid._blended (s, chord / solid.planform.chord_root).max_thickness * chord
            fitted   = solid.airfoil_at (s).max_thickness * chord
            self.assertLess (abs (fitted - strak), 0.2, f"s = {s:.0f} mm")


    def test_fit_tol_reports_surface_deviation (self):
        self.assertLess (self.solid.fit_max_dev, 0.1)
        self.assertAlmostEqual (self.solid.fit_max_at, 150.0)



class SmallTipTests (unittest.TestCase):
    """T6 - 1 % tip chord: constant TE gap up to the tip, its ramp blended into a linear shear."""

    @classmethod
    def setUpClass (cls):
        cls.solid = built_solid ("small_tip")


    def test_builds_within_fit_tolerance (self):
        solid = self.solid
        self.assertTrue (solid.is_ok, [str (m) for m in solid.messages])
        self.assertNotIn ("FIT_TOL",  [m.code for m in solid.messages])
        self.assertNotIn ("TIP_FOLD", [m.code for m in solid.messages])
        self.assertEqual (solid.panels[0].brep.check (), [])


    def test_tip_zone (self):
        zone = self.solid.tip_zone
        self.assertIn ("TIP_THIN", [m.code for m in self.solid.messages])
        self.assertGreater (zone.s_thin, 990.0)
        self.assertTrue (zone.s_zone < zone.s_thin < zone.s_shear < self.solid.span)


    def test_gap_constant (self):
        solid = self.solid
        for s in (500.0, 990.0, 995.0, 999.0, 1000.0):
            with self.subTest (s=s):
                chord   = solid.placement_at (s).chord
                airfoil = solid.airfoil_at (s)
                self.assertAlmostEqual (airfoil.te_gap * chord, 0.5, delta=1e-6)
                self.assertFalse (airfoil.sides_cross ())
        brep = solid.panels[0].brep                                     # also of the fitted solid
        w    = np.linspace (0.0, 1.0, 11)
        gap  = np.linalg.norm (brep.edges["te_upper"].curve.eval (w) - brep.edges["te_lower"].curve.eval (w), axis=1)
        self.assertTrue (np.allclose (gap, 0.5, atol=1e-3))


    def test_tip_rule_blends_to_shear (self):
        solid = self.solid
        t     = 0.5 / np.linspace (TIP_SHEAR_FROM, TIP_SHEAR_TO, 21)        # te_gap 0.5 mm
        shear = [solid.tip_rule (ti)[1] for ti in t]
        self.assertEqual ((shear[0], shear[-1]), (0.0, 1.0))
        self.assertTrue (np.all (np.diff (shear) > 0.0))
        self.assertEqual (solid.tip_rule (10.0), (0.5, 0.0))


    def test_tip_keeps_inflections (self):
        """Onshape feedback - no extra inflections of the thin tip airfoils opened by the gap (the ramp may smooth some)."""
        solid = self.solid
        for s in (995.0, 997.0, 998.0, 998.5, 999.0, 999.5, 1000.0):
            with self.subTest (s=s):
                raw     = solid._blended (s, solid.cn_at (s))
                station = solid.airfoil_at_station (solid.placement_at (s))
                self.assertLessEqual (inflections (station.upper), inflections (raw.upper))
                self.assertLessEqual (inflections (station.lower), inflections (raw.lower))



class RealWingTests (unittest.TestCase):
    """VJX.glide2 - real wing: 2.5° dihedral, 4 Bezier airfoils (6 and 7 control points), 1 % tip chord."""

    @classmethod
    def setUpClass (cls):
        cls.solid    = built_solid ("VJX.glide2")                       # flat is default
        cls.dihedral = built_solid ("VJX.glide2", flat=False)


    def test_builds_with_expected_messages (self):
        solid = self.solid
        self.assertTrue (solid.is_built, [str (m) for m in solid.messages])
        self.assertTrue (self.dihedral.is_built, [str (m) for m in self.dihedral.messages])
        self.assertEqual (solid.panels[0].brep.check (), [])
        codes = [m.code for m in solid.messages]
        self.assertNotIn ("P2_DIHEDRAL_KINK", codes)                    # constant dihedral - root is the bisector
        self.assertIn    ("P4_NCP_DIFFERENT", codes)
        self.assertIn    ("TIP_THIN",         codes)
        self.assertLess  (solid.fit_max_dev, 0.03)                     # rest: rounded strak kink at 100 mm
        self.assertAlmostEqual (solid.volume / 1000.0, 2633.5, delta=1.0)   # OpenCascade 2633.53 cm³


    def test_root_cap_in_symmetry_plane (self):
        u = np.linspace (0.0, 1.0, 50)
        for solid in (self.solid, self.dihedral):
            for skin in (solid.panels[0].fit.upper, solid.panels[0].fit.lower):
                self.assertLess (np.abs (skin.eval (u, np.array ([0.0]))[..., 1]).max (), 1e-9)


    def test_flat_in_xy_plane (self):
        for s in (0.0, 700.0, 1480.0):
            placement = self.solid.placement_at (s)
            self.assertEqual ((placement.gamma, placement.y, placement.z, placement.stretch), (0.0, s, 0.0, 1.0))
        self.assertAlmostEqual (self.solid.volume, self.dihedral.volume, delta=0.002 * self.solid.volume)


    def test_root_airfoil_stretched_by_dihedral (self):
        placement = self.dihedral.placement_at (0.0)
        self.assertAlmostEqual (placement.stretch, 1.0 / np.cos (np.radians (2.5)))
        self.assertEqual (self.dihedral.placement_at (700.0).stretch, 1.0)
        self.assertGreater (self.dihedral.placement_at (1480.0).z, 50.0)


    def test_tip_on_pc2_outline (self):
        """Variant 2 - the solid follows the PC2 outline up to the tip (no blend), tip cap of tip chord x gap."""
        solid = self.solid
        for s in (1000.0, 1470.0, solid.span):
            self.assertTrue (np.allclose (solid.le_te_at (s), solid.planform.le_te_at (s), atol=0.1))
        le, te = solid.le_te_at (solid.span)
        self.assertAlmostEqual (te - le, solid.chord_at (solid.span), delta=1e-9)


    def test_tip_regular (self):
        """Rhino feedback - no wiggles, no fold beyond the tip plane and no knot crowding at the steep tip."""
        fit   = self.solid.panels[0].fit
        w     = np.linspace (0.9, 1.0, 5001)
        for solid in (self.solid, self.dihedral):
            for name, sign in (("le", 1.0), ("te_upper", -1.0), ("te_lower", -1.0)):
                with self.subTest (flat=solid.flat, edge=name):
                    p = solid.panels[0].brep.edges[name].curve.eval (w)
                    self.assertTrue (np.all (np.diff (p[:, 1]) > -TIP_FOLD_TOL))         # y increasing - no fold
                    self.assertTrue (np.all (sign * np.diff (p[:, 0]) > 0.0))          # LE aft, TE forward - no wiggle
                    self.assertLessEqual (p[:, 1].max (), solid.span + TIP_FOLD_TOL)  # no overshoot of the tip
            self.assertNotIn ("TIP_FOLD", [m.code for m in solid.messages])
        knots = np.unique (fit.knots_w) * self.solid.span                # v = w for the single panel
        self.assertGreaterEqual (np.diff (knots).min (), 0.5 - 1e-6)            # H_MIN_TIP


    def test_tip_keeps_inflections (self):
        """Onshape curvature comb - the fitted surfaces near the tip have no extra inflections."""
        solid = self.solid
        for s in (1478.0, 1479.5, 1479.9, solid.span):
            with self.subTest (s=s):
                raw    = solid._blended (s, solid.cn_at (s))
                fitted = solid.airfoil_at (s)
                self.assertLessEqual (inflections (fitted.upper), inflections (raw.upper))
                self.assertLessEqual (inflections (fitted.lower), inflections (raw.lower))




class BuildStepTests (unittest.TestCase):
    """Build step framework - Step_Result, hook, stop on error, predecessor check (design §8.1.1)."""

    def test_steps_and_hook (self):
        solid  = Wing_Solid (Wing (str (SOLID_DIR / "simple_strak.pc2")))
        called = []
        self.assertTrue (all (step.status == Step_Status.PENDING for step in solid.steps))
        self.assertTrue (solid.build (on_step=called.append))

        self.assertEqual ([r.name for r in called], list (STEP_NAMES))
        self.assertTrue (solid.is_built)
        self.assertEqual (solid.steps[0].status, Step_Status.WARNING)            # P4
        self.assertEqual (solid.steps[0].messages[0].code, "P4_NCP_DIFFERENT")
        self.assertEqual (solid.steps[3].values["knots"], 3)                     # uniform - no refinement needed
        self.assertTrue (all (step.time > 0.0 for step in solid.steps))


    def test_error_stops_build (self):
        solid  = Wing_Solid (Wing (str (SOLID_DIR / "small_tip.pc2")))
        called = []
        with mock.patch.object (Airfoil_Solid, "sides_cross", return_value=True):
            self.assertFalse (solid.build (on_step=called.append))

        self.assertEqual (len (called), len (STEP_NAMES))
        self.assertFalse (solid.is_ok)
        self.assertEqual (solid.steps[2].status, Step_Status.ERROR)
        self.assertIn ("SIDES_CROSS", [m.code for m in solid.steps[2].messages])
        self.assertTrue (all (step.status == Step_Status.SKIPPED for step in solid.steps[3:]))
        with self.assertRaises (RuntimeError):
            solid.write_step ("never.step")


    def test_abort_by_hook (self):
        solid = Wing_Solid (Wing (str (SOLID_DIR / "simple_trapez.pc2")))
        self.assertFalse (solid.build (on_step=lambda r: r.name != "Build span stations"))
        self.assertEqual (solid.steps[2].status, Step_Status.OK)
        self.assertEqual (solid.steps[3].status, Step_Status.SKIPPED)


    def test_single_steps (self):
        solid = Wing_Solid (Wing (str (SOLID_DIR / "simple_trapez.pc2")))
        with self.assertRaises (RuntimeError):                                  # predecessor not done
            solid.fit_span ()
        for step in (solid.check_preconditions, solid.prepare_sections, solid.build_stations, solid.fit_span):
            self.assertTrue (step ().is_done)

        solid.build_stations ()                                                 # re-run resets the following
        self.assertEqual (solid.steps[3].status, Step_Status.PENDING)


    def test_exception_reported (self):
        solid = Wing_Solid (Wing (str (SOLID_DIR / "simple_trapez.pc2")))
        with mock.patch ("planformcreator2.model.wing_solid.DEV_MODE", False), \
             mock.patch.object (Wing_Solid, "_fit_panel", side_effect=ValueError ("boom")):
            self.assertFalse (solid.build ())

        self.assertEqual (solid.steps[3].status, Step_Status.ERROR)
        self.assertEqual (solid.steps[3].messages[-1].code, "EXCEPTION")
        self.assertTrue (all (step.status == Step_Status.SKIPPED for step in solid.steps[4:]))


    def test_exception_raised_in_dev_mode (self):
        solid = Wing_Solid (Wing (str (SOLID_DIR / "simple_trapez.pc2")))
        with mock.patch ("planformcreator2.model.wing_solid.DEV_MODE", True), \
             mock.patch.object (Wing_Solid, "_fit_panel", side_effect=ValueError ("boom")):
            with self.assertRaises (ValueError):
                solid.build ()
        self.assertEqual (solid.steps[3].status, Step_Status.ERROR)


    def test_panel_results_before_step (self):
        solid = Wing_Solid (Wing (str (SOLID_DIR / "simple_trapez.pc2")))
        for step in (solid.check_preconditions, solid.prepare_sections, solid.build_stations):
            step ()
        panel = solid.panels[0]
        self.assertEqual (len (panel.stations.s), len (panel.stations.airfoils))
        with self.assertRaises (RuntimeError):
            panel.fit
        with self.assertRaises (RuntimeError):
            panel.brep



class QualityAndMeshTests (unittest.TestCase):
    """Step 6 assess_quality and the preview mesh."""

    @classmethod
    def setUpClass (cls):
        cls.strak      = built_solid ("simple_strak")
        cls.thick_root = built_solid ("thick_root")


    def test_le_g2_reported (self):
        g2 = [m for m in self.strak.messages if m.code == "LE_G2"]
        self.assertEqual (g2[0].status, Status.INFO)
        self.assertAlmostEqual (self.strak.steps[5].values["le_g2_max_rel"], 0.024, delta=0.002)

        g2 = [m for m in self.thick_root.messages if m.code == "LE_G2"]
        self.assertEqual (g2[0].status, Status.WARNING)                         # > 10 % - design §10.1


    def test_le_g1 (self):
        self.assertLess (self.strak.steps[5].values["le_g1_max_deg"], 0.01)
        self.assertNotIn ("LE_G1", [m.code for m in self.strak.messages])


    def test_volume (self):
        self.assertAlmostEqual (self.strak.volume / 1000.0, 1354.17, delta=0.5)   # OpenCascade, design §10.1


    def test_mesh_closed_and_outwards (self):
        vertices, faces = self.strak.mesh (21, 31)
        edges = np.sort (np.concatenate ((faces[:, [0, 1]], faces[:, [1, 2]], faces[:, [2, 0]])), axis=1)
        _, count = np.unique (edges, axis=0, return_counts=True)
        self.assertTrue (np.all (count == 2))
        self.assertGreater (mesh_volume (vertices, faces), 0.0)
        self.assertAlmostEqual (vertices[:, 1].max (), self.strak.span)



class ExporterStepTests (unittest.TestCase):

    def test_parameters_and_cache (self):
        exporter = Wing (str (SOLID_DIR / "simple_trapez.pc2")).exporter_step
        self.assertTrue (exporter.flat)
        solid = exporter.build_solid ()
        self.assertTrue (solid.is_built)
        self.assertIs (exporter.wing_solid, solid)                              # unchanged - cached

        exporter.set_te_gap (5.0)                                               # clipped
        self.assertEqual (exporter.te_gap, 2.0)
        self.assertIsNot (exporter.wing_solid, solid)
        self.assertFalse (exporter.wing_solid.is_built)
        self.assertEqual (exporter._as_dict ()["te_gap"], 2.0)


    def test_do_it_writes_file (self):
        exporter = Wing (str (SOLID_DIR / "simple_trapez.pc2")).exporter_step
        exporter.set_full_wing (False)
        with tempfile.TemporaryDirectory () as tmp:
            exporter.set_export_dir (tmp)
            solid = exporter.do_it ()
            text  = (Path (tmp) / exporter.step_filename).read_text (encoding="ascii")
        self.assertTrue (solid.is_built)
        self.assertEqual (text.count ("MANIFOLD_SOLID_BREP("), 1)



class StepFileTests (unittest.TestCase):

    def test_real_format (self):
        self.assertEqual (_real (1), "1.")
        self.assertEqual (_real (-0.0), "0.")
        self.assertEqual (_real (0.25), "0.25")
        self.assertEqual (_real (1.5e-5), "1.5E-05")
        self.assertEqual (_real (1e20), "1.E+20")


    def test_minimal_file (self):
        step = Step_File ("box")
        v0, v1 = step.vertex ((0, 0, 0)), step.vertex ((1, 0, 0))
        curve  = step.bspline_curve (1, np.array ([[0, 0, 0], [1, 0, 0]]), [0.0, 1.0], [2, 2])
        step.edge (v0, v1, curve)
        text = step.text ([])
        self.assertIn ("B_SPLINE_CURVE_WITH_KNOTS('',1,", text)
        self.assertIn ("FILE_SCHEMA(('AUTOMOTIVE_DESIGN", text)
        self.assertNotIn ("NEXT_ASSEMBLY_USAGE_OCCURRENCE", text)
        self.assertTrue (text.rstrip ().endswith ("END-ISO-10303-21;"))



if __name__ == "__main__":
    unittest.main ()
