"""
Tests of Wing_Solid, Exporter_STEP and the STEP writer - see doc/Wing_Solid_design.md §9

Test wings in tests/test_solid:
    simple_trapez   - trapezoid, one airfoil
    simple_strak    - Bezier chord distribution, JX-MT-100 -> JX-MT-30, reference blends JX-MT-90 ... 40
    simple_twisted  - like simple_strak, twist -5° at the tip
    thick_root      - 10% root airfoil, reduced to JX-MT-100 at 150 mm - strak kink
    small_tip       - 1% tip chord - constant TE gap up to the tip, blended into a linear shear
    f3f_wing        - typical wing - 1500 mm, dihedral, sweep and 1 % tip chord
    bow             - strongly curved reference line (banana), constant chord at the root
    cambered        - undercambered airfoils, 12° twist
    blended_body    - 16 % reflexed root airfoil, corner in the outline
    error_airfoils  - missing airfoil file, airfoil not Bezier, LE curvature upper / lower different
    error_dihedral  - dihedral 2° / 5° - kink at 600 mm
"""

import re
import shutil
import tempfile
import unittest
from functools import lru_cache
from pathlib import Path
from unittest import mock

import numpy as np

from airfoileditor.base.spline              import Bezier
from airfoileditor.model.airfoil            import Airfoil
from planformcreator2.model.wing            import Wing
from planformcreator2.model.wing_solid      import (Wing_Solid, Status, SPAN_FIT_TOL, STRAK_DEV_MAX, STRAK_DEV_WARN,
                                                    TIP_FOLD_TOL, TIP_SHEAR_FROM, TIP_SHEAR_TO)
from planformcreator2.model.wing_solid_geometry import (Airfoil_Solid, Station_Placement, bspline_basis,
                                                        clamped_knots, mesh_volume, normal_distance)
from planformcreator2.model.step_file       import Step_File, _real


SOLID_DIR  = Path (__file__).resolve ().parent / "test_solid"
TEST_WINGS = ("simple_trapez", "simple_strak", "simple_twisted")



@lru_cache (maxsize=None)
def built_solid (name: str, **kwargs) -> Wing_Solid:
    """Wing_Solid of a test wing - built once for all tests, so don't change it."""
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


    def test_normal_distance (self):
        """Positive is up, a shift normal to the chord is measured at the flat part of the side, none for the same shape."""
        side = self.airfoil.upper_cpoints
        self.assertTrue (np.allclose (normal_distance (side, side), 0.0))
        dist = normal_distance (side, side + [0.0, 0.001])
        self.assertTrue (np.all (dist >= -1e-12))
        self.assertAlmostEqual (dist.max (), 0.001, delta=1e-5)
        self.assertAlmostEqual (dist[0], 0.0)                                # LE - a shift along the vertical tangent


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
    """A .dat airfoil with a .bez airfoil beside it - same name or with suffix '_bezier' - is Bezier based (P1)."""

    BEZ_DIR = SOLID_DIR / "simple_strak_airfoils"


    def _wing_with_dat (self, tmp: str) -> Wing:
        """simple_strak with the .dat version of its root airfoil - there is no .bez airfoil beside it."""
        shutil.copy     (SOLID_DIR / "simple_strak.pc2", tmp)
        shutil.copytree (self.BEZ_DIR, Path (tmp) / "simple_strak_airfoils")
        wing = Wing (str (Path (tmp) / "simple_strak.pc2"))
        root = wing.planform.wingSections[0]
        path = Path (root.airfoil.pathFileName_abs)
        np.savetxt (path.with_suffix (".dat"), np.column_stack ((root.airfoil.x, root.airfoil.y)), header="JX-MT-100", comments="")
        path.unlink ()
        root.set_airfoil_by_file (str (path.with_suffix (".dat")))
        return wing


    def test_matched_airfoil (self):
        """The .bez airfoil of a match is used - if it's outdated, it has to be matched again."""
        with tempfile.TemporaryDirectory () as tmp:
            wing  = self._wing_with_dat (tmp)
            root  = wing.planform.wingSections[0].airfoil
            solid = Wing_Solid (wing)
            self.assertFalse (solid.pre_check ())
            self.assertEqual ([m.text for m in solid.messages], ["not Bezier"])
            self.assertEqual (solid.airfoils_to_match, [(root, 200.0)])

            path = Airfoil_Solid.bezier_path (root)
            self.assertEqual (path.name, "JX-MT-100_bezier.bez")
            shutil.copy (self.BEZ_DIR / "JX-MT-100.bez", path)
            self.assertTrue (solid.pre_check ())
            self.assertEqual (solid.airfoils_to_match, [])
            msg = next (m for m in solid.messages if m.code == "P1_BEZIER_DEV")
            self.assertEqual ((msg.status, msg.text, msg.sections), (Status.OK, "Bezier ±0.00 mm", [0]))

            path.unlink ()
            shutil.copy (self.BEZ_DIR / "JX-MT-30.bez", path)                       # another airfoil
            self.assertFalse (solid.pre_check ())
            self.assertRegex (solid.messages[0].text, r"Bezier deviates \d\.\d mm")
            self.assertEqual (len (solid.airfoils_to_match), 1)

            shutil.copy (self.BEZ_DIR / "JX-MT-100.bez", path.with_name ("JX-MT-100.bez"))
            self.assertLess (Airfoil_Solid.bezier_deviation (root), 1e-5)           # the closer one is taken


    def test_deviation_ignores_alignment (self):
        """A match moves and rotates the airfoil slightly to its real LE - the shape is the same."""
        bez = Airfoil.onFileType (str (self.BEZ_DIR / "JX-MT-100.bez"))
        bez.load ()
        xy    = np.column_stack ((bez.x, bez.y))
        angle = np.radians (0.05)
        moved = xy @ np.array ([[np.cos (angle), np.sin (angle)], [-np.sin (angle), np.cos (angle)]]) + (0.0, 4e-4)
        self.assertLess (Airfoil_Solid._deviation_from_points (bez.geo, moved), 2e-5)

        bump = xy + np.column_stack ((0.0 * xy[:, 0], 1e-3 * np.exp (-((xy[:, 0] - 0.5) / 0.05)**2) * (np.arange (len (xy)) < len (xy) // 2)))
        self.assertAlmostEqual (Airfoil_Solid._deviation_from_points (bez.geo, bump), 1e-3, delta=2e-4)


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
                self.assertTrue (solid.is_built, [str (m) for m in solid.messages])
                self.assertLess (solid.fit.max_dev, SPAN_FIT_TOL)
                self.assertEqual (solid.brep.check (), [])


    def test_only_positive_messages (self):
        """Nothing to complain - also with different numbers of control points (simple_strak)."""
        for name, solid in self.solids.items ():
            with self.subTest (name):
                self.assertEqual ([(m.code, m.status) for m in solid.messages], [("TIP_CHORD", Status.OK), ("STRAK_DEV", Status.OK)])
                self.assertEqual (solid.messages[0].text, "tip chord 60.0 mm")


    def test_root_and_tip_airfoils_exact (self):
        for name, solid in self.solids.items ():
            for s, station in ((0.0, 0), (solid.span, -1)):
                with self.subTest (name, s=s):
                    a = solid.airfoil_at (s)
                    self.assertTrue (np.allclose (a.upper_cpoints, solid.stations.airfoils[station].upper_cpoints, atol=1e-9))
                    self.assertTrue (np.allclose (a.lower_cpoints, solid.stations.airfoils[station].lower_cpoints, atol=1e-9))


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
                    upper, lower = read_dat (SOLID_DIR / "simple_strak_airfoils" / f"JX-MT-{pct}.dat")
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
        brep  = solid.brep_of_half ("left", 40.0)
        self.assertEqual (brep.check (), [])
        self.assertTrue (np.all (brep.upper.cpoints[..., 1] <= -40.0 + 1e-9))
        # mirroring flips the orientation of the skins
        self.assertNotEqual (brep.faces[0].same_sense, solid.brep.faces[0].same_sense)


    @staticmethod
    def _s_at_cn (planform, cn: float) -> float:
        """Span position of relative chord cn - bisection."""
        a, b = 0.0, planform.span
        for _ in range (60):
            m = (a + b) / 2
            a, b = (m, b) if planform.cn_at (m, fast=False) > cn else (a, m)
        return (a + b) / 2



class ThickRootTests (unittest.TestCase):
    """The span fit has to round the thickness kink of PC2's linear strak at the end of the root transition."""

    @classmethod
    def setUpClass (cls):
        cls.solid = built_solid ("thick_root", te_gap=None, smooth_strak=False)


    def test_kink_rounded_by_span_fit (self):
        self.assertTrue (self.solid.is_built, [str (m) for m in self.solid.messages])
        quality = self.solid.quality                                            # kink rounded by the span fit only
        self.assertTrue (SPAN_FIT_TOL < quality.dev_max < STRAK_DEV_WARN)
        self.assertAlmostEqual (quality.dev_max_at, 150.0)
        self.assertAlmostEqual (quality.dev_max, self.solid.fit.max_dev, delta=1e-4)
        self.assertEqual (self.solid.brep.check (), [])


    def test_strak_kink_warning_at_section (self):
        kinks = [m for m in self.solid.messages if m.code == "STRAK_KINK"]
        self.assertEqual (len (kinks), 1)
        self.assertEqual (kinks[0].status, Status.WARNING)
        self.assertEqual (kinks[0].sections, [1])                               # 150 mm
        self.assertIn ("Smooth strak", kinks[0].help)



class SmoothStrakTests (unittest.TestCase):
    """Smooth strak (design §5.5) - the kink of thick_root rounded, exact at the sections, PC2's strak outside the window."""

    @classmethod
    def setUpClass (cls):
        cls.solid  = built_solid ("thick_root", te_gap=None)
        cls.linear = built_solid ("thick_root", te_gap=None, smooth_strak=False)


    def test_kink_rounded_deviation_reported (self):
        self.assertTrue (self.solid.is_built)
        self.assertNotIn ("STRAK_KINK", [m.code for m in self.solid.messages])
        self.assertLess (self.solid.kink_max, 0.2)
        self.assertLess (self.solid.fit.max_dev, SPAN_FIT_TOL)

        (msg,) = [m for m in self.solid.quality_messages if m.code == "STRAK_DEV"]
        self.assertEqual (msg.status, Status.WARNING)
        self.assertTrue (STRAK_DEV_WARN < self.solid.quality.dev_max < 0.3)
        self.assertIn ("switch off 'Smooth strak'", msg.help)


    def test_weights (self):
        (rounding,) = self.solid.sections.smooth                        # one rounding at the inner section
        self.assertEqual ((rounding.x, rounding.radius_in, rounding.radius_out), (150.0, 75.0, 100.0))
        self.assertAlmostEqual (float (rounding.c.sum ()), 0.0)          # sums of the weights stay 1
        self.assertTrue (np.allclose (rounding.correction (150.0), 0.0))
        self.assertTrue (np.allclose (rounding.correction (250.0), 0.0))
        for s in np.linspace (75.0, 250.0, 51):
            w = self.solid._strak_weights (s) + rounding.correction (s)
            self.assertGreater (w.min (), -0.1)


    def test_exact_at_sections_and_pc2_strak_outside (self):
        for s in (0.0, 30.0, 150.0, 400.0, 1000.0):
            with self.subTest (s=s):
                a = self.solid._blended (s, self.solid.cn_at (s))
                b = self.linear._blended (s, self.linear.cn_at (s))
                self.assertTrue (np.allclose (a.upper_cpoints, b.upper_cpoints, atol=1e-9))
                self.assertTrue (np.allclose (a.lower_cpoints, b.lower_cpoints, atol=1e-9))


    def test_no_inner_section_no_change (self):
        solid = built_solid ("simple_strak")
        self.assertEqual (solid.sections.smooth, ())



class SmallTipTests (unittest.TestCase):
    """1 % tip chord: constant TE gap up to the tip, its ramp blended into a linear shear."""

    @classmethod
    def setUpClass (cls):
        cls.solid = built_solid ("small_tip")


    def test_builds_within_fit_tolerance (self):
        solid = self.solid
        self.assertTrue (solid.is_built, [str (m) for m in solid.messages])
        self.assertLess (solid.fit.max_dev, SPAN_FIT_TOL)
        self.assertNotIn ("TIP_FOLD", [m.code for m in solid.messages])
        self.assertEqual (solid.brep.check (), [])
        self.assertTrue (solid.tip_zone.s_zone < solid.tip_zone.s_shear < solid.span)


    def test_tip_chord_recommended (self):
        """Tip airfoil at least as thick as the TE gap."""
        solid = self.solid
        msg   = [m for m in solid.messages if m.code == "TIP_CHORD"]
        self.assertEqual (len (msg), 1)
        self.assertEqual (msg[0].status, Status.INFO)
        chord_rec = float (re.search (r"better (\d+) mm", msg[0].text).group (1))
        t_rel     = solid._thickness_at (solid.span) / solid.chord_at (solid.span)
        self.assertGreaterEqual (chord_rec * t_rel, 0.5 / TIP_SHEAR_TO)
        self.assertLess ((chord_rec - 1.0) * t_rel, 0.5 / TIP_SHEAR_TO)


    def test_gap_constant (self):
        solid = self.solid
        for s in (500.0, 990.0, 995.0, 999.0, 1000.0):
            with self.subTest (s=s):
                chord   = solid.placement_at (s).chord
                airfoil = solid.airfoil_at (s)
                self.assertAlmostEqual (airfoil.te_gap * chord, 0.5, delta=1e-6)
                self.assertFalse (airfoil.sides_cross ())
        brep = solid.brep                                     # also of the fitted solid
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



class TypicalWingTests (unittest.TestCase):
    """f3f_wing - 2.5° dihedral, sweep, airfoils with different numbers of control points, 1 % tip chord."""

    @classmethod
    def setUpClass (cls):
        cls.solid    = built_solid ("f3f_wing")                         # flat is default
        cls.dihedral = built_solid ("f3f_wing", flat=False)


    def test_builds_with_expected_messages (self):
        solid = self.solid
        self.assertTrue (solid.is_built, [str (m) for m in solid.messages])
        self.assertTrue (self.dihedral.is_built, [str (m) for m in self.dihedral.messages])
        self.assertEqual (solid.brep.check (), [])
        for s in (solid, self.dihedral):                                # constant dihedral - root is the bisector
            self.assertEqual ([(m.code, m.status) for m in s.messages], [("TIP_CHORD", Status.INFO), ("STRAK_DEV", Status.OK)])
        self.assertLess  (solid.fit.max_dev, SPAN_FIT_TOL)
        self.assertAlmostEqual (solid.volume / 1000.0, 2242.94, delta=0.5)   # OpenCascade, design §9.2


    def test_root_cap_in_symmetry_plane (self):
        u = np.linspace (0.0, 1.0, 50)
        for solid in (self.solid, self.dihedral):
            for skin in (solid.fit.upper, solid.fit.lower):
                self.assertLess (np.abs (skin.eval (u, np.array ([0.0]))[..., 1]).max (), 1e-9)


    def test_flat_in_xy_plane (self):
        for s in (0.0, 700.0, 1500.0):
            placement = self.solid.placement_at (s)
            self.assertEqual ((placement.gamma, placement.y, placement.z, placement.stretch), (0.0, s, 0.0, 1.0))
        self.assertAlmostEqual (self.solid.volume, self.dihedral.volume, delta=0.002 * self.solid.volume)


    def test_root_airfoil_stretched_by_dihedral (self):
        placement = self.dihedral.placement_at (0.0)
        self.assertAlmostEqual (placement.stretch, 1.0 / np.cos (np.radians (2.5)))
        self.assertEqual (self.dihedral.placement_at (700.0).stretch, 1.0)
        self.assertGreater (self.dihedral.placement_at (1500.0).z, 50.0)


    def test_tip_on_pc2_outline (self):
        """Variant 2 - the solid follows the PC2 outline up to the tip (no blend), tip cap of tip chord x gap."""
        solid = self.solid
        for s in (1000.0, 1490.0, solid.span):
            self.assertTrue (np.allclose (solid.le_te_at (s), solid.planform.le_te_at (s), atol=0.1))
        le, te = solid.le_te_at (solid.span)
        self.assertAlmostEqual (te - le, solid.chord_at (solid.span), delta=1e-9)


    def test_tip_regular (self):
        """Rhino feedback - no wiggles, no fold beyond the tip plane and no knot crowding at the steep tip."""
        fit   = self.solid.fit
        w     = np.linspace (0.9, 1.0, 5001)
        for solid in (self.solid, self.dihedral):
            for name, sign in (("le", 1.0), ("te_upper", -1.0), ("te_lower", -1.0)):
                with self.subTest (flat=solid.flat, edge=name):
                    p = solid.brep.edges[name].curve.eval (w)
                    self.assertTrue (np.all (np.diff (p[:, 1]) > -TIP_FOLD_TOL))         # y increasing - no fold
                    self.assertTrue (np.all (sign * np.diff (p[:, 0]) > 0.0))          # LE aft, TE forward - no wiggle
                    self.assertLessEqual (p[:, 1].max (), solid.span + TIP_FOLD_TOL)  # no overshoot of the tip
            self.assertNotIn ("TIP_FOLD", [m.code for m in solid.messages])
        knots = np.unique (fit.knots) * self.solid.span
        self.assertGreaterEqual (np.diff (knots).min (), 0.5 - 1e-6)            # H_MIN_TIP
        self.assertEqual (len (knots) - 2, fit.n_knots)                         # simple knots - a cubic fit is C2


    def test_tip_keeps_inflections (self):
        """Onshape curvature comb - the fitted surfaces near the tip have no extra inflections."""
        solid = self.solid
        for s in (1498.0, 1499.5, 1499.9, solid.span):
            with self.subTest (s=s):
                raw    = solid._blended (s, solid.cn_at (s))
                fitted = solid.airfoil_at (s)
                self.assertLessEqual (inflections (fitted.upper), inflections (raw.upper))
                self.assertLessEqual (inflections (fitted.lower), inflections (raw.lower))



class ChallengingWingTests (unittest.TestCase):
    """Wings being a challenge for the loft - the solid is always valid, a larger deviation is reported."""

    WINGS = {"bow"          : (835.17,  0.03, []),                              # volume by OpenCascade [cm³], max. deviation
             "cambered"     : (2168.24, 0.10, ["LE_G2"]),                       #   [mm] and warnings
             "blended_body" : (8403.84, 1.00, ["STRAK_KINK"])}


    def test_valid_solid (self):
        for name, (volume, dev_max, warnings) in self.WINGS.items ():
            with self.subTest (name):
                solid = built_solid (name)
                fit   = solid.fit
                self.assertTrue (solid.is_built, [str (m) for m in solid.messages])
                self.assertEqual (solid.brep.check (), [])
                self.assertAlmostEqual (solid.volume / 1000.0, volume, delta=0.0002 * volume)
                self.assertLess (solid.quality.dev_max, dev_max)
                self.assertEqual ([m.code for m in solid.messages if m.status == Status.WARNING], warnings)

                u, v = np.linspace (0.0, 1.0, 50), np.linspace (0.0, 1.0, 500)
                for skin in (fit.upper, fit.lower):
                    self.assertGreater (np.diff (skin.eval (u, v)[..., 1], axis=1).min (), 0.0)         # no fold along the span


    def test_export_blocked_if_deviation_too_large (self):
        """Corner in the outline - there is a solid, but it's no high fidelity anymore."""
        self.assertTrue (built_solid ("bow").is_exportable)
        solid = built_solid ("blended_body")
        self.assertGreater (solid.quality.dev_max, STRAK_DEV_MAX)
        self.assertEqual ((solid.is_built, solid.is_exportable), (True, False))
        self.assertEqual ([m.code for m in solid.messages if m.status == Status.ERROR], ["STRAK_DEV"])

        exporter = Wing (str (SOLID_DIR / "blended_body.pc2")).exporter_step
        with tempfile.TemporaryDirectory () as tmp:
            exporter.set_export_dir (tmp)
            self.assertFalse (exporter.do_it ().is_exportable)
            self.assertEqual (list (Path (tmp).rglob ("*.step")), [])


    def test_help_texts_are_short (self):
        """Title and help have to fit into the view panel - a line is about 40 characters."""
        names = ("blended_body", "cambered", "thick_root")
        msgs  = [m for name in names for m in built_solid (name).messages] + built_solid ("thick_root", te_gap=None, smooth_strak=False).messages
        for m in msgs:
            if m.status in (Status.WARNING, Status.ERROR):
                with self.subTest (m.code):
                    self.assertTrue (10 < len (m.title) <= 38, m.title)
                    self.assertTrue (10 < len (m.help)  <= 80, m.help)


    def test_span_parameter_with_straight_root (self):
        """Bezier chord distribution starting outboard of the root - v is continuous with equal slope."""
        solid = built_solid ("bow")
        s_bezier = solid.planform.n_distrib.bezier.cpoints_x[0] * solid.span
        v = np.linspace (0.0, 1.0, 101)
        self.assertGreater (s_bezier, 100.0)
        self.assertTrue (np.allclose ([solid.v_of_s (s) for s in solid.s_of_v (v)], v, atol=1e-6))
        for s in (0.0, s_bezier - 1.0, s_bezier, s_bezier + 1.0, 600.0, solid.span):
            self.assertAlmostEqual (solid.cn_at (s), solid.planform.n_distrib.at (s / solid.span, fast=False), delta=1e-6)

        v_b, h = solid.v_of_s (s_bezier), 1e-5
        slope_in, slope_out = (solid.s_of_v (v_b) - solid.s_of_v (v_b - h)) / h, (solid.s_of_v (v_b + h) - solid.s_of_v (v_b)) / h
        self.assertAlmostEqual (slope_in / slope_out, 1.0, delta=1e-3)



class PreCheckAndBuildTests (unittest.TestCase):
    """The two stages pre_check () and build () - state, messages, stop on error (design §8.1.1)."""

    def test_states (self):
        solid = Wing_Solid (Wing (str (SOLID_DIR / "simple_strak.pc2")))
        self.assertEqual ((solid.is_pre_checked, solid.is_pre_check_ok, solid.is_built), (False, False, False))

        self.assertTrue (solid.pre_check ())
        self.assertEqual ((solid.is_pre_checked, solid.is_pre_check_ok, solid.is_built), (True, True, False))
        self.assertEqual ([m.code for m in solid.pre_check_messages], ["TIP_CHORD"])
        self.assertEqual (solid.build_messages, [])

        self.assertTrue (solid.build ())
        self.assertTrue (solid.is_built)
        self.assertEqual (solid.fit.n_knots, 3)                       # uniform - no refinement needed
        self.assertEqual (solid.messages, solid.pre_check_messages + solid.build_messages + solid.quality_messages)

        solid.pre_check ()                                                      # resets the build
        self.assertFalse (solid.is_built)
        self.assertEqual ((solid.build_messages, solid.quality_messages, solid.quality), ([], [], None))


    def test_build_keeps_pre_check (self):
        solid = Wing_Solid (Wing (str (SOLID_DIR / "simple_trapez.pc2")))
        solid.pre_check ()
        with mock.patch.object (Wing_Solid, "pre_check") as pre_check:
            self.assertTrue (solid.build ())
        pre_check.assert_not_called ()


    def test_error_stops_build (self):
        solid = Wing_Solid (Wing (str (SOLID_DIR / "small_tip.pc2")))
        with mock.patch.object (Airfoil_Solid, "sides_cross", return_value=True):
            self.assertFalse (solid.build ())

        self.assertTrue  (solid.is_pre_check_ok)
        self.assertFalse (solid.is_built)
        self.assertEqual ([m.code for m in solid.build_messages], ["SIDES_CROSS"])
        with self.assertRaises (RuntimeError):                                  # stopped before the fit
            solid.fit
        with self.assertRaises (RuntimeError):
            solid.write_step ("never.step")

        self.assertTrue (solid.build ())                                        # again - without the error
        self.assertNotIn ("SIDES_CROSS", [m.code for m in solid.build_messages])


    def test_exception_reported (self):
        solid = Wing_Solid (Wing (str (SOLID_DIR / "simple_trapez.pc2")))
        with mock.patch ("planformcreator2.model.wing_solid.DEV_MODE", False), \
             mock.patch.object (Wing_Solid, "_fit_surfaces", side_effect=ValueError ("boom")):
            self.assertFalse (solid.build ())

        self.assertFalse (solid.is_built)
        self.assertEqual (solid.build_messages[-1].code, "EXCEPTION")
        self.assertIn ("boom", solid.build_messages[-1].help)


    def test_exception_raised_in_dev_mode (self):
        for method, pre_check_ok in (("_check_tip_chord", False), ("_fit_surfaces", True)):
            with self.subTest (method=method):
                solid = Wing_Solid (Wing (str (SOLID_DIR / "simple_trapez.pc2")))
                with mock.patch ("planformcreator2.model.wing_solid.DEV_MODE", True), \
                     mock.patch.object (Wing_Solid, method, side_effect=ValueError ("boom")):
                    with self.assertRaises (ValueError):
                        solid.build ()
                self.assertEqual (solid.is_pre_check_ok, pre_check_ok)
                self.assertFalse (solid.is_built)


    def test_error_airfoils (self):
        """All airfoils are checked, each message is at its section and has a help text."""
        with tempfile.TemporaryDirectory () as tmp:                             # PC2 writes an example airfoil for the missing one
            shutil.copy     (SOLID_DIR / "error_airfoils.pc2", tmp)
            shutil.copytree (SOLID_DIR / "error_airfoils_airfoils", Path (tmp) / "error_airfoils_airfoils")
            wing  = Wing (str (Path (tmp) / "error_airfoils.pc2"))
            solid = Wing_Solid (wing)
            self.assertFalse (solid.build ())

            self.assertEqual ((solid.is_pre_checked, solid.is_pre_check_ok), (True, False))
            self.assertEqual ([(m.code, m.status, m.sections) for m in solid.messages],
                              [("P0_AIRFOIL_MISSING", Status.ERROR, [0]),
                               ("P1_NOT_BEZIER",      Status.ERROR, [1]),
                               ("P5_LE_CURVATURE",    Status.ERROR, [2])])
            self.assertTrue (all (m.title and m.help for m in solid.messages))

            # a newly assigned airfoil clears the flag
            root = wing.planform.wingSections[0]
            root.set_airfoil (root.airfoil)
            self.assertIsNone (root.airfoil_file_missing)


    def test_error_dihedral (self):
        """Dihedral kink at its span position."""
        solid = Wing_Solid (Wing (str (SOLID_DIR / "error_dihedral.pc2")))
        self.assertFalse (solid.pre_check ())
        (msg,) = solid.pre_check_messages
        self.assertEqual ((msg.code, msg.status, msg.text), ("P2_DIHEDRAL_KINK", Status.ERROR, "dihedral 2° / 5°"))
        self.assertEqual (msg.span_range, (600.0, 600.0))


    def test_results_before_build (self):
        solid = Wing_Solid (Wing (str (SOLID_DIR / "simple_trapez.pc2")))
        solid.pre_check ()
        for result in ("stations", "fit", "brep"):
            with self.subTest (result=result), self.assertRaises (RuntimeError):
                getattr (solid, result)



class QualityAndMeshTests (unittest.TestCase):
    """Key figures of the quality and the preview mesh."""

    @classmethod
    def setUpClass (cls):
        cls.strak      = built_solid ("simple_strak")
        cls.thick_root = built_solid ("thick_root")


    def test_le_continuity (self):
        self.assertLess (self.strak.le_g1_max, 0.01)
        self.assertAlmostEqual (self.strak.le_g2_max, 0.024, delta=0.002)
        self.assertFalse ({"LE_G1", "LE_G2"} & {m.code for m in self.strak.messages})

        g2 = [m for m in self.thick_root.messages if m.code == "LE_G2"]
        self.assertEqual (g2[0].status, Status.WARNING)                         # > 10 %


    def test_quality_along_span (self):
        quality = self.strak.quality
        self.assertEqual ((quality.s[0], quality.s[-1]), (0.0, self.strak.span))
        self.assertLess (quality.dev_max, 0.001)
        root = self.strak.sections.airfoils[0]
        self.assertAlmostEqual (quality.le_radius[0], 200.0 / max (root.le_curvature), delta=1e-6)


    def test_parting_line (self):
        self.assertAlmostEqual (self.strak.parting_z, 0.0)
        self.assertGreater (built_solid ("simple_twisted").parting_z, 5.0)                   # -5° at the tip
        self.assertAlmostEqual (built_solid ("f3f_wing", flat=False).parting_z, 0.0)         # without dihedral


    def test_volume (self):
        self.assertAlmostEqual (self.strak.volume / 1000.0, 1354.17, delta=0.5)   # OpenCascade, design §9.2


    def test_surface_normals (self):
        """Exact normals - equal to finite differences, also valid at a tip with a vertical tangent (small_tip)."""
        u, v = np.linspace (0.0, 1.0, 21), np.linspace (0.0, 1.0, 31)
        for name in ("simple_twisted", "small_tip"):
            with self.subTest (name):
                skin    = built_solid (name).fit.upper
                normals = skin.normals (u, v)
                self.assertTrue (np.allclose (np.linalg.norm (normals, axis=2), 1.0))
                for i, j in ((3, 5), (10, 15), (18, 25)):
                    h   = 1e-5
                    ref = np.cross (skin.eval ([u[i] + h], [v[j]]) - skin.eval ([u[i] - h], [v[j]]),
                                    skin.eval ([u[i]], [v[j] + h]) - skin.eval ([u[i]], [v[j] - h]))[0, 0]
                    self.assertTrue (np.allclose (normals[i, j], ref / np.linalg.norm (ref), atol=1e-5))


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

        self.assertTrue (exporter.smooth_strak)
        solid = exporter.wing_solid
        exporter.set_smooth_strak (False)
        self.assertIsNot (exporter.wing_solid, solid)
        self.assertFalse (exporter.wing_solid.smooth_strak)
        self.assertFalse (exporter._as_dict ()["smooth_strak"])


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
