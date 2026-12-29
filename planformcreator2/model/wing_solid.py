#!/usr/bin/env python
# -*- coding: utf-8 -*-
"""

Smooth closed solid of the right half wing for STEP export (mold making)

    Coordinates in [mm] - x chordwise (downstream), y spanwise (right tip), z up

    Chordwise the surfaces are the exact Bezier curves of the section airfoils, along the span
    the control points are fitted by a cubic B-spline (least squares, adaptive knots).
    The solid of a panel has 5 faces: upper skin, lower skin, trailing edge face, root cap, tip cap.

    Wing_Solid                          - the solid of the half wing, built in steps
        |-- Step_Result                 - status, messages and key figures of a build step
        |   |-- Solid_Message           - locatable message (sections, span range)
        |-- Solid_Sections              - step 2: master airfoils of the defining sections
        |-- Tip_Zone                    - step 2: span positions of the tip rule
        |-- Solid_Panel                 - span range between dihedral kinks
            |-- Panel_Stations          - step 3: dense span stations
            |-- Panel_Fit               - step 4: span fitted surfaces
            |-- Brep                    - step 5: the solid

    Geometry (Airfoil_Solid, B-splines, Brep, mesh) in wing_solid_geometry.py
    See doc/Wing_Solid_design.md
"""

from __future__                     import annotations

import logging
import time
from collections.abc                import Callable, Iterator
from contextlib                     import contextmanager
from dataclasses                    import dataclass, field
from enum                           import Enum
from pathlib                        import Path
from typing                         import TYPE_CHECKING, NamedTuple

import numpy as np

from airfoileditor.base.spline      import Bezier
from airfoileditor.resources        import DEV_MODE

from .planform                      import N_Distrib_Bezier
from .step_file                     import Step_File
from .wing_solid_geometry           import (Airfoil_Solid, Station_Placement, BSpline_Surface, Brep,
                                            bspline_basis, clamped_knots,
                                            shell_mesh, mesh_volume)

if TYPE_CHECKING:
    from .wing                          import Wing

logger = logging.getLogger(__name__)
# logger.setLevel(logging.DEBUG)


TE_GAP           = 0.5                          # default absolute TE gap [mm]
X_BLEND          = 0.8                          # default chordwise blend range of the TE gap
SPAN_FIT_TOL     = 0.02                         # target max deviation of the span fit [mm]
H_MIN            = 25.0                         # minimum knot spacing of the span fit [mm]
H_MIN_TIP        = 0.5                          # ... within the tip zone - in v * span (smooth tip rule) and at a tip fold
TIP_FOLD_TOL     = 1e-4                         # max overshoot of the fitted surface beyond the tip plane [mm]
TIP_STATION_DV   = 0.001                        # extra stations in the tip zone - spacing in v
LE_CURV_TOL      = 2.0                          # max |curvature upper - lower| at the LE (P5)
TE_GAP_MAX_RATIO = 0.25                         # te_gap / thickness - thinner airfoils are opened by the gap (t_min)
TIP_SHEAR_FROM   = 0.1                          # te_gap / thickness - the gap ramp is blended into a linear shear ...
TIP_SHEAR_TO     = 1.0                          # ... up to a pure shear
SPAN_DEGREE      = 3                            # degree of the span fit
N_STATIONS       = 121                          # dense span stations for the fit
N_KNOTS_INITIAL  = 4                            # initial uniform knot intervals of the span fit
MAX_FIT_ITER     = 60                           # max refinement iterations of the span fit
N_DEV_SAMPLES    = 41                           # chordwise samples per side for the surface deviation
KINK_ANGLE_INFO  = 0.5                          # spanwise surface angle change at a section - info [°]
KINK_ANGLE_WARN  = 2.0                          # ... - warning [°]
KINK_DS          = 2.0                          # span step for the one-sided slopes at a section [mm]
LE_G1_ANGLE_WARN = 0.1                          # LE tangent kink upper / lower of the fitted surfaces [°]
LE_CURV_REL_WARN = 0.10                         # relative LE curvature difference upper / lower (G2)
N_MESH_U         = 61                           # preview mesh - chordwise points per side
N_MESH_V         = 101                          # ... spanwise points per panel
N_VOLUME_U       = 201                          # mesh for the volume
N_VOLUME_V       = 201
EPSILON          = 1e-6                         # span position tolerance [mm]



#-------------------------------------------------------------------------------
# Messages
#-------------------------------------------------------------------------------


class Status (Enum):
    """Status of a message - ordered by severity."""
    OK      = 0
    INFO    = 1
    WARNING = 2
    ERROR   = 3



@dataclass
class Solid_Message:
    """Locatable message of a build step (see design §8.1.3)."""

    status     : Status
    code       : str
    text       : str
    sections   : list[int]                  = field (default_factory=list)
    span_range : tuple[float, float] | None = None


    def __str__ (self) -> str:
        return f"{self.status.name:7} {self.code:18} {self.text}"



class Step_Status (Enum):
    """Status of a build step."""
    PENDING = 0
    RUNNING = 1
    OK      = 2
    WARNING = 3
    ERROR   = 4
    SKIPPED = 5


    @classmethod
    def of_messages (cls, messages: list[Solid_Message]) -> Step_Status:
        """Worst status of the messages - INFO counts as OK."""
        worst = max ((m.status.value for m in messages), default=Status.OK.value)
        if worst == Status.ERROR.value:
            return cls.ERROR
        return cls.WARNING if worst == Status.WARNING.value else cls.OK



@dataclass
class Step_Result:
    """Result of a build step of Wing_Solid (see design §8.1.2)."""

    name     : str                                          # e.g. "Fit span surfaces"
    status   : Step_Status          = Step_Status.PENDING
    messages : list[Solid_Message]  = field (default_factory=list)
    values   : dict                 = field (default_factory=dict)   # key figures for the report
    time     : float                = 0.0                   # duration [s]


    def __str__ (self) -> str:
        values = ", ".join (f"{k} {v}" for k, v in self.values.items ())
        return f"{self.name:26} {self.status.name:7} {self.time:6.3f}s  {values}"


    @property
    def is_done (self) -> bool:
        """True if the step was run without an error."""
        return self.status in (Step_Status.OK, Step_Status.WARNING)


    def add_message (self, status: Status, code: str, text: str,
                     sections: list[int] | None = None, span_range: tuple[float, float] | None = None):
        """Add a locatable message to the step."""
        self.messages.append (Solid_Message (status, code, text, sections or [], span_range))


    def add_values (self, **values):
        """Add key figures to the step - for the report."""
        self.values.update (values)



#-------------------------------------------------------------------------------
# Model
#-------------------------------------------------------------------------------


STEP_NAMES = ("Check preconditions",                     # build steps of Wing_Solid in order
              "Prepare section airfoils",
              "Build span stations",
              "Fit span surfaces",
              "Build solid",
              "Assess quality")



class Solid_Sections (NamedTuple):
    """Step 2 - master airfoils of the defining sections, elevated to a common degree per side."""

    airfoils     : list[Airfoil_Solid]
    x            : np.ndarray                       # span positions of the sections [mm]
    cn           : np.ndarray                       # normalized chord of the sections
    degree_upper : int
    degree_lower : int
    te_weights   : tuple[np.ndarray, np.ndarray]    # TE gap weights of the control points per side



class Tip_Zone (NamedTuple):
    """Step 2 - span positions [mm] of the tip rule (design §6.2) - the half span if not reached."""

    s_thin     : float                              # PC2 airfoils thinner than t_min outboard - opened by the TE gap
    s_zone     : float                              # gap ramp blended into a shear, extra stations and H_MIN_TIP from
    s_shear    : float                              # TE gap as pure linear shear from



class Panel_Stations (NamedTuple):
    """Step 3 - dense span stations of a panel."""

    s          : np.ndarray                         # span positions [mm]
    v          : np.ndarray                         # span parameters v
    placements : list[Station_Placement]
    airfoils   : list[Airfoil_Solid]                # blended incl. tip rule and TE gap
    data_upper : np.ndarray                         # (n_u, n_s, 3) 3D control points of the stations
    data_lower : np.ndarray                         # (n_l, n_s, 3)



class Panel_Fit (NamedTuple):
    """Step 4 - span fitted surfaces of a panel."""

    knots_w : np.ndarray                            # full span knot vector in w
    upper   : BSpline_Surface
    lower   : BSpline_Surface
    max_dev : float                                 # max surface normal distance to the PC2 strak [mm]
    max_at  : float                                 # ... at span position [mm]
    max_fold: float = 0.0                           # max overshoot / backstep towards the tip plane [mm]


    @property
    def n_knots (self) -> int:
        """Number of interior span knots."""
        return len (self.knots_w) - 2 * (SPAN_DEGREE + 1)



class Solid_Panel:
    """
    Span range of the solid between dihedral kinks (design §7.1) - own stations, span fit and B-rep.

    The surfaces of a panel are parametrized by w in [0, 1] from panel root to panel tip -
    w is linear in the span parameter v of the wing (w = v for a single panel).
    The results of steps 3 - 5 raise a RuntimeError if the step wasn't run yet.
    """


    def __init__ (self, index: int, s_root: float, s_tip: float, v_root: float, v_tip: float):
        self.index  = index
        self.s_root = s_root                        # span position of the panel root [mm]
        self.s_tip  = s_tip                         # ... of the panel tip [mm]
        self.v_root = v_root                        # span parameter v of the wing at the panel root
        self.v_tip  = v_tip                         # ... at the panel tip

        self._stations : Panel_Stations | None = None
        self._fit      : Panel_Fit | None      = None
        self._brep     : Brep | None           = None


    def __repr__ (self) -> str:
        return f"<{type (self).__name__} {self.index} {self.s_root:.0f}..{self.s_tip:.0f} mm>"


    @property
    def stations (self) -> Panel_Stations:
        """Step 3 - dense span stations."""
        if self._stations is None:
            raise RuntimeError (f"{self}: span stations not built")
        return self._stations


    def set_stations (self, stations: Panel_Stations):
        """Set the span stations - step 3."""
        self._stations = stations


    @property
    def fit (self) -> Panel_Fit:
        """Step 4 - span fitted surfaces."""
        if self._fit is None:
            raise RuntimeError (f"{self}: span surfaces not fitted")
        return self._fit


    def set_fit (self, fit: Panel_Fit):
        """Set the span fitted surfaces - step 4."""
        self._fit = fit


    @property
    def brep (self) -> Brep:
        """Step 5 - B-rep of the solid."""
        if self._brep is None:
            raise RuntimeError (f"{self}: solid not built")
        return self._brep


    def set_brep (self, brep: Brep):
        """Set the B-rep of the solid - step 5."""
        self._brep = brep


    def w_of_v (self, v):
        """Panel parameter w of the span parameter v."""
        return (np.asarray (v, dtype=float) - self.v_root) / (self.v_tip - self.v_root)


    def v_of_w (self, w):
        """Span parameter v of the panel parameter w."""
        return self.v_root + np.asarray (w, dtype=float) * (self.v_tip - self.v_root)


    def contains (self, s: float) -> bool:
        """True if span position s [mm] is within the panel."""
        return self.s_root - EPSILON <= s <= self.s_tip + EPSILON


    @property
    def stations_w (self) -> np.ndarray:
        """Panel parameters w of the stations."""
        return self.w_of_v (self.stations.v)



class Wing_Solid:
    """
    Smooth closed solid of the right half wing.

    Build steps (design §8.1.1) - each is a method of its own, stores its result on self and
    returns a Step_Result:
        1 check_preconditions ()  - P1, P2, P4, P5
        2 prepare_sections ()     - master airfoils, common degree, TE gap weights, panels,
                                    strak kinks, tip zone
        3 build_stations ()       - dense span stations: blend, TE gap, 3D control points
        4 fit_span ()             - least squares span fit with adaptive knots
        5 build_solid ()          - skins, TE face, caps, B-rep
        6 assess_quality ()       - LE G1 and G2, volume

    build () runs all steps. Steps 3 - 5 work per panel (design §7.1) - one panel as long as
    dihedral kinks are not supported (P2).

    A step method runs its body within 'with self._run_step (name) as step' - see _run_step.
    With DEV_MODE an exception in a step is raised instead of reported as an ERROR message.
    """


    def __init__ (self, wing: Wing, *,
                  te_gap: float | None = TE_GAP,
                  x_blend: float = X_BLEND,
                  flat: bool = True,
                  n_stations: int = N_STATIONS):
        """
        Args:
            wing:        the wing
            te_gap:      absolute TE gap [mm] - None: keep the (blended) gaps of the airfoils
            x_blend:     chordwise blend range of the TE gap - blended into a linear shear at the tip (design §6.2)
            flat:        half wing rotated back by its dihedral into the x-y plane (mold making) -
                         False: with dihedral, the root cap is the bisector plane y = 0 (design §7.1)
            n_stations:  number of dense span stations per panel for the fit
        """
        self._wing       = wing
        self.te_gap      = te_gap
        self.x_blend     = x_blend
        self.flat        = bool (flat)
        self.n_stations  = int (n_stations)

        self.panels    : list[Solid_Panel]      = []
        self.tip_zone  : Tip_Zone               = Tip_Zone (self.span, self.span, self.span)
        self.volume    : float                  = 0.0
        self._sections : Solid_Sections | None  = None
        self._steps    : list[Step_Result]      = []
        self._reset_steps (0)

        # span parameter v - the parameter of a Bezier chord distribution, else s / span

        n_distrib = self.planform.n_distrib
        bezier    = n_distrib.bezier if isinstance (n_distrib, N_Distrib_Bezier) else None
        if bezier is not None and abs (bezier.cpoints_x[0]) < 1e-10 and abs (bezier.cpoints_x[-1] - 1.0) < 1e-10:
            self._span_bezier : Bezier | None = bezier
        else:
            self._span_bezier = None


    def __repr__ (self) -> str:
        return f"<{type (self).__name__} '{self._wing.name}'>"


    @property
    def planform (self):
        return self._wing.planform


    @property
    def span (self) -> float:
        """Half span [mm]."""
        return float (self.planform.span)


    def le_te_at (self, s: float, v: float | None = None) -> tuple[float, float]:
        """
        LE and TE x [mm] at span position s - the PC2 planform.

        For a Bezier chord distribution the chord is taken from the Bezier at the span parameter v
        (computed from s if None) - PC2 interpolates it linearly (fast), which is off by up to 0.05 mm
        near a tip with a vertical tangent.
        """
        if self._span_bezier is None:
            le, te = self.planform.le_te_at (s)
            return float (le), float (te)

        cn = self.cn_at (s, v)
        xn = float (s) / self.span
        _, le_yn = self.planform.t_chord_to_norm (xn, 1.0, cn)
        _, te_yn = self.planform.t_chord_to_norm (xn, 0.0, cn)
        return float (self.planform.t_yn_to_plan (le_yn, s)), float (self.planform.t_yn_to_plan (te_yn, s))


    def chord_at (self, s: float, v: float | None = None) -> float:
        """Chord [mm] at span position s (see le_te_at)."""
        le, te = self.le_te_at (s, v)
        return te - le


    def cn_at (self, s: float, v: float | None = None) -> float:
        """Relative chord at span position s - at span parameter v for a Bezier chord distribution."""
        if self._span_bezier is None:
            return float (self.planform.c_at (s)) / self.planform.chord_root
        v_arr = np.array ([self.v_of_s (s) if v is None else float (v)])
        _, cn = self._span_bezier.eval (v_arr, update_cache=False)
        return float (np.asarray (cn)[0])


    def v_of_s (self, s: float) -> float:
        """
        Span parameter v of the surfaces at span position s [mm].

        For a Bezier chord distribution v is the Bezier parameter - chord, LE and TE are then
        polynomials in v, also at a tip with a vertical tangent (where c(s) ~ sqrt).
        """
        if self._span_bezier is None:
            return float (s) / self.span
        return float (self._span_bezier.eval_u_on_x (float (s) / self.span, fast=False))


    def s_of_v (self, v: float | np.ndarray) -> float | np.ndarray:
        """Span position s [mm] at span parameter v."""
        if self._span_bezier is None:
            return np.asarray (v) * self.span
        v_arr = np.atleast_1d (np.asarray (v, dtype=float))
        x, _  = self._span_bezier.eval (v_arr, update_cache=False)
        s     = np.asarray (x) * self.span
        return float (s[0]) if np.isscalar (v) else s


    # ----- build steps and their results ------------------------------------


    @property
    def steps (self) -> list[Step_Result]:
        """Results of all build steps in order - the task list."""
        return list (self._steps)


    @property
    def messages (self) -> list[Solid_Message]:
        """Messages of all build steps."""
        return [m for step in self.steps for m in step.messages]


    @property
    def is_ok (self) -> bool:
        """True if no step has an ERROR."""
        return all (step.status != Step_Status.ERROR for step in self.steps)


    @property
    def is_built (self) -> bool:
        """True if all steps are done - the solid can be exported."""
        return all (step.is_done for step in self.steps)


    @property
    def fit_max_dev (self) -> float:
        """Max surface normal distance of the span fit to the PC2 strak [mm] - all panels."""
        return max ((p.fit.max_dev for p in self.panels), default=0.0)


    @property
    def fit_max_at (self) -> float:
        """Span position [mm] of fit_max_dev."""
        return max (self.panels, key=lambda p: p.fit.max_dev).fit.max_at if self.panels else 0.0


    def build (self, on_step: Callable[[Step_Result], bool | None] | None = None) -> bool:
        """
        Run all build steps in order - returns is_built.

        After each step the hook on_step (step_result) is called (UI update, logging) - returning
        False aborts the build. A step with an ERROR stops the build; the following steps are
        marked SKIPPED (on_step is called for them as well).
        """
        methods = (self.check_preconditions, self.prepare_sections, self.build_stations,
                   self.fit_span, self.build_solid, self.assess_quality)
        self._reset_steps (0)
        stop = False
        for i, method in enumerate (methods):
            if stop:
                result        = self._steps[i]
                result.status = Step_Status.SKIPPED
            else:
                result = method ()
                stop   = result.status == Step_Status.ERROR
            if on_step is not None and on_step (result) is False:
                stop = True

        for m in self.messages:
            if m.status == Status.ERROR:
                logger.error (str (m))
        return self.is_built


    # ----- step 1 -----------------------------------------------------------


    def check_preconditions (self) -> Step_Result:
        """P1 Bezier, P2 no dihedral kink, P4 equal control points, P5 LE curvature."""
        with self._run_step ("Check preconditions") as step:
            sections = self.planform.wingSections
            defining = [sec for sec in sections.without_for_panels if sec.defines_airfoil]
            index    = lambda sec: sections.index (sec)
            step.add_values (sections=len (defining))

            # P1 - all airfoils Bezier based

            not_bezier = [sec for sec in defining if not Airfoil_Solid.is_bezier_based (sec.airfoil)]
            if not_bezier:
                step.add_message (Status.ERROR, "P1_NOT_BEZIER",
                                  "Airfoil(s) not Bezier based: " + ", ".join (sec.airfoil.name for sec in not_bezier) +
                                  " - convert them to Bezier in AirfoilEditor",
                                  sections=[index (sec) for sec in not_bezier])
                return step

            # P2 - no dihedral kink

            s_out = np.linspace (0.0, self.span, 50)[1:]                # without the root - bisector to the left half
            gamma = np.asarray (sections.dihedral_gamma_at (s_out), dtype=float)
            if np.ptp (gamma) > 1e-9:
                step.add_message (Status.ERROR, "P2_DIHEDRAL_KINK", "Dihedral changes along the span - not supported yet")

            # P4 - same number of control points (recommended)

            masters = [Airfoil_Solid.from_airfoil (sec.airfoil) for sec in defining]
            if len ({a.degrees for a in masters}) > 1:
                step.add_message (Status.WARNING, "P4_NCP_DIFFERENT",
                                  "Different number of control points: " +
                                  ", ".join (f"{a.name} {a.degrees[0] + 1}/{a.degrees[1] + 1}" for a in masters),
                                  sections=[index (sec) for sec in defining])

            # P5 - G2 at the LE

            for sec, a in zip (defining, masters):
                k_up, k_lo = a.le_curvature
                if abs (k_up - k_lo) > LE_CURV_TOL:
                    step.add_message (Status.ERROR, "P5_LE_CURVATURE",
                                      f"Section {index (sec)} (y = {sec.x:.0f} mm), airfoil '{a.name}': LE curvature upper "
                                      f"{k_up:.1f} / lower {k_lo:.1f} differ by {abs (k_up - k_lo):.1f} (limit {LE_CURV_TOL}) "
                                      f"- match the airfoil to G2 at the LE in AirfoilEditor",
                                      sections=[index (sec)])
        return step


    # ----- step 2 -----------------------------------------------------------


    def prepare_sections (self) -> Step_Result:
        """
        Master airfoils of the defining sections, elevated to a common degree per side,
        TE gap weights and panels - then the checks of the strak kinks and of the tip zone.
        """
        with self._run_step ("Prepare section airfoils") as step:
            defining = [sec for sec in self.planform.wingSections.without_for_panels if sec.defines_airfoil]
            masters  = [Airfoil_Solid.from_airfoil (sec.airfoil) for sec in defining]

            degree_upper = max (a.degrees[0] for a in masters)
            degree_lower = max (a.degrees[1] for a in masters)
            airfoils     = [a.elevated (degree_upper, degree_lower) for a in masters]

            self._sections = Solid_Sections (airfoils     = airfoils,
                                             x            = np.array ([sec.x  for sec in defining], dtype=float),
                                             cn           = np.array ([sec.cn for sec in defining], dtype=float),
                                             degree_upper = degree_upper,
                                             degree_lower = degree_lower,
                                             te_weights   = airfoils[0].te_gap_weights (self.x_blend))
            self.panels    = self._make_panels ()

            step.add_values (degrees=f"{degree_upper} / {degree_lower}", panels=len (self.panels))

            self._check_strak_kinks (step)
            self._check_tip_zone (step)
        return step


    @property
    def sections (self) -> Solid_Sections:
        """Step 2 - master airfoils of the defining sections."""
        if self._sections is None:
            raise RuntimeError ("Section airfoils not prepared")
        return self._sections


    def _check_strak_kinks (self, step: Step_Result):
        """
        Spanwise kink of the PC2 strak at interior sections - change of the surface angle
        (upper and lower side, along the chord) between just inboard and just outboard.
        The span fit rounds a kink - the message tells the designer it is there.
        """
        wing_sections = self.planform.wingSections
        x_c           = np.linspace (0.02, 0.98, 49)

        def z_mm (s: float) -> np.ndarray:                              # upper and lower z [mm] at s
            return np.concatenate (self._blended (s, self.cn_at (s)).z_at (x_c)) * self.chord_at (s)

        x = self.sections.x
        angle_max = 0.0
        for i in range (1, len (x) - 1):
            h         = min (KINK_DS, (x[i] - x[i-1]) / 2.0, (x[i+1] - x[i]) / 2.0)
            z_0       = z_mm (x[i])
            slope_in  = (z_0 - z_mm (x[i] - h)) / h
            slope_out = (z_mm (x[i] + h) - z_0) / h
            angle     = float (np.max (np.abs (np.degrees (np.arctan (slope_out) - np.arctan (slope_in)))))
            angle_max = max (angle_max, angle)

            if angle > KINK_ANGLE_INFO:
                status = Status.WARNING if angle > KINK_ANGLE_WARN else Status.INFO
                index  = [j for j, sec in enumerate (wing_sections) if abs (sec.x - x[i]) < EPSILON]
                step.add_message (status, "STRAK_KINK",
                                  f"Strak kink at y = {x[i]:.0f} mm, airfoil '{self.sections.airfoils[i].name}': "
                                  f"surface angle changes by {angle:.1f}° - consider a longer transition, "
                                  f"an additional section or a more similar airfoil",
                                  sections=index, span_range=(x[i], x[i]))
        step.add_values (kink_max_deg=round (angle_max, 2))


    def _check_tip_zone (self, step: Step_Result):
        """
        Zone at the tip where the TE gap ramp is blended into a linear shear (tip_rule) and where the
        PC2 airfoils are thinner than t_min (design §6.2) - the TE gap is kept constant up to the tip,
        so these airfoils are opened by the gap. Report only - no error.
        """
        span          = self.span
        self.tip_zone = Tip_Zone (span, span, span)
        if self.te_gap is None:
            return

        t_abs = lambda s: self._thickness_at (s)
        shear = lambda s: self.tip_rule (t_abs (s))[1]
        t_tip = t_abs (span)
        if shear (span) <= 0.0:
            return

        s_zone  = self._outermost (lambda s: shear (s) <= 0.0)
        s_shear = self._outermost (lambda s: shear (s) < 1.0)
        s_thin  = self._outermost (lambda s: t_abs (s) >= self.t_min)
        self.tip_zone = Tip_Zone (s_thin, s_zone, s_shear)
        step.add_values (s_zone=round (s_zone, 1), s_shear=round (s_shear, 1), t_tip_mm=round (t_tip, 2))

        if t_tip < self.t_min:
            text = (f"a linear shear outboard of y = {s_shear:.1f} mm" if s_shear < span
                    else f"{shear (span):.0%} linear shear at the tip")
            step.add_message (Status.INFO, "TIP_THIN",
                              f"PC2 airfoils thinner than {self.t_min:.1f} mm outboard of y = {s_thin:.1f} mm - "
                              f"opened by the constant TE gap of {self.te_gap:.2f} mm, {text} "
                              f"(PC2 thickness {t_tip:.2f} mm at the tip)",
                              span_range=(s_thin, span))


    # ----- step 3 -----------------------------------------------------------


    def build_stations (self) -> Step_Result:
        """Dense span stations of each panel - placement, blended airfoil with TE gap, 3D control points."""
        with self._run_step ("Build span stations") as step:
            for panel in self.panels:
                v, s       = self._station_positions (panel)
                placements = [self.placement_at (si, vi) for si, vi in zip (s, v)]
                airfoils   = [self.airfoil_at_station (p) for p in placements]
                cps        = [p.cpoints_3d (a) for p, a in zip (placements, airfoils)]

                panel.set_stations (Panel_Stations (s, v, placements, airfoils,
                                                    data_upper = np.stack ([u for u, _ in cps], axis=1),
                                                    data_lower = np.stack ([l for _, l in cps], axis=1)))

                for p, a in zip (placements, airfoils):
                    if a.sides_cross ():
                        step.add_message (Status.ERROR, "SIDES_CROSS", f"Upper and lower side cross at y = {p.s:.0f} mm",
                                          span_range=(p.s, p.s))
                        break

            step.add_values (stations=sum (len (p.stations.s) for p in self.panels))
        return step


    def placement_at (self, s: float, v: float | None = None) -> Station_Placement:
        """
        Placement of the airfoil at span position s [mm] (span parameter v, if known) - from the PC2 planform (le_te_at).

        flat: no dihedral - y = s, z = 0.
        Else at the root the station plane is the bisector to the left half (y = 0, like Wing_3d) - it cuts
        the panel obliquely, so the airfoil is stretched by 1 / cos (panel dihedral) normal to the chord.
        """
        sections = self.planform.wingSections
        le, te   = self.le_te_at (s, v)
        twist    = float (sections.twist_at (s))
        if self.flat:                                                   # dihedral rotated back - x-y plane
            return Station_Placement (float (s), float (le), float (te - le), twist, 0.0, float (s), 0.0)

        y, z     = sections.span_to_yz_3d (np.array ([s]))
        gamma    = float (np.atleast_1d (sections.dihedral_gamma_at (np.array ([s])))[0])

        panel    = next ((p for p in self.panels if p.contains (s)), None)
        if panel is None:
            gamma_panel = gamma
        else:
            gamma_panel = float (np.atleast_1d (sections.dihedral_gamma_at (np.array ([(panel.s_root + panel.s_tip) / 2.0])))[0])

        return Station_Placement (float (s), float (le), float (te - le), twist,
                                  gamma, float (y[0]), float (z[0]), stretch=1.0 / np.cos (gamma - gamma_panel))


    def airfoil_at_station (self, placement: Station_Placement) -> Airfoil_Solid:
        """Blended airfoil (like PC2 strak) at a station incl. the TE gap - blended into a shear at the tip."""
        airfoil = self._blended (placement.s, self.cn_at (placement.s))

        if self.te_gap is None:
            return airfoil
        gap, shear       = self.tip_rule (airfoil.max_thickness * placement.chord)
        w_upper, w_lower = self.sections.te_weights
        if shear > 0.0:
            s_upper, s_lower = airfoil.shear_weights ()
            w_upper = (1.0 - shear) * w_upper + shear * s_upper
            w_lower = (1.0 - shear) * w_lower + shear * s_lower
        return airfoil.with_te_gap (gap / placement.chord / 2.0, w_upper, w_lower)


    def tip_rule (self, t_abs: float) -> tuple[float, float]:
        """
        Tip rule (design §6.2) at a station with blended thickness t_abs [mm].
        Returns the TE gap [mm] - constant up to the tip, thinner airfoils are opened by it - and the
        shear fraction of the gap weights (0: smoothstep ramp over x_blend, 1: linear shear).

        The fraction rises with a smoothstep-5 while te_gap / t_abs goes from TIP_SHEAR_FROM to
        TIP_SHEAR_TO - at thin tip airfoils the S-shaped ramp would add inflections, a shear keeps them.
        Without te_gap there is no tip rule (0.0, 0.0).
        """
        if self.te_gap is None:
            return 0.0, 0.0
        r = (self.te_gap / t_abs - TIP_SHEAR_FROM) / (TIP_SHEAR_TO - TIP_SHEAR_FROM)
        r = float (np.clip (r, 0.0, 1.0))
        return self.te_gap, r**3 * (r * (r * 6.0 - 15.0) + 10.0)


    @property
    def t_min (self) -> float:
        """Thickness [mm] below which an airfoil is noticeably opened by the TE gap (0.0 without te_gap)."""
        return (self.te_gap or 0.0) / TE_GAP_MAX_RATIO


    # ----- step 4 -----------------------------------------------------------


    def fit_span (self) -> Step_Result:
        """Least squares cubic span fit of all control point columns of each panel with adaptive knots."""
        with self._run_step ("Fit span surfaces") as step:
            for panel in self.panels:
                panel.set_fit (self._fit_panel (panel))

                if panel.fit.max_dev > SPAN_FIT_TOL:
                    step.add_message (Status.WARNING, "FIT_TOL",
                                      f"Span fit surface deviation {panel.fit.max_dev:.3f} mm at y = {panel.fit.max_at:.0f} mm "
                                      f"> {SPAN_FIT_TOL} mm", span_range=(panel.fit.max_at, panel.fit.max_at))
                if panel.fit.max_fold > TIP_FOLD_TOL:
                    step.add_message (Status.WARNING, "TIP_FOLD",
                                      f"Span fit folds by {panel.fit.max_fold:.4f} mm beyond the tip plane",
                                      span_range=(self.tip_zone.s_zone, self.span))
                logger.debug (f"Span fit panel {panel.index}: {panel.fit.n_knots} interior knots, "
                              f"max deviation {panel.fit.max_dev:.4f} mm at {panel.fit.max_at:.0f} mm")

            step.add_values (knots=sum (p.fit.n_knots for p in self.panels),
                             max_dev_mm=round (self.fit_max_dev, 4), max_dev_at=round (self.fit_max_at, 1))
        return step


    # ----- step 5 -----------------------------------------------------------


    def build_solid (self) -> Step_Result:
        """B-rep of each panel - 5 faces."""
        with self._run_step ("Build solid") as step:
            for panel in self.panels:
                panel.set_brep (Brep (panel.fit.upper, panel.fit.lower))
                for problem in panel.brep.check ():
                    step.add_message (Status.ERROR, "TOPOLOGY", problem)
            step.add_values (faces=sum (len (p.brep.faces) for p in self.panels))
        return step


    # ----- step 6 -----------------------------------------------------------


    def assess_quality (self) -> Step_Result:
        """
        Final checks on the fitted surfaces at all stations - LE G1 angle, relative LE curvature
        difference upper / lower (G2, not enforced between the sections - design §5.4), volume.
        """
        with self._run_step ("Assess quality") as step:
            g1_max, g1_at, g2_max, g2_at = 0.0, 0.0, 0.0, 0.0
            for panel in self.panels:
                for w, placement in zip (panel.stations_w, panel.stations.placements):
                    airfoil = self._fitted_airfoil (panel, w, placement)

                    angle = airfoil.le_angle
                    if angle > g1_max:
                        g1_max, g1_at = angle, placement.s

                    k_up, k_lo = airfoil.le_curvature
                    rel = abs (k_up - k_lo) / ((k_up + k_lo) / 2.0)
                    if rel > g2_max:
                        g2_max, g2_at = rel, placement.s

            if g1_max > LE_G1_ANGLE_WARN:
                step.add_message (Status.WARNING, "LE_G1",
                                  f"LE tangent kink {g1_max:.2f}° at y = {g1_at:.0f} mm (limit {LE_G1_ANGLE_WARN}°)",
                                  span_range=(g1_at, g1_at))

            status = Status.WARNING if g2_max > LE_CURV_REL_WARN else Status.INFO
            step.add_message (status, "LE_G2",
                              f"LE curvature upper / lower differs by max. {g2_max:.1%} at y = {g2_at:.0f} mm"
                              + (f" (limit {LE_CURV_REL_WARN:.0%}) - more similar airfoils or a longer transition"
                              if status == Status.WARNING else ""),
                              span_range=(g2_at, g2_at))

            self.volume = mesh_volume (*self.mesh (N_VOLUME_U, N_VOLUME_V))
            step.add_values (le_g1_max_deg=round (g1_max, 3), le_g2_max_rel=round (g2_max, 4),
                             volume_cm3=round (self.volume / 1000.0, 2))
        return step


    # ----- results ----------------------------------------------------------


    def airfoil_at (self, s: float) -> Airfoil_Solid:
        """Normalized airfoil of the fitted surfaces at span position s [mm] (for checks)."""
        panel = next (p for p in self.panels if p.contains (s))
        return self._fitted_airfoil (panel, float (panel.w_of_v (self.v_of_s (s))), self.placement_at (s))


    def breps (self, side: str = "right", offset_y: float = 0.0) -> list[Brep]:
        """
        B-reps of the panels of the right or left half wing, moved outwards by offset_y [mm] -
        the left half is mirrored at y = 0.
        """
        if side == "right" and not offset_y:
            return [p.brep for p in self.panels]

        sign = 1.0 if side == "right" else -1.0

        def moved (surface: BSpline_Surface) -> BSpline_Surface:
            cp = surface.cpoints.copy ()
            cp[..., 1] = sign * (cp[..., 1] + offset_y)
            return surface._replace (cpoints=cp)

        return [Brep (moved (p.fit.upper), moved (p.fit.lower)) for p in self.panels]


    def mesh (self, n_u: int = N_MESH_U, n_v: int = N_MESH_V) -> tuple[np.ndarray, np.ndarray]:
        """
        Closed triangle mesh of the right half wing sampled from the surfaces - for the 3D preview (R8)
        and the volume. Each panel is a closed shell of its own.

        Args:
            n_u: chordwise points per side (cosine spacing)
            n_v: spanwise points per panel (cosine spacing in the panel parameter w)
        Returns:
            vertices (n, 3) [mm] and triangles (m, 3) - oriented outwards
        """
        if not self.panels:
            raise RuntimeError ("Section airfoils not prepared")

        u = (1.0 - np.cos (np.linspace (0.0, np.pi, n_u))) / 2.0
        w = (1.0 - np.cos (np.linspace (0.0, np.pi, n_v))) / 2.0
        all_vertices, all_faces, offset = [], [], 0
        for panel in self.panels:
            vertices, faces = shell_mesh (panel.fit.upper.eval (u, w), panel.fit.lower.eval (u, w))
            all_vertices.append (vertices)
            all_faces.append (faces + offset)
            offset += len (vertices)
        return np.concatenate (all_vertices), np.concatenate (all_faces)


    def write_step (self, path: str | Path, full_wing: bool = False, fuselage_width: float = 0.0):
        """
        Write the solid(s) as STEP file - each panel of each half wing is a part of its own.
        Full wing: both halves, moved apart by the fuselage width.
        """
        if not self.is_built:
            raise RuntimeError ("Solid not built")

        name  = self._wing.name or "wing"
        step  = Step_File (name)
        parts = []
        for side in (("right", "left") if full_wing else ("right",)):
            for i, brep in enumerate (self.breps (side, fuselage_width / 2.0)):
                part = f"{name} {side}" + (f" {i + 1}" if len (self.panels) > 1 else "")
                parts.append ((part, brep.write_to (step, part)))
        step.write (path, parts)


    # ----- private ----------------------------------------------------------


    def _reset_steps (self, i_from: int):
        """New (PENDING) results for the steps from index i_from on."""
        self._steps[i_from:] = [Step_Result (name) for name in STEP_NAMES[i_from:]]


    @contextmanager
    def _run_step (self, name: str) -> Iterator[Step_Result]:
        """
        Run the build step 'name' - the step body is the with block and reports to the yielded Step_Result.

        Its predecessors must be done, the following steps are reset to PENDING, time and status are set.
        An exception in the step becomes an ERROR message - with DEV_MODE it is raised (debugging).
        """
        i = STEP_NAMES.index (name)
        for prev in self._steps[:i]:
            if not prev.is_done:
                raise RuntimeError (f"Build step '{name}' needs '{prev.name}' to be done")

        self._reset_steps (i)
        step        = self._steps[i]
        step.status = Step_Status.RUNNING
        t0 = time.perf_counter ()
        try:
            yield step
        except Exception as exc:                                        # robust for the UI - report as error
            if DEV_MODE:
                step.status = Step_Status.ERROR
                raise
            logger.exception (f"Build step '{name}' failed")
            step.add_message (Status.ERROR, "EXCEPTION", f"{name}: {exc}")

        step.time   = time.perf_counter () - t0
        step.status = Step_Status.of_messages (step.messages)
        if DEV_MODE:
            logger.info (str (step))
        else:
            logger.debug (str (step))


    def _make_panels (self) -> list[Solid_Panel]:
        """Panels between dihedral kinks - one panel as long as kinks are not supported (P2)."""
        bounds = [0.0, self.span]
        return [Solid_Panel (i, s0, s1, self.v_of_s (s0), self.v_of_s (s1))
                for i, (s0, s1) in enumerate (zip (bounds[:-1], bounds[1:]))]


    def _fitted_airfoil (self, panel: Solid_Panel, w: float, placement: Station_Placement) -> Airfoil_Solid:
        """Normalized airfoil of the fitted surfaces of panel at w in the plane of placement."""
        Bw    = bspline_basis (panel.fit.knots_w, SPAN_DEGREE, np.array ([w]))[0]
        upper = placement.to_normalized (np.einsum ("ijc,j->ic", panel.fit.upper.cpoints, Bw))
        lower = placement.to_normalized (np.einsum ("ijc,j->ic", panel.fit.lower.cpoints, Bw))
        return Airfoil_Solid (upper, lower, f"solid_{placement.s:.0f}")


    def _thickness_at (self, s: float) -> float:
        """Max. thickness [mm] of the blended PC2 airfoil at span position s - without tip rule."""
        return self._blended (s, self.cn_at (s)).max_thickness * self.chord_at (s)


    def _outermost (self, condition: Callable[[float], bool]) -> float:
        """Outermost span position [mm] where condition (s) holds - scan in v from the tip, then bisect."""
        v_grid = np.linspace (1.0, 0.0, 201)
        i_in   = next ((i for i, v in enumerate (v_grid) if condition (float (self.s_of_v (v)))), len (v_grid) - 1)
        if i_in == 0:
            return self.span                                            # holds at the tip
        a, b = float (v_grid[i_in]), float (v_grid[i_in - 1])           # condition at a, not at b
        for _ in range (40):
            m = (a + b) / 2.0
            a, b = (m, b) if condition (float (self.s_of_v (m))) else (a, m)
        return float (self.s_of_v (a))


    def _station_positions (self, panel: Solid_Panel) -> tuple[np.ndarray, np.ndarray]:
        """
        Dense stations (v, s [mm]) of a panel - cosine clustered in v at panel root and tip,
        incl. all defining sections within the panel and extra stations in the tip zone (tip rule).
        """
        v = panel.v_of_w ((1.0 - np.cos (np.linspace (0.0, np.pi, self.n_stations))) / 2.0)
        if self.tip_zone.s_zone < panel.s_tip and panel.s_tip >= self.span - EPSILON:
            v_zone = self.v_of_s (max (self.tip_zone.s_zone, panel.s_root))
            v = np.concatenate ((v, np.arange (v_zone, panel.v_tip, TIP_STATION_DV)))

        x_sections = np.array ([x for x in self.sections.x if panel.contains (x)])
        v_sections = np.round ([self.v_of_s (x) for x in x_sections], 9)
        v = np.unique (np.round (np.concatenate ((v, v_sections)), 9))
        s = np.asarray (self.s_of_v (v), dtype=float)

        keep  = np.concatenate (([True], np.diff (v) > 1e-4))           # no stations closer than 1e-4 in v ...
        keep |= np.isin (v, v_sections)                                 # ... except sections
        v, s  = v[keep], s[keep]
        s[0], s[-1] = panel.s_root, panel.s_tip
        s[np.isin (v, v_sections)] = x_sections                         # exact section positions
        return v, s


    def _blended (self, s: float, cn: float) -> Airfoil_Solid:
        """Blended master airfoil at span position s - like Wing_3d._blend_partners."""
        x = self.sections.x
        i_left = max (0, int (np.searchsorted (x, s + EPSILON, side="right")) - 1)
        left   = self.sections.airfoils[i_left]
        if i_left == len (x) - 1 or abs (s - x[i_left]) < EPSILON:
            return left

        right = self.sections.airfoils[i_left + 1]
        if left.name == right.name:
            return left
        if self.sections.cn[i_left] == self.sections.cn[i_left + 1]:
            t = (s - x[i_left]) / (x[i_left + 1] - x[i_left])
        else:
            t = (cn - self.sections.cn[i_left]) / (self.sections.cn[i_left + 1] - self.sections.cn[i_left])
        return Airfoil_Solid.blend (left, right, float (np.clip (t, 0.0, 1.0)))


    def _fit_panel (self, panel: Solid_Panel) -> Panel_Fit:
        """
        Span fit of a panel with adaptive knots (design §5.3) - starts with a uniform subdivision
        plus the interior sections, then refines the worst intervals until SPAN_FIT_TOL is reached
        or the knot spacing would get below h_min. At the tip it also refines where the fit folds
        beyond the tip plane (TIP_FOLD_TOL).
        """
        w      = panel.stations_w
        data   = np.concatenate ((panel.stations.data_upper, panel.stations.data_lower))  # (n_cols, n_s, 3)
        s_of_w = lambda w: float (self.s_of_v (float (panel.v_of_w (w))))
        dv     = panel.v_tip - panel.v_root
        width  = lambda a, b: max (s_of_w (b) - s_of_w (a),             # knot interval [mm] -
                                   (b - a) * dv * self.span)            # or in v near a tip

        # initial knots - uniform plus interior sections, not closer than H_MIN

        interior   = []
        sections_w = [float (panel.w_of_v (self.v_of_s (x))) for x in self.sections.x if panel.contains (x)]
        candidates = np.concatenate ((np.linspace (0.0, 1.0, N_KNOTS_INITIAL + 1)[1:-1], sections_w))
        for k in sorted (candidates):
            if width (0.0, k) >= H_MIN and width (k, 1.0) >= H_MIN and \
               all (abs (width (i, k)) >= H_MIN for i in interior):
                interior.append (k)

        # refine where the deviation is above tolerance - only the worst intervals per iteration,
        # so that the spill-over of a local deviation doesn't add knots in the neighborhood

        knots   = clamped_knots (interior, SPAN_DEGREE)
        cp, res = self._fit (knots, w, data)
        dev     = self._surface_deviation (panel, res)
        fold    = self._tip_fold (panel, data, res)

        for _ in range (MAX_FIT_ITER):
            bounds     = np.concatenate (([0.0], interior, [1.0]))
            candidates = []                                             # (relative deviation, new knot)
            for a, b in zip (bounds[:-1], bounds[1:]):
                in_int   = (w >= a) & (w <= b)
                dev_int  = dev[in_int].max (initial=0.0)
                fold_int = fold[in_int].max (initial=0.0)
                folded   = fold_int > TIP_FOLD_TOL
                h_min    = H_MIN_TIP if folded or s_of_w (b) > self.tip_zone.s_zone + EPSILON else H_MIN
                if (dev_int > SPAN_FIT_TOL or folded) and width (a, b) >= 2 * h_min:
                    candidates.append ((max (dev_int / SPAN_FIT_TOL, fold_int / TIP_FOLD_TOL), (a + b) / 2.0))
            if not candidates:
                break
            dev_worst = max (d for d, _ in candidates)
            interior.extend (k for d, k in candidates if d >= 0.5 * dev_worst)
            interior.sort ()

            knots   = clamped_knots (interior, SPAN_DEGREE)
            cp, res = self._fit (knots, w, data)
            dev     = self._surface_deviation (panel, res)
            fold    = self._tip_fold (panel, data, res)

        n_u = len (panel.stations.data_upper)
        cp_upper, cp_lower = cp[:n_u], cp[n_u:].copy ()
        cp_lower[0] = cp_upper[0]                                       # LE column identical

        deg_up, deg_lo = self.sections.degree_upper, self.sections.degree_lower
        return Panel_Fit (knots_w  = knots,
                          upper    = BSpline_Surface (deg_up, SPAN_DEGREE, clamped_knots ([], deg_up), knots, cp_upper),
                          lower    = BSpline_Surface (deg_lo, SPAN_DEGREE, clamped_knots ([], deg_lo), knots, cp_lower),
                          max_dev  = float (dev.max ()),
                          max_at   = float (panel.stations.s[np.argmax (dev)]),
                          max_fold = float (fold.max ()))


    def _tip_fold (self, panel: Solid_Panel, data: np.ndarray, residual: np.ndarray) -> np.ndarray:
        """
        Fold [mm] of the fitted control point columns towards the tip plane at each station of panel -
        overshoot beyond the tip plane or a step back inboard. The span fit ignores residuals normal to
        the station planes (reparametrization), but at a steep tip outline they fold the skin beyond the
        tip cap. Zeros if panel doesn't end at the tip.
        """
        n_s = data.shape[1]
        if panel.s_tip < self.span - EPSILON:
            return np.zeros (n_s)

        tip    = panel.stations.placements[-1]
        normal = np.array ([0.0, np.cos (tip.gamma), np.sin (tip.gamma)])
        origin = np.array ([0.0, tip.y, tip.z])
        dist   = (data + residual - origin) @ normal                    # (n_cols, n_s) - negative inboard

        overshoot    = np.maximum (dist, 0.0).max (axis=0)
        backstep     = np.zeros (n_s)
        backstep[1:] = np.maximum (dist[:, :-1] - dist[:, 1:], 0.0).max (axis=0)
        return np.maximum (overshoot, backstep)


    @staticmethod
    def _fit (knots: np.ndarray, w: np.ndarray, data: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
        """
        Least squares fit of all columns with fixed end points.

        Args:
            knots: full span knot vector
            w:     (n_s) parameters of the data
            data:  (n_cols, n_s, 3) control point columns
        Returns:
            cpoints:   (n_cols, n_cp, 3) span control points
            residual:  (n_cols, n_s, 3) fitted minus data control points at each station
        """
        B      = bspline_basis (knots, SPAN_DEGREE, w)                  # (n_s, n_cp)
        n_cols = data.shape[0]
        D      = data.transpose (1, 0, 2).reshape (len (w), -1)         # (n_s, n_cols*3)

        first, last = D[0], D[-1]
        rhs   = D - np.outer (B[:, 0], first) - np.outer (B[:, -1], last)
        inner = np.linalg.lstsq (B[:, 1:-1], rhs, rcond=None)[0]
        Q     = np.vstack ((first, inner, last))                        # (n_cp, n_cols*3)

        residual = (B @ Q - D).reshape (len (w), n_cols, 3).transpose (1, 0, 2)
        return Q.reshape (-1, n_cols, 3).transpose (1, 0, 2), residual


    def _surface_deviation (self, panel: Solid_Panel, residual: np.ndarray) -> np.ndarray:
        """
        Max normal distance [mm] fitted surface - PC2 strak at each station of panel.

        The chordwise curves are Bezier, so the difference curve is the Bezier of the control
        point residuals. It is taken in the station plane and projected onto the normal of the
        strak curve - a shift along the curve (reparametrization) doesn't change the shape.
        """
        u     = (1.0 - np.cos (np.linspace (0.0, np.pi, N_DEV_SAMPLES))) / 2.0
        n_u   = self.sections.degree_upper + 1
        dev   = np.zeros (residual.shape[1])

        for res, data, degree in ((residual[:n_u], panel.stations.data_upper, self.sections.degree_upper),
                                  (residual[n_u:], panel.stations.data_lower, self.sections.degree_lower)):
            bernstein   = bspline_basis (clamped_knots ([], degree),     degree,     u)   # (n_samples, n_cp)
            bernstein_d = bspline_basis (clamped_knots ([], degree - 1), degree - 1, u)   # for the tangent
            for j, placement in enumerate (panel.stations.placements):
                ref    = placement.to_normalized (data[:, j])
                delta  = placement.to_normalized (data[:, j] + res[:, j]) - ref
                diff   = bernstein @ delta                                               # (n_samples, 2)
                tang   = bernstein_d @ np.diff (ref, axis=0)
                normal = np.column_stack ((-tang[:, 1], tang[:, 0])) / np.linalg.norm (tang, axis=1)[:, None]
                dist   = np.abs (np.sum (diff * normal, axis=1)).max () * placement.chord
                dev[j] = max (dev[j], dist)
        return dev
