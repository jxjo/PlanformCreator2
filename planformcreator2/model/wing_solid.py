#!/usr/bin/env python
# -*- coding: utf-8 -*-
"""

Smooth closed solid of the right half wing for STEP export (mold making)

    Coordinates in [mm] - x chordwise (downstream), y spanwise (right tip), z up

    Chordwise the surfaces are the exact Bezier curves of the section airfoils, along the span
    the control points are fitted by a cubic B-spline (least squares, adaptive knots).
    The solid of a panel has 5 faces: upper skin, lower skin, trailing edge face, root cap, tip cap.

    Wing_Solid                          - the solid of the half wing - pre_check () and build ()
        |-- Solid_Message               - locatable message (sections, span range) of pre-check or build
        |-- Solid_Sections              - pre-check: master airfoils of the defining sections
        |-- Tip_Zone                    - pre-check: span positions of the tip rule
        |-- Solid_Panel                 - span range between dihedral kinks
            |-- Panel_Stations          - build: dense span stations
            |-- Panel_Fit               - build: span fitted surfaces
            |-- Brep                    - build: the solid
        |-- Solid_Quality               - quality along the span

    Geometry (Airfoil_Solid, B-splines, Brep, mesh) in wing_solid_geometry.py
    See doc/Wing_Solid_design.md
"""

from __future__                     import annotations

import logging
import time
from collections.abc                import Callable
from dataclasses                    import dataclass, field
from enum                           import Enum
from functools                      import lru_cache
from pathlib                        import Path
from typing                         import TYPE_CHECKING, NamedTuple

import numpy as np

from airfoileditor.base.spline      import Bezier
from airfoileditor.resources        import DEV_MODE

from .planform                      import N_Distrib_Bezier
from .step_file                     import Step_File
from .wing_solid_geometry           import (Airfoil_Solid, Kink_Rounding, Station_Placement, BSpline_Surface, Brep,
                                            bspline_basis, clamped_knots,
                                            normal_distance, shell_mesh, mesh_volume)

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
TIP_SHEAR_FROM   = 0.1                          # te_gap / thickness - the gap ramp is blended into a linear shear ...
TIP_SHEAR_TO     = 1.0                          # ... up to a pure shear
SPAN_DEGREE      = 3                            # degree of the span fit
N_STATIONS       = 121                          # dense span stations for the fit
N_KNOTS_INITIAL  = 4                            # initial uniform knot intervals of the span fit
MAX_FIT_ITER     = 60                           # max refinement iterations of the span fit
KINK_ANGLE_INFO  = 0.5                          # spanwise surface angle change at a section - info [°]
KINK_ANGLE_WARN  = 2.0                          # ... - warning [°]
KINK_DS          = 2.0                          # span step for the one-sided slopes at a section [mm]
SMOOTH_R         = 100.0                        # smooth strak - width over which a kink is rounded on each side [mm] ...
SMOOTH_R_FRAC    = 0.5                          # ... at most this fraction of the adjacent section interval
STRAK_DEV_WARN   = 0.1                          # deviation of the solid from PC2's strak [mm] - up to this it's fine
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
    """
    Message of the pre-check or the build (see design §8.1.2) - split by what the user wants to know:
        text - what is it? Short, as it is shown at its location in the diagram
        help - what can I do? Independent of the location - so equal for equal problems
    """

    status     : Status                                     # OK: positive feedback
    code       : str
    text       : str
    help       : str                        = ""
    sections   : list[int]                  = field (default_factory=list)      # located at wing sections ...
    span_range : tuple[float, float] | None = None                              # ... or at a span position / range [mm]


    def __str__ (self) -> str:
        where = ""
        if self.sections:
            where = f" - section {', '.join (str (i) for i in self.sections)}"
        elif self.span_range is not None:
            where = f" - y = {self.span_range[0]:.0f} mm"
        return f"{self.status.name:7} {self.code:18} {self.text}{where}"


    @staticmethod
    def worst_status (messages: list[Solid_Message]) -> Status:
        """Worst status of the messages - OK if there are none."""
        return max ((m.status for m in messages), key=lambda status: status.value, default=Status.OK)



#-------------------------------------------------------------------------------
# Model
#-------------------------------------------------------------------------------


class Solid_Sections (NamedTuple):
    """Master airfoils of the defining sections, elevated to a common degree per side."""

    airfoils     : list[Airfoil_Solid]
    x            : np.ndarray                       # span positions of the sections [mm]
    cn           : np.ndarray                       # normalized chord of the sections
    degree_upper : int
    degree_lower : int
    te_weights   : tuple[np.ndarray, np.ndarray]    # TE gap weights of the control points per side
    smooth       : tuple[Kink_Rounding, ...] = ()   # smooth strak - rounding of the kink at each inner section
    smooth_radius: float = 0.0                      # ... and its radius [mm]



class Tip_Zone (NamedTuple):
    """Span positions [mm] of the tip rule (design §6.2) - the half span if not reached."""

    s_zone     : float                              # gap ramp blended into a shear, extra stations and H_MIN_TIP from
    s_shear    : float                              # TE gap as pure linear shear from



class Panel_Stations (NamedTuple):
    """Dense span stations of a panel."""

    s          : np.ndarray                         # span positions [mm]
    v          : np.ndarray                         # span parameters v
    placements : list[Station_Placement]
    airfoils   : list[Airfoil_Solid]                # blended incl. tip rule and TE gap
    data_upper : np.ndarray                         # (n_u, n_s, 3) 3D control points of the stations
    data_lower : np.ndarray                         # (n_l, n_s, 3)



class Panel_Fit (NamedTuple):
    """Span fitted surfaces of a panel."""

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



class Solid_Quality (NamedTuple):
    """Quality along the span - at all stations of the fitted surfaces."""

    s          : np.ndarray                         # span positions [mm]
    dev_upper  : np.ndarray                         # largest distance along the chord to PC2's strak incl. TE gap ...
    dev_lower  : np.ndarray                         # ... normal to the surface, positive is outwards [mm]
    le_radius  : np.ndarray                         # LE radius [mm] - smaller one of upper and lower side


    @property
    def dev_max (self) -> float:
        """Max. deviation [mm] from PC2's strak."""
        return float (self._dev.max ())


    @property
    def dev_max_at (self) -> float:
        """Span position [mm] of dev_max."""
        return float (self.s[np.argmax (self._dev)])


    @property
    def _dev (self) -> np.ndarray:
        return np.maximum (np.abs (self.dev_upper), np.abs (self.dev_lower))



class Solid_Panel:
    """
    Span range of the solid between dihedral kinks (design §7.1) - own stations, span fit and B-rep.

    The surfaces of a panel are parametrized by w in [0, 1] from panel root to panel tip -
    w is linear in the span parameter v of the wing (w = v for a single panel).
    stations, fit and brep are set by Wing_Solid.build () - before they raise a RuntimeError.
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
        """Dense span stations."""
        if self._stations is None:
            raise RuntimeError (f"{self}: span stations not built")
        return self._stations


    def set_stations (self, stations: Panel_Stations):
        """Set the span stations."""
        self._stations = stations


    @property
    def fit (self) -> Panel_Fit:
        """Span fitted surfaces."""
        if self._fit is None:
            raise RuntimeError (f"{self}: span surfaces not fitted")
        return self._fit


    def set_fit (self, fit: Panel_Fit):
        """Set the span fitted surfaces."""
        self._fit = fit


    @property
    def brep (self) -> Brep:
        """B-rep of the solid."""
        if self._brep is None:
            raise RuntimeError (f"{self}: solid not built")
        return self._brep


    def set_brep (self, brep: Brep):
        """Set the B-rep of the solid."""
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

    Two stages (design §8.1.1), each returns True if it ended without an ERROR:
        pre_check ()    - preconditions P0 - P5 (design §3), master airfoils, strak kinks, tip zone
        build ()        - span stations, span fit, B-rep - runs the pre-check if not done. Then assesses the quality

    Results:
        is_pre_checked, is_pre_check_ok, pre_check_messages
        is_built, build_messages, panels
        quality, quality_messages and the key figures

    The build works per panel (design §7.1) - one panel as long as dihedral kinks are not supported (P2).
    With DEV_MODE an exception is raised instead of reported as an ERROR message.
    """


    def __init__ (self, wing: Wing, *,
                  te_gap: float | None = TE_GAP,
                  x_blend: float = X_BLEND,
                  smooth_strak: bool = True,
                  flat: bool = True,
                  n_stations: int = N_STATIONS):
        """
        Args:
            wing:        the wing
            te_gap:      absolute TE gap [mm] - None: keep the (blended) gaps of the airfoils
            x_blend:     chordwise blend range of the TE gap - blended into a linear shear at the tip (design §6.2)
            smooth_strak: round the kinks of PC2's linear strak at the sections - airfoils exact at the sections (design §5.5)
            flat:        half wing rotated back by its dihedral into the x-y plane (mold making) -
                         False: with dihedral, the root cap is the bisector plane y = 0 (design §7.1)
            n_stations:  number of dense span stations per panel for the fit
        """
        self._wing        = wing
        self.te_gap       = te_gap
        self.x_blend      = x_blend
        self.smooth_strak = bool (smooth_strak)
        self.flat         = bool (flat)
        self.n_stations   = int (n_stations)

        # state and messages

        self._is_pre_check_ok   : bool | None         = None     # None: pre-check not run
        self._is_built          : bool                = False
        self.pre_check_messages : list[Solid_Message] = []
        self.build_messages     : list[Solid_Message] = []
        self.quality_messages   : list[Solid_Message] = []

        # results of the pre-check

        self._sections          : Solid_Sections | None = None
        self.panels             : list[Solid_Panel]     = []
        self.tip_zone           : Tip_Zone              = Tip_Zone (self.span, self.span)
        self.kink_max           : float                 = 0.0    # max spanwise surface angle change at a section [°]

        # quality of the built solid

        self.quality            : Solid_Quality | None = None
        self.parting_z          : float               = 0.0      # height range of LE and TE by twist [mm] - 0: flat parting line
        self.le_g1_max          : float               = 0.0      # LE tangent kink upper / lower [°]
        self.le_g2_max          : float               = 0.0      # relative LE curvature difference upper / lower
        self.volume             : float               = 0.0      # [mm³]

        # span parameter v - the parameter of a Bezier chord distribution, else s / span
        #   The Bezier may start outboard of a straight part at the root - this is linear in v with the
        #   same ds/dv as the Bezier at its start, so there is no artificial kink

        self._span_bezier : Bezier | None = None
        self._v_bezier    : float         = 0.0                         # the Bezier starts here
        n_distrib = self.planform.n_distrib
        bezier    = n_distrib.bezier if isinstance (n_distrib, N_Distrib_Bezier) else None
        if bezier is not None and abs (bezier.cpoints_x[-1] - 1.0) < 1e-10:
            x0, x1 = float (bezier.cpoints_x[0]), float (bezier.cpoints_x[1])
            dx_dt  = max ((len (bezier.cpoints_x) - 1) * (x1 - x0), 0.5 * (1.0 - x0))      # not 0 if x1 = x0
            self._span_bezier = bezier
            self._v_bezier    = x0 / (x0 + dx_dt) if x0 > 1e-10 else 0.0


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
        v = self.v_of_s (s) if v is None else float (v)
        if v < self._v_bezier:                                          # straight part at the root
            return float (self.planform.n_distrib.at (float (s) / self.span, fast=False))
        u     = np.array ([(v - self._v_bezier) / (1.0 - self._v_bezier)])
        _, cn = self._span_bezier.eval (u, update_cache=False)
        return float (np.asarray (cn)[0])


    def v_of_s (self, s: float) -> float:
        """
        Span parameter v of the surfaces at span position s [mm].

        For a Bezier chord distribution v is the Bezier parameter (after a straight part at the root) -
        chord, LE and TE are then polynomials in v, also at a tip with a vertical tangent (where c(s) ~ sqrt).
        """
        xn = float (s) / self.span
        if self._span_bezier is None:
            return xn
        x0 = float (self._span_bezier.cpoints_x[0])
        if xn < x0:
            return xn / x0 * self._v_bezier
        return self._v_bezier + (1.0 - self._v_bezier) * float (self._span_bezier.eval_u_on_x (xn, fast=False))


    def s_of_v (self, v: float | np.ndarray) -> float | np.ndarray:
        """Span position s [mm] at span parameter v."""
        if self._span_bezier is None:
            return np.asarray (v) * self.span
        v_arr = np.atleast_1d (np.asarray (v, dtype=float))
        u     = np.maximum (v_arr - self._v_bezier, 0.0) / (1.0 - self._v_bezier)
        x, _  = self._span_bezier.eval (u, update_cache=False)
        xn    = np.asarray (x, dtype=float)
        if self._v_bezier > 0.0:
            xn = np.where (v_arr < self._v_bezier, v_arr / self._v_bezier * float (self._span_bezier.cpoints_x[0]), xn)
        s     = xn * self.span
        return float (s[0]) if np.isscalar (v) else s


    # ----- pre-check and build ----------------------------------------------


    def pre_check (self) -> bool:
        """Check if the solid can be built and prepare the section airfoils - returns is_pre_check_ok."""
        self.pre_check_messages = []
        self._reset_build ()
        self._is_pre_check_ok   = False                                 # also if an exception is raised (DEV_MODE)
        self._is_pre_check_ok   = self._run ((self._check_preconditions, self._prepare_sections),
                                             self.pre_check_messages)
        return self._is_pre_check_ok


    def build (self) -> bool:
        """Build the solid and assess its quality - runs the pre-check if not done. Returns is_built."""
        if not self.is_pre_checked:
            self.pre_check ()
        if not self.is_pre_check_ok:
            return False

        self._reset_build ()
        self._is_built = self._run ((self._build_stations, self._fit_span, self._build_breps), self.build_messages)
        if self._is_built:
            self._run ((self._assess_quality,), self.quality_messages)
        return self._is_built


    def _reset_build (self):
        """No solid and no quality."""
        self._is_built        = False
        self.build_messages   = []
        self.quality_messages = []
        self.quality          = None


    def _run (self, methods: tuple[Callable, ...], msgs: list[Solid_Message]) -> bool:
        """
        Run the methods in order, they add their messages to msgs. Stops at the first ERROR - returns False.
        An exception becomes an ERROR message - with DEV_MODE it is raised (debugging).
        """
        for method in methods:
            t0 = time.perf_counter ()
            try:
                method (msgs)
            except Exception as exc:                                    # robust for the UI - report as error
                if DEV_MODE:
                    raise
                logger.exception (f"{self} {method.__name__} failed")
                msgs.append (Solid_Message (Status.ERROR, "EXCEPTION", "internal error", help=f"Internal error - {type (exc).__name__}: {exc}"))
            logger.debug (f"{self} {method.__name__} {time.perf_counter () - t0:.3f}s")

            if Solid_Message.worst_status (msgs) == Status.ERROR:
                for m in msgs:
                    if m.status == Status.ERROR:
                        logger.error (f"{m} - {m.help}")
                return False
        return True


    @property
    def is_pre_checked (self) -> bool:
        """True if the pre-check has run - with or without an ERROR."""
        return self._is_pre_check_ok is not None


    @property
    def is_pre_check_ok (self) -> bool:
        """True if the pre-check has run without an ERROR - the solid can be built."""
        return self._is_pre_check_ok is True


    @property
    def is_built (self) -> bool:
        """True if the solid is built without an ERROR - it can be exported."""
        return self._is_built


    @property
    def messages (self) -> list[Solid_Message]:
        """All messages - of the pre-check, the build and the quality."""
        return self.pre_check_messages + self.build_messages + self.quality_messages


    @property
    def fit_max_dev (self) -> float:
        """Max surface normal distance of the span fit to the PC2 strak [mm] - all panels."""
        return max ((p.fit.max_dev for p in self.panels), default=0.0)


    @property
    def fit_max_at (self) -> float:
        """Span position [mm] of fit_max_dev."""
        return max (self.panels, key=lambda p: p.fit.max_dev).fit.max_at if self.panels else 0.0


    # ----- pre-check: preconditions ------------------------------------------


    def _check_preconditions (self, msgs: list[Solid_Message]):
        """P0 airfoil files found, P1 Bezier, P2 no dihedral kink, P5 LE curvature (design §3)."""
        sections = self.planform.wingSections

        # the airfoil of each section - PC2 replaces a missing one silently by an example or strak airfoil (P0)

        for i, sec in enumerate (sections):
            if sec.is_for_panels:
                continue
            if sec.airfoil_file_missing:
                msgs.append (Solid_Message (Status.ERROR, "P0_AIRFOIL_MISSING", "file not found",
                                            help="An airfoil file is missing. Put it back into its directory or assign another airfoil.",
                                            sections=[i]))
            elif not sec.defines_airfoil:
                continue
            elif not Airfoil_Solid.is_bezier_based (sec.airfoil):
                msgs.append (Solid_Message (Status.ERROR, "P1_NOT_BEZIER", "not Bezier",
                                            help="The solid needs Bezier based airfoils. Convert the airfoil to Bezier in AirfoilEditor.",
                                            sections=[i]))
            else:
                k_up, k_lo = Airfoil_Solid.from_airfoil (sec.airfoil).le_curvature
                if abs (k_up - k_lo) > LE_CURV_TOL:
                    msgs.append (Solid_Message (Status.ERROR, "P5_LE_CURVATURE", f"LE curvature {k_up:.0f} / {k_lo:.0f}",
                                                help=f"The LE curvature of upper and lower side must match (max. difference {LE_CURV_TOL:.0f}). "
                                                     f"Adjust the Bezier curves in AirfoilEditor.",
                                                sections=[i]))

        # dihedral kink - the root is the bisector to the left half

        defining = [sec for sec in sections if sec.defines_dihedral and not sec.is_tip]
        for inner, sec in zip (defining[:-1], defining[1:]):
            if abs (sec.dihedral - inner.dihedral) > 1e-6:
                msgs.append (Solid_Message (Status.ERROR, "P2_DIHEDRAL_KINK", f"dihedral {inner.dihedral:g}° / {sec.dihedral:g}°",
                                            help="A change of the dihedral along the span is not supported yet.",
                                            span_range=(sec.x, sec.x)))


    # ----- pre-check: section airfoils ---------------------------------------


    def _prepare_sections (self, msgs: list[Solid_Message]):
        """
        Master airfoils of the defining sections, elevated to a common degree per side,
        TE gap weights and panels - then the checks of the strak kinks and of the tip zone.
        """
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

        if self.smooth_strak:
            self._smooth_strak ()
        self._check_strak_kinks (msgs)
        self._set_tip_zone ()
        self._check_tip_chord (msgs)


    @property
    def sections (self) -> Solid_Sections:
        """Master airfoils of the defining sections - set by the pre-check."""
        if self._sections is None:
            raise RuntimeError ("Section airfoils not prepared")
        return self._sections


    @property
    def _or_smooth (self) -> str:
        """Addition to a help text - if smooth strak isn't used yet."""
        return "" if self.smooth_strak else " or switch on 'Smooth strak'"


    def _smooth_strak (self):
        """
        Smooth strak (design §5.5) - rounds the kinks of PC2's linear strak at the inner sections by a
        closed-form correction of the blend weights (Kink_Rounding). The airfoils stay exact at the sections,
        outside the roundings it is PC2's strak. The deviation from it is part of the quality.
        """
        x = self.sections.x
        if len (x) < 3:
            return                                                      # no inner section - no kink

        # one rounding per inner section - inboard / outboard at most SMOOTH_R_FRAC of the interval,
        #   so neighbouring roundings don't overlap and root and tip stay exact

        intervals = np.diff (x)
        h         = 1e-3                                                # for the slopes of PC2's strak [mm]
        smooth    = []
        for i in range (1, len (x) - 1):
            w_0   = self._strak_weights (x[i])
            d_in  = (w_0 - self._strak_weights (x[i] - h)) / h
            d_out = (self._strak_weights (x[i] + h) - w_0) / h
            smooth.append (Kink_Rounding.of_kink (x[i], d_in, d_out,
                                                  radius_in  = min (SMOOTH_R, SMOOTH_R_FRAC * intervals[i-1]),
                                                  radius_out = min (SMOOTH_R, SMOOTH_R_FRAC * intervals[i])))
        radius = max (max (kr.radius_in, kr.radius_out) for kr in smooth)
        self._sections = self.sections._replace (smooth=tuple (smooth), smooth_radius=radius)


    def _check_strak_kinks (self, msgs: list[Solid_Message]):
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
                msgs.append (Solid_Message (status, "STRAK_KINK", f"kink {angle:.1f}°",
                                            help="The surface has a kink at a wing section. Use a longer transition, "
                                                 f"an additional section or a more similar airfoil{self._or_smooth}.",
                                            sections=index))
        self.kink_max = angle_max


    def _set_tip_zone (self):
        """Zone at the tip where the TE gap ramp is blended into a linear shear (tip_rule, design §6.2)."""
        self.tip_zone = Tip_Zone (self.span, self.span)
        if self.te_gap is None:
            return

        # both scans start at the same positions - so the (slow) thickness is cached

        t_abs = lru_cache (maxsize=None) (lambda v: self._thickness_at (float (self.s_of_v (v)), v))
        shear = lambda v: self.tip_rule (t_abs (v))[1]
        if shear (1.0) > 0.0:
            self.tip_zone = Tip_Zone (s_zone  = self._outermost (lambda v: shear (v) <= 0.0),
                                      s_shear = self._outermost (lambda v: shear (v) < 1.0))


    def _check_tip_chord (self, msgs: list[Solid_Message]):
        """
        Tip airfoil at least as thick as the TE gap (no pure shear at the tip) - else recommend a tip chord.
        Only a hint - the gap is constant up to the tip, so it opens a thinner airfoil.
        """
        if self.te_gap is None:
            return

        chord = self.chord_at (self.span)
        t_tip = self._thickness_at (self.span, 1.0)
        t_rec = self.te_gap / TIP_SHEAR_TO
        where = (self.span, self.span)
        if t_tip >= t_rec:
            msgs.append (Solid_Message (Status.OK, "TIP_CHORD", f"tip chord {chord:.1f} mm", span_range=where))
        else:
            chord_rec = np.ceil (chord * t_rec / t_tip)
            msgs.append (Solid_Message (Status.INFO, "TIP_CHORD", f"tip chord {chord:.1f} mm - better {chord_rec:.0f} mm",
                                        help=f"With a tip chord of {chord_rec:.0f} mm the tip airfoil is as thick as the trailing edge "
                                             f"({self.te_gap:.1f} mm). A thinner tip can hardly be milled.",
                                        span_range=where))


    # ----- build: span stations ----------------------------------------------


    def _build_stations (self, msgs: list[Solid_Message]):
        """Dense span stations of each panel - placement, blended airfoil with TE gap, 3D control points."""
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
                    msgs.append (Solid_Message (Status.ERROR, "SIDES_CROSS", "sides cross",
                                                help="Upper and lower side of the airfoil cross. Check the airfoils around this position.",
                                                span_range=(p.s, p.s)))
                    break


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


    def airfoil_at_station (self, placement: Station_Placement, smooth: bool = True) -> Airfoil_Solid:
        """
        Blended airfoil at a station incl. the TE gap - blended into a shear at the tip.
        smooth = False: PC2's linear strak without the roundings of smooth strak
        """
        airfoil = self._blended (placement.s, self.cn_at (placement.s), smooth=smooth)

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


    # ----- build: span fit ---------------------------------------------------


    def _fit_span (self, msgs: list[Solid_Message]):
        """Least squares cubic span fit of all control point columns of each panel with adaptive knots."""
        for panel in self.panels:
            panel.set_fit (self._fit_panel (panel))

            if panel.fit.max_fold > TIP_FOLD_TOL:
                msgs.append (Solid_Message (Status.WARNING, "TIP_FOLD", f"fold {panel.fit.max_fold:.4f} mm",
                                            help="The surface folds slightly at the tip. Try a larger tip chord.",
                                            span_range=(self.tip_zone.s_zone, self.span)))
            logger.debug (f"Span fit panel {panel.index}: {panel.fit.n_knots} interior knots, "
                          f"max deviation {panel.fit.max_dev:.4f} mm at {panel.fit.max_at:.0f} mm")


    # ----- build: B-rep ------------------------------------------------------


    def _build_breps (self, msgs: list[Solid_Message]):
        """B-rep of each panel - 5 faces."""
        for panel in self.panels:
            panel.set_brep (Brep (panel.fit.upper, panel.fit.lower))
            for problem in panel.brep.check ():
                msgs.append (Solid_Message (Status.ERROR, "TOPOLOGY", "invalid solid", help=f"Internal error - {problem}"))


    # ----- build: quality ----------------------------------------------------


    def _assess_quality (self, msgs: list[Solid_Message]):
        """
        Quality of the fitted surfaces at all stations: deviation from PC2's strak (the design of the user),
        LE radius, LE tangent kink (G1) and relative LE curvature difference upper / lower (G2, not enforced
        between the sections - design §5.4). And the height of the parting line and the volume.
        """
        rows, z_chord = [], []
        g1_max, g1_at, g2_max, g2_at = 0.0, 0.0, 0.0, 0.0
        for panel in self.panels:
            for w, placement, designed in zip (panel.stations_w, panel.stations.placements, panel.stations.airfoils):
                airfoil = self._fitted_airfoil (panel, w, placement)

                # deviation from the design - the station airfoil or, if it is smoothed, PC2's strak there

                if any (kr.contains (placement.s) for kr in self.sections.smooth):
                    designed = self.airfoil_at_station (placement, smooth=False)
                dist_upper =  normal_distance (designed.upper_cpoints, airfoil.upper_cpoints)
                dist_lower = -normal_distance (designed.lower_cpoints, airfoil.lower_cpoints)

                angle      = airfoil.le_angle
                k_up, k_lo = airfoil.le_curvature
                rel        = abs (k_up - k_lo) / ((k_up + k_lo) / 2.0)
                if angle > g1_max:
                    g1_max, g1_at = angle, placement.s
                if rel > g2_max:
                    g2_max, g2_at = rel, placement.s

                rows.append ((placement.s,
                              dist_upper[np.argmax (np.abs (dist_upper))] * placement.chord,
                              dist_lower[np.argmax (np.abs (dist_lower))] * placement.chord,
                              placement.chord / max (k_up, k_lo)))

                # height of LE and TE without dihedral - only twist remains

                flat = placement._replace (gamma=0.0, y=placement.s, z=0.0, stretch=1.0)
                z_chord.extend (flat.to_3d (np.array ([[0.0, 0.0], [1.0, 0.0]]))[:, 2])

        self.quality   = Solid_Quality (*np.array (rows).T)
        self.parting_z = float (np.ptp (z_chord))

        dev, where = self.quality.dev_max, (self.quality.dev_max_at, self.quality.dev_max_at)
        if dev > STRAK_DEV_WARN:
            or_linear = " - or switch off 'Smooth strak'" if self.fit_max_dev < dev / 2 else ""     # caused by smooth strak
            msgs.append (Solid_Message (Status.WARNING, "STRAK_DEV", f"deviation {dev:.2f} mm",
                                        help=f"The solid deviates by more than {STRAK_DEV_WARN} mm from your design, as abrupt changes of the "
                                             f"airfoil and corners of the outline are rounded. Use longer transitions or more similar "
                                             f"airfoils{or_linear}.",
                                        span_range=where))
        else:
            msgs.append (Solid_Message (Status.OK, "STRAK_DEV", f"deviation {dev:.2f} mm", span_range=where))

        if g1_max > LE_G1_ANGLE_WARN:
            msgs.append (Solid_Message (Status.WARNING, "LE_G1", f"LE kink {g1_max:.2f}°",
                                        help="Upper and lower side have a kink at the LE. Check the airfoils around this position.",
                                        span_range=(g1_at, g1_at)))

        if g2_max > LE_CURV_REL_WARN:
            msgs.append (Solid_Message (Status.WARNING, "LE_G2", f"LE curvature jump {g2_max:.0%}",
                                        help="The LE curvature of upper and lower side differs between the sections. "
                                             "Use more similar airfoils or a longer transition.",
                                        span_range=(g2_at, g2_at)))

        self.le_g1_max = g1_max
        self.le_g2_max = g2_max
        self.volume    = mesh_volume (*self.mesh (N_VOLUME_U, N_VOLUME_V))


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


    def _thickness_at (self, s: float, v: float | None = None) -> float:
        """Max. thickness [mm] of the blended PC2 airfoil at span position s (span parameter v, if known) - without tip rule."""
        return self._blended (s, self.cn_at (s, v)).max_thickness * self.chord_at (s, v)


    def _outermost (self, condition: Callable[[float], bool]) -> float:
        """Outermost span position [mm] where condition (v) holds - scan in v from the tip, then bisect."""
        v_grid = np.linspace (1.0, 0.0, 201)
        i_in   = next ((i for i, v in enumerate (v_grid) if condition (float (v))), len (v_grid) - 1)
        if i_in == 0:
            return self.span                                            # holds at the tip
        a, b = float (v_grid[i_in]), float (v_grid[i_in - 1])           # condition at a, not at b
        for _ in range (24):                                            # < 1e-6 mm
            m = (a + b) / 2.0
            a, b = (m, b) if condition (m) else (a, m)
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


    def _blended (self, s: float, cn: float, smooth: bool = True) -> Airfoil_Solid:
        """Blended master airfoil at span position s - smooth strak (if used and smooth) or PC2's linear strak."""
        airfoils = self.sections.airfoils
        x        = self.sections.x
        i        = int (np.argmin (np.abs (x - s)))
        if abs (s - x[i]) < EPSILON:
            return airfoils[i]
        for kr in self.sections.smooth if smooth else ():
            if kr.contains (s):
                w = self._strak_weights (s, cn) + kr.correction (s)
                return Airfoil_Solid.weighted (airfoils, w, f"smooth_strak_{s:.1f}")

        i_left, t = self._strak_partners (s, cn)
        if t <= 0.0:
            return airfoils[i_left]
        return Airfoil_Solid.blend (airfoils[i_left], airfoils[i_left + 1], t)


    def _strak_partners (self, s: float, cn: float) -> tuple[int, float]:
        """PC2's linear strak at s - like Wing_3d._blend_partners: index of the inboard master and blend fraction t."""
        x = self.sections.x
        i_left = max (0, int (np.searchsorted (x, s + EPSILON, side="right")) - 1)
        if i_left == len (x) - 1 or abs (s - x[i_left]) < EPSILON:
            return i_left, 0.0
        if self.sections.airfoils[i_left].name == self.sections.airfoils[i_left + 1].name:
            return i_left, 0.0

        if self.sections.cn[i_left] == self.sections.cn[i_left + 1]:
            t = (s - x[i_left]) / (x[i_left + 1] - x[i_left])
        else:
            t = (cn - self.sections.cn[i_left]) / (self.sections.cn[i_left + 1] - self.sections.cn[i_left])
        return i_left, float (np.clip (t, 0.0, 1.0))


    def _strak_weights (self, s: float, cn: float | None = None) -> np.ndarray:
        """Weights of the master airfoils of PC2's linear strak at s (cn: relative chord at s, if known)."""
        i_left, t = self._strak_partners (s, self.cn_at (s) if cn is None else cn)
        w = np.zeros (len (self.sections.x))
        w[i_left] = 1.0 - t
        if t > 0.0:
            w[i_left + 1] = t
        return w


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
        Max distance [mm] of the fitted surface from the strak to be fitted at each station of panel -
        normal to the surface, in the station plane.
        """
        n_u = self.sections.degree_upper + 1
        dev = np.zeros (residual.shape[1])

        for res, data in ((residual[:n_u], panel.stations.data_upper), (residual[n_u:], panel.stations.data_lower)):
            for j, placement in enumerate (panel.stations.placements):
                ref    = placement.to_normalized (data[:, j])
                fitted = placement.to_normalized (data[:, j] + res[:, j])
                dev[j] = max (dev[j], np.abs (normal_distance (ref, fitted)).max () * placement.chord)
        return dev
