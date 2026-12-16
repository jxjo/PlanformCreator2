#!/usr/bin/env python
# -*- coding: utf-8 -*-
""" 

Wing build with VLM_Panels based on Planform_Mesh

    Switch to metric [m] coordinates and wing coordinates with y in span

                  | u
                  V
                  .---- y       -> right wing tip 
                  |
                  x

                  
    VLM_Wing                            - panel mesh, Qjj matrix for certain Mach
        |-- VLM_Panel                   - single panel  
        |-- VLM_Polar                   - velocity 
                |-- VLM_OpPoint         - angle of attack 
        !-- aerogrid                    - input data structure of PanelAero 
"""
from __future__                     import annotations  # for forward type references in annotations (WingSection, Planform_Mesh)

import csv
import numpy as np
from copy                           import deepcopy
from enum                           import StrEnum
from typing                         import Tuple, NamedTuple, TYPE_CHECKING
from time                           import perf_counter

from .VLM                           import calc_Qjj
from airfoileditor.base.math_util   import extremum
from airfoileditor.model.polar_set  import (Polar_Set, polarType, Polar, Polar_Definition,
                                            Polar_Interpolated, RE_GRID_T2, re_scale_round_to, re_grid_values, var,
                                            re_from_v, re_sqrt_from_load, load_from_re_sqrt, v_from_re,
                                            q_dyn_from_load, vtas_from_q_dyn)
from airfoileditor.model.airfoil    import GEO_BASIC

if TYPE_CHECKING:
    from .wing                      import Wing                                        # avoid circular import
    from .planform                  import WingSection


VLM_Polar_CacheEntry = tuple[Polar_Definition, 'VLM_Polar']

import logging
logger = logging.getLogger(__name__)
# logger.setLevel(logging.DEBUG)


#-------------------------------------------------------------------------------
# helper classes  and functions 
#-------------------------------------------------------------------------------

class StrEnum_Extended (StrEnum):
    """ enum extension to get a list of all enum values"""
    @classmethod
    def values (cls):
        return [c.value for c in cls]


class VLM_Var (StrEnum_Extended):
    """ polar variables """
    Y               = "y position"               
    CL              = "Cl"                                  # viscous loop - Cl > cl_max = 0.0      
    CL_VLM          = "Cl VLM"                              # viscous loop  
    CL_VLM_LINEAR   = "Cl linear"                           # linear 
    CL_MAX_AIRFOIL  = "Cl max airfoil"                      # cl max from airfoil polar
    CL_MIN_AIRFOIL  = "Cl min airfoil"                      # cl min from airfoil polar
    LIFT_SPAN       = "Lift per span [N]"                   # lift per unit span at stripe

    MAX_MASK        = "Cl VLM close MAX"                    # numpy mask where Cl_VLM reaches, exceeds CL_MAX              
    ERROR_MASK      = "VLM error"                           # numpy mask where VLM couldn't calculate Cp    

    ALPHA           = "alpha"                               # angle of attack of panel
    ALPHA_EFF       = "alpha effective (VLM)"               # effective angle of attack (based on VLM))
    ALPHA_IND       = "alpha induced"                       # induced angle from the selected method
    ALPHA0_AIRFOIL  = "alpha0 airfoil"                      # alpha0 from airfoil polar  

    CD              = "Cd"                                  # local drag coefficient 
    CD_IND          = "Cd induced"                          # local induced drag coefficient
    CD_AIRFOIL      = "Cd airfoil"                          # local airfoil drag coefficient
    CD_SPAN         = "Cd per span [1/m]"                   # drag coefficient contribution normalized per unit span
    CD_IND_SPAN     = "Cd induced per span [1/m]"           # induced drag coefficient contribution normalized per unit span
    CD_AIRFOIL_SPAN = "Cd airfoil per span [1/m]"           # airfoil drag coefficient contribution normalized per unit span    

    DRAG_IND_SPAN   = "Drag induced per span [N/m]"         # induced drag force distribution density along span
    DRAG_AIRFOIL_SPAN = "Drag airfoil per span [N/m]"       # airfoil drag force distribution density along span
    DRAG_SPAN       = "Drag per span [N/m]"                 # total drag force distribution density along span

    XTRT            = "xtr top"                             # transition point at top surface
    XTRB            = "xtr bottom"                          # transition point at bottom surface

    CM_AIRFOIL      = "Cm airfoil"                          # airfoil moment coefficient (isolated around local stripe quarter-chord)
    CM_VLM          = "Cm lift"                             # VLM moment coefficient contribution around cm_ref
    CM              = "Cm"                                  # total moment coefficient contribution (VLM + airfoil) around cm_ref
    MOMENT_SPAN     = "Moment per span [N]"                 # global moment contribution along span around cm_ref

    WING_ALPHA      = "Alpha"                               # angle of attack of wing
    WING_LIFT       = "Lift [N]"                            # total lift of wing
    WING_CL         = "CL"                                  # total lift coefficient of wing
    WING_DRAG       = "Drag [N]"                            # total drag of wing
    WING_DRAG_IND   = "Drag induced [N]"                    # total induced drag of wing
    WING_DRAG_AIRFOIL= "Drag airfoil [N]"                   # total airfoil drag of wing
    WING_CD         = "CD"                                  # total drag coefficient of wing
    WING_CD_IND     = "CD induced"                          # total induced drag coefficient of wing
    WING_CD_AIRFOIL = "CD airfoil"                          # total airfoil drag coefficient of wing
    WING_EFFICIENCY = "e aero"                              # aerodynamic efficiency factor
    WING_GLIDE      = "CL/CD"                               # total glide ratio of wing
    WING_GLIDE_AIRFOIL= "CL/CD airfoil"                     # total airfoil glide ratio of wing 
    WING_CM         = "CM"                                  # total moment coefficient of wing around cm_ref
    WING_CM_AIRFOIL = "CM airfoil"                          # airfoil moment coefficient of wing around cm_ref
    WING_CM_VLM     = "CM lift"                             # VLM moment coefficient of wing around cm_ref
    WING_MOMENT     = "Moment [N*m]"                        # total moment of wing around cm_ref
    WING_VTAS       = "v [m/s]"                             # velocity of wing (true airspeed, Q_inf)


class VLM_KPI (StrEnum_Extended):
    """ Key Performance Indicators for VLM wing polar analysis """
    CL_MAX          = "Max CL"
    CD_MIN          = "Min CD"
    CD_0            = "CD @ CL=0"
    LIFT_MAX        = "Max Lift"
    GLIDE_MAX       = "Max Glide"
    DRAG_MIN        = "Min Drag"
    RADIUS_MIN      = "Min Radius"


class Point_3D (NamedTuple):
    """ point having x,y,z coordinates"""

    x : float 
    y : float
    z : float 



RE_MIN        = min (RE_GRID_T2)                        # low-Re warning threshold for T1 and T2
RE_TOLERANCE  = 0.02                                    # reuse band during interactive chord changes

INVISCID_LIFT_SLOPE = 0.1097                            # The inviscid slope is 2*pi per radian, or 0.1097 per degree.

POLAR_T1_STEP = 0.25                                    # alpha step [deg] of generate_polar for a T1 polar
POLAR_T2_STEP = 0.4                                     # alpha step [deg] of generate_polar for a T2 polar - tweak independently for speed vs resolution
POLAR_ALPHA_MAX = 25.0                                  # upper alpha [deg] (exclusive) generate_polar scans up to
T2_GRID_ALPHA_STEP = 0.5                                # alpha step for coarse T1 helper polars used by T2


class _VLM_Lift_Solution (NamedTuple):
    """Completed dimensionless VLM solve."""

    results: dict
    linear_cl: np.ndarray
    cp: np.ndarray
    iterations: int


#-------------------------------------------------------------------------------
# Model   
#-------------------------------------------------------------------------------


class VLM_Panel:
    """
    Single panel as basis of VLM calculation 

    - defined by corner points
    - provides definition of vortex horseshoe 

    Just used as an intermediate object to build the 'aerogrid' datastructure
    from a wing planforms
    
    Initial geometric definition: 

                        
                 p3 o---------o p2
                    |         |
       u -->        |         |  
                    |         |
                 p0 o---------o p1
            y            
            |
            z.--- x    

    Horseshoe data
                      P3
                    +-o----------  
                    |         |
       u -->        | l  k  j |                 # 25%, 50%, 75% 
                    |         |
                    +-o----------  
            y         P1
            |
            z.--- x    
                     
    """ 

    def __init__ (self, p0 : Point_3D, p1 : Point_3D, p2 : Point_3D, p3 : Point_3D):
      
        self.p0 = np.array(p0)
        self.p1 = np.array(p1)
        self.p2 = np.array(p2)
        self.p3 = np.array(p3)

        # Intermediate values 

        #                   l_2
        #            p3 o---------o p2
        #               |         |
        #  u -->    b_1 | l  k  j | b_2
        #               |         |
        #            p0 o---------o p1
        #                   l_1

        l_1 = self.p1 - self.p0
        l_2 = self.p2 - self.p3
        b_1 = self.p3 - self.p0
        b_2 = self.p2 - self.p1
        l_m = (l_1 + l_2) / 2.0
        b_m = (b_1 + b_2) / 2.0

        # sanity - is panel distorted? 
        #          check if p3 is far behind x of p1 

        sheer = (self.p3[0] - self.p1[0]) / l_1[0]
        if sheer > 1.2:
            self.is_distorted = True 
            logger.warning (f"{self} sheer: {sheer:.1f} ")
        else: 
            self.is_distorted = False 

        # horseshoe data 

        self.l  = l_m [0]                                                   # length in x direction 
        self.b  = b_m [1]                                                   # width  in y direction 
        self.A  = np.linalg.norm(np.cross(l_m, b_m))                        # area
        self.N  = np.cross(l_1, b_1) / np.linalg.norm(np.cross(l_1, b_1))   # norm vector

        self.offset_l   = self.p0 + 0.25 * l_m + 0.5 * b_1
        self.offset_k   = self.p0 + 0.50 * l_m + 0.5 * b_1
        self.offset_j   = self.p0 + 0.75 * l_m + 0.5 * b_1

        self.offset_P1  = self.p0 + 0.25 * l_1 
        self.offset_P3  = self.p3 + 0.25 * l_2 


    def polygon_2D (self) -> tuple [list, list]:
        """ x,y polygon of self (for plotting)""" 

        x = np.array([self.p0[0], self.p1[0], self.p2[0], self.p3[0], self.p0[0]])        
        y = np.array([self.p0[1], self.p1[1], self.p2[1], self.p3[1], self.p0[1]])

        return x, y

    def __repr__(self) -> str:
        # overwrite to get a nice print string
        return f"<{type(self).__name__} at {self.p0[0]:.3f}, {self.p0[1]:.3f}>"


class VLM_Wing:

    """ 
    wing build with VLM_Panels based on Planform_Mesh

    """

    def __init__ (self, wing: Wing, *, apply_dihedral: bool = False):

        self._wing          = wing

        self._aerogrid      = None                  # input datastructure of VLM calculation 
        self._Qjj           = None                  # matrix of aerodynamic influence coefficients
        self._BJJ           = None
        self._Gamma         = None                  # circulation
        self._Q_ind         = None 
        self._A_ges         = None                  # total panel area in m²
        self._stripes_y     = None                  # stripe centers in the master planform
        self._stripes_width = None                  # stripe widths in the master planform
        self._stripes_width_y_3d = None             # global-y component of physical stripe widths
        self._stripes_chord = None                  # chord of stripes
        self._stripes_twist = None                  # geometric twist of stripes in degrees
        self._stripes_area  = None                  # area of stripes

        # geometry data from real Wing used for VLM calculation in [m]

        wing_span           = wing.planform.span * 2.0 / 1000.0
        mac, mac_le_y, npt  = wing.planform.calc_mac_np()

        self._wing_area_projected = None
        self._wing_span_3d  = wing_span
        self._mac           = mac / 1000.0
        self._mac_le_x      = mac_le_y / 1000.0
        self._np            = (npt[0] / 1000.0, npt[1] / 1000.0)

        # get mesh, create panels for the right wing side

        y_stations, x_stations, sections = wing.planform_mesh.create_mesh()

        self._stations_y    = y_stations / 1000.0   # span stations in the master planform [m]
        self._stations_x    = x_stations / 1000.0   # chordwise stations in the master planform [m]
        self._sections      = sections

        if apply_dihedral:
            panel_y_stations_3d, panel_z_stations_3d = self._span_to_yz_3d (self._stations_y)
        else:
            panel_y_stations_3d = self._stations_y
            panel_z_stations_3d = np.zeros_like (panel_y_stations_3d)

        panel_x_stations_3d = self._stations_x
        panels_by_stripe, distorted = self._generate_panels (
            panel_x_stations_3d, panel_y_stations_3d, panel_z_stations_3d)

        self._stations_y_3d = panel_y_stations_3d   # 3D span stations incl. dihedral [m]
        self._stations_z_3d = panel_z_stations_3d
        self._panels_by_stripe = panels_by_stripe   # panels indexed by span stripe, then chordwise
        self._has_distorted = distorted             # indicate distorted (bad) panels
        self._sections_y    = None                  # span positions of wing sections in the master planform
        self._sections_chord = None                 # chord of wing sections in m

        # A planform change can alter blends even when the sections are retained.

        self._polars: list[VLM_Polar_CacheEntry] = []    # list of (root polar def, VLM polar)

        wing_sections = wing.planform.wingSections
        wing_sections.do_strak (geometry_class=GEO_BASIC)


    def __repr__(self) -> str:
        # overwrite to get a nice print string
        return f"<{type(self).__name__}>"


    @property
    def wing_area_3d (self) -> float:
        """Total physical 3D surface area of the full wing [m²]."""
        return self.A_ges * 2.0


    @property
    def wing_area_projected (self) -> float:
        """Projected planform reference area of the full wing [m²]."""
        if self._wing_area_projected is None:
            self._wing_area_projected = float (
                np.sum (self.stripes_chord * self.stripes_width_y_3d) * 2.0)
        return self._wing_area_projected


    @property
    def wing_span_3d (self) -> float:
        """Full span measured along the physical 3D wing [m]."""
        return self._wing_span_3d


    @property
    def wing_span_projected (self) -> float:
        """Horizontal tip-to-tip span used for aerodynamic aspect ratio [m]."""
        return float (self.stripes_width_y_3d.sum () * 2.0)


    @property
    def wing_ar_projected (self) -> float:
        """Standard aspect ratio based on projected span and projected area."""
        return self.wing_span_projected**2 / self.wing_area_projected


    @property
    def wing_loading (self) -> float:
        """Wing loading in [N/m²]"""
        if self.wing_area_projected is None or self._wing.mass is None:
            return None
        g = 9.80665  # m/s²
        return self._wing.mass * g / self.wing_area_projected

    @property
    def cm_ref_x (self) -> float:
        """x-coordinate of the reference center of mass of the wing [m]"""

        # default to quarter point of the mean aerodynamic chord
        return self._mac_le_x + 0.25 * self._mac
    
    @property
    def mac (self) -> float:
        """Mean aerodynamic chord of the wing [m]"""
        return self._mac

    @property
    def mac_le_x (self) -> float:
        """x-coordinate of the leading edge of the mean aerodynamic chord [m]"""
        return self._mac_le_x

    @property
    def sections (self) -> list [WingSection]:
        """Wing sections of actual mesh"""
        return self._sections


    @property
    def sections_y (self) -> np.ndarray:
        """Span positions of wing sections in the master planform [m]."""

        if self._sections_y is None:
            y = [section.x / 1000 for section in self.sections]
            self._sections_y = np.array(y)
        return self._sections_y

    @property
    def sections_chord (self) -> np.ndarray:
        """ chord length of wing sections in m"""

        if self._sections_chord is None:
            c = [section.c / 1000 for section in self.sections]
            self._sections_chord = np.array(c)
        return self._sections_chord


    @property
    def stations_y (self) -> np.ndarray:
        """Span positions of mesh stations in the master planform [m]."""
        return self._stations_y


    @property
    def stations_x (self) -> np.ndarray:
        """Chordwise positions of mesh stations in the master planform [m]."""
        return self._stations_x


    def mesh_coordinates (self, twisted: bool = False) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
        """
        3D coordinates x, y, z of the mesh nodes [m] - shape (n span stations, n chord stations).

        Without twist these are the panel corners of the aerogrid. With twist the
        chord lines are rotated about their quarter chord point (like Xflr5) - for display only,
        as the VLM applies twist as an angle in the boundary condition.
        """
        return self.chord_points_3d (self._stations_y, self._stations_x, twisted=twisted)


    def chord_points_3d (self, span: np.ndarray, x: np.ndarray,
                         twisted: bool = False) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
        """
        3D coordinates x, y, z [m] of chordwise points of the master planform - like the mesh.

        Args:
            span: span positions in the master planform [m] - shape (n,)
            x:    chordwise positions [m] from leading to trailing edge - shape (n, m)
            twisted: rotate the chord lines about their quarter chord point
        """
        span = np.asarray (span, dtype=float)
        x    = np.array (x, dtype=float)

        # dihedral of the mesh - interpolated between the mesh stations
        stations_gamma = np.arctan2 (np.gradient (self._stations_z_3d), np.gradient (self._stations_y_3d))
        y_3d  = np.interp (span, self._stations_y, self._stations_y_3d)
        z_3d  = np.interp (span, self._stations_y, self._stations_z_3d)
        gamma = np.interp (span, self._stations_y, stations_gamma)

        y = np.repeat (y_3d[:, np.newaxis], x.shape[1], axis=1)
        z = np.repeat (z_3d[:, np.newaxis], x.shape[1], axis=1)

        if not twisted:
            return x, y, z

        theta  = np.radians ([self._wing.planform.wingSections.twist_at (s * 1000.0) for s in span])
        x_axis = x[:, 0] + 0.25 * (x[:, -1] - x[:, 0])

        # twist rotates about the local, tilted span axis
        dx = x - x_axis[:, np.newaxis]
        h  = -dx * np.sin (theta)[:, np.newaxis]                    # positive twist: leading edge up

        x = x_axis[:, np.newaxis] + dx * np.cos (theta)[:, np.newaxis]
        y = y - h * np.sin (gamma)[:, np.newaxis]
        z = z + h * np.cos (gamma)[:, np.newaxis]
        return x, y, z


    @property
    def stations_cn (self) -> np.ndarray:
        """ normed chord of spanwise mesh stations"""
        stations_le = self.stations_x[:, 0]
        stations_te = self.stations_x[:, -1]
        root_chord = stations_te[0] - stations_le[0]
        return (stations_te - stations_le) / root_chord


    @property
    def panels (self) -> list [VLM_Panel]:
        """Panels of the right half wing in stripe-major order."""
        return [panel for stripe in self.panels_by_stripe for panel in stripe]


    @property
    def panels_by_stripe (self) -> list[list[VLM_Panel]]:
        """Panels grouped by spanwise stripe, then chordwise position."""
        return self._panels_by_stripe


    @property 
    def has_distorted_panels (self) -> bool: 
        """ True if some panels are too much distorted for VLM"""
        return self._has_distorted
    
    @property
    def n_panels (self) -> int:
        """ number of panels"""
        return self.ny_panels * self.nx_panels

    @property
    def nx_panels (self) -> int:
        """ number of panels in x direction"""
        if not self.panels_by_stripe:
            return 0
        return len (self.panels_by_stripe[0])

    @property
    def ny_panels (self) -> int:
        """ number of panels in y span direction"""
        return len (self.panels_by_stripe)

    @property
    def aerogrid (self) -> dict:
        """ aerogrid datastructure as input for VLM calculation"""
        if self._aerogrid is None: 
            self._aerogrid = self._build_aeorogrid (self.panels_by_stripe)
        return self._aerogrid 

    @property
    def A_ges (self) -> float:
        """ total panel area of half wing in m²""" 
        if self._A_ges is None: 
            A : np.ndarray  = self.aerogrid['A']
            self._A_ges = A.sum() 
        return self._A_ges

    @property
    def panels_area (self) -> np.ndarray:
        """ panel area in m²""" 
        return self.aerogrid['A']

    @property
    def panels_normal (self) ->np.ndarray:
        """ panels normal verctor"""
        return self.aerogrid['N']


    @property
    def Qjj (self) -> np.ndarray:
        """ 
        Matrix of aerodynamic influence coefficients which is indepenend of velocity (only Mach)
            - as self.panels are only right hand side, symmetric left side will be added by VLM
        """

        if self._Qjj is None: 
            # Bjj matrix for induced drag is not needed 
            t0 = perf_counter()

            self._Qjj, _ = calc_Qjj (self.aerogrid, Ma=0.0, xz_symmetry = True)

            dt = perf_counter() - t0
            logger.debug (f"{self} Qjj calculation: {self._Qjj.shape[0]} x {self._Qjj.shape[1]} ({dt:.4f}s)")

        return self._Qjj 


    @property
    def stripes_y (self) -> np.ndarray:
        """Span positions of stripe centers in the master planform [m]."""

        if self._stripes_y is None:
            self._stripes_y = (self.stations_y[:-1] + self.stations_y[1:]) / 2.0
        return self._stripes_y


    @property
    def stripes_width (self) -> np.ndarray:
        """Spanwise stripe widths in the master planform [m]."""

        if self._stripes_width is None:
            self._stripes_width = np.diff (self.stations_y)
        return self._stripes_width


    @property
    def stripes_width_y_3d (self) -> np.ndarray:
        """Global-y component of each physical panel stripe width [m]."""

        if self._stripes_width_y_3d is None:
            if self.panels_by_stripe:
                y_edges = np.array ([stripe[0].p0[1] for stripe in self.panels_by_stripe] +
                                    [self.panels_by_stripe[-1][0].p3[1]])
                self._stripes_width_y_3d = np.diff (y_edges)
            else:
                self._stripes_width_y_3d = np.array ([], dtype=float)
        return self._stripes_width_y_3d


    @property
    def stripes_chord (self) -> np.ndarray:
        """ chord of the spanwise stripes, summed over all panels in each stripe"""

        if self._stripes_chord is None:
            self._stripes_chord = np.array ([sum (panel.l for panel in stripe)
                                             for stripe in self.panels_by_stripe])
        return self._stripes_chord


    @property
    def stripes_twist (self) -> np.ndarray:
        """Geometric twist of the panel stripes in degrees, interpolated from wing sections."""
        if self._stripes_twist is None:
            wing_sections = self._wing.planform.wingSections
            self._stripes_twist = np.array ([
                wing_sections.twist_at (y * 1000.0) for y in self.stripes_y])
        return self._stripes_twist


    @property
    def stripes_area (self) -> np.ndarray:
        """ area of the spanwise stripes, summed over all panels in each stripe"""

        if self._stripes_area is None:
            self._stripes_area = np.array ([sum (panel.A for panel in stripe)
                                            for stripe in self.panels_by_stripe])
        return self._stripes_area


    def _root_chord_m (self) -> float:
        """ root wing section chord in meters """
        return self.sections[0].c / 1000


    def polar_T1_at (self, vtas: float, polar_def_template: Polar_Definition,
                     round_to: int | None = 1000) -> 'VLM_Polar':
        """
        Returns the VLM_Polar for a T1 analysis at the given true airspeed vtas [m/s] -
        the Re implied by vtas and the root chord is derived and combined with
        polar_def_template's other settings (ncrit, ma, driver, xtrip).
        """
        root_polar_def = polar_def_template.as_copy ()
        root_polar_def.set_type (polarType.T1)
        root_polar_def.set_re (re_from_v (vtas, self._root_chord_m (), round_to=round_to))
        return self._polar_for (root_polar_def)


    def polar_T2_at (self, wing_load: float, polar_def_template: Polar_Definition,
                     round_to: int | None = 1000) -> 'VLM_Polar':
        """
        Returns the VLM_Polar for a T2 analysis at the given wing load [kg/m²] -
        the Re*sqrt(cl) implied by wing_load and the root chord is derived and combined
        with polar_def_template's other settings (ncrit, ma, driver, xtrip).
        """
        root_polar_def = polar_def_template.as_copy ()
        root_polar_def.set_type (polarType.T2)
        root_polar_def.set_re (re_sqrt_from_load (wing_load, self._root_chord_m (), round_to=round_to))
        return self._polar_for (root_polar_def)


    def polar_at (self, root_polar_def: Polar_Definition) -> 'VLM_Polar':
        """
        Returns the VLM_Polar for root_polar_def, taken as-is (re already set by the
        caller - no vtas/wing_load round-trip). See polar_T1_at / polar_T2_at for the
        physically meaningful entry points (vtas / wing_load in).
        """

        if not isinstance (root_polar_def, Polar_Definition):
            return None

        return self._polar_for (root_polar_def)


    def existing_polar_at (self, root_polar_def: Polar_Definition) -> 'VLM_Polar | None':
        """Return an existing matching polar without creating or loading anything."""
        if not isinstance (root_polar_def, Polar_Definition):
            return None

        for polar_def, vlm_polar in self._polars:
            if polar_def.is_equal_to (root_polar_def):
                return vlm_polar
        return None


    def _polar_for (self, root_polar_def: Polar_Definition) -> 'VLM_Polar':
        """ shared cache lookup + construction, used by polar_T1_at / polar_T2_at """

        vlm_polar = self.existing_polar_at (root_polar_def)
        if vlm_polar is not None:
            return vlm_polar

        # ensure all wingSections have a polar with the current re

        self._wing.planform.wingSections.refresh_polar_sets (reset=False)
    
        # create new polar for this root polar definition

        polar_def_copy = deepcopy (root_polar_def)               # polar_def in cache must be inmutable 
        vlm_polar = VLM_Polar (self, polar_def_copy)             # calculate new Polar and opPoints 
        self._polars.append ((polar_def_copy, vlm_polar)) 
            
        return vlm_polar 


    def handle_airfoil_change (self):
        """ handle changes in the airfoil - reset all cached polars """

        # collect existung root polar definition in vlm_polars
        root_polar_defs = [root_polar_def for root_polar_def, _ in self._polars]

        self._polars.clear()

        # rebuild new vlm_polars for all existing root polar definitions
        for root_polar_def in root_polar_defs:
            vlm_polar = VLM_Polar (self, root_polar_def)            
            self._polars.append ((root_polar_def, vlm_polar)) 


    @property
    def is_reference_wing (self) -> bool:
        return self._wing.is_reference_wing

    # ----- private --------------------------------------------------
      

    def _span_to_yz_3d (self, span_positions: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
        """Map master-planform span positions to physical 3D y and z coordinates [m].

        Each defining section sets the absolute dihedral angle outward to the next
        defining section. Coordinates accumulate from the root to keep the wing continuous.
        """

        sections = [section for section in self._wing.planform.wingSections
                    if section.defines_dihedral or section.is_tip]
        
        breaks   = np.array ([section.x / 1000.0 for section in sections])
        angles   = np.radians ([section.dihedral for section in sections[:-1]])
        lengths  = np.diff (breaks)
        y_breaks = np.concatenate (([0.0], np.cumsum (lengths * np.cos (angles))))
        z_breaks = np.concatenate (([0.0], np.cumsum (lengths * np.sin (angles))))

        positions = np.asarray (span_positions, dtype=float)
        if np.any (~np.isfinite (positions)) or np.any (positions < breaks[0]) or np.any (positions > breaks[-1]):
            raise ValueError ("Span positions must be finite and within the wing")
        
        return np.interp (positions, breaks, y_breaks), np.interp (positions, breaks, z_breaks)


    @staticmethod
    def _generate_panels (x_stations_3d: np.ndarray, y_stations_3d: np.ndarray,
                          z_stations_3d: np.ndarray) -> tuple[list[list[VLM_Panel]], bool]:
        """ 
        Generate and return all panels of right half wing based on y and x station arrays of the mesh.

        The supplied station arrays define 3D panel coordinates in [m]. Planform
        transformations are handled by the caller.
        
        Returns:
            panels 
            has_distorted_panels    - indicate bad panels 
        """

        # Change to wing coordinates in [m]
        #
        #           | u
        #           V
        #       
        #           .---- y       -> right wing tip 
        #           |
        #           x

        has_distorted_panels = False                                    # are there distorted panels  

        t0 = perf_counter()

        panels_by_stripe = []
        nx_stations = x_stations_3d.shape[1]

        for iy in range (len(y_stations_3d) - 1):

            # get y values of one panel stripe 

            y1_3d = y_stations_3d[iy]
            y2_3d = y_stations_3d[iy + 1]
            z1_3d = z_stations_3d[iy]
            z2_3d = z_stations_3d[iy + 1]

            x1_stations_3d = x_stations_3d[iy]
            x2_stations_3d = x_stations_3d[iy + 1]
            stripe_panels = []

            # create n-1 panels of the stripe starting at le towards 

            for ip in range (nx_stations - 1):

                p0 = Point_3D (x1_stations_3d[ip],     y1_3d, z1_3d)
                p1 = Point_3D (x1_stations_3d[ip + 1], y1_3d, z1_3d)
                p2 = Point_3D (x2_stations_3d[ip + 1], y2_3d, z2_3d)
                p3 = Point_3D (x2_stations_3d[ip],     y2_3d, z2_3d)
                panel = VLM_Panel (p0, p1, p2, p3) 

                stripe_panels.append (panel)

                if panel.is_distorted:
                    has_distorted_panels = True 

            panels_by_stripe.append (stripe_panels)

        dt = perf_counter() - t0
        n_panels = sum (len (stripe) for stripe in panels_by_stripe)
        logger.debug (f"{n_panels} panels created in {dt:.4f}s")

        return panels_by_stripe, has_distorted_panels 
        

    def _build_aeorogrid (self, panels_by_stripe : list[list[VLM_Panel]]) -> dict: 
        """ build the aeorgrid datastructure out of panel data """

        n = sum (len (stripe) for stripe in panels_by_stripe)

        l, b, A   = np.zeros (n), np.zeros (n), np.zeros (n)
        N         = np.zeros ((n,3)) 
        offset_l  = np.zeros ((n,3)) 
        offset_k  = np.zeros ((n,3)) 
        offset_j  = np.zeros ((n,3)) 
        offset_P1 = np.zeros ((n,3))
        offset_P3 = np.zeros ((n,3)) 

        i = 0
        for stripe in panels_by_stripe:
            for panel in stripe:
                
                l [i] = panel.l
                b [i] = panel.b
                A [i] = panel.A
                N [i] = panel.N
                offset_l [i]  = panel.offset_l                
                offset_k [i]  = panel.offset_k                
                offset_j [i]  = panel.offset_j                
                offset_P1 [i] = panel.offset_P1                
                offset_P3 [i] = panel.offset_P3
                i += 1

        aerogrid = { 
            'l': l,
            'b': b,
            'A': A,
            'N': N,
            'offset_l':  offset_l,
            'offset_k':  offset_k,
            'offset_j':  offset_j,
            'offset_P1': offset_P1,
            'offset_P3': offset_P3,
            'n': n,
            }
        
        # logger.debug (f"{self} build aerogrid")

        return aerogrid 



# Airfoil polar interpolated between two existing polars (e.g. two spanwise
# sections by chord) now lives in airfoileditor as Polar_Interpolated, so it
# can be reused for interpolating between two Reynolds-bracketing T1 polars
# of the same airfoil (T2 kernel).


# ----------------------------------------------------------


class VLM_Polar_Comparison:
    """Aligned samples from a current polar and its interpolated reference."""

    RELATIVE_DEVIATION_MIN = {
        VLM_Var.WING_CD: 1e-8,
        VLM_Var.WING_CD_IND: 1e-8,
        VLM_Var.WING_CD_AIRFOIL: 1e-8,
        VLM_Var.WING_DRAG: 1e-6,
        VLM_Var.WING_DRAG_IND: 1e-6,
        VLM_Var.WING_DRAG_AIRFOIL: 1e-6,
        VLM_Var.WING_GLIDE: 0.05,
        VLM_Var.WING_GLIDE_AIRFOIL: 0.05,
    }

    def __init__ (self, current_polar: VLM_Polar, ref_polar: VLM_Polar | None):

        self._current_polar = current_polar
        self._ref_polar     = ref_polar


    def deviation (self, base_var: VLM_Var, value_var: VLM_Var) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
        """Return base, current, and interpolated reference samples in alpha order."""

        current_alpha   = self._current_polar._of_var (VLM_Var.WING_ALPHA)
        current_base    = self._current_polar._of_var (base_var)
        current_values  = self._current_polar._of_var (value_var)

        n_current = min (len (current_alpha), len (current_base), len (current_values))
        current_alpha   = current_alpha[:n_current]
        current_base    = current_base[:n_current]
        current_values  = current_values[:n_current]

        order = np.argsort (current_alpha, kind="stable")
        current_alpha   = current_alpha[order]
        current_base    = current_base[order]
        current_values  = current_values[order]

        if n_current == 0:
            return current_base, current_values, np.full (n_current, np.nan)

        if self._ref_polar is None:
            reference_values = np.full (n_current, np.nan)
        else:
            ref_alpha   = self._ref_polar._of_var (VLM_Var.WING_ALPHA)
            ref_base    = self._ref_polar._of_var (base_var)
            ref_values  = self._ref_polar._of_var (value_var)
            reference_values = self._interpolate_reference (ref_alpha, ref_base, ref_values, current_base)

        reference_values[~np.isfinite (current_values)] = np.nan

        return current_base, current_values, reference_values


    @classmethod
    def is_relative_deviation (cls, value_var: VLM_Var) -> bool:
        """Return whether deviation values for the variable are percentages."""

        return value_var in cls.RELATIVE_DEVIATION_MIN


    @staticmethod
    def _interpolate_reference (alpha: np.ndarray, base: np.ndarray, values: np.ndarray,
                                base_values: np.ndarray) -> np.ndarray:
        """Interpolate finite reference samples, rejecting out-of-range or ambiguous values."""

        n_samples = min (len (alpha), len (base), len (values))

        # trim arrays to the same length
        alpha  = np.asarray (alpha[:n_samples], dtype=float)
        base   = np.asarray (base[:n_samples], dtype=float)
        values = np.asarray (values[:n_samples], dtype=float)

        # keep only finite samples for interpolation
        valid  = np.isfinite (alpha) & np.isfinite (base) & np.isfinite (values)
        order  = np.argsort (alpha[valid], kind="stable")

        base   = base[valid][order]
        values = values[valid][order]

        base_values  = np.asarray (base_values, dtype=float)
        interpolated = np.full (base_values.shape, np.nan)

        # interpolate each base value using the reference samples
        for index, base_value in np.ndenumerate (base_values):
            if not np.isfinite (base_value):
                continue

            candidates = list (values[base == base_value])
            for i in range (len (base) - 1):
                base_start, base_end = base[i], base[i + 1]
                if base_start == base_end == base_value:
                    candidates.extend ((values[i], values[i + 1]))
                elif min (base_start, base_end) <= base_value <= max (base_start, base_end):
                    fraction = (base_value - base_start) / (base_end - base_start)
                    candidates.append (values[i] + fraction * (values[i + 1] - values[i]))

            if candidates and np.allclose (candidates, candidates[0], rtol=1e-9, atol=1e-12):
                interpolated[index] = candidates[0]

        return interpolated


class VLM_Polar:

    """ 
    VLM solution for certain velocity 
    """

    def __init__ (self, wing: VLM_Wing, root_polar_def: Polar_Definition):

        self.vlm_wing        = wing                     # my parent wing

        # sanity - only T1 and T2 polars allowed for VLM calculation
        if not isinstance (root_polar_def, Polar_Definition) or \
                root_polar_def.type not in (polarType.T1, polarType.T2):
            raise ValueError ("root polar definition must be a T1 or T2 polar definition")

        self._root_polar_def = root_polar_def           # polar definition of root airfoil (wingSection 0) 

        self._vtas                      = None          # true air speed (derived from root polar def)
        self._t2_wing_load              = None          # fixed wing load [kg/m²] implied by root polar def (T2 only)
        self._opPoints_dict             = {}            # dict of operating points
        self._error_reason              = []            # list of error messages eg polar couldn't be loaded 
        self._is_polar_generated        = False         # polar is completly generated and ready for use

        self._use_viscous_loop          = True         # viscous loop for opPoint alpha and cl calculation
        self._use_normal_polar_alpha0   = False         # comparison mode for XFLR5-style alpha0

        self._airfoil_polar_sections            = None          # polar of airfoil per section
        self._airfoil_polar_sections_normal     = None          # normal polar of airfoil per section
        self._airfoil_polar_stripes             = None
        self._airfoil_polar_stripes_normal      = None

        self._alpha0_stripes            = None          # alpha0 per stripe from interpolated stripe polar
        self._cl_min_stripes            = None          # cl min per stripe from interpolated stripe polar
        self._cl_max_stripes            = None          # cl max per stripe from interpolated stripe polar

        logger.debug (f"{self} created (viscous_loop:{self._use_viscous_loop})")


    def __repr__(self) -> str:
        # overwrite to get a nice print string
        vtas_str = f"{self.vtas:.1f}m/s" if self.is_T1 else "T2"
        return f"<{type(self).__name__} {vtas_str} >"


    @property
    def vtas (self) -> float:
        """ true air speed of self - None for T2 (no fixed Re, see VLM_OpPoint.vtas)"""

        if isinstance (self._root_polar_def, Polar_Definition) and self._vtas is None and self.is_T1:

            # calc v from airfoil polar and chord of root section
            root_chord = self.vlm_wing.sections_chord[0]
            root_re    = self._root_polar_def.re
            self._vtas = v_from_re (root_re, root_chord, round_dec=2) 

        return self._vtas


    @property
    def is_T2 (self) -> bool:
        """ True if self is based on a T2 (Re*sqrt(cl)) root polar definition"""
        return self._root_polar_def.type == polarType.T2 if self._root_polar_def else False


    @property
    def is_T1 (self) -> bool:
        """ True if self is based on a T1 (fixed Re) root polar definition"""
        return not self.is_T2


    @property
    def t2_wing_load (self) -> float | None:
        """
        Fixed wing load [kg/m²] implied by this T2 root polar definition - None for T1.

        This is the per-polar level-flight constant (Re*sqrt(cl) backward-derived to a
        wing load via the root chord), distinct from and not to be confused with
        VLM_Wing.wing_loading (the unrelated user-entered value for the T1 level-flight marker).
        """
        if not self.is_T2:
            return None

        if self._t2_wing_load is None:
            self._t2_wing_load = load_from_re_sqrt (self._root_polar_def.re, self.vlm_wing._root_chord_m ())

        return self._t2_wing_load


    @property
    def name (self) -> str:
        """ name of polar like T1-22.3 (vtas) or T2-12.3 (wing_load), '_linear' if viscous loop is off"""
        if self.use_viscous_loop:
            v = ""
        else: 
            v = "_linear"

        if self.is_T2:
            return f"T2-{self.t2_wing_load*10.0:.1f}{v}"                        # g/dm²
        else:
            return f"T1-{self.vtas:.1f}{v}"


    @property
    def opPoints (self) -> list ['VLM_OpPoint']:
        """ sorted list of existing opPoints of self"""
        return [op_point for _, op_point in sorted(self._opPoints_dict.items())]

    @property
    def airfoil_polar_sections (self) -> list ['VLM_Section_Polar']:
        """Forced-transition VLM polar provider of airfoil per section."""
        if self._airfoil_polar_sections is None:
            self._airfoil_polar_sections = self._get_airfoil_polar_sections (is_vlm=True)
        return self._airfoil_polar_sections

    @property
    def airfoil_polar_sections_normal (self) -> list ['VLM_Section_Polar']:
        """Normal, non-forced-transition polar provider of airfoil per section."""
        if self._airfoil_polar_sections_normal is None:
            self._airfoil_polar_sections_normal = self._get_airfoil_polar_sections (is_vlm=False)
        return self._airfoil_polar_sections_normal

    @property
    def airfoil_polar_stripes (self) -> list [Polar_Interpolated]:
        """VLM airfoil polars interpolated to the panel stripes."""
        if not self._airfoil_polar_stripes:
            self._airfoil_polar_stripes = self._build_airfoil_polar_stripes (is_vlm=True)
        return self._airfoil_polar_stripes

    @property
    def airfoil_polar_stripes_normal (self) -> list [Polar_Interpolated]:
        """Normal airfoil polars interpolated to the panel stripes."""
        if not self._airfoil_polar_stripes_normal:
            self._airfoil_polar_stripes_normal = self._build_airfoil_polar_stripes (is_vlm=False)
        return self._airfoil_polar_stripes_normal

    @property
    def error_reason (self) -> list[str]:
        """List of reasons why self is not ready / section polars couldn't be loaded."""
        return self._error_reason


    @property
    def is_ready (self) -> bool:
        """True if airfoil section polars are completely loaded for opPoint calculation."""

        if not self.airfoil_polar_sections or not self.airfoil_polar_sections_normal:
            return False

        nsections = len(self.vlm_wing.sections)
        if  len(self.airfoil_polar_sections) != nsections:
            return False
        if  len(self.airfoil_polar_sections_normal) != nsections:
            return False

        return True

    @property
    def is_neuralfoil (self) -> bool:  
        """ True if airfoil polars are from NeuralFoil (not Xfoil)""" 
        return self._root_polar_def.is_neuralfoil if self._root_polar_def else False


    @property 
    def use_viscous_loop (self) -> bool:
        """ use viscous loop - non-linear aero calculation"""
        return self._use_viscous_loop

    def _build_airfoil_polar_stripes (self, is_vlm: bool,
                                      wing_cl: float | None = None) -> list[Polar_Interpolated]:
        """
        Build one interpolated airfoil polar for each panel stripe.

        wing_cl, if given, derives one T2 Reynolds number per wing section from the
        common freestream condition. T2 Re must not depend on each stripe's local cl.
        None (the default) uses each section's nominal Re/Re*sqrt(CL) as a placeholder -
        a reasonable first guess before any cl is known, or exact for T1 either way.
        """
        section_polars = self.airfoil_polar_sections if is_vlm else self.airfoil_polar_sections_normal
        if not section_polars or len (section_polars) != len (self.vlm_wing.sections):
            return []

        sections = self.vlm_wing.sections
        sections_y = self.vlm_wing.sections_y
        stripes_y = self.vlm_wing.stripes_y
        stripes_chord = self.vlm_wing.stripes_chord
        section_chords = np.array ([section.c / 1000 for section in sections])

        if wing_cl is None:
            section_polars_resolved = [
                section_polar.polar_at (section_polar.nominal_re)
                for section_polar in section_polars]
        else:
            section_polars_resolved = [
                section_polar.polar_at_wing_cl (wing_cl)
                for section_polar in section_polars]

        interpolated = []
        i_left, i_right = 0, 1
        for y, chord in zip (stripes_y, stripes_chord):
            while i_right < len (sections_y) - 1 and y > sections_y[i_right]:
                i_left += 1
                i_right += 1

            interpolated.append (Polar_Interpolated (
                section_polars_resolved[i_left], section_polars_resolved[i_right],
                section_chords[i_left], section_chords[i_right], chord))

        return interpolated


    def opPoint_at (self, alpha: float) -> 'VLM_OpPoint':
        """ returns opPoint at alpha - or None if airfoil polars are not ready"""

        if self.is_ready:
            a = round (float(alpha), 2)                 # ensure clean key for dict
            try:
                opPoint = self._opPoints_dict[a]        # already exisiting
            except KeyError:

                opPoint = VLM_OpPoint (self, a)         # calculate new opPOint 

                if not opPoint.cl_max_reached:          # add to polar only if valid
                    self._opPoints_dict[a] = opPoint 
            return opPoint 
        else: 
            return None 

    def opPoint_at_alpha_max (self) -> 'VLM_OpPoint':
        """ returns opPoint at alpha max - or None if airfoil polars are not ready"""

        if self.is_ready:
            return self._find_alpha_max ()
        else: 
            # e.g. airfoil polars not loaded up to now
            return None
        

    @property
    def q_dyn (self) -> float | None:
        """Dynamic pressure [N/m²] - fixed per polar for T1; None for T2 (varies per opPoint,
        see VLM_OpPoint.q_dyn)."""
        if self.is_T2:
            return None
        return 1.225 / 2.0 * self.vtas ** 2

    @property
    def t1_cl_level_flight (self) -> float | None:
        """Lift coefficient required for steady level flight L=W condition - T1 only
        (a T2 opPoint already satisfies L=W by construction, see VLM_OpPoint.q_dyn)."""
        if self.is_T2 or self.vlm_wing.wing_loading is None or not self.q_dyn:
            return None
        return self.vlm_wing.wing_loading / self.q_dyn

    def flight_point_vars (self, xyVars: Tuple[VLM_Var, VLM_Var]) -> Tuple[float | None, float | None]:
        """Return polar values for the current T1 level-flight or T2 flight-speed point."""
        if self.is_T2:
            return self._flight_point_vars (
                VLM_Var.WING_VTAS, self.vlm_wing._wing.flight_speed, xyVars)
        return self._flight_point_vars (
            VLM_Var.WING_CL, self.t1_cl_level_flight, xyVars)


    def _flight_point_vars (self, base_var: VLM_Var, target: float | None,
                            xyVars: Tuple[VLM_Var, VLM_Var]) -> Tuple[float | None, float | None]:
        """Interpolate requested polar variables at a target base variable."""
        if target is None or not np.isfinite (target):
            return None, None

        base = self._of_var (base_var)
        x_values, y_values = self.of_vars (xyVars)
        valid = np.isfinite (base) & np.isfinite (x_values) & np.isfinite (y_values)
        if not np.any (valid):
            return None, None

        base = base[valid]
        x_values = x_values[valid]
        y_values = y_values[valid]

        order = np.argsort (base)
        base = base[order]
        x_values = x_values[order]
        y_values = y_values[order]
        base_unique, unique_indices = np.unique (base, return_index=True)
        if len (base_unique) < 2:
            return None, None
        x_values = x_values[unique_indices]
        y_values = y_values[unique_indices]

        if target < base_unique[0] or target > base_unique[-1]:
            return None, None

        x_point = float (np.interp (target, base_unique, x_values))
        y_point = float (np.interp (target, base_unique, y_values))

        return x_point, y_point


    @property
    def seed_alpha0_stripes (self) -> np.ndarray:
        """
        Alpha-zero values from the stripe polars at nominal Re.
            - T1: exact and stable for every opPoint (Re is fixed by geometry alone)
            - T2: a first-guess seed only, used solely to start _viscous_loop's first
              pass before any cl is known - the converged, per-opPoint value is in
              aero_results[ALPHA0_AIRFOIL] from then on (see _airfoil_response_at_stripes)
        """

        if self._alpha0_stripes is None:
            stripe_polars = (self.airfoil_polar_stripes_normal
                             if self._use_normal_polar_alpha0
                             else self.airfoil_polar_stripes)
            self._alpha0_stripes = np.array ([polar.alpha0 for polar in stripe_polars])

        return self._alpha0_stripes


    @property
    def seed_cl_max_stripes (self) -> np.ndarray:
        """
        Maximum lift coefficients of the stripes at nominal Re - the lower one of the VLM
        and the normal stripe polar. Drag and moment are taken from the normal polar, so
        they must be available up to this limit.
            - T1: exact and stable for every opPoint (Re is fixed by geometry alone)
            - T2: a first-guess seed only, used solely to start _viscous_loop's first
              pass before any cl is known - the converged, per-opPoint value is in
              aero_results[CL_MAX_AIRFOIL] from then on (see _airfoil_response_at_stripes)
        """

        if self._cl_max_stripes is None:
            self._cl_max_stripes = np.minimum (
                [polar.cl_max for polar in self.airfoil_polar_stripes],
                [polar.cl_max for polar in self.airfoil_polar_stripes_normal])

        return self._cl_max_stripes

    @property
    def seed_cl_min_stripes (self) -> np.ndarray:
        """
        Minimum lift coefficients of the stripes at nominal Re - the higher one of the
        VLM and the normal stripe polar.
            - T1: exact and stable for every opPoint (Re is fixed by geometry alone)
            - T2: a first-guess seed only, used solely to start _viscous_loop's first
              pass before any cl is known - the converged, per-opPoint value is in
              aero_results[CL_MIN_AIRFOIL] from then on (see _airfoil_response_at_stripes).
              Also floored to VAL_RANGE_CL_T2[0] - below that, a sustained T2 level-flight
              speed can no longer be resolved (q_dyn/vtas would require cl -> 0), so this
              is not just the airfoil's own (much lower) negative-stall limit.
        """

        if self._cl_min_stripes is None:
            self._cl_min_stripes = np.maximum (
                [polar.cl_min for polar in self.airfoil_polar_stripes],
                [polar.cl_min for polar in self.airfoil_polar_stripes_normal])

            if self.is_T2:
                self._cl_min_stripes = np.maximum (
                    self._cl_min_stripes, Polar_Definition.VAL_RANGE_CL_T2[0])

        return self._cl_min_stripes


    def cd_at_stripes (self, stripes_cl: np.ndarray,
                      stripe_polars: list[Polar_Interpolated] | None = None) -> np.ndarray:
        """Return drag from stripe polars, indexing coefficients by local stripe cl.
        stripe_polars, if given, is reused instead of rebuilt - see VLM_OpPoint.aero_results,
        which builds it once and shares it with cm_at_stripes/xtr_at_stripes."""
        if stripe_polars is None:
            stripe_polars = self._build_airfoil_polar_stripes (is_vlm=False)
        return np.array ([polar.cd_at_cl (cl) for polar, cl in zip (stripe_polars, stripes_cl)],
                         dtype=float)                       # None -> nan


    def cm_at_stripes (self, stripes_cl: np.ndarray,
                      stripe_polars: list[Polar_Interpolated] | None = None) -> np.ndarray:
        """Return moment coefficients from the stripe polars at each local stripe cl.
        stripe_polars, if given, is reused instead of rebuilt - see cd_at_stripes."""
        if stripe_polars is None:
            stripe_polars = self._build_airfoil_polar_stripes (is_vlm=False)
        return np.array ([polar.cm_at_cl (cl) for polar, cl in zip (stripe_polars, stripes_cl)],
                         dtype=float)                       # None -> nan


    def xtr_at_stripes (self, stripes_cl: np.ndarray,
                       stripe_polars: list[Polar_Interpolated] | None = None) -> tuple[np.ndarray, np.ndarray]:
        """Return transition points from the stripe polars at each local stripe cl.
        stripe_polars, if given, is reused instead of rebuilt - see cd_at_stripes."""
        if stripe_polars is None:
            stripe_polars = self._build_airfoil_polar_stripes (is_vlm=False)
        xtr = np.array ([polar.xtr_at_cl (cl) for polar, cl in zip (stripe_polars, stripes_cl)],
                        dtype=float).reshape (-1, 2)        # (n, 2) - None -> nan
        return xtr[:, 0], xtr[:, 1]


    def kpi_in (self, kpi : VLM_KPI, xyvars : tuple [VLM_Var, VLM_Var]) -> tuple[VLM_Var | None, float | None, float | None, float | None]:
        """Return the value of the specified KPI for the given xyvars tuple."""

        if not kpi in VLM_KPI or not self._is_polar_generated:
            return None, None, None, None

        kpi_val, kpi_var = None, None

        alpha = self._of_var (VLM_Var.WING_ALPHA)
        if kpi == VLM_KPI.LIFT_MAX:
            kpi_var = VLM_Var.WING_LIFT
            lift    = self._of_var (kpi_var)
            alpha_val, kpi_val = extremum (alpha, lift, mode="max")

        elif kpi == VLM_KPI.GLIDE_MAX:
            kpi_var = VLM_Var.WING_GLIDE
            glide   = self._of_var (kpi_var)
            alpha_val, kpi_val = extremum (alpha, glide, mode="max")

        elif kpi == VLM_KPI.DRAG_MIN:
            kpi_var = VLM_Var.WING_DRAG
            drag    = self._of_var (kpi_var)
            alpha_val, kpi_val = extremum (alpha, drag, mode="min")

        elif kpi == VLM_KPI.CL_MAX:
            kpi_var = VLM_Var.WING_CL
            cl      = self._of_var (kpi_var)
            alpha_val, kpi_val = extremum (alpha, cl, mode="max")

        elif kpi == VLM_KPI.CD_MIN:
            kpi_var = VLM_Var.WING_CD
            cd      = self._of_var (kpi_var)
            alpha_val, kpi_val = extremum (alpha, cd, mode="min")

        elif kpi == VLM_KPI.CD_0 and self.is_T1:
            kpi_var = VLM_Var.WING_CD
            cd      = self._of_var (kpi_var)
            cl      = self._of_var (VLM_Var.WING_CL)
            cd0     = np.interp (0.0, cl, cd, left=np.nan, right=np.nan)
            kpi_val = float (cd0) if np.isfinite (cd0) else None 
            alpha0  = np.interp (0.0, cl, alpha, left=np.nan, right=np.nan)
            alpha_val = float (alpha0) if np.isfinite (alpha0) else None

        elif kpi == VLM_KPI.RADIUS_MIN:
            cl_level = self.t1_cl_level_flight
            if cl_level is not None:
                kpi_var = VLM_Var.WING_CL
                cl      = self._of_var (kpi_var)
                alpha_val, cl_max = extremum (alpha, cl, mode="max")
                if not cl_max is None:
                    radius  = self.vtas ** 2 / (9.81 * np.sqrt ((cl_max/cl_level)**2 - 1))     # v² / g*sqrt((cl_max/cl_level)² - 1)
                    kpi_val = radius

        if kpi_val is None:
            logger.debug (f"KPI {kpi} could not be determined for {self}")
            return None, None, None, None

        # get x,y values of extremum in the context of the requested xyvars
        xvar, yvar = xyvars

        x,y = self.of_vars ((xvar, yvar))

        x_valid = np.isfinite (alpha) & np.isfinite (x)
        y_valid = np.isfinite (alpha) & np.isfinite (y)
        kpi_base_x = np.interp (alpha_val, alpha[x_valid], x[x_valid]) if np.any (x_valid) else None
        kpi_base_y = np.interp (alpha_val, alpha[y_valid], y[y_valid]) if np.any (y_valid) else None

        return kpi_var, kpi_val, kpi_base_x, kpi_base_y


    @property
    def is_reference_polar (self) -> bool:
        """ returns true if the polar belongs to a reference wing """
        return self.vlm_wing.is_reference_wing

    
    # ---- private ----


    @staticmethod
    def _t1_grid_template (root_polar_def: Polar_Definition, is_vlm: bool = False) -> Polar_Definition:
        """ T1 alpha-polar definition used for the T2 bootstrap and Re grid polars """

        template = root_polar_def.as_copy ()
        template.set_type (polarType.T1)
        template.set_specVar (var.ALPHA)
        template.set_valRange_step (T2_GRID_ALPHA_STEP)
        if is_vlm:
            # must be flagged is_VLM_polar / forced transition, otherwise Polar_Set._load_polars'
            # normal/VLM filter silently skips loading it
            template.set_xtript (Polar_Definition.XTRIP_VLM)
            template.set_xtripb (Polar_Definition.XTRIP_VLM)
            template.set_is_VLM_polar (True)
        return template


    @staticmethod
    def _bootstrap_cl_max (airfoil_polarSet: Polar_Set, root_polar_def: Polar_Definition) -> float | None:
        """
        Estimate the root airfoil cl_max of a T2 root_polar_def - used to size the T2 Re
        grid range of all wing sections (see airfoileditor's Polar_Set.ensure_re_values,
        re_grid_values).

        Uses a cheap normal-transition T1 polar at Re = Re*sqrt(cl), i.e. assuming cl=1,
        instead of a real T2 polar (~10x more expensive with NeuralFoil). For cl_max > 1
        the actual Re at stall is lower, so cl_max is slightly overestimated - this widens
        the grid towards low Re, which is the safe side. The same polar is shared by the
        VLM and normal section polars, as the estimate only sizes the grid.

        Returns None while the polar is still generating; raises if it failed to generate.
        """

        bootstrap_def   = VLM_Polar._t1_grid_template (root_polar_def)
        bootstrap_polar = airfoil_polarSet.ensure_polar (bootstrap_def)

        airfoil_polarSet.load_or_generate_polars (
            normal=True, VLM=False, only_polars=[bootstrap_polar])

        if not bootstrap_polar.isLoaded:
            return None

        if bootstrap_polar.error_occurred:
            raise ValueError (bootstrap_polar.error_reason)

        max_cl_point = bootstrap_polar.max_cl                # a Polar_Point, or None if invalid
        return max_cl_point.cl if max_cl_point is not None else None


    @staticmethod
    def _section_re_range (root_polar_def: Polar_Definition, section_cn: float,
                           cl_max: float, cl_min: float = Polar_Definition.VAL_RANGE_CL_T2[0]
                           ) -> tuple[float, float]:
        """
        Estimate the Re range (T1) or Re*sqrt(cl) range (T2) a wing section needs to cover,
        scaled from the root polar definition by the section's chord ratio (cn, 1.0 at root),
        mirroring T1's 'section_re = root_re * section.cn'.

        For T2, the actual local Re grows as wing CL shrinks (re_calc = re / sqrt(CL)), so the
        range is bounded by an estimated cl_max (from VLM_Polar._bootstrap_cl_max, worst
        case: lowest Re, near stall) and a predefined cl_min floor (highest Re, near min lift).

        Returns (re_lower, re_upper) - for T1 both equal the section's single fixed Re.
        """

        section_value = root_polar_def.re * section_cn

        if root_polar_def.type == polarType.T2:
            re_lower = section_value / np.sqrt (cl_max)
            re_upper = section_value / np.sqrt (cl_min)
        else:
            re_lower = re_upper = section_value

        return re_lower, re_upper


    def _get_matching_polar (self, airfoil_polarSet: Polar_Set, section_re: float,
                             is_vlm: bool, re_scale: float) -> Polar | None:
        """ return the matching normal or forced-transition polar for a section Re """

        polar_def_target = deepcopy (self._root_polar_def)
        polar_def_target.set_re (section_re)

        # Reuse nearby polars so small Bezier/chord changes need no regeneration.
        # For scaled polars, also cover rounding by half the generation grid step.
        re_tolerance = RE_TOLERANCE * section_re
        if re_scale != 1.0:
            re_tolerance = max (re_tolerance, re_scale_round_to (section_re) / 2)
        re_rel_tolerance = float (np.nextafter (re_tolerance / section_re, np.inf))

        matching_polar = None
        best_re_delta  = float("inf")

        polar_list = airfoil_polarSet.polars_VLM if is_vlm else airfoil_polarSet.polars_normal
        for polar in polar_list:
            if polar.is_equal_to (polar_def_target, ignore_active=True, ignore_xtrip=True,
                                  re_rel_tolerance=re_rel_tolerance):
                re_delta = abs (polar.re - section_re)
                if re_delta <= np.nextafter (re_tolerance, np.inf) and re_delta < best_re_delta:
                    matching_polar = polar
                    best_re_delta = re_delta

        return matching_polar


    def _get_t2_cl_max (self) -> float | None:
        """ bootstrap and return cl_max for a T2 root polar def - None if not yet ready """

        sections = self.vlm_wing.sections
        if not sections or not sections[0].airfoil.isLoaded:
            msg = f"{self} root airfoil not loaded"
            logger.debug (msg)
            self._error_reason.append (msg)
            return None

        airfoil_polarSet = sections[0].airfoil.polarSet
        if airfoil_polarSet is None:
            msg = f"{self} root airfoil {sections[0].airfoil} has no polarSet"
            logger.error (msg)
            self._error_reason.append (msg)
            return None

        try:
            cl_max = self._bootstrap_cl_max (airfoil_polarSet, self._root_polar_def)
        except ValueError as exc:
            self._error_reason.append (str (exc))
            return None

        if cl_max is None:
            logger.debug (f"{self} T2 bootstrap polar still generating")

        return cl_max


    def _get_airfoil_polar_sections (self, is_vlm: bool) -> list ['VLM_Section_Polar'] | None:
        """
        Build the per-section airfoil polar provider (VLM_Section_Polar) for all wing sections.
        Returns None if any provider is still generating or if an error occurred.
        """

        self._error_reason  = []
        ngenerating = 0
        t0 = perf_counter()

        cl_max = None
        if self.is_T2:
            cl_max = self._get_t2_cl_max ()
            if cl_max is None:
                return None                    # still generating or errored (see self._error_reason)

        # get airfoil polars for all wing sections

        airfoil_polar_sections = []

        for section in self.vlm_wing.sections:

            if not section.airfoil.isLoaded: 
                msg = f"{self} {section} airfoil {section.airfoil} not loaded"
                logger.debug (msg)
                self._error_reason.append (msg)
                break

            section_polar = VLM_Section_Polar (self, section, is_vlm=is_vlm, cl_max=cl_max)

            if section_polar.error_reason is not None:
                logger.error (section_polar.error_reason)
                self._error_reason.append (section_polar.error_reason)
            elif section_polar.is_generating:
                ngenerating += 1
            else:
                # there is a polar that fits to Re of wingSection
                airfoil_polar_sections.append (section_polar)

        # if polar couldn't be loaded or error occured, reset section polar data

        if self._error_reason:
            logger.warning (f"{self} couldn't load section polars - resetting section polar data")
        elif ngenerating == 0:
            dt = perf_counter() - t0
            logger.debug (f"{self} loaded {len(airfoil_polar_sections)} section polars (is_vlm={is_vlm}) in {dt:.4f}s")
            return airfoil_polar_sections
        else:
            logger.debug (f"{self} {ngenerating} section polars are still generating (is_vlm={is_vlm})")
        return None


    def _find_alpha_max (self, low_point: VLM_OpPoint | None = None, high_point: VLM_OpPoint | None = None,
                         precision: float = 0.05) -> VLM_OpPoint | None:
        """Return the valid side of a lift-limit bracket refined to precision degrees.

        Without points, first search 0..30 degrees in 5-degree steps.
        Supplied points must bracket a valid-to-reached transition.
        """

        if not np.isfinite (precision) or precision < 0.01:
            raise ValueError ("Alpha precision must be at least 0.01 degrees")
        if (low_point is None) != (high_point is None):
            raise ValueError ("Both operating points must be supplied together")

        if low_point is None:
            for candidate in np.arange (0.0, 30.1, 5.0):
                point = self.opPoint_at (candidate)
                if point is None or point.has_vlm_error:
                    return None
                if point.cl_max_reached:
                    if low_point is not None:
                        high_point = point
                        break
                else:
                    low_point = point
        if low_point is None or high_point is None:
            logger.warning (f"{self} alpha_max bracket not found")
            return None
        if (not np.isfinite (low_point.alpha) or not np.isfinite (high_point.alpha) or
                low_point.alpha >= high_point.alpha):
            raise ValueError ("Operating-point alphas must be finite and increasing")
        if low_point.has_vlm_error or high_point.has_vlm_error:
            return None
        if low_point.cl_max_reached or not high_point.cl_max_reached:
            raise ValueError ("Alpha bounds must bracket a valid-to-reached lift limit")

        while high_point.alpha - low_point.alpha > precision + 1e-9:
            candidate = round ((low_point.alpha + high_point.alpha) / 2.0, 2)
            if not low_point.alpha < candidate < high_point.alpha:
                break
            point = self.opPoint_at (candidate)
            if point is None or point.has_vlm_error:
                return None
            if point.cl_max_reached:
                high_point = point
            else:
                low_point = point

        logger.debug (f"{self} alpha_max bracket: {low_point.alpha:.2f}..{high_point.alpha:.2f}")
        return low_point


    def of_vars (self, xyVars: Tuple[VLM_Var, VLM_Var]) -> Tuple[np.ndarray, np.ndarray]:
        """ returns x,y polar of the tuple xyVars"""
    
        if isinstance(xyVars, tuple):
            x, y = self._of_var (xyVars[0]), self._of_var (xyVars[1])
        else:
            x, y = np.array([]), np.array([])
        return x,y 


    def deviation_from (self, ref_polar: 'VLM_Polar',
                        delta_vars: Tuple[VLM_Var, VLM_Var]) -> tuple[np.ndarray, np.ndarray, bool]:
        """
        Return deviation of self to a reference polar.

        Args:
            ref_polar: The reference VLM polar to compare against.
            delta_vars: Tuple containing the base variable and the comparison variable.
        
        Returns:
            (base, deviation, is_relative), with a boolean identifying relative values.
            CD, drag, and glide use (current - reference) / reference;
            other quantities use current - reference in their original units.
            Relative samples with near-zero references are returned as NaN.
            Missing delta_vars returns empty arrays and is_relative=False.
        """

        if delta_vars is None:
            return np.array([]), np.array([]), False

        base_var, value_var = delta_vars
        base, current, reference = VLM_Polar_Comparison (self, ref_polar).deviation (base_var, value_var)

        reference_min = VLM_Polar_Comparison.RELATIVE_DEVIATION_MIN.get (value_var)

        if reference_min is None:
            return base, current - reference, False

        valid = np.isfinite (current) & np.isfinite (reference)
        valid &= reference > reference_min
        if value_var in (VLM_Var.WING_GLIDE, VLM_Var.WING_GLIDE_AIRFOIL):
            valid &= base > 0.05

        relative = np.full (current.shape, np.nan)
        np.divide (current - reference, reference, out=relative, where=valid)
        return base, relative, True


    def _of_var (self, polar_var: VLM_Var) -> np.ndarray:
        """ return cached values for a polar variable """

        # collect values of existing opPoints for the requested polar_var
        vals = []
        opPoint : VLM_OpPoint
        for opPoint in self.opPoints:
            vals.append(opPoint.aero_results.get(polar_var, np.nan))

        return np.array(vals)


    def generate_polar (self, alpha_start: float | None = None, alpha_max :float = POLAR_ALPHA_MAX,
                        step: float | None = None):
        """Generate up to alpha_max (exclusive), refining the first upper lift limit to 0.10 degrees."""

        # already done
        if self._is_polar_generated:
            return

        # wait until airfoil polars are completly loaded
        if not self.is_ready:
            return

        if alpha_start is None:
            alpha_start = self._t2_alpha_start_guess () if self.is_T2 else -3.0
        if step is None:
            step = POLAR_T2_STEP if self.is_T2 else POLAR_T1_STEP

        t0 = perf_counter()
        previous_point = None
        for alpha in np.arange (alpha_start, alpha_max, step):
 
            opPoint = self.opPoint_at (alpha)

            if opPoint is None:
                return
            elif opPoint.has_vlm_error:
                self._opPoints_dict.pop (opPoint.alpha, None)
                return
            elif opPoint.cl_max_reached:
                self._opPoints_dict.pop (opPoint.alpha, None)
                if previous_point is None:
                    continue
                if self._find_alpha_max (previous_point, opPoint) is None:
                    return
                break
            previous_point = opPoint

        self._is_polar_generated = True

        dt = perf_counter() - t0
        logger.debug (f"{self} polar generation: {len(self.opPoints)} opPoints, alpha={alpha_start:.1f}..{alpha_max:.1f}, step={step} ({dt:.4f}s)")

        # self._test_print()


    def _t2_alpha_start_guess (self, margin: float = 0.3) -> float:
        """
        Rough first guess for generate_polar's alpha_start on a T2 polar - close to where
        the stripe with the highest effective zero-lift angle (alpha0 minus local twist)
        reaches the T2 cl_min floor. Deliberately approximate (ignores induced/downwash effects) -
        verified within +/-0.05 deg of the real transition on a real wing across a range of
        wing loads, so a small margin is enough; only meant to skip generate_polar's wasted
        low-alpha, below-cl_min iterations, not to pin an exact alpha - lift masking
        still rejects any opPoint that doesn't actually clear cl_min.
        """

        cl_floor        = Polar_Definition.VAL_RANGE_CL_T2[0]
        alpha0_minus_twist_limiting = float (
            np.max (self.seed_alpha0_stripes - self.vlm_wing.stripes_twist))

        return alpha0_minus_twist_limiting + cl_floor / INVISCID_LIFT_SLOPE - margin



    def _test_print (self):
        """ print polar data alpha, Cl, Lift """

        print (f"{self} polar data")
        print (f"  {len(self.opPoints)} opPoints")
        print (f"  {'Alpha':>8s} {'CL':>8s} {'Lift':>8s} {'CD':>8s} {'CD_i':>8s} {'Drag':>8s} {'Glide':>8s} {'CM':>8s} {'Moment':>8s} {'VTAS':>8s}" )

        alpha = self._of_var (VLM_Var.WING_ALPHA)
        cl    = self._of_var (VLM_Var.WING_CL)
        lift  = self._of_var (VLM_Var.WING_LIFT)
        cd    = self._of_var (VLM_Var.WING_CD)
        cd_i  = self._of_var (VLM_Var.WING_CD_IND)
        drag  = self._of_var (VLM_Var.WING_DRAG)
        glide = self._of_var (VLM_Var.WING_GLIDE)
        cm    = self._of_var (VLM_Var.WING_CM)
        moment= self._of_var (VLM_Var.WING_MOMENT)
        vtas  = self._of_var (VLM_Var.WING_VTAS)
        for i in range(len(alpha)):
            print (f"  {alpha[i]:8.2f} {cl[i]:8.3f} {lift[i]:8.1f} {cd[i]:8.4f} {cd_i[i]:8.4f} {drag[i]:8.2f} {glide[i]:8.2f} {cm[i]:8.3f} {moment[i]:8.3f} {vtas[i]:8.1f}")

        print ("Level flight conditions:")
        cl = self.t1_cl_level_flight
        if cl is None:
            print ("  Level flight not possible (wing loading or dynamic pressure is zero)")
            return
        alpha, cd = self.flight_point_vars ((VLM_Var.WING_ALPHA, VLM_Var.WING_CD))
        glide, _ = self.flight_point_vars ((VLM_Var.WING_GLIDE, VLM_Var.WING_GLIDE))
        lift, drag = self.flight_point_vars ((VLM_Var.WING_LIFT, VLM_Var.WING_DRAG))
        print (f"  CL: {cl:.3f}  Alpha: {alpha:.1f}°  CD: {cd:.3f}  Glide: {glide:.2f}  Lift: {lift:.1f}N  Drag: {drag:.1f}N")
 

    @property
    def is_generated (self) -> bool:
        """ True if the polar is completely generated and ready for export """
        return self._is_polar_generated


    def xcp_of (self, cm: np.ndarray, cl: np.ndarray) -> np.ndarray:
        """
        Chordwise position [m] of the centre of pressure for the given cm and cl values
            - same coordinate system and reference point as the moment calculation (cm_ref_x)
            - nose-down moment is negative: x_cp = x_ref - cm * mac / cl 
            - strongly increasing towards cl = 0 (like in XFLR5) - not finite at cl = 0 
        """

        with np.errstate (divide="ignore", invalid="ignore"):
            return self.vlm_wing.cm_ref_x - np.asarray (cm) * self.vlm_wing.mac / np.asarray (cl)


    def export_to_csv (self, pathFileName: str, app_name: str = "PC2", app_version: str = ""):
        """
        Write the polar data to a csv file - one row per opPoint
            - meta data (program, plane, polar) are written in columns, so the file is a plain table
            - opPoints without drag and moment are skipped: close to stall the airfoil polars 
              don't cover the lift coefficient any longer

        Args:
            pathFileName: file to write 
            app_name: name of the application written into column Program
            app_version: version of the application written into column Program
        """

        if not self.is_generated:
            self.generate_polar ()
        if not self.is_generated:
            raise ValueError (f"{self} is not completely generated")

        cl = self._of_var (VLM_Var.WING_CL)
        cm = self._of_var (VLM_Var.WING_CM)
        cd = self._of_var (VLM_Var.WING_CD)
        n  = len (cl)

        program = f"{app_name} v{app_version}" if app_version else app_name
        polar_type = "T2" if self.is_T2 else "T1"
        qInf       = np.array ([opPoint.vtas for opPoint in self.opPoints])

        # columns as (header, values per opPoint, format) - format None: text 
        columns = [("Program",     np.full (n, program),                    None),
                   ("Plane",       np.full (n, self.vlm_wing._wing.name),   None),
                   ("Polar type",  np.full (n, polar_type),                 None),
                   ("Polar name",  np.full (n, self.name),                  None),
                   ("alpha [deg]", self._of_var (VLM_Var.WING_ALPHA),       ".2f"),
                   ("CL",          cl,                                      ".3f"),
                   ("CDi",         self._of_var (VLM_Var.WING_CD_IND),      ".5f"),
                   ("CDv",         self._of_var (VLM_Var.WING_CD_AIRFOIL),  ".5f"),
                   ("CD",          cd,                                      ".5f"),
                   ("Cm",          cm,                                      ".4f"),
                   ("QInf",        qInf,                                    ".2f"),
                   ("XCP",         self.xcp_of (cm, cl),                    ".3f"),
                   ("Lift [N]",    self._of_var (VLM_Var.WING_LIFT),        ".2f"),
                   ("Drag [N]",    self._of_var (VLM_Var.WING_DRAG),        ".2f"),
                   ("CL/CD",       self._of_var (VLM_Var.WING_GLIDE),       ".2f"),
                   ("Cm ref x [m]", np.full (n, self.vlm_wing.cm_ref_x),    ".4f"),
                   ("MAC [m]",     np.full (n, self.vlm_wing.mac),          ".4f")]

        with open (pathFileName, mode="w", newline="", encoding="utf-8") as csvfile:
            writer = csv.writer (csvfile, dialect="excel")

            writer.writerow ([header for header, _, _ in columns])

            complete = np.isfinite (cd) & np.isfinite (cm)

            for i in np.flatnonzero (complete):
                row = []
                for _, values, precision in columns:
                    if precision is None:
                        row.append (str (values[i]))
                    else:
                        value = float (values[i])
                        row.append (format (value, precision) if np.isfinite (value) else "")
                writer.writerow (row)



class VLM_Section_Polar:
    """
    Airfoil polar provider for a single wing section, unified for T1 and T2.

    T1: the section's local Re is fixed by geometry alone (section_re = root_re *
    section.cn) - self resolves the single exact-Re polar once (today's
    VLM_Polar._get_matching_polar behaviour) and polar_at() ignores its re argument.

    T2: the local Re depends on the (unknown until solved) wing CL, so self instead
    pre-generates a small grid of T1 polars covering the section's plausible Re range
    (VLM_Polar._section_re_range, via airfoileditor's Polar_Set.ensure_re_values) and
    bracket-interpolates any candidate Re between two grid polars (airfoileditor's
    Polar_Interpolated.from_grid), clamping at the edges if the candidate drifts
    outside the covered range.

    All T1-vs-T2 branching lives here - callers just call polar_at(re).
    """

    def __init__ (self, vlm_polar: 'VLM_Polar', section: 'WingSection',
                 is_vlm: bool = False, cl_max: float | None = None):

        self._vlm_polar = vlm_polar
        self._section   = section
        self._is_vlm    = is_vlm
        self._is_T1     = vlm_polar.is_T1              # decided once, at construction time

        self._error_reason : str | None = None
        self._fixed_polar  : Polar | None = None              # T1 only
        self._grid_polars  : list[Polar] = []                 # T2 only

        self._last_re_target : float | None = None            # diagnostics, T2 only
        self._last_bracket    : tuple[Polar, Polar] | None = None
        self._last_clamped    : bool = False

        root_polar_def = vlm_polar._root_polar_def

        if self._is_T1:
            self._build_fixed_polar (root_polar_def)
        else:
            if cl_max is None:
                raise ValueError ("cl_max is required for a T2 root polar definition")
            self._build_grid (root_polar_def, cl_max)


    def __repr__ (self) -> str:
        return f"<{type(self).__name__} of {self._section}>"


    @property
    def nominal_re (self) -> float:
        """The section's nominal Re (T1) or Re*sqrt(cl) (T2) - root value scaled by chord ratio."""
        return self._vlm_polar._root_polar_def.re * self._section.cn


    @property
    def airfoil_polarSet (self) -> Polar_Set | None:
        return self._section.airfoil.polarSet


    def _build_fixed_polar (self, root_polar_def: Polar_Definition):
        """ T1: resolve the single exact-Re polar for this section (today's behaviour) """

        section_re = root_polar_def.re * self._section.cn

        if section_re <= 1000:
            self._error_reason = f"{self} has too low Re ({section_re:.0f})"
            return

        airfoil_polarSet = self.airfoil_polarSet
        if airfoil_polarSet is None:
            self._error_reason = f"{self} airfoil {self._section.airfoil} has no polarSet"
            return

        if self._is_vlm:
            airfoil_polarSet.ensure_polars_VLM ()

        matching_polar = self._vlm_polar._get_matching_polar (
            airfoil_polarSet, section_re, self._is_vlm, self._section.cn)

        if matching_polar is None:
            polar_type = "VLM" if self._is_vlm else "normal"
            self._error_reason = (f"No {polar_type} polar matching root definition within "
                                  f"±{RE_TOLERANCE:.0%} Re for {self._section} (target Re={section_re:.0f})")
            return

        airfoil_polarSet.load_or_generate_polars (
            normal=not self._is_vlm, VLM=self._is_vlm, only_polars=[matching_polar])

        self._fixed_polar = matching_polar


    def _build_grid (self, root_polar_def: Polar_Definition, cl_max: float):
        """ T2: pre-generate a small T1 Re grid covering this section's plausible range """

        re_lower, re_upper = self._vlm_polar._section_re_range (
            root_polar_def, self._section.cn, cl_max)

        airfoil_polarSet = self.airfoil_polarSet
        if airfoil_polarSet is None:
            self._error_reason = f"{self} airfoil {self._section.airfoil} has no polarSet"
            return

        re_values = re_grid_values (re_lower, re_upper)
        if len (re_values) < 2:
            re_values = re_values * 2                 # degenerate bracket - both ends identical

        template = VLM_Polar._t1_grid_template (root_polar_def, self._is_vlm)   # bracket polars are always T1

        self._grid_polars = airfoil_polarSet.ensure_re_values (template, re_values)

        airfoil_polarSet.load_or_generate_polars (
            normal=not self._is_vlm, VLM=self._is_vlm, only_polars=self._grid_polars)


    @property
    def is_generating (self) -> bool:
        """ True while a required polar is still being generated """

        if self._error_reason is not None:
            return False
        if self._is_T1:
            return self._fixed_polar is not None and not self._fixed_polar.isLoaded
        return any (not polar.isLoaded for polar in self._grid_polars)


    @property
    def error_reason (self) -> str | None:
        """ reason why self is not ready - None if ready or still generating """

        if self._error_reason is not None:
            return self._error_reason
        polars = [self._fixed_polar] if self._is_T1 else self._grid_polars
        for polar in polars:
            if polar is not None and polar.error_occurred:
                return polar.error_reason
        return None


    @property
    def is_ready (self) -> bool:
        """ True if self can resolve polar_at() calls """

        return (self.error_reason is None and not self.is_generating
                and (self._fixed_polar is not None or len (self._grid_polars) >= 2))


    def polar_at (self, re: float) -> 'Polar | Polar_Interpolated | None':
        """
        Return the airfoil polar for re - the section's single fixed polar for T1
        (re is ignored), or a Polar_Interpolated bracket-resolved from the T2 grid.
        Returns None if self is not ready yet.
        """

        if not self.is_ready:
            return None

        if self._is_T1:
            return self._fixed_polar

        self._last_re_target = re
        # Logarithmic Reynolds interpolation best follows the polar changes. XFLR5
        # uses linear interpolation, which produces higher drag in the low-CL range.
        interpolated = Polar_Interpolated.from_grid (self._grid_polars, re)
        self._last_bracket = (interpolated.polar_left, interpolated.polar_right)
        self._last_clamped = interpolated.clamped

        return interpolated


    def polar_at_wing_cl (self, wing_cl: float) -> 'Polar | Polar_Interpolated | None':
        """
        Return the airfoil polar for a wing-level lift coefficient.

        T1: identical to polar_at() - Re is fixed by geometry alone, independent of cl.
        T2: all sections use the same freestream condition, derived from the wing CL:
        section_re = nominal_re / sqrt(wing_cl). Local stripe cl only selects the
        coefficient value within that polar.
        """

        if self._is_T1 or not np.isfinite (wing_cl) or wing_cl <= 0.0:
            return self.polar_at (self.nominal_re)

        candidate_re = self.nominal_re / np.sqrt (wing_cl)
        return self.polar_at (candidate_re)


    @property
    def grid_polars (self) -> list [Polar]:
        """ diagnostic: the T2 Re grid polars (empty for T1) """
        return self._grid_polars

    @property
    def last_re_target (self) -> float | None:
        """ diagnostic: the last re passed to polar_at() (T2 only) """
        return self._last_re_target

    @property
    def last_bracket (self) -> tuple | None:
        """ diagnostic: the (polar_left, polar_right) bracket of the last polar_at() call (T2 only) """
        return self._last_bracket

    @property
    def last_clamped (self) -> bool:
        """ diagnostic: whether the last polar_at() call had to clamp re to the grid's edge """
        return self._last_clamped



class VLM_OpPoint:
    """ 
    operation point having alpha of a VLM_Polar 
    """

    VISCOUS_MAX_CORRECTIONS = 5
    VISCOUS_EPSILON = 0.01
    _CL_LIMIT_MASK_KEY = "_cl_limit_mask"

    def __init__ (self, polar: VLM_Polar,  alpha : float ):

        self.alpha = alpha
        self.polar = polar 

        self._cp = None                             # pressure coefficient 
        self._aero_results        = {}              # viscous loop: dict with all results along span
        
        self._cl_max_reached = False                # a stripe has reached cl_max of airfoil
        self._has_vlm_error  = False                # error occured e.g because of bad paneling 

        # if there are no airfoil polars - break 

        if not self.polar.airfoil_polar_sections:
            raise ValueError ("Airfoil polars missing")


    def __repr__(self) -> str:
        # overwrite to get a nice print string 
        return f"<{type(self).__name__} {self.name}>"


    @property
    def wing (self) -> VLM_Wing:
        return self.polar.vlm_wing


    @property
    def stripes_alpha (self) -> np.ndarray:
        """Geometric angle of attack per stripe in degrees, including local twist."""
        return self.alpha + self.wing.stripes_twist


    @property
    def name (self) -> str:
        vtas = f"{self.vtas:.1f}m/s" if self.vtas is not None else "?m/s"
        return f"{vtas}, {self.alpha:5.2f}°"


    @property
    def q_dyn (self) -> float | None:
        """
        Dynamic pressure [N/m²] of this opPoint.
            - T1: fixed, same value for every opPoint of the polar (derived from Re)
            - T2: alpha-dependent, derived from converged CL after the dimensionless
              VLM solve; None before convergence or for a non-positive CL
        """
        if self.polar.is_T1:
            return self.polar.q_dyn

        return self._q_dyn_at (self._aero_results.get (VLM_Var.WING_CL))


    def _q_dyn_at (self, wing_cl: float | None) -> float | None:
        """Return q_dyn for a solved T2 wing CL, or None if no valid flight condition."""
        if self.polar.is_T1:
            return self.polar.q_dyn
        q_dyn = q_dyn_from_load (self.polar.t2_wing_load, wing_cl)
        return q_dyn if q_dyn is not None and q_dyn > 0.0 else None


    @property
    def vtas (self) -> float | None:
        """ True air speed [m/s] of this opPoint - see q_dyn """
        return self.polar.vtas if self.polar.is_T1 else vtas_from_q_dyn (self.q_dyn)

    
    @property
    def Cp_panels (self) -> np.ndarray:
        """ 
        cp of panels of VLM calculation - not limited by cl max of airfoil 

        Core calculation of VLM 

        """
        if self._cp is None: 

            self.aero_results                   # will run viscous loop

        return self._cp


    @property
    def Cp_viscous_panels (self) -> np.ndarray:
        """ cp of panels of VLM calculation - being 0.0 if cl_max of airfoil exceeded"""

        if self._cl_max_reached:
            Cp_panels = np.copy (self.Cp_panels)
            Cl_stripes = self.aero_results [VLM_Var.CL] 
            n        = self.wing.n_panels
            nx  	 = self.wing.nx_panels
            ns       = int (n / nx)  

            # set cp of a panel where its stripe reached cl_max to 0.0 
            for i_s in range(ns):
                if not np.isfinite (Cl_stripes[i_s]):
                    istart = i_s * nx
                    Cp_panels [istart : istart+nx] = 0.0
            return Cp_panels
        else: 
            return self.Cp_panels


    @property
    def aero_results (self) -> dict:
        """ viscous loop: dict with all results along span"""

        if not self._aero_results:

            t0 = perf_counter()
            solution = self._viscous_loop ()
            results = solution.results
            results.pop (self._CL_LIMIT_MASK_KEY, None)
            q_dyn = self._q_dyn_at (results[VLM_Var.WING_CL])
            vtas = self.polar.vtas if self.polar.is_T1 else vtas_from_q_dyn (q_dyn)
            results[VLM_Var.WING_LIFT] = (
                results[VLM_Var.WING_CL] * q_dyn * self.wing.wing_area_projected
                if q_dyn is not None else np.nan)
            results[VLM_Var.LIFT_SPAN] *= q_dyn if q_dyn is not None else np.nan
            results[VLM_Var.WING_VTAS] = round (vtas, 2) if vtas is not None else None

            if self.polar.is_T2 and q_dyn is None:
                self._cl_max_reached = True

            # VLM_linear is result of first iteration 
            results[VLM_Var.CL_VLM_LINEAR] = solution.linear_cl

            # the normal-polar stripes at the converged cl are needed by both drag (cd,
            # xtr) and moment (cm) below - build once and share, instead of 3x redundant
            # Polar_Interpolated construction (this used to dominate per-opPoint time).
            # T1: Re is fixed by geometry, so the stripes don't depend on wing CL and the
            # polar's cached stripes can be reused for every opPoint.
            if self.polar.is_T1:
                stripe_polars = self.polar.airfoil_polar_stripes_normal
            else:
                stripe_polars = self.polar._build_airfoil_polar_stripes (
                    is_vlm=False, wing_cl=results[VLM_Var.WING_CL])

            # add drag results to aero_results after viscous loop is finished
            drag_results = self._calc_drag (
                results, stripe_polars, q_dyn, solution.cp)
            results.update (drag_results)

            # add moment results to aero_results after viscous loop is finished
            moment_results = self._calc_moment (
                results, stripe_polars, q_dyn, solution.cp)
            results.update (moment_results)

            self._cp = solution.cp
            self._aero_results = results

            dt = perf_counter() - t0
            cl = results[VLM_Var.WING_CL]
            logger.debug (f"{self} aero results: CL{cl:6.3f}, cl_max_reached {self._cl_max_reached}, "
                          f"{solution.iterations} viscous loop iteration(s)  ({dt:.4f} s)")

        return self._aero_results  


    @property
    def cl_max_reached (self) -> bool:
        """ is cl_max of airfoil reached at a span position"""

        self.aero_results                       # force calculation 
        return self._cl_max_reached

    @property
    def cl_max_almost_reached (self) -> bool:
        """ is cl_max of airfoil almost reached (-5% or so) at a span position"""

        mask = self.aero_results[VLM_Var.MAX_MASK] 
        return  np.any(mask)

    @property
    def has_vlm_error (self) -> bool:
        """ error occured in VLM calculation e.g. bad paneling """

        return self._has_vlm_error


    @property
    def Cd_ind_elliptical (self) -> float:
        """ elliptical induced drag coefficient """

        if not self._aero_results:
            return 0.0

        Cl   = self.aero_results[VLM_Var.WING_CL]
        ar   = self.wing.wing_ar_projected
        Cd_ind_elliptical = Cl**2 / (np.pi * ar) if ar != 0.0 else 0.0

        return Cd_ind_elliptical

    # ----- private --------------------------------------------------

    def _calc_lift_coefficients (self, Cp: np.ndarray,
                                 alpha0: np.ndarray, cl_min: np.ndarray,
                                 cl_max: np.ndarray) -> dict:
        """ 
        op point results at y stations of panel stripes derivated from main calculation 
            in viscous loop 

        Args: 
            Cp: Cp of each panel
            alpha0: alpha0 per panel stripe - current value of viscous loop 
            cl_min: airfoil cl_min per panel stripe - current value of viscous loop 
            cl_max: airfoil cl_max per panel stripe - current value of viscous loop 
        
        Returns: 
            aero_results: dict with values per stripe - see enum VLM_Var
        """

        n        = self.wing.n_panels
        nx  	 = self.wing.nx_panels
        ns       = int (n / nx)                                         # n stripes 

        # ---- lift per panel 

        N = self.wing.panels_normal                                     # normal vector per panel 
        A = self.wing.panels_area                                       # area per panel 

        lift_coeff_panels = N[:, 2] * A * Cp

        # stripe geometry and properties

        stripe_center_y   = self.wing.stripes_y
        stripe_width      = self.wing.stripes_width
        stripe_width_y_3d = self.wing.stripes_width_y_3d
        chord             = self.wing.stripes_chord                     # chord of each stripe

        # stripe lift and cl

        lift_coeff_span = lift_coeff_panels.reshape (ns, nx).sum (axis=1) / stripe_width

        cl_vlm = lift_coeff_span * stripe_width / (stripe_width_y_3d * chord)

        # build mask for > cl_max and vlm error

        Cp_block          = Cp.reshape (ns, nx)
        Cp_min            = Cp_block.min (axis=1)
        Cp_max            = Cp_block.max (axis=1)

        cl_min_mask       = cl_vlm < cl_min
        cl_max_mask       = cl_vlm > cl_max
        cl_limit_mask     = cl_min_mask | cl_max_mask
        VLM_error         = ((Cp_min * Cp_max < 0) & (np.abs(Cp_max - Cp_min) > 10))

        # mask cl to 0.0 if cl_max reached or VLM error occured

        lift_coeff_span   = np.where (cl_limit_mask | VLM_error, np.nan, lift_coeff_span)
        cl                = np.where (cl_limit_mask | VLM_error, np.nan, cl_vlm)
        cl_vlm_masked     = np.where (VLM_error, 0.0, cl_vlm)

        # alpha_eff based on cl_vlm and alpha0 of airfoil polar (iteration dependent)

        alpha_eff_VLM     = np.degrees (cl_vlm_masked / (2 * np.pi)) + alpha0

        # total lift and CL of wing

        if cl_limit_mask.any() or VLM_error.any():
            CL   = np.nan
        else:
            CL   = np.sum (lift_coeff_span * stripe_width) * 2.0 / self.wing.wing_area_projected

        # -- 

        results = {}
        results[VLM_Var.Y]              = stripe_center_y
        results[VLM_Var.CL]             = cl
        results[VLM_Var.CL_VLM]         = cl_vlm
        results[VLM_Var.CL_MAX_AIRFOIL] = cl_max 
        results[VLM_Var.CL_MIN_AIRFOIL] = cl_min
        results[VLM_Var.MAX_MASK]       = ((cl_max * 0.99 - cl_vlm) < 0) |  (cl_vlm < cl_min * 0.99)      
        results[VLM_Var.ERROR_MASK]     = VLM_error                 # mask where VLM error occured             
        results[self._CL_LIMIT_MASK_KEY] = cl_limit_mask

        results[VLM_Var.LIFT_SPAN]      = lift_coeff_span
        results[VLM_Var.ALPHA0_AIRFOIL] = alpha0                    # airfoil alpha0 used in this iteration
        results[VLM_Var.ALPHA_EFF]      = alpha_eff_VLM            
        results[VLM_Var.ALPHA]          = self.stripes_alpha

        results[VLM_Var.WING_ALPHA]     = self.alpha
        results[VLM_Var.WING_CL]        = CL

        # logger.debug (f"{self} aero results: Lift {Lift:.2f} N, CL {CL:.3f}, cl_max_reached {self._cl_max_reached}, VLM_error {self._has_vlm_error}")
        return results 


    def _calc_drag (self, results: dict, stripe_polars: list[Polar_Interpolated],
                    q_dyn: float | None, cp: np.ndarray) -> dict:
        """Calculate drag results from a completed lift solution."""

        wing_area     = self.wing.wing_area_projected
        half_wing_area= wing_area / 2.0
        chord         = self.wing.stripes_chord
        stripe_center_y = self.wing.stripes_y
        stripe_width    = self.wing.stripes_width

        # from aero results of viscous loop per stripe

        cl            = results[VLM_Var.CL]
        CL            = results[VLM_Var.WING_CL]

        induced_results = self._calc_drag_induced (q_dyn, cp)

        cd_ind          = induced_results[VLM_Var.CD_IND]
        cd_ind_span     = induced_results[VLM_Var.CD_IND_SPAN]
        drag_ind_span   = induced_results[VLM_Var.DRAG_IND_SPAN]
        CD_ind          = induced_results[VLM_Var.WING_CD_IND]
        Drag_ind        = induced_results[VLM_Var.WING_DRAG_IND]
        wing_ar         = self.wing.wing_ar_projected
        efficiency      = CL**2 / (np.pi * wing_ar * CD_ind) if wing_ar != 0.0 and CD_ind != 0.0 else 0.0

        # drag coefficients per stripe

        cd_airfoil    = self.polar.cd_at_stripes (cl, stripe_polars)               # use 2D airfoil
        cd            = cd_airfoil + cd_ind

        # normalized drag coefficients contribution per span unit [1/m]

        cd_airfoil_span    = cd_airfoil * chord  / half_wing_area
        cd_span            = cd * chord  / half_wing_area

        # total drag coefficient of wing

        CD_airfoil     = np.sum(cd_airfoil_span * stripe_width)
        CD             = CD_airfoil + CD_ind

        # drag contribution per span unit [N/m]

        q_scale = q_dyn if q_dyn is not None else np.nan
        drag_airfoil_span  = cd_airfoil * q_scale * chord
        drag_span          = drag_airfoil_span + drag_ind_span

        # total drag of wing

        if not np.isnan (cd_airfoil).any ():
            Drag_airfoil     = CD_airfoil * q_scale * wing_area
            Drag             = CD         * q_scale * wing_area
        else:
            Drag_ind         = np.nan
            Drag_airfoil     = np.nan
            Drag             = np.nan

        # transition points at top and bottom surfaces

        xtr_top, xtr_bottom = self.polar.xtr_at_stripes (cl, stripe_polars)  

        drag_results = {
            VLM_Var.Y:                 stripe_center_y,
            VLM_Var.CD:                cd,
            VLM_Var.CD_IND:            cd_ind,
            VLM_Var.CD_AIRFOIL:        cd_airfoil,
            VLM_Var.CD_IND_SPAN:       cd_ind_span,
            VLM_Var.CD_AIRFOIL_SPAN:   cd_airfoil_span,
            VLM_Var.CD_SPAN:           cd_span,
            VLM_Var.DRAG_IND_SPAN:     drag_ind_span,
            VLM_Var.DRAG_AIRFOIL_SPAN: drag_airfoil_span,
            VLM_Var.DRAG_SPAN:         drag_span,

            VLM_Var.XTRT:              xtr_top,
            VLM_Var.XTRB:              xtr_bottom,

            VLM_Var.WING_CD_IND:       CD_ind,
            VLM_Var.WING_CD_AIRFOIL:   CD_airfoil,
            VLM_Var.WING_CD:           CD,
            VLM_Var.WING_DRAG_IND:     Drag_ind,
            VLM_Var.WING_DRAG_AIRFOIL: Drag_airfoil,
            VLM_Var.WING_DRAG:         Drag,
            VLM_Var.WING_EFFICIENCY:   efficiency,
            VLM_Var.WING_GLIDE:        CL/CD if CD != 0 else np.nan,
            VLM_Var.WING_GLIDE_AIRFOIL:CL/CD_airfoil if CD_airfoil != 0 else np.nan,
        }

        drag_results[VLM_Var.ALPHA_IND] = induced_results[VLM_Var.ALPHA_IND]

        return drag_results


    def _calc_drag_induced (self, q_dyn: float | None, cp: np.ndarray) -> dict:
        """Calculate induced drag from the far-wake Trefftz-plane downwash."""

        wing      = self.wing
        n_stripes = wing.ny_panels

        if n_stripes == 0:
            return {
                VLM_Var.ALPHA_IND: np.array([]),
                VLM_Var.CD_IND: np.array([]),
                VLM_Var.CD_IND_SPAN: np.array([]),
                VLM_Var.DRAG_IND_SPAN: np.array([]),
                VLM_Var.WING_CD_IND: 0.0,
                VLM_Var.WING_DRAG_IND: 0.0,
            }

        if q_dyn is None:
            nan_stripes = np.full (n_stripes, np.nan)
            return {
                VLM_Var.ALPHA_IND: nan_stripes,
                VLM_Var.CD_IND: nan_stripes,
                VLM_Var.CD_IND_SPAN: nan_stripes,
                VLM_Var.DRAG_IND_SPAN: nan_stripes,
                VLM_Var.WING_CD_IND: np.nan,
                VLM_Var.WING_DRAG_IND: np.nan,
            }

        vtas    = vtas_from_q_dyn (q_dyn)
        chord   = wing.stripes_chord
        panels_by_stripe = wing.panels_by_stripe

        panel_chord = np.asarray (wing.aerogrid["l"])
        panel_gamma = 0.5 * vtas * panel_chord * cp
        gamma_half  = panel_gamma.reshape (n_stripes, wing.nx_panels).sum (axis=1)

        y_edges_3d_half = np.array ([stripe[0].p0[1] for stripe in panels_by_stripe] +
                        [panels_by_stripe[-1][0].p3[1]])
        y_centers_3d_half = (y_edges_3d_half[:-1] + y_edges_3d_half[1:]) / 2.0

        # full wing span distribution
        y_centers_3d_full = np.concatenate ((-y_centers_3d_half[::-1], y_centers_3d_half))
        gamma_full   = np.concatenate ((gamma_half[::-1], gamma_half))
        y_edges_3d_full = np.concatenate ((-y_edges_3d_half[::-1], y_edges_3d_half[1:]))
        width_y_3d_full = np.diff (y_edges_3d_full)

        # In the Trefftz plane, each spanwise jump in bound circulation forms
        # a streamwise wake vortex. Mirroring imposes the wing's x-z symmetry.
        gamma_with_tips = np.concatenate (([0.0], gamma_full, [0.0]))
        wake_gamma      = gamma_with_tips[:-1] - gamma_with_tips[1:]
        y_delta_3d      = y_centers_3d_full[:, np.newaxis] - y_edges_3d_full[np.newaxis, :]
        wake_velocity   = -np.sum (wake_gamma / (4.0 * np.pi * y_delta_3d), axis=1)

        # final aerodynamic quantities in the Trefftz plane
        wake_velocity_half = wake_velocity[n_stripes:]
        area_half     = wing.wing_area_projected / 2.0

        alpha_ind     = np.degrees (np.arctan (wake_velocity_half / vtas))
        cd_ind        = 2.0 * gamma_half * wake_velocity_half / (vtas**2 * chord)
        cd_ind_span   = cd_ind * chord / area_half
        drag_ind_span = q_dyn * chord * cd_ind

        drag_ind      = (2.0 * q_dyn / vtas**2) * np.sum (
                            gamma_full * wake_velocity * width_y_3d_full)
        cd_ind_total  = drag_ind / (q_dyn * wing.wing_area_projected)

        return {
            VLM_Var.ALPHA_IND:      alpha_ind,
            VLM_Var.CD_IND:         cd_ind,
            VLM_Var.CD_IND_SPAN:    cd_ind_span,
            VLM_Var.DRAG_IND_SPAN:  drag_ind_span,
            VLM_Var.WING_CD_IND:    cd_ind_total,
            VLM_Var.WING_DRAG_IND:  drag_ind,
        }


    def _calc_moment (self, results: dict, stripe_polars: list[Polar_Interpolated],
                      q_dyn: float | None, cp: np.ndarray) -> dict:
        """Calculate moments from a completed lift solution."""

        n        = self.wing.n_panels
        nx       = self.wing.nx_panels
        ns       = int(n / nx)

        wing_area = self.wing.wing_area_projected
        chord     = self.wing.stripes_chord    # Shape: (ns,)
        stripe_width      = self.wing.stripes_width
        stripe_width_y_3d = self.wing.stripes_width_y_3d

        mac       = self.wing.mac
        cm_ref_x  = self.wing.cm_ref_x                          # moment reference x-coordinate

        q_dyn     = q_dyn if q_dyn is not None else np.nan

        # panel geometry and pre-computed quantities
        offset_l  = self.wing.aerogrid["offset_l"]
        N         = self.wing.panels_normal
        A         = self.wing.panels_area

        # 1. compute 3d panel forces
        lift_panels = q_dyn * N[:, 2] * A * cp
        F = np.zeros((n, 3))
        F[:, 2] = lift_panels

        # 2. global referenced moments per stripe
        r_global = offset_l - np.array([cm_ref_x, 0.0, 0.0])
        M_global_panels = np.cross(r_global, F)
        
        # The natural right-hand rule cross-product output along the Y-axis 
        # correctly represents a negative nose-down moment.
        M_pitch_global = M_global_panels[:, 1]  

        M_pitch_block = M_pitch_global.reshape(ns, nx)
        M_stripe_vlm  = M_pitch_block.sum(axis=1)  # Shape: (ns,) [N*m]

        # 3. airfoil moment 
        cl = results[VLM_Var.CL]
        cm_airfoil = self.polar.cm_at_stripes(cl, stripe_polars)
        M_airfoil_stripe = cm_airfoil * q_dyn * chord**2 * stripe_width_y_3d

        # Combined dimensional raw moment per stripe [N*m]
        M_stripe_global = M_stripe_vlm + M_airfoil_stripe

        # 4. dimensional span distribution [n/m]
        moment_per_span = M_stripe_global / stripe_width

        # 5. fixed spanwise sections normalization
        cm_total_span = moment_per_span / (q_dyn * chord**2)
        cm_vlm_span   = (M_stripe_vlm / stripe_width) / (q_dyn * chord**2)

        # 6. global aircraft total cm
        M_vlm      = np.sum (M_stripe_vlm) * 2
        M_airfoil  = np.sum (M_airfoil_stripe) * 2
        M_total    = M_vlm + M_airfoil
        moment_ref = q_dyn * wing_area * mac
        CM_vlm     = M_vlm / moment_ref
        CM_airfoil = M_airfoil / moment_ref
        CM_total   = M_total / moment_ref

        return {
            VLM_Var.CM_AIRFOIL:   cm_airfoil,
            VLM_Var.CM_VLM:       cm_vlm_span,     
            VLM_Var.CM:           cm_total_span,   
            VLM_Var.MOMENT_SPAN:  moment_per_span, 
            VLM_Var.WING_MOMENT:  M_total,
            VLM_Var.WING_CM:      CM_total,
            VLM_Var.WING_CM_VLM:  CM_vlm,
            VLM_Var.WING_CM_AIRFOIL: CM_airfoil,
        }



    def _viscous_loop (self) -> _VLM_Lift_Solution:
        """
        Main VLM calculation as a loop to consider non-linear airfoil dcl/dalpha

        Returns:
            Completed dimensionless lift solution.
        """

        # first guess with alpha0/cl_min/cl_max seeded from the polar's nominal-Re stripe
        # polars - exact for T1, a reasonable starting point for T2 before any cl is known

        alpha0  = self.polar.seed_alpha0_stripes
        cl_min  = self.polar.seed_cl_min_stripes
        cl_max  = self.polar.seed_cl_max_stripes
        wj      = self._calc_downwash (alpha0)                      # add downwash of flow and alpha0 of airfoil
        cp      = self.wing.Qjj.dot(wj)                             # calc cp per panel 

        results = self._calc_lift_coefficients (
            cp, alpha0, cl_min, cl_max)
        linear_cl = np.array (results[VLM_Var.CL_VLM])
        iterations = 1

        cl_vlm_prev  = results[VLM_Var.CL_VLM]                      # stripe-wise VLM cl to compare in loop
        wing_cl_prev = results[VLM_Var.WING_CL]

        if self.polar.use_viscous_loop:

            # iterate until only minor change in Cl per stripe 

            for _ in range (self.VISCOUS_MAX_CORRECTIONS):

                # get current Lift to compare with result 

                alpha_eff : np.ndarray = results[VLM_Var.ALPHA_EFF] 

                # refine alpha0/cl_min/cl_max per stripe from alpha_eff of former calculation
                # (T2: this is what lets the section Re converge alongside wing CL)

                alpha0, cl_min, cl_max = self._airfoil_response_at_stripes (
                    alpha_eff_stripes=alpha_eff,
                    wing_cl=results[VLM_Var.WING_CL])
                wj      = self._calc_downwash (alpha0)
                cp      = self.wing.Qjj.dot(wj)

                results = self._calc_lift_coefficients (
                    cp, alpha0, cl_min, cl_max)
                iterations += 1

                # delta Cl of stripe in viscous loop smaller epsilon?

                cl_vlm_cur   = results[VLM_Var.CL_VLM]

                wing_cl_cur  = results[VLM_Var.WING_CL]
                stripes_converged = self._converged (cl_vlm_prev, cl_vlm_cur)
                wing_converged = self._converged (
                    np.asarray ([wing_cl_prev]), np.asarray ([wing_cl_cur]))

                if stripes_converged and wing_converged:
                    break

                cl_vlm_prev = np.array (cl_vlm_cur)
                wing_cl_prev = wing_cl_cur

                # error in VLM (quite seldom) 

                if np.any (results[VLM_Var.ERROR_MASK]):
                    break

        self._cl_max_reached = bool (
            np.any (results[self._CL_LIMIT_MASK_KEY]))
        self._has_vlm_error = bool (np.any (results[VLM_Var.ERROR_MASK]))

        return _VLM_Lift_Solution (results, linear_cl, cp, iterations)


    @staticmethod
    def _converged (previous: np.ndarray, current: np.ndarray) -> bool:
        """Return true if finite coefficient arrays differ by less than the tolerance."""
        previous = np.asarray (previous, dtype=float)
        current = np.asarray (current, dtype=float)
        previous_finite = np.isfinite (previous)
        current_finite = np.isfinite (current)
        if not np.array_equal (previous_finite, current_finite):
            return False
        finite = previous_finite
        if not np.any (finite):
            return bool (np.array_equal (np.isnan (previous), np.isnan (current)))

        scale = np.maximum (np.abs (previous[finite]), 1e-6)
        return bool (np.all (np.abs (current[finite] - previous[finite]) / scale
                             < VLM_OpPoint.VISCOUS_EPSILON))


    def _airfoil_response_at_stripes (self, alpha_eff_stripes: np.ndarray,
                                      wing_cl: float) -> tuple [np.ndarray, np.ndarray, np.ndarray]:
        """ 
        returns (alpha0, cl_min, cl_max) per stripe, resolved at the current best-guess
        local Re (refined from wing_cl for T2, exact at the nominal Re for T1) -
        this is a major part of the viscous calculation loop.

        alpha0 is derived per stripe as alpha0 = alpha_eff - cl/0.1097. cl_min/cl_max are
        the airfoil's lift limits of the same resolved polar, needed by the caller to mask
        stripes that exceed them (see VLM_OpPoint._calc_lift_coefficients).
        """

        def _cl_at (airfoil_polar : Polar | Polar_Interpolated, alpha_eff: float) -> float:
            # Use only the pre-stall branch between cl_min and cl_max. On the
            # post-stall branch, cl falls again although alpha_eff is beyond
            # the lift peak. Following that branch could clear MAX_MASK in a
            # later iteration and make stalled stripes appear uncritical.
            # np.interp holds the endpoint cl outside this alpha range:
            # cl_min below the range and cl_max above it. This is a limited
            # continuation for stall detection, not a post-stall flow model.
            index_min = np.argmin (airfoil_polar.cl)
            index_max = np.argmax (airfoil_polar.cl)
            pre_stall = slice (index_min, index_max + 1)
            return np.interp (alpha_eff, airfoil_polar.alpha[pre_stall], airfoil_polar.cl[pre_stall])

        def _cl_limits (airfoil_polar : Polar | Polar_Interpolated) -> tuple [float, float]:
            # a resolved section polar is either a plain Polar (T1: fixed polar, exposes
            # cl extrema as .min_cl/.max_cl Polar_Point wrappers) or a Polar_Interpolated
            # (T2: Re-bracket result, exposes plain .cl_min/.cl_max floats directly)
            if isinstance (airfoil_polar, Polar_Interpolated):
                cl_min, cl_max = airfoil_polar.cl_min, airfoil_polar.cl_max
            else:
                min_point, max_point = airfoil_polar.min_cl, airfoil_polar.max_cl
                cl_min = min_point.cl if min_point is not None else None
                cl_max = max_point.cl if max_point is not None else None

            # T2 has no valid level-flight solution below VAL_RANGE_CL_T2[0] (q_dyn/vtas
            # would require cl -> 0) - floor cl_min here too, not just the airfoil's own
            # (much lower) negative-stall limit, see seed_cl_min_stripes
            if self.polar.is_T2 and cl_min is not None:
                cl_min = max (cl_min, Polar_Definition.VAL_RANGE_CL_T2[0])

            return cl_min, cl_max

        y_stripes = self.wing.stripes_y
        sections_y = self.wing.sections_y
        vlm_sections = self.polar.airfoil_polar_sections
        normal_sections = self.polar.airfoil_polar_sections_normal
        n_sections = len (sections_y)

        sections_alpha0  = []
        sections_cl_min  = []
        sections_cl_max  = []

        # collect alpha0/cl_min/cl_max of airfoils of wing sections from airfoil polar

        for i, section_y in enumerate (sections_y):
            vlm_section    = vlm_sections[i]
            normal_section = normal_sections[i]

            # extrapolate alpha_eff of stripe linearly to get value for root and tip 
            if i == 0:
                y0, y1 = y_stripes[0], y_stripes[1]
                a0, a1 = alpha_eff_stripes[0], alpha_eff_stripes[1]
                alpha_eff = a0 + (a1 - a0) / (y1 - y0) * (section_y - y0)
            elif i == n_sections - 1:
                y0, y1 = y_stripes[-2], y_stripes[-1]
                a0, a1 = alpha_eff_stripes[-2], alpha_eff_stripes[-1]
                alpha_eff = a0 + (a1 - a0) / (y1 - y0) * (section_y - y0)
            else:
                alpha_eff =  np.interp(section_y, y_stripes, alpha_eff_stripes)

            # T2 uses the common wing-level CL, while T1 keeps its fixed Re.
            vlm_polar    = vlm_section.polar_at_wing_cl (wing_cl)
            normal_polar = normal_section.polar_at_wing_cl (wing_cl)
            alpha0_polar = normal_polar if self.polar._use_normal_polar_alpha0 else vlm_polar
            cl = _cl_at (alpha0_polar, alpha_eff)

            # Keep alpha_eff unclipped: alpha0 is the equivalent inviscid
            # offset for this iteration, not the physical zero-lift angle.
            # With cl capped, alpha0 absorbs further changes in alpha_eff.
            
            alpha0 = alpha_eff - cl / INVISCID_LIFT_SLOPE 

            sections_alpha0.append (alpha0)

            vlm_cl_min, vlm_cl_max       = _cl_limits (vlm_polar)
            normal_cl_min, normal_cl_max = _cl_limits (normal_polar)
            cl_min = max (vlm_cl_min, normal_cl_min)
            cl_max = min (vlm_cl_max, normal_cl_max)
            sections_cl_min.append (cl_min)
            sections_cl_max.append (cl_max)

        # now interpolate alpha0/cl_min/cl_max from sections to stripes either
        # - by chord if the chord decreases from left to right
        # - by spanwise position otherwise

        sections_chord = self.wing.sections_chord
        stripes_chord  = self.wing.stripes_chord

        def _interpolate_sections_to_stripes (sections_values) -> np.ndarray:
            sections_values = np.asarray (sections_values)
            stripes_values  = np.empty_like (y_stripes)

            for section_index in range (n_sections - 1):
                y_left = sections_y[section_index]
                y_right = sections_y[section_index + 1]
                in_interval = (y_stripes >= y_left) & (y_stripes < y_right)

                if not np.any (in_interval):
                    continue

                chord_left  = sections_chord[section_index]
                chord_right = sections_chord[section_index + 1]
                if chord_left > chord_right:
                    fraction = (stripes_chord[in_interval] - chord_left) / (chord_right - chord_left)
                else:
                    fraction = (y_stripes[in_interval] - y_left) / (y_right - y_left)

                value_left  = sections_values[section_index]
                value_right = sections_values[section_index + 1]
                stripes_values[in_interval] = value_left + fraction * (value_right - value_left)

            return stripes_values

        alpha0_stripes = _interpolate_sections_to_stripes (sections_alpha0)
        cl_min_stripes = _interpolate_sections_to_stripes (sections_cl_min)
        cl_max_stripes = _interpolate_sections_to_stripes (sections_cl_max)

        return alpha0_stripes, cl_min_stripes, cl_max_stripes


    def _calc_downwash (self, alpha0_stripes : np.ndarray) -> np.ndarray:
        """ 
        calculate initial downwash per panel as the sum of
            - geometric alpha including local wing twist
            - alpha0 of the airfoils to represent camber of an airfoil 
        """

        # normalized downwash (w/V) - same value for all panels of a stripe
        wj_stripes = np.radians (self.stripes_alpha - np.asarray (alpha0_stripes))

        return np.repeat (wj_stripes, self.wing.nx_panels)


    def export_to_csv (self, pathFileName: str, app_name: str = "PC2", app_version: str = ""):
        """
        Write this operating point to a csv file - one row per wing stripe
            - meta data (program, plane, polar) and wing totals are written in columns, 
              so the file is a plain table - the values are the same in every row

        Args:
            pathFileName: file to write 
            app_name: name of the application written into column Program
            app_version: version of the application written into column Program
        """

        results = self.aero_results
        polar = self.polar
        wing = self.wing

        n_stripes = len (results[VLM_Var.Y])

        program = f"{app_name} v{app_version}" if app_version else app_name
        polar_type = "T2" if polar.is_T2 else "T1"

        # columns as (header, values per stripe, format) - format None: text 
        columns = [
            ("Program",             np.full (n_stripes, program), None),
            ("Plane",               np.full (n_stripes, wing._wing.name), None),
            ("Polar type",          np.full (n_stripes, polar_type), None),
            ("Polar name",          np.full (n_stripes, polar.name), None),
            ("QInf",                np.full (n_stripes, self.vtas), ".2f"),
            ("y-span [m]",          results[VLM_Var.Y], ".3f"),
            ("Chord [m]",           wing.stripes_chord, ".3f"),
            ("Alpha [deg]",         results[VLM_Var.ALPHA], ".2f"),
            ("Alpha eff [deg]",     results[VLM_Var.ALPHA_EFF], ".2f"),
            ("Ai [deg]",           -results[VLM_Var.ALPHA_IND], ".3f"),
            ("Alpha0 airfoil [deg]",results[VLM_Var.ALPHA0_AIRFOIL], ".2f"),
            ("Cl",                  results[VLM_Var.CL], ".3f"),
            ("Cl VLM",              results[VLM_Var.CL_VLM], ".3f"),
            ("Cl linear",           results[VLM_Var.CL_VLM_LINEAR], ".3f"),
            ("Cd",                  results[VLM_Var.CD], ".5f"),
            ("Cd airfoil",          results[VLM_Var.CD_AIRFOIL], ".5f"),
            ("Cd induced",          results[VLM_Var.CD_IND], ".5f"),
            ("Cm PC2",              results[VLM_Var.CM], ".3f"),
            ("Cm geo",              results[VLM_Var.CM_VLM], ".3f"),
            ("Cm airf (c/4)",       results[VLM_Var.CM_AIRFOIL], ".3f"),
            ("Xtr top",             results[VLM_Var.XTRT], ".3f"),
            ("Xtr bottom",          results[VLM_Var.XTRB], ".3f"),
            ("Lift [N/m]",          results[VLM_Var.LIFT_SPAN], ".2f"),
            ("Drag induced [N/m]",  results[VLM_Var.DRAG_IND_SPAN], ".2f"),
            ("Drag airfoil [N/m]",  results[VLM_Var.DRAG_AIRFOIL_SPAN], ".2f"),
            ("Moment [N*m]",        results[VLM_Var.MOMENT_SPAN], ".2f"),
            # totals of the wing 
            ("Wing CL",             np.full (n_stripes, results[VLM_Var.WING_CL]), ".3f"),
            ("Wing CD",             np.full (n_stripes, results[VLM_Var.WING_CD]), ".5f"),
            ("Wing CD induced",     np.full (n_stripes, results[VLM_Var.WING_CD_IND]), ".5f"),
            ("Wing CD airfoil",     np.full (n_stripes, results[VLM_Var.WING_CD_AIRFOIL]), ".5f"),
            ("Wing Cm",             np.full (n_stripes, results[VLM_Var.WING_CM]), ".3f"),
            ("Wing Cm VLM",         np.full (n_stripes, results[VLM_Var.WING_CM_VLM]), ".3f"),
            ("Wing Cm airfoil",     np.full (n_stripes, results[VLM_Var.WING_CM_AIRFOIL]), ".3f"),
            ("Wing Moment [N*m]",   np.full (n_stripes, results[VLM_Var.WING_MOMENT]), ".2f"),
            ("e aero",              np.full (n_stripes, results[VLM_Var.WING_EFFICIENCY]), ".3f")
            ]

        with open (pathFileName, mode="w", newline="", encoding="utf-8") as csvfile:
            writer = csv.writer (csvfile, dialect="excel")

            writer.writerow ([column[0] for column in columns])
            for stripe_index in range (n_stripes):
                row = []
                for _, values, precision in columns:
                    value = values[stripe_index]
                    if precision is None:
                        row.append (str (value))
                    else:
                        row.append ("" if value is None else format (float (value), precision))
                writer.writerow (row)
