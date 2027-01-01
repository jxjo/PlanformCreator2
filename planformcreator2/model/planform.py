#!/usr/bin/env python
# -*- coding: utf-8 -*-
"""Planform geometry, wing sections, and flap definitions."""

from __future__ import annotations

import csv
import logging
import os
import numpy as np
import numpy.typing as npt
import bisect
import shutil
from pathlib    import Path
from math       import isclose, isfinite
from time       import perf_counter
from typing     import TYPE_CHECKING, override

from airfoileditor.base.math_util           import *
from airfoileditor.base.spline              import *
from airfoileditor.base.common_utils        import *
from airfoileditor.base.cst                 import bernstein_elevate, bernstein_product

from airfoileditor.model.airfoil            import Airfoil, GEO_BASIC, GEO_SPLINE
from airfoileditor.model.polar_set          import Polar_Set
from airfoileditor.model.xo2_driver         import Worker
from airfoileditor.model.airfoil_examples   import Root_Example, Tip_Example

if TYPE_CHECKING:
    from .wing import Wing

logger = logging.getLogger(__name__)
# logger.setLevel(logging.DEBUG)

# ---- Typing -------------------------------------

type Array      = npt.NDArray[np.float64]
type Polyline   = tuple[Array, Array]
type Polylines  = tuple[Array, Array, Array]


class N_Chord_Reference: 
    """ 

    The chord reference describes how much of the chord is given to Leading and Trailing edge.

    A chord reference function - returns cr at xn.
    e.g. cr = 0.8 means 80% of chord is towards le and 20% towards te from a horizontal reference 
 

    Wing
        |-- Planform
            |-- Norm_Planform
                |-- Norm_Distribution
                |-- Norm_Chord_Reference
                |-- Norm_Reference_Line
    """

    def __init__(self, dataDict: dict = None):

        # chord reference  - init linear Bezier control points for straight line    

        # ! self being quadratic Bezier (Banana) deactivated !
        #   Banana is handled with Reference_Line 
       
        px = [0.0,  1.0]
        py = [None, None]                                       

        py[0]   = fromDict (dataDict, "p0y", 0.75)                 
        py[1]   = fromDict (dataDict, "p1y", 0.75)                 

        # create Bezier for chord reference function

        self._cr_bezier  : Bezier = Bezier (px, py)
        self._cr_bezier_u = np.linspace(0.0, 1.0, num=20)                     # default Bezier u parameter (for polyline)


    def _as_dict (self) -> dict:
        """ returns a data dict with the parameters of self"""

        d = {}
        toDict (d, "p0y",        self._cr_bezier.cpoints_y[0])
        toDict (d, "p1y",        self._cr_bezier.cpoints_y[1])
        return d


    @property 
    def cr_root (self) -> float:
        """ cr value at root - typically 0.75"""
        return self._cr_bezier.cpoints_y[0]
    
    def set_cr_root (self, aVal : float):
        px, _ = self._cr_bezier.cpoints[0]
        py    = clip (aVal, 0.0, 1.0)
        self._cr_bezier.set_cpoint (0, px, py)

    @property 
    def cr_tip (self) -> float:
        """ cr value at root - typically 0.75"""
        return self._cr_bezier.cpoints_y[-1]
    
    def set_cr_tip (self, aVal : float):
        px, _ = self._cr_bezier.cpoints[-1]
        py    = clip (aVal, 0.0, 1.0)
        self._cr_bezier.set_cpoint (-1, px, py)



    def at (self, xn: float | Array | list, fast=True) -> float | Array:
        """ 
        Chord reference function - returns cr at xn
            e.g. cr = 0.8 means 80% of chord is towards le and 20% towards te
                from a horizontal reference 
            Higher Precision is achieved with interpolation of the curve (fast=False) 
        """

        return self._cr_bezier.eval_y_on_x (xn, fast=fast) 


    def polyline (self) -> tuple [Array, Array]:
        """
        chord reference as polyline of cr 
        """
        xn, cr = self._cr_bezier.eval(self._cr_bezier_u) 
        return np.array(xn), np.array(cr) 


    def bezier_as_jpoints (self)  -> list[JPoint]:
        """ 
        chord reference Bezier control points as JPoints with limits and fixed property
            - in normed coordinates 
        """
        jpoints = []
        n = len (self._cr_bezier.cpoints)

        for i, point in enumerate(self._cr_bezier.cpoints):

            jpoint = JPoint (point)           

            if i == 0:                                      
                jpoint.set_x_limits ((0,0))
                jpoint.set_y_limits ((0,1))
                jpoint.set_name ('Root')
            elif i == (n-1):                                    
                jpoint.set_x_limits ((1,1))
                jpoint.set_y_limits ((0,1))
                jpoint.set_name ('Tip')
            elif i == 1:                                     
                jpoint.set_x_limits ((0,1))
                jpoint.set_y_limits ((0,2))
                jpoint.set_name ("Banana")
            jpoints.append(jpoint)

        return jpoints


    def bezier_from_jpoints (self, jpoints : list[JPoint]): 
        """ 
        set chord reference Bezier control points from JPoints   
        """

        px, py = [], []
        for jpoint in jpoints:
            px.append(jpoint.x )
            py.append(jpoint.y)

        # update bezier 
        self._cr_bezier.set_cpoints (px, py)





#-------------------------------------------------------------------------------
# Normalized Reference line 
#-------------------------------------------------------------------------------


class N_Reference_Line_Abstract:
    """
    Normalized reference line defining the chordwise offset along the span.

    The span position xn is normalized by half span, and the returned offset
    yn is normalized by root chord. A straight, unbent reference line has
    zero offset; planform scaling and sweep are applied separately.
    """

    is_bezier: bool = False
    is_polyline: bool = False


    def _as_dict (self) -> dict:
        """Return the representation to save with the planform."""
        raise NotImplementedError


    def at (self, xn: float | Array | list, fast=True) -> float | Array:
        """Return the normalized chordwise offset at one or more positions."""
        raise NotImplementedError


    def polyline (self) -> Polyline:
        """Return normalized coordinates for displaying the reference line."""
        raise NotImplementedError


    def is_straight_line (self) -> bool:
        """Return whether the reference line is straight."""
        raise NotImplementedError


    def _on_section_changed (self, section: WingSection):
        """React to section removal or changes affecting point eligibility."""



class N_Reference_Line_Bezier (N_Reference_Line_Abstract):
    """
    Bezier reference line for bending a planform smoothly along the span.

    Root and tip are fixed at zero offset. Two control points describe the
    straight default; additional control points allow a "banana" shape.
    """

    is_bezier = True

    def __init__(self, dataDict: dict | None = None):
        """Load Bezier control points, including the legacy banana format."""

        px = [0.0, 1.0]
        py = [0.0, 0.0]                                       

        # Version 3 stored one optional banana point instead of point arrays.

        banana_p1y = fromDict (dataDict, "banana_p1y", None)  
        banana_p1x = fromDict (dataDict, "banana_p1x", 0.0)
        if banana_p1y: 
            px.insert(1, banana_p1x)
            py.insert(1, banana_p1y)

        px    = fromDict (dataDict, "px", px)              
        py    = fromDict (dataDict, "py", py)

        self._ref_bezier  : Bezier = Bezier (px, py)
        self._ref_bezier_u = np.linspace(0.0, 1.0, num=50)


    @override
    def _as_dict (self) -> dict:
        """Return the existing px/py control-point representation."""

        d = {}
        toDict (d, "px", self._ref_bezier.cpoints_x)
        toDict (d, "py", self._ref_bezier.cpoints_y)
        return d


    @override
    def at (self, xn: float | Array | list, fast=True) -> float | Array:
        """
        Return normalized chordwise offsets at normalized span positions.

        For a curved reference line, fast=False requests the more accurate
        Bezier evaluation. The straight default always has zero offset.
        """
        if isinstance (xn, float) or isinstance (xn, int):
            if self._ref_bezier.ncp == 2:                       # optimize straight line 
                return 0.0 
            else: 
                return self._ref_bezier.eval_y_on_x (xn, fast=fast) 
        else:
            xn = np.asarray (xn, dtype=float)
            if not self.is_banana:
                return np.zeros_like (xn)
            return self._ref_bezier.eval_y_on_x (xn, fast=fast)


    @override
    def is_straight_line (self) -> bool:
        """Return whether all control points lie nearly on the endpoint line."""

        px = self._ref_bezier.cpoints_x
        py = self._ref_bezier.cpoints_y
        for px_i, py_i in zip (px[1:-1], py[1:-1]):
            py_line = interpolate (px[0], px[-1], py[0], py[-1], px_i)
            if not isclose (py_i, py_line, abs_tol=0.005):
                return False
        return True


    @property
    def is_banana (self) -> bool:
        """Return whether the Bezier has additional banana control points."""
        return self._ref_bezier.ncp > 2


    def set_is_banana (self, aBool: bool):
        """Add a middle control point, or remove all intermediate points."""
        px = self._ref_bezier.cpoints_x
        py = self._ref_bezier.cpoints_y

        if len(px) > 2 and aBool == False:

            # remove control point in the middle -> straight line 
            px = [px[0], px[-1]]
            py = [py[0], py[-1]]

            self._ref_bezier.set_cpoints (px, py)

        elif len(px) == 2 and aBool == True:

            # add control point in the middle 
            px_new = 0.5
            py_new = interpolate (px[0], px[1], py[0], py[1], px_new)
            points = self._ref_bezier.cpoints
            points.insert (1, (px_new, py_new))
            self._ref_bezier.set_cpoints (points)


    @override
    def polyline (self) -> Polyline:
        """Return a sampled Bezier or the two endpoints of the straight line."""

        if self.is_banana:
            xn, yr = self._ref_bezier.eval(self._ref_bezier_u) 
        else:
            xn = [0.0, 1.0]
            yr = [0.0, 0.0]

        return np.array(xn), np.array(yr) 


    def jpoints (self)  -> list[JPoint]:
        """ 
        Return normalized Bezier control points with editing limits and labels.
        Root and tip are fixed; intermediate points can move in both axes.
        """
        jpoints = []
        n = len (self._ref_bezier.cpoints)

        for i, point in enumerate(self._ref_bezier.cpoints):

            jpoint = JPoint (point)           

            if i == 0:                                      
                jpoint.set_fixed (True)
                jpoint.set_name ('Root')
            elif i == (n-1):                                    
                jpoint.set_fixed (True)
                jpoint.set_name ('Tip')
            else:                                     
                jpoint.set_x_limits ((0,1))
                jpoint.set_y_limits ((-2,2))
                jpoint.set_name (f"Banana {i}")
            jpoints.append(jpoint)

        return jpoints


    def bezier_from_jpoints (self, jpoints : list[JPoint]): 
        """Replace the Bezier control points with normalized editing points."""

        px, py = [], []
        for jpoint in jpoints:
            px.append(jpoint.x )
            py.append(jpoint.y)

        self._ref_bezier.set_cpoints (px, py)




class N_Reference_Line_Polyline (N_Reference_Line_Abstract):
    """
    Piecewise-linear reference line for a section-defined planform.

    Each intermediate point owns its offset and refers to a chord-defining
    wing section for its span position. Root and tip remain at zero offset.
    Saved points use indices into the serialized non-panel sections.
    """

    is_polyline = True

    def __init__ (self, planform: Planform, dataDict: dict | None = None):
        """Load reference-line points against the unrepaired wing sections."""

        self._planform = planform
        self._points: dict[WingSection, float] = {}
        self._overlapping_kink_positions: set[float] = set()

        # build kink points from the provided data dictionary

        sections = self._planform.wingSections
        points = fromDict (dataDict, "points", [])
        if not isinstance (points, list):
            return
        for point in points:
            if not isinstance (point, (list, tuple)) or len(point) != 2:
                continue
            index, yn = point
            if not isinstance (index, int) or isinstance (index, bool) or not 0 <= index < len(sections):
                continue
            section = sections[index]
            if not self._is_eligible_section (section) or section in self._points \
                    or not self._is_valid_offset (yn):
                continue
            self._points[section] = float(yn)


    @override
    def _as_dict (self) -> dict:
        """Save points using indices into the serialized real-section list."""
        sections = self._planform.wingSections.without_for_panels
        indices = {section: index for index, section in enumerate(sections)}
        points = [(indices[section], yn) for section, yn in self._points.items()]
        points.sort (key=lambda point: point[0])
        return {"points": points}


    @override
    def polyline (self) -> Polyline:
        """Return span-ordered points, using the last section at overlapping positions."""

        points = [(section.xn, self._points[section]) for section in self._planform.wingSections
                  if section in self._points]
        points.sort (key=lambda point: point[0])
        xn, yn = [0.0], [0.0]
        overlaps = set()
        for x, y in points:
            if x == xn[-1]:
                overlaps.add (x)
                yn[-1] = y
            else:
                xn.append (x)
                yn.append (y)
        if overlaps != self._overlapping_kink_positions:
            if overlaps:
                logger.warning ("Overlapping reference-line kinks at xn=%s; using the last section's offset",
                                sorted (overlaps))
            self._overlapping_kink_positions = overlaps
        xn.append (1.0)
        yn.append (0.0)
        return np.array (xn, dtype=float), np.array (yn, dtype=float)


    def jpoints (self) -> tuple[list[JPoint], list[WingSection | None]]:
        """Return normalized editing points and their corresponding sections.

        Root and tip are fixed and have no associated section. Intermediate
        points follow their section in span and may move only chordwise.
        """
        points: list[tuple[WingSection, float, float]] = []
        for section in self._planform.wingSections:
            yn = 0.0 if section.is_root_or_tip else self.point_at_section (section)
            if yn is not None:
                points.append ((section, section.xn, yn))
        points.sort (key=lambda point: point[1])

        jpoints: list[JPoint] = []
        sections: list[WingSection | None] = []
        for section, xn, yn in points:
            jpoint = JPoint ((xn, yn))
            if section.is_root_or_tip:
                jpoint.set_fixed (True)
                jpoint.set_name (section.name_short)
                sections.append (None)
            else:
                jpoint.set_x_limits ((xn, xn))
                jpoint.set_y_limits ((-2.0, 2.0))
                jpoint.set_name (f"Kink @ {section.id}")
                sections.append (section)
            jpoints.append (jpoint)
        return jpoints, sections


    @override
    def at (self, xn: float | Array | list, fast=True) -> float | Array:
        """Interpolate offsets exactly; fast is accepted for interface compatibility."""
        px, py = self.polyline ()
        value = np.interp (xn, px, py)
        return float(value) if np.isscalar(value) else value


    @override
    def is_straight_line (self) -> bool:
        """Return whether all intermediate offsets are zero."""
        _, yn = self.polyline ()
        return bool(np.all (yn == 0.0))


    @property
    def has_kinks (self) -> bool:
        """Return whether the reference line has intermediate points."""
        return bool(self._points)


    @property
    def available_kink_sections (self) -> list[WingSection]:
        """Return eligible sections without a kink, ordered from root to tip."""
        return sorted (
            (section for section in self._planform.wingSections
             if self._is_eligible_section (section) and section not in self._points),
            key=lambda section: section.xn)


    def clear_kinks (self):
        """Remove all intermediate points without changing flap groups."""
        self._points.clear ()


    def add_point (self, section: WingSection) -> bool:
        """Add a point without changing the line's shape; return whether added."""
        if not self._is_eligible_section (section) or section in self._points:
            logger.warning ("Cannot add reference-line point for section %r", section)
            return False
        self._points[section] = float(self.at (section.xn))
        if self._planform.flaps.hinge_equal_ref_line:
            self._planform.flaps.check_and_correct ()
        return True


    def point_at_section (self, section: WingSection) -> float | None:
        """Return the section's point offset, or None if it has no point."""
        return self._points.get (section)


    def displacement_from_straight (self, x: float, y: float) -> float:
        """Return the chordwise displacement in mm from the straight root-tip line.

        x and y are planform coordinates, so y may be the current position of
        a point being dragged before its new offset has been saved.
        """
        px, py = self._planform.ref_polyline ()
        straight_y = interpolate (px[0], px[-1], py[0], py[-1], x)
        return float(y - straight_y)


    def set_point (self, section: WingSection, yn: float) -> bool:
        """Set an existing point's normalized offset; return whether changed."""
        if not self._is_eligible_section (section) or section not in self._points \
                or not self._is_valid_offset (yn):
            logger.warning ("Cannot set reference-line point for section %r to %r", section, yn)
            return False
        self._points[section] = float(yn)
        return True


    def remove_point (self, section: WingSection) -> bool:
        """Remove a section's reference-line point; return whether removed."""
        if section not in self._points:
            logger.warning ("Cannot remove reference-line point for section %r", section)
            return False
        del self._points[section]
        return True


    def _is_eligible_section (self, section: WingSection) -> bool:
        """Return whether a section can support a reference-line point."""
        return (section in self._planform.wingSections and section.defines_cn
                and not section.is_root_or_tip and not section.is_for_panels)


    @staticmethod
    def _is_valid_offset (yn: float) -> bool:
        """Return whether a normalized offset is finite."""
        return not isinstance (yn, bool) and isinstance (yn, (int, float)) and bool(np.isfinite (yn))


    @override
    def _on_section_changed (self, section: WingSection):
        """Remove a point if its section is removed or no longer eligible."""
        if not self._is_eligible_section (section):
            self._points.pop (section, None)




#-------------------------------------------------------------------------------
# Normalized chord    
#-------------------------------------------------------------------------------


class N_Distrib_Abstract: 
    """ 
    Abstract super class - defines the normalized chord distribution  

    Wing
        |-- Planform
            |-- Norm_Planform
                |-- Norm_Chord
    """

    name            = "Abstract"
    isBezier        = False
    isTrapezoidal   = False
    isElliptical    = False

    chord_defined_by_sections = False                               # e.g trapezoid


    def __init__(self):
        """main constructor

        Args:       
            dataDict: the initial dataDict for self 
        """

        logger.info (str(self)  + ' created')


    def __repr__(self) -> str:
        return f"<{type(self).__name__}>"


    def _as_dict (self) -> dict:
        """ returns a data dict with the parameters of self"""

        d = {}
        toDict (d, "chord_style", self.__class__.name)
        return d


    def transform_norm (self, xn : float|Array|list, yn : float|Array|list) -> ...:
        """ 
        Transforms normalized coordinates into self coordinates
            --> do nothing - dummy for interface
        """
        return xn, yn


    def at (self, xn: float | Array | list, fast=True) -> float | Array:
        """ main chord function - to be overridden

        Args:
            xn: normalized x position or positions
            fast: use cached approximation where supported
        Returns:
            cn: normalized chord or chords
        """
        raise NotImplementedError


    def xn_at (self, cn: float) -> float:
        """ 
        returns xn at normed chord xn - to be overridden
        """
        raise NotImplementedError


    @property
    def at_tip (self, ) -> float:
        """ returns normalized chord at tip """
        return self.at (1.0)


    def set_cn_tip (self, aVal : float):
        """ set normed chord at tip (only for Bezier chord distribution) """   
        # to be overridden if it is supported by subclass
        pass      


    def polyline (self) -> Polyline:
        """ 
        Normalized polyline of chord along xn
            At root it is: cn [0] = 1.0 and cnn[0] = 0.0

        Returns:
            xn: normalized x coordinates
            cn: normalized chord
        """
        raise NotImplementedError



class N_Distrib_Bezier (N_Distrib_Abstract): 
    """ 
    Bezier based normalized chord distribution allowing > 4 control points 
        and straight line chord distribution at root  
    """

    name            = "Bezier"
    isBezier        = True
    isTemplate      = True

    description = "Chord based on a Bezier curve function,\n" + \
                  "allowing multi control points "

    # is the chord distribution defined by wing section or vice versa - overwrite 
    chord_defined_by_sections = False          # e.g trapezoid


    def __init__(self, dataDict: dict = None):
        super().__init__()
        """
        Main constructor

        Args:       
            myWing: parent self belongs to 
            dataDict: data dict having parameters for self . Defaults to None.
        """

        # init Cubic Bezier for chord distribution 
       
        px = [0.0, 0.5, 1.0,  1.0]
        py = [1.0, 1.0, 0.8, 0.05]     

        # Compatibility 2.0: from dict only the variable point coordinates of Bezier

        px[1]   = fromDict (dataDict, "p1x", px[1])             # root tangent 
        py[1]   = fromDict (dataDict, "p1y", py[1])
        py[2]   = fromDict (dataDict, "p2y", py[2])             # nearly elliptic
        py[3]   = fromDict (dataDict, "p3y", py[3])             # defines tip chord 


        # from dict control coordinates of Bezier

        px    = fromDict (dataDict, "px", px)              
        py    = fromDict (dataDict, "py", py)

        self._bezier = Bezier (px, py)
        self._u = np.linspace(0.0, 1.0, num=100)                # default Bezier u parameter


    @property
    def bezier (self) -> Bezier:
        """ the Bezier curve of the chord distribution (xn, cn)"""
        return self._bezier


    def _as_dict (self) -> dict:
        """ returns a data dict with the parameters of self"""

        d = super()._as_dict()
        toDict (d, "px", np.round(self._bezier.cpoints_x, 6).tolist())
        toDict (d, "py", np.round(self._bezier.cpoints_y, 6).tolist())

        return d


    def at (self, xn: float | Array | list, fast=True) -> float | Array:
        """ 
        Main chord function - returns cn at xn
            Normally a linear interpolation is done for fast evaluation (fast=True). 
            Higher Precision is achieved with interpolation of the curve (fast=False) 
        """

        xn_bezier_start = self._bezier.cpoints_x[0]

        # xn either on straight line or on Bezier 
                           
        if np.isscalar (xn):
            if xn < xn_bezier_start:
                xn_line, cn_line = self.line_from_root ()
                cn = round (np.interp(xn, xn_line, cn_line),10)
            else:
                cn = round (self._bezier.eval_y_on_x (xn, fast=fast),10)
            return cn

        xn_values = np.asarray (xn, dtype=float)
        root_mask = xn_values < xn_bezier_start
        cn = np.empty_like (xn_values)
        if np.any (root_mask):
            xn_line, cn_line = self.line_from_root ()
            if len (xn_line):
                cn[root_mask] = np.interp (xn_values[root_mask], xn_line, cn_line)
            else:
                cn[root_mask] = self._bezier.cpoints_y[0]
        if np.any (~root_mask):
            cn[~root_mask] = self._bezier.eval_y_on_x (xn_values[~root_mask], fast=fast)

        return np.round (cn, 10)
    

    def xn_at (self, cn: float, fast=True) -> float:
        """ 
        returns xn at normed chord cn
            Normally a linear interpolation is done for fast evaluation (fast=True). 
            Higher Precision is achieved with interpolation of the curve (fast=False) 
        """

        # sanity check 

        if cn > 1.0: 
            logger.warning (f"{self} cn={cn:.3f} clipped")
            return 0.0  
        elif cn < self._bezier.cpoints_y [-1]:
            logger.warning (f"{self} cn={cn:.3f} clipped")
            return 1.0

        # cn either on straight line or on Bezier 

        cn_bezier_start = self._bezier.cpoints_y[0]

        if cn > cn_bezier_start:         
            xn_line, cn_line = self.line_from_root ()
            xn = round (np.interp(cn, cn_line, xn_line),10)
        else:    
            xn = round (self._bezier.eval_x_on_y (cn, fast=fast), 10)

        return xn

    @override
    def set_cn_tip (self, aVal : float):
        """ set normed chord at tip via Bezier curve """   

        # set Bezier tip control point 
        px, _ = self._bezier.cpoints[-1]
        py    = clip (aVal,0.01,0.9)
        self._bezier.set_cpoint (-1, px, py)

        # ensure y tip tangent control point is > y tip 
        tx, ty = self._bezier.cpoints[-2]
        if ty < py:
            ty = py * 1.01
            self._bezier.set_cpoint (-2, tx, ty)


    def polyline (self) -> Polyline:
        """ 
        Normalized polyline of chord along xn
            At root it is: cn [0] = 1.0  

        Returns:
            xn: normalized x coordinates
            cn: normalized chord
        """
        xn_line, cn_line = self.line_from_root (npoints=20)
        xn_bez,  cn_bez  = self._bezier.eval(self._u) 

        xn = np.append (xn_line, xn_bez)
        cn = np.append (cn_line, cn_bez)

        return np.round(xn,10), np.round(cn,10) 


    def line_from_root (self, npoints=2) -> Polyline:
        """ 
        If Bezier is not starting at root return straight line upto bezier
            npoints can be > 2 to get a curve for polyline (when ref line is banana)

        Returns:
            xn: normalized x coordinates
            cn: normalized chord
        """

        xn_bezier_start = self._bezier.cpoints_x[0]
                                                
        if xn_bezier_start == 0.0:
            xn = np.empty(0)
            cn = np.empty(0)
        else:
            xn = np.linspace (0.0, xn_bezier_start, npoints)
            cn = np.linspace (1.0, self._bezier.cpoints_y[0], npoints)
        return xn, cn


    def bezier_as_jpoints (self, transform_fn = None) -> list[JPoint]: 
        """ 
        Bezier control points as JPoints with limits and fixed property
            - in normed coordinates x..1, y..1
            - transform_fn will transform jpoint to new coordinates 
        """

        jpoints = []
        n = len(self._bezier.cpoints)

        for i, point in enumerate(self._bezier.cpoints):

            jpoint = JPoint (point)   

            if i == 0:                                      # root 
                jpoint.set_x_limits ((0,0.9))
                jpoint.set_y_limits ((0.1,1.0))
                jpoint.set_name ('Bezier Start') 
            elif i == 1:                                    # root tangent
                jpoint.set_x_limits ((0,1))
                jpoint.set_y_limits ((0,1))
                jpoint.set_name ('Start Tangent') 
            elif i == n-2:                                  # tip tangent
                jpoint.set_x_limits ((1,1))
                jpoint.set_y_limits ((0.05,1))
                jpoint.set_name ('End Tangent') 
            elif i == n-1:                                  # tip
                jpoint.set_x_limits ((1,1))
                jpoint.set_y_limits ((0.01,0.9))
                jpoint.set_name ('Tip Chord') 
            else:
                jpoint.set_x_limits ((-0.5,1.5))
                jpoint.set_y_limits ((0.01,1.0))
                jpoint.set_name (f'Free {i}') 

            jpoints.append(jpoint.as_transformed (transform_fn))

        return jpoints


    def bezier_from_jpoints (self, jpoints : list[JPoint], transform_fn = None): 
        """ 
        set Bezier control points from JPoints
            - transform_fn will transform jpoint coordinates prior to setting Bezier
        """

        px, py = [], []
        for i, jpoint in enumerate (jpoints):
            jpoint_trans = jpoint.as_transformed (transform_fn)

            if i == 0 and isclose (jpoint_trans.x, 0.0, abs_tol= 0.005):
                xn = 0.0 
                yn = 1.0 
            elif isclose (jpoint_trans.x, 1.0, abs_tol= 0.005):
                xn = 1.0
                yn = jpoint_trans.y
            else:
                xn = jpoint_trans.x
                yn = jpoint_trans.y

            px.append(xn)
            py.append(yn)

        self._bezier.set_cpoints (px, py)



class N_Distrib_Trapezoid (N_Distrib_Abstract):
    """ 
    Trapezoidal chord based on wing section 
    """

    name            = "Trapezoid"
    isTrapezoidal   = True

    description     = "Chord defined by its wing sections,\n" + \
                      "which have the attribute 'Defines planform'" 

    # is the chord defined by wing section or vice versa - overwrite 
    chord_defined_by_sections = True          # e.g trapezoid


    def __init__(self, planform : 'Planform'):
        """
        Create new chord distribution 

        Args:       
            planform: parent self belongs to - Trapezoidal need the wing sections
            dataDict: dictionary with parameters for self 
        """

        self._planform = planform 

        super().__init__ ()


    def polyline (self, npoints = 2) -> Polyline:
        """ 
        Normalized polyline of chord along xn (root cn[0]=1.0)
           
        Arguments:
            npoints:    number of points of one line segment

        Returns:
            xn: normalized x coordinates
            cn: normalized chord
        """

        # get the sections which define the chord 

        sections =[]
        section : WingSection
        for section in self._planform.wingSections:
            if section.is_xn_cn_fix:
                sections.append(section)

        # collect their position and length 
                
        xn, cn = np.zeros(0), np.zeros(0)

        sec : WingSection
        for isec, sec in enumerate (sections [:-1]):
            next_sec : WingSection = sections [isec+1]
            xn_sec = np.linspace (sec.xn, next_sec.xn, npoints) 
            cn_sec = np.linspace (sec.cn, next_sec.cn, npoints) 
            xn = np.append(xn, xn_sec)
            cn = np.append(cn, cn_sec)
        return np.round(xn,10), np.round(cn,10) 


    def at (self, xn: float | Array | list, fast=True) -> float | Array:
        """ 
        Main chord function - returns cn at xn
        """

        xn_arr, cn_arr = self.polyline()
        cn = np.interp(xn, xn_arr, cn_arr)                      # linear interpolation in polyline

        return round (cn,10) if np.isscalar (cn) else np.round (cn,10)


    def xn_at (self, cn: float, fast=True) -> float:
        """ 
        returns xn at normed chord cn
        """
        xn_arr, cn_arr = self.polyline()

        # as cn is decreasing along xn the array must be reversed to use np.interp
        xn_arr = np.flip (xn_arr)
        cn_arr = np.flip (cn_arr)

        xn = np.interp(cn, cn_arr, xn_arr)                      # linear interpolation in polyline

        return round (xn,10) 



class N_Distrib_Elliptical (N_Distrib_Abstract):
    """ 
    Chord based on a pure elliptical function, which can be used as a reference  
        As x,y are normed to 1 the function represents a circle 
    """

    name            = "Elliptical"
    description     = "Chord being pure elliptical"

    isElliptical    = True 


    def at (self, xn: float | Array | list, fast=True) -> float | Array:
        """ 
        Main chord function - returns cn at xn
        """
        if np.isscalar (xn):
            xn = clip(xn, 0.0, 1.0)
        else:
            xn = np.clip (np.asarray (xn, dtype=float), 0.0, 1.0)
        cn = np.sqrt(1.0 - (xn ** 2))                       # Pythagoras
        return round (cn,10) if np.isscalar (cn) else np.round (cn,10)


    def xn_at (self, cn: float, fast=True) -> float:
        """ 
        returns xn at normed chord cn
        """
        cn = clip(cn, 0.0, 1.0) 
        xn = np.sqrt(1.0 - (cn ** 2))                       # Pythagoras
        return round (xn,10) 


    def polyline (self) -> Polyline:
        """ 
        Normalized polyline of elliptical chord along xn 0..1
            At root it is: cn [0]  = 1.0  
            At tip  it is: cn [-1] = 0.0  

        Returns:
            xn: normalized x coordinates
            cn: normalized chord
        """
        alphas = np.linspace (1.0, 0.0, 50)
        alphas = (1.0 - alphas ** 2) * np.pi / 2
        xn = np.sin (alphas)
        cn = np.cos (alphas)

        return np.round(xn,10), np.round(cn,10) 



#-------------------------------------------------------------------------------
# WingSection and WingSections
#-------------------------------------------------------------------------------


class WingSection : 
    """ 
    Wing section in planform

    A section has (normally) either 
        - a fixed position xn (like root or tip section) 
        - a fixed chord cn    

    A section may have an explicit twist and dihedral.
    """

    MAX_TWIST    = 10.0
    MAX_DIHEDRAL = 60.0

    def __init__(self, planform : 'Planform', dataDict: dict = None):
        super().__init__()
        """
        Main constructor

        Args:       
            dataDict: data dict having parameters for self . Defaults to None.
        """

        self._planform    = planform

        self._xn            = fromDict (dataDict, "xn", None)               # xn position
        self._cn            = fromDict (dataDict, "cn", None)               # cn chord  
        self._defines_cn    = fromDict (dataDict, "defines_cn", False)      # section must have cn and xn 
        self._hinge_cn      = fromDict (dataDict, "hinge_cn", None)         # hinge chord position 
        self._flap_group    = fromDict (dataDict, "flap_group", 1)          # flap group (starting here) 
        self._is_for_panels = fromDict (dataDict, "is_for_panels", False)   # extra section for paneling


        # sanity

        if self._xn is None and self._cn is None:
            raise ValueError (f"{self} init - either xn or cn is missing")

        if self._xn is not None: 
            self._xn = clip (self._xn, 0.0, 1.0)
            self._xn = round (self._xn, 10)
        if self._cn is not None: 
            self._cn = clip (self._cn, 0.0, 1.0)
            self._cn = round (self._cn, 10)

        self._twist: float | None = 0.0 if self.is_root else None
        if not self.is_root:
            twist = fromDict (dataDict, "twist", None)
            self.set_twist (float (twist) if twist is not None else None)

        self._dihedral: float | None = 0.0 if self.is_root else None        # tip has no dihedral
        if not self.is_tip:
            dihedral = fromDict (dataDict, "dihedral", None)
            self.set_dihedral (float (dihedral) if dihedral is not None else None)

        # sanity root and tip  

        if self._planform.chord_defined_by_sections:

            # ... trapezoid planform: section may have both which will define planform  

            if self.is_tip:
                if self._cn is None:
                    self._cn = 0.25                                         # take default 
                self._defines_cn = True
            elif self.is_root:
                self._cn = 1.0
                self._defines_cn = True
            else:
                self._defines_cn = self._xn is not None and self._cn is not None
        else: 
    
            # ... bezier: either xn or cn

            self._defines_cn = False 
            # sanity 
            if self._xn is not None:
                self._cn = None 
            if self._xn is None and self._cn is None: 
                raise ValueError ("corrupted wing section data")  

        # create airfoil and load if exist 

        self._airfoil = None
        self._airfoil_file_missing : str | None = None

        airfoil_file = fromDict (dataDict, "airfoil", "")
        airfoil_file = str (airfoil_file) if airfoil_file else None
        file = self.get_airfoil_file (pathFileName = airfoil_file, workingDir=self.workingDir)
        self.set_airfoil_by_file (file)                # ensure normalized (copied to airfoils dir if needed)

        # file not found - replaced by an example (root, tip) or strak airfoil
        if airfoil_file and not os.path.isfile (self._airfoil_path_abs (airfoil_file, self.workingDir)):
            self._airfoil_file_missing = airfoil_file

        self._strak_info: tuple[Airfoil, Airfoil, float] | None = None


    def __repr__(self) -> str:

        if (self._xn != None):
            info = f"xn={self._xn}"
        elif (self._cn != None):
            info = f"cn={self._cn:.2f}" 
        else:
            info = ''
        info += " (for panels)" if self.is_for_panels else ""
        return f"<{type(self).__name__} {info}>"


    def _as_dict (self) -> dict:
        """ returns a data dict with the parameters of self"""

        d = {}
        toDict (d, "xn",            self._xn)
        toDict (d, "cn",            self._cn)
        toDict (d, "defines_cn",    self._defines_cn if self._defines_cn else None)
        toDict (d, "hinge_cn",      self._hinge_cn)
        toDict (d, "flap_group",    self.flap_group)
        if self.defines_twist and not self.is_root:
            toDict (d, "twist", self._twist)
        if self.defines_dihedral:
            toDict (d, "dihedral", self._dihedral)
        if self.is_for_panels:
            toDict (d, "is_for_panels", self.is_for_panels)

        if self.defines_airfoil:
            airfoil_path = Path(self.airfoil.pathFileName_abs)
            if not self.airfoil.isExample and airfoil_path.is_file():
                # replace with airfoils_dir variable if airfoil is in airfoils dir of wing
                airfoil_dir = Path(self._planform.wing.airfoils_dir)
                if Path(self.airfoil.pathName_abs).samefile(airfoil_dir):
                    pathFileName = f"{self._planform.wing.VAR_AIRFOILS_DIR}/{self.airfoil.fileName}"
                else:
                    # Store a relative path only when it stays within the working directory.
                    airfoil_path = airfoil_path.resolve(strict=False)
                    working_dir = self._planform.wing.workingDir_path
                    try:
                        pathFileName = airfoil_path.relative_to(working_dir).as_posix()
                    except ValueError:
                        pathFileName = airfoil_path.as_posix()
                toDict (d, "airfoil",    pathFileName)
        return d


    @property
    def workingDir (self) -> str:
       """ current working directory""" 
       return self._planform.workingDir 


    def get_airfoil_file (self, pathFileName : str|None= None, workingDir=None) -> str | None:
        """
        check if airfoil pathFileName exists 
            - if exists return its absolute path
            - if not and self isRoot or isTip create example airfoil file and return its path
            - if not root or tip return None for strak airfoil
        """

        airfoils_dir = self._planform._wing.airfoils_dir

        # pathFileName either absolute or relative to working dir
        if pathFileName:
            pathFileName_abs = self._airfoil_path_abs (pathFileName, workingDir)
            if os.path.isfile (pathFileName_abs):
                return pathFileName_abs
            else:
                logger.warning (f"{self} airfoil file {pathFileName_abs} not found")

        # create example airfoil if root or tip
        if self.is_root: 
            example_airfoil = Root_Example (workingDir=airfoils_dir)
        elif self.is_tip:
            example_airfoil = Tip_Example (workingDir=airfoils_dir)
        else:
            return None                                 # will be strak airfoil 

        # save to tmp_dir 
        if not os.path.isfile(example_airfoil.pathFileName_abs):
            example_airfoil.save()
            logger.debug (f"{self} save airfoil {example_airfoil.fileName} to {airfoils_dir}")

        return example_airfoil.pathFileName_abs


    def _airfoil_path_abs (self, pathFileName : str, workingDir=None) -> str:
        """ absolute path of an airfoil file given absolute, relative to working dir or with airfoils dir variable """

        wing = self._planform.wing
        if wing.VAR_AIRFOILS_DIR in pathFileName:
            pathFileName = pathFileName.replace (wing.VAR_AIRFOILS_DIR, wing.airfoils_dir)

        if os.path.isabs (pathFileName):
            return pathFileName
        if workingDir is None or not os.path.isdir (workingDir):
            raise ValueError (f"{self} working dir {workingDir} does not exist")
        return os.path.join (workingDir, pathFileName)


    @property 
    def airfoil (self) -> Airfoil:
        """ airfoil of wing section"""
        return self._airfoil
    

    def set_airfoil (self, airfoil : Airfoil | None):
        """ 
        set airfoil - ! no checks ! - use get_airfoil_file prior to this method
        """
        
        if isinstance (airfoil, Airfoil) or airfoil is None:
            self._airfoil = airfoil
            self._strak_info = None
            self._airfoil_file_missing = None
        else:
            raise TypeError (f"{self} set_airfoil - invalid airfoil type {type(airfoil)}")

    @property
    def airfoil_file_missing (self) -> str | None:
        """ airfoil file of the .pc2 file which wasn't found on load - replaced by an example or strak airfoil """
        return self._airfoil_file_missing


    @property
    def defines_airfoil (self) -> bool:
        """ return True if the wing section defines its airfoil """
        return self.airfoil is not None and not self.airfoil.isBlendAirfoil


    def set_strak_airfoil (self):
        """ set airfoil of self as a strak (dummy) airfoil """

        airfoil = Airfoil (name=self._planform.wing.STRAK_AIRFOIL_NAME, geometry=GEO_BASIC)
        airfoil.set_isBlendAirfoil (True)

        self.set_airfoil (airfoil)


    def set_airfoil_by_file (self, pathFileName_abs : str|None):
        """ 
        set new airfoil by path - the airfoil file is always copied into airfoils_dir of wing
            - if pathFileName_abs is None - current airfoil will be a strak airfoil

        Args:
            pathFileName_abs:  absolute path of airfoil file to be set
        """

        # strak airfoil 
        if pathFileName_abs is None:
            self.set_strak_airfoil ()
            return 

        # sanity - file must exist
        source_file = Path (pathFileName_abs)
        if not source_file.is_file():
            raise FileNotFoundError (f"{self} airfoil file {pathFileName_abs} not found")

        fileName = source_file.name

        airfoils_dir = Path (self._planform.wing.airfoils_dir)
        target_file  = airfoils_dir / fileName

        # always copy (an existing file could be an outdated version) - except self is already the file in airfoils dir
        if not (target_file.exists() and target_file.samefile (source_file)):
            airfoils_dir.mkdir (parents=True, exist_ok=True)

            # remove old polars of a former version of the airfoil
            Worker.remove_polarDir (str(target_file))

            shutil.copy2 (source_file, target_file)
            logger.info (f"{self} copied airfoil {fileName} to {airfoils_dir}")

        airfoil = Airfoil.onFileType (pathFileName=str(target_file), geometry=GEO_BASIC)
        airfoil.load()

        # ensure airfoil is normalized (for strak) - if not create tmp airfoil 
        if not airfoil.isNormalized:
            airfoil.normalize(mod_string='_norm')
            logger.debug (f"{self} normalize airfoil {airfoil.fileName}")
            airfoil.save()

        self.set_airfoil (airfoil)


    @property
    def airfoil_nick_name (self) -> str:
        """ short nick name of airfoil"""
        prefix = self._planform.wing.airfoil_nick_prefix
        base   = self._planform.wing.airfoil_nick_base
        my_num = round(base * self.cn, 0)
        return f"{prefix}{int(my_num)}"

    @property
    def is_root (self) -> bool:
        """ True if self is root section"""
        return self._xn == 0.0 

    @property
    def is_tip (self) -> bool:
        """ True if self is tip section"""
        return self._xn == 1.0 

    @property
    def is_root_or_tip (self) -> bool:
        """ True if self is tip section"""
        return self.is_root or self.is_tip

    @property
    def xn (self) -> float:
        """ 
        xn position of self. If self is based on cn, the position will be evaluated from the planform
        """
        if self._xn is None:
            return self._planform.xn_at_cn (self.cn, fast=False)
        else: 
            return self._xn
        
    def set_xn (self, aVal: float):
        """ set new position - will switch self defined 'by pos' """

        if self.is_root_or_tip: 
            return
        if aVal is None:
            self._xn = None
        else:  
            xn_min, xn_max = self._planform.wingSections.xn_cn_limits_of (self) [0]
            aVal = clip (aVal, xn_min, xn_max)
            self._xn = round(aVal,10)

        if not self.defines_cn and self.is_xn_fix:                  # reset cn 
            self._cn = None 
        else:                                                       # trapezoid must have both
            if self._xn is None: self._xn = round(self.xn,10)           
            if self._cn is None: self._cn = round(self.cn,10) 

        self.set_is_for_panels (False) 


    @property
    def x (self) -> float:
        """
        x position of self. If self is based on cn, the position will be evaluated from the planform
        """
        return round(self.xn * self._planform.span, 6)
    
    def set_x (self, aVal: float):
        """ set new position - will switch self defined 'by pos' """
        self.set_xn (aVal / self._planform.span)


    @property
    def cn (self) -> float:
        """ 
        chord cn of self. If self is based on xn, the chord will be evaluated from the planform
        """
        if self._cn is None:
            return self._planform.cn_at (self.xn, fast=False, normed=True)
        else: 
            return self._cn

    def set_cn (self, aVal):
        """ set new chord - will switch self defined 'by chord' """

        if self.is_root: return                                     # root is always 1.0 

        if aVal is None:
            self._cn = None
        elif self.is_tip and not self.defines_cn:                   # set tip chord via Bezier
            self._planform.set_cn_tip (aVal)
        else:                                                       # normal case
            cn_min, cn_max = self._planform.wingSections.xn_cn_limits_of (self) [1]
            aVal = clip (aVal, cn_min, cn_max)
            self._cn = round(aVal,10)

        if not self.defines_cn: 
            if self.is_cn_fix:                                      # reset xn 
                self._xn = None 
        else:                                                       # trapezoid must have both
            if self._xn is None: self._xn = round(self.xn,10)           
            if self._cn is None: self._cn = round(self.cn,10) 


    @property
    def c (self) -> float:
        """
        chord of self. If self is based on cn, the position will be evaluated from the planform
        """
        return self.cn * self._planform.chord_root

    def set_c (self, aVal: float):
        """ set new chord - will switch self defined 'by chord' """
        self.set_cn (aVal / self._planform.chord_root)


    @property
    def twist (self) -> float:
        """ 
        Return defined or spanwise interpolated twist in degrees.

        Section twist is measured in degrees relative to the root.
        Root always defines twist, fixed at zero.
        Other sections interpolate between defining sections - outboard of the last
        defining section the twist is constant - unless they store
        an explicit twist, including zero.
        """
        if self.is_root:
            return 0.0
        if self._twist is not None:
            return self._twist

        return round(self._planform.wingSections.twist_at (self.x), 1)


    def set_twist (self, aVal: float | None) -> None:
        """ Set twist to one decimal within +/- MAX_TWIST; None interpolates. """
        if self.is_root:
            return
        if aVal is None:
            self._twist = None
            return
        if not isfinite (aVal):
            raise ValueError ("Wing section twist must be finite")

        self._twist = round (clip (aVal, -self.MAX_TWIST, self.MAX_TWIST), 1)


    @property
    def defines_twist (self) -> bool:
        """ True if this section defines twist, including an explicit zero. """
        return self._twist is not None


    def set_defines_twist (self, aBool: bool) -> None:
        """ Fix the current twist or interpolate; the root always defines. """
        if self.is_root:
            return
        self.set_twist (self.twist if aBool else None)


    @property
    def dihedral (self) -> float:
        """ 
        Return defined or inherited dihedral in degrees.

        The root always defines dihedral, the tip has none (0.0).
        Other sections take the dihedral of the next defining section inboard
        unless they store an explicit dihedral, including zero.
        """
        if self.is_tip:
            return 0.0
        if self._dihedral is not None:
            return self._dihedral

        return self._planform.wingSections.dihedral_at (self.x)


    def set_dihedral (self, aVal: float | None) -> None:
        """ Set dihedral to one decimal within +/- MAX_DIHEDRAL; None inherits from inboard. """
        if self.is_tip:
            return
        if aVal is None:
            if not self.is_root:
                self._dihedral = None
            return
        if not isfinite (aVal):
            raise ValueError ("Wing section dihedral must be finite")

        self._dihedral = round (clip (aVal, -self.MAX_DIHEDRAL, self.MAX_DIHEDRAL), 1)


    @property
    def defines_dihedral (self) -> bool:
        """ True if this section defines dihedral, including an explicit zero. """
        return self._dihedral is not None


    def set_defines_dihedral (self, aBool: bool) -> None:
        """ Fix the current dihedral or inherit it from inboard; root defines, tip has none. """
        if self.is_root_or_tip:
            return
        self.set_dihedral (self.dihedral if aBool else None)


    @property
    def is_cn_fix (self) -> bool:
        """ True if chord cn of self is fixed """
        return self._cn is not None

    @property
    def is_xn_fix (self) -> bool:
        """ True if position xn of self is fixed """
        return self._xn is not None

    @property
    def is_xn_cn_fix (self) -> bool:
        """ True if position xn and chord cn of self is fixed """
        return self.is_cn_fix and self.is_xn_fix 


    @property 
    def defines_cn (self) -> bool:
        """ section defines chord (e.g. trapezoidal)"""
        return self._defines_cn


    def set_defines_cn (self, aBool : bool):
        """ set section defines chord (e.g. trapezoidal)"""

        if not (self.is_root):
            # sanity - is it allowed in that planform
            if self._planform.chord_defined_by_sections:
                self._defines_cn = aBool
                if aBool: 
                    self.set_cn (self.cn)
                else: 
                    self.set_cn (None)
                self._planform._on_section_changed (self)
        return True

    @property
    def is_set_xn_allowed (self) -> bool:
        """ True if setting of xn is allowed"""
        if self.is_root_or_tip:
            return False
        else:
            return True

    @property
    def is_set_cn_allowed (self) -> bool:
        """ True if setting of cn is allowed"""
        if self.is_root:
            return False                                                # chord at root always 1.0 
        elif self.is_tip:
            return True # self._planform.chord_defined_by_sections             # for trapezoid yes 
        else: 
            return True

    @property
    def is_for_panels (self) -> bool:
        """ self is additional created for paneling"""
        return self._is_for_panels
    
    def set_is_for_panels (self, aBool : bool):
        self._is_for_panels = aBool == True 
        if self._is_for_panels:
            self._planform._on_section_changed (self)


    def index (self) -> int:
        """ index of self with wingSections"""
        try: 
            index = self._planform.wingSections.index (self)
        except ValueError:
            index = 1
        return index  

    @property
    def id (self) -> str:
        """ 
        unique id of self within planform which is 1,2,3.. for normal sections
        and 1.1, 1.2.. for additional sections for paneling
        """
        # find how many additional sections before self 
        n_main = -1
        n_add = 0
        for sec in self._planform.wingSections: 
            if not sec.is_for_panels:
                n_main += 1 
                n_add   = 0
            else:
                n_add += 1
            if sec == self:
                break

        if not self.is_for_panels:
            return f"{n_main}"  
        else:
            return f"{n_main}.{n_add}"
        

    @property
    def name_short (self) -> str:
        """ very short unique name for wing section like "7"""
        if self.is_root:
            info = "Root"
        elif self.is_tip:
            info = "Tip"
        else:
            info = self.id
        return info


    @property
    def hinge_equal_ref_line (self) -> bool:
        """ hinge is defined by reference line (convenience from flaps )"""
        return self._planform.flaps.hinge_equal_ref_line


    @property
    def hinge_cn (self) -> float:
        """ 
        relative hinge chord position cn of self
            - if no hinge position is defined, the calculated value from hinge line is taken
        """
        if self.defines_hinge and not self.hinge_equal_ref_line:
            return self._hinge_cn
        else: 
            # calculate hinge position from flap depth 
            _, rel_depth = self._planform.flaps.flap_depth_at (self.x)
            hinge_cn = 1.0 - rel_depth 
            return hinge_cn


    def set_hinge_cn (self, aVal : float):
        """ set relative hinge chord position cn of self """
        if not self.hinge_equal_ref_line:
            aVal = clip (aVal, 0.0, 1.0)
            self._hinge_cn = round (aVal,10) 

            self.set_is_for_panels (False) 


    @property
    def hinge_c (self) -> float:
        """ relative hinge chord position c of self in planform  """
        return self.hinge_cn * self.c 


    def set_hinge_c (self, aVal : float):
        """ set relative hinge chord position c of self - or remove with None or -1.0"""
        self.set_hinge_cn (aVal / self.c)


    @property
    def hinge_y (self) -> float:
        """ hinge y position in planform - if no hinge pos is defined return -1.0 """
        le_y, _ = self.le_te()
        y = le_y + self.hinge_c 
        return y


    def set_hinge_y (self, y : float):
        """ set hinge chord position cn by y value within planform"""
        le_y, _ = self.le_te () 
        hinge_c = y - le_y
        hinge_c = clip (hinge_c, 0, self.c)

        self.set_hinge_cn(0) 
        self.set_hinge_cn (hinge_c / self.c) 


    @property
    def defines_hinge (self) -> bool:
        """ True if self defines a hinge position """
        return not (self._hinge_cn is None)


    def set_defines_hinge (self, aBool):
        """ make self a hinge line definer and init hinge_cn"""
        if aBool: 
            self.set_hinge_cn (self.hinge_cn)                           # will calculate the actual value
        else: 
            self._hinge_cn = None


    def hinge_remove (self):
        """ remove a individual hinge position of self"""
        if not self.hinge_equal_ref_line:
            self._hinge_cn = None


    @property
    def flap_group (self) -> float:
        """ flap group (starting) """
        return self._flap_group if self._flap_group is not None else 1

    def set_flap_group (self, aGroup : int):
        self._flap_group = aGroup 


    @property
    def flap_cn (self) -> float:
        """  relative flap depth cn of self like 0.25 """
        return 1.0 - self.hinge_cn 
    

    def set_flap_cn (self, aVal : float):
        """ set relative hinge chord position cn of self"""
        self.set_hinge_cn (1.0 - aVal) 


    @property
    def flap_c (self) -> float:
        """ 
        flap depth c of self like 64.7 (mm) 
        """
        return (1.0 - self.hinge_cn) * self.c 


    def set_flap_c (self, aVal : float):
        """ set relative hinge chord position c of self - or remove with None or -1.0"""
        self.set_hinge_c (self.c - aVal )


    def le_te (self) -> tuple [float,float]:
        """ leading and trailing edge y coordinate """
        le_y, te_y = self._planform.le_te_at (self.x)
        return le_y, te_y


    def line (self) -> Polyline:
        """ self as a polyline x,y within planform"""

        x          = self.x
        le_y, te_y = self.le_te ()
        return np.array([x, x]), np.array([le_y, te_y])


    def line_in_chord (self) -> Polyline:
        """ self as a polyline xn,yn within normed chord """

        xn          = self.xn
        return np.array([xn, xn]), np.array([self.cn, 0.0])


    def line_in_chord_ref (self) -> Polyline:
        """ self as a polyline xn,yn within chord reference which is just y[1]=1"""

        xn          = self.xn
        return np.array([xn, xn]), np.array([0.0, 1.0])




class WingSections (list [WingSection]):
    """ 
    container (list) for wing sections of a planform
    
            |-- Planform
                |-- Norm_Chord
                |-- WingSections
                    |-- WingSection

    """

    MIN_XN_DISTANCE    = 0.005                             # minimum distance between wing sections
    MIN_CN_DIFFERENCE  = 0.001                             # minimum chord difference between wing sections


    def __init__ (self, planform: 'Planform', sectionsDict: dict = {}):
        super().__init__ ([])

        self._planform = planform

        self._strak_done = False

        # create all sections based on sections list in dataDict 
        sections : list[WingSection] = []
        for sectionDict in sectionsDict:
            sections.append(WingSection (planform, sectionDict))

        # new wing - create default sections
        if not sections:
            logger.info ('Creating example wing sections')
            sections.append(WingSection (planform, {"xn": 0.0,  "flap_group":1, "dihedral":3.0}))
            sections.append(WingSection (planform, {"xn": 0.45, "flap_group":2}))
            sections.append(WingSection (planform, {"cn": 0.65, "flap_group":2}))
            sections.append(WingSection (planform, {"cn": 0.35, "flap_group":2}))
            sections.append(WingSection (planform, {"xn": 1.0,  "flap_group":2}))

        self.extend (sections)

        logger.info (f"{self} added")


    def __repr__(self) -> str:
        # overwrite to get a nice print string 
        return f"<{type(self).__name__} n={len(self)}>"


    @property
    def workingDir (self) -> str:
        """ current working directory""" 
        return self._planform.workingDir 
  

    @property
    def is_twisted (self) -> bool:
        """True if any defining wing section has nonzero twist."""
        return any (section.twist != 0.0 for section in self if section.defines_twist)


    @property
    def is_dihedral (self) -> bool:
        """True if any defining wing section has nonzero dihedral."""
        return any (section.dihedral != 0.0 for section in self if section.defines_dihedral)


    def twist_at (self, x: float) -> float:
        """Interpolate defined section twist at span position x in mm."""
        if not isfinite (x):
            raise ValueError ("Twist position must be finite")

        sections = [section for section in self if section.defines_twist]
        twist = float (np.interp (x, [section.x for section in sections],
                                 [section.twist for section in sections]))
        return round (twist, 3)


    def dihedral_at (self, x: float) -> float:
        """Dihedral at span position x in mm - constant from the last defining section at or inboard of x."""
        if not isfinite (x):
            raise ValueError ("Dihedral position must be finite")

        dihedral = 0.0
        for section in self:
            if section.defines_dihedral and section.x <= x:
                dihedral = section._dihedral
        return dihedral


    def span_to_yz_3d (self, x: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
        """Map master-planform span positions x [mm] to physical y and z coordinates [mm]."""

        breaks, angles = self._dihedral_segments (x)

        # accumulate the segments from the root to keep the wing continuous
        lengths  = np.diff (breaks)
        y_breaks = np.concatenate (([0.0], np.cumsum (lengths * np.cos (angles))))
        z_breaks = np.concatenate (([0.0], np.cumsum (lengths * np.sin (angles))))

        return np.interp (x, breaks, y_breaks), np.interp (x, breaks, z_breaks)


    def dihedral_gamma_at (self, x: np.ndarray) -> np.ndarray:
        """Local dihedral angle [rad] at span positions x [mm] - the bisector at a break, 0 at the root."""

        breaks, angles = self._dihedral_segments (x)

        x       = np.asarray (x, dtype=float)
        i_seg   = np.clip (np.searchsorted (breaks, x, side="right") - 1, 0, len (angles) - 1)
        gamma   = angles[i_seg]

        # root is the break to the mirrored left wing - its bisector is 0
        gamma   = np.where (x == breaks[0], 0.0, gamma)
        for i in range (1, len (breaks) - 1):
            gamma = np.where (np.abs (x - breaks[i]) < 1e-6, (angles[i - 1] + angles[i]) / 2.0, gamma)
        return gamma


    def _dihedral_segments (self, x: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
        """Break positions [mm] and outboard dihedral angles [rad] - after checking x is within the wing."""

        # each defining section sets the angle of the segment outboard of it
        sections = [section for section in self if section.defines_dihedral or section.is_tip]
        breaks   = np.array ([section.x for section in sections], dtype=float)
        angles   = np.radians ([section.dihedral for section in sections[:-1]])

        x = np.asarray (x, dtype=float)
        if np.any (~np.isfinite (x)) or np.any (x < breaks[0]) or np.any (x > breaks[-1]):
            raise ValueError ("Span positions must be finite and within the wing")
        return breaks, angles


    def _as_list_of_dict (self) -> list[dict]:
        """ returns a data dict with the parameters of self"""

        self.check_n_repair ()

        section_list  = []
        section : WingSection
        for section in self: 
            if not section.is_for_panels:
                section_list.append (section._as_dict ()) 

        return section_list

    @property
    def without_for_panels (self) -> list[WingSection]:
        """ return self without extra sections for paneling"""

        return [section for section in self if not section.is_for_panels]



    def create_after (self, aSection: 'WingSection'=None, index=None, 
                      is_for_panels=False,
                      ensure_distance=False) -> 'WingSection' : 
        """
        creates and inserts a new wing section after aSection or after the section at the given index
            with a chord in the middle to the next neighbor 
            'ensure_distance' indicates whether to enforce a minimum distance between sections
            'is_for_panels' indicates an extra section created just for paneling

        Return: 
            newSection: the new wingSection
        """

        if aSection is None and index is not None:
            aSection = self[index]

        new_section = None 

        if isinstance(aSection, WingSection) and not aSection.is_tip :

            _, right_sec = self.neighbors_of (aSection)

            new_cn = (aSection.cn + right_sec.cn) / 2
            new_flap_group = aSection.flap_group 

            new_section = WingSection (self._planform, 
                                       {"cn": new_cn, 
                                        "flap_group"  :new_flap_group,
                                        "is_for_panels" : is_for_panels})

            if ensure_distance:
                new_xn = new_section.xn
                min_distance = WingSections.MIN_XN_DISTANCE
                if (right_sec.xn - new_xn < min_distance) or (new_xn - aSection.xn < min_distance):
                    return None

            self.insert (self.index(aSection) + 1, new_section)

            self.reset_strak()

        return new_section


    def create_at (self, x : float, 
                   normed=False,
                   is_for_panels=False,
                   ensure_distance=True)  -> 'WingSection': 
        """
        create and insert a new wing section at pos x 

        Args:
            x:  either x oder xn depending on 'normed' to look for 
            normed: True x value is normed xn 
            is_for_panels: indicates an extra section created just for paneling
            ensure_distance: indicates whether to enforce a minimum distance between sections
        Return: 
            newSection: the new wingSection, None if a new section couldn't be created 
        """
        if not normed:
            xn = x / self._planform.span
        else: 
            xn = x

        xn = clip (xn, 0.0, 1.0)

        # is there already a section? Return  

        tolerance = WingSections.MIN_XN_DISTANCE if ensure_distance else 0.0

        exist_sec = self.at_x (xn, tolerance=tolerance, normed=True)
        if exist_sec: return None 

        new_section = WingSection (self._planform, {"xn": xn,
                                                    "is_for_panels" : is_for_panels})
        self.insert (1,new_section)                                     # insert section somewhere

        self.check_n_repair ()                                          # re-sort

        # set flap group of new to the left neighbor 
        left_sec, _ = self.neighbors_of (new_section) 
        new_section.set_flap_group (left_sec.flap_group)

        self.reset_strak()

        return new_section


    def delete (self, aSection: 'WingSection', protect_root_tip=True) -> WingSection: 
        """  delete wing section - return new current if succeeded"""

        if aSection and not (protect_root_tip and aSection.is_root_or_tip):
            try:
                index = self.index (aSection)
            except ValueError:
                return None

            self.remove (aSection)
            self._planform._on_section_changed (aSection)

            if not aSection.is_for_panels:
                self.reset_strak()                      # reset strak if "real" wing section is deleted

                # find previous section which is not for_panels
                for sec in reversed(self[:index]):
                    if not sec.is_for_panels:
                        return sec
                logger.warning (f"{self} no previous section found after deleting {aSection}")
                return None
            else:
                # else return previous section
                return self[index-1]
        return None  


    def create_airfoil_for (self, section: WingSection,
                         pathFileName_abs : str | None):
        """ 
        Create and set airfoil for section - the file is copied into airfoils dir
            - assign polarSet to new airfoil
            - reset strak 
        """

        # create and set into section
        new_pathFileName_abs = section.get_airfoil_file (pathFileName_abs)
        section.set_airfoil_by_file (new_pathFileName_abs)

        # assign polarSet
        polar_defs = self._planform.wing.polar_definitions
        section.airfoil.set_polarSet (Polar_Set (section.airfoil, polar_def=polar_defs, 
                                                  re_scale=section.cn))

        self.reset_strak ()


    def do_strak_section (self, section: WingSection, geometry_class  = None) -> bool:
        """
        straks the airfoil of a single wing section having a Strak-Airfoil which is 
        created by blending with its real neighbors

        Args: 
            section: the wing section to be straked
            geometry_class: optional - the desired geometry of the new straked airfoil 
                            either GEO_BASIC or GEO_SPLINE
        """
        has_been_straked = False

        if not section.airfoil.isBlendAirfoil:
            section._strak_info = None
            return has_been_straked

        wing       = self._planform._wing
        polar_defs = wing.polar_definitions
        airfoil    = section.airfoil

        # get the neighbor wing sections  with real airfoils 

        left_sec, right_sec = self.neighbors_having_airfoil(section) 
        left, right = left_sec.airfoil, right_sec.airfoil

        if left_sec.airfoil.name == right_sec.airfoil.name:
            # both are the same airfoil -> dummy blend 
            blendBy = 0.0 

        elif right_sec.cn == left_sec.cn:
            # rectangular planform - no chord difference - take pos difference
            blendBy  = (section.xn - left_sec.xn) / (right_sec.xn - left_sec.xn)

        else: 
            # blend value is defined by chord relation to left and right              
            blendBy  = (section.cn - left_sec.cn) / (right_sec.cn - left_sec.cn)

        blendBy = round (blendBy,2)                             # ensure 1% steps 

        strak_info = (left, right, blendBy)

        if (section._strak_info != strak_info or
            (blendBy > 0.0 and geometry_class is not None and type (airfoil.geo) is not geometry_class)):

            if blendBy > 0.0:

                airfoil.do_blend (left, right, blendBy, geometry_class)

                mods = airfoil.geo.modifications_as_label
                name = f"{self._planform.wing.STRAK_AIRFOIL_NAME} {left.fileName_stem}{mods}" # build long unique name  
                airfoil.set_name     (name, reset_original=True)  

                fileName = f"{left.fileName_stem}{mods}_{right.fileName_stem}.dat"    

                wing.create_tmp_dir()
                airfoil.set_pathFileName (os.path.join(wing.tmp_dir, fileName), noCheck=True)
                airfoil.set_isModified (False)           # avoid save and polar generation if file already exists

            else:

                section.set_airfoil (left.asCopy())       # no blend - take left airfoil
                airfoil = section.airfoil
                airfoil.set_isBlendAirfoil (True)

            airfoil.set_polarSet (Polar_Set (airfoil, polar_def=polar_defs, re_scale=section.cn))

            has_been_straked = True
            section._strak_info = strak_info

            logger.debug (f"{self} section {section} strak info: {strak_info}")

        return has_been_straked


    def do_strak (self, geometry_class  = None): 
        """
        straks the airfoil of all wing sections having a Strak-Airfoil which is 
        created by blending with its real neighbors

        Args: 
            geometry: optional - the desired geometry of the new straked airfoils 
                                 either GEO_BASIC or GEO_SPLINE
        """

        t0 = perf_counter ()

        n_straked = 0 

        for section in self:

            has_been_straked = self.do_strak_section(section, geometry_class=geometry_class)

            if has_been_straked:
                n_straked += 1

        if n_straked > 0:
            class_name = geometry_class.__name__ if geometry_class else "None"
            logger.info (f"{self} straked {n_straked} airfoils (geometry:{class_name})")

        self._strak_done = True 

        dt = perf_counter () - t0
        logger.debug (f"{self} strak calculation: {dt:.4f}s ({n_straked} regenerated, {len(self)} sections)")


    def export_to_csv (self, pathFileName: str):
        """
        Write the wing sections to a csv file - a plain table with one row per wing section 
        with the unit of the values in the header 
        """

        # sanity strak - blended airfoils get their file name when they are created
        self.do_strak (geometry_class=GEO_SPLINE)

        sections = self.without_for_panels
        le_te    = [section.le_te() for section in sections]

        # columns as (header, values per wing section, format) - format None: text 
        columns = [("Span Pos [%]",    [section.xn * 100 for section in sections],        ".2f"),
                   ("Span Pos [mm]",   [section.x for section in sections],               ".2f"),
                   ("Chord [mm]",      [section.c for section in sections],               ".2f"),
                   ("LE Pos [mm]",     [le for le, _ in le_te],                           ".2f"),
                   ("TE Pos [mm]",     [te for _, te in le_te],                           ".2f"),
                   ("Twist [deg]",     [section.twist for section in sections],           ".2f"),
                   ("Dihedral [deg]",  [section.dihedral for section in sections],        ".2f"),
                   ("Flap Depth [%]",  [section.flap_cn * 100 for section in sections],   ".2f"),
                   ("Flap Group",      [section.flap_group for section in sections],      None),
                   ("Airfoil File Name", [section.airfoil.fileName for section in sections], None)]

        with open (pathFileName, mode="w", newline="") as csvfile:
            writer = csv.writer (csvfile, dialect="excel")

            writer.writerow ([header for header, _, _ in columns])

            for i in range (len (sections)):
                row = []
                for _, values, precision in columns:
                    row.append (str (values[i]) if precision is None else format (float (values[i]), precision))
                writer.writerow (row)

        logger.info (f"CSV file {pathFileName} written")


    def reset_strak (self): 
        """
        mark self as needing a strak re-check (e.g. after airfoil for a section selected
        or section removed) - the actual per-section re-blend decision is made by
        do_strak_section (comparing freshly computed strak_info), so this must not
        eagerly discard a section's current (possibly still valid) straked airfoil and
        its polarSet (e.g. an already generated T2 Re grid)
        """
        self._strak_done = False


    @property
    def strak_done (self) -> bool:
        """ was there at least one strak calculation - so e.g. names are generated"""
        return self._strak_done


    def check_n_repair (self):
        """ sanity check of wingSections  - remove dirty ones"""


        # sanity check for dirty section with cn smaller than tip 
        cn_tip = self[-1].cn
        for section in self [:]: 
            if section._cn and section._cn < cn_tip:
                logger.warning (f"{section} removed - cn {section._cn:.3f} smaller than tip") 
                self.delete (section)        

        # only one section with xn=0.0 and one with xn=1.0
        for section in self [1:-1]: 
            if section.is_root or section.is_tip:
                logger.warning (f"{section} removed - duplicate root/tip section") 
                self.delete (section, protect_root_tip=False)

        sorted_sections = sorted (self, key=lambda section: section.xn)
        self.clear ()
        self.extend (sorted_sections)

        # warn about sections that are too close to their neighbors
        for section in self [1:-1]:
            left_sec, right_sec = self.neighbors_of (section)
            if left_sec and section.xn - left_sec.xn < self.MIN_XN_DISTANCE:
                logger.warning (f"{section} is too close to left neighboring section {left_sec}")
            if right_sec and right_sec.xn - section.xn < self.MIN_XN_DISTANCE:
                if not ( right_sec.is_tip and section.is_for_panels):           
                  # ignore if the right section is the tip and the current section is for panels
                  logger.warning (f"{right_sec} is too close to right neighboring section {section}")

        # there must be root and tip 
        if not self[0].is_root or not self[-1].is_tip:
            raise ValueError ("Wingsection data corrupted")


    def neighbors_of (self, aSection: WingSection) -> tuple [WingSection, WingSection]:
        """
        returns the neighbor before and after a wingSection - if no neighbor return None 
        """
        try:
            index = self.index (aSection) 
        except ValueError:
            return None, None
        
        if index == 0 : 
            left_sec = None
        else:    
            left_sec = self[index - 1] 
        try:
            right_sec = self[index + 1] 
        except IndexError:
            right_sec = None
        return left_sec, right_sec


    def xn_cn_limits_of (self, aSection: WingSection) -> tuple [tuple,tuple]: 
        """ 
        xn position and cn chord limits as tuple of self before touching the neighbor section
        """
        xn = aSection.xn
        cn = aSection.cn

        if aSection.is_tip and aSection.defines_cn:                             # special case trapezoid - tip section defines chord 
            left_sec, right_sec = self.neighbors_of (aSection) 
            cn_max = left_sec.cn if left_sec.is_xn_fix else left_sec.cn - self.MIN_CN_DIFFERENCE
            return (xn,xn), (0.01, cn_max) 
        if aSection.is_root_or_tip:                                             # normally root and tip fixed 
            return (xn,xn), (cn,cn) 

        left_sec, right_sec = self.neighbors_of (aSection)                      # keep a safety distance to next section
        if left_sec: 
            left_xn = left_sec.xn
            left_cn = left_sec.cn
        else:
            left_xn = xn
            left_cn = cn
        if right_sec: 
            right_xn = right_sec.xn
            right_cn = right_sec.cn
        else:
            right_xn = xn
            right_cn = cn
        left_safety  = clip (self.MIN_XN_DISTANCE, 0.0, max (0.0, xn - left_xn) / 2)
        right_safety = clip (self.MIN_XN_DISTANCE, 0.0, max (0.0, right_xn - xn) / 2)
        if left_cn < right_cn:
            lower_cn, upper_cn = left_cn, right_cn
        else:  
            lower_cn, upper_cn = right_cn, left_cn
        return (left_xn + left_safety, right_xn - right_safety), (lower_cn, upper_cn)



    def neighbors_having_airfoil (self, aSection: 'WingSection') -> tuple [WingSection, WingSection]:
        """
        returns the neighbor before and after a wingSection, which are not blendAirfoil
        Needed for 'strak'  - if no neighbor return None 
        """

        try:
            index = self.index (aSection) 
        except ValueError:
            return None, None

        left_sec = None
        right_sec = None

        #left neighbor 
        if not aSection.is_root: 
            left_sec = self[0]
            for sec in reversed(self [0:index]):
                if not sec.airfoil.isBlendAirfoil:
                    left_sec = sec
                    break 

        #right neighbor 
        if not aSection.is_tip: 
            right_sec = self[-1]
            for sec in self [index+1: ]:
                if not sec.airfoil.isBlendAirfoil:
                    right_sec = sec
                    break 
        if left_sec is None or right_sec is None:
            pass
        return left_sec, right_sec


    def at_x (self, x : float, normed=False, tolerance = 0.01) -> 'WingSection':
        """
        returns the section at position x with an allowed 'tolerance' - else None

        Args:
            x:  either x oder xn depending on 'normed' to look for 
            normed: True x value is normed xn 
            tolerance:  normed tolerance for detection 
        """
        if not normed:
            xn = x / self._planform.span
        else: 
            xn = x

        for section in self:
            if abs( section.xn - xn) < tolerance :
                return section
        return None


    def refresh_polar_sets (self, reset=False):
        """
        Refresh polar set of wingSections airfoil - updates each airfoil's existing
        Polar_Set in place (see Polar_Set.update_polar_defs) so it stays the single,
        persistent owner of its polars, including any helper polars (e.g. T2 Re-grid
        brackets) that aren't part of wing.polar_definitions. reset=True forces a
        fresh Polar_Set instead (e.g. when the airfoil itself just changed).
        """

        polar_defs = self._planform.wing.polar_definitions

        for section in self:
            airfoil = section.airfoil
            if airfoil :
                airfoil_polarSet : Polar_Set = airfoil.polarSet

                if reset or not airfoil_polarSet:
                    airfoil.set_polarSet (Polar_Set (airfoil, polar_def=polar_defs, re_scale=section.cn))
                else:
                    airfoil_polarSet.update_polar_defs (polar_defs, re_scale=section.cn)


        

#-------------------------------------------------------------------------------
# Flap   
#-------------------------------------------------------------------------------




class Flap:
    """ 
    Outline of a single flap based on flap group in the wing sections  
    """
    def __init__(self, flaps: 'Flaps',
                 section_left: WingSection, section_right: WingSection):
        """
        Main constructor for new flap belonging to a wing 
        """
        self._flaps = flaps

        self.x_from = section_left.x
        self.x_to   = section_right.x

        self.flap_group   = section_left.flap_group
        self.section_name = section_right.name_short


    def __repr__(self) -> str:
        #nice print string of self 
        return f"<{type(self).__name__}>"


    @property         
    def planform (self) -> 'Planform':
        return self._flaps._planform


    @property
    def name (self) -> str:
        """ short unique name for flap like '2' """
        return f"{self.flap_group}"
    

    def line_left  (self, flap_gap : float|None = None) -> tuple [Array, Array]:
        """
        polyline x, y of self left side. flap_gap defines the gap between two adjacent flaps
        """
        x_from = self.x_from
        if x_from > 0.0 and flap_gap is not None:
            x_from += flap_gap / 2.0

        x,y = [], []

        # we start a TE at xn_from and going clockwise around the flap upto xn_to
        x.append(x_from)
        y.append(self.planform.le_te_at (x_from)[1])

        # go to hinge point
        x.append(x_from)
        y.append(self._flaps.hinge_y_at (x_from))

        return np.array(x), np.array(y)


    def line_right  (self, flap_gap : float|None = None) -> tuple [Array, Array]:
        """
        polyline x, y of self right side. flap_gap defines the gap between two adjacent flaps   
        """
        x_to   = self.x_to
        if x_to < self.planform.span and flap_gap is not None:
            x_to -= flap_gap / 2.0
        else:
            x_to = self.planform.span

        y,x = [], []

        # we start a TE at xn_from and going clockwise around the flap upto xn_to
        x.append(x_to)
        y.append(self.planform.le_te_at (x_to)[1])

        # go to hinge point
        x.append(x_to)
        y.append(self._flaps.hinge_y_at (x_to))

        return np.array(x), np.array(y)


    def line_hinge  (self, flap_gap : float|None = None) -> tuple [Array, Array]:
        """
        hinge line x, y line of self    
        """
        x,y = [], []

        # go to hinge point
        x_from  = self.x_from
        if x_from > 0.0 and flap_gap is not None:
            x_from += flap_gap / 2.0
        hinge_y = self._flaps.hinge_y_at (x_from)  
        x.append(x_from)
        y.append(hinge_y)

        # go along the hinge 
        x_to    = self.x_to
        if x_to < self.planform.span and flap_gap is not None:
            x_to -= flap_gap / 2.0
        if self._flaps.hinge_equal_ref_line and self.planform.n_ref_line.is_polyline:
            hinge_x, hinge_y = self._flaps.hinge_polyline ()
            inside = (hinge_x > x_from) & (hinge_x < x_to)
            x = np.concatenate (([x_from], hinge_x[inside], [x_to]))
            y = np.interp (x, hinge_x, hinge_y)
            return x, y
        hinge_y = self._flaps.hinge_y_at (x_to)  
        x.append(x_to)
        y.append(hinge_y)

        return np.array(x), np.array(y)


    def line_te  (self, flap_gap : float|None = None) -> tuple [Array, Array]:
        """
        trailing edge polyline y,x of self    
        """
        x_from = self.x_from
        if x_from > 0.0 and flap_gap is not None:
            x_from += flap_gap / 2.0
        x_to   = self.x_to
        if x_to < self.planform.span and flap_gap is not None:
            x_to -= flap_gap / 2.0
        y,x = [], []

        # we start a TE at xn_from  
        x.append(x_from)
        y.append(self.planform.le_te_at (x_from)[1])

        # ... along TE 
        x_arr, _, le_y = self.planform.le_te_polyline()
        i1 = min(bisect.bisect(x_arr, x_from)-1, len(x_arr) -2)    # get te coordinates between xn_from and yTo
        i2 = min(bisect.bisect(x_arr, x_to)  -1, len(x_arr) -2)
        x = np.append (x, x_arr[i1:i2+1])
        y = np.append (y, le_y [i1:i2+1])  

        # final TE point 
        x = np.append(x, x_to)
        y = np.append(y, self.planform.le_te_at(x_to)[1])
 
        return x,y


    def center (self) -> tuple [float, float]:
        """ center point of self"""

        x = (self.x_to + self.x_from) / 2

        te_y    = self.planform.le_te_at(x)[1]
        hinge_y = self._flaps.hinge_y_at(x)
        y       = (te_y + hinge_y) / 2

        return x, y 


    def depth_left (self) -> tuple[float]:
        """ 
        flap depth absolute e.g. 35mm and relative e.g. 0.27 at left side        
        """
        return self._flaps.flap_depth_at (self.x_from)

    def depth_right (self) -> tuple[float]:
        """ 
        flap depth absolute e.g. 35mm and relative e.g. 0.27 at right side        
        """
        return self._flaps.flap_depth_at (self.x_to)



class Flaps:
    """ 
    Creates dynamically list of Flaps from definitions in wingSections 

    Wing
        |-- Planform
            |-- Flaps
                |-- Norm_Flap
    """ 

    def __init__(self, planform: 'Planform', dataDict: dict = None):

        self._planform : Planform = planform

        self._hinge_equal_ref_line = fromDict (dataDict, "hinge_equal_ref_line", True)  

        self.check_and_correct ()                   # sanity checks of hinge and flap definitions    


    def _as_dict (self) -> dict:
        """ returns a data dict with the parameters of self"""

        d = {}
        toDict (d, "hinge_equal_ref_line",  self._hinge_equal_ref_line) 
        return d


    def _get_hinge_points  (self) -> tuple [Array, Array]:
        """
        definition points of hinge line as x,y    
        """
        if self.hinge_equal_ref_line:

            x, y =  self._planform.ref_polyline()                 # just take reference polyline 

        else: 

            x, y = [], []
            section : WingSection
            for section in self.wingSections:                          # collect all hinge xn definitions in sections
                if section.defines_hinge: 
                    x.append (section.x)
                    y.append (section.hinge_y)

        # sanity - at least 2 points and strictly increasing ? 

        if len (x) < 2 or not np.all(np.diff(x) > 0):
            if x or y:     # after switching hinge ref line, x,y can be []
                logger.warning ("Hinge polyline definition is corrupted - will be reset")
            self.check_and_correct()
            x, y = self._get_hinge_points ()                                # try again 

        return x,y 


    def _get_hinge_cn_points  (self) -> tuple [Array, Array]:
        """
        relative normed chord at hinge definition points as xn,cn    
        """
        if self.hinge_equal_ref_line:

            xn, cn =  self._planform.n_chord_ref.polyline()             # just take reference polyline 

        else: 

            xn, cn = [], []
            section : WingSection
            for section in self.wingSections:                           # collect all hinge xn definitions in sections
                if section.defines_hinge: 
                    xn.append (section.xn)
                    cn.append (section.hinge_cn)

        return xn,cn 


    @property
    def wingSections (self) -> WingSections:
        """ the real wing sections without the extra sections for paneling """
        return self._planform.wingSections.without_for_panels
        
    @property
    def hinge_equal_ref_line (self) -> bool: 
        """ True if hinge line equals reference line """
        return self._hinge_equal_ref_line
    
    def set_hinge_equal_ref_line (self, aBool : bool):
        self._hinge_equal_ref_line = aBool == True 

        # ensure no hinge definitions if hinge equals reference line
        if aBool:
            for sec in self.wingSections:
                sec.set_defines_hinge (False)
            self.check_and_correct ()


    def get (self) -> list[Flap]: 
        """
        returns the flap objects based on wing sections flap group
        """
        flapList = []
        if not self.wingSections: return flapList 

        # all succeeding sections with the same flap group define a new flap
        #   flap_group == 0 means no flap  

        start_section  = None
        section : WingSection

        for section in self.wingSections:

            if start_section is None and section.flap_group > 0:
                start_section = section
            elif start_section is None and section.flap_group == 0:
                pass
            elif (section.flap_group != start_section.flap_group or section == self.wingSections[-1]) :
                
                flapList.append(Flap(self, start_section, section))
                if section.flap_group > 0:
                    start_section = section 
                else:
                    start_section = None 

        return flapList
    

    def delete_hinge_point_ok (self, index : int) -> bool:
        """ is delete hinge point having index ok? Return True if it would be ok """

        if self.hinge_equal_ref_line: return False                  # only if hinge is defined on its own 

        x, _ = self._get_hinge_points() 

        if index == 0 or len(x) == 2:                               # don't delete root point and min 2 points
            return False                                 

        i = 0 
        sec : WingSection
        for sec in self.wingSections:                               # find section with hinge definition #index 
            if sec.hinge_cn: 
                if i == index:
                    return True 
                else: 
                    i += 1 
        return False


    def check_and_correct (self):
        """ check consistency of wingSections flap definition and correct if possible"""

        sections = self.wingSections

        root_sec : WingSection = sections[0]
        tip_sec  : WingSection = sections[-1]

        # if hinge equal ref_line, all sections may not have hinge definition

        if self.hinge_equal_ref_line:
            for sec in sections:
                sec.set_defines_hinge (False)

        # if hinge is not equal ref_line - there must be at least 2 hinge definition sections 

        if not self.hinge_equal_ref_line:
            n = 0 
            for sec in sections: 
                if sec.defines_hinge: n += 1 

            if n < 2:
                root_sec.set_hinge_cn (0.75)
                tip_sec.set_hinge_cn (0.75)

        # A kink in the reference line needs a separate physical flap on
        # either side, but must not create a flap in a region without one.
        if self.hinge_equal_ref_line and self._planform.n_ref_line.is_polyline:
            ref_line = self._planform.n_ref_line
            for i in range (1, len(sections) - 1):
                section = sections[i]
                group = section.flap_group
                if group <= 0 or sections[i-1].flap_group != group \
                        or ref_line.point_at_section (section) is None:
                    continue
                used_groups = {sec.flap_group for sec in sections}
                new_group = 1
                while new_group in used_groups:
                    new_group += 1
                for right_section in sections[i:]:
                    if right_section.flap_group != group:
                        break
                    right_section.set_flap_group (new_group)

        # A hinge break starts a new flap group only if another hinge
        # definition continues the line to the right.

        for i in range (1, len(sections)-1):
            left_sec : WingSection = sections[i-1]
            sec      : WingSection = sections[i]

            hinge_continues_right = any (
                right_sec.defines_hinge for right_sec in sections[i+1:])
            if sec.defines_hinge and hinge_continues_right:
                if left_sec.flap_group == sec.flap_group:
                    sec.set_flap_group (left_sec.flap_group+1)

        # helper sections for paneling have the same flap group like real left wingSection

        flap_group = sections[0].flap_group

        for section in sections[:-1]:
            if section.is_for_panels:
                section.set_flap_group (flap_group)
            else: 
                flap_group = section.flap_group



    def hinge_cn_at (self, xn : float) -> float:
        """cn of hinge line at normed xn """  

        xn_arr, cn_arr = self._get_hinge_cn_points ()
        cn = np.interp(xn, xn_arr, cn_arr)                                  # linear interpolation 

        return cn
    

    def hinge_y_at (self, x : float) -> float:
        """y of hinge line at x """  

        x_arr, y_arr = self.hinge_polyline ()
        y = np.interp(x, x_arr, y_arr)                                  # linear interpolation 

        return y


    def hinge_polyline  (self) -> tuple [Array, Array]:
        """
        hinge line x,y to the very tip   
        """

        x, y = self._get_hinge_points ()

        # if left point isn't at tip, insert additional extrapolated point at tip 

        span = self._planform.span
        if x[-1] != span: 
            y_tip = interpolate (x[-2], x[-1], y[-2],y[-1], span)
            x.append (span)
            y.append (y_tip)

        return np.array(x), np.array(y)


    def hinge_as_jpoints (self, transform_fn = None)  -> list[JPoint]:
        """ 
        hinge definition points as JPoints with limits and fixed property
            - transform_fn will transform jpoint to new coordinates 
        """

        jpoints = []
        xn_arr, yn_arr = self._get_hinge_points()
        i_tip = len(yn_arr)-1

        for i,xn in enumerate(xn_arr):

            yn = yn_arr[i]

            jpoint = JPoint (xn, yn)                               

            le_yn, te_yn = self._planform.le_te_at (xn)
            jpoint.set_x_limits ((xn, xn))                      # fix 
            jpoint.set_y_limits ((te_yn, le_yn))                # le is max, te is min

            if i == 0:                                          # root fixed
                jpoint.set_name ('Flap Root')
            elif i == i_tip:                                     
                jpoint.set_name ('Flap Tip')
            else:                                           
                jpoint.set_name ('Flap')

            jpoints.append(jpoint.as_transformed (transform_fn))

        return jpoints


    def hinge_from_jpoints (self, jpoints: list[JPoint], transform_fn = None):
        """ 
        set hinge from definition JPoints - updates winSection hinge_xn 
        """

        section : WingSection
        for section in self.wingSections:

            found_jpoint = None
            for jpoint in jpoints:

                # xn, yn = jpoint.as_transformed (transform_fn).xy
                if jpoint.x == section.x: 
                    found_jpoint = jpoint
                    break
             
            if found_jpoint: 
                section.set_hinge_y (jpoint.y) 
            else: 
                section.hinge_remove ()



    def flap_depth_at (self, x : float, hinge_y : float = None) -> tuple[float]:
        """ 
        flap depth absolute e.g. 35mm and relative e.g. 0.27 at position x 
            if hinge_y is omitted it is calculated from current hinge line 
        
        """

        if hinge_y is None: 
            hinge_y  = self.hinge_y_at (x) 

        le_y, te_y = self._planform.le_te_at (x)                    # calc real flap depth 
        depth      = te_y - hinge_y
        rel_depth  = depth / (te_y - le_y)  
        rel_depth  = clip (rel_depth, 0.0, 1.0)                     # sanity    

        return depth, rel_depth 


    def flap_cn_polyline  (self) -> tuple [Array, Array]:
        """
        relative flap depth e.g. 0.27 (hinge position) within chord reference    
        """

        # as the relative flap depth e.g. 0.27 is not a straight line if the chord reference 
        # is defined by a curve, the relative flap depth has to be interpolated for each point 

        hinge_x, hinge_y = self.hinge_polyline ()

        x, le_y, te_y =  self._planform.le_te_polyline ()
        rel_depth = np.zeros (len(x))

        for i, xi in enumerate (x):
            hinge_yi = np.interp(xi, hinge_x, hinge_y)                            # linear interpolation 
            rel_depth[i] = (le_y[i] - hinge_yi) / (le_y[i] - te_y[i])

        return x / self._planform.span, rel_depth


    def flap_in_chord_polyline  (self) -> tuple [Array, Array]:
        """
        flap depth in chord distribution polyline which is flap depth 0.25 * local cn  
        """
        hinge_x, hinge_y = self.hinge_polyline ()

        x, le_y, te_y =  self._planform.le_te_polyline()
        depth = np.zeros (len(x))

        for i, xi in enumerate (x):
            hinge_yi = np.interp(xi, hinge_x, hinge_y)         # linear interpolation 
            depth[i] = (te_y[i] - hinge_yi) / self._planform.chord_root

        return x / self._planform.span, depth


    def insert_hinge_point_at (self, x : float) -> bool:
        """Add a hinge break at a real section near x."""
        section = self._planform.wingSections.at_x (x, tolerance=0.01)
        if section is None or section.is_for_panels:
            return False
        return self.insert_hinge_point (section)


    def insert_hinge_point (self, section: WingSection) -> bool:
        """Add a hinge break at a real section without changing the hinge line."""
        if section not in self.wingSections:
            raise ValueError ("Hinge point must belong to a real wing section")
        if self.hinge_equal_ref_line or section.defines_hinge:
            return False
        hinge_y = float(self.hinge_y_at (section.x))
        section.set_hinge_y (hinge_y)
        self.check_and_correct ()
        return True




#-------------------------------------------------------------------------------
# Planform 
#-------------------------------------------------------------------------------


class Planform: 
    """ 

    Main object representing the planform of a wing half.
        having a chord at root, span and a sweep angle 

    Leading and Trailing edge are build based on its 

        Chord distribution 
            which defines a normalized chord along the (normalized) span 

        Chord reference
            which describes how much of the chord is given to Leading and Trailing edge
            The Chord reference is defined by a quadratic Bezier which allows 
            the planform to be bended from root to tip

    Wing
        |-- Planform
            |-- Norm_Chord
            |-- Norm_Chord_Reference
            |-- WingSections
                |-- WingSection
            |-- Flaps
                |-- Flap

    """

    def __init__(self, 
                 wing : Wing, 
                 dataDict: dict = None):
                
        self._wing = wing

        self._wingSections  = None                                        # early to have property

        # create Norm_Chord distribution depending on style e.g. 'Bezier'

        chord_dict = fromDict(dataDict, "chord_distribution", {})
        
        chord_style = fromDict (chord_dict, "chord_style", N_Distrib_Bezier.name)

        if chord_style == N_Distrib_Bezier.name:
            self._n_distrib = N_Distrib_Bezier (chord_dict)

        elif chord_style == N_Distrib_Trapezoid.name:
            self._n_distrib = N_Distrib_Trapezoid (self)

        elif chord_style == N_Distrib_Elliptical.name:
            self._n_distrib = N_Distrib_Elliptical ()

        else:
            raise ValueError (f"Chord style {chord_style} not supported")

        # init chord reference function either new from dataDict 

        self._n_chord_ref = N_Chord_Reference (dataDict=fromDict(dataDict, "chord_reference", {}))

        # init wing sections before the reference line

        self._wingSections = WingSections (self, sectionsDict=fromDict(dataDict, "wingSections", {}))

        # init reference line before section repair, which may reorder or remove sections

        if chord_style == N_Distrib_Trapezoid.name:
            self._n_ref_line = N_Reference_Line_Polyline (self, dataDict=fromDict(dataDict, "reference_line", {}))
        else:                                                       # Bezier and Elliptical
            self._n_ref_line = N_Reference_Line_Bezier (dataDict=fromDict(dataDict, "reference_line", {}))

        self._wingSections.check_n_repair ()                        # sanity check (after wingSections are initialized!)

        # init flaps

        self._flaps           = Flaps (self, dataDict=fromDict(dataDict, "flaps", {}))
         
        # late setting of polar sets as chord is needed for reynolds factor 
        
        self._wingSections.refresh_polar_sets (reset=True)          # refresh polar set of wingSections airfoil



    def _save_to (self, dataDict : dict) :
        """ save the parameters of self into dataDict"""

        toDict (dataDict, "halfspan",           self.span) 
        toDict (dataDict, "chord_root",         self.chord_root) 
        toDict (dataDict, "sweep_angle",        self.sweep_angle) 

        toDict (dataDict, "chord_distribution", self.n_distrib._as_dict()) 
        toDict (dataDict, "chord_reference",    self.n_chord_ref._as_dict()) 
        toDict (dataDict, "wingSections",       self.wingSections._as_list_of_dict()) 
        toDict (dataDict, "reference_line",     self.n_ref_line._as_dict())             # after wingSections as it may depend on them
        toDict (dataDict, "flaps",              self.flaps._as_dict()) 


    def _on_section_changed (self, section: WingSection):
        """Propagate section lifecycle changes to dependent geometry."""
        self.n_ref_line._on_section_changed (section)


    @property
    def wing (self) -> Wing:
        """ wing self belongs to"""
        return self._wing

    @property
    def name (self) -> str:
        """ name - default name of norm chord"""
        return self._n_distrib.name
    
    @property
    def workingDir (self) -> Wing:
        """ working directory of wing"""
        return self.wing.workingDir
    

    @property
    def span (self) -> float:
        """ wing half span"""
        return self.wing.halfspan

    def set_span (self, aVal : float):
        """ set span of halfwing"""
        self.wing.set_halfspan (aVal)


    @property
    def chord_root (self) -> float:
        """ chord at root section"""
        return self.wing.chord_root

    def set_chord_root (self, aVal : float):
        """ set chord at root """
        self.wing.set_chord_root (aVal)


    def set_cn_tip (self, aVal : float):
        """ set normed chord at tip (only for Bezier chord distribution) """        
        self.n_distrib.set_cn_tip (aVal) 


    @property
    def sweep_angle (self) -> float:
        """ sweep angle of reference line in degrees"""
        return self.wing.sweep_angle

    def set_sweep_angle (self, aVal : float):
        """ set sweep angle of reference line to aVal degrees"""
        self.wing.set_sweep_angle (aVal)


    @property
    def chord_defined_by_sections (self) -> bool:
        """ True if planform is defined by sections e.g. trapezoid"""
        return self.n_distrib.chord_defined_by_sections


    @property
    def n_distrib (self) -> N_Distrib_Abstract:
        """ normalized chord distribution object """
        return self._n_distrib

    @property
    def n_chord_ref (self) -> N_Chord_Reference:
        """ normalized chord reference object """
        return self._n_chord_ref

    @property
    def n_ref_line (self) -> N_Reference_Line_Bezier | N_Reference_Line_Polyline:
        """ normalized reference line object """
        return self._n_ref_line

    @property
    def wingSections (self) -> WingSections:
        """ wingSections object (list)"""
        return self._wingSections

    @property
    def flaps (self) -> Flaps:
        """ flaps object which generates flaps"""
        return self._flaps

    @property
    def hinge_equal_ref_line (self) -> bool: 
        """ True if hinge line equals reference line """
        return self.flaps.hinge_equal_ref_line
    

    def cn_at (self, x: float | Array | list, fast=True, normed=False) -> float | Array:
        """ 
        Normalized chord at x or xn. At root cn is always 1.0 

        Args:
            x:      either x or xn position 
            fast:   True - only a linear interpolation is made with low precision
            normed: True - x value is normed xn value
        Returns:
            cn:     normalized chord
        """
        if not normed:
            xn = x / self.span if np.isscalar (x) else np.asarray (x, dtype=float) / self.span
        else: 
            xn = x
        return self.n_distrib.at (xn, fast=fast)


    def cn_polyline (self, normed=False) -> Polyline:
        """ 
        Polyline of normalized chord distribution cn

        Args:
            normed: True - x value is normed xn value
        Returns:
            x:      either x or xn  coordinates
            cn:     normalized chord values 
        """
        xn, cn = self.n_distrib.polyline()

        if not normed:
            x = xn * self.span
        else: 
            x = xn
        return x, cn


    def xn_at_cn (self, cn: float, fast=True) -> float:
        """ 
        xn at normed chord cn (interpolation)
 
        Args:
            cn:     a normalized chord value 
            fast:   True - only a linear interpolation is made with low precision
        Returns:
            xn:     normalized x position
        """
        return self.n_distrib.xn_at (cn, fast=fast)


    def x_at_cn (self, cn: float, fast=True) -> float:
        """ 
        x at normed chord cn (interpolation)
 
        Args:
            cn:     a normalized chord value 
            fast:   True - only a linear interpolation is made with low precision
        Returns:
            x:      x position 
        """
        return self.n_distrib.xn_at (cn, fast=fast) * self.span


    def le_te_at (self, x: float) -> tuple [float, float]:
        """ 
        Main planform function - returns le and te y coordinates
            At root: le_y = 0.0 and te_y = chord_root
        """

        xn = x / self.span

        xn, le_yn = self.t_chord_to_norm (xn, 1.0)
        xn, te_yn = self.t_chord_to_norm (xn, 0.0)

        le_y = self.t_yn_to_plan (le_yn, x)
        te_y = self.t_yn_to_plan (te_yn, x)

        return le_y, te_y 


    def c_at (self, x: float | Array | list, fast=False) -> float | Array:
        """ 
        chord at x. At root c is always chord_root 

        Args:
            x:      x position 
            fast:   True - only a linear interpolation is made with low precision
        Returns:
            c:      chord
        """
        xn = x / self.span if np.isscalar (x) else np.asarray (x, dtype=float) / self.span
        cn = self.n_distrib.at (xn, fast=fast)
        c  = cn * self.chord_root
        return c


    def le_te_polyline (self) -> Polylines:
        """ 
        Polylines of leading and trailing edge
            At root it is: le_y [0] = 0.0 and te_y[0] = chord_root

        Returns:
            x:      x coordinates
            le_y:   y coordinates of leading edge
            te_y:   y coordinates of leading edge
        """

        xn, cn = self.n_distrib.polyline()

        xn, le_yn = self.t_chord_to_norm (xn, np.full (len(xn), 1.0), cn=cn)
        xn, te_yn = self.t_chord_to_norm (xn, np.zeros(len(xn))     , cn=cn)

        x, le_y = self.t_norm_to_plan (xn, le_yn)
        x, te_y = self.t_norm_to_plan (xn, te_yn)

        return x, le_y, te_y 


    @property
    def le_te_polyline_is_approximation (self) -> bool:
        """ 
        True if le_te_polyline is an approximation e.g. of Bezier or Banana function
        """

        is_approx = self.n_distrib.isBezier or \
                    self.n_distrib.isElliptical or \
                    (self.n_ref_line.is_bezier and
                     not self.n_ref_line.is_straight_line())
        return is_approx


    def le_te_as_bezier (self) -> tuple[Bezier, Bezier] | None:
        """
        Exact Bezier LE/TE representation if the active planform allows it.

        Returns:
            (le_bezier, te_bezier) in planform coordinates, or None.
        """

        if not self.n_distrib.isBezier or not self.n_ref_line.is_straight_line():
            return None

        chord_bezier : Bezier = self.n_distrib._bezier
        xn = np.asarray(chord_bezier.cpoints_x, dtype=float)
        cn = np.asarray(chord_bezier.cpoints_y, dtype=float)

        # The model supports a straight root segment before the Bezier chord starts.
        # Keep exact Bezier output focused on the common full-span curve case.
        if not isclose(float(xn[0]), 0.0, abs_tol=1e-10):
            return None

        degree = (len(xn) - 1) * 2
        xn_elev = bernstein_elevate(xn, degree)
        cn_elev = bernstein_elevate(cn, degree)
        xn_cn = bernstein_product(xn, cn)

        cr_root  = self.n_chord_ref.cr_root
        cr_delta = self.n_chord_ref.cr_tip - cr_root

        shear_factor = 1 / np.tan((90 - self.sweep_angle) * np.pi / 180)
        x_plan = self.span * xn_elev

        const = np.ones(degree + 1)
        le_y: Array = self.chord_root * (cr_root * const - cr_root * cn_elev - cr_delta * xn_cn) + shear_factor * x_plan
        te_y: Array = self.chord_root * (cr_root * const + (1 - cr_root) * cn_elev - cr_delta * xn_cn) + shear_factor * x_plan

        le_bezier = Bezier(x_plan.tolist(), le_y.tolist())
        te_bezier = Bezier(x_plan.tolist(), te_y.tolist())

        return le_bezier, te_bezier


    def polygon (self) -> Polyline:
        """ 
        polygon of the planform starting at le_root clockwise 
        """
        x, le_y, te_y = self.le_te_polyline()
        return self._polygon (x, le_y, te_y)
    

    def _polygon (self, x : np.ndarray, le_y : np.ndarray, te_y : np.ndarray) -> Polyline:
        """ 
        polygon of the planform starting at le_root clockwise based on le, te polyline 
        """
        x = np.append (x, np.flip (x))
        x = np.append (x, x[0:1])
        y = np.append (le_y, np.flip (te_y))
        y = np.append (y, y[0:1])

        return x, y 


    @property
    def root_le_angle (self) -> float:
        """ angle of the leading edge at the root """

        x, le_y, _ = self.le_te_polyline()
        dx = float(x[1] - x[0])
        dy = float(le_y[1] - le_y[0])
        return round(np.degrees(np.arctan2(dy, dx)), 2)

    @property
    def root_te_angle (self) -> float:
        """ angle of the trailing edge at the root """

        x, _, te_y = self.le_te_polyline()
        dx = float(x[1] - x[0])
        dy = float(te_y[1] - te_y[0])
        return round(np.degrees(np.arctan2(dy, dx)), 2)


    def calc_area (self, normed = False) -> float:
        """ planform area either normalized or absolute in [mm²]"""
        
        xn, cn = self.n_distrib.polyline()
        dxn = np.diff (xn)
        dcn = np.diff (cn)
        cn_mean = cn [:-1] + dcn/2 

        # integral for geometric parms 
        arean   = np.sum(cn_mean * dxn) 

        if normed:
            area = arean 
        else:
            area = arean * self.span * self.chord_root

        return area


    def calc_mac_np (self) -> tuple[float, float, tuple]:
        """
        Calculate mean aerodynamic chord, neutral point
        returns:
            mac: mean aerodynamic chord [mm]
            mac_le_y: y-coordinate of the leading edge of the mean aerodynamic chord [mm]
            np: neutral point (x, y) [mm]
        """

        # http://walter.bislins.ch/blog/index.asp?page=Berechnung%3A+Mittlere+Aerodynamische+Fl%FCgeltiefe+%28MAC%29 

        # get chord along span - for trapezoidal at least 3 points per segment are needed
        if self.n_distrib.isTrapezoidal:
            xn, cn = self.n_distrib.polyline(npoints=10)
        else:
            xn, cn = self.n_distrib.polyline()

        x  = xn * self.span
        c  = cn * self.chord_root

        # t/4 line 
        xn, le_yn = self.t_chord_to_norm (xn, np.full (len(xn), 1.0), cn=cn)
        x, le_y   = self.t_norm_to_plan (xn, le_yn)
        t4_y      = le_y + c / 4
        dt4_y     = np.diff (t4_y)

        # finite rectangle width=dx, height=chord mean value, pos = x mean value 
        dx = np.diff (x)
        dc = np.diff (c)
        x_i    = x [:-1] + dx/2 
        c_mean = c [:-1] + dc/2 
        t4_y_i = t4_y [:-1] + dt4_y / 2 
        le_y_mean = le_y[:-1] + np.diff(le_y)/2

        # integral for geometric parms 
        area   = np.sum(c_mean * dx) 

        mac         = np.sum(c_mean **2 * dx)  / area
        mac_le_y    = np.sum(le_y_mean * c_mean **2 * dx)  / np.sum(c_mean **2 * dx) 

        np_x  = np.sum(c_mean * dx * x_i)  / area
        np_y  = np.sum(c_mean * dx * t4_y_i) / area
         
        return mac, mac_le_y, (np_x, np_y) 
 

    def box_polygon (self) -> Polyline:
        """ 
        rectangle polygon x=0..span, y=0..chord root

        Returns:
            x: x coordinates
            y: y coordinates 
        """

        # in normed - ref line is at yn=0 - so correct with chord reference at x=0
        cr_0 = self.n_chord_ref.at (0)
        le_yn = 0.0 - cr_0
        te_yn = 1.0 - cr_0

        xn = np.array([0.0,   1.0,   1.0,   0.0,   0.0])
        yn = np.array([le_yn, le_yn, te_yn, te_yn, le_yn])

        x, y = self.t_norm_to_plan (xn, yn)

        return x, y


    def ref_polyline (self, normed=False) -> Polyline:
        """
        reference within a planform  which is normally a straight line
        except Banana (Bezier) is applied

        Args:
            normed: True - x value is normed xn value
        Returns:
            x: x coordinates
            y: y coordinates         
        """

        xn, yn = self.n_ref_line.polyline ()

        if normed: 
            return xn,yn
        else:
            # do not apply norm_to_plan as banana would be applied twice 
            return self.t_ref_to_plan (xn, yn)


    def t_chord_to_norm (self, xcn : float|Array|list, 
                               ycn : float|Array|list, 
                               cn : float|Array|list|None  =None) -> ...:
        """
        Transforms chord coordinates into normalized planform coordinates
            - by shifting yn value dependant chord reference at xn  
        In normalized planform coordinates the reference line will be at yn=0, le_y positive, te_y negative

        Args:
            xcn: xn normalized, either float, list or Array to transform 
            ycn: normalized chord coordinates, either float, list or Array to transform
            cn:  optional chord at xn - for optimization 

        Returns:
            xn: transformed x normed planform coordinates as float or np.array
            yn: transformed y normed planform coordinates as float or np.array
        """

        # LE ycn = 1.0, TE ycn = 0.0
        # cr = 1.0 --> 100% LE  

        if isinstance (xcn, float):
            cr  = self.n_chord_ref.at (xcn)                          # chord reference function

            if cn is None:
                cn  = self.n_distrib.at(xcn)                           # chord

            # apply chord reference function
            le_yn =   cn * cr                                
            te_yn = - cn * (1-cr)   
            yn = interpolate (0.0, 1.0, te_yn, le_yn, ycn)

            # flip yn 
            yn = - yn 

            yn = round (yn,10)
            xn = round (xcn, 10)

        else: 
            xn = np.asarray (xcn, dtype=float)
            ycn = np.asarray (ycn, dtype=float)

            if cn is None:
                chord = self.n_distrib.at (xn)
            else:
                chord = np.asarray (cn, dtype=float)

            cr = self.n_chord_ref.at (xn)
            yn = np.round (chord * (1.0 - cr - ycn), 10)
            xn = np.round (xn, 10)

        return xn, yn 



    def t_norm_to_plan (self, xn : float|Array|list, yn : float|Array|list) -> ...:
        """
        Transforms normalized coordinates into planform(wing) coordinates 
            - move reference line so le_yn = 0 
            - apply banana
            - scale with chord and span 
            - shear with sweep angle 
        Args:
            xn,yn: normalized, either float, list or Array to transform 
        Returns:
            x,y: transformed planform coordinates as float or np.array
        """

        # sanity - convert list to np.array
        if isinstance (xn, float) or isinstance (xn, int):
            _xn, _yn = float(xn), float(yn)
        else: 
            _xn, _yn = np.array (xn), np.array (yn)

        # move reference line which is in norm at yn=0, so le_y at x=0 will be 0.0 
        cr_0 = self.n_chord_ref.at (0)
        _yn = _yn + cr_0

        # apply banana of reference line 
        _yn = _yn + self.n_ref_line.at (_xn, fast=False)

        # scale 
        x = _xn * self.span
        y = _yn * self.chord_root

        # do shear 
        shear_factor =  1 / np.tan((90-self.sweep_angle) * np.pi / 180)    # = cotangens
        y = y + x * shear_factor  

        return np.round(x,10), np.round(y,10) 



    def t_ref_to_plan (self, xn : float|Array|list, yn : float|Array|list) -> ...:
        """
        Transforms normalized reference line coordinates into planform(wing) coordinates 
            -> same as norm_to_plan *without* applying banana (it would be double banana)
        """

        # sanity - convert list to np.array
        if isinstance (xn, float) or isinstance (xn, int):
            _xn, _yn = float(xn), float(yn)
        else: 
            _xn, _yn = np.array (xn), np.array (yn)

        # move reference line which is in norm at yn=0, so le_y at x=0 will be 0.0 
        cr_0 = self.n_chord_ref.at (0)
        _yn = _yn + cr_0

        # scale 
        x = _xn * self.span
        y = _yn * self.chord_root

        # do shear 
        shear_factor =  1 / np.tan((90-self.sweep_angle) * np.pi / 180)    # = cotangens
        y = y + x * shear_factor  

        return np.round(x,10), np.round(y,10) 




    def t_yn_to_plan (self, yn : float|Array|list, x : float|Array|list, ) -> ...:
        """
        Transforms normalized yn coordinate into planform(wing) y coordinate
            - by scaling with chord  
            - by shearing with sweep angle 
        Args:
            yn: normalized, either float, list or Array to transform 
            x:  either float, list or Array to transform 
        Returns:
            y: transformed planform coordinates as float or np.array
        """

        # sanity - convert list to np.array
        if isinstance (yn, float):
            _xn, _yn = x / self.span, yn
        else: 
            _xn, _yn = np.array (x) / self.span, np.array (yn)

        _, y = self.t_norm_to_plan (_xn, _yn)

        return y



    def t_plan_to_norm (self, x : float|Array|list, y : float|Array|list) -> ...:
        """
        Transforms planform(wing) coordinates into normalized coordinates  
            - reverse of 'transform_norm' 

        Args:
            x,y: planform coordinates - either float, list or Array to transform 
        Returns:
            xn,yn: transformed normalized coordinates  as float or np.array
        """

        # sanity - convert list to np.array
        if isinstance (x, float):
            _x, _y = x, y
        else: 
            _x, _y = np.array (x), np.array (y)

        # undo shear 
        shear_factor =  1 / np.tan((90-self.sweep_angle) * np.pi / 180)    # = cotangens
        _y = _y - _x * shear_factor

        # undo scale 
        xn = np.round(_x / self.span, 10)
        yn = np.round(_y / self.chord_root, 10)

        # undo banana of reference line 
        yn = yn - self.n_ref_line.at (xn, fast=False)

        # undo move reference line
        cr_0 = self.n_chord_ref.at (0)
        yn = yn - cr_0

        return xn, yn 




    def t_plan_to_ref (self, x : float|Array|list, y : float|Array|list) -> ...:
        """
        Transforms planform(wing) coordinates into normalized reference line coordinates  
            - reverse of 'transform_ref_to_plan' 
        """

        # sanity - convert list to np.array
        if isinstance (x, float):
            _x, _y = x, y
        else: 
            _x, _y = np.array (x), np.array (y)

        # undo shear 
        shear_factor =  1 / np.tan((90-self.sweep_angle) * np.pi / 180)    # = cotangens
        _y = _y - _x * shear_factor

        # undo scale 
        xn = np.round(_x / self.span, 10)
        yn = np.round(_y / self.chord_root, 10)

        # undo move reference line
        cr_0 = self.n_chord_ref.at (0)
        yn = yn - cr_0

        return xn, yn 



    def t_norm_to_span (self, xn : float|Array|list, yn : float|Array|list) -> ...:
        """
        Transforms normalized coordinates xn,yn into x 0..span, yn 0..1 
 
        Args:
            xn, yn: normalized, either float, list or Array to transform 
        Returns:
            x: transformed x span coordinates  
            y: equals yn  
        """

        # sanity - convert list to np.array
        if isinstance (xn, float):
            _xn, _yn = xn, yn
        else: 
            _xn, _yn = np.array (xn), np.array (yn)

        # scale 
        y = _yn
        x = np.round (_xn * self.span, 10)

        return x, y 


    def t_span_to_norm (self, x : float|Array|list, yn : float|Array|list) -> ...:
        """
        Transforms spanwise x coordinates x and normalized yn into normed xn,yn  
 
        Args:
            x: as span wise coordinates, either float, list or Array to transform 
            yn: normalized, either float, list or Array to transform 
        Returns:
            xn, yn: normalized 
        """

        if isinstance (x, float):
            xn, yn = x, yn
        else: 
            # sanity - convert list to np.array
            xn, yn = np.array (x), np.array (yn)

        xn = np.round (xn / self.span, 10)

        return xn, yn 
