#!/usr/bin/env pythonupper
# -*- coding: utf-8 -*-

"""  

The "Artists" to plot a airfoil object on a pg.PlotItem 

"""
from enum                       import Enum
from math                       import isclose
import html 

from PyQt6.QtGui                import QColor, QFont, QImage, QBrush, QPen, QTransform, QPainterPath, QPainter
from PyQt6.QtCore               import Qt, pyqtSignal

import pyqtgraph as pg

from airfoileditor.base.math_util             import interpolate
from airfoileditor.base.artist                import *
from airfoileditor.base.common_utils          import *
from airfoileditor.base.widgets               import Widget, style
from airfoileditor.model.airfoil              import GEO_BASIC
from airfoileditor.model.polar_set            import *

from ..model.wing               import Wing
from ..model.wing_reference     import Reference_Wing
from ..model.planform           import (Planform, N_Distrib_Bezier,
                                        WingSection, WingSections, Flaps, Flap)
from ..model.image_definition   import Image_Definition
from ..model.VLM_wing           import VLM_OpPoint, VLM_Polar, VLM_Var, VLM_Wing, VLM_KPI, RE_MIN
from ..model.planform_mesh      import Planform_Mesh, Mesh_Strategy
from ..model.wing_solid         import Status, Solid_Message, Wing_Solid, STRAK_DEV_WARN


import logging
logger = logging.getLogger(__name__)
# logger.setLevel(logging.DEBUG)


# -------- Colors ------------------------


COLOR_PLANFORM      = QColor ('whitesmoke')
COLOR_LE            = QColor ('whitesmoke')
COLOR_TE            = QColor ('coral')

COLOR_BOX           = QColor ('dodgerblue')

COLOR_CHORD         = QColor ('paleturquoise')
COLOR_REF_LINE      = QColor ('springgreen')
COLOR_BANANA        = QColor ('khaki')
COLOR_SECTION       = QColor ('deeppink')
COLOR_EXTRA_SECTION = QColor ('gold').darker (120)
COLOR_REF_PC2       = QColor ('magenta').darker(120)


def style_color (aStyle : style, background : bool = False) -> QColor:
    """ 
    Color of the common widget style (e.g. style.WARNING) - so it's the same in artists, widgets and toaster.
    Taken from the dark theme as diagrams are always dark. Returns a new QColor which may be modified.
    """
    index = Widget.DARK_INDEX + (Widget.BG_INDEX_OFFSET if background else 0)
    return QColor (aStyle.value [index])



_VLM_VAR_BASE = {VLM_Var.CL, VLM_Var.CD,                                # 'plain/total' family vars
                 VLM_Var.LIFT_SPAN, VLM_Var.DRAG_SPAN,
                 VLM_Var.ALPHA_EFF,
                 VLM_Var.CM, VLM_Var.MOMENT_SPAN, 
                 VLM_Var.WING_CL, VLM_Var.WING_DRAG,             
                 VLM_Var.WING_CD, VLM_Var.WING_GLIDE, 
                 VLM_Var.WING_MOMENT, VLM_Var.WING_CM, VLM_Var.WING_LIFT,
                 VLM_Var.WING_VTAS, VLM_Var.WING_V_Z}

_VLM_VAR_ALPHA_AXIS = {VLM_Var.Y, VLM_Var.WING_ALPHA}
_VLM_VAR_CL_AXIS    = {VLM_Var.CL, VLM_Var.WING_CL, VLM_Var.WING_LIFT}


def pen_vlm_var (xyvars : tuple[VLM_Var, VLM_Var], is_main_polar=True) -> QPen:
    """ return a QPen for a xyvars pair - styled by whichever var is not the axis var """

    x_var, y_var = xyvars

    # find the main var to plot of xyVars
    if x_var in _VLM_VAR_ALPHA_AXIS:
        main_var = y_var
    elif y_var in _VLM_VAR_ALPHA_AXIS:
        main_var = x_var
    elif x_var in _VLM_VAR_CL_AXIS:
        main_var = y_var
    elif y_var in _VLM_VAR_CL_AXIS:
        main_var = x_var
    else:
        main_var = None

    if main_var is None:
        # Neither variable is an axis; prefer a sub-variant over a base variable.
        priority = lambda var: 0 if var in _VLM_VAR_BASE else 1
        main_var = y_var if priority (y_var) >= priority (x_var) else x_var

    # default pen style
    if is_main_polar:
        style = Qt.PenStyle.SolidLine
    else:
        style = Qt.PenStyle.DashLine


    if main_var in _VLM_VAR_BASE:
        if is_main_polar:
            color, width, alphaF = 'whitesmoke', 2.0, 1.0
        else:
            color, width, alphaF = COLOR_REF_PC2, 1.0, 1.0
            style = Qt.PenStyle.SolidLine    

    elif 'IND' in main_var.name or 'VLM' in main_var.name:
        if is_main_polar:
            color, width, alphaF = 'firebrick', 1.0, 1.0
        else:
            color, width, alphaF = 'firebrick', 1.0, 0.8

    elif 'AIRFOIL' in main_var.name:
        if is_main_polar:
            color, width, alphaF = 'aquamarine', 1.0, 1.0
        else:
            color, width, alphaF = COLOR_REF_PC2, 1.0, 0.8

    elif main_var == VLM_Var.ALPHA:
        color, width, alphaF = 'dodgerblue', 1.0, 1.0
    else:
        color, width, alphaF = 'gray', 1.0, 1.0

    if ('MAX' in main_var.name or 'MIN' in main_var.name):
        style = Qt.PenStyle.DashDotLine

    qcolor = QColor (color)
    qcolor.setAlphaF (alphaF)

    return pg.mkPen (qcolor, width=width, style=style)



# -------- coordinate systems ------------------------


class mode (Enum):
    """ enums for coordinate system an artist is working"""

    DEFAULT       = 0                       # no transformation, use default coordinates of artist

    NORM_NORM     = 1                       # x = 0..1      y = 0..1
    NORM_TO_SPAN  = 2                       # x = 0..span   y = 0..1

    PLANFORM_NORM = 3                       # x = 0..1      y = 0..1
    NORM_TO_PLANFORM = 4                    # x = 0..span   y = 0..chord

    WING_LEFT     = 5                       # x = -fuse..-span  y = chord
    WING_RIGHT    = 6                       # x = +fuse..+span  y = chord

    REF_TO_NORM   = 7                       # x = 0..1      y = 0..1 relative within reference 
    REF_TO_SPAN   = 8                       # x = 0..span   y = 0..1 relative within reference 

    REF_TO_PLAN   = 9                       # x = 0..1      y = 0..1 relative within reference 



# -------- Abstract super class ------------------------

class Abstract_Artist_Planform (Artist):
    """ 
    Superclass for planform artists providing
        - access planform objects and handle scaling 
        - common change signals

    """

    sig_planform_changed     = pyqtSignal ()                    # planform data changed 
    sig_wingSection_selected = pyqtSignal (WingSection)         # new current wingSection 
    sig_wingSection_new      = pyqtSignal (float)               # create new wingsection at 
    sig_wingSection_delete   = pyqtSignal (WingSection)         # delete wingsection  
    sig_wingSection_changed  = pyqtSignal ()                    # wingsection data changed 
    sig_flaps_changed        = pyqtSignal ()                    # flaps hinge line changed


    def __init__ (self, *args, 
                  mode = mode.DEFAULT,                          # coordinate system shall work 
                  show_all_sections = False,                    # show also extra sections for paneling
                  **kwargs):

        self._mode  = mode
        self._show_all_sections = show_all_sections             # show also extra sections for paneling


        super().__init__ (*args, **kwargs)


    @override
    def plot (self):
        """the artist will (re)plot - existing plots will be deleted """

        # override to add coordinate transformations prior to _plot 

        if self.planform is None:
            return super().plot()

        if self._mode == mode.NORM_TO_PLANFORM:  
            self.set_t_fn  (self.planform.t_norm_to_plan)                   # bound method for coordinate transformation
            self.set_tr_fn (self.planform.t_plan_to_norm)                    

        elif self._mode == mode.NORM_TO_SPAN:  
            self.set_t_fn  (self.planform.t_norm_to_span)                   # scale x to span
            self.set_tr_fn (self.planform.t_span_to_norm)            

        elif self._mode == mode.REF_TO_SPAN:  
            self.set_t_fn  (self.planform.t_norm_to_span)                   # scale x to span
            self.set_tr_fn (self.planform.t_span_to_norm)            

        elif self._mode == mode.REF_TO_PLAN:  
            self.set_t_fn  (self.planform.t_ref_to_plan)                    # scale x,y to plan
            self.set_tr_fn (self.planform.t_plan_to_ref)            

        elif self._mode == mode.WING_RIGHT:
            self.set_t_fn  (self.wing.t_plan_to_wing_right)                 # scale span, chord, add fuselage

        elif self._mode == mode.WING_LEFT:
            self.set_t_fn  (self.wing.t_plan_to_wing_left)                  # scale span, chord, add fuselage

        super().plot()


    @property
    def planform (self) -> Planform: 
        return self.data_object

    @property
    def wing (self) -> Wing: 
        return self.planform.wing
    
    @property
    def wingSections (self) -> WingSections:
        return self.planform.wingSections

    @property
    def show_all_sections (self) -> bool:
        """ show all wingSections including extra sections for paneling"""
        return self._show_all_sections
    def set_show_all_sections (self, value: bool):
        """Set whether to show all wing sections including extra sections for paneling."""
        self._show_all_sections = value

    @property
    def wingSections_to_show (self) -> list[WingSection]:
        """ the wingSections to plot - without extra sections for paneling"""

        if self.show_all_sections:
            return self.planform.wingSections
        else:   
            return self.planform.wingSections.without_for_panels

# -------- concrete sub classes ------------------------



class Movable_Polyline (Movable_Curve):
    """Editable polyline using the same points and callbacks as Movable_Curve."""

    CLICK_TOLERANCE = 10.0

    def __init__ (self, *args, **kwargs):
        super().__init__ (*args, **kwargs)
        if self.clickable:
            self.setClickable (True, width=2 * self.CLICK_TOLERANCE)


    def polyline (self) -> tuple[list, list]:
        """Return the preview coordinates, including any derived endpoints."""
        return self.points_xy()


    def _section_near_click (self, x: float, y: float,
                             intersections: list[tuple[WingSection, float, float]]) -> WingSection | None:
        """Return the nearest candidate intersection within ten viewport pixels."""
        view = self.getViewWidget()
        if view is None:
            return None
        click = view.viewportTransform().map (self.mapToScene (pg.Point (x, y)))
        nearest = None
        distance_min = self.CLICK_TOLERANCE ** 2
        for section, px, py in intersections:
            pos = view.viewportTransform().map (self.mapToScene (pg.Point (px, py)))
            distance = (pos.x() - click.x()) ** 2 + (pos.y() - click.y()) ** 2
            if distance <= distance_min:
                nearest = section
                distance_min = distance
        return nearest


    @override
    def _update_curve (self):
        """The control points already define the polyline."""


    @override
    def _update_curve_item (self):
        """Show straight segments between the current control points."""
        if self._curve_item:
            self._curve_item.setData (*self.polyline())
            self._curve_item.show()


    @override
    def _moving_point (self, aPoint: Movable_Point):
        """Update both the clickable line and the temporary preview."""
        super()._moving_point (aPoint)
        self.setData (*self.polyline())


    @override
    def mouseClickEvent (self, ev: MouseClickEvent):
        """Handle Ctrl-click without allowing rejected clicks to select the curve."""
        if self.clickable and ev.button() == Qt.MouseButton.LeftButton \
                and ev.modifiers() & Qt.KeyboardModifier.ControlModifier \
                and self.mouseShape().contains (ev.pos()) \
                and self._add_point (ev.pos().x(), ev.pos().y()):
            ev.accept()
        else:
            ev.ignore()



class Ref_Line_Artist (Abstract_Artist_Planform):
    """
    Plot the reference line either
        - mode PLANFORM
    """

    def _plot (self): 

        if self._mode == mode.WING_LEFT or self._mode == mode.WING_RIGHT:
            x, y = self.planform.ref_polyline()
        else:
            x, y = self.planform.n_ref_line.polyline ()

        pen   = pg.mkPen(COLOR_REF_LINE, width=1.5)
        self._plot_dataItem  (x, y, name="Chord Reference Line", pen = pen, antialias = True, zValue=4)

        # mouse helper to change ref line 

        if self.show_mouse_helper:

            if self.planform.n_distrib.isBezier:
    
                pt = self.Movable_Ref_Line_Bezier (self._pi, self.planform, 
                                            t_fn = self.t_fn, tr_fn = self.tr_fn, 
                                            movable=True, color=COLOR_REF_LINE,
                                            on_changed=self.sig_planform_changed.emit)
                self._add (pt) 

                if self.planform.n_ref_line.is_straight_line():
                    msg = "Reference line: Ctrl-click to add point for 'banana'"
                else: 
                    msg = "Reference line: Move Bezier control points to modify, shift-click to remove 'banana' points"
                self.set_help_message (msg)

            elif self.planform.n_ref_line.is_polyline and self._mode == mode.REF_TO_PLAN:

                pt = self.Movable_Ref_Line_Polyline (
                                            self._pi, self.planform, t_fn=self.t_fn, tr_fn=self.tr_fn,
                                            movable=True, color=COLOR_REF_LINE,
                                            on_changed=self.sig_planform_changed.emit)
                self._add (pt)

                self.set_help_message (
                    "Reference line: Ctrl-click at a chord-defining section to add a kink, "
                    "move vertically, shift-click to remove")


    class Movable_Ref_Line_Polyline (Movable_Polyline):
        """Edit reference-line points attached to chord-defining sections."""

        class Movable_Kink_Point (Movable_Curve_Point):
            """Show a kink's offset from the straight reference line."""

            @override
            def label_moving (self, *args):
                """Return the label shown on hover and while moving."""
                if self._jpoint.fixed:
                    return super().label_moving (*args)
                parent = self.parentItem()
                if not isinstance (parent, Ref_Line_Artist.Movable_Ref_Line_Polyline):
                    raise TypeError ("Kink point requires a reference-line polyline parent")
                offset = parent._ref_line.displacement_from_straight (*self.xy)
                return f"{self.name} {offset:+.1f}mm"


        def __init__ (self, pi: pg.PlotItem, planform: Planform,
                      t_fn=None, tr_fn=None, **kwargs):
            self._pi = pi
            self._planform = planform
            self._ref_line = planform.n_ref_line
            self._t_fn, self._tr_fn = t_fn, tr_fn

            jpoints, self._sections = self._ref_line.jpoints ()
            jpoints = JPoint.transform (jpoints, transform_fn=self._t_fn)

            super().__init__ (jpoints, movable_point_class=self.Movable_Kink_Point, **kwargs)


        @override
        def _add_point (self, x: float, y: float) -> bool:
            """Insert only when the click is near an eligible intersection."""
            candidates = []
            for section in self._ref_line.available_kink_sections:
                xn = section.xn
                yn = self._ref_line.at (xn)
                px, py = self._t_fn (xn, yn) if self._t_fn else (xn, yn)
                candidates.append ((section, px, py))

            section = self._section_near_click (x, y, candidates)
            if section is None:
                return False
            if not self._ref_line.add_point (section):
                return False
            super()._finished_point (None)
            return True


        @override
        def _finished_point (self, aPoint: Movable_Point | None):
            """Save a moved point's normalized offset after the drag finishes."""

            if aPoint is not None:
                section = self._sections[aPoint.id]
                if section is not None:
                    _, yn = self._tr_fn (aPoint.x, aPoint.y) if self._tr_fn else (aPoint.x, aPoint.y)
                    self._ref_line.set_point (section, float(yn))
            super()._finished_point (aPoint)


        @override
        def _delete_point (self, aPoint: Movable_Point):
            """Remove the section's point and refresh after the click event."""
            
            section = self._sections[aPoint.id]
            if section is not None and self._ref_line.remove_point (section):
                super()._finished_point (None)



    class Movable_Ref_Line_Bezier (Movable_Curve):
        """
        pg.PlotCurveItem representing a Bezier based reference line. 

        The Bezier curve can be changed by the control points.
            - either 2 or 3 points 
            - add/delete 3rd point 
        """

        class Movable_Ref_Line_Point (Movable_Curve_Point):
            """ 
            Represents one control point of Movable_Ref_Line_Bezier
                - subclassed to get individual label 
            """

            def __init__ (self, *args, **kwargs):
                super().__init__ (*args, **kwargs)

                self._show_label_static = not self._jpoint.fixed               # label only if movable (banana)


            @override
            def label_static (self, *_) -> str:
                """ the static label - can be overloaded """
                if not self._jpoint.fixed:
                    return f"{self.name}" 
                else:
                    return None

            @override
            def label_moving (self,x,y):
                """ nice label for hover and moving """

                if self._jpoint.fixed:
                    return ""
                else: 
                    return f"{self.name} {y:.1f}mm at {x:.1f}mm"



        def __init__ (self, pi : pg.PlotItem, 
                      planform : Planform,
                      t_fn = None, tr_fn = None,                                # transformation
                      **kwargs):

            self._pi = pi
            self._planform = planform
            ref_line = planform.n_ref_line
            if not ref_line.is_bezier:
                raise ValueError ("Bezier reference-line editor requires a Bezier reference line")
            self._ref_line = ref_line

            self._t_fn, self._tr_fn  = t_fn, tr_fn

            # scale x-coordinate of Bezier jpoints depending on mode 
            jpoints = self._ref_line.jpoints ()
            jpoints = JPoint.transform (jpoints, transform_fn = self._t_fn)

            super().__init__(jpoints, movable_point_class=self.Movable_Ref_Line_Point, **kwargs)


        @override
        @property
        def u (self) -> list:
            """ the Bezier u parameter """
            return np.linspace(0.0, 1.0, num=25)            # just a few points for speed 


        @override
        def _add_point (self, x: float, y: float) -> bool:
            """ handle add point - will be called when ctrl_click on Bezier """

            # limit n of control points 
            if len(self.jpoints) >= 8: return False   

            # find insertion point 

            px     = np.array( self.points_xy ()[0]) 
            px_new = x

            idx = np.searchsorted(px, px_new)
            idx = clip (idx, 1, len(px)-1)                  # between start and end tangent point

            jpoints = self.jpoints
            jpoints.insert (idx, JPoint ((x,y)))

            logger.debug (f"Bezier point added at x={x} y={y}")

            self._finished_point (None, jpoints=jpoints)

            return True
            

        @override
        def _finished_point (self, aPoint : Movable_Point|None, jpoints : list[JPoint]|None = None):
            """ slot - point move is finished - write back control points"""

            if jpoints is None:
                jpoints = self.jpoints
            jpoints = JPoint.transform (jpoints, transform_fn = self._tr_fn)
            self._ref_line.bezier_from_jpoints (jpoints)

            super()._finished_point (aPoint)






class Planform_Box_Artist (Abstract_Artist_Planform):
    """ 
    Plot box arround planform contour (only if show_mouse_helper)
        - Modify chord_root and span 
        - mode PLANFORM
    """

    def __init__ (self, *args, show_angles=False, **kwargs):

        self._show_angles    = show_angles                    # show angles at root chord
        super().__init__ (*args, **kwargs)


    def _plot (self): 

        if not self.show_mouse_helper: return

        x, y = self.planform.box_polygon ()

        color = COLOR_BOX
        pen   = pg.mkPen(color, width=1, style=Qt.PenStyle.DotLine)

        self._plot_dataItem  (x, y, pen = pen, antialias = False, zValue=1)

        # movable root chord and tip  

        pt = self.Movable_Chord_Root    (self._pi, self.planform, color=color,
                                         label_anchor = (0.1,-0.2),
                                         on_changed=self.sig_planform_changed.emit)
        self._add (pt) 
        pt = self.Movable_Span          (self._pi, self.planform, color=color, 
                                         label_anchor = (0.1,-0.2),
                                         on_changed=self.sig_planform_changed.emit)
        self._add (pt) 
        pt = self.Movable_Angle         (self._pi, self.planform, color=color, 
                                         label_anchor = (0.1,1.2),
                                         on_changed=self.sig_planform_changed.emit)
        self._add (pt) 

        # angle of le and te at root 
        if self._show_angles: 
            x, le_y, te_y = self.planform.le_te_polyline()

            xa, ya = x[0], le_y[0]
            root_le_angle = self.planform.root_le_angle    
            self._plot_point (xa, ya, size=0, text=f"LE {root_le_angle:g}°", anchor=(1.1,0.5),
                            textColor=Artist.COLOR_HINT)

            root_te_angle = self.planform.root_te_angle   
            xa, ya = x[0], te_y[0]
            self._plot_point (xa, ya, size=0, text=f"TE {root_te_angle:.2f}°", anchor=(1.1,0.5),
                            textColor=Artist.COLOR_HINT)
    
        self.set_help_message ("Planform: Use control points of the enclosing box to modify root chord, span and sweep angle")



    class Movable_Box_Point (Movable_Point):
        """ 
        Abstract: A point of box to change planform. 
        """
        name = "Box Point"

        def __init__ (self, pi : pg.PlotItem, 
                      planform : Planform, 
                      movable = True,
                      label_anchor = (0,0),
                      **kwargs):

            self._pi = pi
            self._planform = planform

            self._tmp_box_item = None 
            self._tmp_planform_item = None 

            super().__init__(self._point_xy(), movable=movable, label_anchor = label_anchor,
                             symbol='s', size=Artist.SIZE_SMALL, show_label_static = movable,**kwargs)


        def _point_xy (self) -> tuple: 
            """ x,y coordinates of point """
            raise NotImplementedError

        @override
        def _moving (self):
            """ self is moved"""
            # override by subclass to set planform
            self.setPos(self._point_xy())                   # update point position              
            self._plot_tmp_box()                            # update tmp lines                 
            self._plot_tmp_planform()


        def _plot_tmp_planform (self):
            """ create or update temp planform dashed outline """

            x,y = self._planform.polygon()

            if self._tmp_planform_item is None:
                pen = pg.mkPen(QColor(COLOR_PLANFORM).darker(150), width=1, style=Qt.PenStyle.DashLine)
                p = pg.PlotDataItem  (x, y, pen = pen, antialias = False)
                p.setZValue (2)

                self._pi.addItem (p)
                self._tmp_planform_item = p
            else:
                self._tmp_planform_item.setData (x,y)


        def _plot_tmp_box (self):
            """ create or update temp dashed reference line """

            x,y = self._planform.box_polygon()

            if self._tmp_box_item is None:
                pen = pg.mkPen(QColor(COLOR_BOX).darker(100), width=1, style=Qt.PenStyle.DashLine)
                p = pg.PlotDataItem  (x, y, pen = pen, antialias = False)
                p.setZValue (2)

                self._pi.addItem (p)
                self._tmp_box_item = p
            else:
                self._tmp_box_item.setData (x,y)


        @override
        def label_hover (self, *_):
            return self.label_static()


        @override
        def _finished (self, _):
            """ slot - point moving is finished"""

            if self._tmp_box_item is not None:
                self._pi.removeItem (self._tmp_box_item)
                self._tmp_box_item = None 
            if self._tmp_planform_item is not None:
                self._pi.removeItem (self._tmp_planform_item)
                self._tmp_planform_item = None 

            self._changed()



    class Movable_Angle (Movable_Box_Point):
        """ Point of the Box to change the angle. """
        name = "Angle"

        @override
        def _point_xy (self) -> tuple:  
            box_x, box_y = self._planform.box_polygon()         # upper right corner of box 
            return box_x[1], box_y[1]      

        @override
        def _moving (self, _):
            angle = np.arctan (self.y /self.x) * 180 / np.pi
            self._planform.set_sweep_angle (angle)              # update chord of planform 
            super()._moving ()

        @override
        def label_static (self, *_):
            return f"{self.name} {self._planform.sweep_angle:g}°"
        
        @override
        def label_moving (self, *_):
            return f"{self._planform.sweep_angle:.2f}°"



    class Movable_Chord_Root (Movable_Box_Point):
        """ Root point of planform to change chord """
        name = "Chord"

        @override
        def _point_xy (self) -> tuple: 
            box_x, box_y = self._planform.box_polygon()         # middle point of right line
            return box_x[3],  box_y[3] 

        @override
        def _moving (self, _):
            self._planform.set_chord_root (self.y)              # update chord of planform 
            super()._moving ()

        @override
        def label_static (self, *_):
            return f"{self.name} {self._planform.chord_root:g}mm "

        @override
        def label_moving (self, *_):
            return f"{self._planform.chord_root:g}mm "



    class Movable_Span (Movable_Box_Point):
        """ Tip point of planform to change span"""
        name = "Half Span"

        @override
        def _point_xy (self) -> tuple: 
            box_x, box_y = self._planform.box_polygon()         # middle point of right line
            return box_x[1], box_y[2]       

        @override
        def _moving (self, _):
            self._planform.set_span (self.x)                # update span of planform 
            super()._moving ()

        @override
        def label_static (self, *_):
            return f"{self.name} {self._planform.span:g}mm "
    
        @override
        def label_moving (self, *_):
            return f"{self._planform.span:g}mm "




class Norm_Chord_Artist (Abstract_Artist_Planform):
    """
    Plot the normed chord 
        - mode DEFAULT (normed in span)
        - mode NORM
    """
    def __init__ (self, *args, 
                  as_contour=False, 
                  **kwargs):
        
        self._as_contour    = as_contour                                # whether to plot just as contour

        super().__init__(*args, **kwargs)

    @property
    def as_contour (self) -> bool:
        """ plot just as contour if True """
        return self._as_contour
    def set_as_contour (self, as_contour: bool):
        self._as_contour = as_contour


    def _plot (self): 

        if self._mode == mode.NORM_NORM:
            x, yn = self.planform.n_distrib.polyline()
            t_fn, tr_fn = self.t_fn, self.tr_fn
        else: 
            x, yn = self.planform.cn_polyline ()
            t_fn, tr_fn = self.planform.t_norm_to_span, self.planform.t_span_to_norm 
 
        name       = "Chord distribution"
        color      = COLOR_CHORD

        if self.as_contour:
            pen, brush = pg.mkPen(color, width=1, style=Qt.PenStyle.DashLine), None
            antialias = False
        else:
            pen, brush = pg.mkPen(color, width=2), pg.mkBrush (color.darker (600))
            antialias = True

        self._plot_dataItem  (x, yn, pen = pen, name=name, antialias = antialias, 
                              fillLevel=0.0, fillBrush=brush,  zValue=1)

        # Chord Bezier curve based - move control points  

        if self.show_mouse_helper and self.planform.n_distrib.isBezier:
 
            pt = self.Movable_Chord_Bezier (self._pi, self.planform,
                                            t_fn = t_fn, tr_fn = tr_fn, 
                                            movable=True, color=color.darker(120),
                                            on_changed=self._on_bezier_changed)
            self._add (pt) 

            self.set_help_message ("Chord distribution: Move Bezier control points to modify, " + \
                                   "ctrl-click to add, shift-click to remove.")

        # Chord trapezoidal - defined by wing sections

        elif self.planform.n_distrib.isTrapezoidal:

            pass

        
    def _on_bezier_changed (self): 
        """ callback of movable bezier """

        # the order of wingSections could have changed 
        #   with fixed pos and fixed chord sections
        self.wingSections.check_n_repair ()

        self.sig_planform_changed.emit()



    class Movable_Chord_Bezier (Movable_Curve):
        """
        pg.PlotCurveItem/UIGraphicsItem which represents 
        a Bezier based chord distribution. 
        """
        def __init__ (self, pi : pg.PlotItem, 
                      planform = Planform, 
                      t_fn = None, tr_fn = None,                                # transformation
                      **kwargs):

            self._pi = pi
            self._planform = planform
            self._norm_chord : N_Distrib_Bezier = self._planform.n_distrib
            self._t_fn, self._tr_fn  = t_fn, tr_fn

            jpoints = self._norm_chord.bezier_as_jpoints ()
            jpoints = JPoint.transform (jpoints, transform_fn = self._t_fn)

            super().__init__(jpoints, **kwargs)


        @override
        @property
        def u (self) -> list:
            """ the Bezier u parameter array """
            return np.linspace(0.0, 1.0, num=50)


        @override
        def _moving_point (self, aPoint : Movable_Point):
            """ slot - point is moved by mouse """
            # overridden to check if planform is still tapered

            points_sav =  self.curve.cpoints[:]             # save for rollback

            self.curve.set_cpoints(*self.points_xy())       # update of bezier
            x,y = self.curve.eval(self.u)

            # tapered planform? - check if slope (dy) of Bezier becomes positive 

            dx = np.diff (x,1)                              # dx should be >= 0.0 
            dy = np.diff (y,1)                              # dy should be <= 0.0 

            if np.amax (dy) > 0.0 or np.amin (dx) < 0.0:
                # roll back 
                i = aPoint.id 
                self.curve.set_cpoints (points_sav)
                aPoint.setPos_silent   (points_sav[i])
                return
            else: 
                super()._moving_point (aPoint)

        @override
        def _update_curve_item (self):
            """ update bezier curve item from bezier"""

            # a straight line segment from root is added to bezier 
            if self._curve_item: 
                x,y = self.curve.eval(self.u)                  
                x,y = np.concatenate([[0.0],x]), np.concatenate([[1.0],y])
                self._curve_item.setData (x, y)
                self._curve_item.show()


        @override
        def _add_point (self, x:float, y:float) -> bool:
            """ handle add point - will be called when ctrl_click on Bezier """

            # limit n of control points 
            if len(self.jpoints) >= 8: return False  

            # find insertion point 

            px     = np.array( self.points_xy ()[0]) 
            px_new = x

            idx = np.searchsorted(px, px_new)
            idx = clip (idx, 2, len(px)-2)                  # between start and end tangent point

            jpoints = self.jpoints
            jpoints.insert (idx, JPoint ((x,y)))

            logger.debug (f"Bezier point added at x={x} y={y}")

            self._finished_point (None, jpoints=jpoints)

            return True


        @override
        def _delete_point (self, aPoint : Movable_Point):
            """ slot - point should be deleted """

            # a minimum of 2 control points 
            if len(self.jpoints) <= 4: return   

            # do not delete first and last 2 control points 
            i = aPoint.id
            if i > 1 and i < (len(self.jpoints) -2):
                super()._delete_point (aPoint)


        @override
        def _finished_point (self, aPoint, jpoints : list[JPoint]|None = None):
            """ slot - point move is finished """
            # write back control points into original bezier 
            if jpoints is None:
                jpoints = self.jpoints
            self._norm_chord.bezier_from_jpoints (jpoints, transform_fn = self._tr_fn)
            super()._finished_point (aPoint)




class Planform_Artist (Abstract_Artist_Planform):
    """
    Plot the Planform
        - mode NORM_PLANFORM
        - mode PLANFORM
        - mode WING_RIGHT, WING_LET
    """

    def __init__ (self, *args, 
                  mode = mode.DEFAULT,
                  as_contour = False,                               #  planform as outline 
                  **kwargs):

        self._as_contour = as_contour           
        super().__init__ (*args, mode = mode, **kwargs)


    @property 
    def as_contour (self):
        """ show planform as one contour - and not le and te separatly"""
        return self._as_contour


    def _plot (self): 

        # plot planform in a single contour 

        if self.as_contour:

            x, y = self.planform.polygon () 

            self._plot_dataItem  (x, y, pen=pg.mkPen(COLOR_LE, width=1.5), antialias=True, zValue=3,
                                    name=f"{self.planform}")
            
        # plot planform by leading and trailing edge 

        else: 
            x, le_y, te_y = self.planform.le_te_polyline () 

            le_item = self._plot_dataItem  (x, le_y, pen=pg.mkPen(COLOR_LE, width=2), antialias=True, 
                                  zValue=3, name=f"Leading edge")
            
            te_item = self._plot_dataItem  (x, te_y, pen=pg.mkPen(COLOR_TE, width=2), antialias=True, 
                                  zValue=3, name=f"Trailing edge")

            # fill area between leading and trailing edge

            brush = pg.mkBrush(QColor(COLOR_LE).darker(800))
            fill_item = pg.FillBetweenItem(le_item, te_item, brush=brush)
            fill_item.setZValue(0)
            self._add (fill_item)



class Neutral_Point_Artist (Abstract_Artist_Planform):
    """
    Plot Neutral Point 
    """

    class _Antialiased_Target (pg.TargetItem):
        def paint (self, painter, *args):
            painter.save()
            painter.setRenderHint (QPainter.RenderHint.Antialiasing, True)
            super().paint (painter, *args)
            painter.restore()

    def __init__ (self, *args, centered : bool = False, **kwargs):
        """
        Args:
            centered: put the NP on the symmetry axis (x=0) - NP of a full wing
        """
        self._centered = centered
        super().__init__ (*args, **kwargs)


    def _plot (self): 

        _, _, _, _, np = self.wing.wing_data ()

        symbol = QPainterPath()
        for angle in (0, 180):
            symbol.moveTo (0, 0)
            symbol.arcTo (-0.5, -0.5, 1, 1, angle, 90)
            symbol.closeSubpath()

        color = QColor ('#d0d0d0')
        position = (0.0, np[1]) if self._centered else self.t_fn (np[0], np[1])
        label_opts = {'anchor': (0,1), 'color': QColor(self.COLOR_NORMAL),
                      'fill': pg.mkBrush(0, 0, 0, 200), 'offset': (0,-5),
                      'angle': 0, 'ensureInBounds': False}
        circle = self._Antialiased_Target (pos=position, size=15, pen=pg.mkPen(color, width=1.2),
                                           brush=QColor('black'), symbol='o', movable=False,
                                           label="NP", labelOpts=label_opts)
        circle.setZValue (3)
        self._add (circle)
        sectors = self._Antialiased_Target (pos=position, size=15, pen=pg.mkPen(color, width=1.2),
                                            brush=color, symbol=symbol, movable=False)
        sectors.setZValue (4)
        self._add (sectors)



class VLM_Panels_Artist (Abstract_Artist_Planform):
    """
    Plot the vlm panels of a VLM_Wing
        - mode DEFAULT
    """    

    def __init__ (self, *args, 
                  opPoint_fn = None, 
                  **kwargs):
        
        self._opPointFn     = opPoint_fn                                # bound method to get current opPoint

        self._colorBar          = None 
        self._show_cp_in_panels = False 
        self._show_chord_diff   = False 

        super().__init__ (*args, **kwargs)

    @property
    def planform_mesh (self) -> Planform_Mesh:
        return self.wing.planform_mesh

    @property
    def mesh_strategy (self) -> Mesh_Strategy:
        return self.planform_mesh.strategy

    @property
    def polar (self) -> VLM_Polar:
        """ current wing polar """
        return self.opPoint.polar if self.opPoint else None

    @property
    def opPoint (self) -> VLM_OpPoint:
        """ current opPoint to show (e.g. cp value of panel)"""
        return self._opPointFn() if callable (self._opPointFn) else None


    @property 
    def show_cp_in_panels (self) -> bool:
        """ show colored cp value in panels """
        if (self.opPoint is None or self.polar is None or not self.polar.is_ready or
                self.opPoint.has_vlm_error):
            return False

        return self._show_cp_in_panels

    def set_show_cp_in_panels (self, aBool: bool):
        self._show_cp_in_panels = aBool == True
        self.refresh()


    @property 
    def show_chord_diff (self) -> bool:
        """ show difference between planform and paneled planform """
        return self._show_chord_diff
    
    def set_show_chord_diff (self, aBool: bool):
        self._show_chord_diff = aBool == True 
        self.refresh()



    def _plot (self): 
        """ plot all panels as a colored mesh"""

        # plot outline of parent with le and te dashed - makes only sense for not trapezoidal  

        if not self.planform._n_distrib.isTrapezoidal:
            x, le_y, te_y = self.wing.planform.le_te_polyline () 
            color = COLOR_PLANFORM.darker(150) if not self.wing.is_reference_wing else COLOR_PLANFORM.darker(250)
            pen = pg.mkPen (color, width=1, style=Qt.PenStyle.DashLine)
            self._plot_dataItem  (x, le_y, pen=pen, antialias=False, name="Planform", zValue=2)        
            self._plot_dataItem  (x, te_y, pen=pen, antialias=False, zValue=2)

        # plot vertical lines indicating to much delta between paneled chord and parent chord 

        if self.mesh_strategy.is_trapezoidal:
            if self.show_chord_diff and not self.planform._n_distrib.isTrapezoidal:      # only non-trapezoid make sense 
                for line in self.mesh_strategy.c_diff_lines ():

                    x, y = line[0], line[1]
                    color = style_color (style.WARNING)
                    color.setAlphaF (0.6)
                    self._plot_dataItem  (x, y, pen=pg.mkPen(color, width=6), name="Chord difference", antialias=False, zValue=1)        

        # ! VLM wing coordinates are in [m] - and wing coordinates  

        self._plot_panels ()

        # plot distorted panels and error message for distorted panels 

        if self.wing.vlm_wing.has_distorted_panels:
            self._plot_panels_distorted ()

        if not self.wing.is_reference_wing:
            self.set_help_message ("Paneling of the wing can be customized with 'Paneling Options'")


    def _plot_panels (self):
        """ plot all panels using PColorMeshItem """

        vlm_wing = self.wing.vlm_wing
        # prepare coloring 

        panels_by_stripe = vlm_wing.panels_by_stripe
        n_panels = vlm_wing.n_panels

        if self.show_cp_in_panels:

            # get cp value of panels
            z_panel    = self.opPoint.Cp_viscous_panels
            colorMap   = pg.colormap.get ('viridis')
        else: 
            z_panel = np.zeros (n_panels)
            colorMap   = pg.colormap.get ('CET-L13')
            if not self.show_cp_in_panels:
                positions, colors = colorMap.getStops('byte')
                colors[:, 3] = 100
                colorMap = pg.ColorMap(positions, colors)

        if self.wing.is_reference_wing:
            edgecolors = pg.mkPen(COLOR_REF_PC2.darker(150))
            zValue     = 0  
        else:   
            edgecolors = pg.mkPen (COLOR_BOX)
            zValue     = 1
        

        # build 2d mesh array for PColorMeshItem
        # 
        #   x,y  (nx+1, ny+1)       Mesh coordinates 
        #   z    (nx, ny)           Color value
        #
        #   (x[i+1, j], y[i+1, j])      (x[i+1, j+1], y[i+1, j+1])
        #                 +---------+
        #                 | z[i, j] |
        #                 +---------+
        #   (x[i, j], y[i, j])           (x[i, j+1], y[i, j+1])

        nx = vlm_wing.nx_panels
        ny = vlm_wing.ny_panels

        x = np.repeat(vlm_wing.stations_y[:, np.newaxis], nx + 1, axis=1)
        y = vlm_wing.stations_x
        z = np.asarray(z_panel).reshape(ny, nx)

        # Plot master planform coordinates with span on the horizontal axis.

        x_mm = x * 1000
        y_mm = y * 1000

        p = pg.PColorMeshItem (x_mm,y_mm,z, edgecolors=edgecolors, enableAutoLevels=False, width=1)

        p.setLevels (self._get_mesh_levels (z, dynamic=self.show_cp_in_panels))
        p.setColorMap (colorMap)
        p.setZValue (zValue)

        self._add (p)

        if self.show_cp_in_panels:
            self._add_colorBar (p)
        else: 
            self._remove_colorBar ()

        # P13_x = []
        # P13_y = []
        # ljk_x = []
        # ljk_y = []

        # pen = pg.mkPen (COLOR_BOX.darker(150), width=1)

        # for panel in panels: 
        #     y, x = panel.polygon_2D () 
        #     self._plot_dataItem  (x, y, pen=pen, antialias=False, zValue=1)   
        #     P13_x.append(panel.offset_P1[1]) 
        #     P13_x.append(panel.offset_P3[1]) 
        #     P13_y.append(panel.offset_P1[0]) 
        #     P13_y.append(panel.offset_P3[0]) 
        #     ljk_x.append(panel.offset_l[1]) 
        #     ljk_x.append(panel.offset_j[1]) 
        #     ljk_x.append(panel.offset_k[1]) 
        #     ljk_y.append(panel.offset_l[0]) 
        #     ljk_y.append(panel.offset_j[0]) 
        #     ljk_y.append(panel.offset_k[0]) 

        # pen = pg.mkPen  (color = "red", style=Qt.PenStyle.NoPen)
        # spen = pg.mkPen (color = "red")
        # self._plot_dataItem  (P13_x, P13_y, pen=pen, symbol="o", symbolPen=spen, symbolSize=3, zValue=2)   
        # spen = pg.mkPen (color = "yellow")
        # self._plot_dataItem  (ljk_x, ljk_y, pen=pen, symbol="o", symbolPen=spen, symbolSize=3, zValue=2)   


    @staticmethod
    def _get_mesh_levels (z: np.ndarray, dynamic: bool = False,
                          max_default: float = 3.0) -> tuple[float,float]:
        """Return color levels, optionally using the finite data range."""

        if not dynamic:
            return 0.0, max_default

        finite = np.asarray (z)[np.isfinite (z)]
        if finite.size == 0:
            return 0.0, 1.0

        range_min = float (np.min (finite))
        range_max = float (np.max (finite))
        if range_min == range_max:
            margin = max (abs (range_min) * 0.01, 0.01)
            range_min -= margin
            range_max += margin

        return range_min, range_max


    def _add_colorBar (self, colorMeshItem):
        """ add color bar to show colored panels fo Cp"""

        if self._colorBar is None: 
            self._colorBar = pg.ColorBarItem (width=15, interactive=False, )
            self._colorBar.setImageItem (colorMeshItem) 

            self._colorBar.getAxis('top').setHeight(50)
            self._colorBar.getAxis('bottom').setHeight(20)
            self._colorBar.getAxis('right').setWidth(45)
            self._colorBar.getAxis('left').setWidth(5)
            self._colorBar.getAxis('right').setStyle(showValues=True)

            self._pi.layout.addItem(self._colorBar, 2, 3)
            self._pi.layout.setColumnMinimumWidth ( 3, 50)              # ensure width for color keeps reserved
        else:
            self._colorBar.setImageItem (colorMeshItem)                 # update colorBar

        levels = colorMeshItem.getLevels()
        if levels is not None:
            self._colorBar.setLevels(levels, update_items=False)


    def _remove_colorBar (self):
        """ remove again existing color bar"""
        if self._colorBar is not None: 
            self._pi.layout.removeItem(self._colorBar)
            self._pi.layout.setColumnMinimumWidth ( 3, 0)               # no empty space beside a 3D item to the right
            self._colorBar = None           


    def _plot_panels_distorted (self):
        """ highlight all istorted panels """

        text = 'Some panels are too distorted (sheared) for VLM analysis. To fix this, either:<br>'
        text += '- Reduce the number of x-panels, or<br>'
        text += '- Cut off the wing tip by setting a minimum tip chord.'
        self._plot_text (text, color=QColor("red").darker(120), parentPos = (0.5,0.9), itemPos=(0.5,0.5)) #qcolors.ERROR

        vlm_wing = self.wing.vlm_wing
        for stripe_index, stripe in enumerate(vlm_wing.panels_by_stripe):
            span_root = vlm_wing.stations_y[stripe_index]
            span_tip = vlm_wing.stations_y[stripe_index + 1]
            for panel in stripe:
                if panel.is_distorted:

                    chord, _ = panel.polygon_2D ()
                    span = np.array ([span_root, span_root, span_tip, span_tip, span_root])

                    x_mm = span * 1000
                    y_mm = chord * 1000

                    color = QColor ("red").darker(120)
                    fill_color = QColor (color)
                    fill_color.setAlphaF (0.7)
                    self._plot_dataItem (x_mm, y_mm, pen=pg.mkPen(color, width=4),
                                         fillLevel='enclosed', fillBrush=pg.mkBrush(fill_color),
                                         name="Distorted panel", antialias=False, zValue=2)



class VLM_Chord_Artist (Abstract_Artist_Planform):
    """
    Plot chord of vlm stations (mesh) of a VLM_Wing
    """    

    def __init__ (self, *args, 
                  ref_wing_fn : Callable | None = None, 
                  **kwargs):
        
        self._ref_wing_fn       = ref_wing_fn

        super().__init__ (*args, **kwargs)

    @property 
    def vlm_wing (self) -> VLM_Wing:
        return self.wing.vlm_wing

    @property
    def ref_vlm_wing (self) -> VLM_Wing | None:
        ref_wing : Wing | None = self._ref_wing_fn() if callable(self._ref_wing_fn) else None
        if ref_wing:
            return ref_wing.vlm_wing
        return None
  

    def _plot (self): 

        vlm_wings = [(self.vlm_wing, True)]
        if self.ref_vlm_wing:
            vlm_wings.append((self.ref_vlm_wing, False))

        for vlm_wing, is_main in vlm_wings:
                
            # calculate chord of mesh stations from x_stations

            x_stations  = vlm_wing.stations_y * 1000.0 
            cn_stations = vlm_wing.stations_cn

            if is_main:

                # plot vertical lines for each y_station indicating chord distribution

                pen = pg.mkPen(COLOR_BOX.darker(140), width=1)

                x_pairs  = np.repeat (x_stations, 2)
                cn_pairs = np.column_stack ((np.zeros_like (cn_stations), cn_stations)).ravel ()
                self._plot_dataItem (x_pairs, cn_pairs, pen=pen, 
                                    connect="pairs", antialias=False, zValue=2)

                label = "Mesh Chord" 
                pen = pg.mkPen(COLOR_BOX, width=2)
                brush = pg.mkBrush(COLOR_BOX.darker(800))
                antialias=True
            else: 
                label = "Ref: Mesh Chord"
                pen = pg.mkPen(COLOR_REF_PC2.darker(120), width=1)
                brush = None
                antialias=False

            # plot relative chord distribution 

            self._plot_dataItem (x_stations, cn_stations , pen=pen, name=label,
                                fillBrush=brush, fillLevel=0, 
                                antialias=antialias, zValue=1)



class VLM_OpPoint_Artist (Abstract_Artist_Planform):
    """
    Plot aero results of an OpPoint along span (e.g. Cl, Cd, Alpha, Lift distribution)
    """    

    available_plots = {
        "Lift distribution" :           [VLM_Var.LIFT_SPAN],
        "Drag distribution" :           [VLM_Var.DRAG_SPAN, VLM_Var.DRAG_IND_SPAN],
        "Moment distribution" :         [VLM_Var.MOMENT_SPAN],
        "Cl along span" :               [VLM_Var.CL, VLM_Var.CL_MAX_AIRFOIL, VLM_Var.CL_MIN_AIRFOIL],
        "Cd along span" :               [VLM_Var.CD, VLM_Var.CD_IND, VLM_Var.CD_AIRFOIL],
        "Cm along span" :               [VLM_Var.CM, VLM_Var.CM_VLM, VLM_Var.CM_AIRFOIL],
        "Alpha along span" :            [VLM_Var.ALPHA_EFF, VLM_Var.ALPHA, VLM_Var.ALPHA_IND, VLM_Var.ALPHA0_AIRFOIL]
        }

    def __init__ (self, *args, 
                  polar_fn = None,
                  opPoint_fn = None, 
                  ref_polar_fn = None,
                  ref_opPoint_fn = None,
                  **kwargs):
        
        self._polar_fn       = polar_fn                         # bound method to get current polar
        self._opPoint_fn     = opPoint_fn                       # bound method to get current opPoint
        self._ref_opPoint_fn = ref_opPoint_fn                   # bound method to get reference opPoint
        self._ref_polar_fn   = ref_polar_fn                     # bound method to get reference polar
        self._current_plot   = "Lift distribution"

        super().__init__ (*args, **kwargs)


    @property
    def opPoint (self) -> VLM_OpPoint:
        """ current opPoint to show (e.g. cp value of panel)"""
        return self._opPoint_fn() if callable(self._opPoint_fn) else None

    @property
    def ref_opPoint (self) -> VLM_OpPoint:
        """ current reference opPoint to show (e.g. cp value of panel)"""
        return self._ref_opPoint_fn() if callable(self._ref_opPoint_fn) else None

    @property
    def vlm_polar (self) -> VLM_Polar:
        """ current wing polar """
        return self._polar_fn() if callable(self._polar_fn) else None

    @property
    def ref_vlm_polar (self) -> VLM_Polar:
        """ current reference wing polar """
        return self._ref_polar_fn() if callable(self._ref_polar_fn) else None

    @property
    def vlm_wing (self) -> VLM_Wing:
        """ vlm wing of wing"""
        return self.wing.vlm_wing 

    @property
    def current_plot (self) -> str:
        """ actual plot (key value)to show"""
        return self._current_plot

    def set_current_plot (self, aPlot : str):
        if aPlot in self.available_plots:
            self._current_plot = aPlot

    @property
    def vars (self) -> list[VLM_Var]:
        """ return the list of VLM_Var for the current plot """
        return self.available_plots[self.current_plot]

    def _plot (self): 

        # sanity VLM polar needed
        if self.vlm_polar is None:  
            self._plot_text (f"No VLM T1 polar available", color= "dimgray", fontSize=self.SIZE_HEADER, itemPos=(0.5, 1))
            return    

        # strak airfoils if needed to have polars
        if not self.wingSections.strak_done:
            self.wingSections.do_strak (geometry_class=GEO_BASIC)

        # plot opPoint of the main 

        self._plot_opPoint (self.vlm_polar, self.opPoint, self.vars)

        if self.opPoint:
            # plot total wing values
            self._plot_wing_values (self.vlm_polar, self.vars, self.opPoint.aero_results)

            # error message for error in VLM calculation 
            if self.opPoint.has_vlm_error:
                text = 'VLM error occurred (often because of distorted panels)'         
                self._plot_text (text, color=COLOR_ERROR, itemPos=(0.5,0.5))

                mask = self.opPoint.aero_results [VLM_Var.ERROR_MASK]
                self._plot_critical_stripes (self.opPoint, mask, "VLM error")

        # plot reference polar (if defined)
        if self.ref_vlm_polar is not None and self.ref_opPoint is not None:
            self._plot_opPoint (self.ref_vlm_polar, self.ref_opPoint, self.vars)



    def _plot_opPoint (self, vlm_polar: VLM_Polar, opPoint : VLM_OpPoint, vars: list[VLM_Var]):
        """Plot the selected vars along span"""

        vlm_wing = vlm_polar.vlm_wing
        is_main_polar = not vlm_polar.is_reference_polar

        # is polar ready to show results - all section polars generated and loaded?
        if not vlm_polar.is_ready:
            n_running = Polar_Task.get_total_n_polars_running()
            if n_running > 0:
                self._plot_text (f"Generating airfoil polars... ({n_running} running)", color= "dimgray", fontSize=self.SIZE_HEADER, itemPos=(0.5, 1))
            elif vlm_polar.error_reason:
                text = '<br>'.join (html.escape (reason) for reason in vlm_polar.error_reason)        
                self._plot_text (text, color=COLOR_ERROR, itemPos=(0.5,0.5))
            else:
                self._plot_text (f"Polar not ready for opPoint - this should not happen", color= "red",  itemPos=(0.5, 1))
            return   

        # get aero results
        aero_results = opPoint.aero_results
        x = aero_results [VLM_Var.Y] * 1000                 # x-axis is always the span-wise y-coordinate in mm

        # plot all opPoint variables 

        critical_plotted = False

        for i, var in enumerate (vars):

            pen = pen_vlm_var ((var, VLM_Var.Y), is_main_polar)

            if is_main_polar and var in [VLM_Var.LIFT_SPAN, VLM_Var.DRAG_SPAN, VLM_Var.MOMENT_SPAN]:
                brush_color = pen.color().darker(200)
                brush_color.setAlphaF(0.3)
                brush = pg.mkBrush (brush_color)
            else:
                brush = None

            antialias = pen.width() > 1.0
            if not var==VLM_Var.CL_MIN_AIRFOIL:
                label     = str(var) if is_main_polar else f"Ref: {var}"
            else:
                label     = ""                              # suppress label for CL_MIN_AIRFOIL
            zValue    = 2 if is_main_polar else 1

            values = aero_results [var]
            if var == VLM_Var.ALPHA_IND:
                values = -values                            # xflr5 convention: show induced angle as negative

            xe, ye = self._extend_to_root_and_tip (vlm_wing, x, values)

            self._plot_dataItem  (xe, ye, pen=pen, name=label, antialias=antialias, zValue=zValue,
                                fillLevel=0.0, fillBrush=brush) 

            if is_main_polar:

                # plot span border once for all variables of this plot 
                if i == 0:
                    self._plot_span_border (xe)

                # plot additional infos 
                mask = aero_results [VLM_Var.MAX_MASK]
                if var == VLM_Var.CL:
                    self._plot_critical_Cl_stripes (opPoint, mask, "Critical range")
                elif var == VLM_Var.CL_MAX_AIRFOIL:
                    self._plot_cl_max_values (opPoint, pen.color())
                elif var == VLM_Var.CL_MIN_AIRFOIL:
                    if vlm_polar.is_T2:
                        self._plot_t2_cl_floor ()
                elif not critical_plotted:
                    critical_plotted = True                 # same stripes for all vars - plot once to avoid stacked alpha
                    self._plot_critical_stripes (opPoint, mask, "Critical range")

                if var == VLM_Var.ALPHA:
                    self._plot_section_twist (vlm_wing, xe, ye, pen.color())


    @staticmethod
    def _extend_to_root_and_tip (vlm_wing : VLM_Wing, x : np.ndarray, y : np.ndarray) -> tuple[np.ndarray, np.ndarray]:
        """ extend x,y with linearly extrapolated values at root and tip section """

        sections_y = vlm_wing.sections_y * 1000
        x_root, x_tip = sections_y[0], sections_y[-1]

        y_root = interpolate (x[0], x[1], y[0], y[1], x_root)
        y_tip  = interpolate (x[-2], x[-1], y[-2], y[-1], x_tip)

        x_ext = np.concatenate (([x_root], x, [x_tip]))
        y_ext = np.concatenate (([y_root], y, [y_tip]))

        return x_ext, y_ext


    def _plot_span_border (self, x : np.ndarray):
        """ plot infinite vertical lines at the root and tip (VLM_Panels color) """

        pen = pg.mkPen (COLOR_BOX, width=1, style=Qt.PenStyle.DotLine)

        for x_border in (x[0], x[-1]):
            line = pg.InfiniteLine (pos=x_border, angle=90, movable=False, pen=pen)
            line.setZValue (1)
            self._add (line)


    def _plot_critical_Cl_stripes (self, opPoint : VLM_OpPoint, mask, label):
        """Plot the active positive or negative airfoil lift limit over critical stripes."""

        if not np.any (mask):
            return

        vlm_wing = opPoint.wing
        results  = opPoint.aero_results

        cl_vlm   = results [VLM_Var.CL_VLM]
        cl_max   = results [VLM_Var.CL_MAX_AIRFOIL]
        cl_min   = results [VLM_Var.CL_MIN_AIRFOIL]

        # pick whichever limit cl_vlm is actually closer to (the one it violated) - cl_vlm
        # alone can no longer tell which limit is active now that a T2 cl_min can be
        # positive too (see seed_cl_min_stripes), so its sign is not a reliable indicator
        near_max = (cl_max - cl_vlm) <= (cl_vlm - cl_min)
        cl_limit = np.where (near_max, cl_max, cl_min)
        y        = results [VLM_Var.Y]
        b        = vlm_wing.stripes_width

        y_ext, cl_ext = self._extend_to_root_and_tip (vlm_wing, y * 1000, cl_limit)
        edges = np.r_[y - b / 2, y[-1] + b[-1] / 2] * 1000
        edges[0], edges[-1] = y_ext[0], y_ext[-1]

        y_crit   = np.column_stack ((edges[:-1], y * 1000, edges[1:])).ravel ()
        cl_crit  = np.interp (y_crit, y_ext, cl_ext)
        self._plot_critical_ranges (vlm_wing, results, mask, y_crit, cl_crit, 3, label, width=10)


    def _plot_critical_stripes (self, opPoint: VLM_OpPoint, mask, label):
        """Plot masked stripe ranges as thick horizontal markers at y=0."""

        if not np.any (mask):
            return

        vlm_wing = opPoint.wing
        results  = opPoint.aero_results

        y = results [VLM_Var.Y]
        b = vlm_wing.stripes_width

        x_crit = np.column_stack ((y - b / 2, y + b / 2)).ravel () * 1000
        x_crit[0], x_crit[-1] = vlm_wing.sections_y[[0, -1]] * 1000
        self._plot_critical_ranges (vlm_wing, results, mask, x_crit, np.zeros_like (x_crit), 2, label)


    def _plot_critical_ranges (self, vlm_wing : VLM_Wing, results, mask,
                               x_coords, values, points_per_stripe, label : str,
                               width=30):
        """Plot prepared stripe ranges with shared tip coloring and one legend entry."""

        if "error" in label.lower():
            # for errors no special tip handling
            tip_mask  = np.zeros_like(results [VLM_Var.Y], dtype=bool)
        else:
            # tip area will have extra color 
            tip_mask = results [VLM_Var.Y] >= 0.95 * vlm_wing.sections_y[-1]

        for stripe_mask, color in ((mask & ~tip_mask, style_color (style.ERROR)),
                                   (mask & tip_mask,  style_color (style.WARNING))):
            if not np.any (stripe_mask):
                continue
            masked_values = np.where (np.repeat (stripe_mask, points_per_stripe), values, np.nan)
            color.setAlphaF (0.6)

            pen = pg.mkPen (color, width=width)
            pen.setCapStyle (Qt.PenCapStyle.FlatCap)            # round caps would extend the range by width/2 at both ends
            
            self._plot_dataItem (x_coords, masked_values, pen=pen, name=label,
                                 connect="finite", antialias=False, zValue=3)
            label = None


    def _plot_cl_max_values (self, opPoint : VLM_OpPoint, color):
        """
        Plot interpolated per-stripe Cl max and the section's resolved Re.
        T2 uses its current local Re; T1 uses its fixed section Re.
        Highlight Re values below RE_MIN as a warning.
        """

        color_max = QColor (color).darker(120)
        color_re  = QColor (self.COLOR_NORMAL).darker(120)

        vlm_polar       = opPoint.polar
        section_polars  = vlm_polar.airfoil_polar_sections
        sections_y      = vlm_polar.vlm_wing.sections_y
        x = sections_y * 1000.0

        results   = opPoint.aero_results
        stripes_y      = results [VLM_Var.Y]
        stripes_cl_max = results [VLM_Var.CL_MAX_AIRFOIL]

        for i, section_polar in enumerate (section_polars):

            cl_max  = float (np.interp (sections_y[i], stripes_y, stripes_cl_max))

            # plot re number - warning if below RE_MIN

            re_used = section_polar.last_re_target
            if re_used is None:
                re_used = section_polar.nominal_re           # not yet resolved - fall back
            text = f"{re_used / 1000.0:.0f}k"
            anchor = (0.5, 2.0)
            if re_used < RE_MIN:
                if i == len(section_polars) - 1:
                    text = f"Re {text} is too low"
                    anchor = (0.1, 2.0)
                re_label_color = style_color (style.WARNING)
            else:
                re_label_color = color_re
            self._plot_point (x[i], cl_max, color=re_label_color, textFill="black", size=0,
                              text=text, textColor=re_label_color, anchor=anchor)

            # plot cl max value at the section

            self._plot_point (x[i], cl_max, color=color_max, textFill="black", size=0, 
                              text=f"{cl_max:.2f}", textColor=color_max, anchor=(0.5,1.1))
        return


    def _plot_section_twist (self, vlm_wing : VLM_Wing, x : np.ndarray, alpha : np.ndarray, color):
        """Plot the twist of each wing section above the alpha curve, with interpolated values in hint color."""

        if not self.wingSections.is_twisted:
            return

        sections_x = vlm_wing.sections_y * 1000.0

        for section, x_section in zip (vlm_wing.sections, sections_x):
            if section.is_for_panels:
                continue                                              # skip helper sections
            alpha_section = float (np.interp (x_section, x, alpha))
            twist_color   = color if section.defines_twist else self.COLOR_HINT
            self._plot_point (x_section, alpha_section, color=twist_color, textFill="black", size=0,
                              text=f"Twist {section.twist:.1f}°", textColor=twist_color, anchor=(0.5, 1.2))


    def _plot_t2_cl_floor (self):
        """
        Shade and mark the cl range below VAL_RANGE_CL_T2[0] in the 'Cl along span'
        plot - T2 has no valid level-flight solution there (see
        VLM_Polar.seed_cl_min_stripes), mirroring VLM_Polar_Artist._plot_t2_cl_floor.
        """

        cl_floor = Polar_Definition.VAL_RANGE_CL_T2[0]

        brush = QColor ("gray")
        brush.setAlphaF (0.2)
        pen   = pg.mkPen (self.COLOR_HINT, width=1, style=Qt.PenStyle.DashLine)
        font  = QFont ()
        font.setPointSize (self.SIZE_SMALL)

        shade = _Region_Out_Of_Range (values=(-_Region_Out_Of_Range.OUT_OF_VIEW, cl_floor),
                                      orientation="horizontal",
                                      movable=False, brush=brush, pen=pg.mkPen (None))
        shade.setZValue (0)
        self._add (shade)

        line = pg.InfiniteLine (pos=cl_floor, angle=0, pen=pen, label=f"CL < {cl_floor:.2f}",
                                labelOpts={'position': 0.9, 'color': self.COLOR_HINT,
                                           'anchors': [(1.1, 0.5), (1.1, 0.5)]})
        line.label.setFont (font)
        line.setZValue (1)
        self._add (line)



    def _plot_wing_values (self, vlm_polar: VLM_Polar, vars: list[VLM_Var], aero_results: dict):
        """plot wing values of opPoint """

        vlm_wing = vlm_polar.vlm_wing

        x = np.max(aero_results [VLM_Var.Y]) * 1000 / 2             # point pos in the middle

        text = ""

        if VLM_Var.CL in vars:
            values = aero_results [VLM_Var.CL]
            value  = aero_results[VLM_Var.WING_CL]
            text   = f"Wing CL: {value:.3f}" if ~np.isnan(value) else "Wing CL: ?"

        elif VLM_Var.LIFT_SPAN in vars:
            values = aero_results [VLM_Var.LIFT_SPAN]
            value  = aero_results[VLM_Var.WING_LIFT]
            text   = f"Wing Lift: {value:.2f}N" if ~np.isnan(value) else "Wing Lift: ?"

        elif VLM_Var.DRAG_SPAN in vars:
            values = aero_results [VLM_Var.DRAG_SPAN]
            value  = aero_results[VLM_Var.WING_DRAG]
            text   = f"Wing Drag: {value:.2f}N" if ~np.isnan(value) else "Wing Drag: ?"

        elif VLM_Var.CD_SPAN in vars or VLM_Var.CD in vars:
            values = aero_results [VLM_Var.CD]
            value  = aero_results[VLM_Var.WING_CD]
            text   = f"Wing CD: {value:.4f}" if ~np.isnan(value) else "Wing CD: ?"

        elif VLM_Var.CM in vars:
            values = aero_results [VLM_Var.CM]
            value  = aero_results[VLM_Var.WING_CM]
            text   = f"Wing CM: {value:.3f}" if ~np.isnan(value) else "Wing CM: ?"

        elif VLM_Var.MOMENT_SPAN in vars:
            values = aero_results [VLM_Var.MOMENT_SPAN]
            value  = aero_results[VLM_Var.WING_MOMENT]
            text   = f"Wing M: {value:.2f}Nm" if ~np.isnan(value) else "Wing M: ?"

        elif VLM_Var.ALPHA in vars:
            values = aero_results [VLM_Var.ALPHA]
            text   = ""
        else:
            return 

        y = np.nanmax (values) / 2 if not np.all (np.isnan (values)) else 0.0

        #-- middle: wing values

        if text:
            self._plot_point (x, y, size=0, text=text, textFill="black", anchor=(0.5,0.0))

        # T2: velocity varies per opPoint (unlike T1, where it's fixed and already shown
        # elsewhere) - show the current opPoint's true air speed right below the wing value
        if vlm_polar.is_T2:
            vtas = aero_results [VLM_Var.WING_VTAS]
            vtas_text = f"v: {vtas:.1f}m/s" if vtas is not None else "v: ?"
            self._plot_point (x, y, size=0, text=vtas_text, textFill="black", anchor=(0.5,-1.0))

        # plot stall indication if any panel is at maximum lift condition
        stall          = np.isnan (aero_results [VLM_Var.WING_CL])
        stall_or_close = np.any (aero_results [VLM_Var.MAX_MASK])
        if stall_or_close:
            stall_text = "Stall starting" if stall_or_close and not stall else "Stall"
            self._plot_point (x, y, size=0, text=stall_text, textColor=style_color (style.ERROR), 
                                anchor=(0.5,1.2))
        #-- bottom: info text

        # moment reference 
        if VLM_Var.CM in vars or VLM_Var.MOMENT_SPAN in vars:
            cm_ref_x = vlm_wing.cm_ref_x * 1000.0
            self._plot_text (f"Moment reference x: {cm_ref_x:.1f}mm (at MAC/4)", color="dimgray", fontSize=self.SIZE_SMALL,
                             parentPos = (0,1), itemPos=(0,1), offset=(55,-60))

        # efficiency factor (e) if available
        elif not np.isnan(aero_results[VLM_Var.WING_EFFICIENCY]):
            e = aero_results[VLM_Var.WING_EFFICIENCY]
            text = f"Efficiency factor: {e:.3f}"
            self._plot_text (text, color="dimgray", fontSize=self.SIZE_SMALL,
                             parentPos = (0,1), itemPos=(0,1), offset=(55,-60))

        # plot info text for viscous loop 
        driver = "NeuralFoil"  if vlm_polar.is_neuralfoil else "XFOIL"
        text = f"Viscous loop based on {driver}" if vlm_polar.use_viscous_loop else f"Linear VLM based on {driver}"
        self._plot_text (text, parentPos=(0,1.0), itemPos=(0,1), offset=(55,-40),color="dimgray", fontSize=self.SIZE_SMALL)

        return



class VLM_Polar_Artist (Abstract_Artist_Planform):
    """Plot the polars of an VLM Wing """

    possible_vars = [VLM_Var.WING_CL, VLM_Var.WING_CD, VLM_Var.WING_GLIDE, VLM_Var.WING_CM, 
                     VLM_Var.WING_ALPHA, 
                     VLM_Var.WING_LIFT, VLM_Var.WING_DRAG, VLM_Var.WING_MOMENT,
                     VLM_Var.WING_VTAS, VLM_Var.WING_V_Z]
    
    additional_plots = {
        VLM_Var.WING_CD :           [VLM_Var.WING_CD_AIRFOIL, VLM_Var.WING_CD_IND],
        VLM_Var.WING_GLIDE:         [VLM_Var.WING_GLIDE_AIRFOIL],
        VLM_Var.WING_DRAG:          [VLM_Var.WING_DRAG_AIRFOIL, VLM_Var.WING_DRAG_IND],
        VLM_Var.WING_CM:            [VLM_Var.WING_CM_AIRFOIL, VLM_Var.WING_CM_VLM],
        }


    def __init__ (self, *args, 
                  xyVars = (VLM_Var.WING_CD, VLM_Var.WING_CL), 
                  polar_fn = None,
                  ref_polar_fn = None,
                  **kwargs):

        self._polar_fn      = polar_fn                      # bound method to get current polar
        self._ref_polar_fn  = ref_polar_fn                  # bound method to get reference polar

        self._show_points   = False                         # show point marker 
        self._xyVars        = xyVars                        # definition of x,y axis
        self._show_level_flight = False                     # show level flight point in polar
        self._show_kpis     = False                         # show key performance indicators (KPIs)

        super().__init__ (*args, **kwargs)


    @property
    def vlm_polar (self) -> VLM_Polar:
        """ current wing polar """
        return self._polar_fn() if callable(self._polar_fn) else None

    @property
    def ref_vlm_polar (self) -> VLM_Polar:
        """ reference VLM polar """
        return self._ref_polar_fn() if callable(self._ref_polar_fn) else None

    @property
    def xyVars(self): return self._xyVars
    def set_xyVars (self, xyVars: Tuple[VLM_Var, VLM_Var]): 
        """ set new x, y variables for polar """
        self._xyVars = xyVars 
        self.refresh()

    @property
    def show_points(self) -> bool:
        return self._show_points
    def set_show_points(self, show: bool):
        self._show_points = show
        self.refresh()

    @property
    def show_level_flight(self) -> bool:
        return self._show_level_flight
    def set_show_level_flight(self, show: bool):
        self._show_level_flight = show
        self.refresh()

    @property
    def show_kpis(self) -> bool:
        return self._show_kpis
    def set_show_kpis(self, show: bool):
        self._show_kpis = show
        self.refresh()


    def _plot (self): 
        """Plot the VLM polar curves in the prepared axes."""

        vlm_polar = self.vlm_polar
        if not vlm_polar:
            self._plot_text (f"Polar not ready... ", color= "dimgray", fontSize=self.SIZE_HEADER, itemPos=(0.5, 1))
            return

        if not vlm_polar.is_ready:
            self._plot_polar_not_ready (vlm_polar)
            return

        self._plot_polar (vlm_polar)

        ref_vlm_polar = self.ref_vlm_polar
        if ref_vlm_polar is not None:
            if not ref_vlm_polar.is_ready:
                self._plot_polar_not_ready (ref_vlm_polar)
                return
            self._plot_polar (ref_vlm_polar)

        if vlm_polar.is_T2:
            self._plot_t2_cl_floor ()

        if self.show_level_flight:
            self._plot_level_flight_point ()

        if self.show_kpis:
            self._plot_kpis ()

        self._plot_info ()


    def _plot_polar (self, vlm_polar: VLM_Polar) -> None:
        """Plot one ready polar's curves."""

        vlm_polar.generate_polar()

        main_polar = not vlm_polar.is_reference_polar
        prefix     = "" if main_polar else "Ref: "
        zValue     = 2 if main_polar else 1
        symbol     = "o" if self.show_points else None

        for xyVars in self._get_additional_plots():
            pen   = pen_vlm_var (xyVars, main_polar)
            label = f"{prefix}{xyVars[1].value} vs {xyVars[0].value}"
            x, y  = vlm_polar.of_vars (xyVars)

            self._plot_dataItem (x, y, name=label, pen=pen, symbol=symbol,
                                 antialias=pen.width() > 1.0, zValue=zValue)


    def _plot_polar_not_ready (self, vlm_polar: VLM_Polar) -> None:
        """Show why a polar is not ready to be plotted."""

        n_running = Polar_Task.get_total_n_polars_running()
        if n_running > 0:
            self._plot_text (f"Generating airfoil polars... ({n_running} running)", color= "dimgray", fontSize=self.SIZE_HEADER, itemPos=(0.5, 1))
        elif vlm_polar.error_reason:
            text = '<br>'.join (vlm_polar.error_reason)
            self._plot_text (text, color=COLOR_ERROR, itemPos=(0.5,0.5))
        else:
            self._plot_text ("Polar not ready for opPoint - this should not happen", color= "red", itemPos=(0.5, 1))


    def _plot_level_flight_point (self):
        """Plot the T1 level-flight or T2 flight-speed point."""

        x_level, y_level = self.vlm_polar.flight_point_vars (self.xyVars)
        if x_level is None or y_level is None:
            point_name = "Flight speed" if self.vlm_polar.is_T2 else "Level flight condition"
            self._plot_text (f"{point_name} outside existing polar range",
                             color="red", itemPos=(0.5, 1))
            return

        y_str = self._round_var(self.xyVars[1], y_level)
        if self.vlm_polar.is_T2:
            text = f"Flight speed {self.vlm_polar.vlm_wing._wing.flight_speed:.1f}m/s"
        else:
            text = f"Level flight {self.xyVars[1]}: {y_str}"

        color       = QColor('gold')
        brush_color = QColor('black')
        brush_color.setAlphaF (0.6); 
        self._plot_point (x_level, y_level, symbol='s', size=10, color=color,  brush=brush_color,
                          text=text, textFill=pg.mkBrush (brush_color), zValue=4,
                          textOffset=(7, 0),anchor=(0, 0.5))

        # show ref polar point if available
        if self.ref_vlm_polar is not None:
            x_ref, y_ref = self.ref_vlm_polar.flight_point_vars (self.xyVars)
            if x_ref is not None and y_ref is not None:

                color       = COLOR_REF_PC2
                brush_color = QColor('black')
                brush_color.setAlphaF (0.6); 

                self._plot_point (x_ref, y_ref, symbol='s', size=10, color=color,  brush=brush_color)


    def _plot_t2_cl_floor (self):
        """
        For a T2 polar, shade and mark the cl range below VAL_RANGE_CL_T2[0] - T2 has no
        valid level-flight solution there (sustained flight would need infinite speed),
        so the generated polar never has opPoints in this range, mirroring the cut
        regions of the delta polar view (see VLM_Polar.seed_cl_min_stripes).
        """

        if VLM_Var.WING_CL not in self.xyVars:
            return

        cl_floor = Polar_Definition.VAL_RANGE_CL_T2[0]
        is_x     = self.xyVars[0] == VLM_Var.WING_CL

        brush = QColor ("gray")
        brush.setAlphaF (0.2)
        pen   = pg.mkPen (self.COLOR_HINT, width=1, style=Qt.PenStyle.DashLine)
        font  = QFont ()
        font.setPointSize (self.SIZE_SMALL)

        region = (-_Region_Out_Of_Range.OUT_OF_VIEW, cl_floor)
        shade  = _Region_Out_Of_Range (values=region, orientation="vertical" if is_x else "horizontal",
                                       movable=False, brush=brush, pen=pg.mkPen (None))
        shade.setZValue (0)
        self._add (shade)

        angle  = 90 if is_x else 0
        anchor = (-0.1, 0.5) if is_x else (1.1, 1.1)
        line = pg.InfiniteLine (pos=cl_floor, angle=angle, pen=pen, label=f"CL < {cl_floor:.2f}",
                                labelOpts={'position': 0.03 if is_x else 0.97, 'color': self.COLOR_HINT,
                                           'anchors': [anchor, anchor]})
        line.label.setFont (font)
        line.setZValue (1)
        self._add (line)


    def _get_additional_plots (self) -> list[Tuple[VLM_Var, VLM_Var]]:
        """ return additional plots to show in polar """

        x_var, y_var = self.xyVars
        xyVars_list = [(x_var, y_var)]

        for add_var in self.additional_plots.get (x_var, []):
            xyVars_list.append ((add_var, y_var))
        for add_var in self.additional_plots.get (y_var, []):
            xyVars_list.append ((x_var, add_var))

        return xyVars_list


    def _plot_kpis (self):
        """Plot the key performance indicators (KPIs) for the currently selected polar axes."""

        def is_plot_like (xvars : list, yvar: VLM_Var) -> bool:
            # True if self.xyVars matches the given xvars and yvar or reversed
            return (self.xyVars[0] in xvars and self.xyVars[1] == yvar) or (self.xyVars[0] == yvar and self.xyVars[1] in xvars)

        kpis = []
        is_T2 = self.vlm_polar.is_T2

        # which kpis should be plotted based on the current xyVars?
        if is_plot_like ([VLM_Var.WING_CL, VLM_Var.WING_ALPHA], VLM_Var.WING_CD):
            kpis = [VLM_KPI.CD_MIN, VLM_KPI.GLIDE_MAX, VLM_KPI.CL_MAX]
            if self.show_level_flight and not is_T2:        # radius minimum needs T1 level-flight CL
                kpis.append(VLM_KPI.RADIUS_MIN)
            if not is_T2:
                kpis.append(VLM_KPI.CD_0)
        elif is_plot_like ([VLM_Var.WING_CL, VLM_Var.WING_ALPHA], VLM_Var.WING_GLIDE):
            kpis = [VLM_KPI.GLIDE_MAX, VLM_KPI.CL_MAX]
        elif is_plot_like ([VLM_Var.WING_CL, VLM_Var.WING_ALPHA], VLM_Var.WING_CL):
            kpis = [VLM_KPI.CL_MAX]
        elif is_plot_like ([VLM_Var.WING_DRAG, VLM_Var.WING_ALPHA], VLM_Var.WING_LIFT):
            kpis = [VLM_KPI.DRAG_MIN, VLM_KPI.GLIDE_MAX]
        elif is_plot_like ([VLM_Var.WING_LIFT, VLM_Var.WING_ALPHA], VLM_Var.WING_GLIDE):
            kpis = [VLM_KPI.GLIDE_MAX]
        elif is_plot_like ([VLM_Var.WING_LIFT, VLM_Var.WING_ALPHA], VLM_Var.WING_LIFT):
            kpis = [VLM_KPI.LIFT_MAX]

        for kpi in kpis:

            # calc the KPI value and corresponding x and y values

            kpi_var, kpi_val, x_val, y_val = self.vlm_polar.kpi_in (kpi, self.xyVars)

            if kpi_val is not None:

                kpi_val_rnd = self._round_var(kpi_var, kpi_val)

                text = f"{kpi.value}: {kpi_val_rnd}" 
                label_html = f"<span style='color:{Artist.COLOR_NORMAL}'>{html.escape(text)}</span>"

                if self.ref_vlm_polar is not None:
                    _, ref_kpi_val, _, _ = self.ref_vlm_polar.kpi_in (kpi, self.xyVars)

                    if ref_kpi_val is not None:
                        improve = (kpi_val - ref_kpi_val) / kpi_val
                        better = improve >= 0.0 if "max" in kpi.value.lower() else improve <= 0.0
                        delta_text  = f"  Δ{improve:+.1%}"
                        delta_color = COLOR_GOOD if better else COLOR_ERROR
                        label_html += f" <span style='color:{delta_color.name()}'>{html.escape(delta_text)}</span>"

                if kpi == VLM_KPI.RADIUS_MIN:
                    anchor     = (1.0, -0.7)
                    textOffset = (-10, 0)
                elif kpi_var in [VLM_Var.WING_CL, VLM_Var.WING_LIFT]:
                    anchor     = (1.0, 0.7)
                    textOffset = (-10, 0)
                else:
                    anchor     = (0, 0.5)
                    textOffset = (10, 0)

                color       = QColor('lightgray')
                brush_color = QColor('black')
                brush_color.setAlphaF (0.6); 
                brush = pg.mkBrush (brush_color)
                self._plot_point (x_val, y_val, symbol='o', size=9, color=color, brush=brush,
                                  textFill=pg.mkBrush (brush_color), html=label_html,
                                  textOffset=textOffset, anchor=anchor)


    def _round_var (self, var: VLM_Var, value) -> float:
        """Round the value based on the variable type."""

        if var in [VLM_Var.WING_CL, VLM_Var.WING_ALPHA]:
            return round(value, 2)
        elif var in [VLM_Var.WING_DRAG, VLM_Var.WING_LIFT]:
            return round(value, 2)
        elif var in [VLM_Var.WING_CD]:
            return round(value, 5)
        elif var in [VLM_Var.WING_GLIDE]:
            return round(value, 1)
        else:
            return round(value, 3)


    def _plot_info (self):
        """Plot polar information for the currently selected axes."""

        vlm_polar = self.vlm_polar
        vlm_wing = vlm_polar.vlm_wing

        # moment reference 
        if VLM_Var.WING_CM in self.xyVars:
            cm_ref_x = vlm_wing.cm_ref_x * 1000.0
            self._plot_text (f"Moment reference x: {cm_ref_x:.1f}mm (at MAC/4)", color="dimgray", fontSize=self.SIZE_SMALL,
                             parentPos = (0,1), itemPos=(0,1), offset=(55,-60))

        # plot info text for viscous loop
        driver = "NeuralFoil"  if vlm_polar.is_neuralfoil else "XFOIL"
        text = f"Viscous loop based on {driver}" if vlm_polar.use_viscous_loop else f"Linear VLM based on {driver}"
        self._plot_text (text, parentPos=(0,1.0), itemPos=(0,1), offset=(55,-40),color="dimgray", fontSize=self.SIZE_SMALL)

        return



class _Region_Out_Of_Range (pg.LinearRegionItem):
    """ shaded region which doesn't take part in the auto range of the view box """

    OUT_OF_VIEW = 1e3

    def dataBounds (self, axis, frac=1.0, orthoRange=None):
        # a region extending 'to infinity' would be part of the auto range (button Fit) 
        #   and zoom the view out to its extent. The stock item returns its region here
        return None


class VLM_Polar_Delta_Artist (Abstract_Artist_Planform):
    """
    Plot the delta between the current VLM polar and a reference polar.
    """

    OUT_OF_VIEW = _Region_Out_Of_Range.OUT_OF_VIEW

    def __init__ (self, *args, 
                  polar_fn : Callable = None,
                  ref_polar_fn : Callable = None,
                  delta_vars_fn : Callable = None, 
                  **kwargs):

        self._polar_fn = polar_fn
        self._ref_polar_fn = ref_polar_fn
        self._delta_vars_fn = delta_vars_fn                 # bound method to get base_var and value_var
        self._show_level_flight = False                     # show level flight point in polar

        super().__init__(*args, **kwargs)

    @property
    def vlm_polar(self) -> VLM_Polar:
        return self._polar_fn() if callable(self._polar_fn) else None

    @property
    def ref_vlm_polar(self) -> VLM_Polar:
        return self._ref_polar_fn() if callable(self._ref_polar_fn) else None

    @property
    def delta_vars (self) -> tuple:
        return self._delta_vars_fn() if callable(self._delta_vars_fn) else None


    @property
    def show_level_flight(self) -> bool:
        return self._show_level_flight
    def set_show_level_flight(self, show: bool):
        self._show_level_flight = show
        self.refresh()


    def _plot (self):

        if self.delta_vars is None:
            self._plot_text ("Delta plot requires CL or alpha as an axis", color="dimgray",
                             fontSize=self.SIZE_NORMAL, itemPos=(0.5, 1))
            return

        # get delta data from the current and reference polars

        polar, ref_polar = self.vlm_polar, self.ref_vlm_polar

        if polar is None:
            msg = "Current wing polar is not available"
        elif not polar.is_ready:
            msg = "Current wing polar could not be created"
        elif ref_polar is None:
            msg = "Reference wing polar is not available"
        elif not ref_polar.is_ready:
            msg = "Reference wing polar could not be created"
        elif not polar.opPoints:
            msg = "Current wing polar has no operating points"
        elif not ref_polar.opPoints:
            msg = "Reference wing polar has no operating points"
        else:
            msg = None
        if msg:
            self._plot_text (msg, color="dimgray",  fontSize=self.SIZE_NORMAL, itemPos=(0.5, 1))
            return

        x, delta, is_relative = polar.deviation_from (ref_polar, self.delta_vars)

        if not x.size:
            self._plot_text ("No delta data available", color="dimgray",
                             fontSize=self.SIZE_NORMAL, itemPos=(0.5, 1))
            return

        valid = np.isfinite (x) & np.isfinite (delta)
        if not np.any (valid):
            self._plot_text ("No comparable delta samples", color="dimgray",
                             fontSize=self.SIZE_NORMAL, itemPos=(0.5, 1))
            return

        base_var, value_var = self.delta_vars

        # if base_var is CL mask values to cl > 0 
        lower_label = "stall or N/A"
        if base_var == VLM_Var.WING_CL and x[0] < 0.0:
            valid &= x > 0.0
            lower_label = "CL < 0"

        self._plot_cut_regions (x, valid, lower_label=lower_label)

        x     = np.where (valid, x, np.nan)
        delta = np.where (valid, delta, np.nan)

        x, delta = self._insert_zero_crossings (x, delta)        # fill and line meet at the zero crossing
        valid    = np.isfinite (delta)                           # new length - mask must be recalculated

        # plot sections with good/bad deviations

        positive_is_better = value_var not in (
            VLM_Var.WING_CD, VLM_Var.WING_CD_IND, VLM_Var.WING_CD_AIRFOIL,
            VLM_Var.WING_DRAG, VLM_Var.WING_DRAG_IND, VLM_Var.WING_DRAG_AIRFOIL)

        color_positive = COLOR_GOOD if positive_is_better else COLOR_ERROR
        color_negative = COLOR_ERROR if positive_is_better else COLOR_GOOD

        brush_positive = color_positive.darker(150)
        brush_positive.setAlphaF (0.8)
        brush_negative = color_negative.darker(150)
        brush_negative.setAlphaF (0.8)

        for values, color in ((np.maximum (delta, 0.0), brush_positive),
                              (np.minimum (delta, 0.0), brush_negative)):
            if not np.any (values[valid]): continue

            self._plot_dataItem (x, values, pen=None, fillLevel=0.0,
                        fillBrush=pg.mkBrush (color), connect="finite", zValue=1)

        pen = pg.mkPen (QColor(Artist.COLOR_NORMAL).darker(100), width=1.0)
        self._plot_dataItem (x, delta, connect="finite", antialias=False, zValue=2, pen=pen)

        # plot min/max values above/below the deviation high points

        i_max = np.nanargmax (delta)
        i_min = np.nanargmin (delta)
        x_min, x_max = x[i_min], x[i_max]
        y_min, y_max = delta[i_min], delta[i_max]
        delta_format = "+.1%" if is_relative else "+.3f"

        if y_max > 0.0:
            self._plot_point (x_max, y_max, color=color_positive, symbol='s', size=7, anchor=(0.4, 1.1), zValue=3,
                    text=f"{y_max:{delta_format}}", textColor=color_positive)

        if y_min < 0.0:
            self._plot_point (x_min, y_min, color=color_negative, symbol='s', size=7, anchor=(0.4, -0.1), zValue=3,
                     text=f"{y_min:{delta_format}}", textColor=color_negative)
        
        # Plot the flight point for the currently selected polar axes.

        if self.show_level_flight:

            x_level, _ = self.vlm_polar.flight_point_vars (self.delta_vars)
            if x_level is None : return

            # interpolate within the compared range only - no marker in the shaded regions
            y_level = np.interp (x_level, x[valid], delta[valid], left=np.nan, right=np.nan)
            if not np.isfinite (y_level): return

            brush_color = QColor('black')
            brush_color.setAlphaF (0.6)

            flight_text = ("Flight speed" if self.vlm_polar.is_T2
                           else "Level flight")
            self._plot_point (x_level, y_level, symbol='s', size=10, color='gold',  brush=brush_color,
                        text=flight_text, textFill=pg.mkBrush (brush_color), zValue=5,
                        textOffset=(0, 27),anchor=(0.4, 1.0))

            textColor = color_positive if y_level >= 0 else color_negative
            self._plot_point (x_level, y_level, size=0, zValue=4,
                        text=f"{y_level:{delta_format}}", textColor=textColor,
                        textFill=pg.mkBrush (brush_color),
                        textOffset=(0, 10),anchor=(0.4, 1.0))


    @staticmethod
    def _insert_zero_crossings (x : np.ndarray, delta : np.ndarray) -> tuple[np.ndarray, np.ndarray]:
        """Return x and delta with samples inserted where delta crosses zero."""

        d0, d1 = delta[:-1], delta[1:]

        # NaN gaps never compare as True - so there is no crossing across a gap
        with np.errstate (invalid="ignore"):
            cross = np.flatnonzero (d0 * d1 < 0.0)

        if not cross.size:
            return x, delta

        x_zero = x[cross] + (x[cross + 1] - x[cross]) * d0[cross] / (d0[cross] - d1[cross])

        return np.insert (x, cross + 1, x_zero), np.insert (delta, cross + 1, 0.0)


    def _plot_cut_regions (self, x : np.ndarray, valid : np.ndarray, 
                           lower_label = "stall or N/A", upper_label = "stall or N/A"):
        """ shade the regions beyond the range which is compared - with a line and a label """

        if not np.any (valid): 
            return

        lower, upper = x[valid].min (), x[valid].max ()
        x_all = x[np.isfinite (x)]

        lower = lower if x_all.min () < lower else None
        upper = upper if x_all.max () > upper else None

        brush = QColor ("gray")
        brush.setAlphaF (0.2)
        pen   = pg.mkPen (self.COLOR_HINT, width=1, style=Qt.PenStyle.DashLine)
        font  = QFont ()
        font.setPointSize (self.SIZE_SMALL)

        # the label is placed outside of the compared range - next to the line
        for limit, region, anchor, label in ((lower, (-self.OUT_OF_VIEW, lower), (1.1, 0.5),  lower_label),
                                             (upper, (upper, self.OUT_OF_VIEW),  (-0.1, 0.5), upper_label)):
            if limit is None: continue

            shade = _Region_Out_Of_Range (values=region, orientation="vertical", movable=False, 
                                          brush=brush, pen=pg.mkPen (None))
            shade.setZValue (0)
            self._add (shade)

            line = pg.InfiniteLine (pos=limit, angle=90, pen=pen, label=label, 
                                    labelOpts={'position': 0.9, 'color': self.COLOR_HINT, 
                                               'anchors': [anchor, anchor]})
            line.label.setFont (font)
            line.setZValue (1)
            self._add (line)



class Norm_Ref_Line_Artist (Abstract_Artist_Planform):
    """
    Plot chord reference line within chord distribution
        - mode SPAN_REF
        - mode NORM_REF    
    """

    def _plot (self): 

        xn,yn = self.planform.n_chord_ref.polyline ()

        color = QColor (COLOR_REF_LINE) 
        pen = pg.mkPen(color, width=2)

        ref_item = self._plot_dataItem  (xn, yn, name="Reference Line", pen = pen, antialias = True, zValue=2)


        if self._mode == mode.REF_TO_SPAN or self._mode == mode.REF_TO_NORM or self._mode == mode.DEFAULT:

            # plot dummy le and te and fill between ref line 

            le_x, le_y  = np.array([0.0, 1.0]), np.array([0.0, 0.0])
            te_x, te_y  = np.array([0.0, 1.0]), np.array([1.0, 1.0])

            pen = pg.mkPen(COLOR_LE, width=2)
            le_item = self._plot_dataItem  (le_x, le_y, pen=pen, name="Leading edge")
            pen = pg.mkPen(COLOR_TE, width=2)
            te_item = self._plot_dataItem  (te_x, te_y, pen=pen, name="Trailing edge")

            brush = pg.mkBrush (COLOR_LE.darker(800))
            p = pg.FillBetweenItem (ref_item, le_item, brush=brush )
            self._add(p)

            brush = pg.mkBrush (COLOR_TE.darker(500))
            p = pg.FillBetweenItem (ref_item, te_item, brush=brush )
            self._add(p)

        # mouse helper to change ref line Bezier 

        if self.show_mouse_helper:
 
            # movable Bezier curve   
            pt = self.Movable_Ref_Chord_Bezier (self._pi, self.planform, 
                                        t_fn = self.t_fn, tr_fn = self.tr_fn, 
                                        movable=True, color=COLOR_REF_LINE,
                                        on_changed=self.sig_planform_changed.emit)
            self._add (pt) 

            self.set_help_message ("Chord reference: Move control points to modify")



    class Movable_Ref_Chord_Bezier (Movable_Curve):
        """
        pg.PlotCurveItem representing a Bezier based chord reference. 

        The Bezier curve can be changed by the control points.
            - either 2 or 3 points 
            - add/delete 3rd point 
        """

        class Movable_Ref_Chord_Point (Movable_Curve_Point):
            """ 
            Represents one control point of Movable_Ref_Chord_Bezier
                - subclassed to get individual label 
            """

            @override
            def label_moving (self,x,y):
                """ nice label for hover and moving """

                if x == 0.0 or x == 1.0:
                    return f"{self.name} {y:.1%}"
                else: 
                    return f"{self.name} {y:.1%} at {x:.1f}mm"



        def __init__ (self, pi : pg.PlotItem, 
                      planform : Planform,
                      t_fn = None, tr_fn = None,                                # transformation
                      **kwargs):

            self._pi = pi
            self._planform = planform

            self._t_fn, self._tr_fn  = t_fn, tr_fn

            # scale x-coordinate of Bezier jpoints depending on mode 
            jpoints = self._planform.n_chord_ref.bezier_as_jpoints ()
            jpoints = JPoint.transform (jpoints, transform_fn = self._t_fn)

            super().__init__(jpoints, movable_point_class=self.Movable_Ref_Chord_Point, **kwargs)


        @override
        @property
        def u (self) -> list:
            """ the Bezier u parameter """
            return np.linspace(0.0, 1.0, num=25)            # just a few points for speed 


        @override
        def _add_point (self, x:float, y:float) -> bool:
            """ handle add point - will be called when ctrl_click on Bezier """
            return False 
            

        @override
        def _finished_point (self, aPoint):
            """ slot - point move is finished - write back control points"""

            jpoints = JPoint.transform (self.jpoints, transform_fn = self._tr_fn)
            self._planform.n_chord_ref.bezier_from_jpoints (jpoints)

            super()._finished_point (aPoint)




class Ref_Planform_Artist (Abstract_Artist_Planform):
    """
    Plot the planform contour of reference planforms 
        - mode PLANFORM
    """
    def __init__ (self, *args, 
                  show_chord = False,                               #  planform in chord distribution 
                  **kwargs):

        self._show_chord = show_chord           

        super().__init__ (*args, **kwargs)


    def _plot (self): 

        if self.planform is None:
            return

        if self._show_chord:
            x, y = self.planform.cn_polyline () 
        else:
            x, y = self.planform.polygon () 

        name  = f"Ref: {self.wing.name}"
        pen   = pg.mkPen(COLOR_REF_PC2, width=1)

        self._plot_dataItem  (x, y, name=name, pen = pen, antialias = False, zValue=1)




class WingSections_Artist (Abstract_Artist_Planform):
    """
    Plot the wing sections either
        - mode NORM
        - mode SPAN_NORM
        - mode NORM_PLANFORM
        - mode PLANFORM
    A section can be selected (current wing section) and
        - moved by x position or by chord           (not 'defines_cn')
        - moved by x position and defining chord    ('defines_cn') 
    """


    def __init__ (self, *args, wingSection_fn=None, show_twist_dihedral=False,
                  **kwargs):

        self._wingSection_fn = wingSection_fn           # current wingSection bound method
        self._show_twist_dihedral  = show_twist_dihedral                  # show twist at wing section

        super().__init__ (*args, **kwargs)


    @property
    def cur_wingSection (self) -> WingSection | None: 
        """ returns the current, selected wing section """
        if self._wingSection_fn:
            return self._wingSection_fn()
        else: 
            return None

    @override
    def set_show (self, aBool : bool, refresh=True):
        """ overridden to disconnect scene click when not shown"""

        if not aBool:
            self._disconnect_scene_mouseClick ()
        super().set_show (aBool, refresh=refresh) 

    @property
    def show_twist_dihedral (self) -> bool:
        """ returns whether twist and dihedral are shown at wing section """
        return self._show_twist_dihedral

    def set_show_twist_dihedral (self, aBool : bool, refresh=True):
        """ set whether twist and dihedral are shown at wing section """
        self._show_twist_dihedral = aBool
        if refresh:
            self.refresh()


    def _plot (self): 

        m     = self._mode 

        section : WingSection

        for section in self.wingSections_to_show:

            if   m == mode.NORM_NORM or m == mode.NORM_TO_SPAN:
                x,y = section.line_in_chord ()
            elif m == mode.REF_TO_NORM  or m == mode.REF_TO_SPAN:
                x,y = section.line_in_chord_ref ()
            else: 
                x,y = section.line ()

            if section.is_for_panels:
                color = COLOR_EXTRA_SECTION
                name  = "Extra Section for paneling"                                    
            else: 
                color = COLOR_SECTION
                name  = "Wing Section flex"                                    

            if section.defines_cn or section.is_root_or_tip:
                pen   = pg.mkPen(color, width=1.0)
                name  = "Wing Section fix"                                     
            else:
                pen   = pg.mkPen(color, width=1.0,style=Qt.PenStyle.DashLine)

            # plot and make line clickable if there is a callback 

            clickable = True if self._wingSection_fn else False
 
            p = self._plot_dataItem  (x, y,  name=name, pen = pen, clickable=clickable, antialias = False, zValue=3)

            # connect click to slot 

            if self._wingSection_fn:
                p.sigClicked.connect (self._section_item_clicked)

            self._plot_section_name (section, x, y, color)

            # highlight current section - add movable points for move by pos and move by chord 

            if section == self.cur_wingSection:

                p.setShadowPen (pg.mkPen(QColor(COLOR_SECTION).darker(200), width=6))

                if self.show_mouse_helper:

                    # mouse helper for position 
                    movable = not section.is_root_or_tip and not section.is_for_panels
                    pt = self.Movable_Section_Point (self._pi, self.planform, section, 
                                                mode = m, t_fn = self.t_fn, tr_fn = self.tr_fn,
                                                move_by_pos=True, movable=movable,
                                                on_changed=self.sig_wingSection_changed.emit)
                    self._add (pt) 

                    # mouse helper for chord 
                    if m == mode.REF_TO_SPAN or m == mode.REF_TO_NORM:                  # move doesn't make sense  (yn==1)
                        movable = False
                    else:
                        movable = True and not section.is_root_or_tip \
                                  or (section.defines_cn and section.is_tip)            # define tip chord
                        movable = movable and not section.is_for_panels                 # never for paneling sections
                    pt = self.Movable_Section_Point (self._pi, self.planform, section, 
                                                mode = m, t_fn = self.t_fn, tr_fn = self.tr_fn,
                                                move_by_pos=False, movable=movable,
                                                on_changed=self.sig_wingSection_changed.emit)
                    self._add (pt) 

            self._plot_twist_dihedral_info (section, x, y, color)

        if self.show_mouse_helper and not (m == mode.WING_LEFT or m == mode.WING_RIGHT):
            # make scene clickable to add wing section 
            #   delayed as during init scene is not yet available
            QTimer().singleShot (10, self._connect_scene_mouseClick)


            msg = "Wing Sections: Click to select, move by position or by chord,<br>" + \
                                   "shift-click to remove, ctrl-click to add a section"
            if self.planform.chord_defined_by_sections:
                msg = msg + ",<br>alt-click to toggle 'defines chord'"
            self.set_help_message (msg)
            

    def _plot_section_name (self, section : WingSection, x, y, color):
        """Plot a wing-section name at its mode-specific position."""

        m = self._mode
        if m == mode.NORM_NORM:
            point_xy = (x[1], y[1])                                  # point at te
            anchor = (-0.2, 0.8)
        elif m == mode.REF_TO_NORM or m == mode.REF_TO_SPAN:
            point_xy = (x[0], y[0])                                  # point at le
            anchor = (0.5, 1.2)                                      # always constant above
        elif m == mode.WING_RIGHT and section.is_root:
            point_xy = (x[0], y[0])                                  # point at x = 0
            anchor = (1.0, 1.2)                                      # shift left
        elif m == mode.WING_LEFT and section.is_root:
            point_xy = None                                           # skip left side root
        else:
            point_xy = (x[0], y[0])                                  # point at le
            anchor = (-0.1, 0.5) if section.is_tip else (0.5, 1.2)

        if point_xy:
            text_fill = pg.mkBrush (0, 0, 0, 100)                     # black, half transparent
            self._plot_point (point_xy, color=color, size=0, text=section.name_short,
                              textColor=color, textFill=text_fill, anchor=anchor)


    def _plot_twist_dihedral_info (self, section : WingSection, x, y, color):
        """Plot section twist or dihedralbelow the trailing edge, with interpolated values in hint color."""

        if not self.show_twist_dihedral:
            return
        if section.is_for_panels:
            return                                                    # skip helper sections
        if self._mode == mode.WING_LEFT and section.is_root:
            return                                                    # skip left side root

        show_twist    =  self.wingSections.is_twisted and not section.is_root
        show_dihedral =  self.wingSections.is_dihedral and \
                         not (section.is_root and section.dihedral == 0.0) and \
                         not section.is_tip

        if show_twist:
            textColor = color if section.defines_twist else self.COLOR_HINT
            point_xy  = (x[1], y[1])                                      # point at te - below section
            anchor    = (0.5, -0.8)                                       # centered below
            textFill  = pg.mkBrush (0, 0, 0, 100)                         # black, half transparent
            text      = f'Twist {section.twist:.1f}°'
            self._plot_point (point_xy, color=color, size=0, text=text,
                              textColor=textColor, textFill=textFill, anchor=anchor)

        if show_dihedral:
            textColor = color if section.defines_dihedral else self.COLOR_HINT
            point_xy  = (x[1], y[1])                                      # point at te - below section
            anchor    = (0.5, -1.6) if show_twist else (0.5, -0.8)        # centered below
            textFill  = pg.mkBrush (0, 0, 0, 100)                         # black, half transparent
            text      = f'Dihedral {section.dihedral:.1f}°'
            self._plot_point (point_xy, color=color, size=0, text=text,
                              textColor=textColor, textFill=textFill, anchor=anchor)



    def _section_item_clicked (self, item : pg.PlotDataItem,  ev : MouseClickEvent):
        """
        wing section item was clicked 
            - select
            - delete (shift-click)
            - select & toggle 'defines_cn' (alt-click)"""
    
        x, y   = item.xData[0], item.yData[0]

        section : WingSection
        found = False
        for section in self.wingSections:
            if isclose (section.x, x, rel_tol=0.005): 
                if not section.is_for_panels:                                       # skip paneling sections  
                    found = True
                    break 
                else:
                    logger.debug (f"{section} may not be selected - is for paneling")
                    return

        # sanity 
        if not found:
            logger.warning (f"Wing section at x={x} couldn't be detected")
            return


        # shift-click - delete section 

        if (ev.modifiers() & Qt.KeyboardModifier.ShiftModifier): 
            
            QTimer().singleShot(0, lambda: self.sig_wingSection_delete.emit (section))

        # alt-click - toggle defines chord  

        elif (ev.modifiers() & Qt.KeyboardModifier.AltModifier): 
            
            toggled = section.set_defines_cn (not section.defines_cn) 
            if toggled: 
                QTimer().singleShot(0, self.sig_wingSection_changed.emit )


        # normal click - select section 

        else: 
            QTimer().singleShot(0, lambda: self.sig_wingSection_selected.emit (section))     


    def _connect_scene_mouseClick (self): 
        """ connect mouse click in scene to slot"""           

        scene : pg.GraphicsScene = self._pi.scene()
        if scene:  scene.sigMouseClicked.connect (self._scene_clicked)


    def _disconnect_scene_mouseClick (self): 
        """ disconnect mouse click in scene to slot"""           

        scene : pg.GraphicsScene = self._pi.scene()
        if scene:
            try:                            # slot could be not connected up to now
                scene.sigMouseClicked.disconnect (self._scene_clicked)
            except TypeError:
                pass


    @override
    def _remove_plots(self):
        """ overloaded to disconnect older slot when doing refresh"""

        super()._remove_plots()
        self._disconnect_scene_mouseClick ()


    def _scene_clicked (self, ev : MouseClickEvent):
        """ 
        slot - mouse click in scene of self - handle add wing section with ctrl-click 
        """ 

        # handle only ctrl-click
        if not (ev.modifiers() & Qt.KeyboardModifier.ControlModifier): return  

        # ignore clicks that have already been accepted by a plot curve item (e.g. reference line)
        if ev.isAccepted():
            if isinstance(ev.acceptedItem, pg.PlotCurveItem):
                return
            if isinstance(ev.acceptedItem, Movable_Point) and \
                    isinstance(ev.acceptedItem.parentItem(), Movable_Polyline):
                return
       
        # was the scene click in my viewbox?

        if isinstance(ev.currentItem, pg.ViewBox):
            viewbox : pg.ViewBox = ev.currentItem
        else:
            viewbox : pg.ViewBox = ev.currentItem.getViewBox()

        if viewbox == self._pi.vb:                     # is this my view box (or of another plot item)? 
            
            ev.accept()

            # get scene coordinates of click pos and map to view box 

            pos : pg.Point = viewbox.mapSceneToView(ev.scenePos())

            # create new section at position x
            QTimer().singleShot(0, lambda: self.sig_wingSection_new.emit (pos.x()))     



    class Movable_Section_Point (Movable_Point):
        """ 
        Represents a point of the section line to move either by pos or by chord. 
        """
        name = "Section Point"

        def __init__ (self,
                    pi       : pg.PlotItem, 
                    planform : Planform,
                    section  : WingSection, 
                    movable = True, 
                    move_by_pos = True,                                     # either by pos or by chord '
                    mode = mode.NORM_TO_PLANFORM,                                   # coordinate system
                    t_fn = None, tr_fn = None,                              # transformation
                    **kwargs):

            self._pi = pi
            self._planform = planform 
            self._section = section
            self._tmp_section_item = None 
            self._tmp_outline_item = None 


            # different modi of a section point 
            self._move_by_pos   = move_by_pos
            self._move_by_chord = not move_by_pos if not section.defines_cn else False
            self._define_chord  = not move_by_pos if     section.defines_cn else False   # trapezoid planform

            self._mode = mode 
            self._t_fn, self._tr_fn  = t_fn, tr_fn

            self._in_move = False                                           # move recursion detection          

            super().__init__(self._point_xy(), movable=movable, color=COLOR_SECTION,
                             symbol='s', size=Artist.SIZE_SMALL, show_label_static = movable,**kwargs)
            
            # set static brush depending if point to indicate current section dependency ...

            if (move_by_pos and section.is_cn_fix) or (not move_by_pos and section.is_xn_fix):
                self.setBrush (QColor("black"))


        def _line_of_section (self) -> tuple:
            """ polyline of section in display coordinate"""

            if self._mode == mode.NORM_NORM or self._mode == mode.NORM_TO_SPAN:
                xn,yn = self._section.line_in_chord ()
            elif self._mode == mode.REF_TO_NORM or self._mode == mode.REF_TO_SPAN:
                xn,yn = self._section.line_in_chord_ref ()
            else: 
                xn,yn = self._section.line ()

            return self._t_fn (xn,yn)                               # transformed coordinates


        def _point_xy (self) -> tuple: 
            """ x,y coordinates of point """

            x,y = self._line_of_section ()

            if self._move_by_pos:
                point_xy = (x[0],y[1])                              # point at te 
            elif self._move_by_chord or self._define_chord:
                point_xy = (x[0],y[0])                              # point at 0                 
            return point_xy


        @override
        def _moving (self, _):
            """ self is moved"""

            # as a corrected new point position is set, which will emit a new move signal 
            #   a recursion has to be avoided 
            if self._in_move: return 
            self._in_move = True 

            xn, yn = self._tr_fn (self.x, self.y)

            # check if mouse point is between neighbor sections
            x = self.x
            y = self.y

            if   self._move_by_pos:
                self._section.set_x (x)                             # update section pos

            elif self._move_by_chord:
                cn = self._planform.cn_at (x)
                self._section.set_cn (cn)                           # update section pos by chord

            elif self._define_chord:
                if self._mode == mode.DEFAULT:
                    _, te_y = self._section.le_te ()
                    c  = te_y - y                                   # calculate new c from trailing edge
                    self._section.set_c (c)                         # update section chord
                else: 
                    cn = yn                                         # yn is chord 
                    self._section.set_cn (cn)                       # update section chord


            self.setPos(self._point_xy())                           # update point position if we run against limits  

            self._plot_tmp_section_line()                           # create or update temp section line
            self._plot_tmp_outline ()                               # create or update temp chord polyline
            self._in_move = False


        def _plot_tmp_section_line (self):
            """ create or update temp dashed reference line """

            x,y = self._line_of_section ()

            if self._tmp_section_item is None:
                pen = pg.mkPen(QColor(COLOR_SECTION).darker(100), width=1, style=Qt.PenStyle.DashLine)
                p = pg.PlotDataItem  (x, y, pen = pen, antialias = False, zValue=2)
                p.setZValue (2)
                self._pi.addItem (p)
                self._tmp_section_item = p
            else:
                self._tmp_section_item.setData (x,y)


        def _plot_tmp_outline (self):
            """ create or update temp chord dashed outline if section defines chord """

            if not self._section.defines_cn: return 

            if self._mode == mode.REF_TO_SPAN or self._mode == mode.REF_TO_NORM:
                return                                                  # outline doesn't make sense ...

            if self._mode == mode.NORM_NORM or self._mode == mode.NORM_TO_SPAN:
                x,y = self._planform.cn_polyline()
                pen = pg.mkPen(QColor(COLOR_CHORD).darker(150), width=1, style=Qt.PenStyle.DashLine)
            else:
                x,y = self._planform.polygon()
                pen = pg.mkPen(QColor(COLOR_PLANFORM).darker(150), width=1, style=Qt.PenStyle.DashLine)

            if self._tmp_outline_item is None:
                p = pg.PlotDataItem  (x, y, pen = pen, antialias = False)
                p.setZValue (2)
                self._pi.addItem (p)
                self._tmp_outline_item = p
            else:
                self._tmp_outline_item.setData (x,y)


        @override
        def label_static (self, *_) -> str:
            """ the static label depending on fixed pos or chord"""
            if self._section.is_root:
                return ""
            elif self._section.is_tip:
                if self._planform.chord_defined_by_sections and self._define_chord:
                    return "Flex chord"
                else:
                    return "" 
            elif self._move_by_pos:               
                return "Fixed pos"   if self._section.is_xn_fix else "Flex pos"
            else:
                return "Fixed chord" if self._section.is_cn_fix else "Flex chord"


        @override
        def label_moving (self, *_):
            """ label text during move"""
            if self._section.is_root:
                return ""
            elif self._section.is_tip:
                if self._planform.chord_defined_by_sections and self._define_chord:
                    if self._mode == mode.NORM_NORM or self._mode == mode.NORM_TO_SPAN:
                        lab = f"chord {self._section.cn:.1%}"
                    else:
                        lab = f"chord {self._section.c:.1f}mm"
                else:
                    return "" 
            elif self._move_by_pos:
                lab = f"pos {self._section.x:.1f}mm"
            else:
                if self._mode == mode.NORM_NORM or self._mode == mode.NORM_TO_SPAN:
                    lab = f"chord {self._section.cn:.1%}"
                else:
                    lab = f"chord {self._section.c:.1f}mm"
            return lab


        @override
        def _finished (self, _):
            """ slot - point moving is finished"""

            if self._tmp_section_item is not None:
                self._pi.removeItem (self._tmp_section_item)
                self._tmp_section_item = None 
            if self._tmp_outline_item is not None:
                self._pi.removeItem (self._tmp_outline_item)
                self._tmp_outline_item = None 

            self._changed()




class Ref_WingSections_Artist (Abstract_Artist_Planform):
    """
    Plot the wing sections of reference wingeither
        - mode NORM
        - mode SPAN_NORM
        - mode NORM_PLANFORM
        - mode PLANFORM
    """

    def _plot (self): 

        m     = self._mode 

        for section in self.wingSections_to_show:

            if   m == mode.NORM_NORM or m == mode.NORM_TO_SPAN:
                x,y = section.line_in_chord ()
            elif m == mode.REF_TO_NORM  or m == mode.REF_TO_SPAN:
                x,y = section.line_in_chord_ref ()
            else: 
                x,y = section.line ()

            pen   = pg.mkPen(COLOR_REF_PC2, width=1.0,style=Qt.PenStyle.DashLine)

            self._plot_dataItem  (x, y,  pen = pen, antialias = False, zValue=3)



class Flaps_Artist (Abstract_Artist_Planform):
    """
    Plot the flaps in  
        - mode PLANFORM
        - mode NORM_TO_SPAN
        - mode SPAN_REF
        - mode NORM_PLANFORM
    """

    def __init__ (self, *args, show_depth=False, **kwargs):

        self._show_depth    = show_depth                    # show flap depth
        super().__init__ (*args, **kwargs)


    @property
    def show_depth (self) -> bool:
        """ also show flap depth"""
        return self._show_depth
    def set_show_depth (self, aBool : bool):
        self._show_depth = aBool == True
        self.refresh()


    def _plot (self): 

        flaps      = self.planform.flaps
        flaps_list = flaps.get()
        if not flaps_list: return 

        colors = random_colors (len(flaps_list), h_start=3/12)
        color : QColor = colors[0]

        if self._mode == mode.NORM_TO_SPAN :

            # plot depth distribution in chord distribution 

            x,y = flaps.flap_in_chord_polyline ()  

            pen   = pg.mkPen(color, width=1, style=Qt.PenStyle.DashLine)
            brush_color = color.darker(200)
            brush_color.setAlphaF (0.4)
            brush = pg.mkBrush (brush_color)   

            self._plot_dataItem  (x, y,  pen = pen, antialias = True, name="Relative Flap Depth",
                                    fillLevel=0.0, fillBrush=brush,  zValue=3)

        elif self._mode == mode.REF_TO_NORM or self._mode == mode.REF_TO_SPAN:

            # plot relative depth distribution in chord distribution 

            x,y = flaps.flap_cn_polyline ()  

            pen   = pg.mkPen(color, width=1, style=Qt.PenStyle.DashLine)
            brush_color = color.darker(200)
            brush_color.setAlphaF (0.4)
            brush = pg.mkBrush (brush_color)   

            self._plot_dataItem  (x, y,  pen = pen, antialias = True, name="Relative Flap Depth",
                                    fillLevel=1.0, fillBrush=brush,  zValue=3)
        else:

            x,y = flaps.hinge_polyline ()  
            pen   = pg.mkPen(color, width=1.5)
            self._plot_dataItem  (x, y,  pen = pen, antialias=True, name="Hinge line", zValue=3)

            # plot single flaps 

            self._plot_flaps (flaps_list, colors) 

            # moving points at hinge of flaps 

            if self.show_mouse_helper and not flaps.hinge_equal_ref_line:

                p = self.Movable_Hinge  (self._pi, self.planform, color=color,
                                        t_fn = self.t_fn, tr_fn = self.tr_fn, 
                                        movable=True, on_changed=self.sig_flaps_changed.emit)
                self._add(p) 

                self.set_help_message ("Flaps: Move Hinge points to modify hinge line, ctrl-click to add, shift-click to remove hinge point")

                


    def _plot_flaps (self, flap_list : list[Flap], colors : list[QColor]):
        """ plot the single flaps"""

        flap_gap = 1.0                          # gap betwenn flaps in mm

        for i, flap in enumerate (flap_list):

            color : QColor = colors[i]
            pen_1   = pg.mkPen(color            , width=0.8)
            pen_2   = pg.mkPen(color.darker(150), width=0.5)

            # flap contour left and right side 
            x,y = flap.line_left (flap_gap=flap_gap)  
            self._plot_dataItem  (x, y,  pen = pen_1, antialias = False, zValue=1)
            x,y = flap.line_right(flap_gap=flap_gap)  
            self._plot_dataItem  (x, y,  pen = pen_1, antialias = False, zValue=1)

            # hinge and te 
            x,y = flap.line_hinge (flap_gap=flap_gap)  
            p1 = self._plot_dataItem  (x, y,  pen = pen_2, antialias = False, zValue=1)

            x,y = flap.line_te (flap_gap=flap_gap)  
            p2 = self._plot_dataItem  (x, y,  pen = pen_2, antialias = False, zValue=1)

            # fill area between hinge and te 
            brush = pg.mkBrush (color.darker(400))
            p = pg.FillBetweenItem (p1, p2, brush=brush)
            self._add (p)                                      

            # plot flap group in the middle of the flap - not in 'wing mode'
            if not (self._mode == mode.WING_LEFT or self._mode == mode.WING_RIGHT):
                x, y = flap.center()
                self._plot_point (x,y, color=color, size=0, text=flap.name, textColor=color, anchor=(0.5,0.5))

            # plot flap depth at left of the flap'
            if self.show_depth:
                depth, depth_rel = flap.depth_left ()
                text = f"{depth:.1f}mm\n{depth_rel:.1%}"
                l_x,l_y = flap.line_left ()  
                x = l_x[0]
                y = (l_y[0] + l_y[1]) / 2
                self._plot_point (x,y, color=color, size=0, text=text, textColor=color, anchor=(-0.1,0.5))

        # plot flap depth at tip
        if self.show_depth and flap_list: 
            flap = flap_list[-1]
            depth, depth_rel = flap.depth_right ()
            text = f"{depth:.1f}mm\n{depth_rel:.1%}"
            l_x,l_y = flap.line_right ()  
            x = l_x[0]
            y = (l_y[0] + l_y[1]) / 2
            self._plot_point (x,y, color=color, size=0, text=text, textColor=color, anchor=(-0.1,0.2))




    class Movable_Hinge (Movable_Polyline):
        """Edit the hinge polyline at wing sections."""

        class Movable_Hinge_Point (Movable_Point):
            """ Represents hinge movable point """

            def __init__ (self, *args, 
                          planform: Planform,
                          tr_fn = None,
                          **kwargs):

                self._tr_fn = tr_fn
                self._flaps : Flaps = planform.flaps

                super().__init__ (*args, **kwargs) 


            @override
            def label_moving (self, *_):
                """ label text during move"""

                x, y = self._tr_fn (self.x, self.y) if self._tr_fn else (self.x, self.y)

                depth, rel_depth = self._flaps.flap_depth_at (x, hinge_y = y)  

                return f"{self.name} {depth:.1f}mm {rel_depth:.1%}"



        def __init__ (self, pi : pg.PlotItem, 
                    planform = Planform, 
                    t_fn = None, tr_fn = None,                                  # transformation
                    color = None, 
                    movable = False,
                    label_anchor = (0,1),
                    on_changed = None, 
                    **kwargs):

            self._pi = pi
            self._planform = planform
            self._flaps : Flaps = planform.flaps

            self._t_fn, self._tr_fn  = t_fn, tr_fn
            jpoints = self._flaps.hinge_as_jpoints (transform_fn=t_fn)
            point_class = lambda *args, **point_kwargs: self.Movable_Hinge_Point (
                *args, planform=planform, tr_fn=tr_fn, **point_kwargs)
            super().__init__ (jpoints, color=color, movable=movable,
                              label_anchor=label_anchor, on_changed=on_changed,
                              movable_point_class=point_class, size=7, **kwargs)
            self.setData (*self.polyline())


        @override
        def polyline (self) -> tuple[list, list]:
            """Extend the last hinge segment to the tip when necessary."""
            x, y = self.points_xy()
            tip_x, _ = self._t_fn (self._planform.span, 0.0) if self._t_fn \
                       else (self._planform.span, 0.0)
            if not isclose (x[-1], tip_x, abs_tol=1e-8):
                y_tip = interpolate (x[-2], x[-1], y[-2], y[-1], tip_x)
                x.append (tip_x)
                y.append (y_tip)
            return x, y


        def _delete_point (self, aPoint : Movable_Point):
            """ slot - point should be deleted """

            if self._flaps.delete_hinge_point_ok (aPoint.id):
                jpoints = self.jpoints
                del jpoints[aPoint.id]
                self._flaps.hinge_from_jpoints (jpoints, transform_fn=self._tr_fn)
                super()._finished_point (None)


        @override
        def _add_point (self, x: float, y: float) -> bool:
            """Add a hinge point at a nearby eligible section."""
            candidates = []
            for section in self._flaps.wingSections:
                if section.defines_hinge:
                    continue
                hinge_y = self._flaps.hinge_y_at (section.x)
                px, py = self._t_fn (section.x, hinge_y) if self._t_fn else (section.x, hinge_y)
                candidates.append ((section, px, py))
            section = self._section_near_click (x, y, candidates)
            if section is None:
                return False
            if self._flaps.insert_hinge_point (section):
                super()._finished_point (None)
                return True
            return False


        @override
        def _finished_point (self, aPoint: Movable_Point | None):
            """Write the hinge definition after movement finishes."""
            self._flaps.hinge_from_jpoints (self.jpoints, transform_fn=self._tr_fn)
            super()._finished_point (aPoint)




class Airfoil_Artist (Abstract_Artist_Planform):
    """Plot the airfoils of a planform """

    def __init__ (self, *args, 
                  show_strak=False, 
                  real_size=False, 
                  show_data=False,
                  mini_mode=False,
                  **kwargs):

        self._show_strak    = show_strak                    # show also straked airfoils 
        self._real_size     = real_size                     # plot airfoils in real size
        self._show_data     = show_data
        self._mini_mode     = mini_mode                     # mini mode for overview 

        super().__init__ (*args, **kwargs)


    @property
    def show_strak (self) -> bool:
        """ true - show also straked airfoils """
        return self._show_strak
    def set_show_strak (self, aBool : bool):
        self._show_strak = aBool == True
        self.refresh()

    @property
    def real_size (self) -> bool:
        """ true - plot airfoils in real size """
        return self._real_size
    def set_real_size (self, aBool : bool):
        self._real_size = aBool == True
        self.refresh()

    @property
    def show_data (self) -> bool:
        """ true - show airfoil data table """
        return self._show_data
    def set_show_data (self, aBool : bool):
        self._show_data = aBool == True
        self.refresh()

    @property
    def show_legend (self) -> bool:
        return super().show_legend and not self.show_data
    

    def _plot (self): 

        # create a nice color row depending on n wing sections  

        colors = random_colors (len(self.wingSections_to_show), h_start=0.4)

        # strak airfoils if needed

        if self.show_strak:
            self.wingSections.do_strak (geometry_class=GEO_BASIC)           # BASIC for high speed 

        section : WingSection

        for i, section in enumerate (self.wingSections_to_show):

            airfoil = section.airfoil
            if (airfoil.isLoaded) and not (not self.show_strak and airfoil.isBlendAirfoil):

                if self.real_size:
                    # the coordinate transformation (mode) can't be used because 
                    # airfoils y_coordinates are z-axis in wing...  
                    _, line_y = section.line()                         # get section as line 
                    le_x, te_x = line_y[0],  line_y[1]
                    chord = te_x - le_x
                else:
                    chord = 1.0
                    le_x  = 0.0

                x, y = airfoil.x * chord + le_x, airfoil.y * chord

                color : QColor = colors[i]

                if self.wing.airfoil_use_nick:
                    airfoil_name = section.airfoil_nick_name
                else: 
                    airfoil_name = airfoil.name

                if self._mini_mode:
                    color = color.darker(130)  
                    label = f"{airfoil_name}"
                else:    
                    label = f"{airfoil_name} @ {section.name_short}"  

                if airfoil.isBlendAirfoil:
                    pen = pg.mkPen(color, width=1.5, style=Qt.PenStyle.DashLine)
                else:
                    pen = pg.mkPen(color, width=1.5)

                self._plot_dataItem  (x, y, name=label, pen = pen, antialias = True, zValue=2)

        if self.show_data:
            self._show_data_table (colors)
        else:
            self._clear_data_table ()


    def _show_data_table (self, colors: list[QColor]):
        """Show the airfoil data table in the shared legend."""

        table_html = self._data_table_html (colors)
        if table_html is None:
            self._clear_data_table ()
            return

        legend = self._ensure_legend()
        if not isinstance (legend, Legend_With_Header):
            raise TypeError ("Airfoil data tables require a Legend_With_Header")
        legend.set_header_html (table_html, color=QColor(self.COLOR_NORMAL),
                                size=f"{self.SIZE_NORMAL}pt")
        legend.adjust_row_heights()
        legend.setZValue (10)


    def _clear_data_table (self):
        """Clear the airfoil data table from the shared legend."""

        if isinstance (self._pi.legend, Legend_With_Header):
            self._pi.legend.set_header_html (None)
            self._pi.legend.setZValue (0)


    def _data_table_html (self, colors: list[QColor]) -> str | None:
        """Return an HTML table with geometry data for the displayed airfoils."""

        cell_style = "padding-right: 15px; padding-top: 3px; padding-bottom: 3px"

        def cell (text: str, column: int, color: str | None = None) -> str:
            align = "left" if column < 2 else "right"
            style = cell_style
            if not self.real_size and column == 4:
                style += "; padding-left: 15px"
            if color is not None:
                style += f"; color: {color}"
            return f"<td align='{align}' style='{style}'>{html.escape(text)}</td>"

        rows = []
        for i, section in enumerate(self.wingSections_to_show):
            airfoil = section.airfoil
            if not airfoil.isLoaded or (not self.show_strak and airfoil.isBlendAirfoil):
                continue

            if self.real_size:
                _, line_y = section.line()
                chord = line_y[1] - line_y[0]
                values = (f"{chord:.1f}mm", f"{airfoil.geo.max_thick * chord:.1f}mm")
            else:
                geo = airfoil.geo
                values = (f"{geo.max_thick:.2%}", f"{geo.max_thick_x:.1%}",
                          f"{geo.max_camb:.2%}", f"{geo.max_camb_x:.1%}")

            airfoil_name = (section.airfoil_nick_name if self.wing.airfoil_use_nick
                            else airfoil.fileName_stem)
            color = colors[i].darker(130) if self._mini_mode else colors[i]
            cells = (cell(airfoil_name, 0, color.name())
                     + cell(section.name_short, 1)
                     + "".join(cell(value, column)
                               for column, value in enumerate(values, start=2)))
            rows.append(f"<tr>{cells}</tr>")

        if not rows:
            return None

        if self.real_size:
            headers = ("Airfoil", "Section", "Chord", "Thickness")
        else:
            headers = ("Airfoil", "Section", "Thickness", "at",
                       "Camber", "at")
        header_row = "<tr>" + "".join (
            cell(header, i, self.COLOR_LEGEND)
            for i, header in enumerate(headers)) + "</tr>"
        return '<table cellspacing="0" cellpadding="0">' + header_row + "".join(rows) + "</table>"




class Airfoil_Name_Artist (Abstract_Artist_Planform):
    """
    Plot the airfoil names 
        - mode NORM
        - mode SPAN_NORM
        - mode NORM_PLANFORM
        - mode PLANFORM
    """
    def __init__ (self, *args, show_strak=False, **kwargs):

        self._show_strak    = show_strak                    # show also straked airfoils 
        super().__init__ (*args, **kwargs)


    @property
    def show_strak (self) -> bool:
        return self._show_strak
    def set_show_strak (self, aBool : bool):
        self._show_strak = aBool == True
        self.refresh()


    def _plot (self): 

        # plot airfoil of wing Sections 

        colors = random_colors (len(self.wingSections_to_show), h_start=0.4)

        # transformation function

        m     = self._mode 

        # strak airfoils if needed to get the generated airfoil names

        if self.show_strak and not self.wingSections.strak_done:
            self.wingSections.do_strak (geometry_class=GEO_BASIC)

        # plot all sections

        section : WingSection

        for isec, section in enumerate (self.wingSections_to_show):

            if self.show_strak or (not self.show_strak and not section.airfoil.isBlendAirfoil ):

                if   m == mode.NORM_NORM or m == mode.NORM_TO_SPAN:
                    x,y = section.line_in_chord ()
                elif m == mode.REF_TO_NORM  or m == mode.REF_TO_SPAN:
                    x,y = section.line_in_chord_ref ()
                else: 
                    x,y = section.line ()

                # take root section to get a constant offset for y of label 

                if section.is_root:
                    dy = (y[1] - y[0]) / 4

                # plot sec airfoil name in different modes 

                if self.wing.airfoil_use_nick:
                    name = section.airfoil_nick_name
                else: 
                    name = section.airfoil.name

                point_x = x[0]
                if m == mode.NORM_NORM:
                    point_y = y[1]                                                # point at te
                    anchor = (-0.2,0.8)
                elif m in (mode.REF_TO_NORM, mode.REF_TO_SPAN):
                    point_y = y[0]                                                # point at le
                    anchor = (0.5,1.2)                                            # always constant above 
                elif m == mode.NORM_TO_SPAN:
                    point_y = y[1]                                                # point at le
                    anchor = (0.5,0.5)                                            # always constant above 
                else:
                    point_y = y[0]                                                # point at le
                    anchor = (0.0,1.0)                                            # angle=0.0: anchor = (0.5,1.5)           

                angle    = 35.0                                                   # plot text diagonal 
                point_y -= dy                                                     # plot above le

                color = colors[isec] 
                textFill = pg.mkBrush (0,0,0,100) 

                self._plot_point (point_x, point_y, color=color, size=0, text=name, 
                                  textColor=color, textFill=textFill,anchor=anchor, angle=angle,
                                  ensureInBounds=True)



class Solid_Messages_Artist (Abstract_Artist_Planform):
    """
    Plot the messages of a Wing_Solid (pre-check, build) on the planform - what is ok, what is wrong and where
        - airfoil names of the sections on a colored background (worst message of the section) with the message text
          - green if everything is fine
        - messages at a span position or range: a line from LE to TE or a band with the message text below
    Generic - it knows nothing about the individual message codes. What to do is shown in the view panel
    """

    COLOR_PENDING = QColor ('gray')                             # pre-check not run yet
    STYLE_STATUS  = {Status.OK      : style.GOOD,               # common colors of widgets and toaster
                     Status.INFO    : style.HINT,
                     Status.WARNING : style.WARNING,
                     Status.ERROR   : style.ERROR}

    LABEL_DIST    = 0.15                                        # labels closer than this are stacked [half span]

    def __init__ (self, *args, solid_fn = None, **kwargs):
        """
        Args:
            solid_fn: returns the Wing_Solid whose messages are plotted - None: no messages
        """
        self._solid_fn = solid_fn
        super().__init__ (*args, **kwargs)


    @property
    def wing_solid (self) -> Wing_Solid | None:
        return self._solid_fn () if callable (self._solid_fn) else None


    def _plot (self): 

        solid    = self.wing_solid
        checked  = solid is not None and solid.is_pre_checked
        messages = solid.pre_check_messages + solid.build_messages if checked else []

        self._plot_sections  (messages, checked)
        self._plot_locations ([m for m in messages if not m.sections and m.span_range is not None])


    def _plot_sections (self, messages: list[Solid_Message], checked: bool):
        """ section lines and airfoil names colored by the worst message of the section - with its text """

        dy = None
        for section in self.wingSections_to_show:

            isec      = self.wingSections.index (section)
            sec_msgs  = [m for m in messages if isec in m.sections]
            if not (section.defines_airfoil or sec_msgs):
                continue                                                    # strak section without message

            x, y = section.line ()
            if dy is None:
                dy = (y[1] - y[0]) / 4                                      # constant label offset - root first

            # the missing file - and not the airfoil it was replaced with

            if section.airfoil_file_missing:
                text = Path (section.airfoil_file_missing).stem
            else:
                text = section.airfoil_nick_name if self.wing.airfoil_use_nick else section.airfoil.name
            if sec_msgs:
                text = f"{text}: {', '.join (m.text for m in sec_msgs)}"

            status = Solid_Message.worst_status (sec_msgs) if checked else None
            color  = self._status_color (status)

            self._plot_dataItem (x, y, pen=pg.mkPen (color, width=1.5), antialias=True, zValue=2)
            self._plot_label (x[0], y[0] - dy, text, status, anchor=(0.0,1.0), angle=35.0)


    def _plot_locations (self, messages: list[Solid_Message]):
        """ span position of a message as line LE to TE, a span range as band - if OK only its text """

        s_label, n_stacked = None, 0                                        # position of the former label

        for m in sorted (messages, key=lambda m: sum (m.span_range)):

            color  = self._status_color (m.status)
            s0, s1 = sorted (m.span_range)
            s_mid  = (s0 + s1) / 2

            if m.status == Status.OK:
                pass
            elif s1 - s0 < 1e-6:                                            # position - line 
                le, te = self.planform.le_te_at (s0)
                line   = Qt.PenStyle.DashLine if m.status == Status.INFO else Qt.PenStyle.SolidLine
                self._plot_dataItem ([s0, s0], [le, te], pen=pg.mkPen (color, width=1.5, style=line), 
                                     antialias=True, zValue=4)
            else:                                                           # range - band
                s      = np.linspace (s0, s1, 30)
                le, te = np.array ([self.planform.le_te_at (si) for si in s]).T
                color.setAlphaF (0.6)
                le_item = self._plot_dataItem (s, le, pen=pg.mkPen (color, width=1), zValue=1)
                te_item = self._plot_dataItem (s, te, pen=pg.mkPen (color, width=1), zValue=1)
                color.setAlphaF (0.25)
                fill = pg.FillBetweenItem (le_item, te_item, brush=pg.mkBrush (color))
                fill.setZValue (1)
                self._add (fill)

            # text below the TE - aligned to root and tip, stacked if close to the former one

            span, dist = self.planform.span, self.LABEL_DIST * self.planform.span
            n_stacked  = n_stacked + 1 if s_label is not None and s_mid - s_label < dist else 0
            s_label    = s_mid

            x_anchor   = 0.0 if s_mid < dist else 1.0 if s_mid > span - dist else 0.5
            y          = max (self.planform.le_te_at (s)[1] for s in np.linspace (max (s_mid - dist, 0.0), min (s_mid + dist, span), 10))
            self._plot_label (s_mid, y, m.text, m.status, anchor=(x_anchor, -0.3 - n_stacked))      # in label heights


    def _status_color (self, status: Status | None, background: bool = False) -> QColor:
        """ color of the common widget style for status - None: not checked yet """

        if status is None:
            return QColor (self.COLOR_PENDING)
        return style_color (self.STYLE_STATUS [status], background=background)


    def _plot_label (self, x: float, y: float, text: str, status: Status | None, **kwargs):
        """ 
        text on a background colored by status - None: not checked yet
        A TextItem, as the label of _plot_point isn't taken into account by the auto range of the view
        """

        if status is None:
            color, fill = self.COLOR_PENDING, QColor (0, 0, 0, 100)
        else:
            color, fill = QColor ('white'), self._status_color (status, background=True)

        label = pg.TextItem (text, color=color, fill=pg.mkBrush (fill), ensureInBounds=True, **kwargs)
        label.setPos (*self.t_fn (x, y))
        label.setZValue (5)
        self._add (label)



class Solid_Quality_Artist (Solid_Messages_Artist):
    """
    Plot the quality of a built Wing_Solid along the span
        - deviation of upper and lower side from PC2's strak [mm] - positive is outwards
        - the range being fine in green
        - the quality messages at their span position
        - the wing sections defining an airfoil
    """

    COLOR_UPPER   = QColor ('deepskyblue')
    COLOR_LOWER   = QColor ('violet')
    COLOR_SECTION = QColor ('dimgray')

    @staticmethod
    def y_limit (solid: Wing_Solid) -> float:
        """ limit of the y range [mm] - at least the range being fine, so a good solid looks good """
        return 1.5 * max (STRAK_DEV_WARN, solid.quality.dev_max)


    @override
    def _plot (self): 

        solid = self.wing_solid
        if solid is None or solid.quality is None:
            return

        y_limit = self.y_limit (solid)

        # range being fine

        color = style_color (style.GOOD)
        for y in (-STRAK_DEV_WARN, STRAK_DEV_WARN):
            self._add (pg.InfiniteLine (pos=y, angle=0, pen=pg.mkPen (color, width=1, style=Qt.PenStyle.DashLine)))
        color.setAlphaF (0.12)
        region = pg.LinearRegionItem (values=(-STRAK_DEV_WARN, STRAK_DEV_WARN), orientation='horizontal', movable=False,
                                      brush=pg.mkBrush (color), pen=pg.mkPen (None))
        region.setZValue (-10)
        self._add (region)

        # wing sections with the name of the airfoil

        for section in self.wingSections_to_show:
            if section.defines_airfoil:
                name = section.airfoil_nick_name if self.wing.airfoil_use_nick else section.airfoil.name
                self._plot_dataItem ([section.x, section.x], [-y_limit, y_limit], 
                                     pen=pg.mkPen (self.COLOR_SECTION, width=1), zValue=1)
                self._plot_point (section.x, -y_limit, size=0, color=self.COLOR_SECTION, text=name, 
                                  textColor=self.COLOR_SECTION.lighter (130), angle=90, anchor=(0, 0))

        # deviation 

        quality = solid.quality
        for dev, color, name in ((quality.dev_upper, self.COLOR_UPPER, "Upper side"),
                                 (quality.dev_lower, self.COLOR_LOWER, "Lower side")):
            self._plot_dataItem (quality.s, dev, pen=pg.mkPen (color, width=2), name=name, antialias=True, zValue=3)

        # messages - beside their line, below title and legend

        for i, m in enumerate (m for m in solid.quality_messages if m.span_range is not None):
            s        = sum (m.span_range) / 2
            x_anchor = -0.03 if s < 0.7 * solid.span else 1.03
            self._plot_dataItem ([s, s], [-y_limit, y_limit], zValue=2,
                                 pen=pg.mkPen (self._status_color (m.status), width=1, style=Qt.PenStyle.DotLine))
            self._plot_label (s, y_limit * 0.65, m.text, m.status, anchor=(x_anchor, -1.1 * i))     # stacked



class Image_Artist (Abstract_Artist_Planform):
    """
    Plot an image based on a Image_Definition
    """

    sig_scale_point_changed     = pyqtSignal ()                    # planform data changed 


    def __init__ (self, *args, as_background=False, image_def=None, **kwargs):

        self._as_background = as_background                                 # background image mode 

        self._qimage = None 
        self._image_def = image_def
        self._imageItem = None
        self._inverted  = False

        self._point_le  = None
        self._point_te  = None

        super().__init__ (*args, **kwargs)

    @override
    @property
    def data_object (self): 
        # in case of as_background there is no data object, return dummy to enable plotting 
        return super().data_object if super().data_object is not None else "dummy"


    @property
    def img_def (self) -> Image_Definition:
        """ the actual image definition"""
        return self._image_def() if callable(self._image_def) else self._image_def


    @property
    def as_background (self) -> bool: 
        """ show image as background, scaled to span """
        return self._as_background

    
    @property
    def imageItem (self) -> pg.ImageItem:
        """ the pg imageItem (nd.array of qimage)"""
        if self._imageItem is None: 
            self._imageItem = pg.ImageItem() # self.image_np
        return self._imageItem


    def _apply_orientation (self):
        """ apply image definition orientation settings """

        # start with a new identity transformation matrix 
        tr = QTransform()               

        # mirror x and y 
        if self.img_def.mirrored_horizontal:
            tr.scale (-1, 1)
            tr.translate (-self.imageItem.width(),0)

        if self.img_def.mirrored_vertical:
            tr.scale (1, -1)
            tr.translate (0,-self.imageItem.height())

        if self.img_def.rotated:
            tr.rotate (-90)

        self.imageItem.setTransform (tr)
        

    def _apply_coloring (self):
        """ apply image definition color settings """

        # apply levels (lower and upper boundary of color value) = brightness & contrast
        self.imageItem.setLevels ([self.img_def.black_level, self.img_def.white_level])  

        # invert pixels
        if self.img_def.invert:
            # https://stackoverflow.com/questions/47382482/inverting-pixels-of-an-rgb-image-in-python
            self.imageItem.image[:, :, :3] = 255 - self.imageItem.image[:, :, :3]

        # remove red from rgb
        if self.img_def.remove_red:
            self.imageItem.image[:, :, 0] = 0


    def _apply_scale_to_planform (self):
        """ move to 0,0 and scale to span"""

        # get current transformation (orientation already applied) 
        tr = self.imageItem.transform()

        # move le-root of image to 0,0
        imp_0_x  = self.img_def.point_le[0]
        imp_0_y  = self.img_def.point_le[1]

        tr = tr * QTransform (1, 0, 0, 1, - imp_0_x, - imp_0_y)

        # scale span of image to planform span 
        img_span = self.img_def.point_te[0] - self.img_def.point_le[0]
        scale = self.planform.span / img_span

        tr = tr * QTransform (scale, 0, 0, scale, 0, 0)

        self.imageItem.setTransform (tr)


    def _create_imageItem (self) -> pg.ImageItem:
        """ create the final, scaled imageItem"""

        self._imageItem = None

        # re-set original qimage into imageItem 
        self.imageItem.setImage (pg.functions.imageToArray (self._qimage))

        # apply defined transformations 
        self._apply_orientation ()
        self._apply_coloring ()

        if self.as_background:
            self._apply_scale_to_planform ()


    @override    
    def _remove_plots (self):
        """ remove self plots from GraphicsView """
        super()._remove_plots()
        self._imageItem = None
        self._qimage = None 


    def _plot (self):

        if not self.img_def.exists: return 

        logger.debug (f"{self} reset and plot image [{self.img_def.pathFilename}]")

        # load file as QImage, convert to ImageItem, apply modifications 

        self._qimage = QImage()
        self._qimage.load (self.img_def.pathFilename_abs)
        self._qimage.convertTo (QImage.Format.Format_ARGB32)                    # ensure not an indexed 8bit 

        self._create_imageItem ()

        self.imageItem.setZValue (0)

        # add ImageItem to PltItem (Viewbox)  

        self._add (self.imageItem)

        # movable points for le and tip only in edit mode (not background) 

        if not self.as_background:

            xy   = self.img_def.point_le     
            self._point_le = self.Movable_Image_Point (xy, name="Move to Root of Leading edge", movable=True, size=11,
                                                       on_changed=self._on_point_le_moved)
            self._add (self._point_le)


            xy   = self.img_def.point_te     
            self._point_te = self.Movable_Image_Point (xy, name="Move to very Tip", movable=True, label_anchor=(1.2,1),  size=11,
                                                       on_changed=self._on_point_te_moved)
            self._add (self._point_te)


    def _on_point_le_moved (self):
        self.img_def.set_point_le ((round(self._point_le.x,2), round(self._point_le.y,2)))
        self.sig_scale_point_changed.emit()

    def _on_point_te_moved (self):
        self.img_def.set_point_te ((round(self._point_te.x,2), round(self._point_te.y,2)))
        self.sig_scale_point_changed.emit()

    # -------------------------------------------------


    class Movable_Image_Point (Movable_Point):

        @override
        def _label_opts (self, moving=False, hover=False) -> dict:
            """ returns the label options as dict """

            if moving or hover:
                labelOpts = {'color': QColor("red"),
                            'anchor': self._label_anchor,
                            'offset': (5, 0)}
            else: 
                labelOpts = {'color': QColor("red"),
                            'anchor': self._label_anchor,
                            'offset': (5, 0)}
            return labelOpts

        @override
        def label_moving (self, *_):
            """ the label when moving - can be overloaded """
            return f"{self.y:.4n}@{self.x:.4n}"

        @override
        def _finished (self):
            """ default slot -  when point move is finished """
            self._changed()



class Wing_Data_Artist (Abstract_Artist_Planform):
    """
    Plot some data of the wing
    """

    def __init__ (self, *args, ref_wing_fn: Callable | None = None, **kwargs):
        self._ref_wing_fn = ref_wing_fn
        super().__init__ (*args, **kwargs)


    @staticmethod
    def _table_row (label: str, value: str, unit: str = "",
                    reference_value: str | None = None) -> str:
        reference_cell = (f'<td align="right" style="padding-left: 20px;">'
                          f'<span style="color: {COLOR_REF_PC2.name()};">'
                          f'{html.escape(reference_value)}</span></td>'
                          f'<td><span style="color: {COLOR_REF_PC2.name()};">'
                          f'{html.escape(unit)}</span></td>'
                          if reference_value is not None else "")
        return (f'<tr><td style="padding-right: 10px;">{html.escape(label)}</td>'
                f'<td align="right">{html.escape(value)}</td>'
                f"<td>{html.escape(unit)}</td>{reference_cell}</tr>")


    def _plot (self):

        wing_area, wing_ar, mac, mac_le, np = self.wing.wing_data ()
        span        = f"{self.wing.wingspan:.1f}"
        root_chord  = f"{self.wing.chord_root:.1f}"
        area        = f"{wing_area/10000:.2f}"
        ar          = f"{wing_ar:.2f}"
        mac_value   = f"{mac:.1f}"
        mac_le      = f"{mac_le:.1f}"
        np_x        = f"{np[1]:.1f}"
        dihedral    = self.wing.planform.wingSections[0].dihedral

        ref_wing : Wing  = self._ref_wing_fn() if callable(self._ref_wing_fn) else None
        if ref_wing is not None:
            ref_area, ref_ar, ref_mac, ref_mac_le, ref_np = ref_wing.wing_data ()
            ref_span        = f"{ref_wing.wingspan:.1f}"
            ref_root_chord  = f"{ref_wing.chord_root:.1f}"
            ref_area_value  = f"{ref_area/10000:.2f}"
            ref_ar          = f"{ref_ar:.2f}"
            ref_mac_value   = f"{ref_mac:.1f}"
            ref_mac_le      = f"{ref_mac_le:.1f}"
            ref_np_x        = f"{ref_np[1]:.1f}"
        else:
            ref_span = ref_root_chord = ref_area_value = ref_ar = None
            ref_mac_value = ref_mac_le = ref_np_x = None

        rows = []
        if ref_wing is not None:
            rows.append ('<tr><td></td><td></td>'
                         f'<td></td><td align="left" colspan="2" style="padding-left: 20px;">'
                         f'<span style="color: {COLOR_REF_PC2.name()};">'
                         f'{html.escape(ref_wing.name)}</span></td></tr>')
        else:
            rows.append ('<tr></tr>')

        rows.append (self._table_row ("Wing Span", span, "mm", ref_span))
        rows.append (self._table_row ("Root Chord", root_chord, "mm", ref_root_chord))
        rows.append (self._table_row ("Wing Area", area, "dm²", ref_area_value))
        rows.append (self._table_row ("Aspect Ratio", ar, "", ref_ar))
        rows.append (self._table_row ("MAC", mac_value, "mm", ref_mac_value))
        rows.append (self._table_row ("MAC_LE", mac_le, "mm", ref_mac_le))
        rows.append (self._table_row ("NP_x geometric", np_x, "mm", ref_np_x))

        if dihedral != 0:
            rows.append (self._table_row ("Root Dihedral", f"{dihedral:.1f}", "°"))

        table = '<table cellspacing="4" cellpadding="0">' + "".join(rows) + "</table>"
        offset_y = 40 if not self.wing.is_dihedral else 40                  # below title and subtitle
        self._plot_text (table, parentPos=(0.0,0.0), itemPos=(0,0), offset=(60,offset_y))




class Wing_Performance_Artist (Abstract_Artist_Planform):
    """
    Plot VLM KPIs in a table, optionally comparing a reference polar.
    """

    def __init__ (self, *args,
                  polar_fn: Callable[[], VLM_Polar | None] | None = None,
                  ref_polar_fn: Callable[[], VLM_Polar | None] | None = None,
                  ref_wing_fn: Callable[[], Wing | None] | None = None,
                  **kwargs):

        self._polar_fn      = polar_fn
        self._ref_polar_fn  = ref_polar_fn
        self._ref_wing_fn   = ref_wing_fn

        super().__init__ (*args, **kwargs)


    @property
    def vlm_polar (self) -> VLM_Polar | None:
        """ current wing polar """
        return self._polar_fn() if callable(self._polar_fn) else None

    @property
    def ref_vlm_polar (self) -> VLM_Polar | None:
        """ reference VLM polar """
        return self._ref_polar_fn() if callable(self._ref_polar_fn) else None


    @staticmethod
    def _table_row (label: str, value: str, unit: str = "",
                    reference_value: str | None = None) -> str:
        reference_cell = (f'<td align="right" style="padding-left: 20px;">'
                          f'<span style="color: {COLOR_REF_PC2.name()};">'
                          f'{html.escape(reference_value)}</span></td>'
                          f'<td><span style="color: {COLOR_REF_PC2.name()};">'
                          f'{html.escape(unit)}</span></td>'
                          if reference_value is not None else "")
        return (f'<tr><td style="padding-right: 10px;">{html.escape(label)}</td>'
                f'<td align="right">{html.escape(value)}</td>'
                f"<td>{html.escape(unit)}</td>{reference_cell}</tr>")


    def _plot (self):

        # polars ready?

        polar = self.vlm_polar
        if polar is None:
            self._plot_text ("Polar not ready... ", color="dimgray",
                             fontSize=self.SIZE_HEADER, itemPos=(0.5,1))
            return

        ref_polar = self.ref_vlm_polar
        polars = [polar] if ref_polar is None else [polar, ref_polar]
        for vlm_polar in polars:
            if not vlm_polar.is_ready:
                n_running = Polar_Task.get_total_n_polars_running()
                if n_running > 0:
                    self._plot_text (f"Generating airfoil polars... ({n_running} running)",
                                     color="dimgray", fontSize=self.SIZE_HEADER, itemPos=(0.5,1))
                elif vlm_polar.error_reason:
                    self._plot_text ('<br>'.join(vlm_polar.error_reason),
                                     color=COLOR_ERROR, itemPos=(0.5,0.5))
                else:
                    self._plot_text ("Polar not ready for opPoint - this should not happen",
                                     color="red", itemPos=(0.5,1))
                return
            vlm_polar.generate_polar()

        # plot data

        def kpi_text (vlm_polar: VLM_Polar, kpi: VLM_KPI, decimals: int) -> str:
            _, value, _, _ = vlm_polar.kpi_in (kpi, (VLM_Var.WING_CD, VLM_Var.WING_CL))
            return (f"{value:.{decimals}f}"
                    if value is not None and np.isfinite(value) else "n/a")

        glide_max = kpi_text (polar, VLM_KPI.GLIDE_MAX, 1)
        cd_min    = kpi_text (polar, VLM_KPI.CD_MIN, 5)
        cd_0      = kpi_text (polar, VLM_KPI.CD_0, 5)
        cl_max    = kpi_text (polar, VLM_KPI.CL_MAX, 2)

        if ref_polar is not None:
            ref_glide_max = kpi_text (ref_polar, VLM_KPI.GLIDE_MAX, 1)
            ref_cd_min    = kpi_text (ref_polar, VLM_KPI.CD_MIN, 5)
            ref_cd_0      = kpi_text (ref_polar, VLM_KPI.CD_0, 5)
            ref_cl_max    = kpi_text (ref_polar, VLM_KPI.CL_MAX, 2)
        else:
            ref_glide_max = ref_cd_min = ref_cd_0 = ref_cl_max = None

        rows = []
        if ref_polar is not None:
            ref_wing = self._ref_wing_fn() if callable(self._ref_wing_fn) else None
            ref_name = ref_wing.name if ref_wing is not None else "Reference"
            rows.append ('<tr><td></td><td></td>'
                         f'<td></td><td align="left" colspan="2" style="padding-left: 20px;">'
                         f'<span style="color: {COLOR_REF_PC2.name()};">'
                         f'{html.escape(ref_name)}</span></td></tr>')
        else:
            rows.append ('<tr></tr>')

        rows.append (self._table_row (VLM_KPI.GLIDE_MAX.value, glide_max, reference_value=ref_glide_max))
        rows.append (self._table_row (VLM_KPI.CD_MIN.value, cd_min, reference_value=ref_cd_min))
        if polar.is_T1:
            rows.append (self._table_row (VLM_KPI.CD_0.value, cd_0, reference_value=ref_cd_0))
        rows.append (self._table_row (VLM_KPI.CL_MAX.value, cl_max, reference_value=ref_cl_max))

        table = '<table cellspacing="4" cellpadding="0">' + "".join(rows) + "</table>"
        self._plot_text (table, parentPos=(0.0,0.0), itemPos=(0,0), offset=(60,50))



class Polar_Artist (Abstract_Artist_Planform):
    """Plot the polars of airfoils of wingSections"""

    def __init__ (self, *args, 
                  xyVars = (var.CD, var.CL), 
                  show_strak=False, 
                  **kwargs):
        super().__init__ (*args, **kwargs)

        self._show_strak  = show_strak                  # show also straked airfoils 
        self._show_points = False                       # show point marker 
        self._show_VLM_polars = False                   # show only VLM polars 
        self._xyVars = xyVars                           # definition of x,y axis
        self._min_re_asK = 0                            # minimum re number to be plotted

    @property
    def show_strak (self) -> bool:
        """ true - show also straked airfoils """
        return self._show_strak
    def set_show_strak (self, aBool : bool):
        self._show_strak = aBool == True
        self.refresh()


    @property
    def xyVars(self): return self._xyVars
    def set_xyVars (self, xyVars: Tuple[var, var]): 
        """ set new x, y variables for polar """
        self._xyVars = xyVars 
        self.refresh()


    @property
    def min_re_asK (self) -> int: 
        return self._min_re_asK 
    def set_min_re_asK (self, aVal: int ): 
        """ set minimum re number to be plotted for polar """
        self._min_re_asK = aVal 
        self.refresh()

    @property
    def show_VLM_polars (self) -> bool:
        """ true - show only VLM polars (if exist) """
        return self._show_VLM_polars
    def set_show_VLM_polars (self, aBool : bool):
        self._show_VLM_polars = aBool
        self.refresh()


    def _plot (self): 
        """Plot the wing-section polar curves in the prepared axes."""

        # strak airfoils if needed to get the generated airfoil names

        if (self.show_strak or self.show_VLM_polars) and not self.wingSections.strak_done:
            self.wingSections.do_strak (geometry_class=GEO_BASIC)

        # wing sections depending on VLM_polar

        self._show_all_sections = self.show_VLM_polars 

        # get airfoil colors - same as Airfoil_Artist

        colors = random_colors (len(self.wingSections_to_show), h_start=0.4)

        # plot polars of airfoils

        nPolar_plotted      = 0 
        nPolar_generating   = 0                     # is there a polar in calculation 
        error_msg           = []  

        for i, section in enumerate (self.wingSections_to_show):

            airfoil = section.airfoil
            if (airfoil.isLoaded) and not (not self.show_strak and airfoil.isBlendAirfoil):

                color_airfoil : QColor = colors[i]

                # get / prepare polars - filter for minimum re number and only active polars
                 
                polarSet : Polar_Set = airfoil.polarSet
                if self.show_VLM_polars:
                    polarSet.ensure_polars_VLM ()
                polarSet.load_or_generate_polars ()

                polars_to_plot : list[Polar] = []
                for polar in polarSet.polars:
                    if polar.active and polar.re_asK >= self.min_re_asK:
                        if not self.show_VLM_polars and not polar.is_VLM_polar:
                            polars_to_plot.append (polar)
                        elif self.show_VLM_polars and polar.is_VLM_polar:
                            polars_to_plot.append (polar)

                for iPolar, polar in enumerate(reversed(polars_to_plot)): 

                    # generate increasing color hue value for the polars of an airfoil 
                    color = color_in_series (color_airfoil, iPolar, len(polars_to_plot), delta_hue=0.1)

                    if self.wing.airfoil_use_nick:
                        label_airfoil =  f"{section.airfoil_nick_name} @ {section.name_short}" 
                    else: 
                        label_airfoil =  f"{airfoil.name} @ {section.name_short}" 

                    self._plot_polar (airfoil.isBlendAirfoil, section.is_for_panels, label_airfoil, polar, color)

                    if not polar.isLoaded: 
                        nPolar_generating += 1
                    elif polar.error_occurred:
                        # in error_msg could be e.g. '<' 
                        error_msg.append (f"'{airfoil.name_to_show} - {polar.name}': {html.escape(polar.error_reason)}")
                    else: 
                        nPolar_plotted += 1

        # show error messages 

        if error_msg:
            text = '<br>'.join (error_msg)          
            self._plot_text (text, color=COLOR_ERROR, itemPos=(0.5,0.5))

        # show generating message 

        if nPolar_generating > 0: 
            if nPolar_generating == 1:
                text = f"Generating polar"
            else: 
                text = f"Generating {nPolar_generating} polars"
            self._plot_text (text, color= "dimgray", fontSize=self.SIZE_HEADER, itemPos=(0.5, 1))




    def _plot_polar (self, isBlendAirfoil: bool, section_is_for_panels : bool, label_airfoil: str, polar: Polar, color): 
        """ plot a single polar"""

        # build nice label (for first polar)

        if label_airfoil:
            label = f"{label_airfoil} {polar.re_asK}k"  
            if not polar.isLoaded:
                label = label + ' generating'                       # async polar generation  
        else: 
            label = None 

        # finally plot 
        if section_is_for_panels:
            pen = pg.mkPen(color, width=1.0, style=Qt.PenStyle.DotLine)
            antialias = False
        elif isBlendAirfoil:
            pen = pg.mkPen(color, width=1.0, style=Qt.PenStyle.DashLine)
            antialias = False
        else:
            pen = pg.mkPen(color, width=1.5)
            antialias = True

        x,y = polar.ofVars (self.xyVars)

        self._plot_dataItem  (x, y, name=label, pen = pen, 
                                symbol=None, antialias = antialias, zValue=1)
