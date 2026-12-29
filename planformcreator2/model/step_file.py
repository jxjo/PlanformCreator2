#!/usr/bin/env python
# -*- coding: utf-8 -*-
"""

STEP file writer (ISO 10303-21, AP214) for B-rep solids made of B-spline and planar faces

    Generic - no wing knowledge. Unit is mm.

    Step_File                           - collects entities and writes the file

    See doc/Wing_Solid_design.md §8.2
"""

from __future__                     import annotations

from datetime                       import datetime
from pathlib                        import Path

import numpy as np


SCHEMA      = "AUTOMOTIVE_DESIGN { 1 0 10303 214 1 1 1 1 }"
UNCERTAINTY = 1e-4                              # distance accuracy [mm]



def _real (value: float) -> str:
    """STEP real - always with a decimal point, e.g. '1.', '-0.25', '1.5E-05'."""

    s = f"{float (value):.12G}"
    if s in ("-0", "0"):
        return "0."
    mantissa, _, exponent = s.partition ("E")
    if "." not in mantissa:
        mantissa += "."
    return mantissa + ("E" + exponent if exponent else "")


def _string (text: str) -> str:
    """STEP string - apostrophes doubled, ASCII only."""
    return "'" + text.encode ("ascii", "replace").decode ().replace ("'", "''") + "'"


def _refs (ids) -> str:
    """List of entity references '(#1,#2)'."""
    return "(" + ",".join (f"#{i}" for i in ids) + ")"


def _reals (values) -> str:
    """List of reals '(1.,2.5)'."""
    return "(" + ",".join (_real (v) for v in values) + ")"


def _ints (values) -> str:
    """List of integers '(4,1,4)'."""
    return "(" + ",".join (str (int (v)) for v in values) + ")"


def _bool (value: bool) -> str:
    """STEP boolean."""
    return ".T." if value else ".F."



class Step_File:
    """
    Collects the entities of B-rep solids and writes them as one AP214 STEP file.

    Usage:
        step  = Step_File ("wing")
        v0    = step.vertex ((0, 0, 0))
        ...
        solid = step.solid ("wing right", faces)
        step.write ("wing.step", [("wing right", solid)])      # more parts: assembly "wing"
    """

    def __init__ (self, product_name: str = "part", application: str = "PlanformCreator2"):
        self._product_name = product_name
        self._application  = application
        self._entities : list[str] = []


    # ----- geometry ---------------------------------------------------------


    def point (self, xyz) -> int:
        """CARTESIAN_POINT - returns its id."""
        return self._add (f"CARTESIAN_POINT('',{_reals (xyz)})")


    def direction (self, xyz) -> int:
        """DIRECTION of a (normalized) vector."""
        v = np.asarray (xyz, dtype=float)
        return self._add (f"DIRECTION('',{_reals (v / np.linalg.norm (v))})")


    def axis_placement (self, origin, axis, ref_direction) -> int:
        """AXIS2_PLACEMENT_3D - ref_direction is made orthogonal to axis."""
        axis = np.asarray (axis, dtype=float)
        axis = axis / np.linalg.norm (axis)
        ref  = np.asarray (ref_direction, dtype=float)
        ref  = ref - np.dot (ref, axis) * axis
        return self._add (f"AXIS2_PLACEMENT_3D('',#{self.point (origin)},"
                          f"#{self.direction (axis)},#{self.direction (ref)})")


    def plane (self, origin, normal, ref_direction) -> int:
        """PLANE through origin with normal."""
        return self._add (f"PLANE('',#{self.axis_placement (origin, normal, ref_direction)})")


    def bspline_curve (self, degree: int, cpoints: np.ndarray, knots, mults) -> int:
        """
        B_SPLINE_CURVE_WITH_KNOTS

        Args:
            degree:  polynomial degree
            cpoints: (n, 3) control points
            knots:   distinct knot values
            mults:   multiplicity of each knot
        """
        ids = [self.point (p) for p in np.asarray (cpoints, dtype=float)]
        return self._add (f"B_SPLINE_CURVE_WITH_KNOTS('',{degree},{_refs (ids)},.UNSPECIFIED.,.F.,.F.,"
                          f"{_ints (mults)},{_reals (knots)},.UNSPECIFIED.)")


    def bspline_surface (self, degree_u: int, degree_v: int, cpoints: np.ndarray,
                         knots_u, mults_u, knots_v, mults_v) -> int:
        """
        B_SPLINE_SURFACE_WITH_KNOTS

        Args:
            degree_u, degree_v: polynomial degrees
            cpoints:            (n_u, n_v, 3) control points
            knots_u, knots_v:   distinct knot values
            mults_u, mults_v:   multiplicity of each knot
        """
        cpoints = np.asarray (cpoints, dtype=float)
        rows    = [_refs ([self.point (p) for p in row]) for row in cpoints]
        return self._add (f"B_SPLINE_SURFACE_WITH_KNOTS('',{degree_u},{degree_v},({','.join (rows)}),"
                          f".UNSPECIFIED.,.F.,.F.,.F.,{_ints (mults_u)},{_ints (mults_v)},"
                          f"{_reals (knots_u)},{_reals (knots_v)},.UNSPECIFIED.)")


    # ----- topology ---------------------------------------------------------


    def vertex (self, xyz) -> int:
        """VERTEX_POINT at xyz."""
        return self._add (f"VERTEX_POINT('',#{self.point (xyz)})")


    def edge (self, v_start: int, v_end: int, curve: int, same_sense: bool = True) -> int:
        """EDGE_CURVE from vertex v_start to v_end along curve."""
        return self._add (f"EDGE_CURVE('',#{v_start},#{v_end},#{curve},{_bool (same_sense)})")


    def face (self, loop: list[tuple[int, bool]], surface: int, same_sense: bool) -> int:
        """
        ADVANCED_FACE with one outer bound.

        Args:
            loop:       (edge id, orientation) in loop order - counterclockwise seen from outside
            surface:    surface id
            same_sense: True if the surface normal points outwards
        """
        oriented = [self._add (f"ORIENTED_EDGE('',*,*,#{edge},{_bool (forward)})") for edge, forward in loop]
        loop_id  = self._add (f"EDGE_LOOP('',{_refs (oriented)})")
        bound    = self._add (f"FACE_OUTER_BOUND('',#{loop_id},.T.)")
        return self._add (f"ADVANCED_FACE('',({'#' + str (bound)}),#{surface},{_bool (same_sense)})")


    def solid (self, name: str, faces: list[int]) -> int:
        """MANIFOLD_SOLID_BREP of a closed shell of faces."""
        shell = self._add (f"CLOSED_SHELL('',{_refs (faces)})")
        return self._add (f"MANIFOLD_SOLID_BREP({_string (name)},#{shell})")


    # ----- output -----------------------------------------------------------


    def text (self, parts: list[tuple[str, int]], file_name: str = "") -> str:
        """
        Complete STEP file content.

        Args:
            parts:     (name, solid id) - each solid becomes a named part (product).
                       More than one part: the parts are placed in an assembly named product_name.
            file_name: name of the file for the header
        """

        data = list (self._entities)
        n    = len (data)

        def add (entity: str) -> int:
            data.append (entity)
            return len (data)

        # contexts

        app_ctx   = add ("APPLICATION_CONTEXT('core data for automotive mechanical design processes')")
        add (f"APPLICATION_PROTOCOL_DEFINITION('international standard','automotive_design',2000,#{app_ctx})")
        prod_ctx  = add (f"PRODUCT_CONTEXT('',#{app_ctx},'mechanical')")
        def_ctx   = add (f"PRODUCT_DEFINITION_CONTEXT('part definition',#{app_ctx},'design')")

        def product (name: str) -> tuple[int, int]:
            """PRODUCT ... PRODUCT_DEFINITION_SHAPE - returns (product definition, shape)."""
            name      = _string (name)
            prod      = add (f"PRODUCT({name},{name},'',(#{prod_ctx}))")
            add (f"PRODUCT_RELATED_PRODUCT_CATEGORY('part',$,(#{prod}))")
            formation = add (f"PRODUCT_DEFINITION_FORMATION('','',#{prod})")
            prod_def  = add (f"PRODUCT_DEFINITION('design','',#{formation},#{def_ctx})")
            return prod_def, add (f"PRODUCT_DEFINITION_SHAPE('','',#{prod_def})")

        # units and context - mm

        length    = add ("(LENGTH_UNIT()NAMED_UNIT(*)SI_UNIT(.MILLI.,.METRE.))")
        angle     = add ("(NAMED_UNIT(*)PLANE_ANGLE_UNIT()SI_UNIT($,.RADIAN.))")
        solid_ang = add ("(NAMED_UNIT(*)SI_UNIT($,.STERADIAN.)SOLID_ANGLE_UNIT())")
        uncert    = add (f"UNCERTAINTY_MEASURE_WITH_UNIT(LENGTH_MEASURE({_real (UNCERTAINTY)}),#{length},"
                         f"'distance_accuracy_value','confusion accuracy')")
        context   = add (f"(GEOMETRIC_REPRESENTATION_CONTEXT(3)GLOBAL_UNCERTAINTY_ASSIGNED_CONTEXT((#{uncert}))"
                         f"GLOBAL_UNIT_ASSIGNED_CONTEXT((#{length},#{angle},#{solid_ang}))"
                         f"REPRESENTATION_CONTEXT('Context3D','3D Context with UNIT and UNCERTAINTY'))")

        def axis () -> int:
            """Global axis placement - identity."""
            origin = add ("CARTESIAN_POINT('',(0.,0.,0.))")
            z_dir  = add ("DIRECTION('',(0.,0.,1.))")
            x_dir  = add ("DIRECTION('',(1.,0.,0.))")
            return add (f"AXIS2_PLACEMENT_3D('',#{origin},#{z_dir},#{x_dir})")

        # parts - one product with a B-rep representation each

        part_items = []
        for name, solid in parts:
            prod_def, shape = product (name)
            part_axis = axis ()
            rep = add (f"ADVANCED_BREP_SHAPE_REPRESENTATION({_string (name)},{_refs ([part_axis, solid])},#{context})")
            add (f"SHAPE_DEFINITION_REPRESENTATION(#{shape},#{rep})")
            part_items.append ((name, prod_def, part_axis, rep))

        # assembly - parts placed without transformation

        if len (parts) > 1:
            asm_def, asm_shape = product (self._product_name)
            asm_axis = axis ()
            asm_rep  = add (f"SHAPE_REPRESENTATION({_string (self._product_name)},(#{asm_axis}),#{context})")
            add (f"SHAPE_DEFINITION_REPRESENTATION(#{asm_shape},#{asm_rep})")

            for i, (name, prod_def, part_axis, rep) in enumerate (part_items, start=1):
                usage = add (f"NEXT_ASSEMBLY_USAGE_OCCURRENCE('{i}',{_string (name)},'',#{asm_def},#{prod_def},$)")
                usage_shape = add (f"PRODUCT_DEFINITION_SHAPE('','',#{usage})")
                transform   = add (f"ITEM_DEFINED_TRANSFORMATION('','',#{part_axis},#{asm_axis})")
                relation    = add (f"(REPRESENTATION_RELATIONSHIP('','',#{rep},#{asm_rep})"
                                   f"REPRESENTATION_RELATIONSHIP_WITH_TRANSFORMATION(#{transform})"
                                   f"SHAPE_REPRESENTATION_RELATIONSHIP())")
                add (f"CONTEXT_DEPENDENT_SHAPE_REPRESENTATION(#{relation},#{usage_shape})")

        assert n == len (self._entities)
        timestamp = datetime.now ().strftime ("%Y-%m-%dT%H:%M:%S")
        header = ["ISO-10303-21;",
                  "HEADER;",
                  f"FILE_DESCRIPTION(({_string (self._product_name)}),'2;1');",
                  f"FILE_NAME({_string (file_name)},'{timestamp}',(''),(''),"
                  f"{_string (self._application)},{_string (self._application)},'');",
                  f"FILE_SCHEMA(('{SCHEMA}'));",
                  "ENDSEC;",
                  "DATA;"]
        body   = [f"#{i}={entity};" for i, entity in enumerate (data, start=1)]
        footer = ["ENDSEC;", "END-ISO-10303-21;"]
        return "\n".join (header + body + footer) + "\n"


    def write (self, path: str | Path, parts: list[tuple[str, int]]):
        """Write the STEP file with the given parts (name, solid id)."""
        path = Path (path)
        path.write_text (self.text (parts, path.name), encoding="ascii")


    # ----- private ----------------------------------------------------------


    def _add (self, entity: str) -> int:
        """Append entity, return its id."""
        self._entities.append (entity)
        return len (self._entities)
