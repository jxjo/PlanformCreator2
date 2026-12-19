#!/usr/bin/env python
# -*- coding: utf-8 -*-
"""

Closed 3D surface mesh of the right half wing - airfoils, chord, twist and dihedral

    Coordinates in [m] like VLM_Wing - x chordwise (downstream), y spanwise (right tip), z up

    The mesh is a structured grid of span stations x profile points. Each profile is a loop
    from the trailing edge upper side via the leading edge to the trailing edge lower side.

    Wing_3d                             - surface mesh of the wing
        |-- Airfoil_Sides               - upper and lower side of an airfoil defining section

    See doc/design_wing_3d.md
"""

from __future__                     import annotations

import logging
from time                           import perf_counter
from typing                         import TYPE_CHECKING, NamedTuple

import numpy as np

from .planform_mesh                 import Mesh_Strategy, stations_align_to_sections, stations_apply_width_min

if TYPE_CHECKING:
    from .VLM_wing                  import VLM_Wing, VLM_OpPoint, VLM_Var
    from .planform                  import WingSection
    from .wing                      import Wing

logger = logging.getLogger(__name__)
# logger.setLevel(logging.DEBUG)


N_STATIONS_SPAN  = 40                           # default spanwise panels before alignment to sections
N_POINTS_SIDE    = 31                           # default points per airfoil side incl. LE and TE
WY_DISTRIBUTION  = "-sine"                      # denser at the tip - like smooth paneling
WIDTH_MIN        = 0.002                        # min normalized stripe width
EPSILON          = 1e-6                         # span position tolerance [mm]
XN_BETA_LE       = 0.016                        # cosine angle range [π] of the chordwise grid - LE bunching
XN_BETA_TE       = 0.65                         #    like AirfoilEditor paneling (le_bunch 0.84, no te_bunch)



#-------------------------------------------------------------------------------
# helper classes
#-------------------------------------------------------------------------------


class Airfoil_Sides (NamedTuple):
    """Upper and lower side of the airfoil of a defining wing section - x ascending from LE to TE."""

    x       : float                             # span position of section [mm]
    cn      : float                             # normalized chord of section
    name    : str                               # airfoil name - same name means no blend
    upper_x : np.ndarray
    upper_y : np.ndarray
    lower_x : np.ndarray
    lower_y : np.ndarray


    @classmethod
    def of_section (cls, section: WingSection) -> Airfoil_Sides:
        """Sides of the airfoil of section."""

        geo = section.airfoil.geo
        upper_x, upper_y = cls._ascending (geo.upper.x, geo.upper.y)
        lower_x, lower_y = cls._ascending (geo.lower.x, geo.lower.y)
        return cls (section.x, section.cn, section.airfoil.name, upper_x, upper_y, lower_x, lower_y)


    def yn_loop (self, xn_side: np.ndarray) -> np.ndarray:
        """Profile heights yn sampled at xn_side of both sides as a profile loop."""
        return self.profile_loop (np.interp (xn_side, self.upper_x, self.upper_y),
                                  np.interp (xn_side, self.lower_x, self.lower_y))


    @staticmethod
    def profile_loop (upper: np.ndarray, lower: np.ndarray) -> np.ndarray:
        """Values of upper and lower side (both LE -> TE) as one loop TE upper -> LE -> TE lower."""
        return np.concatenate ((upper[::-1], lower[1:]))


    @staticmethod
    def _ascending (x, y) -> tuple[np.ndarray, np.ndarray]:
        """x, y ordered by ascending x - needed by np.interp."""
        x, y  = np.asarray (x, dtype=float), np.asarray (y, dtype=float)
        order = np.argsort (x)
        return x[order], y[order]



#-------------------------------------------------------------------------------
# Model
#-------------------------------------------------------------------------------


class Wing_3d:
    """
    3D surface mesh of the right half wing - airfoils, chord, twist and dihedral

    Built once - a change of the wing needs a new instance (see Wing.wing_3d)
    """

    def __init__ (self, wing: Wing, *,
                  n_stations_span: int = N_STATIONS_SPAN,
                  n_points_side: int = N_POINTS_SIDE):
        """
        Build the closed half wing surface mesh.

        Args:
            wing: the wing
            n_stations_span: spanwise panels before alignment to the wing sections
            n_points_side: points per airfoil side including LE and TE
        """
        if n_stations_span < 1 or n_points_side < 2:
            raise ValueError ("Invalid resolution of wing surface mesh")

        t0 = perf_counter ()

        self._wing          = wing
        self._n_points_side = int (n_points_side)
        self.sections : list[WingSection] = wing.planform.wingSections.without_for_panels

        # 1. span stations in master planform [mm]

        s_mm = self._span_stations (int (n_stations_span))

        # 2. planform geometry at the stations

        planform      = wing.planform
        wing_sections = planform.wingSections

        x_poly, le_poly, te_poly = planform.le_te_polyline ()
        le_mm    = np.interp (s_mm, x_poly, le_poly)
        chord_mm = np.interp (s_mm, x_poly, te_poly) - le_mm
        y_mm, z_mm = wing_sections.span_to_yz_3d (s_mm)

        self.stations_s     = s_mm / 1000.0                             # span positions [m]
        self.stations_le_x  = le_mm / 1000.0                            # x of leading edge [m]
        self.stations_chord = chord_mm / 1000.0                         # chord [m]
        self.stations_twist = np.array ([wing_sections.twist_at (s) for s in s_mm])   # [deg]
        self.stations_gamma = wing_sections.dihedral_gamma_at (s_mm)    # local dihedral [rad]
        self.stations_y     = y_mm / 1000.0                             # physical y of chord line [m]
        self.stations_z     = z_mm / 1000.0                             # physical z of chord line [m]

        self.stripes_s      = (self.stations_s[:-1] + self.stations_s[1:]) / 2.0
        self.sections_station_index = np.array (
            [np.argmin (np.abs (s_mm - section.x)) for section in self.sections], dtype=int)

        # 3. normalized profiles (n_s, n_p) - blended like strak

        self.xn, self.yn = self._profiles (s_mm, chord_mm / planform.chord_root)

        # 4. 3D coordinates (n_s, n_p) incl. twist and dihedral

        self.x, self.y, self.z = self._coordinates_3d ()
        self.vertices = np.column_stack ((self.x.ravel (), self.y.ravel (), self.z.ravel ()))

        # 5. closed surface topology

        self.faces, self.face_groups = self._closed_grid_faces (self.n_s, self._n_points_side)

        self.build_time = perf_counter () - t0
        logger.debug (f"{self} built in {self.build_time * 1000:.1f}ms")


    def __repr__ (self) -> str:
        # overwrite to get a nice print string
        return f"<{type(self).__name__} {self.n_s}x{self.n_p}>"


    @property
    def n_s (self) -> int:
        """Number of span stations."""
        return len (self.stations_s)


    @property
    def n_p (self) -> int:
        """Number of points of a profile loop."""
        return 2 * self._n_points_side - 1


    @property
    def i_le (self) -> int:
        """Index of the leading edge in a profile loop - same for all stations."""
        return self._n_points_side - 1


    @property
    def wing (self) -> "Wing":
        """Parent wing of the 3D representation."""
        return self._wing


    @property
    def vlm_wing (self) -> VLM_Wing:
        """VLM wing of the wing - lazily created by the wing."""
        return self._wing.vlm_wing


    def stripe_values (self, opPoint: VLM_OpPoint, var: VLM_Var) -> np.ndarray:
        """Values of a VLM stripe variable at the stripes of self - NaN beyond the (cut) VLM tip."""
        values = np.asarray (opPoint.aero_results[var], dtype=float)
        return np.interp (self.stripes_s, self.vlm_wing.stripes_y, values, left=values[0], right=np.nan)


    def triangles (self, mirrored: bool = False) -> tuple[np.ndarray, np.ndarray]:
        """
        Vertices [m] and outward oriented triangles of the closed half wing
        or - if mirrored - of the closed full wing (left half welded at the root profile).
        """
        if not mirrored:
            return self.vertices, self.faces

        n_vertices = len (self.vertices)

        left_vertices = self.vertices * np.array ([1.0, -1.0, 1.0])
        right_faces   = self.faces[:self.face_groups["root_cap"].start]         # without root cap
        left_faces    = right_faces[:, ::-1] + n_vertices                       # mirrored: reverse winding

        # weld - root profile (station 0) of the left half is the one of the right half
        left_faces    = np.where (left_faces < n_vertices + self.n_p, left_faces - n_vertices, left_faces)

        return (np.vstack ((self.vertices, left_vertices)),
                np.vstack ((right_faces, left_faces)).astype (np.int32))


    def shells (self, fuselage_width: float = 0.0) -> tuple[np.ndarray, np.ndarray]:
        """
        Vertices [m] and outward oriented triangles of the full wing as two disconnected closed shells -
        the right and the mirrored left half, each with its root cap, moved apart by fuselage_width [m].
        """
        n_vertices     = len (self.vertices)
        right_vertices = self.vertices + np.array ([0.0, fuselage_width / 2.0, 0.0])
        left_vertices  = right_vertices * np.array ([1.0, -1.0, 1.0])
        left_faces     = self.faces[:, ::-1] + n_vertices                       # mirrored: reverse winding

        return (np.vstack ((right_vertices, left_vertices)),
                np.vstack ((self.faces, left_faces)).astype (np.int32))


    def le_line (self) -> np.ndarray:
        """Leading edge polyline (n_s, 3)."""
        return np.column_stack ((self.x[:, self.i_le], self.y[:, self.i_le], self.z[:, self.i_le]))


    def te_line (self) -> np.ndarray:
        """Trailing edge polyline (n_s, 3) - midpoint of upper and lower side."""
        return np.column_stack (((self.x[:, 0] + self.x[:, -1]) / 2.0,
                                 (self.y[:, 0] + self.y[:, -1]) / 2.0,
                                 (self.z[:, 0] + self.z[:, -1]) / 2.0))


    def profile_lines (self) -> list[np.ndarray]:
        """Profile loops (n_p, 3) at the real wing sections."""
        return [np.column_stack ((self.x[i], self.y[i], self.z[i])) for i in self.sections_station_index]


    # ----- private --------------------------------------------------


    def _span_stations (self, n_stations_span: int) -> np.ndarray:
        """Span stations [mm] from root to tip - every real wing section is on a station."""

        section_yn = np.array ([section.xn for section in self.sections])

        wy_fn = Mesh_Strategy._wy_distribution_fns[WY_DISTRIBUTION]
        n     = max (n_stations_span, len (self.sections) - 1)
        yn    = np.array ([wy_fn (v) for v in np.linspace (0.0, 1.0, n + 1)])
        yn    = stations_apply_width_min (yn, WIDTH_MIN)
        yn    = stations_align_to_sections (yn, section_yn)

        return np.round (yn * self._wing.planform.span, 6)


    def _xn_grid_for_station (self, i: int) -> np.ndarray:
        """
        Normalized chord positions of one airfoil side at station i - from LE (0.0) to TE (1.0).

        Partial cosine - bunched at the LE, nearly uniform towards the TE (no TE bunching).
        Later flaps: rubber band the grid to the hinge position at station i (see design 9).
        """
        beta = np.linspace (XN_BETA_LE, XN_BETA_TE, self._n_points_side) * np.pi
        xn   = 1.0 - np.cos (beta)
        return (xn - xn[0]) / (xn[-1] - xn[0])


    def _profiles (self, s_mm: np.ndarray, cn: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
        """Normalized profile loops xn, yn (n_s, n_p) at the stations - blended between defining airfoils."""

        airfoils = [Airfoil_Sides.of_section (s) for s in self.sections if s.defines_airfoil]
        if not airfoils:
            raise ValueError ("Wing has no airfoil defining sections")

        xn = np.empty ((self.n_s, self.n_p))
        yn = np.empty ((self.n_s, self.n_p))

        for i in range (self.n_s):
            left, right, blend = self._blend_partners (airfoils, s_mm[i], cn[i])
            xn_side = self._xn_grid_for_station (i)

            xn[i] = Airfoil_Sides.profile_loop (xn_side, xn_side)
            yn[i] = left.yn_loop (xn_side)
            if blend > 0.0:
                yn[i] = (1.0 - blend) * yn[i] + blend * right.yn_loop (xn_side)
        return xn, yn


    @staticmethod
    def _blend_partners (airfoils: list[Airfoil_Sides], s: float, cn: float
                         ) -> tuple[Airfoil_Sides, Airfoil_Sides, float]:
        """
        Defining airfoils left and right of span position s [mm] and the blend factor
        0..1 between them - like WingSections.do_strak_section, but not rounded.
        """
        positions = [airfoil.x for airfoil in airfoils]
        i_left    = max (0, int (np.searchsorted (positions, s + EPSILON, side="right")) - 1)
        left      = airfoils[i_left]

        if i_left == len (airfoils) - 1 or abs (s - left.x) < EPSILON:
            return left, left, 0.0                                  # at a defining section or tip

        right = airfoils[i_left + 1]
        if left.name == right.name:
            blend = 0.0
        elif left.cn == right.cn:                                   # rectangular - blend by position
            blend = (s - left.x) / (right.x - left.x)
        else:
            blend = (cn - left.cn) / (right.cn - left.cn)
        return left, right, float (np.clip (blend, 0.0, 1.0))      # smooth planforms can exceed cn range


    def _coordinates_3d (self) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
        """
        3D node coordinates x, y, z (n_s, n_p) [m] - profiles scaled to chord, twisted around
        the quarter chord point, then tilted by the local dihedral (like VLM_Wing.chord_points_3d).
        """
        le    = self.stations_le_x[:, None]
        chord = self.stations_chord[:, None]
        theta = np.radians (self.stations_twist)[:, None]
        gamma = self.stations_gamma[:, None]

        # profile in the chord plane - dx along chord from quarter chord, h up
        dx = (self.xn - 0.25) * chord
        h  = self.yn * chord

        # twist - positive: leading edge up
        x  = le + 0.25 * chord + dx * np.cos (theta) + h * np.sin (theta)
        hr =                   - dx * np.sin (theta) + h * np.cos (theta)

        # dihedral - tilt the local up direction
        y  = self.stations_y[:, None] - hr * np.sin (gamma)
        z  = self.stations_z[:, None] + hr * np.cos (gamma)
        return x, y, z


    @staticmethod
    def _closed_grid_faces (n_s: int, n_points_side: int) -> tuple[np.ndarray, dict[str, slice]]:
        """
        Outward oriented triangles of a closed structured grid with n_s stations of profile loops.

        Vertex index of station i, loop point j is i * n_p + j. Triangles with a repeated vertex
        (at the LE of the caps) are removed, zero area triangles are kept.

        Returns:
            faces:       (n_faces, 3) vertex indices - groups concatenated in the order below
            face_groups: 'surface', 'te', 'tip_cap', 'root_cap' -> slice into faces.
                         'surface' is stripe-major with 2 * (n_p - 1) triangles per stripe
        """

        if n_s < 2 or n_points_side < 2:
            raise ValueError ("Invalid wing surface mesh dimensions")

        n_p   = 2 * n_points_side - 1
        index = np.arange (n_s * n_p, dtype=np.int32).reshape (n_s, n_p)

        # caps - quads between the upper (k) and lower (n_p-1-k) side of a profile loop
        k     = np.arange (n_points_side - 1)
        upper = (k, k + 1)
        lower = (n_p - 1 - k, n_p - 2 - k)
        tip, root = index[-1], index[0]
        quad      = Wing_3d._quad_triangles

        groups = {
            "surface" : quad (index[:-1, :-1], index[:-1, 1:], index[1:, 1:], index[1:, :-1]),
            "te"      : quad (index[:-1, -1],  index[:-1, 0],  index[1:, 0],  index[1:, -1]),
            "tip_cap" : quad (tip[upper[0]],   tip[upper[1]],  tip[lower[1]], tip[lower[0]]),
            "root_cap": quad (root[upper[0]],  root[lower[0]], root[lower[1]], root[upper[1]]),
        }

        faces, face_groups, start = [], {}, 0
        for name, triangles in groups.items ():
            distinct  = ((triangles[:, 0] != triangles[:, 1]) &
                         (triangles[:, 1] != triangles[:, 2]) &
                         (triangles[:, 2] != triangles[:, 0]))
            triangles = triangles[distinct]
            faces.append (triangles)
            face_groups[name] = slice (start, start + len (triangles))
            start += len (triangles)

        return np.concatenate (faces).astype (np.int32), face_groups


    @staticmethod
    def _quad_triangles (p0, p1, p2, p3) -> np.ndarray:
        """
        Two triangles (p0,p2,p1) and (p0,p3,p2) per quad - arrays of vertex indices.

              p3 o-----o p2         p0 -> p1: along the profile loop (TE upper -> LE -> TE lower)
                 |     |            p0 -> p3: outboard
              p0 o-----o p1         with this orientation the normals point outward
        """
        return np.stack ((np.stack ((p0, p2, p1), axis=-1),
                          np.stack ((p0, p3, p2), axis=-1)), axis=-2).reshape (-1, 3)
