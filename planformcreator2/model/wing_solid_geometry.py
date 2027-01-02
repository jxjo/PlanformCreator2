#!/usr/bin/env python
# -*- coding: utf-8 -*-
"""

Geometry of the wing solid - B-splines, airfoil, placement, B-rep and mesh (no wing knowledge)

    Coordinates in [mm] - x chordwise (downstream), y spanwise (right tip), z up

    Airfoil_Solid                       - lightweight, immutable Bezier airfoil (normalized)
    Station_Placement                   - position of an airfoil in the wing
    BSpline_Curve                       - B-spline curve (edges)
    BSpline_Surface                     - tensor product B-spline surface
    Plane                               - planar cap
    Brep                                - vertices, edges, faces of one closed solid
    shell_mesh, mesh_volume             - closed triangle mesh of a solid

    Used by Wing_Solid in wing_solid.py - see doc/Wing_Solid_design.md
"""

from __future__                     import annotations

import logging
from functools                      import lru_cache
from pathlib                        import Path
from typing                         import NamedTuple

import numpy as np

from airfoileditor.base.spline              import Bezier
from airfoileditor.model.airfoil            import Airfoil, Airfoil_Bezier
from airfoileditor.model.geometry_bezier    import Geometry_Bezier

from .step_file                     import Step_File

logger = logging.getLogger(__name__)
# logger.setLevel(logging.DEBUG)


N_DIST_SAMPLES = 41                             # chordwise samples of a side for normal_distance

_bez_cache : dict[tuple[str, float], Geometry_Bezier | None] = {}  # (.bez path, mtime) -> Bezier geometry



#-------------------------------------------------------------------------------
# B-spline helpers
#-------------------------------------------------------------------------------


def bspline_basis (knots: np.ndarray, degree: int, t: np.ndarray) -> np.ndarray:
    """
    B-spline basis functions (Cox-de Boor, vectorized).

    Args:
        knots:  full knot vector (clamped)
        degree: polynomial degree
        t:      parameter values within [knots[0], knots[-1]]
    Returns:
        (len(t), n_cpoints) basis matrix
    """
    knots = np.asarray (knots, dtype=float)
    t     = np.atleast_1d (np.asarray (t, dtype=float))

    # degree 0 - half open intervals, the last non-empty interval is closed at the end

    N = ((knots[:-1] <= t[:, None]) & (t[:, None] < knots[1:])).astype (float)
    last = np.nonzero (knots[:-1] < knots[1:])[0][-1]
    N[t >= knots[-1], :] = 0.0
    N[t >= knots[-1], last] = 1.0

    for k in range (1, degree + 1):
        n_k   = len (knots) - k - 1
        left  = knots[k:k + n_k]     - knots[:n_k]
        right = knots[k + 1:k + 1 + n_k] - knots[1:n_k + 1]
        with np.errstate (divide="ignore", invalid="ignore"):
            a = np.where (left  > 0, (t[:, None] - knots[:n_k]) / left, 0.0)
            b = np.where (right > 0, (knots[k + 1:k + 1 + n_k] - t[:, None]) / right, 0.0)
        N = a * N[:, :n_k] + b * N[:, 1:n_k + 1]
    return N


def clamped_knots (interior, degree: int) -> np.ndarray:
    """Full clamped knot vector on [0, 1] with the given interior knots."""
    return np.concatenate ((np.zeros (degree + 1), np.asarray (interior, dtype=float), np.ones (degree + 1)))


@lru_cache (maxsize=None)
def _side_samples (degree: int) -> tuple[np.ndarray, np.ndarray]:
    """Bernstein polynomials of a side and of its derivative at cosine spaced samples - see normal_distance."""
    u = (1.0 - np.cos (np.linspace (0.0, np.pi, N_DIST_SAMPLES))) / 2.0
    return (bspline_basis (clamped_knots ([], degree), degree, u),
            bspline_basis (clamped_knots ([], degree - 1), degree - 1, u))


def normal_distance (ref: np.ndarray, side: np.ndarray) -> np.ndarray:
    """
    Distance of an airfoil side from a reference side at samples along the chord - positive is up.

    Both are control points (n, 2) of a Bezier of equal degree. The difference curve is the Bezier of the
    control point differences. It's projected onto the normal of the reference, as a shift along the
    curve (reparametrization) doesn't change the shape.
    """
    basis, basis_d = _side_samples (len (ref) - 1)
    diff    = basis @ (side - ref)
    tangent = basis_d @ np.diff (ref, axis=0)
    return (diff[:, 1] * tangent[:, 0] - diff[:, 0] * tangent[:, 1]) / np.linalg.norm (tangent, axis=1)


def knots_and_mults (knots: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
    """Distinct knots and their multiplicities (STEP form) of a full knot vector."""
    values, mults = np.unique (np.round (knots, 12), return_counts=True)
    return values, mults



class BSpline_Curve (NamedTuple):
    """B-spline curve in 3D - a Bezier curve has the knots [0]*(p+1) + [1]*(p+1)."""

    degree  : int
    knots   : np.ndarray                        # full knot vector
    cpoints : np.ndarray                        # (n, 3)


    @classmethod
    def bezier (cls, cpoints: np.ndarray) -> BSpline_Curve:
        """Bezier curve as B-spline."""
        degree = len (cpoints) - 1
        return cls (degree, clamped_knots ([], degree), np.asarray (cpoints, dtype=float))


    def eval (self, t) -> np.ndarray:
        """Points (n, 3) at parameters t."""
        return bspline_basis (self.knots, self.degree, t) @ self.cpoints



class BSpline_Surface (NamedTuple):
    """Tensor product B-spline surface - u chordwise (LE -> TE), v spanwise (root -> tip)."""

    degree_u : int
    degree_v : int
    knots_u  : np.ndarray
    knots_v  : np.ndarray
    cpoints  : np.ndarray                       # (n_u, n_v, 3)


    def eval (self, u, v) -> np.ndarray:
        """Grid of points (len(u), len(v), 3)."""
        Bu = bspline_basis (self.knots_u, self.degree_u, u)
        Bv = bspline_basis (self.knots_v, self.degree_v, v)
        return np.einsum ("ai,ijc,bj->abc", Bu, self.cpoints, Bv)


    def normals (self, u, v) -> np.ndarray:
        """Grid of unit surface normals Su x Sv (len(u), len(v), 3) - by the exact derivatives."""
        Bu, Bv   = bspline_basis (self.knots_u, self.degree_u, u), bspline_basis (self.knots_v, self.degree_v, v)
        dBu, dBv = bspline_basis (self.knots_u[1:-1], self.degree_u - 1, u), bspline_basis (self.knots_v[1:-1], self.degree_v - 1, v)

        # control points of the derivatives

        du  = self.degree_u / (self.knots_u[self.degree_u + 1:-1] - self.knots_u[1:-self.degree_u - 1])
        dv  = self.degree_v / (self.knots_v[self.degree_v + 1:-1] - self.knots_v[1:-self.degree_v - 1])
        cpu = np.diff (self.cpoints, axis=0) * du[:, None, None]
        cpv = np.diff (self.cpoints, axis=1) * dv[None, :, None]

        normals = np.cross (np.einsum ("ai,ijc,bj->abc", dBu, cpu, Bv), np.einsum ("ai,ijc,bj->abc", Bu, cpv, dBv))
        length  = np.linalg.norm (normals, axis=2)

        # Su and Sv can be parallel at a tip with a vertical tangent - take the normal of the station before

        for j in np.nonzero ((length < 1e-9 * length.max ()).any (axis=0))[0]:
            i = length[:, j] < 1e-9 * length.max ()
            k = j - 1 if j > 0 else 1
            normals[i, j], length[i, j] = normals[i, k], length[i, k]
        return normals / length[..., None]



class Plane (NamedTuple):
    """Plane of a cap - normal points outwards."""

    origin  : np.ndarray
    normal  : np.ndarray
    ref_dir : np.ndarray



#-------------------------------------------------------------------------------
# Smooth blend weights
#-------------------------------------------------------------------------------


class Kink_Rounding (NamedTuple):
    """
    Rounds the kink of blend weights w(s) at x (PC2's strak at a section):
        w_s(s) = w(s) + c · φ(|s - x|),   φ(u) = u · (1 - u/R)³  for u < R, else 0
    with c = ½ (d_in - d_out) of the slopes of w just inboard / outboard. φ has slope 1 at x, so both
    sides get the mean slope - no kink. R may differ inboard and outboard. w_s(x) = w(x) and Σc = 0 (sums
    of weights stay 1); at |s-x| = R the correction and its 1st and 2nd derivative vanish (C2 hand-off to w).
    """

    x          : float                              # span position of the kink [mm]
    c          : np.ndarray                         # (n_masters) correction coefficients
    radius_in  : float                              # width of the rounding inboard [mm]
    radius_out : float                              # ... and outboard


    @classmethod
    def of_kink (cls, x: float, d_in: np.ndarray, d_out: np.ndarray,
                 radius_in: float, radius_out: float) -> Kink_Rounding:
        """Rounding of a kink at x with weight slopes d_in (inboard) and d_out (outboard)."""
        c = 0.5 * (np.asarray (d_in, dtype=float) - np.asarray (d_out, dtype=float))
        return cls (float (x), c, float (radius_in), float (radius_out))


    def contains (self, s: float) -> bool:
        """True if s is within the rounding."""
        return self.x - self.radius_in < s < self.x + self.radius_out


    def correction (self, s: float) -> np.ndarray:
        """Correction of the weights at s - zero outside the rounding."""
        radius = self.radius_in if s < self.x else self.radius_out
        t      = abs (s - self.x) / radius
        return self.c * (radius * t * (1.0 - t)**3) if t < 1.0 else np.zeros_like (self.c)



#-------------------------------------------------------------------------------
# Airfoil and placement
#-------------------------------------------------------------------------------


class Airfoil_Solid:
    """
    Lightweight, immutable Bezier airfoil in normalized coordinates (chord 1, LE at (0, 0)).

    Upper and lower side are AE Bezier curves from LE to TE. Every operation returns a new instance.
    """


    def __init__ (self, upper_cpoints, lower_cpoints, name: str = ""):
        self._upper_cp = np.array (upper_cpoints, dtype=float)
        self._lower_cp = np.array (lower_cpoints, dtype=float)
        self._upper_cp.setflags (write=False)
        self._lower_cp.setflags (write=False)
        self.name      = name
        self._upper    = None
        self._lower    = None


    def __repr__ (self) -> str:
        return f"<{type (self).__name__} '{self.name}' degrees {self.degrees}>"


    @classmethod
    def is_bezier_based (cls, airfoil: Airfoil) -> bool:
        """True if airfoil has a Bezier geometry or a .bez airfoil beside its file (P1)."""
        return cls._bezier_geometry (airfoil)[0] is not None


    @classmethod
    def bezier_deviation (cls, airfoil: Airfoil) -> float | None:
        """Max deviation (chord = 1) of the .bez airfoil beside airfoil - 0 if airfoil itself is Bezier, None if there is no Bezier."""
        return cls._bezier_geometry (airfoil)[1]


    @staticmethod
    def bezier_path (airfoil: Airfoil) -> Path:
        """Path of the .bez airfoil to create beside airfoil - like AirfoilEditor with the suffix '_bezier'."""
        path = Path (airfoil.pathFileName_abs)
        return path.with_name (path.stem + Airfoil_Bezier.NAME_SUFFIX + Airfoil_Bezier.Extension)


    @classmethod
    def from_airfoil (cls, airfoil: Airfoil) -> Airfoil_Solid:
        """Copy of the control points of a Bezier based airfoil - or of the .bez airfoil beside its file."""
        geo, _ = cls._bezier_geometry (airfoil)
        if geo is None:
            raise ValueError (f"Airfoil '{airfoil.name}' is not Bezier based")
        return cls (geo.upper.curve.cpoints, geo.lower.curve.cpoints, airfoil.name)


    @classmethod
    def _bezier_geometry (cls, airfoil: Airfoil) -> tuple[Geometry_Bezier | None, float | None]:
        """
        Bezier geometry of airfoil and its max deviation from airfoil.

        If airfoil isn't Bezier, a .bez airfoil in the same directory is taken - either with the same name or
        with the suffix '_bezier'. If there are both, the one closer to airfoil.
        """
        if isinstance (airfoil.geo, Geometry_Bezier):
            return airfoil.geo, 0.0
        if not airfoil.pathFileName_abs:
            return None, None

        best = None, None
        for path in (Path (airfoil.pathFileName_abs).with_suffix (Airfoil_Bezier.Extension), cls.bezier_path (airfoil)):
            geo = cls._load_bezier (path) if path.is_file () else None
            if geo is not None:
                deviation = cls._deviation_from_points (geo, np.column_stack ((airfoil.x, airfoil.y)))
                if best[1] is None or deviation < best[1]:
                    best = geo, deviation
        return best


    @staticmethod
    def _load_bezier (path: Path) -> Geometry_Bezier | None:
        """Geometry of a .bez file - cached until the file changes."""
        key = (str (path), path.stat ().st_mtime)
        if key not in _bez_cache:
            airfoil = Airfoil.onFileType (str (path))
            airfoil.load ()
            _bez_cache[key] = airfoil.geo if isinstance (airfoil.geo, Geometry_Bezier) else None
            logger.debug (f"Bezier control points of {path.name} loaded")
        return _bez_cache[key]


    @staticmethod
    def _deviation_from_points (geo: Geometry_Bezier, points: np.ndarray) -> float:
        """
        Max deviation of the shape of geo from points (n, 2) of an airfoil.

        A .dat airfoil often has no point at its real leading edge, so a match shifts and rotates it slightly
        (up to 0.1 mm, 0.05°). This is no deviation of the shape - so points are aligned to geo first (least squares).
        """
        u       = (1.0 - np.cos (np.linspace (0.0, np.pi, 201))) / 2.0
        up, lo  = (np.column_stack (side.curve.eval (u, update_cache=False)) for side in (geo.upper, geo.lower))
        contour = np.vstack ((up[::-1], lo[1:]))
        start   = contour[:-1]
        seg     = np.diff (contour, axis=0)
        normals = np.column_stack ((-seg[:, 1], seg[:, 0])) / np.linalg.norm (seg, axis=1)[:, None]

        for _ in range (3):

            # vector of each point to the closest position on the contour

            to_point = points[:, None] - start
            pos      = np.clip (np.einsum ("ijk,jk->ij", to_point, seg) / np.einsum ("jk,jk->j", seg, seg), 0.0, 1.0)
            vectors  = to_point - pos[..., None] * seg
            dist     = np.linalg.norm (vectors, axis=2)
            i_seg    = dist.argmin (axis=1)
            i_point  = np.arange (len (points))
            deviation = float (dist[i_point, i_seg].max ())

            # shift, rotate and scale the points to reduce the distance along the normals

            n        = normals[i_seg]
            x, y     = points.T
            modes    = np.column_stack ((n[:, 0], n[:, 1], n[:, 1] * x - n[:, 0] * y, n[:, 0] * x + n[:, 1] * y))
            distance = np.einsum ("ij,ij->i", vectors[i_point, i_seg], n)
            dx, dy, rot, scale = np.linalg.lstsq (modes, -distance, rcond=None)[0]
            points   = points + np.column_stack ((dx - rot * y + scale * x, dy + rot * x + scale * y))
        return deviation


    # ----- properties -------------------------------------------------------


    @property
    def upper_cpoints (self) -> np.ndarray:
        """Control points (n, 2) of the upper side - read only."""
        return self._upper_cp


    @property
    def lower_cpoints (self) -> np.ndarray:
        """Control points (n, 2) of the lower side - read only."""
        return self._lower_cp


    @property
    def upper (self) -> Bezier:
        """Upper side as AE Bezier - don't modify."""
        if self._upper is None:
            self._upper = Bezier (self._upper_cp[:, 0].tolist (), self._upper_cp[:, 1].tolist ())
        return self._upper


    @property
    def lower (self) -> Bezier:
        """Lower side as AE Bezier - don't modify."""
        if self._lower is None:
            self._lower = Bezier (self._lower_cp[:, 0].tolist (), self._lower_cp[:, 1].tolist ())
        return self._lower


    @property
    def degrees (self) -> tuple[int, int]:
        """Degree of upper and lower side."""
        return len (self._upper_cp) - 1, len (self._lower_cp) - 1


    @property
    def te_gap (self) -> float:
        """Normalized total TE gap."""
        return float (self._upper_cp[-1, 1] - self._lower_cp[-1, 1])


    @property
    def le_curvature (self) -> tuple[float, float]:
        """Absolute curvature of upper and lower side at the LE (P5)."""
        return abs (float (self.upper.curvature (0.0))), abs (float (self.lower.curvature (0.0)))


    @property
    def le_angle (self) -> float:
        """Kink [°] between the LE tangents of upper and lower side - 0 for G1 at the LE."""
        t_up = self._upper_cp[1] - self._upper_cp[0]
        t_lo = self._lower_cp[1] - self._lower_cp[0]
        cos  = -np.dot (t_up, t_lo) / (np.linalg.norm (t_up) * np.linalg.norm (t_lo))
        return float (np.degrees (np.arccos (np.clip (cos, -1.0, 1.0))))


    @property
    def max_thickness (self) -> float:
        """Normalized maximum thickness - sides evaluated on a common x grid."""
        return float (np.max (self._thickness ()))


    def sides_cross (self) -> bool:
        """True if upper and lower side cross between LE and TE."""
        return bool (np.min (self._thickness ()[1:-1]) < 0.0)


    def z_at (self, x: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
        """Normalized z of upper and lower side at normalized x positions."""
        u  = (1.0 - np.cos (np.linspace (0.0, np.pi, 201))) / 2.0
        xu, yu = self.upper.eval (u, update_cache=False)
        xl, yl = self.lower.eval (u, update_cache=False)
        return np.interp (x, xu, yu), np.interp (x, xl, yl)


    # ----- operations -------------------------------------------------------


    def elevated (self, degree_upper: int, degree_lower: int) -> Airfoil_Solid:
        """Exact degree elevation of both sides to the given degrees."""
        sides = []
        for cpoints, degree in ((self._upper_cp, degree_upper), (self._lower_cp, degree_lower)):
            if degree < len (cpoints) - 1:
                raise ValueError (f"Cannot lower degree of '{self.name}'")
            bezier = Bezier (cpoints[:, 0].tolist (), cpoints[:, 1].tolist ())
            while bezier.degree < degree:
                bezier.elevate_degree ()
            sides.append (np.array (bezier.cpoints, dtype=float))
        return Airfoil_Solid (sides[0], sides[1], self.name)


    @classmethod
    def blend (cls, a: Airfoil_Solid, b: Airfoil_Solid, t: float) -> Airfoil_Solid:
        """Linear blend of the control points - t = 0: a, t = 1: b. Degrees must be equal."""
        if a.degrees != b.degrees:
            raise ValueError (f"Cannot blend '{a.name}' {a.degrees} and '{b.name}' {b.degrees}")
        if t <= 0.0:
            return a
        if t >= 1.0:
            return b
        return cls ((1.0 - t) * a._upper_cp + t * b._upper_cp,
                    (1.0 - t) * a._lower_cp + t * b._lower_cp,
                    f"{a.name}_{b.name}_{t:.3f}")


    @classmethod
    def weighted (cls, airfoils: list[Airfoil_Solid], weights: np.ndarray, name: str) -> Airfoil_Solid:
        """Weighted sum of the control points - weights sum to 1. Degrees must be equal."""
        if len ({a.degrees for a in airfoils}) > 1:
            raise ValueError (f"Cannot blend airfoils of different degrees: {[a.name for a in airfoils]}")
        upper = sum (w * a._upper_cp for w, a in zip (weights, airfoils))
        lower = sum (w * a._lower_cp for w, a in zip (weights, airfoils))
        return cls (np.asarray (upper), np.asarray (lower), name)


    def te_gap_weights (self, x_blend: float) -> tuple[np.ndarray, np.ndarray]:
        """
        Weights of the control points to apply a TE gap - like AE Side_Airfoil_Bezier.set_te_gap:
        smoothstep-5 over the normalized control point index, starting at u(x = 1 - x_blend).
        """
        return self._side_weights (self.upper, x_blend), self._side_weights (self.lower, x_blend)


    def shear_weights (self) -> tuple[np.ndarray, np.ndarray]:
        """
        Weights of the control points to apply a TE gap as linear shear y += x * dy (x of the control points).
        A shear keeps all inflection points - with x = 0 of the first two control points (vertical LE tangent)
        also the LE point, tangent and curvature.
        """
        return self._upper_cp[:, 0] / self._upper_cp[-1, 0], self._lower_cp[:, 0] / self._lower_cp[-1, 0]


    def with_te_gap (self, gap_n: float, w_upper: np.ndarray, w_lower: np.ndarray) -> Airfoil_Solid:
        """
        New airfoil with the TE at +gap_n (upper) and -gap_n (lower) - gap_n is the normalized half gap.
        The original gap is replaced.
        """
        upper = self._upper_cp.copy ()
        lower = self._lower_cp.copy ()
        upper[:, 1] += w_upper * ( gap_n - upper[-1, 1])
        lower[:, 1] += w_lower * (-gap_n - lower[-1, 1])
        return Airfoil_Solid (upper, lower, self.name)


    # ----- private ----------------------------------------------------------


    @staticmethod
    def _side_weights (side: Bezier, x_blend: float) -> np.ndarray:
        """Smoothstep-5 weights of one side."""
        ncp = side.ncp
        u   = np.arange (ncp) / (ncp - 1)
        if x_blend <= 0.0:
            w = np.zeros (ncp)
            w[-1] = 1.0
            return w
        u_start = side.eval_u_on_x (1.0 - x_blend, fast=False)
        ub = np.clip ((u - u_start) / (1.0 - u_start), 0.0, 1.0)
        return ub**3 * (ub * (ub * 6.0 - 15.0) + 10.0)


    def _thickness (self, n: int = 201) -> np.ndarray:
        """Thickness upper - lower on a cosine x grid."""
        u  = (1.0 - np.cos (np.linspace (0.0, np.pi, n))) / 2.0
        xu, yu = self.upper.eval (u, update_cache=False)
        xl, yl = self.lower.eval (u, update_cache=False)
        return np.asarray (yu) - np.interp (xu, xl, yl)



class Station_Placement (NamedTuple):
    """
    Position of a normalized airfoil in the wing at span position s [mm] -
    scaled to chord, twisted about the quarter chord, tilted by the dihedral (like Wing_3d).
    """

    s     : float                               # span position in master planform [mm]
    le_x  : float                               # x of the LE [mm]
    chord : float                               # [mm]
    twist : float                               # [deg] - positive: LE up
    gamma : float                               # local dihedral [rad]
    y     : float                               # physical y of the chord line [mm]
    z     : float                               # physical z of the chord line [mm]
    stretch : float = 1.0                       # 1 / cos (gamma - dihedral) - station plane cuts the wing obliquely (root)


    def to_3d (self, points_2d: np.ndarray) -> np.ndarray:
        """Normalized 2D points (n, 2) to 3D points (n, 3) [mm] - exact affine map."""
        p     = np.asarray (points_2d, dtype=float)
        theta = np.radians (self.twist)
        dx    = (p[:, 0] - 0.25) * self.chord
        h     = p[:, 1] * self.chord

        x  = self.le_x + 0.25 * self.chord + dx * np.cos (theta) + h * np.sin (theta)
        hr = (                             - dx * np.sin (theta) + h * np.cos (theta)) * self.stretch
        y  = self.y - hr * np.sin (self.gamma)
        z  = self.z + hr * np.cos (self.gamma)
        return np.column_stack ((x, y, z))


    def to_normalized (self, points_3d: np.ndarray) -> np.ndarray:
        """Inverse of to_3d - 3D points (n, 3) to normalized 2D points (n, 2)."""
        p     = np.asarray (points_3d, dtype=float)
        theta = np.radians (self.twist)
        hr    = (-(p[:, 1] - self.y) * np.sin (self.gamma) + (p[:, 2] - self.z) * np.cos (self.gamma)) / self.stretch
        a     = p[:, 0] - self.le_x - 0.25 * self.chord              # dx cos + h sin
        dx    = a * np.cos (theta) - hr * np.sin (theta)
        h     = a * np.sin (theta) + hr * np.cos (theta)
        return np.column_stack ((dx / self.chord + 0.25, h / self.chord))


    def cpoints_3d (self, airfoil: Airfoil_Solid) -> tuple[np.ndarray, np.ndarray]:
        """Control points of upper and lower side in real coordinates [mm]."""
        return self.to_3d (airfoil.upper_cpoints), self.to_3d (airfoil.lower_cpoints)



#-------------------------------------------------------------------------------
# B-rep
#-------------------------------------------------------------------------------


class Edge (NamedTuple):
    """Edge from vertex start to vertex end along curve (curve runs start -> end)."""
    start : str
    end   : str
    curve : BSpline_Curve



class Face (NamedTuple):
    """Face with one outer loop - orientation True: edge used start -> end."""
    name       : str
    surface    : BSpline_Surface | Plane
    loop       : list[tuple[str, bool]]
    same_sense : bool



class Brep:
    """
    Vertices, edges and faces of one closed solid - 6 vertices, 9 edges, 5 faces.

    Built from the control points of upper and lower skin. The orientation is determined
    geometrically, so a mirrored wing gives a valid solid as well.
    """


    def __init__ (self, upper: BSpline_Surface, lower: BSpline_Surface):
        self.upper = upper
        self.lower = lower
        knots_v    = upper.knots_v
        up, lo     = upper.cpoints, lower.cpoints

        self.te = BSpline_Surface (1, upper.degree_v, clamped_knots ([], 1), knots_v,
                                   np.stack ((up[-1], lo[-1])))

        # vertices

        self.vertices = {"root_le"      : up[0, 0],   "tip_le"      : up[0, -1],
                         "root_te_upper": up[-1, 0],  "tip_te_upper": up[-1, -1],
                         "root_te_lower": lo[-1, 0],  "tip_te_lower": lo[-1, -1]}

        # edges - span curves root -> tip, section curves LE -> TE, TE lines upper -> lower

        span = lambda cp: BSpline_Curve (upper.degree_v, knots_v, cp)
        self.edges = {
            "le"        : Edge ("root_le",       "tip_le",        span (up[0])),
            "te_upper"  : Edge ("root_te_upper", "tip_te_upper",  span (up[-1])),
            "te_lower"  : Edge ("root_te_lower", "tip_te_lower",  span (lo[-1])),
            "root_upper": Edge ("root_le",       "root_te_upper", BSpline_Curve.bezier (up[:, 0])),
            "root_lower": Edge ("root_le",       "root_te_lower", BSpline_Curve.bezier (lo[:, 0])),
            "root_te"   : Edge ("root_te_upper", "root_te_lower", BSpline_Curve.bezier (np.stack ((up[-1, 0], lo[-1, 0])))),
            "tip_upper" : Edge ("tip_le",        "tip_te_upper",  BSpline_Curve.bezier (up[:, -1])),
            "tip_lower" : Edge ("tip_le",        "tip_te_lower",  BSpline_Curve.bezier (lo[:, -1])),
            "tip_te"    : Edge ("tip_te_upper",  "tip_te_lower",  BSpline_Curve.bezier (np.stack ((up[-1, -1], lo[-1, -1])))),
        }

        # faces - loop counterclockwise in (u, v): v=0, u=1, v=1 reversed, u=0 reversed

        mid_upper = upper.eval ([0.5], [0.5])[0, 0]
        mid_lower = lower.eval ([0.5], [0.5])[0, 0]
        mid_le    = upper.eval ([0.0], [0.5])[0, 0]
        mid_te    = self.te.eval ([0.5], [0.5])[0, 0]
        root_mid  = (up[:, 0].mean (axis=0) + lo[:, 0].mean (axis=0)) / 2.0
        tip_mid   = (up[:, -1].mean (axis=0) + lo[:, -1].mean (axis=0)) / 2.0

        self.faces = [
            self._surface_face ("upper", upper, mid_upper - mid_lower,
                                [("root_upper", True), ("te_upper", True), ("tip_upper", False), ("le", False)]),
            self._surface_face ("lower", lower, mid_lower - mid_upper,
                                [("root_lower", True), ("te_lower", True), ("tip_lower", False), ("le", False)]),
            self._surface_face ("te",    self.te, mid_te - mid_le,
                                [("root_te", True), ("te_lower", True), ("tip_te", False), ("te_upper", False)]),
            self._cap_face ("root", [("root_upper", True), ("root_te", True), ("root_lower", False)], root_mid - tip_mid),
            self._cap_face ("tip",  [("tip_upper", True), ("tip_te", True), ("tip_lower", False)],  tip_mid - root_mid),
        ]


    # ----- checks -----------------------------------------------------------


    def check (self) -> list[str]:
        """Topology and geometry checks - list of problems, empty if ok."""
        problems = []

        # Euler and edge usage - every edge once in each direction

        n_v, n_e, n_f = len (self.vertices), len (self.edges), len (self.faces)
        if n_v - n_e + n_f != 2:
            problems.append (f"Euler V-E+F = {n_v - n_e + n_f}")
        uses = {}
        for face in self.faces:
            for name, forward in face.loop:
                uses.setdefault (name, []).append (forward)
        for name in self.edges:
            if sorted (uses.get (name, [])) != [False, True]:
                problems.append (f"Edge '{name}' used {uses.get (name)}")

        # edge curves start and end at their vertices, loops are closed

        for name, edge in self.edges.items ():
            if not np.allclose (edge.curve.cpoints[0],  self.vertices[edge.start], atol=1e-9) or \
               not np.allclose (edge.curve.cpoints[-1], self.vertices[edge.end],   atol=1e-9):
                problems.append (f"Edge '{name}' doesn't match its vertices")
        for face in self.faces:
            ends = [(self.edges[n].start, self.edges[n].end) if f else (self.edges[n].end, self.edges[n].start)
                    for n, f in face.loop]
            if any (ends[i][1] != ends[(i + 1) % len (ends)][0] for i in range (len (ends))):
                problems.append (f"Loop of face '{face.name}' not closed")

        # caps planar

        for face in self.faces:
            if isinstance (face.surface, Plane):
                pts = np.concatenate ([self.edges[n].curve.cpoints for n, _ in face.loop])
                dist = np.abs ((pts - face.surface.origin) @ face.surface.normal)
                if dist.max () > 1e-6:
                    problems.append (f"Cap '{face.name}' not planar - {dist.max ():.2g} mm")
        return problems


    def write_to (self, step: Step_File, name: str) -> int:
        """Add the solid to a STEP file - returns the solid id."""
        vertex_ids = {n: step.vertex (p) for n, p in self.vertices.items ()}

        edge_ids = {}
        for n, edge in self.edges.items ():
            knots, mults = knots_and_mults (edge.curve.knots)
            curve = step.bspline_curve (edge.curve.degree, edge.curve.cpoints, knots, mults)
            edge_ids[n] = step.edge (vertex_ids[edge.start], vertex_ids[edge.end], curve)

        face_ids = []
        for face in self.faces:
            s = face.surface
            if isinstance (s, Plane):
                surface = step.plane (s.origin, s.normal, s.ref_dir)
            else:
                ku, mu = knots_and_mults (s.knots_u)
                kv, mv = knots_and_mults (s.knots_v)
                surface = step.bspline_surface (s.degree_u, s.degree_v, s.cpoints, ku, mu, kv, mv)
            face_ids.append (step.face ([(edge_ids[n], f) for n, f in face.loop], surface, face.same_sense))
        return step.solid (name, face_ids)


    # ----- private ----------------------------------------------------------


    @staticmethod
    def _flipped (loop: list[tuple[str, bool]]) -> list[tuple[str, bool]]:
        """Loop in the opposite direction."""
        return [(n, not f) for n, f in reversed (loop)]


    def _surface_face (self, name: str, surface: BSpline_Surface, outward: np.ndarray,
                       loop_uv: list[tuple[str, bool]]) -> Face:
        """Face of a surface - same_sense and loop direction from the outward direction."""
        same_sense = bool (np.dot (surface.normals ([0.5], [0.5])[0, 0], outward) > 0.0)
        loop = loop_uv if same_sense else self._flipped (loop_uv)
        return Face (name, surface, loop, same_sense)


    def _cap_face (self, name: str, loop: list[tuple[str, bool]], outward: np.ndarray) -> Face:
        """Planar cap - plane normal outwards, loop counterclockwise around it."""
        pts = []
        for n, forward in loop:
            p = self.edges[n].curve.eval (np.linspace (0.0, 1.0, 50))
            pts.append (p if forward else p[::-1])
        pts = np.concatenate (pts)

        # Newell normal of the loop polygon

        nxt    = np.roll (pts, -1, axis=0)
        normal = np.array ([np.sum ((pts[:, 1] - nxt[:, 1]) * (pts[:, 2] + nxt[:, 2])),
                            np.sum ((pts[:, 2] - nxt[:, 2]) * (pts[:, 0] + nxt[:, 0])),
                            np.sum ((pts[:, 0] - nxt[:, 0]) * (pts[:, 1] + nxt[:, 1]))])
        normal /= np.linalg.norm (normal)
        if np.dot (normal, outward) < 0.0:
            normal = -normal
            loop   = self._flipped (loop)

        origin  = self.edges[loop[0][0]].curve.cpoints[0]
        ref_dir = self.vertices[f"{name}_te_upper"] - self.vertices[f"{name}_le"]
        return Face (name, Plane (origin, normal, ref_dir), loop, True)



#-------------------------------------------------------------------------------
# Mesh helpers
#-------------------------------------------------------------------------------


def shell_mesh (upper: np.ndarray, lower: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
    """
    Closed triangle mesh of a solid from sampled skins.

    Args:
        upper: (n_u, n_v, 3) points of the upper skin - LE -> TE, root -> tip
        lower: (n_u, n_v, 3) points of the lower skin - its LE row is the one of the upper skin
    Returns:
        vertices (n, 3) and triangles (m, 3) - skins, TE face and both caps, oriented outwards.
        Triangle order (the 3D preview relies on it): upper skin 2 (n_u-1)(n_v-1), lower skin
        2 (n_u-1)(n_v-1), TE face 2 (n_v-1), root cap 2 n_u - 3, tip cap 2 n_u - 3
    """
    n_u, n_v = upper.shape[:2]
    idx_up   = np.arange (n_u * n_v).reshape (n_u, n_v)
    idx_lo   = np.vstack ((idx_up[:1], n_u * n_v + np.arange ((n_u - 1) * n_v).reshape (n_u - 1, n_v)))
    vertices = np.concatenate ((upper.reshape (-1, 3), lower[1:].reshape (-1, 3)))


    def grid (g: np.ndarray) -> np.ndarray:                             # 2 triangles per grid cell
        a, b, c, d = g[:-1, :-1], g[1:, :-1], g[1:, 1:], g[:-1, 1:]
        return np.concatenate ((np.stack ((a, b, c), -1).reshape (-1, 3),
                                np.stack ((a, c, d), -1).reshape (-1, 3)))

    tris = [grid (idx_up), grid (idx_lo)[:, ::-1], grid (np.stack ((idx_up[-1], idx_lo[-1])))]

    # caps - triangle strip between upper and lower side (LE point is shared)

    for j, flip in ((0, True), (n_v - 1, False)):
        up, lo = idx_up[:, j], idx_lo[:, j]
        cap = np.concatenate ((np.stack ((up[:-1], up[1:], lo[1:]), -1),
                               np.stack ((up[1:-1], lo[2:], lo[1:-1]), -1)))
        tris.append (cap[:, ::-1] if flip else cap)

    faces = np.concatenate (tris)
    if mesh_volume (vertices, faces) < 0.0:                             # mirrored geometry
        faces = faces[:, ::-1]
    return vertices, faces


def mesh_volume (vertices: np.ndarray, faces: np.ndarray) -> float:
    """Signed volume of a closed triangle mesh - positive if oriented outwards."""
    a, b, c = vertices[faces[:, 0]], vertices[faces[:, 1]], vertices[faces[:, 2]]
    return float (np.einsum ("ij,ij->", a, np.cross (b, c)) / 6.0)
