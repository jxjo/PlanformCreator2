# Wing_Solid – Design

Status: **implemented and beta tested** – model, STEP export and UI. The scope is fixed (§1.1), only maintenance from here.
Scope: **high fidelity** solid of a PC2 wing based on Bézier airfoils – smooth, closed, exported as STEP – without external CAD dependencies.

---

---

## 1. Purpose and approach

Builders want a solid CAD body of a PC2 wing, e.g. for milling molds. A community workflow
(rc-network, "GARUDA" thread: PC2 → SolidCraft, AI assisted) showed that it is feasible, and which recipe
works: one continuous loft through the complete airfoil curves, guided by LE/TE curves, flat end caps.
PC2 knows the exact geometry between the sections, so it builds the surfaces itself.

| Option | Verdict |
|---|---|
| SolidCraft CLI/MCP integration | rejected – young, changing API, tool lock-in |
| FreeCAD macro | rejected – FreeCAD only as a STEP writer doesn't justify the indirection |
| OpenCascade (pythonocc/OCP) inside PC2 | rejected – heavy binary dependency, PyInstaller bloat |
| **Native: PC2 builds B-spline surfaces and writes STEP** | **chosen** – numpy only, full control of the geometry |

### 1.1 Scope

**In scope – do one thing really well:** the outer shape of a wing as one smooth, closed body from root to tip, as close as possible
to the design of PC2.

- **Bézier based airfoils are a precondition** (P1), not a limitation to be removed: a Bézier is exact geometry in the STEP file.
  An airfoil given by points has to be approximated first – this is done by the match dialog of AirfoilEditor (§8.4).
- The user sees the effect of a change of airfoils or planform at once, with the deviation from the design.

**Not in scope:**

| Topic | Instead |
|---|---|
| Airfoils given by points (`.dat`) | match with Bézier by the dialog of AirfoilEditor (§8.4) |
| Splitting the surface at corners of the outline or at dihedral kinks | dihedral kinks are an ERROR (P2), rounded corners are reported, no export above 0.5 mm deviation (`STRAK_DEV`) |
| Spars, joiners, servo bays, mold halves, foam or printed wings | CAD or a dedicated building tool like WingMaker, which reads `.pc2` files |
| Rounded tip, hinge line, further views | CAD |

A dedicated building tool needs a CAD kernel and goes much further. PC2 doesn't compete with it – the `.pc2` file is the interface.
PC2 will refer to such a tool as soon as it is published.

---

## 2. Requirements

- **R1** Smooth surface (C2 in span, Bézier-exact in chord) – required for molds.
- **R2** Closed, valid solid (manifold B-rep), readable by common CAD.
- **R3** Finite trailing edge thickness, absolute in mm (typical for molds: **0.5 mm**).
- **R4** Full PC2 planform with a flat tip cap; the TE gap is constant up to the tip (§6.2).
- **R5** Root, tip and section airfoils exact; between the sections PC2's strak, its kinks at the sections rounded (§5.5); deviations reported (§5.3, §5.5); only the TE gap changes the sections.
- **R6** No new runtime dependency (numpy only).
- **R7** Quality is measured and reported (fit deviation, TE gap, volume, ...).
- **R8** Fast 3D preview of the solid before exporting.

---

## 3. Preconditions

| ID | Precondition | Status if violated |
|---|---|---|
| P0 | All airfoil files of the `.pc2` file were found – PC2 silently replaces a missing file by an example airfoil (root, tip) or a strak airfoil (`WingSection.airfoil_file_missing`) | ERROR |
| P1 | All section airfoils (excluding panel helper sections) are **Bézier** based – another airfoil counts if there is a `.bez` airfoil in its directory with the same name or with the suffix `_bezier`, which deviates at most `BEZIER_DEV_MAX` (0.5 mm) | ERROR |
| P2 | **No dihedral kink** (constant dihedral is fine, §7.1) – the solid is one smooth body | ERROR |
| P5 | Section airfoils are G2 at the LE: `|κ_le_upper − κ_le_lower| ≤ LE_CURV_TOL` (2.0) | ERROR |

(P3 was dropped with the constant TE gap, §6.2. P4 – same number of control points – was dropped as well: different
counts are normal and degree elevation is exact.) All airfoils are checked, so the user sees all problems at once.
How a violation is shown: §8.1.2.

**`.bez` beside the original (P1):** if there are both names, the closer one is taken. The deviation of the shape is measured in mm at
the chord of the section, so an outdated `.bez` is detected, e.g. after the original was replaced by a new version. A `.dat` often has
no point at its real LE – a match then shifts and rotates the airfoil slightly (JX-GS2_100_v3: 0.08 mm, 0.02°). This is no deviation
of the shape, so it's removed by a least squares alignment. The quality (§8.1.3) compares with the strak of the Bézier airfoils –
the deviation of a match is not included there, it's shown by the pre-check.

---

## 4. Key principles

1. **Bézier sides are exact geometry.** Scaling, twist and dihedral are affine – transforming the control points transforms the curve exactly. A Bézier is a B-spline without interior knots → written to STEP without approximation. No airfoil fitting.
2. **Intermediate airfoils by control-point blending.** After degree elevation to a common degree per side, control point *i* corresponds across all sections: `P_blend[i] = (1 − b) · P_left[i] + b · P_right[i]`. The result is again a Bézier (smooth, convex hull → no oscillation); the LE invariants `P0 = (0,0)`, `x(P1) = 0` survive.
3. **Tensor product surface:** exact Bézier chordwise, a smooth function of span per control point → only a **1D span fit** is needed.
4. **PC2's linear strak has slope kinks** (thickness, camber) at every section. A C2 surface rounds them (§5.3). `Wing_3d` stays unchanged for the view, STL and VLM.

---

## 5. Surface construction

### 5.1 Pipeline

```
for each section airfoil (Bézier):
    elevate upper/lower side to a common degree                      (exact)

for each span station s (dense, incl. all section positions):
    b(s)       blend factor like Wing_3d._blend_partners (by relative chord)
    P(s)       blended normalized control points (upper, lower)
    P(s)       apply TE gap te_gap / chord(s) / 2 per side – ramp, blended into a shear at the tip (§6)
    P3d(s)     scale by chord, move to LE, twist about c/4, tilt by dihedral

for each control point index i (upper and lower):
    least squares cubic B-spline over the span through P3d_i(s)      (common knot vector)

→ upper skin (degree n_upper × 3), lower skin (degree n_lower × 3)
```

Order: **degree elevation → blend → TE gap → 3D transform**. The wing's section airfoils are never modified (immutable `Airfoil_Solid`, §8.1.4).

### 5.2 Planform, span parameter and stations

- LE/TE come from the **exact planform curves**, not from `le_te_polyline()` + `np.interp` (linear).
  `le_te_at (s, v)` evaluates the planform at its own parameter; the chord comes from the chord Bézier
  (PC2's `le_te_at()` interpolates `cn` linearly – off by up to 0.05 mm at the tip).
- **Span parameter `v`:** for a Bézier chord distribution `v` = the Bézier parameter `t` (`s = span · xn(t)`),
  otherwise `v = s / span`. A PC2 tip usually ends with a **vertical tangent** (chord ~ √(span − s)) – no
  cubic in `s` can follow it (2.6 mm deviation even with 23 knots), in `t` chord, LE and TE are polynomials.
  `ds/dv = 0` at the tip → the skins run **tangentially into the tip cap**: a rounded tip in front view,
  ending in a small flat cap (VJX.glide2: 2.3 mm × 0.5 mm).
  The Bézier may start outboard of a **straight part** at the root (template *Bow*: 31 % of the span). `v` is then linear in `s`
  up to there, with the same `ds/dv` as the Bézier at its start. With `v = s / span` the tip was off by 0.12 mm.
- **Stations:** `N_STATIONS = 121`, cosine clustered in `v` (minimum spacing in `v`, not in mm), all
  section positions included; in the tip zone (outboard of `s_zone`, §6.2) extra stations every
  `TIP_STATION_DV = 0.001` in `v`.
- **Tip fold check:** the fit ignores residuals normal to the station planes (a reparametrization). Near a
  vertical tip outline that folds the skin beyond the tip plane → the fit also refines where the
  control-point columns overshoot the tip plane or step back by more than `TIP_FOLD_TOL`; `TIP_FOLD`
  WARNING if not reached.

### 5.3 Span fit – least squares with adaptive knots

Cubic, clamped B-spline with a **common knot vector** for all control-point columns of both sides (shared edges, §7).

- **End constraints:** first and last span control points = root and tip station → R5, caps exactly at the section planes.
- **Knots:** initial uniform subdivision (`N_KNOTS_INITIAL`); **adaptive refinement** – insert a knot in the
  intervals whose deviation exceeds `SPAN_FIT_TOL` *and* is at least half of the worst refinable interval
  (refining all intervals spreads knots over the whole span).
- **Smoothing length `H_MIN`:** minimum knot spacing – the refinement doesn't chase a strak kink (curvature
  spike); the kink is rounded over ~±`H_MIN`. If `H_MIN` stops the refinement, the remaining deviation is
  part of the quality (`STRAK_DEV`), not an error. Interval width = `max (Δs, span · Δv)`; in the tip zone and at a fold
  the minimum is `H_MIN_TIP` (the tip rule is our own smooth function, no kink to round).
- **Deviation measure:** **normal distance** of the fitted surface to the PC2 strak at each station (the
  Bézier of the control-point residuals, projected onto the strak normal in the station plane). Control-point
  deviation (upper bound) or distance at equal `u` (contains a harmless shift along the surface) overstate it.
- **Strak kink check** (step 2): change of the spanwise surface angle at each interior section, one-sided
  slopes ±`KINK_DS` – INFO above `KINK_ANGLE_INFO`, WARNING above `KINK_ANGLE_WARN`.

| Constant | Value | Meaning |
|---|---|---|
| `SPAN_FIT_TOL` | 0.02 mm | target max. deviation from the PC2 strak |
| `H_MIN` | 25 mm | minimum knot spacing = smoothing length at strak kinks |
| `H_MIN_TIP` | 0.5 | minimum knot spacing (`span · Δv`) in the tip zone and at a fold |
| `TIP_FOLD_TOL` | 1e-4 mm | max. overshoot / step back towards the tip plane |
| `KINK_ANGLE_INFO` / `_WARN` | 0.5° / 2° | strak kink messages |

Typical result: a thickened root (T5, slope change ≈ 0.074) is rounded with ≈ 0.17 mm thickness deviation
(0.087 mm normal distance per side) and no ripples. `H_MIN` 50/75 mm and penalized least squares were worse.

### 5.4 LE continuity

- Both skins share the LE control-point column `P0` exactly.
- **G1:** `P1_upper`, `P0`, `P1_lower` are collinear (vertical LE tangent) – exact for constant twist, measured otherwise (`LE_G1`, WARNING above `LE_G1_ANGLE_WARN` = 0.1°).
- **G2:** required at the **sections** only (P5). Between them `κ_le ∝ x₂ / y₁²` isn't linear in the blend → measured, not enforced (`le_g2_max`, `LE_G2` WARNING above `LE_CURV_REL_WARN` = 10 % relative). Typical 2–6 %, thickened root up to 16 %. Enforcing via `Bezier.cp_y1_from_curvature` stays an option if testers see it.

### 5.5 Smooth strak (default, option `smooth_strak`)

PC2's strak is linear in the relative chord between two sections → the airfoil change has a **kink at every
inner section** (`STRAK_KINK`, VJX 0.63°, T5 2.2°). The span fit rounds it only within `SPAN_FIT_TOL` and
needs extra knots for it. The smooth strak rounds it in the blend itself (idea: WingMaker "rounded"):

- Blend weights `wₖ(s)` of the masters: airfoil = Σ wₖ·cpₖ (all masters share the degree). PC2's weights are
  piecewise "tents" – their slope jumps at a section. At each inner section `xᵢ` a closed-form correction
  (`Kink_Rounding`) is added:
  `w_s(s) = w(s) + ½·(d_in − d_out)·φ(|s − xᵢ|)`, `φ(u) = u·(1 − u/R)³` for u < R, else 0
  with `d_in`, `d_out` the slopes of PC2's weights just inboard / outboard. φ has slope 1 at the section, so
  both sides get the mean slope – no kink. `w_s(xᵢ) = w(xᵢ)` (section airfoil exact), Σ correction = 0
  (Σ wₖ stays 1), at `|s − xᵢ| = R` correction, slope and curvature vanish (C2 hand-off to PC2's strak).
- `R` per side: `SMOOTH_R` 100 mm, at most `SMOOTH_R_FRAC` ½ of the adjacent section interval – neighbouring
  roundings don't overlap, root and tip stay exact. Outside the roundings, and for wings without inner
  sections, it is exactly PC2's strak.
- Without a kink the next airfoil starts to blend in just before the section → weights slightly outside
  0…1 (T5: −0.07…1.07) – inherent to an exact section airfoil, grows with R.
- The deviation from PC2's strak is part of the quality (§8.1.3); `STRAK_KINK` then measures the
  rounded kink.

| Wing | kink | fit deviation | deviation from PC2's strak | R in / out |
|---|---|---|---|---|
| T5 thick root | 2.2° → 0.14° | 0.087 → 0.010 mm | 0.21 mm | 75 / 100 mm |
| VJX.glide2 | 0.63° → 0.05° | 0.025 → 0.010 mm | 0.06 mm | 50 / 100 mm |
Rejected: natural cubic spline weights through the sections – they overshoot with close sections (VJX
cn 1.0 / 0.995 / 0.55 → weights −16…17, the skins cross); smoothing over the whole span – it also changes the
planform-driven part of the weights (wings without inner sections changed, slower); a smoothing spline of the
weights on a grid (∫ R⁶·(w‴)² + (w − w_strak)², KKT) – same result, but grid, windows and a linear solve.

---

## 6. Trailing edge gap and tip

### 6.1 Parameters

| Name | Default | Meaning |
|---|---|---|
| `te_gap` | 0.5 mm | absolute TE thickness, replaces the airfoils' own gaps – the minimum buildable thickness; constant up to the tip |
| `x_blend` | 0.8 | chordwise blend range of the gap ramp (like AE `Geometry.TE_GAP_XBLEND`) |
| `TIP_SHEAR_FROM` | 0.1 | `te_gap / t_abs` where the ramp starts to blend into a linear shear |
| `TIP_SHEAR_TO` | 1.0 | `te_gap / t_abs` from where the gap is a pure linear shear |

### 6.2 Tip rule: constant gap, ramp blended into a linear shear

Towards a PC2 tip the chord goes down to 1–2 mm; the airfoil is only ~0.1–0.2 mm thick there – thinner
than the gap. That zone can't be built to the mold standard (no room for the carbon layers); the builder
decides how to deal with it. So the solid keeps the **full PC2 planform** and the **constant gap**: the last
mm get a wedge-like TE (as Rhino users do by hand), ending in the flat tip cap. A constant absolute gap is
polynomial in 3D → no extra knots.

**Shear at the tip.** The smoothstep ramp bends a side S-shaped over `x_blend`. Where the gap exceeds the
airfoil thickness (VJX tip: 0.5 mm gap, 0.17 mm airfoil) this S dominates and adds inflections – a wave near
the LE. A **linear shear** `y += x · dgap` (weights `w_i = x_i`) has determinant 1 → curvature numerator
`x'y'' − y'x''` unchanged, **all inflections kept**; with `x(P0) = x(P1) = 0` also LE point, tangent and
curvature unchanged; the gap is exact (`x = 1` at the TE).

```
t_abs(s)  = max. airfoil thickness [mm] (after blending, without gap)
r(s)      = te_gap / t_abs(s)
shear(s)  = smoothstep5 ((r − TIP_SHEAR_FROM) / (TIP_SHEAR_TO − TIP_SHEAR_FROM))    clipped 0 … 1
w_i(s)    = (1 − shear) · w_ramp_i + shear · x_i(s)

s_zone    = outermost s with shear = 0               (tip zone: extra stations, H_MIN_TIP)
s_shear   = outermost s with shear < 1               (pure shear outboard)
```

- Inboard the ramp over `x_blend` is kept (mold standard); `t_abs` is smooth in span → no extra knots.
- VJX.glide2: `s_zone` 1429.6, `s_shear` 1479.9 mm (half span 1480).
- Check: `SIDES_CROSS` ERROR if upper and lower cross.
- **Recommended tip chord** (`TIP_CHORD` INFO, OK if fulfilled): the tip airfoil should be at least as thick
  as the gap (`r ≤ TIP_SHEAR_TO`) → `chord_rec = ⌈chord_tip · te_gap / (TIP_SHEAR_TO · t_abs_tip)⌉`. 0.5 mm gap and a
  6–7 % tip airfoil → ~8 mm (tester's choice; a 1–2 mm tip can't be milled anyway). Only a hint – the tip chord
  stays a planform choice, a small tip builds as well.

### 6.3 Applying the gap

Based on AE `Side_Airfoil_Bezier.set_te_gap`, with **fixed weights** per side (computed once from the blended
root control points, `u_start = eval_u_on_x(1 − x_blend)`):
- `y_i += sign(side) · w_i · dgap(s)`, `w_i` = smoothstep-5 ramp over the control-point index (blended into `x_i` at the tip, §6.2)
- last control point `w = 1` → exact gap; first control points `w = 0` → LE untouched
- `dgap = gap_n(s) − current_gap(s)` → the original gaps are replaced; both terms are smooth in span

---

## 7. Topology (B-rep)

5 faces, 9 edges, 6 vertices → Euler: 6 − 9 + 5 = 2.

| Face | Geometry |
|---|---|
| Upper / lower skin | B-spline surface, degree n (chord, Bézier) × 3 (span) |
| TE face | B-spline surface, degree 1 × 3, from the last control-point columns of both skins |
| Root cap, tip cap | planes |

- Clamped knots → boundary curves are the iso-curves at `u, v = 0/1` → watertight by construction, no stitching.
- Every station is planar → the caps are true planes.
- Full wing: second solid by mirroring (orientation determined geometrically); fuselage width offsets the halves.

### 7.1 Dihedral

- **Option `flat` (default):** the half wing is rotated back into the x-y plane – the usual base for a mold.
- **With dihedral (`flat = False`):** the root is the bisector plane to the mirrored half (`y = 0`); the root
  station is stretched normal to the chord by `1 / cos (dihedral)` (`Station_Placement.stretch`). Both halves
  meet flush. Limit: a thick root with a large dihedral can fold across the mirror plane if the first stations
  are too close to the root (s < ≈ 2·h·tan(dihedral)) – not checked, `flat` doesn't have it.
- A dihedral changing along the span is out of scope (§1.1, P2).

---

## 8. Architecture

```
Wing ──► Exporter_STEP (parms) ──► Wing_Solid (geometry) ──► Step_File (format) ──► .step
                                         │
                                         └──► mesh (sampled surfaces) ──► 3D preview
```

### 8.1 `Wing_Solid`

| Module | Contents |
|---|---|
| [wing_solid.py](../planformcreator2/model/wing_solid.py) | model: constants, `Solid_Message`, typed results (`Solid_Sections`, `Tip_Zone`, `Solid_Stations`, `Solid_Fit`, `Solid_Quality`), `Wing_Solid` |
| [wing_solid_geometry.py](../planformcreator2/model/wing_solid_geometry.py) | wing independent geometry: `bspline_basis`, `clamped_knots`, `BSpline_Curve`, `BSpline_Surface`, `Plane`, `Airfoil_Solid`, `Station_Placement`, `Edge`, `Face`, `Brep`, `shell_mesh`, `mesh_volume` |

Format-neutral; **not** cached on `Wing` – the exporter builds and caches it (like `Exporter_STL` its `Wing_3d`).

#### 8.1.1 Pre-check and build

Two stages, each a method returning `True` if it ended without an `ERROR`:

| Stage | Methods | Does |
|---|---|---|
| `pre_check()` | `_check_preconditions` | P0–P5 (§3) |
| | `_prepare_sections` | degree elevation, gap weights, smooth strak, strak kinks, tip zone |
| `build()` | `_build_stations` | blend, TE gap, 3D transform, side crossing |
| | `_fit_span` | least squares, adaptive knots, fold check |
| | `_build_brep` | skins, TE face, caps, B-rep – Euler, shared edges, planar caps |
| | `_assess_quality` | deviation from PC2's strak, LE radius, LE G1 and G2, parting line, volume (§8.1.3) |

- **State:** `is_pre_checked` (has run), `is_pre_check_ok`, `is_built` (solid exists),
  `is_exportable` (built and no ERROR in the quality).
- **Messages:** `pre_check_messages`, `build_messages`, `quality_messages` – `messages` has all.
- `build()` runs the pre-check if it wasn't done. The first `ERROR` stops a stage. `pre_check()` resets the build.
- An exception becomes an `EXCEPTION` ERROR – with AE `DEV_MODE` it is re-raised.
- Typed results are set as a whole; accessing one before its stage raises `RuntimeError`.
- **Key figures:** `kink_max`, `fit.max_dev`, `le_g1_max`, `le_g2_max`, `parting_z`, `volume`.
- Access: `stations`, `fit`, `brep`, `airfoil_at(s)`, `brep_of_half(side, offset_y)`, `mesh(n_u, n_v)`,
  `write_step(path, full_wing, fuselage_width)`.
- Cheap (≈ 0.2–2.5 s per wing) – a parameter change re-runs everything.

An earlier version had a generic step framework (`Step_Result`, six states, hook per step). It was removed: the UI
only needs the two stages.

#### 8.1.2 `Solid_Message`

```
Solid_Message    status (OK | INFO | WARNING | ERROR), code (stable, for tests and log),
                 text (what is it here – short), title (what is the problem), help (what can I do),
                 sections (affected section indices) or span_range (s_from, s_to) [mm] | None
```

The texts go to different places, so nothing is shown twice (§8.4):
- **Diagram – what is it and where:** `text` at the section or span position.
- **Panel – can I go on, if not what can I do:** `title` as header and `help` of the errors, else of the warnings – short, as the
  height of the panel is limited. Equal problems have equal texts and appear only once. `help` of an INFO is a tooltip.

`OK` is positive feedback, e.g. "tip chord 8.0 mm" in green. Key figures (e.g. the LE radius) are no messages.

| Code | Stage | Status | Located by |
|---|---|---|---|
| `P0_AIRFOIL_MISSING` | pre-check | ERROR | sections |
| `P1_NOT_BEZIER` | pre-check | ERROR – no Bézier or `.bez` deviates > `BEZIER_DEV_MAX` (0.5 mm) | sections |
| `P1_BEZIER_DEV` | pre-check | OK, WARNING > `BEZIER_DEV_WARN` (0.1 mm) – deviation of the `.bez` beside the original | sections |
| `P2_DIHEDRAL_KINK` | pre-check | ERROR | span position |
| `P5_LE_CURVATURE` | pre-check | ERROR | sections |
| `STRAK_KINK` | pre-check | INFO > 0.5°, WARNING > 2° | sections |
| `TIP_CHORD` | pre-check | OK, INFO – recommended tip chord (tip thickness ≥ `te_gap`) | tip |
| `SIDES_CROSS` | build | ERROR | span range |
| `TIP_FOLD` | build | WARNING – fold beyond the tip plane > `TIP_FOLD_TOL` | span range |
| `TOPOLOGY` | build | ERROR | – |
| `STRAK_DEV` | quality | OK, WARNING > `STRAK_DEV_WARN` (0.1 mm), ERROR > `STRAK_DEV_MAX` (0.5 mm) – deviation from PC2's strak | span position |
| `LE_G1` | quality | WARNING > `LE_G1_ANGLE_WARN` | span range |
| `LE_G2` | quality | WARNING > `LE_CURV_REL_WARN` | span range |
| `EXCEPTION` | any | ERROR | – |

#### 8.1.3 Quality – what matters for a mold

Assessed along the span after the build (`Solid_Quality`: `s`, `dev_upper`, `dev_lower`, `le_radius`).

| Question of a builder | Figure | Why |
|---|---|---|
| Is it still my wing? | **deviation from PC2's strak** (incl. TE gap), normal to the surface, largest along the chord | the only figure which differs clearly between wings; includes smooth strak, span fit and the outline |
| Which cutter? | LE radius at root and tip | smallest radius in the mold |
| Is the parting line flat? | `parting_z` – height range of LE and TE by twist | 0 without twist; dihedral isn't taken into account |
| Is it smooth? | zebra stripes in the 3D view (§8.4), `STRAK_KINK` (pre-check) | the way builders check it in CAD |

`normal_distance()`: a shift along the curve (reparametrization) is no deviation. 0.1 mm is fine: VJX 0.06 mm, thick root
0.20 mm (smooth strak) / 0.09 mm (linear).

Measured and dropped:
- **Evenness** (gap under a 100 mm ruler, WingMaker) – VJX 0.23 mm with and 0.22 mm without smooth strak: it measures the length
  of a transition, not a kink.
- **`SPAN_C2`** – always fulfilled by construction (cubic fit, simple knots).
- **Undercut** – 0.00 mm without twist, 0.01 mm at 12° twist.
- **Curvature along the span, section cut with comb** – mostly show planform and airfoil, which PC2 and AE show already.

**Challenging wings** – all solids are valid and closed in OpenCascade; what gets worse is the deviation:

| Wing | Deviation |
|---|---|
| curved reference line ("banana"), 1 x / 3 x / 6 x the template *Bow* (T8) | 0.01 / 0.02 / 0.03 mm |
| undercambered airfoils, 12° twist (T9) | 0.07 mm |
| blended wing body with a corner in the outline (T10) | 0.95 mm |
| blended wing body, curved outline, up to 12° twist | 0.8 … 1.0 mm, without smooth strak 0.2 … 0.3 mm |
| 16 % → 6 % airfoil within 50 mm | 3.4 mm |

Curvature, camber and twist are no problem – stations are planes, the curved outline is fitted like any other curve. Abrupt changes are
rounded, as the span fit is C2, and the fit ripples beside them (T10: ± 0.65 mm, fading out within about 100 mm on each side).
`STRAK_DEV` reports it. Above `STRAK_DEV_MAX` (0.5 mm) it isn't a high fidelity solid anymore: it is shown with its deviation, but
can't be exported – splitting the surface at a corner is out of scope (§1.1).

#### 8.1.4 `Airfoil_Solid` – lightweight Bézier airfoil

Used for every airfoil of the solid (masters, elevated, blended, with gap) instead of the AE airfoil model
(editor overhead, ~100–400 stations per build).
- **Normalized 2D** (chord 1, LE at (0,0)) is the primary data – all rules (blend, gap, shear, P5) are defined there.
- **Real coordinates** on demand by the exact affine transform of `Station_Placement` (le_x, chord, twist, gamma, y, z, stretch).
- **Immutable** – every operation returns a new instance.
- Uses AE `Bezier` ([spline.py](../../AirfoilEditor/airfoileditor/base/spline.py)) for evaluation, curvature,
  `elevate_degree`, `eval_u_on_x`; gap weights follow `Side_Airfoil_Bezier.set_te_gap`. Only `from_airfoil`
  touches the AE airfoil model.

```
Airfoil_Solid
    from_airfoil (airfoil)                → master; .bez beside the original is loaded (P1)
    elevated (n_upper, n_lower)           → new instance (exact)
    blend (a, b, t)                       → new instance (class method)
    te_gap_weights (x_blend)              → (w_upper, w_lower)
    shear_weights ()                      → (x_upper, x_lower)
    with_te_gap (gap_n, w_upper, w_lower) → new instance
    le_curvature, te_gap, max_thickness, sides_cross ()

Station_Placement.cpoints_3d (airfoil)    → (upper, lower) control points [mm]
```

### 8.2 `Step_File` – [step_file.py](../planformcreator2/model/step_file.py)

- generic, no wing knowledge; AP214, unit mm only
- entities: `B_SPLINE_SURFACE_WITH_KNOTS`, `B_SPLINE_CURVE_WITH_KNOTS`, `LINE`, `PLANE`, B-rep topology up to `MANIFOLD_SOLID_BREP`, product/context/unit boilerplate
- full wing: two separate solids (`<wing> right`, `<wing> left`) in an assembly `<wing>`; a half wing is a single part
- may move to a shared `base` if AirfoilEditor needs it

### 8.3 `Exporter_STEP` – [wing_exports.py](../planformcreator2/model/wing_exports.py)

- mirrors `Exporter_STL`; `wing.exporter_step` like `wing.exporter_stl`
- parameters in the sub-dict `"step"`: `te_gap`, `x_blend`, `smooth_strak`, `flat`, `full_wing`, `fuselage` (fit and tip constants stay internal); setters as `set_...` methods
- `wing_solid` → cached `Wing_Solid`, recreated when `wing_3d`, `te_gap`, `x_blend`, `smooth_strak` or `flat` changes
- `build_solid()` → builds if needed; `do_it()` → builds if needed, writes `<stem>_wing.step`, returns the `Wing_Solid`

### 8.4 UI

Goal: the "happy flow" is short and easy to understand – open, *Generate*, *Export*. Details only if something is wrong.

**Structure**
- `Diagram_Step` ([pc2_diagrams_3d.py](../planformcreator2/ui/pc2_diagrams_3d.py)) has all logic, panels and diagram items. Its data
  object is the wing, so it could become a main tab of PC2 later.
- `Dialog_Export_STEP` is a thin, resizable wrapper, opened by "STEP..." in the export panel of `Diagram_Wing`. Its *Export*
  button writes the built solid (`Exporter_STEP.do_it`). A dialog, as only some users export STEP.
- The panels belong to the diagram and not to a diagram item (no `section_panel`), as not every panel has an item.

| Panel (switches) | Content | Runs |
|---|---|---|
| **Pre-Check** (planform) | result of `pre_check()`, ~0.3 s; *Create Bezier airfoils* if needed | when shown and after a parameter of the solid changed |
| **Solid Wing** (3D solid) | `te_gap`, `x_blend`, `flat` (only with dihedral), `smooth_strak`, *Generate*, result of `build()`, ~2 s | button *Generate* |
| **Quality** (views on request) | result, max. deviation, LE radius, parting line; checkboxes *Zebra stripes* and *Deviation from design* | with *Generate* |
| **Export** | file name, directory, `full_wing`, `fuselage` | – |

**Behaviour**
- **Made for rare users** – a wing is exported maybe once a year: an introduction on top tells what the export does and needs
  (`INTRO`), its link *More...* shows the scope as popup. Panels open when they are needed: *Solid Wing* after the Pre-Check, *Quality* and *Export* after
  *Generate*.
- **Enter key:** *Generate* until there is a solid, then *Export*. Opened again, the dialog shows a solid still being valid.
- **Result of a stage:** one row with the icon of the worst message and a header – the problem itself ("Not all airfoils are Bezier
  based"), as the icon already tells if it goes on. With several problems their number ("2 problems found", "Passed with 2
  warnings"), without "All checks passed" or "Solid with 5 faces, 15 span knots". Below it what to do (`help`).
- **No panel for messages and nothing twice:** what and where is shown in the planform, what to do in the panel (§8.1.2). The UI
  doesn't know individual codes, so a new check needs no UI change.
- **Create Bezier airfoils** – shown if P1 is violated (`Wing_Solid.airfoils_to_match`). Opens AE's `Match_Bezier_Dialog` for each
  airfoil with its largest chord. A match up to 0.1 mm (at most 0.1 % chord) is saved automatically, else the user decides. Cancel
  ends it, the Pre-Check is repeated. Saved as `<name>_bezier.bez` beside the original, which remains the airfoil of the wing. An
  existing file is never overwritten without asking. Typically 2–15 s per airfoil.
- **Parameter change:** `te_gap`, `x_blend`, `smooth_strak` or `flat` gives a new `Wing_Solid` – the 3D solid disappears, Export is
  disabled and the Pre-Check runs at once, without showing progress. The tip chord hint depends on `te_gap`. `full_wing` and
  `fuselage` only affect the 3D view and writing.
- **Generate** runs synchronously with a wait cursor and a "Generating ..." row. Afterwards the planform is switched off – but not
  after an error, as it shows the location, and not without OpenGL.
- **Export** is enabled if `is_exportable`; warnings are allowed.

**Diagram items**
- **Planform** – `Item_Planform_Check` with `Solid_Messages_Artist`: airfoil names on a background in the common `style` colors
  with the message text ("JX-MT-90: not Bezier"), green if everything is fine ("happy UI"). Messages at a span position or
  range are a line or band with a label below.
- **3D solid** – `Item_Wing_Solid_3d` shows `Wing_Solid.mesh()` (R8), with a *Tip* view from behind. Without OpenGL
  (`Diagram_Item_3D.check_ready()` False) the item is missing, export still works.
  Shows what will be exported: the right half or – with `full_wing` – both halves, moved apart by the fuselage width. Switching keeps
  the viewing angle. TE face, root and tip cap are colored, also with zebra stripes. Title with dimensions and volume of the half or full wing. Quality is always that of a half.
  **Zebra stripes:** reflections of parallel light strips at infinite distance, calculated per pixel in a shader
  (`SHADER_ZEBRA`). The strips are diagonal, so they show changes along the chord and the span. The normals are the exact
  ones of the surface (`BSpline_Surface.normals()`), so there are none of the viewer effects of §9.3. Strips finer than a pixel
  fade into a shaded surface (LE), so a nose too small for strips looks round. A jump of the stripes is an edge, a kink a jump of the curvature, waves are ripples.

- **Deviation** – `Item_Solid_Deviation` with `Solid_Quality_Artist`: deviation of upper and lower side along the span, the range
  being fine in green, sections and messages. A smaller **child item** below the 3D solid, only shown on request by a checkbox in
  *Quality* (pattern of "Delta to reference planform" in Aero Analysis). The request is kept for the next solids; without a
  solid the item is hidden. Needs no OpenGL.

**CAD viewing hint** – in *More...* of the introduction: a rough curvature view in CAD is a matter of the display mesh ("High
quality"), the exported surface is always the same (§9.3).

---

## 9. Validation

### 9.1 Tests

Unit tests in [test_wing_solid.py](../tests/test_wing_solid.py) (`pytest -m "not slow"`):
- `Airfoil_Solid`: exact master, immutability, `cpoints_3d`, degree elevation and blend (LE invariants, b = 0/1)
- TE gap: exact half gap per side, constant up to the tip (also on the fitted TE edges); the shear keeps
  inflections and LE curvature; no extra inflections near the tip (T6, T7); no crossing
- steep tip: LE/TE edges monotone, no fold, knot spacing ≥ `H_MIN_TIP`, tip on the PC2 outline
- span fit: error at the sections, C2 span curves; topology: Euler, shared edges, planar caps
- volume (mesh) vs. OpenCascade; mesh closed and oriented outwards
- `Step_File`: syntax and reference consistency
- pre-check and build: state, precondition messages (code, status, location), an `ERROR` stops the stage

Validation outside the tests: OpenCascade (`cadquery-ocp`, not a dependency) – `BRepCheck_Analyzer` valid,
`VolumeProperties` with eps 1e-7 (the default is off by up to 0.4 cm³ at thin tips).

### 9.2 Test wings

In [tests/test_solid](../tests/test_solid) (T1–T6, T9: half span 1000 mm, root chord 200 mm, no sweep).
Volumes with `te_gap` 0.5 mm (OpenCascade).

| Case | PC2 file | Purpose | Result |
|---|---|---|---|
| T1 | `simple_trapez.pc2` | linear chord, JX-MT-100 only | 3 knots, dev 0.0000 mm, 867.82 cm³ |
| T3 | `simple_strak.pc2` | strak JX-MT-100 → 30, degree elevation (6/7 vs 6/6) | 3 knots, 0.0001 mm, 1354.17 cm³ |
| T4 | `simple_twisted.pc2` | as T3, twist −5°: placement, planar caps, LE G1 | 0.0028 mm, LE kink 0.001°, 1354.17 cm³ |
| T5 | `thick_root.pc2` | 10 % root → JX-MT-100 at 150 mm: strak kink, LE G2 | linear strak: 9 knots, 0.087 mm, `STRAK_KINK` 2.2°, `LE_G2` 16 %, 1423.10 cm³; smooth strak: 0.012 mm, kink 0.09° |
| T6 | `small_tip.pc2` | tip chord 2 mm: tip rule, vertical tip tangent | 316 stations, 3 knots, 0.010 mm, 1289.41 cm³ |
| T7 | `f3f_wing.pc2` | typical wing: half span 1500 mm, root chord 220 mm, sweep, dihedral 2.5°, 1 % tip chord | 436 stations, 7 knots, 0.008 mm, 2.0 s; `flat` 2242.94, dihedral 2242.65 cm³ |
| T8 | `bow.pc2` | 3 x banana of the template *Bow*, constant chord at the root | 13 knots, 0.016 mm, 835.17 cm³ |
| T9 | `cambered.pc2` | undercambered airfoils, 12° twist | 9 knots, 0.071 mm, `LE_G2` 22 %, 2168.24 cm³ |
| T10 | `blended_body.pc2` | 16 % reflexed root airfoil, corner in the outline | 15 knots, 0.95 mm (`STRAK_DEV`), 8403.84 cm³ |
| E1 | `error_airfoils.pc2` | missing airfoil file, airfoil not Bézier, LE curvature upper / lower different | P0, P1, P5 |
| E2 | `error_dihedral.pc2` | dihedral 2° / 5°, kink at 600 mm | P2 |

- **VJX.glide2** in this document is a real wing used during development, not part of the test wings: half span
  1480 mm, dihedral 2.5°, root transition of 100 mm, 1 % tip chord, 6/6 and 7/7 control points. 2633.52 cm³.
- T3/T4 accuracy reference: `simple_strak_airfoils/JX-MT-90 … 40.dat` (PC2's y(x) blend) – control-point
  blend deviates max. 0.053 % chord (0.074 mm).
- Without gap, volume vs. a fine `Wing_3d` mesh: T1 842.62 / 842.46, T3 1321.76 / 1321.71 cm³.

### 9.3 Evaluation in CAD systems – what the viewer shows is not always our surface

Our skins are plain B-splines, but unusual compared with a CAD loft (why: §13.1):

| | our STEP skin (VJX) | typical CAD loft |
|---|---|---|
| degree u × v | 6 × 3 (chordwise = the Bézier airfoil degree, up to 8) | 3 × 3 |
| control points | 7 × 19 | many |
| knots | chordwise none (one Bézier piece), spanwise simple (C2) | at the sections |
| faces | one face per skin over the whole half span | often several |

- **Onshape** converts on import to **bicubic** B-splines (VJX upper skin: 3 × 3, 67 × 49 control points,
  34 × 25 spans) with mostly **double knots**: control points appear in pairs, the converted surface is only C1
  at these knots. Slices are fine, but curvature combs – especially in the dense tip zone – show the
  converted surface, not ours.
- **Rhino** keeps higher degrees; its zebra runs on the render mesh, which starts from the knot spans – with
  no chordwise knot the default mesh may be too coarse (noisy stripes, clean slices). Check: zebra
  "Adjust mesh…" finer, or `ExtractIsocurve` + `CurvatureGraph`.
- **Fusion** – same effect: the curvature map is colored per vertex of the display mesh, so by default it shows
  stepped, "rough" bands, especially at the tip where the curvature changes fast. Checking **"High quality"**
  (Hohe Qualität) in the curvature map analysis gives a smooth map. A native Fusion loft has many knots and
  therefore a finer default mesh, so it doesn't need this.
- **Iso-curve combs** show the parametrization: at a vertical tip tangent the iso-lines turn into the cap
  within the last ~0.05 mm → spikes even on a flat skin.

Rule for testers: check a suspected artefact with a **planar section**, and look at the surface details
(degree, control points, knots) to see whether the CAD system converted the surface. Options if a conversion
becomes a real problem: export our own cubic approximation with simple knots, or insert chordwise knots
(shape unchanged) to help render meshes – not done, the sections and the other viewers are fine.

### 9.4 Comparison with a Fusion loft

A tester built his wing (half span 660 mm, root chord 150 mm, 8 mm tip, 3 airfoils, no dihedral – not part of the test
wings) in Fusion with an AI-written script from the PC2 DXF (strak airfoils blended by chord, TE gap added
afterwards). Both STEP files compared with OpenCascade: 12 planar cuts
from root to tip, distance of the cut curves to the design reference (PC2's linear strak + TE gap from
`Wing_Solid`), upper and lower side along the chord.

| | Fusion loft | PC2 `Wing_Solid` |
|---|---|---|
| file size | 4.6 MB | 20 KB |
| skins | 142 × 159 control points, degree 3 × 8 | 7 × 8 / 8 × 8, degree 6 / 7 × 3 |
| faces | 2 skins, TE face, 2 caps – valid, closed | same |
| TE gap | 0.40 mm | 0.40 mm (for the comparison; default 0.5) |
| volume | 490.56 cm³ | 488.50 cm³ |
| deviation from the design reference | ≤ 0.06 mm (systematic, see below) | ≤ 0.02 mm, mostly < 0.01 mm |
| spanwise smoothness | no ripples (5–9 curvature extrema per iso-curve) | no ripples (1–7) |

- Both build the same strak: camber differences ≤ 0.01 mm, zero at the sections.
- The whole difference is the **TE gap method**: Fusion adds the gap thickness **linearly from the LE**
  (≈ gap · x/c), ours ramps smoothly over the rear `x_blend` 80 % (near zero at the LE, §6.3). So Fusion is
  up to 0.06 mm thicker around 30–50 % chord and slightly thinner at 80–90 % – the same at every station incl.
  the root, and the reason for the +0.4 % volume.
- The 8 mm tip needs no shear in Fusion; ours uses 83 % linear shear at the tip at gap 0.4.

---

## 10. Status

Done: `Wing_Solid` with pre-check and build, `mesh()`, `Step_File`, `Exporter_STEP` with persistence,
tests, beta test of the STEP files (Rhino, Onshape, Fusion), missing airfoil files (P0), smooth strak (§5.5).

Done UI: export dialog with pre-check, build, messages, planform and 3D item incl. tip view (§8.4).

Nothing is planned beyond maintenance (§1.1). An earlier version prepared a split of the span into panels (own stations, fit and
B-rep each) for dihedral kinks and corners – removed with the fixed scope, as it was never used.

Credits: several checks and ideas come from WingMaker – smooth strak (§5.5), fold-back tolerance
(SolidCraft "Bad Gap" at 0.16 µm confirms `TIP_FOLD_TOL`), exact cap planes, evenness, missing airfoil files
(P0), the root fold with dihedral (first station at s ≥ ≈ 2·h·tan(dihedral)).

Open tuning during beta: `SPAN_FIT_TOL`, `H_MIN`, `LE_G1_ANGLE_WARN`, `LE_CURV_REL_WARN`, `TIP_SHEAR_FROM` / `_TO`.

---

## 11. Out of scope

See §1.1.

---

## 12. Decisions and rejected alternatives

Kept so that dropped approaches aren't tried again.

| Topic | Decided | Rejected (why) |
|---|---|---|
| Span fit (§5.3) | least squares on dense stations, adaptive knots, `H_MIN` | interpolation through the sections (overshoot); smoothstep per interval (staircase); `H_MIN` 50/75 mm and penalized least squares (larger deviation, more curvature changes); refining all intervals (useless knots) |
| Span parameter (§5.2) | Bézier parameter of the chord distribution | `v = s / span` (can't follow a vertical tip tangent); tip outline blended to a 60° tip angle (corners at the tip in the zebra) |
| Stations | spacing in `v`, extra tip-zone stations | spacing ≥ 1 mm in `s` (no station in the last 5 mm) |
| Fit deviation | surface normal distance | control-point or equal-`u` distance (overstated) |
| TE gap weights (§6.3) | fixed per side, `x_blend` 0.8 | per-station `set_te_gap` (extra span variation) |
| Tip (§6.2) | full PC2 planform, constant gap, flat cap; ramp blended into a shear, `TIP_SHEAR_FROM` 0.1 | gap tapered to the thickness + P3 (thin, fragile tip); `thicken_tip` (thickness plateau, waves near the LE); shear blend from 0.25 (extra TE inflection on T6); shear over the whole wing |
| LE G2 (§5.4) | required at sections (P5), measured between | adjusting `y₁` at every station (nonlinear in the blend, deviates from PC2's strak) |
| Strak (O5) | PC2's semantics (blend by relative chord); smooth strak (§5.5) as default – kinks rounded by a closed-form weight correction around each inner section | natural cubic spline weights (overshoot with close sections); smoothing over the whole span (changes the planform-driven part); smoothing spline on a grid (KKT – same result, more complex) – note: a Bézier planform makes the root transition parabolic, which doubles the kink |
| Dihedral (§7.1) | `flat` default; root = bisector plane otherwise | split into panels at kinks (out of scope, §1.1) |
| STEP (§8.2) | AP214, mm only, full wing = two solids, `Step_File` in PC2 `model` | – |
| CAD differences (§9.3) | export unchanged (degree n × 3, no chordwise knots) | own cubic export / knot insertion – only if a real problem shows up |

---

## 13. Background

Explanations of the "why" behind the design – for documentation, testers and support questions.

### 13.1 Why the skins have no chordwise knots

Each skin is **one face over the whole half span**, with **no chordwise knots** and only a few spanwise knots
(VJX: 15). The reason: each airfoil side is a **single Bézier curve**, and the surface keeps that curve exactly.

**1. A Bézier curve is a B-spline without interior knots.** An AE Bézier airfoil side – e.g. 7 control points,
degree 6 – is one polynomial piece from LE to TE. As a B-spline its knot vector is just
`[0,0,0,0,0,0,0, 1,1,1,1,1,1,1]`: only end knots. So chordwise the surface is perfectly smooth – no joints, no
changes of curvature behaviour along the chord.

**2. All stations have the same kind of curve.** `prepare_sections` raises all master airfoils to a common degree
(VJX: 6 / 6). Blending, the TE gap and the 3D placement only *move* control points, they never change the
structure. Every station is the same type of Bézier curve with different control points.

**3. The surface is "Bézier chordwise × B-spline spanwise".** For each of the 7 chordwise control-point indices,
that control point at all ~417 stations forms a 3D point row along the span. `fit_span` fits a cubic B-spline
through each row. The result is one tensor-product surface per skin:
- chordwise: degree 6, 7 control points, no interior knots – exactly the Bézier airfoil
- spanwise: degree 3, 19 control points, knots where the fit needs them

**4. Where the spanwise knots come from.** The fit starts with `N_KNOTS_INITIAL` knots and adds more only where
the deviation from the PC2 strak exceeds `SPAN_FIT_TOL` (§5.3). On VJX: at the strak kink near the root
(100 mm) and in the tip zone, where chord and thickness change quickly. The knots show where the strak is
"difficult".

**Compared with a typical CAD loft** (Fusion, Rhino):
- the airfoils come in as `.dat` points and become cubic splines with ~100–200 points – roughly one chordwise
  knot per point
- for the loft all section curves need one common knot vector, so the knots of all airfoils are merged – a
  surface with hundreds of chordwise knots, often split into one face per section pair

**Consequences**
- Our surface is **exact** (the real Bézier airfoil), **compact** (7 × 19 control points) and as smooth as
  possible. Example (§9.4): the Fusion loft has 142 × 159 control points per skin and
  4.6 MB, ours 7 × 8 and 20 KB – for the same shape within 0.06 mm.
- CAD meshers start their display mesh from the knot spans. For a native loft that is already a fine grid;
  for our surface it is a single span chordwise, so the first mesh is coarse. That's why curvature and zebra
  views can look stepped until "High quality" or a finer mesh is chosen (§9.3, CAD viewing hint in §8.4) – the
  surface itself is unchanged.
- Inserting chordwise knots would not change the shape, only give the mesher more starting points – the
  option noted in §9.3, not done so far.
