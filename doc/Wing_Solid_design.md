# Wing_Solid – Design

Status: **model and STEP export implemented and beta tested** – next: UI (§8.4)  
Scope: smooth, closed 3D solid of a PC2 wing for mold making, exported as STEP – without external CAD dependencies.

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

---

## 2. Requirements

- **R1** Smooth surface (C2 in span, Bézier-exact in chord) – required for molds.
- **R2** Closed, valid solid (manifold B-rep), readable by common CAD.
- **R3** Finite trailing edge thickness, absolute in mm (typical for molds: **0.5 mm**).
- **R4** Full PC2 planform with a flat tip cap; the TE gap is constant up to the tip (§6.2).
- **R5** Root and tip airfoils exact; interior sections within a reported tolerance (§5.3); only the TE gap changes them.
- **R6** No new runtime dependency (numpy only).
- **R7** Quality is measured and reported (fit deviation, TE gap, volume, ...).
- **R8** Fast 3D preview of the solid before exporting.

---

## 3. Preconditions

| ID | Precondition | Status if violated |
|---|---|---|
| P1 | All section airfoils (excluding panel helper sections) are **Bézier** based – a `.dat` airfoil counts if a `.bez` airfoil with the same name is in its directory | ERROR |
| P2 | **No dihedral kink** (constant dihedral is fine, §7.1) | ERROR |
| P4 | Same number of control points per side for all sections (degree elevation handles mixed counts) | WARNING |
| P5 | Section airfoils are G2 at the LE: `|κ_le_upper − κ_le_lower| ≤ LE_CURV_TOL` (2.0) | ERROR |

(P3 was dropped with the constant TE gap, §6.2.) Each message names the precondition, the affected
section(s) or span range, the measured value and the limit, and what the user can do, e.g.:

> **P5** Section 3 (y = 420 mm), airfoil `JX-GT-12`: LE curvature upper 112.4 / lower 108.9 differ
> by 3.5 (limit 2.0). → Match the airfoil to G2 at the LE in AirfoilEditor.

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
  reported (`FIT_TOL`), not an error. Interval width = `max (Δs, span · Δv)`; in the tip zone and at a fold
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
- **G2:** required at the **sections** only (P5). Between them `κ_le ∝ x₂ / y₁²` isn't linear in the blend → measured, not enforced (`LE_G2` INFO, WARNING above `LE_CURV_REL_WARN` = 10 % relative). Typical 2–6 %, thickened root up to 16 %. Enforcing via `Bezier.cp_y1_from_curvature` stays an option if testers see it.

---

## 6. Trailing edge gap and tip

### 6.1 Parameters

| Name | Default | Meaning |
|---|---|---|
| `te_gap` | 0.5 mm | absolute TE thickness, replaces the airfoils' own gaps – the minimum buildable thickness; constant up to the tip |
| `x_blend` | 0.8 | chordwise blend range of the gap ramp (like AE `Geometry.TE_GAP_XBLEND`) |
| `TE_GAP_MAX_RATIO` | 0.25 | `t_min = te_gap / TE_GAP_MAX_RATIO` (2 mm) – thinner airfoils are noticeably opened by the gap |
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

s_thin    = outermost s with t_abs ≥ t_min           (TIP_THIN INFO)
s_zone    = outermost s with shear = 0               (tip zone: extra stations, H_MIN_TIP)
s_shear   = outermost s with shear < 1               (pure shear outboard)
```

- Inboard the ramp over `x_blend` is kept (mold standard); `t_abs` is smooth in span → no extra knots.
- VJX.glide2: `s_zone` 1429.6, `s_thin` 1474.8, `s_shear` 1479.9 mm (half span 1480).
- Checks: `TIP_THIN` INFO (`s_thin`, gap, `s_shear`, PC2 tip thickness); `SIDES_CROSS` ERROR if upper and lower cross.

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

### 7.1 Dihedral and panels

- **Option `flat` (default):** the half wing is rotated back into the x-y plane – the usual base for a mold.
- **With dihedral (`flat = False`):** the root is the bisector plane to the mirrored half (`y = 0`); the root
  station is stretched normal to the chord by `1 / cos (dihedral)` (`Station_Placement.stretch`). Both halves
  meet flush.
- **Prepared for dihedral kinks:** the span is split into **panels**; steps 3–5 work per panel (own stations,
  fit with end constraints, skins). Today exactly one panel – code rule: always loop over `panels`. At a kink
  both panels end in the bisector plane. Topology (one solid with shared kink edges, or one solid per panel)
  is decided when implemented.

### 7.2 Hinge line (later)

Optional hinge-line curve from the PC2 flaps as a separate curve in the STEP file, not part of the solid.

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
| [wing_solid.py](../planformcreator2/model/wing_solid.py) | model: constants, `Solid_Message`, `Step_Result`, `STEP_NAMES`, typed step results (`Solid_Sections`, `Tip_Zone`, `Panel_Stations`, `Panel_Fit`), `Solid_Panel`, `Wing_Solid` |
| [wing_solid_geometry.py](../planformcreator2/model/wing_solid_geometry.py) | wing independent geometry: `bspline_basis`, `clamped_knots`, `BSpline_Curve`, `BSpline_Surface`, `Plane`, `Airfoil_Solid`, `Station_Placement`, `Edge`, `Face`, `Brep`, `shell_mesh`, `mesh_volume` |

Format-neutral; **not** cached on `Wing` – the exporter builds and caches it (like `Exporter_STL` its `Wing_3d`).

#### 8.1.1 Build steps

| # | Step | Method | Does | Assessment |
|---|---|---|---|---|
| 1 | Check preconditions | `check_preconditions()` | P1–P5 (§3) | per precondition |
| 2 | Prepare section airfoils | `prepare_sections()` | degree elevation, gap weights, strak kinks, tip zone | degrees, kink angles, `s_thin` / `s_zone` / `s_shear`, tip thickness |
| 3 | Build span stations | `build_stations()` | blend, TE gap, 3D transform | side crossing |
| 4 | Fit span surfaces | `fit_span()` | least squares, adaptive knots, fold check | max. deviation and position, knots |
| 5 | Build solid | `build_solid()` | skins, TE face, caps, B-rep | Euler, shared edges, planar caps |
| 6 | Assess quality | `assess_quality()` | final checks | LE G1, LE G2, volume |

- `build(on_step=None)` runs the steps and calls `on_step(step_result)` after each (UI update). An `ERROR`
  or the hook returning `False` stops the build; the following steps become `SKIPPED` (still reported).
- Each step can run alone (tests): it raises `RuntimeError` if its predecessor isn't done and resets the
  following steps. A step body runs in `with self._run_step(name) as step:` and reports via
  `step.add_message()` / `step.add_values()`; the context manager does the bookkeeping.
- An exception inside a step becomes an `EXCEPTION` ERROR – with AE `DEV_MODE` it is re-raised.
- Typed results are set as a whole by their step; accessing one before its step raises `RuntimeError`.
- Access: `steps`, `messages`, `is_ok`, `is_built`, `panels[i]` (`stations`, `fit`, `brep`), `airfoil_at(s)`,
  `breps(side, offset_y)`, `mesh(n_u, n_v)`, `volume`, `fit_max_dev`, `write_step(path, full_wing, fuselage_width)`.
- Steps are cheap (≈ 0.2–2.5 s per wing) – a parameter change re-runs everything.

#### 8.1.2 `Step_Result` and `Solid_Message`

```
Step_Result      name, status (PENDING | RUNNING | OK | WARNING | ERROR | SKIPPED),
                 messages, values (key figures, e.g. {"max_dev": 0.031, "knots": 14}), time [s]
                 status = worst message status (INFO counts as OK)

Solid_Message    status (OK | INFO | WARNING | ERROR), code (stable, for tests and UI icons), text,
                 sections (affected section indices), span_range (s_from, s_to) [mm] | None
```

`sections` and `span_range` make every message **locatable** in a planform diagram (§8.4).

| Code | Step | Status | Located by |
|---|---|---|---|
| `P1_NOT_BEZIER` | 1 | ERROR | sections |
| `P2_DIHEDRAL_KINK` | 1 | ERROR | sections |
| `P4_NCP_DIFFERENT` | 1 | WARNING | sections |
| `P5_LE_CURVATURE` | 1 | ERROR | sections |
| `STRAK_KINK` | 2 | INFO > 0.5°, WARNING > 2° | section, span position |
| `TIP_THIN` | 2 | INFO | span range |
| `SIDES_CROSS` | 3 | ERROR | span range |
| `FIT_TOL` | 4 | WARNING – `SPAN_FIT_TOL` not reached | span range |
| `TIP_FOLD` | 4 | WARNING – fold beyond the tip plane > `TIP_FOLD_TOL` | span range |
| `TOPOLOGY` | 5 | ERROR | – |
| `LE_G1` | 6 | WARNING > `LE_G1_ANGLE_WARN` | span range |
| `LE_G2` | 6 | INFO, WARNING > `LE_CURV_REL_WARN` | span range |
| `EXCEPTION` | any | ERROR | – |

#### 8.1.3 `Airfoil_Solid` – lightweight Bézier airfoil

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
    from_airfoil (airfoil)                → master; .bez beside a .dat is loaded (P1)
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
- parameters in the sub-dict `"step"`: `te_gap`, `x_blend`, `flat`, `full_wing`, `fuselage` (fit and tip constants stay internal); setters as `set_...` methods
- `wing_solid` → cached `Wing_Solid`, recreated when `wing_3d`, `te_gap`, `x_blend` or `flat` changes
- `build_solid(on_step)` → build for the dialog; `do_it()` → builds if needed, writes `<stem>_wing.step`, returns the `Wing_Solid`

### 8.4 UI (next)

- **Export dialog** like the STL one: parameters, task list, messages, quality report.
- **Task list:** one row per build step with status icon/color, name, short result (`values`) and time.
  Colors from the AE `style` enum ([widgets.py](../../AirfoilEditor/airfoileditor/base/widgets.py)):
  `GOOD` = OK, `WARNING`, `ERROR`, `COMMENT` = pending / skipped. Live update through `on_step`;
  selecting a row shows its messages.
- **3D preview** of `Wing_Solid.mesh()` (R8), to compare with `Wing_3d`.
- Export button enabled only if `Wing_Solid.is_ok`.
- Later:
  - **Planform diagram** with markers from `sections` / `span_range` (non-Bézier sections, thin tip zone, fit deviation).
  - **Zebra mode** in the preview from vertex normals – needs an analytic derivative in `BSpline_Surface`
    (instead of the finite-difference `normal()`) and `mesh()` returning normals: one evaluation for shading and zebra.
  - **Knot lines** on the skins – show where the fit refined (the PC2 strak is "difficult"). Each skin is one
    surface, so there are no loft patches; real seams are the B-rep edges.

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
- build steps: precondition messages (code, status, location), `ERROR` → `SKIPPED`, `on_step` once per step

Validation outside the tests: OpenCascade (`cadquery-ocp`, not a dependency) – `BRepCheck_Analyzer` valid,
`VolumeProperties` with eps 1e-7 (the default is off by up to 0.4 cm³ at thin tips).

### 9.2 Test wings

In [tests/test_solid](../tests/test_solid) (T1–T6: half span 1000 mm, root chord 200 mm, no sweep).
Volumes with `te_gap` 0.5 mm (OpenCascade).

| Case | PC2 file | Purpose | Result |
|---|---|---|---|
| T1 | `simple_trapez.pc2` | linear chord, JX-MT-100 only | 3 knots, dev 0.0000 mm, 867.82 cm³ |
| T2 | `simple_bezier.pc2` | exact planform curves, Bézier parameter `v` | 3 knots, 0.0000 mm, 1373.78 cm³ |
| T3 | `simple_strak.pc2` | strak JX-MT-100 → 30, degree elevation (6/7 vs 6/6), P4 | 3 knots, 0.0001 mm, 1354.17 cm³ |
| T4 | `simple_twisted.pc2` | as T3, twist −5°: placement, planar caps, LE G1 | 0.0028 mm, LE kink 0.001°, 1354.17 cm³ |
| T5 | `thick_root.pc2` | 10 % root → JX-MT-100 at 150 mm: strak kink, LE G2 | 9 knots, 0.087 mm (`FIT_TOL`), `STRAK_KINK` 2.2°, `LE_G2` 16 %, 1423.10 cm³ |
| T6 | `small_tip.pc2` | tip chord 2 mm: tip rule, vertical tip tangent | 316 stations, 3 knots, 0.010 mm, 1289.41 cm³ |
| T7 | `VJX.glide2.pc2` | **real wing**: 1480 mm, dihedral 2.5°, 6/6 vs 7/7 cp, short root transition | 417 stations, 15 knots, 0.025 mm at 100 mm (`FIT_TOL`), 2.3 s; `flat` 2633.52, dihedral 2633.18 cm³ |

- T3/T4 accuracy reference: `simple_strak_airfoils/JX-MT-90 … 40.dat` (PC2's y(x) blend) – control-point
  blend deviates max. 0.053 % chord (0.074 mm).
- Without gap, volume vs. a fine `Wing_3d` mesh: T1 842.62 / 842.46, T3 1321.76 / 1321.71 cm³.

### 9.3 Evaluation in CAD systems – what the viewer shows is not always our surface

Our skins are plain B-splines, but unusual compared with a CAD loft:

| | our STEP skin (T7) | typical CAD loft |
|---|---|---|
| degree u × v | 6 × 3 (chordwise = the Bézier airfoil degree, up to 8) | 3 × 3 |
| control points | 7 × 19 | many |
| knots | chordwise none (one Bézier piece), spanwise simple (C2) | at the sections |
| faces | one face per skin over the whole half span | often several |

- **Onshape** converts on import to **bicubic** B-splines (T7 upper skin: 3 × 3, 67 × 49 control points,
  34 × 25 spans) with mostly **double knots**: control points appear in pairs, the converted surface is only C1
  at these knots. Slices are fine, but curvature combs – especially in the dense tip zone – show the
  converted surface, not ours.
- **Rhino** keeps higher degrees; its zebra runs on the render mesh, which starts from the knot spans – with
  no chordwise knot the default mesh may be too coarse (noisy stripes, clean slices). Check: zebra
  "Adjust mesh…" finer, or `ExtractIsocurve` + `CurvatureGraph`.
- **Iso-curve combs** show the parametrization: at a vertical tip tangent the iso-lines turn into the cap
  within the last ~0.05 mm → spikes even on a flat skin.

Rule for testers: check a suspected artefact with a **planar section**, and look at the surface details
(degree, control points, knots) to see whether the CAD system converted the surface. Options if a conversion
becomes a real problem: export our own cubic approximation with simple knots, or insert chordwise knots
(shape unchanged) to help render meshes – not done, the sections and the other viewers are fine.

---

## 10. Status and next steps

Done: `Wing_Solid` with build steps and panels, `mesh()`, `Step_File`, `Exporter_STEP` with persistence,
tests, beta test of the STEP files (Rhino, Onshape).

Next: export dialog with task list and 3D preview (§8.4).

Later: dihedral kinks (§7.1), hinge-line curve (§7.2), planform diagram, zebra mode and knot lines (§8.4).

Open tuning during beta: `SPAN_FIT_TOL`, `H_MIN`, `LE_G1_ANGLE_WARN`, `LE_CURV_REL_WARN`, `TIP_SHEAR_FROM` / `_TO`.

---

## 11. Out of scope

`Wing_Solid` delivers the **aerodynamic outer shape** only. In CAD: mold features (parting plane, negative,
flanges), structure (joiner box, spar, webs), installations (servo pockets, cables), control-surface cut-outs,
fuselage and fairings.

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
| Strak (O5) | PC2's semantics (blend by relative chord); smoothness from the fit | – note: a Bézier planform makes the root transition parabolic, which doubles the kink |
| Dihedral (§7.1) | `flat` default; root = bisector plane otherwise; panel concept | – |
| STEP (§8.2) | AP214, mm only, full wing = two solids, `Step_File` in PC2 `model` | – |
| CAD differences (§9.3) | export unchanged (degree n × 3, no chordwise knots) | own cubic export / knot insertion – only if a real problem shows up |
