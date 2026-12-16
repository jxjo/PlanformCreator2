import json
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import Mock, patch

import numpy as np
import pytest
from PyQt6.QtCore import QObject

from airfoileditor.model.airfoil import GEO_BASIC, GEO_SPLINE
from airfoileditor.model.polar_set import Polar_Definition, var
from planformcreator2.app_model import App_Model
from planformcreator2.model.planform import WingSections
from planformcreator2.model.wing import Wing
from planformcreator2.ui.pc2_panels import Panel_Wing


TEMPLATES = Path (__file__).resolve ().parent.parent / "templates"


def _wing (tmp_path, template, strategy, ratio, tip, diff=None):
    """Create an isolated wing using the requested mesh settings."""
    data = json.loads ((TEMPLATES / f"{template}.pc2").read_text (encoding="utf-8"))
    wing = Wing (None, parameters=data, defaultDir=str (tmp_path))
    mesh = wing.planform_mesh
    mesh.set_strategy_name (strategy)
    mesh.strategy.set_cn_ratio_min (ratio)
    mesh.strategy.set_cn_tip_min (tip)
    if strategy == "trapezoidal":
        mesh.strategy_trapezoidal.set_cn_diff_max (diff)
    return wing


def _helper_snapshots (wing):
    """Capture each helper and an inactive polar owned by its airfoil."""
    helpers = [section for section in wing.planform_mesh.wingSections if section.is_for_panels]
    assert helpers
    snapshots = []
    for section in helpers:
        airfoil = section.airfoil
        polar_set = airfoil.polarSet
        polar = polar_set.ensure_polar (Polar_Definition ({"re": 173000}))
        polar._values[var.CL] = np.array ([0.42])
        snapshots.append ((section, airfoil, polar_set, polar))
    return snapshots


def _assert_helpers_preserved (wing, snapshots):
    """Check that the original sections, airfoils, polar sets and polars remain."""
    sections = wing.planform_mesh.wingSections
    for section, airfoil, polar_set, polar in snapshots:
        assert any (current is section for current in sections)
        assert section.airfoil is airfoil
        assert section.airfoil.polarSet is polar_set
        assert any (current is polar for current in polar_set.polars)
        assert polar.isLoaded
        np.testing.assert_array_equal (polar.cl, [0.42])


@pytest.mark.parametrize ("strategy", ["smooth", "trapezoidal"])
def test_parent_tip_above_minimum_preserves_helpers_after_span_change (tmp_path, strategy):
    wing = _wing (tmp_path, "Bow", strategy, ratio=0.2, tip=0.1, diff=0.02)
    assert wing.planform.wingSections[-1].cn > wing.planform_mesh.strategy.cn_tip_min
    _ = wing.vlm_wing
    snapshots = _helper_snapshots (wing)

    wing.planform.set_span (wing.planform.span * 1.01)
    wing.vlm_wing_reset ()
    wing.vlm_wing.polar_T2_at (8.0, Polar_Definition ())

    _assert_helpers_preserved (wing, snapshots)


def test_smooth_keeps_valid_helpers_even_if_one_is_redundant (tmp_path):
    wing = _wing (tmp_path, "Bow", "smooth", ratio=0.4, tip=None)
    _ = wing.vlm_wing
    snapshots = _helper_snapshots (wing)
    assert len (snapshots) > 1
    assert wing.planform_mesh.strategy.cn_ratio_cur >= 0.4

    wing.planform.set_span (wing.planform.span * 1.01)
    wing.vlm_wing_reset ()
    _ = wing.vlm_wing

    _assert_helpers_preserved (wing, snapshots)


def test_smooth_adds_panels_when_sections_exceed_requested_count (tmp_path):
    wing = _wing (tmp_path, "Bow", "smooth", ratio=None, tip=None)
    strategy = wing.planform_mesh.strategy
    strategy.set_wy_panels_span (5)
    for position in (0.1, 0.2, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9):
        assert wing.planform.wingSections.create_at (position, normed=True) is not None
    wing.planform.wingSections[3].set_dihedral (15.0)

    stations, _, sections = wing.planform_mesh.create_mesh ()

    assert strategy.wy_panels_span == 5
    assert len (stations) == len (sections)
    np.testing.assert_allclose (stations, [section.x for section in sections], atol=1e-6, rtol=0.0)
    assert np.all (np.diff (stations) > 0.0)


@pytest.mark.parametrize ("strategy", ["smooth", "trapezoidal"])
def test_tip_cut_and_ratio_are_both_satisfied_and_stay_stable (tmp_path, strategy):
    wing = _wing (tmp_path, "F3B_F3F", strategy, ratio=0.4, tip=0.1, diff=0.02)
    _ = wing.vlm_wing
    mesh_strategy = wing.planform_mesh.strategy
    assert mesh_strategy.wingSections_mesh[-1].cn == pytest.approx (0.1)
    assert mesh_strategy.cn_ratio_cur >= 0.4
    if strategy == "trapezoidal":
        xn = np.array ([section.xn for section in mesh_strategy.wingSections_mesh])
        midpoints = (xn[:-1] + xn[1:]) / 2
        deviation = wing.planform.n_distrib.at (midpoints) - mesh_strategy.cn_at (midpoints)
        assert np.all (deviation <= 0.02)
    snapshots = _helper_snapshots (wing)

    wing.planform.set_span (wing.planform.span * 1.01)
    wing.vlm_wing_reset ()
    _ = wing.vlm_wing

    _assert_helpers_preserved (wing, snapshots)


@pytest.mark.parametrize ("strategy", ["smooth", "trapezoidal"])
def test_tip_cut_keeps_three_decimal_boundary (tmp_path, strategy):
    wing = _wing (tmp_path, "F3B_F3F", strategy, ratio=None, tip=0.075)
    y_stations, _, sections = wing.planform_mesh.create_mesh ()

    assert sections[-1].is_for_panels
    assert sections[-1].cn == pytest.approx (0.075)
    assert y_stations[-1] == pytest.approx (sections[-1].x, abs=1e-6)


@pytest.mark.parametrize ("tip", [0.03, 0.04])
def test_trapezoidal_tip_cut_preserves_valid_position_close_to_tip (tmp_path, tip):
    wing = _wing (tmp_path, "F3B_F3F", "trapezoidal", ratio=None, tip=tip)
    y_stations, _, sections = wing.planform_mesh.create_mesh ()

    assert sections[-1].is_for_panels
    assert sections[-1].cn == pytest.approx (tip)
    assert sections[-1].xn > sections[-2].xn
    assert sections[-1].xn < 1.0
    assert y_stations[-1] == pytest.approx (sections[-1].x, abs=1e-6)


@pytest.mark.parametrize (
    "template,strategy,ratio,new_tip",
    [("Bow", "smooth", 0.2, 0.16), ("Trapezoid", "trapezoidal", 0.5, 0.4)],
)
def test_planform_change_rechecks_blend_of_retained_helper (tmp_path, template, strategy, ratio, new_tip):
    wing = _wing (tmp_path, template, strategy, ratio=ratio, tip=None)
    _ = wing.vlm_wing
    helper, _, old_polar_set, _ = _helper_snapshots (wing)[0]
    old_y = helper.airfoil.y.copy ()

    wing.planform.wingSections[-1].set_cn (new_tip)
    wing.vlm_wing_reset ()
    _ = wing.vlm_wing

    assert any (section is helper for section in wing.planform_mesh.wingSections)
    assert not np.array_equal (helper.airfoil.y, old_y)
    assert helper.airfoil.polarSet is not old_polar_set


@pytest.mark.parametrize ("strategy", ["smooth", "trapezoidal"])
@pytest.mark.parametrize ("new_tip", [0.56, 0.7])
def test_tip_change_rebuilds_helpers_with_invalid_positions (tmp_path, strategy, new_tip):
    wing = _wing (tmp_path, "Bow", strategy, ratio=0.22, tip=None)
    wing.planform_mesh.create_mesh ()
    old_helper = next (section for section in wing.planform_mesh.wingSections if section.is_for_panels)

    wing.planform.wingSections[-1].set_cn (new_tip)
    y_stations, _, _ = wing.planform_mesh.create_mesh ()

    assert all (section is not old_helper for section in wing.planform_mesh.wingSections)
    assert np.all (np.diff (y_stations) > 0)


@pytest.mark.parametrize ("strategy", ["smooth", "trapezoidal"])
def test_cut_tip_helper_can_be_close_to_excluded_wing_tip (tmp_path, strategy):
    wing = _wing (tmp_path, "Bow", strategy, ratio=None, tip=0.145)
    _ = wing.vlm_wing
    snapshots = _helper_snapshots (wing)
    assert 0 < 1 - snapshots[-1][0].xn < WingSections.MIN_XN_DISTANCE

    wing.planform.set_span (wing.planform.span * 1.01)
    wing.vlm_wing_reset ()
    _ = wing.vlm_wing

    _assert_helpers_preserved (wing, snapshots)


def test_reloading_changed_source_at_same_path_invalidates_blend (tmp_path):
    wing = _wing (tmp_path, "Bow", "smooth", ratio=0.22, tip=None)
    _ = wing.vlm_wing
    helper, _, old_polar_set, _ = _helper_snapshots (wing)[0]
    old_y = helper.airfoil.y.copy ()
    sections = wing.planform.wingSections
    source = sections[0].airfoil
    path = source.pathFileName_abs

    source.set_xy (source.x, source.y * 1.05)
    source.save ()
    sections.create_airfoil_for (sections[0], path, into_airfoils_dir=False)
    wing.handle_airfoil_change ()

    assert sections[0].airfoil.pathFileName_abs == path
    assert not np.array_equal (helper.airfoil.y, old_y)
    assert helper.airfoil.polarSet is not old_polar_set


def test_strak_honors_requested_geometry_class (tmp_path):
    wing = _wing (tmp_path, "Bow", "smooth", ratio=0.22, tip=None)
    _ = wing.vlm_wing
    helper, _, old_polar_set, _ = _helper_snapshots (wing)[0]
    assert type (helper.airfoil.geo) is GEO_BASIC

    wing.planform.wingSections.do_strak (geometry_class=GEO_SPLINE)
    assert type (helper.airfoil.geo) is GEO_SPLINE
    assert helper.airfoil.polarSet is not old_polar_set
    splined_polar_set = helper.airfoil.polarSet

    wing.planform.wingSections.do_strak (geometry_class=GEO_SPLINE)
    wing.planform.wingSections.do_strak ()
    assert helper.airfoil.polarSet is splined_polar_set

    wing.vlm_wing_reset ()
    _ = wing.vlm_wing
    assert type (helper.airfoil.geo) is GEO_BASIC


def test_rebuilt_matching_helper_reuses_its_saved_polar_cache (tmp_path):
    wing = _wing (tmp_path, "Bow", "smooth", ratio=0.22, tip=None)
    _ = wing.vlm_wing
    helper, _, _, _ = _helper_snapshots (wing)[0]
    helper.airfoil.save ()
    blend_path = Path (helper.airfoil.pathFileName_abs)

    wing.planform_mesh.strategy.set_cn_ratio_min (0.5)
    wing.vlm_wing_reset ()
    _ = wing.vlm_wing

    replacement = next (section for section in wing.planform_mesh.wingSections
                        if section.is_for_panels and section.airfoil.pathFileName_abs == str (blend_path))
    assert replacement is not helper
    assert not replacement.airfoil.isModified


@pytest.mark.parametrize (
    "template,notification",
    [("Bow", "notify_planform_changed"), ("Bow", "notify_wingSection_changed"),
     ("Trapezoid", "notify_wingSection_changed")],
)
def test_change_notifications_mark_strak_dirty_before_emitting (tmp_path, template, notification):
    wing = _wing (tmp_path, template, "smooth", ratio=0.2, tip=None)
    _ = wing.vlm_wing
    assert wing.planform.wingSections.strak_done
    model = App_Model.__new__ (App_Model)
    QObject.__init__ (model)
    model._wing = wing
    model._ref_wing = None
    planform_changed = notification == "notify_planform_changed" or wing.planform.chord_defined_by_sections
    signal = model.sig_planform_changed if planform_changed else model.sig_wingSection_changed
    observed = []
    signal.connect (lambda: observed.append (wing.planform.wingSections.strak_done))

    with patch.object (model, "notify_paneling_changed"):
        getattr (model, notification) ()

    assert observed == [False]


@pytest.mark.parametrize ("strategy", ["smooth", "trapezoidal"])
def test_invalid_ratio_falls_back_to_rebuilding_helpers (tmp_path, strategy):
    wing = _wing (tmp_path, "Bow", strategy, ratio=0.22, tip=None)
    _ = wing.vlm_wing
    old_helpers = [section for section in wing.planform_mesh.wingSections if section.is_for_panels]
    assert old_helpers

    wing.planform_mesh.strategy.set_cn_ratio_min (0.5)
    wing.vlm_wing_reset ()
    _ = wing.vlm_wing

    sections = wing.planform_mesh.wingSections
    assert all (not any (current is old for current in sections) for old in old_helpers)
    assert any (section.is_for_panels for section in sections)
    assert wing.planform_mesh.strategy.cn_ratio_cur >= 0.5
    snapshots = _helper_snapshots (wing)
    wing.vlm_wing_reset ()
    _ = wing.vlm_wing
    _assert_helpers_preserved (wing, snapshots)


def test_trapezoidal_rebuilds_for_small_ratio_violation (tmp_path):
    wing = _wing (tmp_path, "Trapezoid", "trapezoidal", ratio=0.4, tip=None)
    wing.planform_mesh.create_mesh ()
    assert not any (section.is_for_panels for section in wing.planform_mesh.wingSections)

    wing.planform.wingSections[-1].set_cn (0.33)
    wing.planform_mesh.create_mesh ()

    assert any (section.is_for_panels for section in wing.planform_mesh.wingSections)
    assert wing.planform_mesh.strategy.cn_ratio_cur >= 0.4


def test_trapezoidal_rebuilds_when_chord_deviation_limit_is_tightened (tmp_path):
    wing = _wing (tmp_path, "Bow", "trapezoidal", ratio=None, tip=None, diff=0.05)
    _ = wing.vlm_wing
    old_helpers = [section for section in wing.planform_mesh.wingSections if section.is_for_panels]
    assert old_helpers

    wing.planform_mesh.strategy_trapezoidal.set_cn_diff_max (0.02)
    wing.vlm_wing_reset ()
    _ = wing.vlm_wing

    sections = wing.planform_mesh.wingSections
    assert all (not any (current is old for current in sections) for old in old_helpers)
    xn = np.array ([section.xn for section in sections])
    midpoints = (xn[:-1] + xn[1:]) / 2
    deviation = wing.planform.n_distrib.at (midpoints) - wing.planform_mesh.strategy.cn_at (midpoints)
    assert np.all (deviation <= 0.02)
    snapshots = _helper_snapshots (wing)
    wing.vlm_wing_reset ()
    _ = wing.vlm_wing
    _assert_helpers_preserved (wing, snapshots)


def test_trapezoidal_rebuilds_when_chord_deviation_limit_is_loosened (tmp_path):
    wing = _wing (tmp_path, "Bow", "trapezoidal", ratio=None, tip=None, diff=0.02)
    wing.planform_mesh.create_mesh ()
    old_helpers = [section for section in wing.planform_mesh.wingSections if section.is_for_panels]
    assert len (old_helpers) > 1

    wing.planform_mesh.strategy_trapezoidal.set_cn_diff_max (0.05)
    wing.planform_mesh.create_mesh ()

    sections = wing.planform_mesh.wingSections
    new_helpers = [section for section in sections if section.is_for_panels]
    assert new_helpers
    assert len (new_helpers) < len (old_helpers)
    assert all (not any (current is old for current in sections) for old in old_helpers)
    assert wing.planform_mesh.strategy.cn_diff <= 0.05


@pytest.mark.parametrize ("strategy", ["smooth", "trapezoidal"])
def test_disabling_ratio_removes_unneeded_helpers (tmp_path, strategy):
    wing = _wing (tmp_path, "Bow", strategy, ratio=0.4, tip=None)
    wing.planform_mesh.create_mesh ()
    assert any (section.is_for_panels for section in wing.planform_mesh.wingSections)

    wing.planform_mesh.strategy.set_cn_ratio_min (None)
    wing.planform_mesh.create_mesh ()

    assert not any (section.is_for_panels for section in wing.planform_mesh.wingSections)
