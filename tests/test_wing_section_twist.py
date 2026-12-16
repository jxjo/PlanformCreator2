import json
from unittest.mock import patch

import pytest

from planformcreator2.model.wing import Wing


def test_is_twisted_tracks_nonzero_defining_sections (tmp_path):
    wing = Wing (None, defaultDir=str (tmp_path))
    sections = wing.planform.wingSections
    section, tip = sections[1], sections[-1]

    assert not sections.is_twisted
    section.set_twist (0.0)
    assert not sections.is_twisted
    section.set_twist (2.0)
    assert sections.is_twisted
    section.set_twist (None)
    assert not sections.is_twisted
    tip.set_twist (-0.1)
    assert sections.is_twisted
    tip.set_twist (0.0)
    assert not sections.is_twisted


def test_default_twist_is_interpolated_except_at_root (tmp_path):
    wing = Wing (None, defaultDir=str (tmp_path))
    sections = wing.planform.wingSections

    assert all (section.twist == 0.0 for section in sections)
    assert all (section.defines_twist == section.is_root for section in sections)
    assert all ("twist" not in section._as_dict () for section in sections)

    section = sections[1]
    section.set_twist (3.26)
    assert section._as_dict ()["twist"] == 3.3
    section.set_twist (0.0)
    assert section.twist == 0.0
    assert section.defines_twist
    assert section._as_dict ()["twist"] == 0.0
    section.set_twist (None)
    assert not section.defines_twist
    assert "twist" not in section._as_dict ()


@pytest.mark.parametrize ("twist, expected", [
    (-12.0, -10.0), (12.0, 10.0), (-10.0, -10.0), (10.0, 10.0),
    (2.24, 2.2), (2.26, 2.3), (-2.24, -2.2), (-2.26, -2.3),
    (0.04, 0.0),
])
def test_twist_is_clamped_and_rounded_on_load_and_edit (tmp_path, twist, expected):
    parameters = {
        "pc2_version": 5,
        "wingSections": [{"xn": 0.0}, {"xn": 0.5, "twist": twist}, {"xn": 1.0}],
    }
    wing = Wing (None, parameters=parameters, defaultDir=str (tmp_path))
    section = wing.planform.wingSections[1]

    assert section.twist == expected
    assert section.defines_twist

    section.set_twist (-twist)
    assert section.twist == -expected
    assert section._as_dict ()["twist"] == -expected


def test_nonzero_twist_round_trips_and_root_stays_zero (tmp_path):
    path = tmp_path / "twist.pc2"
    parameters = {
        "pc2_version": 5,
        "wingSections": [
            {"xn": 0.0, "twist": 5.0},
            {"xn": 0.25},
            {"xn": 0.5, "twist": -2.24},
            {"xn": 0.75, "twist": 0.0},
            {"xn": 1.0, "twist": 0.0},
        ],
    }
    path.write_text (json.dumps (parameters), encoding="utf-8")
    wing = Wing (str (path))
    root, interpolated, section, zero, tip = wing.planform.wingSections

    assert root.twist == 0.0
    assert section.twist == -2.2
    assert interpolated.twist == -1.1
    assert not interpolated.defines_twist
    assert zero.defines_twist
    assert tip.twist == 0.0

    root.set_twist (-4.0)
    tip.set_twist (1.76)
    assert root.twist == 0.0
    assert wing.save ()

    saved = json.loads (path.read_text (encoding="utf-8"))["wingSections"]
    assert "twist" not in saved[0]
    assert "twist" not in saved[1]
    assert [entry["twist"] for entry in saved[2:]] == [-2.2, 0.0, 1.8]
    loaded_sections = Wing (str (path)).planform.wingSections
    assert [section.twist for section in loaded_sections] == [0.0, -1.1, -2.2, 0.0, 1.8]
    assert [section.defines_twist for section in loaded_sections] == [True, False, True, True, True]


@pytest.mark.parametrize ("twist", [float ("nan"), float ("inf"), float ("-inf")])
def test_nonfinite_twist_is_rejected (tmp_path, twist):
    wing = Wing (None, defaultDir=str (tmp_path))
    section = wing.planform.wingSections[1]

    with pytest.raises (ValueError, match="twist must be finite"):
        section.set_twist (twist)

    assert section.twist == 0.0
    assert not section.defines_twist


def test_twist_interpolates_by_span_and_tracks_changes (tmp_path):
    wing = Wing (None, parameters={
        "pc2_version": 5,
        "wingSections": [
            {"xn": 0.0}, {"xn": 0.25, "twist": None},
            {"xn": 0.5, "twist": -4.0}, {"xn": 0.75}, {"xn": 1.0, "twist": 2.0},
        ],
    }, defaultDir=str (tmp_path))
    root, left, middle, right, tip = wing.planform.wingSections

    assert [section.twist for section in wing.planform.wingSections] == [0.0, -2.0, -4.0, -1.0, 2.0]
    assert not left.defines_twist
    assert not right.defines_twist
    assert "twist" not in right._as_dict ()

    middle.set_twist (-6.0)
    assert left.twist == -3.0
    assert right.twist == -2.0
    left.set_xn (0.3)
    assert left.twist == -3.6

    middle.set_twist (None)
    assert middle.twist == 1.0
    assert left.twist == 0.6
    assert right.twist == 1.5


def test_defines_twist_toggle_preserves_current_value (tmp_path):
    wing = Wing (None, defaultDir=str (tmp_path))
    section = wing.planform.wingSections[1]
    tip = wing.planform.wingSections[-1]
    tip.set_twist (-4.0)
    interpolated = section.twist

    section.set_defines_twist (True)
    assert section.defines_twist
    assert section.twist == interpolated
    section.set_defines_twist (True)
    assert section.twist == interpolated

    tip.set_twist (-6.0)
    assert section.twist == interpolated
    section.set_defines_twist (False)
    assert not section.defines_twist
    assert section.twist == round (-6.0 * section.xn, 1)
    section.set_defines_twist (False)
    assert not section.defines_twist

    section.set_twist (0.0)
    assert section.defines_twist
    assert section.twist == 0.0
    section.set_twist (None)
    assert section.twist != 0.0


def test_root_cannot_stop_defining_twist (tmp_path):
    wing = Wing (None, defaultDir=str (tmp_path))
    root = wing.planform.wingSections[0]

    root.set_defines_twist (False)
    root.set_twist (None)
    assert root.defines_twist

    root.set_twist (-10.0)
    assert root.twist == 0.0


def test_tip_inherits_twist_unless_defined (tmp_path):
    wing = Wing (None, parameters={
        "pc2_version": 5,
        "wingSections": [{"xn": 0.0}, {"xn": 0.5, "twist": -4.0}, {"xn": 1.0}],
    }, defaultDir=str (tmp_path))
    tip = wing.planform.wingSections[-1]

    assert not tip.defines_twist
    assert tip.twist == -4.0

    tip.set_defines_twist (True)
    tip.set_twist (1.0)
    assert tip.twist == 1.0
    tip.set_defines_twist (False)
    assert tip.twist == -4.0


def test_tip_with_null_twist_inherits_last_defined_twist (tmp_path):
    wing = Wing (None, parameters={
        "pc2_version": 5,
        "wingSections": [{"xn": 0.0}, {"xn": 0.5, "twist": -4.0},
                         {"xn": 1.0, "twist": None}],
    }, defaultDir=str (tmp_path))
    tip = wing.planform.wingSections[-1]

    assert not tip.defines_twist
    assert tip.twist == -4.0


@pytest.mark.parametrize ("xn, expected", [
    (-0.1, 0.0), (0.0, 0.0), (0.125, -1.0), (0.137, -1.096),
    (0.5, -4.0), (0.75, -1.0), (1.0, 2.0), (1.1, 2.0),
])
def test_wing_sections_twist_at_uses_absolute_span_position (tmp_path, xn, expected):
    wing = Wing (None, parameters={
        "pc2_version": 5,
        "wingSections": [{"xn": 0.0}, {"xn": 0.5, "twist": -4.0},
                         {"xn": 1.0, "twist": 2.0}],
    }, defaultDir=str (tmp_path))
    sections = wing.planform.wingSections

    assert sections.twist_at (xn * wing.planform.span) == expected
    wing.planform.set_span (wing.planform.span * 1.5)
    assert sections.twist_at (xn * wing.planform.span) == expected


def test_interpolated_section_delegates_to_wing_sections_twist_at (tmp_path):
    wing = Wing (None, defaultDir=str (tmp_path))
    sections = wing.planform.wingSections
    section = sections[1]

    with patch.object (sections, "twist_at", return_value=-1.2) as twist_at:
        assert section.twist == -1.2
        twist_at.assert_called_once_with (section.x)
        section.set_twist (0.0)
        assert section.twist == 0.0
        assert sections[0].twist == 0.0
        twist_at.assert_called_once ()


@pytest.mark.parametrize ("x", [float ("nan"), float ("inf"), float ("-inf")])
def test_wing_sections_twist_at_rejects_nonfinite_position (tmp_path, x):
    wing = Wing (None, defaultDir=str (tmp_path))

    with pytest.raises (ValueError, match="Twist position must be finite"):
        wing.planform.wingSections.twist_at (x)
