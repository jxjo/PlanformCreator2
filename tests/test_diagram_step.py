"""
Tests of Diagram_Step - views of the quality shown on request - see doc/Wing_Solid_design.md §8.4
"""

from pathlib import Path
from unittest import mock

import pytest
from PyQt6.QtCore import QEvent
from PyQt6.QtWidgets import QApplication

from planformcreator2.model.wing            import Wing
from planformcreator2.model.wing_solid      import Solid_Message, Status
from planformcreator2.ui.pc2_diagrams_3d    import Diagram_Item_3D, Diagram_Step

_app = None                                                     # must outlive all widgets - else crash in garbage collection


@pytest.fixture
def diagram ():
    """Diagram_Step of a small wing - without the 3D item."""
    global _app
    _app = QApplication.instance () or QApplication ([])
    wing = Wing (str (Path (__file__).resolve ().parent / "test_solid" / "simple_trapez.pc2"))
    with mock.patch.object (Diagram_Item_3D, "check_ready", return_value=False):
        diagram = Diagram_Step (None, lambda: wing)
    diagram.show ()
    diagram.run_pre_check ()
    yield diagram
    diagram.close ()
    diagram.deleteLater ()
    _app.sendPostedEvents (None, QEvent.Type.DeferredDelete)


def test_deviation_only_on_request (diagram):
    diagram.run_generate ()
    assert diagram.solid.is_built and diagram.show_quality
    assert not diagram._item_deviation.show
    assert diagram._item_planform.show                          # without 3D there is no other item

    diagram.set_show_deviation (True)
    assert diagram._item_deviation.show


def test_deviation_follows_quality_and_solid (diagram):
    diagram.run_generate ()
    diagram.set_show_deviation (True)

    diagram.panel_quality.set_switched_on (False)
    assert not diagram._item_deviation.show
    diagram.panel_quality.set_switched_on (True)                # request is kept
    assert diagram._item_deviation.show

    diagram.exporter_step.set_te_gap (0.6)                      # new solid - not generated yet
    diagram._on_widget_changed ()
    assert not diagram._item_deviation.show
    diagram.run_generate ()
    assert diagram._item_deviation.show


def test_create_bezier_airfoils (diagram, tmp_path):
    """One dialog after the other - an airfoil which can't be matched is skipped, cancel ends the loop"""
    airfoils = []
    for name in ("one", "two", "three", "four"):
        airfoil = mock.Mock (pathFileName_abs=str (tmp_path / f"{name}.dat"))
        airfoil.name = name
        airfoils.append ((airfoil, 200.0))
    diagram.solid.airfoils_to_match = airfoils
    (tmp_path / "two_bezier.bez").touch ()

    results = [(mock.Mock (), 0.0001), ValueError ("no"), (None, None)]
    with (mock.patch ("planformcreator2.ui.pc2_diagrams_3d.Match_Bezier_Dialog.match_airfoil", side_effect=results) as match,
          mock.patch ("planformcreator2.ui.pc2_diagrams_3d.MessageBox.error") as error):
        diagram.create_bezier_airfoils ()

    assert [c.args[2].name for c in match.call_args_list] == ["one_bezier.bez", "two_bezier.bez", "three_bezier.bez"]
    assert [c.kwargs["auto"] for c in match.call_args_list] == [True, False, True]      # never overwrite silently
    assert match.call_args.kwargs["limit"] == pytest.approx (0.0005)
    assert match.call_args.kwargs["title"] == "Airfoil 3 of 4"
    error.assert_called_once ()
    assert diagram.solid.is_pre_check_ok                                                # Pre-Check was repeated


def test_result_texts (diagram):
    """A single problem is the header, more are counted in the header and listed below - equal ones only once"""
    ok      = Solid_Message (Status.OK,      "A", "fine")
    missing = Solid_Message (Status.ERROR,   "B", "1", title="File is missing", help="Restore it.")
    bezier  = Solid_Message (Status.ERROR,   "C", "2", title="Not Bezier",      help="Create it.")
    kink    = Solid_Message (Status.WARNING, "D", "3", title="Kink",            help="Smooth it.")
    fold    = Solid_Message (Status.WARNING, "E", "4", title="Fold",            help="Widen it.")

    def texts (*messages):
        return diagram._result_text (list (messages), "Passed"), diagram._help_text (list (messages))

    assert texts (ok)                     == ("Passed", "")
    assert texts (ok, kink)               == ("Kink", "Smooth it.")
    assert texts (kink, missing, missing) == ("File is missing", "Restore it.")
    assert texts (missing, bezier)        == ("2 problems found", "File is missing. Restore it.\nNot Bezier. Create it.")
    assert texts (kink, fold)             == ("Passed with 2 warnings", "Kink. Smooth it.\nFold. Widen it.")
