"""
Tests of Diagram_Step - views of the quality shown on request - see doc/Wing_Solid_design.md §8.4
"""

from pathlib import Path
from unittest import mock

import pytest
from PyQt6.QtCore import QEvent
from PyQt6.QtWidgets import QApplication

from planformcreator2.model.wing            import Wing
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
