"""
Tests of the export dialogs - Export is the default button, Cancel just closes
"""

from pathlib import Path

import pytest
from PyQt6.QtCore import QEvent, Qt
from PyQt6.QtTest import QTest
from PyQt6.QtWidgets import QApplication, QLineEdit, QWidget

from planformcreator2.model.wing    import Wing
from planformcreator2.ui            import pc2_dialogs

DIALOGS = [pc2_dialogs.Dialog_Export_Airfoils, pc2_dialogs.Dialog_Export_DXF, pc2_dialogs.Dialog_Export_Xflr5,
           pc2_dialogs.Dialog_Export_Flow5, pc2_dialogs.Dialog_Export_FLZ, pc2_dialogs.Dialog_Export_STL]

_app = None                                                     # must outlive all widgets - else crash in garbage collection


@pytest.fixture
def parent (monkeypatch):
    """Parent widget of the dialogs - without the 3D views."""
    global _app
    _app = QApplication.instance () or QApplication ([])
    monkeypatch.setattr (pc2_dialogs.Diagram_Item_3D, "check_ready", classmethod (lambda cls: False))
    parent = QWidget ()
    yield parent
    parent.deleteLater ()
    _app.sendPostedEvents (None, QEvent.Type.DeferredDelete)


@pytest.fixture (scope="module")
def wing ():
    return Wing (str (Path (__file__).resolve ().parent / "test_solid" / "simple_trapez.pc2"))


@pytest.mark.parametrize ("dialog_class", DIALOGS)
@pytest.mark.parametrize ("key, n_exports", [(Qt.Key.Key_Return, 1), (Qt.Key.Key_Escape, 0)])
def test_enter_exports_escape_cancels (parent, wing, monkeypatch, dialog_class, key, n_exports):
    exports = []
    monkeypatch.setattr (dialog_class, "_export", lambda self, *_: exports.append (self))
    dialog = dialog_class (parent, wing)
    dialog.show ()
    assert dialog._export_btn.isDefault () and not dialog._cancel_btn.isDefault ()

    QTest.keyClick (dialog, key)
    assert len (exports) == n_exports
    assert dialog.isVisible () == (key == Qt.Key.Key_Return)            # export is mocked - so it doesn't close
    dialog.close ()


def test_enter_renames (parent, wing, monkeypatch):
    renames = []
    monkeypatch.setattr (pc2_dialogs.Dialog_Rename, "_rename_planform", lambda self, *_: renames.append (self.fileName_new))
    dialog = pc2_dialogs.Dialog_Rename (parent, wing)
    dialog.show ()
    field  = dialog.findChild (QLineEdit)
    QTest.keyClicks (field, "my_wing")
    QTest.keyClick  (field, Qt.Key.Key_Return)
    assert renames == ["my_wing"]
    dialog.close ()


def test_step_default_button_and_reopen (parent, wing):
    dialog  = pc2_dialogs.Dialog_Export_STEP (parent, wing)
    diagram = dialog._diagram
    dialog.show ()
    diagram.run_pre_check ()
    assert not dialog._export_btn.isEnabled () and not dialog._export_btn.isDefault ()
    assert not diagram.panel_export.switched_on

    QTest.keyClick (dialog, Qt.Key.Key_Return)                          # Generate
    assert diagram.solid.is_built
    assert diagram.panel_export.switched_on
    assert dialog._export_btn.isEnabled () and dialog._export_btn.isDefault ()
    dialog.close ()

    dialog = pc2_dialogs.Dialog_Export_STEP (parent, wing)              # again - the solid is still valid
    dialog.show ()
    assert dialog._diagram.panel_generate.switched_on and dialog._diagram.panel_quality.switched_on
    assert dialog._export_btn.isDefault ()
    dialog.close ()
