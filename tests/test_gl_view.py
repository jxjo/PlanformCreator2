"""
Tests of the 3D view - lifetime of OpenGL views and garbage collection

An OpenGL view being garbage collected while another one is painting takes the current OpenGL context away.
"""

import gc
from unittest import mock

import pytest
from PyQt6.QtWidgets import QApplication

from planformcreator2.ui                import pc2_diagrams_3d
from planformcreator2.ui.pc2_diagrams   import Diagram_Wing

pytestmark = pytest.mark.skipif (pc2_diagrams_3d.gl is None, reason="PyOpenGL not installed")


@pytest.fixture (scope="module")
def app ():
    return QApplication.instance () or QApplication ([])


@pytest.mark.parametrize ("error", [None, RuntimeError ("boom")])
def test_no_garbage_collection_while_painting (app, error):
    enabled = []

    def paint (_self):
        enabled.append (gc.isenabled ())
        if error is not None:
            raise error

    view = pc2_diagrams_3d.GL_View ()
    assert gc.isenabled ()
    with mock.patch.object (pc2_diagrams_3d.gl.GLViewWidget, "paintGL", paint):
        if error is None:
            view.paintGL ()
        else:
            with pytest.raises (RuntimeError):
                view.paintGL ()
    assert enabled == [False]
    assert gc.isenabled ()                                              # also after an exception


def test_3d_dialog_deleted_after_exec ():
    dialog = mock.Mock ()
    Diagram_Wing._exec_dialog_3d (mock.Mock (), dialog)
    assert [call[0] for call in dialog.method_calls] == ["exec", "deleteLater"]
