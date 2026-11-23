import os
import stat
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import Mock, patch

from planformcreator2.ui.pc2_diagrams import Diagram_Aero_Analysis


class TestSaveCsvErrors(unittest.TestCase):
    """A file which can't be written (e.g. open in Excel) must be reported, not raise."""

    def save_csv(self, save_fn, path="C:/dir/polar.csv"):
        self.toast = Mock()
        diagram = SimpleNamespace(panel_export=object(), _toast_message=self.toast)
        with patch("planformcreator2.ui.pc2_diagrams.MessageBox.error") as error:
            Diagram_Aero_Analysis._save_csv(diagram, "Export VLM Polar", path, save_fn)
        return error

    def test_successful_save_shows_toast_and_no_error(self):
        called = []

        error = self.save_csv(lambda: called.append(True))

        self.assertEqual(called, [True])
        error.assert_not_called()
        self.toast.assert_called_once_with("polar.csv exported")

    def test_failed_save_shows_no_toast(self):
        def locked():
            raise PermissionError(13, "Permission denied", "C:/dir/polar.csv")

        self.save_csv(locked)

        self.toast.assert_not_called()

    def test_permission_error_asks_to_close_other_program(self):
        def locked():
            raise PermissionError(13, "Permission denied", "C:/dir/polar.csv")

        error = self.save_csv(locked)

        error.assert_called_once()
        title, text = error.call_args.args[1:3]
        self.assertEqual(title, "Export VLM Polar")
        self.assertIn("polar.csv", text)
        self.assertIn("Excel", text)

    def test_other_errors_are_shown(self):
        def invalid():
            raise ValueError("polar is not completely generated")

        error = self.save_csv(invalid)

        self.assertEqual(error.call_args.args[2], "polar is not completely generated")

    def test_write_protected_file_is_reported(self):
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / "locked.csv"
            path.write_text("old", encoding="utf-8")
            os.chmod(path, stat.S_IREAD)
            try:
                error = self.save_csv(lambda: open(path, mode="w", newline="", encoding="utf-8"), path=str(path))
            finally:
                os.chmod(path, stat.S_IWRITE | stat.S_IREAD)

            self.assertIn("Excel", error.call_args.args[2])
            self.assertEqual(path.read_text(encoding="utf-8"), "old")       # nothing was overwritten


if __name__ == "__main__":
    unittest.main()
