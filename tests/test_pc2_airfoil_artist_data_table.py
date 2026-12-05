import os
import unittest
from unittest.mock import Mock

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import pyqtgraph as pg
from PyQt6.QtGui import QColor
from PyQt6.QtWidgets import QApplication

from airfoileditor.base.artist import Legend_With_Header
from planformcreator2.ui.pc2_artists import Airfoil_Artist


class TestAirfoilArtistDataTable(unittest.TestCase):

    def test_data_table_uses_shared_legend_header(self):
        app = QApplication.instance() or QApplication([])
        widget = pg.PlotWidget()
        plot = widget.getPlotItem()
        artist = Airfoil_Artist(plot, show_data=True)
        artist._data_table_html = Mock(return_value="<table><tr><td>Data</td></tr></table>")
        legend = Legend_With_Header.for_plot_item(plot)
        legend.add_entry(pg.PlotDataItem([0, 1], [0, 1]), "Overlay")

        artist._show_data_table([QColor("red")])

        self.assertIs(plot.legend, legend)
        self.assertIn("Data", legend._header_html)
        self.assertTrue(legend.has_entry("Overlay"))

        artist._clear_data_table()

        self.assertIsNone(legend._header_html)
        self.assertTrue(legend.has_entry("Overlay"))
        widget.close()
        app.processEvents()


if __name__ == "__main__":
    unittest.main()
