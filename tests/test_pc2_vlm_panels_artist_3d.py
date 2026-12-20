import os
import unittest

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import numpy as np
from PyQt6 import sip
from PyQt6.QtWidgets import QApplication
from unittest import mock

from planformcreator2.ui.pc2_artists_3d import Artist_3d
from planformcreator2.ui.pc2_diagrams_3d import Diagram_Item_3D
from planformcreator2.ui.pc2_artists_3d import VLM_Panels_Artist_3d




class _FakeView:

    def __init__(self):
        self.items = []


    def addItem(self, item):
        self.items.append(item)


    def removeItem(self, item):
        self.items.remove(item)



class _FakeItem3D:

    def __init__(self):
        self.gl_view = _FakeView()
        self.visible = False


    def isVisible_effective(self):
        return self.visible



class _FakeGLItem:

    def setVisible(self, visible):
        self.visible = visible



class _FakeArtist(Artist_3d):

    def __init__(self, *args, **kwargs):
        self.plot_count = 0
        super().__init__(*args, **kwargs)


    def _plot(self):
        self.plot_count += 1
        self._add_item(_FakeGLItem())
        self._add_bounds([[0.0, 0.0, 0.0], [0.2, 1.0, 0.1]])



class _BoundsItem3D(Diagram_Item_3D):

    def setup_artists(self):
        self._add_artist(_FakeArtist(self, getter=object()))



class TestVLMPanelArtist3D(unittest.TestCase):

    def setUp(self):
        # the GL view is created but never rendered - no real OpenGL context needed (offscreen)
        patcher = mock.patch.object(Diagram_Item_3D, "ready", True)
        patcher.start()
        self.addCleanup(patcher.stop)


    def test_mesh_and_panel_layers_are_independently_visible(self):
        artist = VLM_Panels_Artist_3d(_FakeItem3D(), lambda: None)
        mesh_item = _FakeGLItem()
        panel_item = _FakeGLItem()
        artist._mesh_item = mesh_item
        artist._panels_item = panel_item

        self.assertTrue(artist.show_mesh)
        self.assertFalse(artist.show_panels)
        artist._update_layer_visibility()
        self.assertTrue(mesh_item.visible)
        self.assertFalse(panel_item.visible)

        artist.set_show_panels(True)
        self.assertTrue(mesh_item.visible)
        self.assertTrue(panel_item.visible)

        artist.set_show_mesh(False)
        self.assertFalse(mesh_item.visible)
        self.assertTrue(panel_item.visible)


    def test_artist_plot_lifecycle_respects_item_visibility(self):
        item = _FakeItem3D()
        artist = _FakeArtist(item, getter=object())

        artist.refresh()
        self.assertEqual(artist.plot_count, 0)

        item.visible = True
        artist.refresh()
        self.assertEqual(artist.plot_count, 1)
        self.assertEqual(len(item.gl_view.items), 1)
        np.testing.assert_array_equal(artist.bounds, [[0.0, 0.0, 0.0], [0.2, 1.0, 0.1]])

        artist.plot()
        self.assertEqual(artist.plot_count, 2)
        self.assertEqual(len(item.gl_view.items), 1)

        artist.set_show(False)
        self.assertEqual(item.gl_view.items, [])
        self.assertIsNone(artist.bounds)

        artist.set_show(True)
        self.assertEqual(artist.plot_count, 3)
        self.assertEqual(len(item.gl_view.items), 1)


    def test_artist_without_data_object_does_not_plot(self):
        item = _FakeItem3D()
        item.visible = True
        artist = _FakeArtist(item, getter=lambda: None)

        artist.refresh()

        self.assertEqual(artist.plot_count, 0)


    def test_item_fits_camera_and_grid_to_artist_bounds(self):
        app = QApplication.instance() or QApplication([])
        item = _BoundsItem3D()
        artist = item._get_artist(_FakeArtist)[0]
        artist._add_bounds([[0.0, 0.0, 0.0], [0.2, 1.0, 0.1]])

        item.setup_viewRange()

        center = item.gl_view.opts['center']
        self.assertAlmostEqual(center.x(), 0.1, places=6)
        self.assertAlmostEqual(center.y(), 0.5, places=6)
        self.assertAlmostEqual(item._grid_item.spacing()[0], 0.1, places=9)
        item.gl_view.deleteLater()                       # item is not in a scene - PlotItem.close would fail
        app.processEvents()
        sip.delete(item)                                 # gc of the orphan item may crash later on


    def test_fit_distance_shows_all_corners_for_any_view_aspect(self):
        app = QApplication.instance() or QApplication([])
        item = _BoundsItem3D()
        bounds = np.array([[0.0, 0.0, 0.0], [0.2, 1.0, 0.6]])
        corners = np.array([[x, y, z] for x in bounds[:, 0] for y in bounds[:, 1] for z in bounds[:, 2]])
        center = bounds.mean(axis=0)
        elevation, azimuth, fov = 25.0, -45.0, 60.0
        el, az = np.radians(elevation), np.radians(azimuth)
        to_cam = np.array([np.cos(el) * np.cos(az), np.cos(el) * np.sin(az), np.sin(el)])
        right  = np.array([-np.sin(az), np.cos(az), 0.0])
        up     = np.cross(to_cam, right)

        for width, height in [(800, 300), (300, 800)]:
            item.gl_view.resize(width, height)
            distance = item._fit_distance(bounds, elevation, azimuth, fov)
            rel   = corners - center
            depth = distance - rel @ to_cam
            tan_h = np.tan(np.radians(fov) / 2)
            self.assertTrue(np.all(np.abs(rel @ right) / depth <= tan_h))
            self.assertTrue(np.all(np.abs(rel @ up) / depth <= tan_h * height / width))

        item.gl_view.deleteLater()
        app.processEvents()
        sip.delete(item)


    def test_grid_mesh_faces_follow_panel_corner_order(self):
        x = np.array([[0.0, 1.0], [0.0, 1.0]])
        y = np.array([[0.0, 0.0], [1.0, 1.0]])
        z = np.array([[0.0, 0.0], [0.2, 0.2]])
        p0, p1, p2, p3 = [0.0, 0.0, 0.0], [1.0, 0.0, 0.0], [1.0, 1.0, 0.2], [0.0, 1.0, 0.2]

        vertices, faces, edges = VLM_Panels_Artist_3d.mesh_arrays(x, y, z)

        np.testing.assert_array_equal(vertices, [p0, p1, p3, p2])
        np.testing.assert_array_equal(faces, [[0, 1, 3], [0, 3, 2]])
        np.testing.assert_array_equal(edges, [p0, p1, p3, p2, p0, p3, p1, p2])