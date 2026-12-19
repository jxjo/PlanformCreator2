import struct
import tempfile
import unittest
from pathlib import Path

import numpy as np

from planformcreator2.model.wing import Wing
from planformcreator2.model.wing_exports import Exporter_STL

from vlm_fixtures import TEMPLATE_PATH


def read_stl(path: Path) -> np.ndarray:
    """Return the vertices of a binary STL as array (n, 3, 3)."""

    raw = path.read_bytes()
    n   = struct.unpack("<I", raw[80:84])[0]
    assert len(raw) == 84 + 50 * n
    record = np.dtype([("normal", "<f4", 3), ("vertices", "<f4", (3, 3)), ("attribute", "<u2")])
    return np.frombuffer(raw, dtype=record, offset=84)["vertices"]


class ExporterSTLTests(unittest.TestCase):

    def export(self, **options) -> np.ndarray:
        wing = Wing(str(TEMPLATE_PATH))
        with tempfile.TemporaryDirectory() as tmp:
            exporter = Exporter_STL(wing, {"export_dir": tmp, **options})
            n = exporter.do_it("wing.stl")
            vertices = read_stl(Path(tmp) / "wing.stl")
        self.assertEqual(n, len(vertices))
        return vertices

    def test_full_wing_is_symmetric_and_larger_than_half(self):
        half = self.export(full_wing=False)
        full = self.export(full_wing=True)
        self.assertGreater(len(full), len(half))
        self.assertGreaterEqual(half[..., 1].min(), -1e-3)
        self.assertAlmostEqual(full[..., 1].min(), -full[..., 1].max(), delta=1e-2)

    def test_unit_scaling(self):
        mm   = self.export(unit="mm", full_wing=False)
        inch = self.export(unit="inch", full_wing=False)
        self.assertAlmostEqual(mm[..., 1].max() / inch[..., 1].max(), 25.4, places=3)

    def test_full_wing_is_two_closed_shells_moved_apart_by_fuselage(self):
        wing = Wing(str(TEMPLATE_PATH))
        n_half = len(wing.wing_3d.faces)
        vertices, faces = wing.wing_3d.shells(fuselage_width=0.08)

        self.assertEqual(len(faces), 2 * n_half)
        self.assertEqual(faces[:n_half].max() + 1, len(vertices) // 2)   # right shell uses only its own vertices
        self.assertEqual(faces[n_half:].min(), len(vertices) // 2)       # left shell uses only its own vertices

        edges   = np.concatenate([faces[:, [0, 1]], faces[:, [1, 2]], faces[:, [2, 0]]])
        edges   = edges[edges[:, 0] != edges[:, 1]]
        forward = {tuple(e) for e in edges}
        self.assertEqual(len(forward), len(edges))                       # no edge used twice in the same direction
        self.assertTrue(all((b, a) in forward for a, b in forward))      # every edge has its opposite - closed

        right = vertices[:len(vertices) // 2, 1]
        left  = vertices[len(vertices) // 2:, 1]
        self.assertAlmostEqual(right.min(), 0.04, places=6)
        self.assertAlmostEqual(left.max(), -0.04, places=6)

    def test_fuselage_option_needs_full_wing(self):
        wing = Wing(str(TEMPLATE_PATH))
        wing.set_fuselage_width(80.0)
        exporter = Exporter_STL(wing, {"full_wing": True, "fuselage": True})
        self.assertEqual(exporter.fuselage_width, 80.0)
        exporter.set_full_wing(False)
        self.assertEqual(exporter.fuselage_width, 0.0)

    def test_fine_mesh_has_more_triangles(self):
        self.assertGreater(len(self.export(fine_mesh=True)), len(self.export(fine_mesh=False)))


if __name__ == "__main__":
    unittest.main()
