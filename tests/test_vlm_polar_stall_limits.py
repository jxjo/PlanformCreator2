import unittest
from types import SimpleNamespace

import numpy as np

from planformcreator2.model.VLM_wing import VLM_Polar


class TestVLMPolarStallLimits(unittest.TestCase):
    """The stall limit must be valid for the VLM polar (lift) and the normal polar (drag, moment)."""

    def make_polar(self):
        def stripes(cl_max, cl_min):
            return [SimpleNamespace(cl_max=mx, cl_min=mn) for mx, mn in zip(cl_max, cl_min)]

        polar = object.__new__(VLM_Polar)
        polar._cl_max_stripes = None
        polar._cl_min_stripes = None
        polar._airfoil_polar_stripes = stripes([1.20, 1.00, 1.10], [-0.5, -0.4, -0.3])
        polar._airfoil_polar_stripes_normal = stripes([1.22, 0.97, 1.10], [-0.6, -0.3, -0.35])
        return polar

    def test_cl_max_is_lower_of_both_polars(self):
        np.testing.assert_allclose(self.make_polar().seed_cl_max_stripes, [1.20, 0.97, 1.10])

    def test_cl_min_is_higher_of_both_polars(self):
        np.testing.assert_allclose(self.make_polar().seed_cl_min_stripes, [-0.5, -0.3, -0.3])


if __name__ == "__main__":
    unittest.main()
