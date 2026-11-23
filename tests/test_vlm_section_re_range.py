import unittest
import math

from airfoileditor.model.polar_set import Polar_Definition
from planformcreator2.model.VLM_wing import VLM_Polar



class TestVLMSectionReRange(unittest.TestCase):

    def test_t1_range_is_the_fixed_section_re(self):
        root = Polar_Definition()
        root.set_re(400_000.0)

        re_lower, re_upper = VLM_Polar._section_re_range(root, 0.4, cl_max=1.3)

        self.assertEqual(re_lower, re_upper)
        self.assertEqual(re_lower, 160_000.0)


    def test_t2_root_range_is_bounded_by_cl_max_and_cl_min(self):
        root = Polar_Definition({"type": "T2", "re": 500_000.0})

        re_lower, re_upper = VLM_Polar._section_re_range(root, 1.0, cl_max=1.3)

        self.assertAlmostEqual(re_lower, 500_000.0 / math.sqrt(1.3))
        self.assertAlmostEqual(re_upper, 500_000.0 / math.sqrt(0.05))
        self.assertLess(re_lower, re_upper)


    def test_t2_range_scales_linearly_with_section_chord(self):
        root = Polar_Definition({"type": "T2", "re": 500_000.0})

        root_lower, root_upper = VLM_Polar._section_re_range(root, 1.0, cl_max=1.3)
        tip_lower, tip_upper = VLM_Polar._section_re_range(root, 0.4, cl_max=1.3)

        self.assertAlmostEqual(tip_lower, 0.4 * root_lower)
        self.assertAlmostEqual(tip_upper, 0.4 * root_upper)


    def test_t2_custom_cl_min_floor_is_honored(self):
        root = Polar_Definition({"type": "T2", "re": 500_000.0})

        re_lower, re_upper = VLM_Polar._section_re_range(root, 1.0, cl_max=1.3, cl_min=0.1)

        self.assertAlmostEqual(re_upper, 500_000.0 / math.sqrt(0.1))


    def test_t2_default_cl_min_matches_polar_definition_floor(self):
        root = Polar_Definition({"type": "T2", "re": 500_000.0})

        _, re_upper_default = VLM_Polar._section_re_range(root, 1.0, cl_max=1.3)
        self.assertAlmostEqual(re_upper_default, 500_000.0 / math.sqrt(Polar_Definition.VAL_RANGE_CL_T2[0]))
