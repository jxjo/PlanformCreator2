import unittest
from types import SimpleNamespace
from unittest.mock import Mock

from airfoileditor.model.polar_set import Polar_Definition
from planformcreator2.model.VLM_wing import VLM_Polar



class TestVLMBootstrapClMax(unittest.TestCase):

    def setUp(self):
        self.root_polar_def = Polar_Definition()
        self.root_polar_def.set_re(300_000.0)


    def _polar_set(self, bootstrap_polar):
        polar_set = Mock()
        polar_set.ensure_re_values = Mock(return_value=[bootstrap_polar])
        polar_set.load_or_generate_polars = Mock()
        return polar_set


    @staticmethod
    def _loaded_polar(cl_max):
        """Stub mirroring the real Polar API: max_cl returns a Polar_Point-like object (or None)."""
        max_cl_point = SimpleNamespace(cl=cl_max) if cl_max is not None else None
        return SimpleNamespace(isLoaded=True, error_occurred=False, max_cl=max_cl_point)


    def test_requests_the_root_defs_own_re(self):
        bootstrap_polar = self._loaded_polar(1.3)
        polar_set = self._polar_set(bootstrap_polar)

        VLM_Polar._bootstrap_cl_max(polar_set, self.root_polar_def)

        polar_set.ensure_re_values.assert_called_once_with(
            self.root_polar_def, [self.root_polar_def.re])


    def test_still_generating_returns_none(self):
        bootstrap_polar = SimpleNamespace(isLoaded=False, error_occurred=False, max_cl=None)
        polar_set = self._polar_set(bootstrap_polar)

        result = VLM_Polar._bootstrap_cl_max(polar_set, self.root_polar_def)

        self.assertIsNone(result)
        polar_set.load_or_generate_polars.assert_called_once_with(
            normal=True, VLM=False, only_polars=[bootstrap_polar])


    def test_error_during_generation_raises(self):
        bootstrap_polar = SimpleNamespace(
            isLoaded=True, error_occurred=True, error_reason="xfoil crashed", max_cl=None)
        polar_set = self._polar_set(bootstrap_polar)

        with self.assertRaises(ValueError) as ctx:
            VLM_Polar._bootstrap_cl_max(polar_set, self.root_polar_def)
        self.assertEqual(str(ctx.exception), "xfoil crashed")


    def test_loaded_returns_cl_max(self):
        bootstrap_polar = self._loaded_polar(1.42)
        polar_set = self._polar_set(bootstrap_polar)

        result = VLM_Polar._bootstrap_cl_max(polar_set, self.root_polar_def)

        self.assertEqual(result, 1.42)


    def test_loaded_but_invalid_cl_returns_none(self):
        """Polar.max_cl itself returns None when the cl array is empty/all-zero."""
        bootstrap_polar = self._loaded_polar(None)
        polar_set = self._polar_set(bootstrap_polar)

        result = VLM_Polar._bootstrap_cl_max(polar_set, self.root_polar_def)

        self.assertIsNone(result)


    def test_is_vlm_flag_selects_vlm_polar_generation(self):
        bootstrap_polar = self._loaded_polar(1.1)
        polar_set = self._polar_set(bootstrap_polar)

        VLM_Polar._bootstrap_cl_max(polar_set, self.root_polar_def, is_vlm=True)

        polar_set.load_or_generate_polars.assert_called_once_with(
            normal=False, VLM=True, only_polars=[bootstrap_polar])


    def test_is_vlm_requests_a_forced_transition_vlm_flagged_def(self):
        """The requested def must be flagged is_VLM_polar=True with forced transition,
        otherwise Polar_Set._load_polars' normal/VLM filter silently skips loading it."""
        bootstrap_polar = self._loaded_polar(1.1)
        polar_set = self._polar_set(bootstrap_polar)

        VLM_Polar._bootstrap_cl_max(polar_set, self.root_polar_def, is_vlm=True)

        requested_def, re_values = polar_set.ensure_re_values.call_args.args
        self.assertTrue(requested_def.is_VLM_polar)
        self.assertEqual(requested_def.xtript, Polar_Definition.XTRIP_VLM)
        self.assertEqual(requested_def.xtripb, Polar_Definition.XTRIP_VLM)
        self.assertEqual(re_values, [self.root_polar_def.re])
        self.assertFalse(self.root_polar_def.is_VLM_polar)    # the original def is left untouched
