import unittest
from types import SimpleNamespace

from airfoileditor.model.polar_set import (Polar_Definition, polarType, load_from_re_sqrt,
                                            q_dyn_from_load, vtas_from_q_dyn)
from planformcreator2.model.VLM_wing import VLM_Wing, VLM_Polar, VLM_OpPoint, VLM_Var



class TestVLMPolarT2WingLoad (unittest.TestCase):

    ROOT_CHORD_MM = 1000.0          # 1.0 m - a round number keeps expected values simple

    def setUp (self):
        self.vlm_wing = object.__new__ (VLM_Wing)
        self.vlm_wing._sections = [SimpleNamespace (c=self.ROOT_CHORD_MM)]


    def test_t2_wing_load_is_none_for_a_t1_polar (self):
        root_polar_def = Polar_Definition ()
        root_polar_def.set_type (polarType.T1)
        root_polar_def.set_re (400_000)

        polar = object.__new__ (VLM_Polar)
        polar.vlm_wing = self.vlm_wing
        polar._root_polar_def = root_polar_def
        polar._t2_wing_load = None

        self.assertIsNone (polar.t2_wing_load)


    def test_t2_wing_load_is_derived_from_re_sqrt_cl (self):
        root_polar_def = Polar_Definition ()
        root_polar_def.set_type (polarType.T2)
        root_polar_def.set_re (200_000)

        polar = object.__new__ (VLM_Polar)
        polar.vlm_wing = self.vlm_wing
        polar._root_polar_def = root_polar_def
        polar._t2_wing_load = None

        expected = load_from_re_sqrt (200_000, 1.0)
        self.assertAlmostEqual (polar.t2_wing_load, expected)


    def test_t2_wing_load_is_cached (self):
        root_polar_def = Polar_Definition ()
        root_polar_def.set_type (polarType.T2)
        root_polar_def.set_re (200_000)

        polar = object.__new__ (VLM_Polar)
        polar.vlm_wing = self.vlm_wing
        polar._root_polar_def = root_polar_def
        polar._t2_wing_load = None

        first  = polar.t2_wing_load
        second = polar.t2_wing_load
        self.assertEqual (first, second)


    def test_cl_level_flight_is_none_for_t2 (self):

        # is_T2 is a read-only property on the real class - exercise via a thin subclass
        class _T2Stub (VLM_Polar):
            def __init__ (self): pass
            @property
            def is_T2 (self): return True

        stub = _T2Stub ()
        self.assertIsNone (stub.cl_level_flight)



class TestVLMOpPointQDynVtas (unittest.TestCase):

    def _op_point (self, polar) -> VLM_OpPoint:
        op = object.__new__ (VLM_OpPoint)
        op.polar = polar
        op._aero_results = {}
        return op


    def test_T1_forwards_to_the_fixed_polar_level_q_dyn_and_vtas (self):
        polar = SimpleNamespace (is_T1=True, is_T2=False, q_dyn=123.4, vtas=20.0)
        op = self._op_point (polar)

        self.assertEqual (op.q_dyn, 123.4)
        self.assertEqual (op.vtas, 20.0)


    def test_T2_returns_the_seed_before_cl_has_converged (self):
        polar = SimpleNamespace (is_T1=False, is_T2=True, t2_wing_load=8.0)
        op = self._op_point (polar)

        self.assertEqual (op.q_dyn, VLM_OpPoint.T2_Q_DYN_SEED)


    def test_T2_derives_q_dyn_and_vtas_from_the_converged_cl (self):
        polar = SimpleNamespace (is_T1=False, is_T2=True, t2_wing_load=8.0)
        op = self._op_point (polar)
        op._aero_results = {VLM_Var.WING_CL: 0.5}

        expected_q_dyn = q_dyn_from_load (8.0, 0.5)
        self.assertAlmostEqual (op.q_dyn, expected_q_dyn)
        self.assertAlmostEqual (op.vtas, vtas_from_q_dyn (expected_q_dyn))


    def test_T2_falls_back_to_the_seed_for_a_non_positive_cl (self):
        # e.g. a negative-alpha opPoint outside T2's valid (positive) cl range - no real
        # velocity exists for it, so q_dyn/vtas must not go negative or crash downstream
        polar = SimpleNamespace (is_T1=False, is_T2=True, t2_wing_load=8.0)
        op = self._op_point (polar)
        op._aero_results = {VLM_Var.WING_CL: -0.03}

        self.assertEqual (op.q_dyn, VLM_OpPoint.T2_Q_DYN_SEED)
        self.assertIsNotNone (op.vtas)                   # never None - downstream math must not crash


    def test_T2_lift_equals_weight_by_construction (self):
        """ Lift = CL * q_dyn * area == wing_load * area * g - the key regression invariant """
        wing_load = 8.0
        cl        = 0.6
        wing_area = 1.3

        polar = SimpleNamespace (is_T1=False, is_T2=True, t2_wing_load=wing_load)
        op = self._op_point (polar)
        op._aero_results = {VLM_Var.WING_CL: cl}

        lift   = cl * op.q_dyn * wing_area
        weight = wing_load * wing_area * 9.81
        self.assertAlmostEqual (lift, weight, places=6)
