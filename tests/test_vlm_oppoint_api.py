"""
Tests for VLM_OpPoint's public API: q_dyn, vtas (T1 fixed; T2 derived from converged cl).
"""

import unittest

from airfoileditor.model.polar_set import q_dyn_from_load, vtas_from_q_dyn
from planformcreator2.model.VLM_wing import VLM_OpPoint, VLM_Var

from vlm_fixtures import real_t1_polar, real_t2_polar



class TestVLMOpPointApi (unittest.TestCase):

    def _t2_op_point (self, wing_cl, wing_load=8.0):
        """ a real T2 VLM_OpPoint with a precisely controlled converged WING_CL -
        no real alpha can be chosen to hit an exact cl value, so this is the one place
        that still needs direct construction; the polar itself is real, not a stub """
        polar = real_t2_polar (wing_load=wing_load)
        op = object.__new__ (VLM_OpPoint)
        op.polar = polar
        op._aero_results = {} if wing_cl is None else {VLM_Var.WING_CL: wing_cl}
        return op


    def test_T1_q_dyn_and_vtas_forward_to_the_fixed_polar_level_value (self):
        polar = real_t1_polar ()                             # default vtas matches a pre-baked polar
        op = polar.opPoint_at (2.0)

        self.assertEqual (op.q_dyn, polar.q_dyn)
        self.assertEqual (op.vtas, polar.vtas)


    def test_T2_returns_the_seed_before_cl_has_converged (self):
        op = self._t2_op_point (wing_cl=None)

        self.assertEqual (op.q_dyn, VLM_OpPoint.T2_Q_DYN_SEED)


    def test_T2_derives_q_dyn_and_vtas_from_the_converged_cl (self):
        op = self._t2_op_point (wing_cl=0.5, wing_load=8.0)

        expected_q_dyn = q_dyn_from_load (op.polar.t2_wing_load, 0.5)
        self.assertAlmostEqual (op.q_dyn, expected_q_dyn)
        self.assertAlmostEqual (op.vtas, vtas_from_q_dyn (expected_q_dyn))


    def test_T2_falls_back_to_the_seed_for_a_non_positive_cl (self):
        # e.g. a negative-alpha opPoint outside T2's valid (positive) cl range - no real
        # velocity exists for it, so q_dyn/vtas must not go negative or crash downstream
        op = self._t2_op_point (wing_cl=-0.03)

        self.assertEqual (op.q_dyn, VLM_OpPoint.T2_Q_DYN_SEED)
        self.assertIsNotNone (op.vtas)                   # never None - downstream math must not crash


    def test_T2_lift_equals_weight_by_construction (self):
        """ Lift = CL * q_dyn * area == wing_load * area * g - the key regression invariant """
        op = self._t2_op_point (wing_cl=0.6, wing_load=8.0)
        wing_area = op.polar.vlm_wing.wing_area

        lift   = 0.6 * op.q_dyn * wing_area
        weight = op.polar.t2_wing_load * wing_area * 9.81
        self.assertAlmostEqual (lift, weight, places=6)
