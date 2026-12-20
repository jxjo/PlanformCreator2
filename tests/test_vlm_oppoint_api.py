"""
Tests for VLM_OpPoint's public API: q_dyn, vtas (T1 fixed; T2 derived from converged cl).
"""

import unittest
from unittest.mock import Mock

import numpy as np
from airfoileditor.model.polar_set import q_dyn_from_load, vtas_from_q_dyn
from planformcreator2.model.VLM_wing import VLM_OpPoint, VLM_Var, _VLM_Lift_Solution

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
        self.assertTrue (np.isnan (op.aero_results[VLM_Var.WING_V_Z]))       # vertical velocity is T2 only


    def test_stripes_alpha_adds_local_twist_to_wing_alpha (self):
        op = object.__new__ (VLM_OpPoint)
        op.alpha = 3.0
        op.polar = Mock ()
        op.polar.vlm_wing.stripes_twist = np.array ([0.0, -1.5, 2.0])

        np.testing.assert_allclose (op.stripes_alpha, [3.0, 1.5, 5.0])


    def test_downwash_uses_twisted_stripe_alpha (self):
        op = object.__new__ (VLM_OpPoint)
        op.alpha = 3.0
        op.polar = Mock ()
        op.polar.vlm_wing.stripes_twist = np.array ([0.0, -1.5, 2.0])
        op.polar.vlm_wing.nx_panels = 2

        downwash = op._calc_downwash (np.array ([1.0, 1.0, 1.0]))

        np.testing.assert_allclose (
            downwash, np.repeat (np.radians ([2.0, 0.5, 4.0]), 2))


    def test_T2_has_no_q_dyn_before_cl_has_converged (self):
        op = self._t2_op_point (wing_cl=None)

        self.assertIsNone (op.q_dyn)
        self.assertIsNone (op.vtas)


    def test_T2_derives_q_dyn_and_vtas_from_the_converged_cl (self):
        op = self._t2_op_point (wing_cl=0.5, wing_load=8.0)

        expected_q_dyn = q_dyn_from_load (op.polar.t2_wing_load, 0.5)
        self.assertAlmostEqual (op.q_dyn, expected_q_dyn)
        self.assertAlmostEqual (op.vtas, vtas_from_q_dyn (expected_q_dyn))


    def test_T2_has_no_q_dyn_for_a_non_positive_cl (self):
        op = self._t2_op_point (wing_cl=-0.03)

        self.assertIsNone (op.q_dyn)
        self.assertIsNone (op.vtas)


    def test_T2_lift_equals_weight_by_construction (self):
        """ Lift = CL * q_dyn * area == wing_load * area * g - the key regression invariant """
        op = self._t2_op_point (wing_cl=0.6, wing_load=8.0)
        wing_area = op.polar.vlm_wing.wing_area_projected

        lift   = 0.6 * op.q_dyn * wing_area
        weight = op.polar.t2_wing_load * wing_area * 9.81
        self.assertAlmostEqual (lift, weight, places=6)


    def test_T2_aero_results_are_dimensionalized_after_convergence (self):
        """The persisted T2 values use converged q_dyn, not solver seed values."""
        op = self._t2_op_point (wing_cl=None, wing_load=8.0)
        op._cl_max_reached = False
        op._has_vlm_error = False
        op._cp = None
        op.alpha = 2.0

        seed_results = {
            VLM_Var.WING_CL: 0.6,
            VLM_Var.LIFT_SPAN: np.ones (2),
            VLM_Var.CL_VLM: np.ones (2) * 0.6,
            VLM_Var.CL: np.ones (2) * 0.6,
        }
        op._viscous_loop = Mock (return_value=_VLM_Lift_Solution (
            seed_results, seed_results[VLM_Var.CL_VLM], np.ones (2), 1))
        op.polar._build_airfoil_polar_stripes = Mock (return_value=[])
        op._calc_drag = Mock (return_value={VLM_Var.WING_CD: 0.08})
        op._calc_moment = Mock (return_value={})

        results = op.aero_results

        self.assertAlmostEqual (
            results[VLM_Var.WING_VTAS],
            round (vtas_from_q_dyn (q_dyn_from_load (op.polar.t2_wing_load, 0.6)), 2))
        self.assertAlmostEqual (
            results[VLM_Var.WING_V_Z], -op.vtas * 0.08 / np.sqrt (0.6**2 + 0.08**2))
        self.assertAlmostEqual (
            results[VLM_Var.WING_LIFT],
            op.polar.t2_wing_load * op.wing.wing_area_projected * 9.81)
        np.testing.assert_allclose (results[VLM_Var.LIFT_SPAN],
                                    np.full (2, q_dyn_from_load (op.polar.t2_wing_load, 0.6)))
