"""
Shared real VLM_Wing test data for the VLM test suite.

A real Wing/VLM_Wing built from templates/Trapezoid.pc2 is cheap to construct
(~15ms) and exercises the whole model through its actual public API, instead of
every test file reinventing its own ad-hoc stub. Each call below builds a fresh
Wing, so tests never share mutable state (polar caches, opPoints) with each other.
"""

from pathlib import Path

from airfoileditor.model.polar_set import Polar_Definition
from planformcreator2.model.wing import Wing
from planformcreator2.model.VLM_wing import VLM_Polar, VLM_Wing


TEMPLATE_PATH = Path (__file__).resolve ().parent.parent / "templates" / "Trapezoid.pc2"

# force NeuralFoil (fast and deterministic, independent of whether Xfoil's Worker is set
# up) with "xxlarge" matching the model size the template's airfoils were pre-baked with,
# so a T1 polar at the pre-baked Re (see real_t1_polar) resolves its section polars
# immediately instead of needing fresh on-demand generation
NEURALFOIL_TEMPLATE = Polar_Definition ({"nf_model_size": "xxlarge"})


def real_vlm_wing () -> VLM_Wing:
    """ a fresh VLM_Wing built from templates/Trapezoid.pc2 """
    return Wing (str (TEMPLATE_PATH)).vlm_wing


def real_t1_polar (vlm_wing: VLM_Wing | None = None, vtas: float = 29.2) -> VLM_Polar:
    """
    A real T1 VLM_Polar at vtas [m/s], on a fresh (or given) real VLM_Wing.

    The default vtas=29.2 m/s is the root Re=400_000 at this wing's root chord - the
    airfoils' only pre-baked polar (one per section, root-Re-scaled by chord). T1 only
    resolves pre-existing matching polars (unlike T2, which generates its Re grid on
    demand), so a different vtas works for metadata-only checks but not for anything
    that triggers a real viscous-loop computation (opPoint_at/generate_polar).
    """
    vlm_wing = vlm_wing if vlm_wing is not None else real_vlm_wing ()
    return vlm_wing.polar_T1_at (vtas, NEURALFOIL_TEMPLATE)


def real_t2_polar (vlm_wing: VLM_Wing | None = None, wing_load: float = 8.0) -> VLM_Polar:
    """ a real T2 VLM_Polar at wing_load [kg/m²], on a fresh (or given) real VLM_Wing """
    vlm_wing = vlm_wing if vlm_wing is not None else real_vlm_wing ()
    return vlm_wing.polar_T2_at (wing_load, NEURALFOIL_TEMPLATE)
