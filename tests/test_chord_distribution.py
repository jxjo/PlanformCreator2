"""Tests of the normalized chord distributions."""

import pytest

from planformcreator2.model.planform import N_Distrib_Bezier


@pytest.mark.parametrize ("xn", [0.0, 0.1, 0.2, 0.29, 0.3, 0.6])
def test_xn_at_with_tapered_root_line (xn):
    """xn_at is the inverse of at on a tapered straight root part and on the Bezier."""
    distrib = N_Distrib_Bezier ({"px": [0.3, 0.6, 1.0, 1.0], "py": [0.9, 0.85, 0.6, 0.1]})

    cn = distrib.at (xn, fast=False)

    assert distrib.xn_at (cn, fast=False) == pytest.approx (xn, abs=1e-4)


def test_xn_at_with_horizontal_root_line ():
    """A root part with constant chord returns the start of the Bezier."""
    distrib = N_Distrib_Bezier ({"px": [0.3, 0.6, 1.0, 1.0], "py": [1.0, 1.0, 0.6, 0.1]})

    assert distrib.xn_at (1.0, fast=False) == pytest.approx (0.3, abs=1e-2)
