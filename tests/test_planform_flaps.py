from types import SimpleNamespace

from planformcreator2.model.planform import Flaps


class Section:

    def __init__(self, defines_hinge: bool, flap_group: int = 1):
        self.defines_hinge = defines_hinge
        self.flap_group = flap_group
        self.is_for_panels = False


    def set_flap_group(self, flap_group: int):
        self.flap_group = flap_group


def check_and_correct(defining_indices: list[int]) -> list[Section]:
    sections = [
        Section(index in defining_indices)
        for index in range(5)
    ]
    planform = SimpleNamespace(
        wingSections=SimpleNamespace(without_for_panels=sections)
    )
    flaps = object.__new__(Flaps)
    flaps._planform = planform
    flaps._hinge_equal_ref_line = False

    flaps.check_and_correct()

    return sections


def test_hinge_break_without_definer_to_right_keeps_flap_group():
    sections = check_and_correct([0, 2])

    assert [section.flap_group for section in sections] == [1, 1, 1, 1, 1]


def test_hinge_break_with_definer_to_right_starts_new_flap_group():
    sections = check_and_correct([0, 2, 4])

    assert [section.flap_group for section in sections] == [1, 1, 2, 1, 1]
