import shutil
import xml.etree.ElementTree as ET
from pathlib import Path

import pytest

from planformcreator2.model.wing import Wing
from planformcreator2.model.wing_exports import Exporter_Flow5, Exporter_FLZ, Exporter_Xflr5

TEMPLATES = Path(__file__).parent.parent / "templates"


@pytest.mark.parametrize("exporter_class", [Exporter_Xflr5, Exporter_Flow5])
def test_sections_export_inherited_dihedral_and_interpolated_twist(tmp_path, exporter_class):
    shutil.copy(TEMPLATES / "Trapezoid.pc2", tmp_path)
    shutil.copytree(TEMPLATES / "Trapezoid_airfoils", tmp_path / "Trapezoid_airfoils")
    wing = Wing(str(tmp_path / "Trapezoid.pc2"))

    sections = wing.planform.wingSections
    sections[0].set_dihedral(5.0)
    sections[-1].set_twist(-3.0)

    exporter = exporter_class(wing, wing.planform_mesh)
    exporter.do_it()

    root = ET.parse(Path(exporter.export_dir_abs) / exporter.export_filename).getroot()
    values = [(float(s.find("Dihedral").text), float(s.find("Twist").text))
              for s in root.iter("Section")]

    # middle section inherits dihedral of root and interpolates twist
    assert values == [(5.0, 0.0), (5.0, -1.5), (0.0, -3.0)]


def test_flz_segments_export_dihedral_and_twist(tmp_path):
    shutil.copy(TEMPLATES / "Trapezoid.pc2", tmp_path)
    shutil.copytree(TEMPLATES / "Trapezoid_airfoils", tmp_path / "Trapezoid_airfoils")
    wing = Wing(str(tmp_path / "Trapezoid.pc2"))

    sections = wing.planform.wingSections
    sections[0].set_dihedral(5.0)
    sections[1].set_dihedral(8.0)
    sections[-1].set_twist(-3.0)

    exporter = Exporter_FLZ(wing, wing.planform_mesh)
    exporter.do_it()

    text = (Path(exporter.export_dir_abs) / exporter.flz_filename).read_text()
    dihedrals = [float(line.split("=")[1]) for line in text.splitlines() if line.startswith("V-FORM_WINKEL=")]
    twists    = [float(line.split("=")[1]) for line in text.splitlines() if line.startswith("VERWINDUNGSWINKEL=")]

    # segments from left tip to right tip - symmetric values on both half wings
    assert dihedrals == [8.0, 5.0, 5.0, 8.0]
    assert twists    == [-3.0, -1.5, -1.5, -3.0]
