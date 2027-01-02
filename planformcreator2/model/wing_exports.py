#!/usr/bin/env python
# -*- coding: utf-8 -*-

"""  

Handle export of airfoils to file 

"""

import logging
import io
import numpy as np
import shutil
from pathlib                import Path

from copy                   import deepcopy
from typing                 import TextIO, Callable, override
from datetime               import datetime, date
from math                   import atan, pi, isclose


import xml.etree.ElementTree as ET                              # Xflr5 xml handling

from airfoileditor.base.spline            import Bezier
from airfoileditor.base.common_utils      import fromDict, toDict
from airfoileditor.base.dxf_artist        import Dxf_Artist, Cad_Line, Cad_PolyLine, Cad_FitSpline, Cad_Spline, Cad_Text, TextAlign
from airfoileditor.model.airfoil          import Airfoil, GEO_SPLINE, Flap_Definition
from airfoileditor.model.airfoil_exports  import Dxf_Airfoil_Artist

from .wing                                import Wing
from .wing_3d                             import Wing_3d
from .wing_solid                          import Wing_Solid, TE_GAP, X_BLEND
from .planform                            import Planform, WingSection, WingSections, Flap
from planformcreator2.model.planform_mesh import Mesh_Strategy_Trapezoidal, Planform_Mesh

logger = logging.getLogger(__name__)
# logger.setLevel(logging.DEBUG)

# ---- Typing -------------------------------------

type Array      = list[float]
type Polyline   = tuple[Array, Array]
type Polylines  = tuple[Array, Array, Array]
class Exporter_Abstract:  
    """ 
    Abstract base class for export classes 
    """

    EXPORT_DIR_SUFFIX = "_exported"


    def __init__(self, wing : Wing, dataDict: dict = None):
 
        self._wing              = wing
        self._working_dir       = wing.workingDir_path
        self._export_dir        = fromDict (dataDict, "export_dir", None)
        self._clear_export_dir  = False

        # optional slave exporter for airfoils

        if isinstance (self, Exporter_Airfoils):
            self._exporter_airfoils = None              
        else:
            self._exporter_airfoils = Exporter_Airfoils (wing,
                            dataDict=dataDict,
                            export_dir_fn= lambda : self.export_dir)

    @property
    def wing (self) -> Wing:
        return self._wing

    @property
    def planform (self) -> Planform: 
        return self.wing.planform

    @property
    def export_dir_default(self):
        """the default directory for self export - path is relative to current """
        return self.wing.parm_path.stem + self.EXPORT_DIR_SUFFIX


    @property
    def export_dir(self):
        """the directory for self export - path is relative to current or absolute """

        if self._export_dir is None or self._export_dir.strip() == "":
            return self.export_dir_default
        else:
            return self._export_dir
    
    def set_export_dir(self, newStr): 
        if newStr is None:
            export_dir = None
        else:
            working_dir = self._working_dir
            export_path = Path(newStr)
            if not export_path.is_absolute():
                export_path = working_dir / export_path
            export_path = export_path.resolve(strict=False)

            try:
                export_dir = str(export_path.relative_to(working_dir))
            except ValueError:
                export_dir = str(export_path)

        if export_dir != self.export_dir_default:
            self._export_dir = export_dir
        else:
            self._export_dir = None

    @property
    def export_dir_abs(self):
        """the directory for dxf export including current dir """
        export_dir = self.export_dir
        export_path = Path(export_dir)
        if not export_path.is_absolute():
            export_path = self._working_dir / export_path
        return str(export_path.resolve(strict=False))


    @property
    def exporter_airfoils (self) -> 'Exporter_Airfoils':
        """ returns exporter managing airfoils export"""
        return self._exporter_airfoils


    @property
    def clear_export_dir(self) -> bool: return self._clear_export_dir
    def set_clear_export_dir(self, aBool): self._clear_export_dir = aBool


    def _ensure_export_dir(self):
        """ ensure that export directory exists """

        # optionally clear export directory
        export_dir = Path(self.export_dir_abs)
        if self.clear_export_dir and export_dir.is_dir():
            shutil.rmtree(export_dir, ignore_errors=True)

        # if necessary create directory 
        export_dir.mkdir(parents=True, exist_ok=True)


# -----------------------------------------------------------------------------------


class Exporter_Airfoils (Exporter_Abstract):
    """ 
    Handle export of the current airfoils of wing to a subdirectory
    """

    EXPORT_DIR_SUFFIX = "_airfoils_exported"

    def __init__(self, wing : Wing, 
                 dataDict : dict = None,                        # initial data dict
                 export_dir_fn : Callable | None = None         # alternate function to get export dir
                 ):
        super().__init__(wing, dataDict=dataDict)
 
        self._export_dir_fn     = export_dir_fn if callable(export_dir_fn) else None
        self._te_gap_mm         = fromDict (dataDict, "te_gap_mm", 0.5)
        self._set_flap          = fromDict (dataDict, "set_flap", False)
        self._flap_angle        = fromDict (dataDict, "flap_angle", 3.0)
        self._use_nick_name     = fromDict (dataDict, "use_nick_name", self.wing.airfoil_use_nick)    


    def _as_dict (self) -> dict:
        """ returns a data dict with the parameters of self"""

        d = {}
        # Convert to forward slashes for cross-platform storage
        export_dir = Path(self._export_dir).as_posix() if self._export_dir else None
        toDict (d, "export_dir",        export_dir) 

        if self.adapt_te_gap:
            toDict (d, "te_gap_mm",         self._te_gap_mm) 

        toDict (d, "set_flap",          self._set_flap) 
        if self._set_flap:  
            toDict (d, "flap_angle",        self._flap_angle) 
            
        toDict (d, "use_nick_name",     self._use_nick_name)

        return d


    def _export_airfoil (self, 
                     airfoil_org : Airfoil,
                     pathName : str|None = None, 
                     fileName : str|None = None, 
                     name :str|None = None, 
                     te_gap : float|None = None, 
                     flap_def  = None) -> 'Airfoil':
        """
        Write a copy of airfoil_org to pathName and fileName with new name.
        airfoil_org remains with its current values.
        Optionally a new te_gap or an flap_def may be defined for the exported airfoil

        Args: 
            pathName:   -optional- new directory for the airfoil
            fileName:   -optional- new file name
            name:       -optional- new airfoil name
            te_gap:     -optional- new TE gap in x,y coordinates
            flap_def:   -optional- flap definition to be applied

        Returns: 
            copied and saved new airfoil
        """        

        # (new) airfoils name  if not provided
        if not name and fileName:
            name = Path(fileName).stem                      # cut '.dat'

        # (new) airfoils fileName if not provided
        if fileName is None:
            fileName = airfoil_org.fileName

        # create dir if not exist - build airfoil filename
        if pathName: 
            pathName_path = Path(pathName)
            if not pathName_path.is_absolute():
                pathName_path = Path(airfoil_org.workingDir) / pathName_path
            if not pathName_path.is_dir():
                pathName_path.mkdir()
        else: 
            pathName = airfoil_org.pathName

        # create new airfoil 
        if not airfoil_org.isLoaded: airfoil_org.load()

        airfoil = airfoil_org.asCopy (name=name, pathFileName=str(Path(pathName) / fileName))

        # apply modifications
        if flap_def is not None or te_gap is not None: 

            if te_gap is not None: 
                airfoil.geo.set_te_gap (te_gap)

            if flap_def is not None:
                airfoil.do_flap (flap_def=flap_def)

            # build new airfoil name 
            mods = airfoil.geo.modifications_as_label
            airfoil.set_name (f"{airfoil._name_org}{mods}")
            # build new airfoil fileName
            airfoil.set_fileName (airfoil._fileName_org)            # reset to original if possible
            airfoil._set_name_postfix (mods)                        # add te_gap modification label to fileName

        # save it to file 
        airfoil.save ()

        return airfoil


    @override
    @property
    def export_dir(self):
        """the directory for self export - path is relative to current or absolute """

        if self._export_dir_fn is not None:
            return self._export_dir_fn()
        else:
            return super().export_dir

    @override
    @property
    def exporter_airfoils (self) -> 'Exporter_Airfoils':
        """ overridden - avoid circular reference """
        return None


    @property
    def _chord_root (self) -> float: 
        return self.planform.chord_root

    @property
    def use_nick_name(self) -> bool: return self._use_nick_name
    def set_use_nick_name(self, aBool): self._use_nick_name = aBool

    @property
    def adapt_te_gap(self) -> bool:
        return self._te_gap_mm is not None 

    def set_adapt_te_gap(self, aBool: bool):
        if aBool:
            if self._te_gap_mm is None:
                self._te_gap_mm = 0.5
        else:
            self._te_gap_mm = None

    @property
    def te_gap_mm(self) -> float: return self._te_gap_mm
    def set_te_gap_mm(self, aVal): 
        self._te_gap_mm = aVal

    @property
    def set_flap(self) -> bool: return self._set_flap
    def set_set_flap(self, aBool): self._set_flap = aBool

    @property
    def flap_angle(self) -> float: 
        return self._flap_angle if self.set_flap else 0.0
    def set_flap_angle(self, aVal : float): 
        self._flap_angle = aVal
    

    def do_it (self, without_for_panels = True): 
        """ 
        Export to the directory defined in self parameters.
        
        Args:
            without_for_panels:  only 'real' sections (not the one for paneling) will be taken 
        Returns:
            n_airfoils: number of airfoil which were exported  
        """

        self._ensure_export_dir()

        # ensure all airfoils are up to date and splined (quality) 

        self.planform.wingSections.do_strak (geometry_class=GEO_SPLINE)          

        # take either all sections or only those without for paneling  

        fileNames = set()
        sections  = self.planform.wingSections.without_for_panels if without_for_panels else self.planform.wingSections

        for section in sections:
            
            airfoil = self.do_section (section)

            fileNames.add (airfoil.fileName) 

        n_airfoils = len (fileNames)
        logger.info (f"{n_airfoils} Airfoils written to '{self.export_dir_abs}'") 

        return n_airfoils


    def do_section (self, section : WingSection) -> Airfoil: 
        """ 
        Export airfoil of a single wing section as defined in self parameters.
            Returns the copied and saved airfoil.
        """

        if self.use_nick_name and section.airfoil_nick_name: 
            new_fileName = section.airfoil_nick_name + section.airfoil.fileName_ext
            new_name     = section.airfoil_nick_name                # for export name equals nick name
        else: 
            new_fileName = None
            new_name     = section.airfoil.fileName_stem            # for export name equals fileName_stem
        
        if self.adapt_te_gap:                                       # te gap in mm? if yes scale it to normed
            te_gap = self.te_gap_mm / (section.cn * self._chord_root)
        else: 
            te_gap = None

        if self.set_flap and self.flap_angle:                       # flap angle? prepare flapping
            flap_def = Flap_Definition()
            flap_def.set_flap_angle(self.flap_angle)
            flap_def.set_x_flap (section.hinge_cn)                  # hinge pos in normed chord
        else:
            flap_def = None

        airfoil = self._export_airfoil (section.airfoil, 
                                        pathName = self.export_dir_abs, fileName = new_fileName, name=new_name,
                                        te_gap = te_gap, flap_def = flap_def)

        logger.debug (f"Airfoil {airfoil.fileName} written to {self.export_dir_abs}") 

        return airfoil

    @property
    def airfoils_issues (self) -> dict[str, list[str]]:
        """ 
        Returns a dict with airfoil file names as keys and a list of 
        geometry/curvature issues as values.
        Only airfoils with issues are included in the dict.
        """
        issues = {}
        for section in self.planform.wingSections.without_for_panels:
            if not section.airfoil.isBlendAirfoil:
                airfoil_issues = section.airfoil.geo.assess_quality()
                if airfoil_issues:
                    issues[section.airfoil.fileName] = airfoil_issues
        return issues

    @property
    def is_airfoils_quality_good(self) -> bool:
        """ 
        Returns True if all airfoils have good quality, False otherwise.
        """
        return not self.airfoils_issues



class Exporter_Xflr5 (Exporter_Abstract):
    """ 
    Handle export of a paneled planform to an Xflr5 xml file   
    """

    EXPORT_DIR_SUFFIX = "_xflr5"

    distrib_name_map ={}
    distrib_name_map ["uniform"] = "UNIFORM"
    distrib_name_map ["-sine"]   = "INVERSE SINE"
    distrib_name_map ["sine"]    = "SINE"
    distrib_name_map ["cosine"]  = "COSINE"

    def __init__(self, wing: Wing, planform_mesh : Planform_Mesh, dataDict: dict = None):
        super().__init__(wing, dataDict=dataDict)

        self._planform_mesh  = planform_mesh


    @property
    def trapezoidal_mesh (self) -> Mesh_Strategy_Trapezoidal:
        """Return the section-wise mesh used by XML exports."""
        return self._planform_mesh.strategy_trapezoidal


    def _as_dict (self) -> dict:
        """ returns a data dict with the parameters of self"""

        d = self.exporter_airfoils._as_dict()
        # Convert to forward slashes for cross-platform storage
        export_dir = Path(self._export_dir).as_posix() if self._export_dir else None
        toDict (d, "export_dir", export_dir)
        return d
    

    @property
    def wingSections_reduced (self) -> list[WingSection]:
        return self.trapezoidal_mesh.wingSections_mesh

    @property
    def xflr5_filename(self): 
        """Return the default XFLR5 wing filename."""
        return self._wing.parm_path.stem + '_wing.xml'


    @property
    def export_filename (self) -> str:
        """Return the default XML filename."""
        return self.xflr5_filename


    def _xml_template (self) -> ET.ElementTree:
        """Return the XML template for this export format."""
        with Exporter_Xflr5.Xflr5_template().get_template_wing() as template:
            return ET.parse(template)


    def _write_xml (self, tree: ET.ElementTree, path: Path):
        """Write the XML tree in the format expected by XFLR5."""
        tree.write(path)


    def do_it (self, filename: str | None = None):
        """ 
        Main entry: start the export to the file defined in parameters.
        Airfoils will also be copied into the export directory.

        Returns:
            n_airfoils : number of airfoils written 
        """

        self._ensure_export_dir()

        self._planform_mesh.create_mesh (self.trapezoidal_mesh)

        # ensure all airfoils are up to date and splined (quality) 

        self.planform.wingSections.do_strak (geometry_class=GEO_SPLINE)    

        # settings for airfoils export

        self.exporter_airfoils.set_adapt_te_gap (False)     # ensure no TE gap adaptation

        # export wing 

        n_airfoils =self.export_wing (filename=filename)

        filename = filename if filename is not None else self.export_filename
        logger.info (f"{filename} and {n_airfoils} airfoils written")

        return n_airfoils


    def export_wing (self, filename: str | None = None) -> int:
        """ 
        Create and write XML file for the wing and export airfoils too

        Returns:
            n_airfoils : number of airfoils written
        """

        targetDir = self.export_dir_abs
        filename = filename if filename is not None else self.export_filename
        pathFileName = Path(targetDir) / filename

        airfoilNames = set()                                    # set of all airfoil names exported

        tree = self._xml_template()
        root = tree.getroot()

        wingXml = root.find('.//wing')
        if wingXml is None:
            raise ValueError ("wing not found in xml-template")

        planeNameXml = root.find('./Plane/Name')
        if planeNameXml is not None:
            planeNameXml.text = self._wing.name

        # wing name
        for nameXml in wingXml.iter('Name'):
            nameXml.text = self._wing.name
        for descriptionXml in wingXml.iter('Description'):
            descriptionXml.text = "Created by PlanformCreator2"

        sectionsTemplateXml = wingXml.find('Sections')
        if sectionsTemplateXml is None:
            raise ValueError ("sections not found in xml-template")
        sectionTemplateXml = sectionsTemplateXml.find('Section')
        if sectionTemplateXml is None:
            raise ValueError ("section not found in xml-template")

        sectionsXml = deepcopy(sectionsTemplateXml)
        for sectionXml in sectionsXml.findall('Section'):
            sectionsXml.remove(sectionXml)
        wingXml.remove(sectionsTemplateXml)

        # write the new section-data to the wing
        section : WingSection

        # get section yPos and chord from paneled planform as tip could be cutted 
        #
        # ! x and y are swapped !
        #

        for iSec, section in enumerate(self.wingSections_reduced):
            # copy the template
            newSectionXml = deepcopy(sectionTemplateXml)

            # transform to planform coordinates
            section_line_x, section_line_y = section.line() 
            section_x  = section_line_x[0]    
            section_c  = section_line_y[1] - section_line_y[0]
            section_le = section_line_y[0]

            # x
            for x_number_of_panels in newSectionXml.iter('x_number_of_panels'):
                x_number_of_panels.text = str(self.trapezoidal_mesh.wx_panels)
            for x_panel_distribution in newSectionXml.iter('x_panel_distribution'):
                xml_dist = self.distrib_name_map[self.trapezoidal_mesh.wx_dist]
                x_panel_distribution.text = xml_dist

            # y
            for y_number_of_panels in newSectionXml.iter('y_number_of_panels'):
                y_number_of_panels.text = str(self.trapezoidal_mesh.ny_panels_of_section (iSec))
            for y_panel_distribution in newSectionXml.iter('y_panel_distribution'):
                xml_dist = self.distrib_name_map[self.trapezoidal_mesh.wy_dist]
                y_panel_distribution.text = xml_dist

            for yPosition in newSectionXml.iter('y_position'):
                yPosition.text = f"{section_x:.2f}"

            for chord in newSectionXml.iter('Chord'):
                chord.text = f"{section_c:.2f}" 

            for xOffset in newSectionXml.iter('xOffset'):
                xOffset.text = f"{section_le:.2f}"  

            # Xflr5: each section defines its values - write inherited / interpolated ones
            for dihedral in newSectionXml.iter('Dihedral'):
                dihedral.text = f"{section.dihedral:.2f}"

            for twist in newSectionXml.iter('Twist'):
                twist.text = f"{section.twist:.2f}"

            # export airfoil - use nick name? 
            #   Xflr5 uses always the airfoil name - not the file name to identify airfoils

            airfoil = self.exporter_airfoils.do_section (section)
                
            for foilName in newSectionXml.iter('Left_Side_FoilName'):
                foilName.text = airfoil.name

            for foilName in newSectionXml.iter('Right_Side_FoilName'):
                foilName.text = airfoil.name

            airfoilNames.add (airfoil.name)

            # add the new section to the tree
            sectionsXml.append(newSectionXml)
        
        wingXml.append(sectionsXml)

        self._write_xml(tree, pathFileName)

        return len (airfoilNames)


    class Xflr5_template ():
        """ A xflr5 template to use for export"""

        def get_template_wing (self) -> io.StringIO:
            """ returns the template file object as a string file"""

            templateFile = io.StringIO()
            templateFile.write (
    """<?xml version="1.0" encoding="UTF-8"?>
    <!DOCTYPE explane>
    <explane version="1.0">
        <Units>
            <length_unit_to_meter>0.001</length_unit_to_meter>
            <mass_unit_to_kg>0.001</mass_unit_to_kg>
        </Units>
        <wing>
            <Name>Main Wing</Name>
            <Type>MAINWING</Type>
            <Color>
                <red>255</red>
                <green>255</green>
                <blue>127</blue>
                <alpha>255</alpha>
            </Color>
            <Description></Description>
            <Position>          0,           0,           0</Position>
            <Tilt_angle>  0.000</Tilt_angle>
            <Symetric>true</Symetric>
            <isFin>false</isFin>
            <isDoubleFin>false</isDoubleFin>
            <isSymFin>false</isSymFin>
            <Inertia>
                <Volume_Mass>  2.500</Volume_Mass>
            </Inertia>
            <Sections>
                <Section>
                    <y_position>  0.000000</y_position>
                    <Chord>  0.220000</Chord>
                    <xOffset>  0.000000</xOffset>
                    <Dihedral>  3.000000</Dihedral>
                    <Twist>  0.0</Twist>
                    <x_number_of_panels>13</x_number_of_panels>
                    <x_panel_distribution>COSINE</x_panel_distribution>
                    <y_number_of_panels>2</y_number_of_panels>
                    <y_panel_distribution>UNIFORM</y_panel_distribution>
                    <Left_Side_FoilName>MainWing_1</Left_Side_FoilName>
                    <Right_Side_FoilName>MainWing_1</Right_Side_FoilName>
                </Section>
            </Sections>
        </wing>
    </explane>""")
            
            templateFile.seek(0)
            return templateFile



class Exporter_Flow5 (Exporter_Xflr5):
    """Export a flow5 plane containing the paneled wing and its airfoils."""

    EXPORT_DIR_SUFFIX = "_flow5"
    distrib_name_map = {**Exporter_Xflr5.distrib_name_map, "-sine": "INV_SINE"}


    @property
    def flow5_filename (self) -> str:
        """Return the default flow5 plane filename."""
        return self._wing.parm_path.stem + '_plane.xml'


    @property
    @override
    def export_filename (self) -> str:
        """Return the default flow5 plane filename."""
        return self.flow5_filename


    @override
    def _xml_template (self) -> ET.ElementTree:
        """Create a flow5 plane template using the shared wing section template."""
        section = super()._xml_template().find('./wing/Sections/Section')
        if section is None:
            raise ValueError ("section not found in XFLR5 xml-template")

        root = ET.fromstring("""
        <xflplane version="1.0">
            <Units>
                <length_unit_to_meter>0.001</length_unit_to_meter>
                <mass_unit_to_kg>1</mass_unit_to_kg>
            </Units>
            <Plane>
                <Name></Name>
                <wing>
                    <Name></Name>
                    <Type>MAINWING</Type>
                    <Color><red>255</red><green>255</green><blue>127</blue><alpha>255</alpha></Color>
                    <Description></Description>
                    <Position>0, 0, 0</Position>
                    <Tip_Strips>1</Tip_Strips>
                    <Rx_angle>0</Rx_angle>
                    <Ry_angle>0</Ry_angle>
                    <symmetric>true</symmetric>
                    <Two_Sided>true</Two_Sided>
                    <Closed_Inner_Side>false</Closed_Inner_Side>
                    <AutoInertia>true</AutoInertia>
                    <Inertia>
                        <Mass>0</Mass><CoG>0, 0, 0</CoG>
                        <CoG_Ixx>0</CoG_Ixx><CoG_Iyy>0</CoG_Iyy>
                        <CoG_Izz>0</CoG_Izz><CoG_Ixz>0</CoG_Ixz>
                    </Inertia>
                    <Sections></Sections>
                </wing>
            </Plane>
        </xflplane>
        """)
        sections = root.find('./Plane/wing/Sections')
        if sections is None:
            raise ValueError ("sections not found in flow5 xml-template")
        sections.append(deepcopy(section))
        return ET.ElementTree(root)


    @override
    def _write_xml (self, tree: ET.ElementTree, path: Path):
        """Write a UTF-8 flow5 plane definition."""
        with path.open('wb') as stream:
            stream.write(b'<?xml version="1.0" encoding="UTF-8"?>\n<!DOCTYPE flow5>\n')
            tree.write(stream, encoding='utf-8')



class Exporter_FLZ (Exporter_Abstract):
    """ 
    Handle export of a paneled planform to an FLZ file  
    """

    EXPORT_DIR_SUFFIX = "_flz"

    # FLZ panel distribution names to self names
    distrib_name_map ={}
    distrib_name_map ["uniform"] = "LINEAR"
    distrib_name_map ["-sine"]   = "SIN_R"      # ! left and right halfwing flip
    distrib_name_map ["sine"]    = "SIN_L"
    distrib_name_map ["cosine"]  = "COS"


    def __init__(self, wing : Wing, planform_mesh : Planform_Mesh, dataDict: dict = None):
        super().__init__(wing, dataDict=dataDict)

        self._planform_mesh  = planform_mesh


    @property
    def trapezoidal_mesh (self) -> Mesh_Strategy_Trapezoidal:
        """Return the section-wise mesh used by FLZ exports."""
        return self._planform_mesh.strategy_trapezoidal


    def _as_dict (self) -> dict:
        """ returns a data dict with the parameters of self"""

        d = {}
        # Convert to forward slashes for cross-platform storage
        export_dir = Path(self._export_dir).as_posix() if self._export_dir else None
        toDict (d, "export_dir", export_dir) 
        d.update(self.exporter_airfoils._as_dict())
        return d


    @property
    def wingSections_reduced (self) -> list[WingSection]:
        return self.trapezoidal_mesh.wingSections_mesh

    @property
    def use_nick(self) -> bool: return self._use_nick
    def set_use_nick(self, aBool): self._use_nick = aBool

    @property
    def flz_filename(self): 
        return self.wing.parm_path.stem + '_wing.flz'


    def do_it (self, filename: str | None = None):
        """ 
        Main entry: start the export to the file defined in parameters.
        Airfoils will also be copied into the xflr5 directory
        """

        self._ensure_export_dir()

        self._planform_mesh.create_mesh (self.trapezoidal_mesh)

        # ensure all airfoils are up to date and splined (quality) 

        self.planform.wingSections.do_strak (geometry_class=GEO_SPLINE) 

        # ensure flap consistency

        self.planform.flaps.check_and_correct ()         

        # if necessary create directory 

        filename = filename if filename is not None else self.flz_filename
        pathFileName = Path(self.export_dir_abs) / filename

        # set parameter of export
        Exporter_FLZ.PROFIL.use_nick_name = self.exporter_airfoils.use_nick_name

        # let FLUGZEUG write to stream all the data 

        fileStream = open(pathFileName, 'w')
        Exporter_FLZ.FLUGZEUG (self._wing, self._planform_mesh).write(fileStream)
        fileStream.close()

        logger.info ("FLZ_vortex file written to %s." % pathFileName)

        return 


    # structure of a FLZ-file:
    #
    #    [FLUGZEUG]                     equals 'Dummy' 
    #      data
    #      [FLAECHE0]                   equals Wing
    #        data
    #        [PROFIL]                   equals root Airfoil 
    #          data
    #        [PROFIL ENDE] 
    #        [SEGMENT0]                 equals WingSection from wing left to right 
    #          data
    #          [PROFIL]                 equals Airfoil at section towards tip 
    #            data
    #          [PROFIL ENDE] 
    #        [SEGMENT ENDE]
    #        [SEGMENT1]
    #          data
    #        [SEGMENT ENDE]
    #        further segments
    #      [FLAECHE ENDE]
    #      [FLAECHE1]
    #        data, segments etc. like above
    #      [FLAECHE ENDE]
    #  [FLUGZEUG ENDE]
    #  [SCHALTER]
    #  [SCHALTER ENDE]
    #  [EINSTELLUNGEN]
    #  [EINSTELLUNGEN ENDE]
    #
    #  For each section of the file, there is a class to handle data and export 

    class FLZ_Element: 

        def __init__(self, wing : Wing, planform_mesh : Planform_Mesh, index = None):
    
            self._wing        = wing
            self._planform_mesh  = planform_mesh
            self._index = index

        @property
        def trapezoidal_mesh (self) -> Mesh_Strategy_Trapezoidal:
            """Return the section-wise mesh used by this FLZ element."""
            return self._planform_mesh.strategy_trapezoidal

        @property
        def wingSections (self) -> list[WingSection]:
            return self.trapezoidal_mesh.wingSections_mesh

        @property
        def start_tag(self): 
            index = str(self._index) if not self._index is None else ""
            return '['+self.__class__.__name__+ index +']'
        
        @property
        def end_tag(self): 
            return '['+self.__class__.__name__ + ' ENDE]'

        def _write (self, aStream : TextIO, aString ):
            aStream.write (aString + '\n')

        def write (self, aStream):
            pass



    class FLUGZEUG (FLZ_Element): 
        def __init__(self, *args):
            super().__init__(*args)

            # build the flz data structure tree
            self.flaeche        = Exporter_FLZ.FLAECHE (*args, index=0)
            self.schalter       = Exporter_FLZ.SCHALTER()
            self.einstellungen  = Exporter_FLZ.EINSTELLUNGEN()

        def write (self, aStream):

            # FLZ_VORTEX
            # 11.03.2023 03:59:52
            #

            self._write (aStream, "FLZ_VORTEX")
            now = datetime.now()
            self._write (aStream, now.strftime("%d.%m.%Y %H:%M:%S"))
            self._write (aStream, "")

            # KONSTRUKTEUR=jojo
            # BEZEICHNUNG=VJX
            # POSITION X,Y,Z=-0.38041 0.15083 2.78949
            # BETRACHTUNGSWINKEL X,Y,Z=22.00000 31.00000 0.00000
            # ANSTELLWINKEL=0.00000
            # CA=0.00000
            # # STABILITAETSMASS=0.00000
            # # SCHWERPUNKT X=0.00000
            # FLUG_GESCHWINDIGKEIT=0.00000

            me = "myself"
            aoa = 8.0                               # degrees
            cl  = 0.8 
            v   = 20                                # m/s          

            self._write (aStream, self.start_tag)

            self._write (aStream, "KONSTRUKTEUR=%s"             % me)
            self._write (aStream, "BEZEICHNUNG=%s"              % self._wing.name)
            self._write (aStream, "POSITION X,Y,Z=%s"           % "-0.38041 0.15083 2.78949")
            self._write (aStream, "BETRACHTUNGSWINKEL X,Y,Z=%s" % "22.00000 31.00000 0.00000")
            self._write (aStream, "ANSTELLWINKEL=%.5f"          % aoa)
            self._write (aStream, "CA=%.5f"                     % cl)
            self._write (aStream, "FLUG_GESCHWINDIGKEIT=%.5f"   % v)

            self.flaeche.write(aStream)

            self._write (aStream, self.end_tag)

            self.schalter.write(aStream)
            self.einstellungen.write(aStream)



    class FLAECHE (FLZ_Element):

        def __init__(self, *args, index=None):
            super().__init__(*args, index)

            self.profil = Exporter_FLZ.PROFIL (*args, self.wingSections[0])

            # segments: first right FLZ half wing 

            right_segments =[]
            for i,sec in enumerate(self.wingSections): 
                if i < len(self.wingSections) - 1:
                    new_segment = Exporter_FLZ.SEGMENT (*args, sec, self.wingSections[i+1])
                    right_segments.append(new_segment)  

            # segments: then left FLZ half wing 

            left_segments =[]
            for i,sec in reversed (list(enumerate(self.wingSections))): 
                if i < len(self.wingSections) - 1:
                    # flip section order 
                    new_segment = Exporter_FLZ.SEGMENT (*args, self.wingSections[i+1], sec)
                    left_segments.append(new_segment)  

            self.segments = left_segments + right_segments

            seg : Exporter_FLZ.SEGMENT
            for i, seg in enumerate (self.segments): 
                seg._index = i                       # put FLZ segment index into segments

        def write (self, aStream):

            # ART=FLUEGEL
            # BEZEICHNUNG=mySuperWing                
            # PROFILTIEFE=0.20000                   
            # BEZUGSPUNKT_PROFILTIEFE=0.00000
            # ANZAHL PANELS X=4
            # VERTEILUNG=LINEAR
            # ANZAHL PANELS VOLUMENDARSTELLUNG=30
            # MASSE=0.20000
            # [PROFIL]....

            distrib = Exporter_FLZ.distrib_name_map [self.trapezoidal_mesh.wx_dist]
            mass    = 3                                                             # kg

            self._write (aStream, self.start_tag)
        
            self._write (aStream, "ART=FLUEGEL")
            self._write (aStream, "BEZEICHNUNG=%s"      % self._wing.name)
            self._write (aStream, "PROFILTIEFE=%.5f"    % (self._wing.planform.chord_root/1000))
            self._write (aStream, "BEZUGSPUNKT_PROFILTIEFE=%.5f"    % (0.0))
            self._write (aStream, "ANZAHL PANELS X=%d"  % self.trapezoidal_mesh.wx_panels)
            self._write (aStream, "VERTEILUNG=%s"       % distrib)
            self._write (aStream, "ANZAHL PANELS VOLUMENDARSTELLUNG=%s" % 30)
            self._write (aStream, "MASSE=%.5f"          % mass)

            self.profil.write (aStream)

            seg:  Exporter_FLZ.SEGMENT
            for seg in self.segments:
                seg.write(aStream) 

            self._write (aStream, self.end_tag)



    class SEGMENT (FLZ_Element):

        def __init__(self, wing : Wing, planform_mesh : Planform_Mesh,
                     left_section: WingSection, right_section: WingSection, index= None):
            super().__init__(wing, planform_mesh, index)

            self.left_section  = left_section
            self.right_section = right_section

            # geht the right airfoil according to FLZ sequenze 

            if left_section.xn < right_section.xn:
                self.profil = Exporter_FLZ.PROFIL (wing, planform_mesh, right_section)
            else: 
                self.profil = Exporter_FLZ.PROFIL (wing, planform_mesh, left_section)

        def write (self, aStream):

            # SEGMENTBREITE=-0.50000
            # PROFILTIEFE=0.20000
            # BEZUGSPUNKT_PROFILTIEFE=0.00000
            # VERWINDUNGSWINKEL=0.00000
            # V-FORM_WINKEL=0.00000
            # PFEILWINKEL=0.00000
            # BEZUGSPUNKT_PFEILWINKEL=0.00000
            # ANZAHL PANELS Y=21
            # VERTEILUNG=LINEAR
            # KLAPPENTIEFE LINKS,RECHTS=25.00000 25.00000
            # KLAPPENGRUPPE=0

            distrib  = Exporter_FLZ.distrib_name_map[self.trapezoidal_mesh.wy_dist]

            if self.left_section.x < self.right_section.x:                     # right halfwing
                chord     = self.right_section.c / 1000
                flapGroup = self.left_section.flap_group
                wy_panels = self.trapezoidal_mesh.ny_panels_of_section (self.left_section.index())
            else:                                                               # left halfwing 
                chord     = self.left_section.c / 1000
                flapGroup = self.right_section.flap_group
                wy_panels = self.trapezoidal_mesh.ny_panels_of_section (self.right_section.index())
                # we have to flip FLZ SIN_R - SIN_L  on left side 
                if   distrib == "SIN_R": distrib = "SIN_L"
                elif distrib == "SIN_L": distrib = "SIN_R"

            width = (self.right_section.x - self.left_section.x) / 1000
            refChord = 0.0 

            # dihedral of the inboard section applies outboard - twist is at the outboard section
            inboard, outboard = sorted ((self.left_section, self.right_section), key=lambda s: s.x)
            twist    = outboard.twist
            dihedral = inboard.dihedral

            le_y_left  = self.left_section.le_te() [0] 
            le_y_right = self.right_section.le_te()[0] 
            sweep = atan ((le_y_right - le_y_left)/(1000 *width)) * 180 / pi
            refSweep = 0

            left_flap_depth  = self.left_section.flap_cn  * 100.0
            right_flap_depth = self.right_section.flap_cn * 100.0

            self._write (aStream, self.start_tag)

            self._write (aStream, "SEGMENTBREITE=%.5f"      %width)
            self._write (aStream, "PROFILTIEFE=%.5f"        % chord)
            self._write (aStream, "BEZUGSPUNKT_PROFILTIEFE=%.5f" % refChord)
            self._write (aStream, "VERWINDUNGSWINKEL=%.5f" % twist)
            self._write (aStream, "V-FORM_WINKEL=%.5f" % dihedral)
            self._write (aStream, "PFEILWINKEL=%.5f" % sweep)
            self._write (aStream, "BEZUGSPUNKT_PFEILWINKEL=%.5f" % refSweep)
            self._write (aStream, "ANZAHL PANELS Y=%d" % wy_panels)
            self._write (aStream, "VERTEILUNG=%s" % distrib)
            self._write (aStream, "KLAPPENTIEFE LINKS,RECHTS=%.5f %.5f" % (left_flap_depth, right_flap_depth))
            self._write (aStream, "KLAPPENGRUPPE=%d" % flapGroup)

            self.profil.write(aStream) 

            self._write (aStream, self.end_tag)



    class PROFIL (FLZ_Element):

        use_nick_name : bool = False

        def __init__(self, wing, planform_mesh, section: WingSection):
            super().__init__ (wing, planform_mesh)

            self._index = None
            self._airfoil = section.airfoil
            if self.use_nick_name:
                self._airfoil_fileName = section.airfoil_nick_name + section.airfoil.fileName_ext
            else:
                self._airfoil_fileName = section.airfoil.fileName


        def write (self, aStream):

            self._write (aStream, self.start_tag)
            self._write (aStream, f"PROFILDATEINAME={self._airfoil_fileName}" )

            for i, xc in enumerate (self._airfoil.x):
                yc = self._airfoil.y[i]
                self._write (aStream, "PK%d=%.5f %.5f" % (i, xc, yc))

            self._write (aStream, self.end_tag)



    class SCHALTER (FLZ_Element):
        def __init__(self):

            self._index = None

        def write (self, aStream):

            # BUTTON GESAMT FLUGZEUG DARSTELLUNG=FALSE
            # BUTTON KLAPPEN WINKEL AUSGABE=FALSE
            # BUTTON CWI LOKAL=TRUE
            # BUTTON CWV LOKAL=FALSE
            # BUTTON CWG LOKAL=FALSE
            # BUTTON GAMMA LOKAL=TRUE
            # BUTTON GAMMA VORGABE=FALSE
            # CHECKBOX GAMMA VORGABE INTEGRAL=FALSE
            # BUTTON CA LOKAL=TRUE
            # CHECKBOX CA LOKAL MIN MAX=TRUE
            # BUTTON AI LOKAL=FALSE
            # BUTTON BLASENWARNUNG=FALSE
            # BUTTON RE LOKAL=FALSE
            # BUTTON XD=FALSE
            # BUTTON XS=FALSE
            # BUTTON XN=FALSE

            self._write (aStream, self.start_tag)

            self._write (aStream, "BUTTON CWI LOKAL=%s"             % "TRUE")
            self._write (aStream, "BUTTON GAMMA LOKAL=%s"           % "TRUE")
            self._write (aStream, "BUTTON CA LOKAL=%s"              % "TRUE")
            self._write (aStream, "CHECKBOX CA LOKAL MIN MAX=%s"    % "TRUE")

            self._write (aStream, self.end_tag)



    class EINSTELLUNGEN (FLZ_Element):
        def __init__(self):

            self._index = None

        def write (self, aStream):

            # SPLITTERPOS=1300
            self._write (aStream, self.start_tag)
            self._write (aStream, "SPLITTERPOS=%s"             % "1400")
            self._write (aStream, self.end_tag)



# --- Helper classes for Exporter_DXF ---


class Dxf_Wing_Artist (Dxf_Artist):
    """DXF artist implementation for Wing/Planform exports."""

    def __init__(self, wing : Wing,
                 use_nick: bool = False,
                 te_gap_mm: float|None = None,
                 always_as_cubic_fit: bool = False,
                 include_hinge_line: bool = True):

        super().__init__()

        self._wing = wing
        self._planform = wing.planform

        self._use_nick      = use_nick
        self._te_gap_mm     = te_gap_mm

        self._always_as_cubic_fit = always_as_cubic_fit
        self._include_hinge_line = include_hinge_line


    @property
    def planform (self) -> Planform:
        return self._planform

    @property
    def wingSections (self) -> WingSections:
        """ wing sections without helper sections for paneling"""
        return self.planform.wingSections.without_for_panels

    @property
    def is_bspline_plot(self) -> bool:
        """Return True if the planform Bezier (and airfoils) are plotted as uniform B-spline curves."""
        return not self._always_as_cubic_fit and  self.planform.le_te_as_bezier()



    def plot_planform_as_bezier (self, mirror_y=False):
        """
        Plot exact Bezier representation of a Bezier chord planform outline.

        The LE/TE curves are built from the chord Bezier and the linear chord
        reference without sampling the displayed/exported polyline.
        """

        planform = self.planform
        bezier_data = planform.le_te_as_bezier()
        if bezier_data is None:
            return []

        le_bezier, te_bezier = bezier_data
        te_bezier_rev = Bezier(list(reversed(te_bezier.cpoints)))

        point_transform = None
        if mirror_y:
            point_transform = lambda x, y: (x, planform.chord_root - y)

        le_spline     = Cad_Spline.from_bezier(le_bezier, point_transform=point_transform)
        te_spline_rev = Cad_Spline.from_bezier(te_bezier_rev, point_transform=point_transform)

        le_points = le_spline.control_points
        # te_spline_rev is built from reversed TE control points; reverse again to get root->tip order.
        te_points = list(reversed(te_spline_rev.control_points))

        entities : list[Cad_Line | Cad_Spline] = [
            Cad_Line([te_points[0], le_points[0]]),
            le_spline,
        ]

        if not (isclose(le_points[-1][0], te_points[-1][0], abs_tol=1e-8) and
                isclose(le_points[-1][1], te_points[-1][1], abs_tol=1e-8)):
            entities.append(Cad_Line([le_points[-1], te_points[-1]]))

        entities.append(te_spline_rev)

        for e in entities:
            self._plot(e)

        # plot info text 

        y_m = self.planform.chord_root * 0.5
        x_m = self.planform.span * 0.4

        fontsize = (self.planform.chord_root / 230.0) * 5.0
        msg  = "Leading and trailing edges are plotted as real Bezier curves for perfect accuracy."
        self._plot(Cad_Text(msg, (x_m, y_m), fontsize, align=TextAlign.MIDDLE_CENTER))



    def plot_ref_line (self, mirror_y=False):
        """plot reference line."""

        ref_line = self.planform.n_ref_line
        if ref_line.is_bezier:
            ref_bezier = ref_line._ref_bezier
            xn = np.asarray(ref_bezier.cpoints_x, dtype=float)
            yn = np.asarray(ref_bezier.cpoints_y, dtype=float)
        else:
            xn, yn = ref_line.polyline ()

        x, y = self.planform.t_ref_to_plan(xn, yn)
        if mirror_y:
            y = self.planform.chord_root - y

        if len(xn) == 2:
            self._plot(Cad_Line.from_x_y (x,y))
        elif ref_line.is_bezier:
            self._plot(Cad_Spline.from_bezier (Bezier(x, y)))
        else:
            self._plot(Cad_PolyLine.from_x_y (x, y))


    def _y_mirror (self, y_arr : list) -> list:
        """ mirrors y values so that
        - te point of root will be at 0,0
        - le point of root will be at 0, rootchord"""
        mirrored_y = np.empty (len(y_arr))
        y_mirror = self.planform.chord_root / 2               # flip x  around half rootchord
        for i, y in enumerate(y_arr):
            mirrored_y [i] = y_mirror - (y - y_mirror)
        return mirrored_y


    def plot_planform (self):

        x, le, te, = self.planform.le_te_polyline()

        # mirror the lines along span so that root-te will be at 0,0
        le = self._y_mirror (le)
        te = self._y_mirror (te)

        if self.planform.le_te_polyline_is_approximation:
            le_entity = Cad_FitSpline.from_x_y(x, le)
            te_entity = Cad_FitSpline.from_x_y(x, te)
            msg  = "Leading and trailing edges are approximated as fit splines"
        else: 
            le_entity = Cad_PolyLine.from_x_y(x, le)
            te_entity = Cad_PolyLine.from_x_y(x, te)
            msg  = "Leading and trailing edges are exact polylines"

        entities = [Cad_Line([(x[0], te[0]), (x[0], le[0])]), le_entity]

        if not isclose(le[-1], te[-1], abs_tol=1e-8):
            entities.append(Cad_Line([(x[-1], le[-1]), (x[-1], te[-1])]))

        entities.append(te_entity)

        for e in entities:
            self._plot(e)

        # plot info text 

        y_m = self.planform.chord_root * 0.5
        x_m = self.planform.span * 0.4

        fontsize = (self.planform.chord_root / 230.0) * 5.0
        self._plot(Cad_Text(msg, (x_m, y_m), fontsize, align=TextAlign.MIDDLE_CENTER))


    def plot_hingeLine (self):

        if self.planform.flaps.hinge_equal_ref_line:
            self.plot_ref_line(mirror_y=True)
            return

        x, y = self.planform.flaps.hinge_polyline()

        # mirror the lines along span so that root-te will be at 0,0
        y = self._y_mirror (y)
        # insert into dxf doc
        self._plot(Cad_PolyLine.from_x_y (x, y))


    def plot_flapLines (self):

        flaps = self.planform.flaps.get()

        flap : Flap
        for i, flap in enumerate (flaps):
            if i < (len (flaps) - 1):                           # no flap line at tip

                x, y = flap.line_right ()                       # only one line of flap box needed
                y = self._y_mirror (y)
                # insert into dxf doc
                self._plot(Cad_Line.from_x_y (x, y))


    def plot_wingSections (self):
        # plot a little vertical marker line at wing section station above le

        sec : WingSection
        for sec in self.wingSections:

            _, le_te = sec.line()               # le from sec line - we have to mirror
            y_m = self._y_mirror (le_te)[0] + 20

            x_m = sec.x
            p1 = (x_m, y_m)
            p2 = (x_m, y_m + 15)
            self._plot(Cad_Line ([p1,p2]))


    def plot_twist (self):
        """Plot twist of sections defining twist between section marker and airfoil."""

        if not self.planform.wingSections.is_twisted:
            return

        fontsize = (self.planform.chord_root / 230.0) * 5.0

        sec : WingSection
        for sec in self.wingSections:
            if not sec.defines_twist or sec.is_root:                    # root is the 0° reference
                continue

            _, le_te = sec.line()
            y_base = self._y_mirror (le_te)[0] + 50 - fontsize / 2      # above marker, below airfoil
            self._plot(Cad_Text(f"Twist {sec.twist:.1f}°", (sec.x, y_base), fontsize,
                                align=TextAlign.LEFT))              # starts at section - twist starts here


    def plot_dihedral (self):
        """Plot dihedral of sections defining dihedral above the twist label."""

        if not self.planform.wingSections.is_dihedral:
            return

        fontsize = (self.planform.chord_root / 230.0) * 5.0
        is_twisted = self.planform.wingSections.is_twisted

        sec : WingSection
        for sec in self.wingSections:
            if not sec.defines_dihedral:
                continue

            _, le_te = sec.line()
            y_base = self._y_mirror (le_te)[0] + 50 - fontsize / 2
            if is_twisted and sec.defines_twist and not sec.is_root:
                y_base += fontsize * 1.5                                # stack above the twist label
            self._plot(Cad_Text(f"Dihedral {sec.dihedral:.1f}°", (sec.x, y_base), fontsize,
                                align=TextAlign.LEFT))              # dihedral starts at section toward tip


    def plot_airfoils (self, te_gap_mm = None, use_nick = False):
        # plot the airfoils in real size to the left of the planform
        # an absolute Te gap is set

        # ! here in dxf and airfoil coordinate system (not wing) !

        for sec in self.wingSections:


            x = sec.x - sec.c /4                                # center t/4 above ypos of section
            y = self._y_mirror (sec.line()[1])[0] + 20 + 80     # we have to mirror the y position of the section line

            if use_nick and sec.airfoil_nick_name:
                nick_name = sec.airfoil_nick_name
            else:
                nick_name = None

            artist = Dxf_Airfoil_Artist (sec.airfoil, nick_name=nick_name, 
                                         chord_mm=sec.c, xy_pos_mm=(x, y), 
                                         te_gap_mm=te_gap_mm, drawing=self.drawing,
                                         always_as_cubic_fit=self._always_as_cubic_fit,
                                         text_angle=30.0,
                                         is_blended=sec.airfoil.isBlendAirfoil)
            artist.plot()


    def plot_title (self):
        # plot wing name at the bottom
        y_m = - self.planform.chord_root * 0.2
        x_m = 0.0
        fontsize = (self.planform.chord_root / 230.0) * 10.0
        self._plot(Cad_Text(self._wing.name, (x_m, y_m), fontsize,
               align=TextAlign.TOP_LEFT))

        y_m = y_m - 20
        fontsize = (self.planform.chord_root / 230.0) * 5.0
        self._plot(Cad_Text("Generated by PlanformCreator2", (x_m, y_m), fontsize,
               align=TextAlign.TOP_LEFT))

        today = date.today().isoformat()
        y_m = y_m - fontsize - 5
        self._plot(Cad_Text(f"{today}", (x_m, y_m), fontsize,
               align=TextAlign.TOP_LEFT))


    @override
    def plot (self):
        """Build the wing-specific DXF content."""

        # plot planform as real Bezier if it is a Bezier planform, otherwise as polyline

        if self.is_bspline_plot:
            self.plot_planform_as_bezier(mirror_y=True)
        else: 
            self.plot_planform()

        if self._include_hinge_line:
            self.plot_hingeLine()
            self.plot_flapLines()
        self.plot_wingSections()
        self.plot_twist()
        self.plot_dihedral()
        self.plot_title()
        self.plot_airfoils(te_gap_mm=self._te_gap_mm, use_nick=self._use_nick)




class Exporter_DXF (Exporter_Abstract):
    """ 

    Handle export of the planform and airfoils to dxf 
    Additionally export airfoils to file. 

    """

    EXPORT_DIR_SUFFIX = "_dxf"

    def __init__(self, wing : Wing, dataDict: dict = None):
        super().__init__(wing, dataDict=dataDict)
 
        self._export_airfoils     = fromDict (dataDict, "export_airfoils", True)
        self._always_as_cubic_fit = fromDict(dataDict, "always_as_cubic_fit", False)
        self._include_hinge_line  = fromDict(dataDict, "include_hinge_line", False)


    def _as_dict (self) -> dict:
        """ returns a data dict with the parameters of self"""

        d = {}
        # Convert to forward slashes for cross-platform storage
        export_dir = Path(self._export_dir).as_posix() if self._export_dir else None
        toDict (d, "export_dir",        export_dir) 
        toDict (d, "export_airfoils",   self._export_airfoils) 
        toDict (d, "include_hinge_line", self.include_hinge_line)
        if self.always_as_cubic_fit:
            toDict(d, "always_as_cubic_fit", self.always_as_cubic_fit)
        d.update(self.exporter_airfoils._as_dict())
        return d


    @property
    def export_airfoils(self) -> bool: return self._export_airfoils
    def set_export_airfoils(self, aBool): self._export_airfoils = aBool

    @property
    def include_hinge_line (self) -> bool:
        """Return whether the hinge line should be exported."""
        return self._include_hinge_line

    def set_include_hinge_line (self, aBool: bool):
        self._include_hinge_line = aBool
    
    @property
    def dxf_filename(self): 
        return self._wing.parm_path.stem + '_wing.dxf'

    @property
    def always_as_cubic_fit(self) -> bool:
        return self._always_as_cubic_fit

    def set_always_as_cubic_fit(self, aBool: bool):
        self._always_as_cubic_fit = aBool


    @property
    def is_le_te_bezier (self) -> bool:
        """returns True if le and te can be represented as a Bezier, otherwise False"""
        return self.planform.le_te_as_bezier() is not None


    def do_it (self, dxf_filename: str | None = None):
        """ 
        main entry: start the export to the file defined in self parameters.
        Returns a message string what was done 
        """

        # sanity strak
        self.planform.wingSections.do_strak (geometry_class=GEO_SPLINE)               # ensure strak airfoils are uptodate and splined (quality) 

        self._ensure_export_dir()

        # plot the different parts in a dxf document 

        artist = Dxf_Wing_Artist(self._wing,
                                 use_nick  = self.exporter_airfoils.use_nick_name,
                                 te_gap_mm = self.exporter_airfoils.te_gap_mm ,
                                 always_as_cubic_fit = self.always_as_cubic_fit,
                                 include_hinge_line = self.include_hinge_line)
        artist.plot()

        # save dxf document  

        dxf_filename = dxf_filename if dxf_filename is not None else self.dxf_filename
        artist.save(str(Path(self.export_dir_abs) / dxf_filename))

        # export airfoils 

        if self.export_airfoils:
            n_airfoils = self.exporter_airfoils.do_it ()
        else: 
            n_airfoils = 0 

        logger.info ("DXF file " + dxf_filename + " written to " + self.export_dir_abs)

        return n_airfoils


# -----------------------------------------------------------------------------------


class Exporter_STL (Exporter_Abstract):
    """ 
    Handle export of the 3D surface of the wing as binary STL file
    """

    EXPORT_DIR_SUFFIX = "_stl"

    UNITS               = {"m": 1.0, "mm": 1000.0, "inch": 1.0 / 0.0254}     # factor from [m]
    N_STATIONS_FINE     = 120                                                # fine mesh - span stations 
    N_POINTS_SIDE_FINE  = 61                                                 #    and points per airfoil side


    def __init__(self, wing : Wing, dataDict: dict = None):
        super().__init__(wing, dataDict=dataDict)

        unit = fromDict (dataDict, "unit", "mm")
        self._unit      = unit if unit in self.UNITS else "mm"
        self._full_wing = fromDict (dataDict, "full_wing", True)
        self._fuselage  = fromDict (dataDict, "fuselage", True)
        self._fine_mesh = fromDict (dataDict, "fine_mesh", False)

        self._fine_3d     = None                                    # cached fine Wing_3d and the Wing_3d it was built for
        self._fine_source = None


    def _as_dict (self) -> dict:
        """ returns a data dict with the parameters of self"""

        d = {}
        export_dir = Path(self._export_dir).as_posix() if self._export_dir else None
        toDict (d, "export_dir", export_dir) 
        toDict (d, "unit",       self._unit) 
        toDict (d, "full_wing",  self._full_wing) 
        toDict (d, "fuselage",   self._fuselage) 
        toDict (d, "fine_mesh",  self._fine_mesh) 
        return d


    @property
    def unit (self) -> str:
        """ unit of the coordinates: m, mm or inch """
        return self._unit

    def set_unit (self, aStr : str):
        if aStr in self.UNITS:
            self._unit = aStr

    @property
    def full_wing (self) -> bool:
        """ export both wing halves as two disconnected closed shells instead of the right half only """
        return self._full_wing

    def set_full_wing (self, aBool : bool):
        self._full_wing = aBool == True

    @property
    def fuselage (self) -> bool:
        """ move the wing halves apart by the fuselage width - full wing only """
        return self._fuselage

    def set_fuselage (self, aBool : bool):
        self._fuselage = aBool == True

    @property
    def fuselage_width (self) -> float:
        """ fuselage width [mm] taken into account by the export """
        return self._wing.fuselage_width if self.full_wing and self.fuselage else 0.0

    @property
    def fine_mesh (self) -> bool:
        """ finer surface mesh than the 3D view """
        return self._fine_mesh

    def set_fine_mesh (self, aBool : bool):
        self._fine_mesh = aBool == True

    @property
    def stl_filename (self) -> str:
        """ default file name of the STL file """
        return self._wing.parm_path.stem + '_wing.stl'


    def mesh (self) -> tuple[np.ndarray, np.ndarray]:
        """ vertices in the unit of self and triangles (n, 3) of the surface to export """

        wing_3d = self._wing.wing_3d
        if self.fine_mesh:
            if self._fine_source is not wing_3d:                    # wing_3d is replaced when the wing changes
                self._fine_source = wing_3d
                self._fine_3d     = Wing_3d (self._wing, n_stations_span=self.N_STATIONS_FINE,
                                                         n_points_side=self.N_POINTS_SIDE_FINE)
            wing_3d = self._fine_3d

        if self.full_wing:
            vertices, faces = wing_3d.shells (fuselage_width=self.fuselage_width / 1000.0)
        else:
            vertices, faces = wing_3d.vertices, wing_3d.faces

        return vertices * self.UNITS[self.unit], faces


    def do_it (self, stl_filename: str | None = None) -> int:
        """
        main entry: write the wing surface to the STL file defined in self parameters.
        Returns the number of triangles written
        """
        vertices, faces = self.mesh ()
        corners  = vertices[faces]                                  # (n, 3 corners, 3 coordinates)

        normals  = np.cross (corners[:,1] - corners[:,0], corners[:,2] - corners[:,0])
        length   = np.linalg.norm (normals, axis=1, keepdims=True)
        normals  = np.divide (normals, length, out=np.zeros_like (normals), where=length > 0)

        # binary STL: 80 byte header, count, then per triangle normal, 3 vertices, 2 byte attribute
        record = np.dtype ([("normal", "<f4", 3), ("vertices", "<f4", (3,3)), ("attribute", "<u2")])
        data   = np.zeros (len (corners), dtype=record)
        data["normal"]   = normals
        data["vertices"] = corners

        self._ensure_export_dir()
        stl_filename = stl_filename if stl_filename is not None else self.stl_filename
        header = f"{self._wing.name} - PlanformCreator2 - unit {self.unit}".encode ("ascii", "replace")[:80]

        with open (Path(self.export_dir_abs) / stl_filename, "wb") as f:
            f.write (header.ljust (80, b" "))
            f.write (np.uint32 (len (data)).tobytes())
            f.write (data.tobytes())

        logger.info ("STL file " + stl_filename + " written to " + self.export_dir_abs)

        return len (data)



# -----------------------------------------------------------------------------------


class Exporter_STEP (Exporter_Abstract):
    """ 
    Handle export of the smooth closed solid of the wing as STEP file (mold making) - see Wing_Solid
    """

    EXPORT_DIR_SUFFIX = "_step"

    TE_GAP_RANGE      = (0.1, 2.0)                                  # sensible TE gap [mm]
    X_BLEND_RANGE     = (0.1, 1.0)


    def __init__(self, wing : Wing, dataDict: dict = None):
        super().__init__(wing, dataDict=dataDict)

        self._te_gap       = fromDict (dataDict, "te_gap", TE_GAP)
        self._x_blend      = fromDict (dataDict, "x_blend", X_BLEND)
        self._smooth_strak = fromDict (dataDict, "smooth_strak", True)
        self._flat         = fromDict (dataDict, "flat", True)
        self._full_wing    = fromDict (dataDict, "full_wing", True)
        self._fuselage     = fromDict (dataDict, "fuselage", True)

        self._solid        = None                                   # cached Wing_Solid and the key it was built for
        self._solid_key    = None


    def _as_dict (self) -> dict:
        """ returns a data dict with the parameters of self"""

        d = {}
        export_dir = Path(self._export_dir).as_posix() if self._export_dir else None
        toDict (d, "export_dir",   export_dir) 
        toDict (d, "te_gap",       self._te_gap) 
        toDict (d, "x_blend",      self._x_blend) 
        toDict (d, "smooth_strak", self._smooth_strak) 
        toDict (d, "flat",         self._flat) 
        toDict (d, "full_wing",    self._full_wing) 
        toDict (d, "fuselage",     self._fuselage) 
        return d


    @property
    def te_gap (self) -> float:
        """ absolute thickness of the trailing edge [mm] """
        return self._te_gap

    def set_te_gap (self, aVal : float):
        self._te_gap = float (np.clip (aVal, *self.TE_GAP_RANGE))

    @property
    def x_blend (self) -> float:
        """ chordwise blend range of the TE gap - blended into a linear shear at thin tip airfoils """
        return self._x_blend

    def set_x_blend (self, aVal : float):
        self._x_blend = float (np.clip (aVal, *self.X_BLEND_RANGE))

    @property
    def smooth_strak (self) -> bool:
        """ smooth the kinks of PC2's linear strak at the sections - airfoils exact at the sections only """
        return self._smooth_strak

    def set_smooth_strak (self, aBool : bool):
        self._smooth_strak = aBool == True

    @property
    def flat (self) -> bool:
        """ wing halves rotated back by the dihedral into the x-y plane (mold making) """
        return self._flat

    def set_flat (self, aBool : bool):
        self._flat = aBool == True

    @property
    def full_wing (self) -> bool:
        """ export both wing halves as two solids instead of the right half only """
        return self._full_wing

    def set_full_wing (self, aBool : bool):
        self._full_wing = aBool == True

    @property
    def fuselage (self) -> bool:
        """ move the wing halves apart by the fuselage width - full wing only """
        return self._fuselage

    def set_fuselage (self, aBool : bool):
        self._fuselage = aBool == True

    @property
    def fuselage_width (self) -> float:
        """ fuselage width [mm] taken into account by the export """
        return self._wing.fuselage_width if self.full_wing and self.fuselage else 0.0

    @property
    def step_filename (self) -> str:
        """ default file name of the STEP file """
        return self._wing.parm_path.stem + '_wing.step'


    @property
    def wing_solid (self) -> Wing_Solid:
        """ 
        Wing_Solid for the current wing and parameters - a new (not built) one if the wing 
        or a parameter of the solid changed 
        """
        key = (self._wing.wing_3d, self.te_gap, self.x_blend, self.smooth_strak, self.flat)    # wing_3d is replaced when the wing changes
        if self._solid is None or key != self._solid_key:
            self._solid_key = key
            self._solid     = Wing_Solid (self._wing, te_gap=self.te_gap, x_blend=self.x_blend,
                                          smooth_strak=self.smooth_strak, flat=self.flat)
        return self._solid


    def build_solid (self) -> Wing_Solid:
        """ 
        Build the Wing_Solid if not done yet.
        Returns the Wing_Solid - check is_built for success
        """
        solid = self.wing_solid
        if not solid.is_built:
            solid.build ()
        return solid


    def do_it (self, step_filename: str | None = None) -> Wing_Solid:
        """
        main entry: build the solid and write it to the STEP file defined in self parameters.
        Returns the Wing_Solid with the results of the build - no file is written if it is not exportable
        """
        solid = self.build_solid ()
        if not solid.is_exportable:
            logger.error (f"STEP file not written - solid of {self._wing.name} couldn't be built or deviates too much")
            return solid

        self._ensure_export_dir()
        step_filename = step_filename if step_filename is not None else self.step_filename
        solid.write_step (Path(self.export_dir_abs) / step_filename, full_wing=self.full_wing,
                          fuselage_width=self.fuselage_width)

        logger.info ("STEP file " + step_filename + " written to " + self.export_dir_abs)

        return solid
