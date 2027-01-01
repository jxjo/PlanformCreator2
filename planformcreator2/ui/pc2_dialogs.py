#!/usr/bin/env python
# -*- coding: utf-8 -*-

"""  

Dialog windows to handle the different extra functions  

"""

import fnmatch             
import os

from PyQt6.QtGui                import QCursor
from PyQt6.QtWidgets            import QLayout, QDialogButtonBox, QPushButton
from PyQt6.QtWidgets            import QFileDialog, QTextEdit

import pyqtgraph as pg
from pyqtgraph.GraphicsScene.mouseEvents   import MouseClickEvent

from airfoileditor.base.widgets         import * 
from airfoileditor.base.panels          import Edit_Panel, MessageBox, Dialog_Modal, Dialog_Modeless
from airfoileditor.base.diagram         import Diagram, Diagram_Item
from airfoileditor.base.artist          import Artist
from airfoileditor.base.common_utils    import validated_filename

from ..model.wing                       import Wing
from ..model.planform                   import Planform, WingSections
from ..model.image_definition           import Image_Definition
from ..model.planform_mesh              import Mesh_Strategy, Mesh_Strategy_Smooth, Mesh_Strategy_Trapezoidal, Planform_Mesh
from ..model.wing_exports               import (Exporter_Airfoils, Exporter_DXF, Exporter_Xflr5, 
                                                Exporter_Flow5, Exporter_FLZ, Exporter_STL)

from .pc2_artists                       import (Image_Artist, Planform_Artist, Ref_Line_Artist,
                                                mode)
from .pc2_diagrams_3d                   import Diagram_Item_3D, Item_Wing_STL_3d, Diagram_Step

import logging
logger = logging.getLogger(__name__)
# logger.setLevel(logging.DEBUG)


def show_export_error (parent, title: str, error: Exception):
    """ tell the user why an export failed - typically a file which is open in another program like Excel """

    if isinstance (error, PermissionError):
        name = os.path.basename (str(error.filename)) if error.filename else "A file"
        MessageBox.error (parent, title,
                          f"<b>{name}</b> couldn't be written or deleted.<br>"
                          "Is the file open in another program like Excel?<br><br>"
                          "Please close it and export again.", min_height=90)
    else:
        MessageBox.error (parent, title, str(error))



class Dialog_Export_Airfoils (Dialog_Modal):
    """ 
    Dialog to export airfoils to a subdirectory
    """

    _width  = 420

    name = "Export Airfoils"

    def __init__ (self, *args, **kwargs): 

        self._export_btn : QPushButton = None
        self._cancel_btn : QPushButton = None 

        super().__init__ ( *args, **kwargs)

        # connect dialog buttons
        self._cancel_btn.clicked.connect  (self.close)
        self._export_btn.clicked.connect (self._export_airfoils)


    @property
    def wing (self) -> Wing:
        return self.dataObject
    
    @property
    def exporter_airfoils (self) -> Exporter_Airfoils:
        """ the model airfoil exporter"""
        return self.wing.exporter_airfoils


    def _init_layout(self) -> QLayout:

        l = QGridLayout()
        r = 0 
        Field  (l,r,0, width=250, lab= "To Directory", get=lambda:self.exporter_airfoils.export_dir)
        ToolButton(l, r,2, icon=Icon.OPEN, set=self._select_directory)
        r += 1
        CheckBox (l,r,1, colSpan=2, text= "Clear directory before export",
                  obj=self.exporter_airfoils, prop=Exporter_Airfoils.clear_export_dir)

        r += 1
        SpaceR (l, r, stretch=0, height=15) 
        r += 1
        CheckBox (l,r,0, text= "Set TE gap",
                  obj=self.exporter_airfoils, prop=Exporter_Airfoils.adapt_te_gap,
                  toolTip=self._toolTip_te_gap())
        FieldF (l,r,1, width=80, unit="mm", step=0.1, lim=(0, 5), dec=1,
                  obj=self.exporter_airfoils, prop=Exporter_Airfoils.te_gap_mm,
                  disable=lambda: not self.exporter_airfoils.adapt_te_gap,
                  toolTip=self._toolTip_te_gap())
        r += 1
        CheckBox (l,r,0, colSpan=3, text= "Use airfoils nick name",
                  obj=self.exporter_airfoils, prop=Exporter_Airfoils.use_nick_name)

        l.setColumnMinimumWidth (0,95)
        l.setColumnStretch (4, 5)

        return l


    def _toolTip_te_gap (self) -> str:

        return ("The trailing-edge gap is set to one common value for all exported airfoils.\n" +
            "This common thickness is achieved when the exported airfoils are\n" +
            "scaled to their chord length in CAD.")


    def _select_directory (self):
        """ select directory for export"""

        directory = QFileDialog.getExistingDirectory(self, caption="Select Export Directory", directory=self.wing.workingDir)

        if directory: 
            self.exporter_airfoils.set_export_dir (directory)                    
            self.refresh()


    def _export_airfoils (self, *_):
        """ do export airfoils"""

        try:
            n_airfoils = self.exporter_airfoils.do_it ()
        except OSError as error:
            show_export_error (self, "Export Airfoils", error)
            return
        
        self.close()

        text = f"{n_airfoils} airfoils" if n_airfoils > 1 else  f"{n_airfoils} airfoil"
        self._toast_message(f"{text} exported to {self.exporter_airfoils.export_dir}")


    @override
    def _on_widget_changed (self):
        """ slot a input field changed - repanel and refresh"""
        self.refresh()


    @override
    def _button_box (self):
        """ returns the QButtonBox with the buttons of self"""

        buttons = QDialogButtonBox.StandardButton.Cancel
        buttonBox = QDialogButtonBox(buttons)

        self._cancel_btn  = buttonBox.button(QDialogButtonBox.StandardButton.Cancel)

        self._export_btn = QPushButton ("&Export", parent=self)
        self._export_btn.setFixedWidth (80)

        buttonBox.addButton (self._export_btn, QDialogButtonBox.ButtonRole.ActionRole)

        return buttonBox 
    



class Dialog_Export_DXF (Dialog_Modal):
    """ 
    Dialog to export dxf including airfoils to a subdirectory
    """

    _width  = 430

    name = "Export Planform as DXF"

    def __init__ (self, *args, **kwargs): 

        self._export_btn : QPushButton = None
        self._cancel_btn : QPushButton = None 

        super().__init__ ( *args, **kwargs)

        # connect dialog buttons
        self._cancel_btn.clicked.connect  (self.close)
        self._export_btn.clicked.connect (self._export_dxf)


    @property
    def wing (self) -> Wing:
        return self.dataObject
    
    @property
    def exporter_dxf (self) -> Exporter_DXF:
        """ the model dxf exporter"""
        return self.wing.exporter_dxf

    @property
    def exporter_airfoils (self) -> Exporter_Airfoils:
        """ the airfoils exporter"""
        return self.exporter_dxf.exporter_airfoils


    def _init_layout(self) -> QLayout:

        l = QGridLayout()
        r = 0 
        l.addWidget (self._quality_widget(), r, 0, 1, 5)

        r += 1
        SpaceR   (l, r, stretch=0, height=5)
        r += 1
        self._dxf_filename = self.exporter_dxf.dxf_filename
        Field(l, r, 0, lab="File Name", width=250,
              get=lambda: self._dxf_filename, set=self._set_dxf_filename,
              toolTip="Enter a file name; .dxf is added automatically if omitted.")
        r += 1
        Field  (l,r,0, width=250, lab= "To Directory", get=lambda:self.exporter_dxf.export_dir)
        ToolButton(l, r,2, icon=Icon.OPEN, set=self._select_directory)
        r += 1
        CheckBox (l,r,1, colSpan=2, text= "Clear directory before export",
                  obj=self.exporter_dxf, prop=Exporter_DXF.clear_export_dir)

        r += 1
        SpaceR (l, r, stretch=0, height=10) 
        r += 1
        Label  (l,r,0, colSpan=4, fontSize=size.HEADER_SMALL, get="Airfoils settings")
        r += 1
        CheckBox (l,r,0, text= "Set TE gap",
                  obj=self.exporter_airfoils, prop=Exporter_Airfoils.adapt_te_gap,
                  toolTip=self._toolTip_te_gap())
        FieldF (l,r,1, width=80, unit="mm", step=0.1, lim=(0, 5), dec=1,
                  obj=self.exporter_airfoils, prop=Exporter_Airfoils.te_gap_mm,
                  disable=lambda: not self.exporter_airfoils.adapt_te_gap,
                  toolTip=self._toolTip_te_gap())
        r += 1
        CheckBox (l,r,0, colSpan=3, text= "Use airfoils nick name",
                  obj=self.exporter_airfoils, prop=Exporter_Airfoils.use_nick_name)
        r += 1
        CheckBox (l,r,0, colSpan=3, text= "Export airfoils as well into this directory",
                  obj=self.exporter_dxf, prop=Exporter_DXF.export_airfoils)

        r += 1
        SpaceR(l, r, stretch=1, height=15)
        r += 1
        Label  (l,r,0, colSpan=4, fontSize=size.HEADER_SMALL, get="DXF settings")
        r += 1
        CheckBox (l, r, 0, colSpan=4,
                  text="Include hinge line",
                  obj=self.exporter_dxf, prop=Exporter_DXF.include_hinge_line,
                  toolTip="Include the current hinge line in the exported DXF.")
        r += 1
        CheckBox (l, r, 0, colSpan=4, 
                  text="Export Bezier based planform to DXF just as polylines", 
                  obj=self.exporter_dxf, prop=Exporter_DXF.always_as_cubic_fit,
                  hide=lambda: not self.exporter_dxf.is_le_te_bezier,
                  toolTip="Export planform as cubic spline fit if your CAD software \n" +
                          "does not support to import Bezier representation of LE and TE")

        l.setColumnMinimumWidth (0,95)
        l.setColumnStretch (4, 5)

        return l


    def _quality_widget(self) -> QWidget:
        """ returns a widget with quality information about the airfoil"""

        exporter = self.exporter_airfoils

        widget = QWidget()
        l = QGridLayout()
        l.setContentsMargins(0, 0, 0, 10)
        l.setHorizontalSpacing(5)
        l.setVerticalSpacing(0)

        if exporter.is_airfoils_quality_good:
            icon   = Icon.SUCCESS
            assess = f"Airfoil geometry quality check passed."
            hint   = f"Ready to export to DXF for CAD construction."
            Label  (l, 0, 0, rowSpan=2, icon=icon, width=30)
            Label  (l, 0, 1, get=assess, height=17, style=style.COMMENT)
            Label  (l, 1, 1, colSpan=3, get=hint, height=17, style=style.COMMENT)
        else:
            icon   = Icon.WARNING
            assess = f"Airfoil geometry quality issues found:"
            hint   = f"Match airfoils with Bezier curves to improve quality."
            Label  (l, 0, 0, rowSpan=4, icon=icon, width=30)
            Label  (l, 0, 1, get=assess, height=17)

            r = 1 
            for airfoil in exporter.airfoils_issues:
                issues = exporter.airfoils_issues[airfoil]
                Label  (l, r, 1, get=f"  - {airfoil}: {issues[0]}", height=17, style=style.COMMENT)
                if len(issues) > 1:
                    ToolButton  (l, r, 2, width=50, height=20,
                        text = f"{len(issues)-1} More",
                        set = lambda airfoil=airfoil: self._show_issues_popup(airfoil),
                        toolTip=lambda issues=issues: '\n'.join(issues))
                r += 1
            # SpaceR   (l, r, stretch=0, height=5)
            # r += 1
            Label  (l, r, 1, colSpan=3, get=hint, height=17, style=style.COMMENT)

        # Keep the issue text and "More" button compact and adjacent.
        l.setColumnMinimumWidth(1, 10)
        l.setColumnStretch(1, 0)
        l.setColumnStretch(2, 0)
        l.setColumnStretch(3, 5)
        widget.setLayout(l)
        return widget


    def _show_issues_popup (self, airfoil : str):
        """Show all current quality issues for the given airfoil in a compact popup menu."""

        exporter = self.exporter_airfoils
        menu = QMenu(self)
        for issue in exporter.airfoils_issues[airfoil]:
            action = menu.addAction(issue)
            action.setEnabled(False)

        menu.exec(QCursor.pos())


    def _toolTip_te_gap (self) -> str:

        return ("The trailing-edge gap is set to one common value for all exported airfoils.\n" +
            "This common thickness is achieved when the exported airfoils are\n" +
            "scaled to their chord length in CAD.")


    def _select_directory (self):
        """ select directory for export"""

        directory = QFileDialog.getExistingDirectory(self, caption="Select Export Directory", directory=self.wing.workingDir)

        if directory: 
            self.exporter_dxf.set_export_dir (directory)                    
            self.refresh()


    def _export_dxf (self, *_):
        """ do export dxf"""

        try:
            dxf_filename = validated_filename(self._dxf_filename, ".dxf")
        except ValueError as error:
            MessageBox.error(self, "Export DXF", str(error))
            return

        try:
            n_airfoils = self.exporter_dxf.do_it(dxf_filename=dxf_filename)
        except OSError as error:
            show_export_error (self, "Export DXF", error)
            return
        
        self.close()

        if self.exporter_dxf.export_airfoils:
            plural = "s" if n_airfoils > 1 else ""
            msg = f"Planform and {n_airfoils} airfoil{plural} exported to {self.exporter_dxf.export_dir}"
        else: 
            msg = f"Planform exported to {self.exporter_dxf.export_dir}"

        self._toast_message(msg)


    def _set_dxf_filename(self, filename: str):
        """Store the unvalidated filename while the user is editing."""

        self._dxf_filename = filename


    @override
    def _on_widget_changed (self):
        """ slot a input field changed - repanel and refresh"""
        self.refresh()


    @override
    def _button_box (self):
        """ returns the QButtonBox with the buttons of self"""

        buttons = QDialogButtonBox.StandardButton.Cancel
        buttonBox = QDialogButtonBox(buttons)

        self._cancel_btn  = buttonBox.button(QDialogButtonBox.StandardButton.Cancel)

        self._export_btn = QPushButton ("&Export", parent=self)
        self._export_btn.setFixedWidth (80)

        buttonBox.addButton (self._export_btn, QDialogButtonBox.ButtonRole.ActionRole)

        return buttonBox 
    



class Dialog_Export_Xflr5 (Dialog_Modal):
    """ 
    Dialog to export xflr5 xml including airfoils to a subdirectory
    """

    _width  = 430

    name = "Export Paneled Planform to Xflr5"
    _export_title = "Export XFLR5"
    _export_subject = "Planform"
    _export_description = ("A Xflr5 XML based wing definition is created from the paneled planform.<br>"
                           "The involved airfoils will be exported as well into the same directory.")
    _help_link = "https://github.com/jxjo/PlanformCreator2/blob/main/doc/PC2_export_to_Xflr5.md"
    _help_link_label = "how to use the export in Xflr5"

    def __init__ (self, *args, **kwargs): 

        self._export_btn : QPushButton = None
        self._cancel_btn : QPushButton = None 

        super().__init__ ( *args, **kwargs)

        # connect dialog buttons
        self._cancel_btn.clicked.connect  (self.close)
        self._export_btn.clicked.connect (self._export_xml)


    @property
    def wing (self) -> Wing:
        return self.dataObject
    
    @property
    def exporter_xflr5 (self) -> Exporter_Xflr5:
        """ the model xflr5 exporter"""
        return self.wing.exporter_xflr5


    @property
    def xml_exporter (self) -> Exporter_Xflr5:
        """Return the exporter for this XML dialog."""
        return self.exporter_xflr5


    @property
    def exporter_airfoils (self) -> Exporter_Airfoils:
        """Return the airfoil exporter associated with the XML exporter."""
        return self.xml_exporter.exporter_airfoils


    def _init_layout(self) -> QLayout:

        l = QGridLayout()
        self._output_filename = self.xml_exporter.export_filename
        r = 0 
        Label  (l,r,0, colSpan=5, style=style.COMMENT, height=40,
                get=self._export_description)
        if self._help_link:
            r += 1
            link_label = Label  (l,r,0, colSpan=5, style=style.COMMENT, height=20,
                                 get=f'See <a href="{self._help_link}">{self._help_link_label}</a>')
            link_label.setOpenExternalLinks (True)
        r += 1
        SpaceR   (l, r, height=5, stretch=0) 
        r += 1 
        Field(l, r, 0, width=250, lab="File Name",
              get=lambda: self._output_filename,
              set=lambda filename: setattr(self, "_output_filename", filename),
              toolTip="Enter a file name; .xml is added automatically if omitted.")
        r += 1 
        Field    (l,r,0, width=250, lab="To Directory", get=lambda:self.xml_exporter.export_dir)
        ToolButton(l,r,2, icon=Icon.OPEN, set=self._select_directory)
        r += 1
        CheckBox (l,r,1, colSpan=2, text= "Clear directory before export",
                  obj=self.xml_exporter, prop=Exporter_Xflr5.clear_export_dir)

        r += 1
        SpaceR   (l, r, stretch=0, height=15) 
        r += 1
        CheckBox (l,r,0, colSpan=2, text= "Use airfoils nick name",
                  obj=self.exporter_airfoils, prop=Exporter_Airfoils.use_nick_name)
        r += 1
        CheckBox (l,r,0, colSpan=2, text= "Set flap angle",
                  obj=self.exporter_airfoils, prop=Exporter_Airfoils.set_flap)
        FieldF   (l,r,1, width=60, step=0.1, lim=(-20,20), dec=1, unit='°', 
                  obj=self.exporter_airfoils, prop=Exporter_Airfoils.flap_angle,
                  disable=lambda: not self.exporter_airfoils.set_flap)
        r += 1
        Label  (l,r,0, colSpan=5, style=style.COMMENT,
                get="      The hinge position will be set according to the flap hinge line",
                hide=lambda: not self.exporter_airfoils.set_flap)

        l.setColumnMinimumWidth (0,95)
        l.setColumnStretch (4, 5)

        return l


    def _select_directory (self):
        """ select directory for export"""

        directory = QFileDialog.getExistingDirectory(self, caption="Select directory for export",
                                                     directory=self.wing.workingDir)

        if directory: 
            self.xml_exporter.set_export_dir (directory)
            self.refresh()


    def _export_xml (self, *_):
        """Export the XML definition and airfoils."""

        try:
            filename = validated_filename(self._output_filename, ".xml")
        except ValueError as error:
            MessageBox.error(self, self._export_title, str(error))
            return

        try:
            n_airfoils = self.xml_exporter.do_it(filename=filename)
        except OSError as error:
            show_export_error (self, self._export_title, error)
            return
        
        self.close()

        plural = "s" if n_airfoils > 1 else ""
        self._toast_message(f"{self._export_subject} ({filename}) and {n_airfoils} airfoil{plural} exported to {self.xml_exporter.export_dir}")


    @override
    def _on_widget_changed (self):
        """ slot a input field changed - repanel and refresh"""
        self.refresh()


    @override
    def _button_box (self):
        """ returns the QButtonBox with the buttons of self"""

        buttons = QDialogButtonBox.StandardButton.Cancel
        buttonBox = QDialogButtonBox(buttons)

        self._cancel_btn  = buttonBox.button(QDialogButtonBox.StandardButton.Cancel)

        self._export_btn = QPushButton ("&Export", parent=self)
        self._export_btn.setFixedWidth (80)

        buttonBox.addButton (self._export_btn, QDialogButtonBox.ButtonRole.ActionRole)

        return buttonBox 
    



class Dialog_Export_Flow5 (Dialog_Export_Xflr5):
    """Dialog to export a flow5 plane and its airfoils."""

    name = "Export Paneled Planform to flow5"
    _export_title = "Export flow5"
    _export_subject = "Plane"
    _export_description = ("A flow5 plane containing the paneled wing is created.<br>"
                           "Import the airfoils saved alongside it into flow5 before the plane.")
    _help_link = "https://github.com/jxjo/PlanformCreator2/blob/main/doc/PC2_export_to_flow5.md"
    _help_link_label = "how to use the export in flow5"


    @property
    @override
    def xml_exporter (self) -> Exporter_Flow5:
        """Return the flow5 plane exporter."""
        return self.wing.exporter_flow5




class Dialog_Export_FLZ (Dialog_Modal):
    """ 
    Dialog to export FLZ vortex file to a subdirectory
    """

    _width  = 430

    name = "Export Paneled Planform to FLZ vortex"

    def __init__ (self, *args, **kwargs): 

        self._export_btn : QPushButton = None
        self._cancel_btn : QPushButton = None 

        super().__init__ ( *args, **kwargs)

        # connect dialog buttons
        self._cancel_btn.clicked.connect  (self.close)
        self._export_btn.clicked.connect (self._export_flz)


    @property
    def wing (self) -> Wing:
        return self.dataObject
    
    @property
    def exporter_flz (self) -> Exporter_FLZ:
        """ the model flz exporter"""
        return self.wing.exporter_flz

    @property
    def exporter_airfoils (self) -> Exporter_Airfoils:
        """ the airfoils exporter of exporter flz"""
        return self.exporter_flz.exporter_airfoils


    def _init_layout(self) -> QLayout:

        l = QGridLayout()
        self._output_filename = self.exporter_flz.flz_filename
        r = 0 
        Label    (l,r,0, colSpan=5, style=style.COMMENT, height=40,
                  get="A FLZ vortex project file is created from the paneled planform.<br>"+
                      "The involved airfoils are part of this project file.")
        r += 1
        SpaceR   (l, r, height=5, stretch=0) 
        r += 1 
        Field(l, r, 0, width=250, lab="File Name",
              get=lambda: self._output_filename,
              set=lambda filename: setattr(self, "_output_filename", filename),
              toolTip="Enter a file name; .flz is added automatically if omitted.")
        r += 1 
        Field    (l,r,0, width=250, lab= "To Directory", get=lambda:self.exporter_flz.export_dir)
        ToolButton(l,r,2, icon=Icon.OPEN, set=self._select_directory)
        r += 1
        SpaceR   (l, r, stretch=0, height=15) 
        r += 1
        CheckBox (l,r,0, colSpan=2, text= "Use airfoils nick name",
                  obj=self.exporter_airfoils, prop=Exporter_Airfoils.use_nick_name)

        l.setColumnMinimumWidth (0,95)
        l.setColumnStretch (4, 5)

        return l


    def _select_directory (self):
        """ select directory for export"""

        directory = QFileDialog.getExistingDirectory(self, caption="Select directory for export",
                                                     directory=self.wing.workingDir)
        if directory: 
            self.exporter_flz.set_export_dir (directory)                    
            self.refresh()


    def _export_flz (self, *_):
        """ do export flz"""

        try:
            filename = validated_filename(self._output_filename, ".flz")
        except ValueError as error:
            MessageBox.error(self, "Export FLZ", str(error))
            return

        try:
            self.exporter_flz.do_it(filename=filename)
        except OSError as error:
            show_export_error (self, "Export FLZ", error)
            return

        self.close()

        self._toast_message(f"{filename} exported to {self.exporter_flz.export_dir}")


    @override
    def _on_widget_changed (self):
        """ slot a input field changed"""
        self.refresh()


    @override
    def _button_box (self):
        """ returns the QButtonBox with the buttons of self"""

        buttons = QDialogButtonBox.StandardButton.Cancel
        buttonBox = QDialogButtonBox(buttons)

        self._cancel_btn  = buttonBox.button(QDialogButtonBox.StandardButton.Cancel)

        self._export_btn = QPushButton ("&Export", parent=self)
        self._export_btn.setFixedWidth (80)

        buttonBox.addButton (self._export_btn, QDialogButtonBox.ButtonRole.ActionRole)

        return buttonBox 



class Dialog_Export_STL (Dialog_Modal):
    """ 
    Dialog to export the 3D wing as STL file to a subdirectory
    """

    _width  = 430

    name = "Export 3D Wing as STL"

    # --------------------------------------------------------

    class Diagram_STL (Diagram):
        """ The Diagram with the 3D preview of the STL export """

        _width  = (400, None)
        _height = (330, None)

        def __init__(self, *args, **kwargs):

            super().__init__(*args, **kwargs)

            self.graph_layout.setContentsMargins (5,5,5,5)   


        def replot (self, refit=False):
            """ replot after an option changed - refit the root region (keeping the viewing angle) if the scale changed """
            self.refresh (also_viewRange=False)
            if refit:
                self._item.refit_close_up ()


        def create_diagram_items (self):
            """ create the preview item - None if 3D is not available """
            try:
                self._item = Item_Wing_STL_3d (self, self._dataObject)
                self._add_item (self._item, 0, 0)
            except RuntimeError as error:
                logger.warning (f"STL preview unavailable: {error}")
                self._item = None


        @override
        def create_view_panel (self):
            """ no view_panel """
            pass

    # --------------------------------------------------------

    def __init__ (self, *args, **kwargs): 

        self._export_btn : QPushButton = None
        self._cancel_btn : QPushButton = None 
        self._diagram    : Dialog_Export_STL.Diagram_STL | None = None
        self._preview_key = None                                # options shown in the preview

        if Diagram_Item_3D.check_ready():
            self._width = 880                                   # room for the preview

        super().__init__ ( *args, **kwargs)

        # connect dialog buttons
        self._cancel_btn.clicked.connect  (self.close)
        self._export_btn.clicked.connect (self._export_stl)


    @property
    def wing (self) -> Wing:
        return self.dataObject
    
    @property
    def exporter_stl (self) -> Exporter_STL:
        """ the model stl exporter"""
        return self.wing.exporter_stl


    def _init_layout(self) -> QLayout:

        l = QGridLayout()
        self._stl_filename = self.exporter_stl.stl_filename
        r = 0 
        Label  (l,r,0, colSpan=5, style=style.COMMENT, height=40,
                get="The surface of the 3D wing is written as binary STL file.")
        r += 1
        SpaceR (l, r, height=5, stretch=0) 
        r += 1
        Field  (l,r,0, width=250, lab="File Name",
                get=lambda: self._stl_filename,
                set=lambda filename: setattr(self, "_stl_filename", filename),
                toolTip="Enter a file name; .stl is added automatically if omitted.")
        r += 1
        Field  (l,r,0, width=250, lab="To Directory", get=lambda:self.exporter_stl.export_dir)
        ToolButton(l,r,2, icon=Icon.OPEN, set=self._select_directory)
        r += 1
        CheckBox (l,r,1, colSpan=2, text="Clear directory before export",
                  obj=self.exporter_stl, prop=Exporter_STL.clear_export_dir)

        r += 1
        SpaceR (l, r, stretch=0, height=15) 
        r += 1
        Label    (l,r,0, get="Unit")
        ComboBox (l,r,1, width=80, options=list(Exporter_STL.UNITS),
                  get=lambda: self.exporter_stl.unit, set=self.exporter_stl.set_unit)
        r += 1
        CheckBox (l,r,0, colSpan=4, text="Full wing",
                  obj=self.exporter_stl, prop=Exporter_STL.full_wing,
                  toolTip="Export both wing halves as two separate closed objects.")
        r += 1
        CheckBox (l,r,0, colSpan=4, text="Include fuselage gap",
                  obj=self.exporter_stl, prop=Exporter_STL.fuselage,
                  disable=lambda: not self.exporter_stl.full_wing or self.wing.fuselage_width <= 0,
                  toolTip="Move the wing halves apart by the fuselage width.")
        r += 1
        CheckBox (l,r,0, colSpan=4, text="Fine mesh",
                  obj=self.exporter_stl, prop=Exporter_STL.fine_mesh,
                  toolTip="Use a finer surface mesh than in the 3D view - larger file.")

        l.setColumnMinimumWidth (0,95)
        l.setColumnStretch (4, 5)

        # 3D preview to the right of the options

        if Diagram_Item_3D.check_ready():
            diagram = self.Diagram_STL (self, self.exporter_stl)
            if diagram._item is not None:
                self._diagram     = diagram
                self._preview_key = self._options_key()
                l.addWidget (diagram, 0, 5, r + 1, 1)
                l.setColumnStretch (4, 0)
                l.setColumnStretch (5, 1)

        return l


    def _options_key (self) -> tuple:
        """ the options which change the exported surface """
        e = self.exporter_stl
        return (e.unit, e.full_wing, e.fuselage_width, e.fine_mesh)


    def _select_directory (self):
        """ select directory for export"""

        directory = QFileDialog.getExistingDirectory(self, caption="Select Export Directory", directory=self.wing.workingDir)

        if directory: 
            self.exporter_stl.set_export_dir (directory)                    
            self.refresh()


    def _export_stl (self, *_):
        """ do export stl"""

        try:
            filename = validated_filename(self._stl_filename, ".stl")
        except ValueError as error:
            MessageBox.error(self, "Export STL", str(error))
            return

        try:
            n_triangles = self.exporter_stl.do_it(stl_filename=filename)
        except OSError as error:
            show_export_error (self, "Export STL", error)
            return

        self.close()

        self._toast_message(f"{filename} ({n_triangles} triangles) exported to {self.exporter_stl.export_dir}")


    @override
    def _on_widget_changed (self):
        """ slot a input field changed - repanel and refresh - replot the preview if the surface changed """
        self.refresh()

        if self._diagram is not None and self._options_key() != self._preview_key:
            unit_changed      = self._options_key()[0] != self._preview_key[0]
            self._preview_key = self._options_key()
            self._diagram.replot (refit=unit_changed)


    @override
    def _button_box (self):
        """ returns the QButtonBox with the buttons of self"""

        buttons = QDialogButtonBox.StandardButton.Cancel
        buttonBox = QDialogButtonBox(buttons)

        self._cancel_btn  = buttonBox.button(QDialogButtonBox.StandardButton.Cancel)

        self._export_btn = QPushButton ("&Export", parent=self)
        self._export_btn.setFixedWidth (80)

        buttonBox.addButton (self._export_btn, QDialogButtonBox.ButtonRole.ActionRole)

        return buttonBox 




class Dialog_Export_STEP (Dialog_Modal):
    """ 
    Dialog to build the smooth closed solid of the wing and to export it as STEP file (mold making) - design §8.4

    Thin wrapper of Diagram_Step which has the logic, the panels and the diagram items. 
    The Export button writes the solid built by Diagram_Step
    """

    _width  = (1300, None)
    _height = (820, None)

    name = "Export 3D Wing as STEP"

    def __init__ (self, *args, **kwargs): 

        self._export_btn   : QPushButton = None
        self._close_btn    : QPushButton = None 
        self._diagram      : Diagram_Step | None = None

        # resizable - the diagram area grows
        flags = (Qt.WindowType.Dialog | Qt.WindowType.CustomizeWindowHint | Qt.WindowType.WindowTitleHint |
                 Qt.WindowType.WindowSystemMenuHint | Qt.WindowType.WindowCloseButtonHint | 
                 Qt.WindowType.WindowMaximizeButtonHint)

        super().__init__ ( *args, flags=flags, close_button_only=False, **kwargs)

        l = self._panel.layout()
        l.setContentsMargins(QMargins(0, 0, 0, 0))

        # connect dialog buttons and the state of the diagram 
        self._close_btn.clicked.connect  (self.close)
        self._export_btn.clicked.connect (self._export_step)
        self._diagram.sig_state_changed.connect (self._refresh_buttons)
        self._refresh_buttons ()


    @property
    def wing (self) -> Wing:
        return self.dataObject


    @property
    @override
    def widgets (self) -> list[Widget]:
        """ no own widgets - Diagram_Step handles the changes of its widgets """
        return []


    def _init_layout(self) -> QLayout:

        self._diagram = Diagram_Step (self, lambda: self.wing)

        l = QVBoxLayout()
        l.setContentsMargins (0, 0, 0, 0)
        l.addWidget (self._diagram, stretch=1)
        return l


    @override
    def refresh (self, disable=None):
        self._diagram.refresh_all ()


    def _refresh_buttons (self):
        """ enable Export if the solid is built """
        self._export_btn.setEnabled (self._diagram.is_exportable)


    def _export_step (self, *_):
        """ write the built solid of the diagram to the STEP file """

        exporter_step = self._diagram.exporter_step

        try:
            filename = validated_filename (self._diagram.step_filename, ".step")
        except ValueError as error:
            MessageBox.error (self, "Export STEP", str(error))
            return

        QApplication.setOverrideCursor (Qt.CursorShape.WaitCursor)
        try:
            exporter_step.do_it (step_filename=filename)
        except OSError as error:
            QApplication.restoreOverrideCursor ()
            show_export_error (self, "Export STEP", error)
            return
        QApplication.restoreOverrideCursor ()

        self.close()
        self._toast_message(f"{filename} exported to {exporter_step.export_dir}")


    @override
    def _button_box (self):
        """ returns the QButtonBox with the buttons of self"""

        buttonBox = QDialogButtonBox (QDialogButtonBox.StandardButton.Close)
        self._close_btn = buttonBox.button (QDialogButtonBox.StandardButton.Close)

        self._export_btn = QPushButton ("&Export", parent=self)
        self._export_btn.setFixedWidth (80)

        buttonBox.addButton (self._export_btn, QDialogButtonBox.ButtonRole.ActionRole)

        return buttonBox 



class Dialog_Rename (Dialog_Modal):
    """ 
    Dialog to rename a planform file
    """

    _width  = 300
    _height = 120

    name = "Rename Planform"

    def __init__ (self, *args, **kwargs): 

        self._rename_btn : QPushButton = None
        self._cancel_btn : QPushButton = None 

        self._fileName_new : str = ""

        super().__init__ ( *args, **kwargs)

        # connect dialog buttons
        self._cancel_btn.clicked.connect  (self.close)
        self._rename_btn.clicked.connect (self._rename_planform)


    @property
    def wing (self) -> Wing:
        return self.dataObject
    
    @property
    def fileName_new (self) -> str:
        return self._fileName_new
    
    def set_fileName_new (self, fileName_new : str):
        self._fileName_new = fileName_new


    def _init_layout(self) -> QLayout:

        l = QGridLayout()
        r = 0 
        r += 1
        SpaceR (l, r, height=5) 
        r += 1 
        Field  (l,r,0, width=150, lab= "New Name", get=lambda:self.fileName_new, set=self.set_fileName_new)
        r += 1
        SpaceR (l, r, height=5, stretch=2) 
        l.setColumnMinimumWidth (0,80)
        l.setColumnStretch (3,2)

        return l

    def _check_fileName_new (self, fileName_new : str) -> bool:
        """ check if new filename is valid"""

        fileName_new = fileName_new.strip()
        if fileName_new.lower().endswith(".pc2"):
            MessageBox.error (self, "Rename Planform", "Please enter a planform name without file extension '.pc2'.")
            return False

        try:
            fileName_new = validated_filename(fileName_new)
        except ValueError as error:
            MessageBox.error(self, "Rename Planform", str(error))
            return False
        self._fileName_new = fileName_new

        if fileName_new.lower() == self.wing.parm_path.stem.lower():
            MessageBox.error(self, "Rename Planform", "The new planform name is identical to the current name.")
            return False

        if self.wing.workingDir:
            pathFileName_abs =  os.path.join(self.wing.workingDir, fileName_new + ".pc2")
        else: 
            pathFileName_abs =  fileName_new + ".pc2"
        
        if not os.path.isabs (pathFileName_abs):
            pathFileName_abs = os.path.abspath(pathFileName_abs)       # will insert cwd 

        if os.path.isfile (pathFileName_abs):
            MessageBox.error (self, "Rename Planform", 
                              f"A planform with name <b>{self.fileName_new}</b> already exists.<br>" +
                              "Please choose a different name.")
            return False

        return True


    def _rename_planform (self, *_):
        """ do rename planform"""

        if not self._check_fileName_new (self.fileName_new):
            return
        
        old_name = self.wing.parm_path.name
        self.wing.set_parm_fileName_new (self.fileName_new)

        if old_name != self.wing.parm_path.name:

            self.close()

            msg = f"Planform renamed from <b>{old_name}</b> to <b>{self.wing.parm_path.name}</b>"
            self._toast_message(msg, toast_style=style.GOOD)

        else:
            msg = f"Rename planform from <b>{old_name}</b> to <b>{self.wing.parm_path.name}</b> failed."
            MessageBox.error (self,"Rename Planform", msg, min_width=300)
            self.close()



    @override
    def _on_widget_changed (self):
        """ slot a input field changed"""
        self.refresh()


    @override
    def _button_box (self):
        """ returns the QButtonBox with the buttons of self"""

        buttons = QDialogButtonBox.StandardButton.Cancel
        buttonBox = QDialogButtonBox(buttons)

        self._cancel_btn  = buttonBox.button(QDialogButtonBox.StandardButton.Cancel)

        self._rename_btn = QPushButton ("&Rename", parent=self)
        self._rename_btn.setFixedWidth (80)

        buttonBox.addButton (self._rename_btn, QDialogButtonBox.ButtonRole.ActionRole)

        return buttonBox 
    



class Dialog_Edit_Image (Dialog_Modal):
    """ 
    Dialog to define image settings for background image
    """

    _width  = (1150, None)
    _height = (670, None)

    name = "Adjust Background Image"

    # --------------------------------------------------------

    class Diagram_Image (Diagram):
        """ The Diagram showing the image  """

        sig_scale_point_changed     = pyqtSignal ()                    # one of the scaler points was changed


        def __init__(self, *args, **kwargs):

            self._image_artist : Image_Artist = None 
            self._plotItem : pg.PlotItem = None  

            super().__init__(*args, **kwargs)

            self.graph_layout.setContentsMargins (10,10,10,10)  # default margins


        @property
        def img_def (self) -> Image_Definition:
            return self._dataObject


        def create_diagram_items (self):
            """ create all plot Items and add them to the layout """

            self._plotItem = pg.PlotItem ()

            self._add_item (self._plotItem, 0, 0)

            # add the artist
            self._image_artist = Image_Artist (self._plotItem, None, image_def=self.img_def, show=True)
            self._image_artist.sig_scale_point_changed.connect  (self.sig_scale_point_changed.emit)


        def setup_viewRange (self):
            """ define view range of this plotItem"""
            
            # setup view range 
            viewBox = self._plotItem.getViewBox()
            viewBox.autoRange (padding=0.05)                   
            viewBox.setAspectLocked()
            viewBox.invertY(True)
            self._plotItem.showGrid(x=False, y=False)
            self._plotItem.showAxis('left', show=False)
            self._plotItem.showAxis('bottom', show=False)


        @override
        def refresh(self):
            """ overridden as we do not have Diagram_Items"""
            self._image_artist.refresh()
            self.setup_viewRange ()


        @override
        def showEvent (self, ev):
            """ overridden as we do not have Diagram_Items"""
            self.refresh()


        @override
        def create_view_panel (self):
            """ no view_panel"""
            pass


    # --------------------------------------------------------

    def __init__ (self, *args, **kwargs): 

        self._ok_btn     : QPushButton = None
        self._close_btn  : QPushButton = None 

        self._diagram : Dialog_Edit_Image.Diagram_Image = None

        super().__init__ ( *args, **kwargs)

        self.setWindowTitle (f"{self.name}   [{self.img_def.filename}]")

        # connect dialog buttons
        self._close_btn.clicked.connect  (self.close)

        # connect scale point moved in diagra 
        self._diagram.sig_scale_point_changed.connect (self.refresh) 

        # initial plot of diagram 
        self._diagram.refresh()  


    @property
    def img_def (self) -> Image_Definition:
            return self.dataObject


    # -------------------------------------------------------------------

    def _init_layout(self) -> QLayout:

        l = QGridLayout()
        r,c = 0,0 
        # SpaceR (l, r, stretch=0, height=5) 
        # r += 1
        Label  (l,r,c, colSpan=10, height=30,
                get="Adjust the image so that it can be used as a background by changing the orientation, colors and scaling.\n")

        # create image diagram 

        self._diagram = self.Diagram_Image (self, self.img_def)
 
        r += 1
        l.addWidget (self._diagram, r, c, 1, 10)        
        l.setRowStretch (r,1)    

        # ---

        SpaceR (l, r, stretch=0, height=20) 
        c += 1
        r += 1 
        Label    (l,r,c,   get="Orientation:")
        CheckBox (l,r,c+1, text= "Mirror horizontal", obj=self.img_def, prop=Image_Definition.mirrored_horizontal)
        CheckBox (l,r,c+3, text= "Mirror vertical",   obj=self.img_def, prop=Image_Definition.mirrored_vertical)
        CheckBox (l,r,c+5, text= "Rotate by 90°",     obj=self.img_def, prop=Image_Definition.rotated)
        Label    (l,r,c+8, get="Leading edge should be at top, planform root should be on the right", style=style.COMMENT)

        r += 1 
        Label    (l,r,c,   get="Coloring:")
        CheckBox (l,r,c+1, text= "Invert color", obj=self.img_def, prop=Image_Definition.invert)
        CheckBox (l,r,c+3, text= "Remove 'red'", obj=self.img_def, prop=Image_Definition.remove_red)
        Label    (l,r,c+5, get="More white")
        Slider   (l,r,c+6, obj=self.img_def, prop=Image_Definition.black_level, step=5, dec=0, lim=(0,130))
        Label    (l,r,c+7, get="More black")
        Label    (l,r,c+8, get="The image should have a dark background with a clearly visible contour", style=style.COMMENT)

        r += 1 
        Label    (l,r,c,   get="Scaling:")
        Label    (l,r,c+1, colSpan=7, get="Move the mouse helper to root of leading edge and to the very tip", style=style.COMMENT)

        l.setColumnMinimumWidth (0,40)
        l.setColumnMinimumWidth (c,  100)
        l.setColumnMinimumWidth (c+2,20)
        l.setColumnMinimumWidth (c+4,20)
        l.setColumnMinimumWidth (8,70)
        l.setColumnStretch (9,4)

        return l


    @override
    def _on_widget_changed (self):
        """ slot a input field changed - repanel and refresh"""
        self.refresh()


    @override
    def refresh (self):
        """ refresh widgets and image"""
        super().refresh()
        self._diagram.refresh ()                          # will reload 


    @override
    def _button_box (self):
        """ returns the QButtonBox with the buttons of self"""

        buttonBox = QDialogButtonBox (QDialogButtonBox.StandardButton.Close) #  | QDialogButtonBox.StandardButton.Cancel)

        self._close_btn  = buttonBox.button(QDialogButtonBox.StandardButton.Close)

        return buttonBox 
    



class Dialog_Select_Template (Dialog_Modal):
    """ 
    Dialog to select a template PC2 file to create a new planform
    """

    class Item_Thumbnail (Diagram_Item):
        """ 
        Diagram (Plot) Item for a single wing as Thumbnail
        """

        name        = "Planform"                                # used for link and section header 
        title       = "Wing name"                 
        subtitle    = "dynamic"                                 # will be set dynamically 

        min_width   = 200                                       # min size needed - see below 
        min_height  = 50 

        show_buttons = False                                    # hide resize buttons
        show_coords  = False                                    # hide coordinates

        sig_wing_selected         = pyqtSignal(Wing)            # self was clicked 

        def __init__(self, *args, **kwargs):

            super().__init__(*args, **kwargs)
    
            # set margins (inset) of self 
            self.setContentsMargins ( 300,10,0,10)

            # make scene clickable to add wing section 
            #   delayed as during init scene is not yet available
            QTimer().singleShot (10, self._connect_scene_mouseClick)

        @property
        def wing (self) -> Wing: 
            return self._dataObject

        @property
        def planform (self) -> Planform:
            return self.wing.planform


        @override
        def plot_title(self, **kwargs):
            text_with_br = self.wing.description.replace ("\n", "<br/>")      # textItem needs <br>
            super().plot_title (title=self.wing.name, title_size=Artist.SIZE_NORMAL,
                                subtitle = text_with_br, offset=(10,10), **kwargs)


        @override
        def paint (self, painter, option, widget):           
            """ highlight selected item """
            # overloaded to paint background depending on hover state
            # re-paint is initialized by self.update in hoverEvent
            if self.mouseHovering:
                color = pg.mkColor ("lightskyblue")
                color.setAlphaF (0.4)
                brush = pg.mkBrush(color)
            else: 
                brush = pg.mkBrush("black")
            painter.setBrush(brush)
            painter.drawRect(self.boundingRect())
 
            super().paint(painter, option, widget)


        @override
        def hoverEvent(self, ev):
            super().hoverEvent (ev)
            # will do a re-paint (which will change background) 
            self.update()


        def _connect_scene_mouseClick (self): 
            """ connect mouse click in scene to slot"""           

            scene : pg.GraphicsScene = self.scene()
            if scene:  scene.sigMouseClicked.connect (self._scene_clicked)


        def _scene_clicked (self, ev : MouseClickEvent):
            """ slot - mouse click in scene of self    """ 
        
            # was the scene click in my geometry rectangle?
            if self.geometry().contains (ev._scenePos):
                ev.accept()
                self.sig_wing_selected.emit (self.wing)


        @override
        def setup_artists (self):
            """ create and setup the artists of self"""
            self._add_artist (Planform_Artist       (self, lambda: self.planform, as_contour=True, show_mouse_helper=False))
            self._add_artist (Ref_Line_Artist       (self, lambda: self.planform, mode=mode.REF_TO_PLAN, show_mouse_helper=False))
    

        @override
        def setup_viewRange (self):
            """ define view range of this plotItem"""
            self.viewBox.autoRange (padding=0.05)                   # first ensure best range x,y 
            self.viewBox.setAspectLocked()
            self.viewBox.invertY(True)
            self.showGrid(x=False, y=False)
            self.showAxis('left', show=False)
            self.showAxis('bottom', show=False)


    # --------------------------------------------------------


    class Diagram_Templates (Diagram):
        """ Diagram with a list of planform Thumbnail items   """

        sig_wing_selected         = pyqtSignal(Wing)             # self was clicked 

        def __init__(self, *args, **kwargs):
            super().__init__(*args, **kwargs)

            self.graph_layout.setContentsMargins (10,10,10,10)  # default margins
            self.graph_layout.setVerticalSpacing (10)   
            
            if not self.template_wings: 
                self._message_show ("No template files available")


        @property
        def template_wings (self) -> list [Wing]:
            return self._dataObject


        def create_diagram_items (self):
            """ create all plot Items and add them to the layout """
            for i, wing in enumerate (self.template_wings):
                item = Dialog_Select_Template.Item_Thumbnail (self,wing)
                self._add_item (item, i, 0)

                item.sig_wing_selected.connect (self._on_wing_selected)

        @override
        def create_view_panel (self):
            """ no view_panel"""
            pass

        def _on_wing_selected (self, aWing):
            self.sig_wing_selected.emit (aWing)



    # --- The Dialog ----------------------------------------------------

    _width  = 600
    _height = 650

    name = "Select a Template for a new Wing"

    # --------------------------------------------------------

    def __init__ (self, *args, **kwargs): 

        self._ok_btn     : QPushButton = None
        self._cancel_btn : QPushButton = None 
        self._template_file_selected = None

        self._diagram : Dialog_Select_Template.Diagram_Templates = None

        super().__init__ ( *args, **kwargs)

        # sanity - check template wings exist 
        if self._template_wings() == []:
            MessageBox.error (None, "Select Template", 
                              "No template files found in the template directory.<br>" +
                              "Please copy some .pc2 template files into the template directory:<br><br>" +
                              f"<b>{self.template_dir}</b>")
            raise FileNotFoundError ("No template files found.")


        self._panel.layout().setContentsMargins (QMargins(0, 0, 0, 0))  # no borders in central panel 

        self.setWindowTitle (f"{self.name}")

        # connect dialog buttons
        self._cancel_btn.clicked.connect  (self.close)

        # connect Diagram wing selected
        self._diagram.sig_wing_selected.connect (self._on_wing_selected)

        # initial plot of diagram 
        self._diagram.refresh()  


    @property
    def template_dir (self) -> list [Wing]:
            return self.dataObject

    @property
    def template_file_selected (self) ->str:
        """ the final selected template file"""
        return self._template_file_selected
    

    def _template_wings (self) -> list[Wing]: 
        """ returns a list of template wings from template_dir"""

        wings = []

        if os.path.isdir (self.template_dir):
            pc2_files = fnmatch.filter(os.listdir(self.template_dir), '*.pc2')
            pc2_files = [os.path.normpath(os.path.join(self.template_dir, f)) \
                                for f in pc2_files if os.path.isfile(os.path.join(self.template_dir, f))]
            pc2_files =  sorted (pc2_files, key=str.casefold)
        else:
            pc2_files = []   

        for pc2_file in pc2_files:

            wings.append (Wing (pc2_file))

        return wings


    def _on_wing_selected (self, aWing: Wing):

        self._template_file_selected = aWing._parm_pathFileName
        self.close()


    # -------------------------------------------------------------------

    def _init_layout(self) -> QLayout:

        l = QGridLayout()

        # create image diagram 
        self._diagram = self.Diagram_Templates (self, self._template_wings())
        l.addWidget (self._diagram, 0, 0, 1, 10)        
 
        l.setRowStretch (0,1)    
        l.setColumnStretch (0,1)    

        return l


    @override
    def _button_box (self):
        """ returns the QButtonBox with the buttons of self"""

        buttonBox = QDialogButtonBox (QDialogButtonBox.StandardButton.Cancel) # QDialogButtonBox.StandardButton.Ok  | 

        self._ok_btn     = buttonBox.button(QDialogButtonBox.StandardButton.Ok)
        self._cancel_btn = buttonBox.button(QDialogButtonBox.StandardButton.Cancel)

        return buttonBox 
    

# --------------------------------------------------------


class Dialog_Description (Dialog_Modeless):

    """ a small text editor to edit the wing description"""

    _width  = 300
    _height = 80

    name = "Description"

    def __init__ (self, *args, **kwargs): 
        super().__init__ ( *args, **kwargs)

        self._panel.layout().setContentsMargins (QMargins(0, 0, 0, 0))  # no borders in central panel 


    @property
    def wing (self) -> Wing:
        return self.dataObject


    def _init_layout(self) -> QLayout:

        l = QGridLayout()

        self._qtextEdit = QTextEdit () 
        self._qtextEdit.setPlaceholderText ("Enter a description ...")  
        self._qtextEdit.setPlainText (self.wing.description)  
        self._qtextEdit.textChanged.connect (lambda: self._on_widget_changed(self._qtextEdit))

        l.addWidget (self._qtextEdit, 0,0)
        l.setRowStretch (0,1)    
        l.setColumnStretch (0,1)    

        return l


    @override 
    def _on_widget_changed(self, widget):

        # from QTextEdit to Wing
        text = self._qtextEdit.toPlainText ()
        self.wing.set_description (text)

        return super()._on_widget_changed(widget)   



class Dialog_Edit_Paneling (Dialog_Modal):
    """ 
    Dialog to edit / define paneling options of a Paneled Planform
    """

    _width  = 400
    # _height = 400

    name = "Define Paneling"

    sig_paneling_changed     = pyqtSignal ()                    # one of the parameters changed

    # --------------------------------------------------------

    def __init__ (self, *args, **kwargs): 

        self._close_btn  : QPushButton = None 
        self._panel_header : Edit_Panel = None
        self._panel_strategy : Edit_Panel = None

        super().__init__ ( *args, **kwargs)

        l = self._panel.layout()
        l.setContentsMargins(QMargins(0, 0, 0, 0))

        # connect dialog buttons
        self._close_btn.clicked.connect  (self.close)
        self._reset_btn.clicked.connect  (self._on_reset)

        # connect widgets change to signal parent
        # for w in self.widgets:
        #     w.sig_changed.connect (self._on_field_changed)


    @property
    def mesh (self) -> Planform_Mesh:
            return self.dataObject

    @property
    def wingSections (self) -> WingSections:
            return self.mesh.wingSections


    @property
    def is_planform_trapezoidal (self) -> bool:
        """ True if parent planform is (already) trapezoidal"""

        return self.mesh.parent_planform._n_distrib.isTrapezoidal

    # -------------------------------------------------------------------

    @override
    def _init_layout(self) -> QLayout:

        l = QVBoxLayout()

        l.addWidget (self.panel_header)
        l.addWidget (self.panel_strategy, stretch=1)
        l.setSpacing(3)
        return l


    @property
    def panel_header (self) -> Edit_Panel:
        """Return paneling controls specific to the header."""

        if self._panel_header is None:

            l = QGridLayout()
            r, c = 0, 0

            Label       (l,r,c,colSpan=3,
                        get="Select mesh type ",
                        style=style.COMMENT)
            r += 1
            Label       (l,r,c, get="Mesh type")
            tip = lambda: ("Only trapezoidal mesh is possible for trapezoidal planforms."
                           if self.is_planform_trapezoidal else
                           "Use smooth for best results with Bezier-based planforms.\n"
                           "Use trapezoidal to preview exports to XFLR5, flow5, or FLZ Vortex.")
            ComboBox    (l,r,c+1, width=100,
                        obj=self.mesh, prop=Planform_Mesh.strategy_name,
                        options=self.mesh.strategy_names,
                        disable=lambda: self.is_planform_trapezoidal,
                        toolTip=tip)

            l.setColumnMinimumWidth (0,80)
            l.setColumnStretch (2, 2)

            self._panel_header = Edit_Panel (
                    layout=l, has_head=False)

        return self._panel_header


    @property
    def panel_strategy (self) -> Edit_Panel:
        """Return controls for the active mesh strategy."""

        if self._panel_strategy is None:

            trapezoidal = self.mesh.strategy_trapezoidal
            smooth = self.mesh.strategy_smooth
            strategy = lambda: self.mesh.strategy

            l = QGridLayout()
            r, c = 0, 0

            r += 1
            Label (l,r,c, height=40, colSpan=5,
                get="Number of panels along chord (x) and span (y)",
                style=style.COMMENT)

            r += 1
            FieldI (l, r, 0, width=60, lab="x-Panels", step=1, lim=(1, 20),
                obj=strategy, prop=Mesh_Strategy.wx_panels)
            Label  (l, r, 3, get="Distribution")
            ComboBox (l, r, 4, width=70,
                obj=strategy, prop=Mesh_Strategy.wx_dist,
                options=smooth.wx_distribution_fns_names)
            r += 1
            FieldI (l, r, 0, width=60, lab="y-Panels", step=1, lim=(2, 20),
                obj=lambda: trapezoidal, prop=Mesh_Strategy_Trapezoidal.wy_panels,
                hide=lambda: not self.mesh.strategy.is_trapezoidal)
            FieldI (l, r, 0, width=60, lab="y-Panels / span", step=1, lim=(5, 100),
                obj=lambda: smooth, prop=Mesh_Strategy_Smooth.wy_panels_span,
                hide=lambda: not self.mesh.strategy.is_smooth)
            Label  (l, r, 3, get="Distribution")
            ComboBox (l, r, 4, width=70,
                obj=strategy, prop=Mesh_Strategy.wy_dist,
                options=smooth.wy_distribution_fns_names)

            l.setColumnMinimumWidth (0,80)
            l.setColumnMinimumWidth (2,20)
            l.setColumnMinimumWidth (3,80)

            r += 1
            Label (l,r,c, height=40, colSpan=5,
                get="Optimize panel distribution along span",
                style=style.COMMENT)
            r += 1

            tip = ("Insert panel-only wing sections when the next section chord is smaller\n"
                         "than the selected percentage of the previous section chord.\n\n"
                         "This improves VLM polar interpolation over Reynolds-number dependent\n"
                         "airfoil polars. The extra sections are used only for paneling/VLM export\n"
                         "and do not change the real wing sections.")
            CheckBox (l, r, 0, text="Set a minimum chord ratio between sections", colSpan=4,
                    obj=self, prop=Dialog_Edit_Paneling.activated_cn_ratio_min,
                    toolTip=tip)
            FieldF (l, r, 4, width=70, step=5, lim=(5, 100), dec=0, unit="%",
                    obj=strategy, prop=Mesh_Strategy.cn_ratio_min,
                    hide=lambda: self.mesh.strategy.cn_ratio_min is None,
                    toolTip=tip)
            Label (l, r, 4, get=lambda: f"currently {self.mesh.strategy.cn_ratio_cur:.0%}",
                    colSpan=2, style=style.COMMENT,
                    hide=lambda: not self.mesh.strategy.cn_ratio_min is None)
            r += 1

            tip = ("Insert panel-only wing sections when the paneled trapezoid differs\n"
                   "from the smooth parent planform by more than the selected chord amount.\n\n"
                    "This keeps the exported panel mesh closer to the real planform.")
            CheckBox (l, r, 0, text="Set maximum chord deviation of mesh", colSpan=4,
                    obj=self, prop=Dialog_Edit_Paneling.activated_cn_diff_max,
                    hide=lambda: self.mesh.strategy.is_smooth or self.is_planform_trapezoidal,
                    toolTip=tip)
            FieldF (l, r, 4, width=70, step=0.5, lim=(0.5, 50), dec=1, unit="%",
                    obj=lambda: trapezoidal, prop=Mesh_Strategy_Trapezoidal.cn_diff_max,
                    hide=lambda: self.mesh.strategy.is_smooth or self.is_planform_trapezoidal or trapezoidal.cn_diff_max is None,
                    toolTip=tip)
            Label (l, r, 4, get=lambda: f"currently {self.mesh.strategy.cn_diff:.1%}",
                    colSpan=2, style=style.COMMENT,
                    hide=lambda: self.mesh.strategy.is_smooth or self.is_planform_trapezoidal or not trapezoidal.cn_diff_max is None)
            r += 1

            tip = ("Avoid very narrow spanwise panels by enforcing a minimum panel width.")
            CheckBox (l, r, 0, text="Set a minimum panel width", colSpan=4,
                    obj=self, prop=Dialog_Edit_Paneling.activated_width_min_targ,
                    toolTip=tip)
            FieldF (l, r, 4, width=70, step=0.1, lim=(Mesh_Strategy.PANEL_WIDTH_MIN*100, 10), dec=1, unit="%",
                    obj=strategy, prop=Mesh_Strategy.width_min_targ,
                    hide=lambda: self.mesh.strategy.width_min_targ is None,
                    toolTip=tip)
            Label (l, r, 4, get=lambda: f"currently {self.mesh.strategy.width_min_cur:.1%}",
                    colSpan=2, style=style.COMMENT,
                    hide=lambda: not self.mesh.strategy.width_min_targ is None)
            r += 1

            tip = ("Cut off very small tip chords to avoid panels with very low Reynolds numbers.\n\n"
                   "Xfoil polar data becomes unreliable at very low Reynolds numbers, often\n"
                   "below about 20k, so VLM results near tiny tips can become misleading.")
            CheckBox (l, r, 0, text="Set a minimum chord for tip", colSpan=4,
                    obj=self, prop=Dialog_Edit_Paneling.activated_cn_tip_min,
                    disable=lambda: not self.is_cn_tip_min_possible,
                    toolTip=tip)
            FieldF (l, r, 4, width=70, step=1, lim=(1, 50), dec=1, unit="%",
                    obj=strategy, prop=Mesh_Strategy.cn_tip_min,
                    hide=lambda: self.mesh.strategy.cn_tip_min is None,
                    toolTip=tip)
            Label (l, r, 4, get=lambda: f"currently {self.mesh.strategy.cn_tip_cur:.1%}",
                    colSpan=2, style=style.COMMENT,
                    hide=lambda: not self.mesh.strategy.cn_tip_min is None)

            r += 1
            l.setRowStretch (r, 1)
            l.setColumnStretch (6, 1)

            self._panel_strategy = Edit_Panel (
                    has_head=False,layout=l)
            
        return self._panel_strategy


    @property
    def activated_cn_diff_max (self) -> bool:
        return self.mesh.strategy_trapezoidal.cn_diff_max is not None

    def set_activated_cn_diff_max (self, aBool):
        if aBool and not self.activated_cn_diff_max:
            self.mesh.strategy_trapezoidal.set_cn_diff_max (0.01)
        elif not aBool:
            self.mesh.strategy_trapezoidal.set_cn_diff_max (None)

    @property
    def activated_cn_tip_min (self) -> bool:
        return self.mesh.strategy.cn_tip_min is not None

    def set_activated_cn_tip_min (self, aBool):
        if aBool and not self.activated_cn_tip_min:
            self.mesh.strategy.set_cn_tip_min (0.0)         # will be recalc
        elif not aBool:
            self.mesh.strategy.set_cn_tip_min (None)


    @property
    def activated_cn_ratio_min (self) -> bool:
        return self.mesh.strategy.cn_ratio_min is not None


    def set_activated_cn_ratio_min (self, aBool):
        if aBool and not self.activated_cn_ratio_min:
            self.mesh.strategy.set_cn_ratio_min (0.5)
        elif not aBool:
            self.mesh.strategy.set_cn_ratio_min (None)

    @property
    def is_cn_tip_min_possible (self) -> bool:
        """ True if a minimum tip chord is possible"""
        return len(self.mesh.wingSections) > 2


    @property
    def activated_width_min_targ (self) -> bool:
        return self.mesh.strategy.width_min_targ is not None

    def set_activated_width_min_targ (self, aBool):
        if aBool and not self.activated_width_min_targ:
            self.mesh.strategy.set_width_min_targ (0.0)  # will be recalc
        elif not aBool:
            self.mesh.strategy.set_width_min_targ (None)


    def _on_reset (self, *_):
        """ reset paneling to default values"""

        self.mesh.reset ()
        self.refresh ()
        self.sig_paneling_changed.emit()                        # refresh diagram


    @override
    def _on_widget_changed (self,*_):
        """ slot for change of widgets"""
        self.panel_header.refresh ()
        self.sig_paneling_changed.emit()                        # refresh diagram

        # now we have new values for the mesh strategy
        self.panel_strategy.refresh ()


    @override
    def _button_box (self):
        """ returns the QButtonBox with the buttons of self"""

        buttonBox = QDialogButtonBox (QDialogButtonBox.StandardButton.Close) #  | QDialogButtonBox.StandardButton.Cancel)

        self._close_btn  = buttonBox.button(QDialogButtonBox.StandardButton.Close)

        self._reset_btn = QPushButton ("&Reset", parent=self)
        self._reset_btn.setFixedWidth (80)
        self._reset_btn.setToolTip ("Reset paneling to default values")
        buttonBox.addButton (self._reset_btn, QDialogButtonBox.ButtonRole.ResetRole)

        return buttonBox 
    
