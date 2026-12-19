#!/usr/bin/env python
# -*- coding: utf-8 -*-

"""  

Diagram (items) for airfoil

"""

import logging

from typing                 import override, Callable
from copy                   import deepcopy
from PyQt6.QtCore            import Qt
from PyQt6.QtWidgets        import QFileDialog, QGraphicsLayoutItem

# ---- base modules from airfoileditor  

from airfoileditor.base.widgets         import * 
from airfoileditor.base.diagram         import * 
from airfoileditor.base.panels          import Container_Panel, MessageBox, Toaster, add_section_caption

from airfoileditor.model.polar_set      import *
from airfoileditor.model.xo2_driver     import Worker
from airfoileditor.resources            import DEV_MODE
from airfoileditor.ui.util_dialogs      import Polar_Definition_Dialog

# ---- pc2 modules  

from ..model.wing       import Wing
from ..model.wing_reference import Scale_Mode, Reference_Wing_Elliptical
from ..model.planform   import Planform
from ..model.VLM_wing   import VLM_OpPoint, VLM_Var, VLM_Polar_Comparison

from .pc2_artists       import *
from .pc2_diagrams_3d   import Item_VLM_panels_3d, Item_Wing_3d
from .pc2_artists_3d    import VLM_Panels_Artist_3d, WingSections_Artist_3d
from .pc2_dialogs       import (Dialog_Edit_Image, Dialog_Edit_Paneling, Dialog_Export_Xflr5,
                                Dialog_Export_Flow5, Dialog_Export_FLZ,
                                Dialog_Export_Airfoils, Dialog_Export_DXF, Dialog_Export_STL,
                                show_export_error)

from ..app_model        import App_Model

logger = logging.getLogger(__name__)
# logger.setLevel(logging.DEBUG)


#-------------------------------------------------------------------------------
# Abstract PC2 diagram   
#-------------------------------------------------------------------------------


class Diagram_Abstract (Diagram):
    """    
    Abstract superclass for all diagrams providing 
        - common main model objects 
        - signals and slots 
    """

    name   = "Abstract"                                     # will be shown in Tabs 


    def __init__(self, *args, **kwargs):
        super().__init__(*args, **kwargs)

        self._viewPanel.setMinimumWidth(250)
        self._viewPanel.setMaximumWidth(250)

        # set spacing between the two items
        self.graph_layout.setContentsMargins (20,10,20,10)  # default margins
        self.graph_layout.setVerticalSpacing (10)

        # connect to app model signals to refresh - only hammer signals here, detailed signals in Item
        self.app_model.sig_new_wing.connect                 (self.refresh)


    @property
    def app_model (self) -> App_Model:
        """ application model """
        return self._dataObject

    @property
    def wing (self) -> Wing: 
        """ active wing"""
        return self.app_model.wing

    @property
    def planform (self) -> Planform: 
        """ active planform"""
        return self.wing.planform

    @property
    def cur_wingSection (self) -> WingSection | None: 
        """ returns the current, selected wing section """
        return self.app_model.cur_wingSection

    # --- common functions ---------------------------------------------------

    @property
    def show_mouse_helper (self) -> bool:
        """ show mouse helper for all artists default"""
        return Artist.show_mouse_helper_default
    
    def set_show_mouse_helper (self, aBool : bool):
        """ global set show mouse helper default"""
        Artist.show_mouse_helper_default = aBool == True

        for item in self.diagram_items:
            if aBool: 
                item._help_messages_shown = {}                      # reset list of already shown help messages
            else: 
                item._help_messages = {}                            # reset list to show 
                item._on_help_message (None, None)                  # ensure refresh of messages            

        self.refresh ()        


    def _save_csv (self, title: str, pathFileName: str, save_fn: Callable):
        """ 
        call save_fn and tell the user the result - success or e.g. the file is open in Excel 
        (message on self.panel_export of the subclass)
        """

        try:
            save_fn ()
        except (OSError, ValueError) as error:
            show_export_error (self.panel_export, title, error)
            return

        self._toast_message (f"{os.path.basename (pathFileName)} exported")


    def _toast_message (self, msg: str, toast_style=style.GOOD):
        """ show a toaster message in the lower left corner of the window """

        Toaster.showMessage (self.panel_export, msg, corner=Qt.Corner.BottomLeftCorner,
                             margin=QMargins(10, 10, 10, 5), toast_style=toast_style,
                             duration=2000, parentWindow=True)



#-------------------------------------------------------------------------------
# Diagram Items  
#-------------------------------------------------------------------------------


class Item_Abstract (Diagram_Item):
    """ 
    Abstract Diagram (Plot) Item for all Diagram Items in PC2
    """

    def __init__(self, *args, **kwargs):
        super().__init__(*args, **kwargs)
  
        self.setContentsMargins ( 0,50,0,20)                # default set margins (inset) of self 

        # connect to app model signals to refresh - new wing is handled in Diagram_Abstract
        self.app_model.sig_planform_changed.connect         (self._on_planform_changed)
        self.app_model.sig_wingSection_changed.connect      (self._on_wingSection_changed)
        self.app_model.sig_wingSection_selected.connect     (self._on_wingSection_changed)
        self.app_model.sig_airfoil_changed.connect          (self._on_airfoil_changed)
        self.app_model.sig_ref_wing_changed.connect          (self._on_ref_wing_changed)


    @property
    def app_model (self) -> App_Model:
        """ application model """
        return self._dataObject   

    @property
    def wing (self) -> Wing: 
        return self.app_model.wing
    
    @property
    def cur_wingSection (self) -> WingSection | None: 
        """ returns the current, selected wing section """
        return self.app_model.cur_wingSection   

    @property
    def planform (self) -> Planform:
        return self.wing.planform

    @property
    def ref_wing (self) -> Wing | None:
        """ returns the reference wing if available """
        return self.app_model.ref_wing

    @property
    def ref_planform (self) -> Planform | None:
        """ returns the reference planform if available """
        return self.app_model.ref_wing.planform if self.app_model.ref_wing else None


    def refresh_diagram (self, also_viewRange=True):
        """ refresh the parent diagram so all diagram items are updated """

        if self._parent is not None:
            self._parent.refresh(also_viewRange=also_viewRange)
        else:
            self.refresh()


    def _on_wingSection_changed (self):
        """ slot when wingSection changed - refresh only relevant artists """

        if self.isVisible_effective():
            logger.debug (f"{self} _on_wingSection_changed refresh relevant artists")
            for artist in self._get_artist (WingSections_Artist):
                artist.refresh()            
            for artist in self._get_artist (Flaps_Artist):
                artist.refresh()            
            for artist in self._get_artist (Airfoil_Name_Artist):
                artist.refresh()            


    def _on_airfoil_changed (self):
        """ slot when airfoil changed - refresh only relevant artists """

        if self.isVisible_effective():
            logger.debug (f"{self} _on_airfoil_changed refresh relevant artists")
            for artist in self._get_artist (Airfoil_Name_Artist):
                artist.refresh()            


    def _on_planform_changed (self):
        """ slot when planform changed - refresh only relevant artists """

        self.refresh()  


    def _on_ref_wing_changed (self):
        """ slot when reference wing changed - refresh only relevant artists """

        self._viewRange_set = False         # reset view range when reference wing changes
        self.refresh()  


    def _setup_artists_slots (self):
        """ connect signals from artists to app model notify"""
        
        artist : Abstract_Artist_Planform
        for artist in self._artists:
            if isinstance (artist, Abstract_Artist_Planform):   
                artist.sig_planform_changed.connect     (self.app_model.notify_planform_changed) 
                artist.sig_flaps_changed.connect        (self.app_model.notify_planform_changed) 
                artist.sig_wingSection_changed.connect  (self.app_model.notify_wingSection_changed) 
                artist.sig_wingSection_new.connect      (self.app_model.create_wingSection_at ) 
                artist.sig_wingSection_delete.connect   (self.app_model.delete_wingSection) 
                artist.sig_wingSection_selected.connect (self.app_model.set_cur_wingSection)



class Item_Planform (Item_Abstract):
    """ 
    Diagram (Plot) Item for Planform
    """

    name        = "Planform"                           # used for link and section header 

    @override
    def plot_title(self, **kwargs):

        return super().plot_title(subtitle = self.planform.name, **kwargs)


    @override
    def setup_artists (self):
        """ create and setup the artists of self"""
        
        self._add_artist (Planform_Artist       (self, lambda: self.planform, show_legend=True))
        self._add_artist (Planform_Box_Artist   (self, lambda: self.planform))
        self._add_artist (Ref_Line_Artist       (self, lambda: self.planform, mode=mode.REF_TO_PLAN, show_legend=True))
        self._add_artist (WingSections_Artist   (self, lambda: self.planform, show=False, show_legend=True,
                                                 wingSection_fn=lambda: self.cur_wingSection))
        self._add_artist (Flaps_Artist          (self, lambda: self.planform, show=False ,show_legend=True))
        self._add_artist (Airfoil_Name_Artist   (self, lambda: self.planform, show=False, show_legend=False))

        self._add_artist (Ref_Planform_Artist   (self, lambda: self.ref_planform, show=True, show_legend=True))
        self._add_artist (Ref_WingSections_Artist (
                                                 self, lambda: self.ref_planform, show=False, show_legend=False))
        self._add_artist (Image_Artist          (self, lambda: self.planform, show=False, 
                                                       image_def=lambda: self.wing.background_image,
                                                       as_background=True))
        self._add_artist (Neutral_Point_Artist  (self, lambda: self.planform, show=False))

        # connect signals from artists to app model notify
        self._setup_artists_slots()


    @override
    def setup_viewRange (self):
        """ define view range of this plotItem"""

        self.viewBox.autoRange (padding=0.08)

        self.viewBox.setAspectLocked()
        self.viewBox.invertY(True)
        self.showGrid(x=True, y=True)


    @property
    def airfoil_name_artist (self) -> Airfoil_Name_Artist:
        return self._get_artist (Airfoil_Name_Artist) [0]


    @property
    def show_airfoils (self) -> bool: 
        return self.airfoil_name_artist.show
    
    def set_show_airfoils (self, aBool : bool): 
        self.airfoil_name_artist.set_show (aBool)        
        self.section_panel.refresh()                                # enable blended checkbox 
        self.setup_viewRange()                                      # ensure airfoil names fit in current view 


    @property
    def show_ref_line (self) -> bool: 
        return self._get_artist (Ref_Line_Artist) [0].show
    
    def set_show_ref_line (self, aBool : bool): 
        self._show_artist (Ref_Line_Artist, aBool)


    @property
    def show_np (self) -> bool: 
        return self._get_artist (Neutral_Point_Artist)[0].show
    
    def set_show_np (self, aBool : bool): 
        self._show_artist (Neutral_Point_Artist, aBool)


    @property
    def show_strak (self) -> bool: 
        return self.airfoil_name_artist.show_strak
    
    def set_show_strak (self, aBool : bool): 
        self.airfoil_name_artist.set_show_strak (aBool)


    @property
    def airfoil_use_nick (self) -> bool:
        return self.wing.airfoil_use_nick

    def set_airfoil_use_nick (self, aBool : bool):
        self.wing.set_airfoil_use_nick (aBool)
        self.refresh_diagram()


    @property
    def show_background_image (self) -> bool:
        return self._get_artist (Image_Artist) [0].show

    def set_show_background_image (self, aBool : bool):
        self._show_artist (Image_Artist, aBool)
        self.section_panel.refresh()


    @property
    def section_panel (self) -> Edit_Panel:
        """ return section panel within view panel"""

        if self._section_panel is None:    
            l = QGridLayout()
            r,c = 0, 0
            CheckBox (l,r,c, text="Chord Reference Line",  colSpan=3,
                    get=lambda: self.show_ref_line, set=self.set_show_ref_line,
                    toolTip="Show the chord reference line on the planform.")
            r += 1
            CheckBox (l,r,c, text="Neutral Point (geometric)", colSpan=3, 
                    get=lambda: self.show_np, set=self.set_show_np,
                    toolTip="Show the geometric neutral point of the wing.")
            r += 1
            CheckBox (l,r,c, text="Airfoils", colSpan=3,
                    get=lambda: self.show_airfoils, set=self.set_show_airfoils,
                    toolTip="Show airfoil names at their wing sections.")
            r += 1
            CheckBox (l,r,c+1, text="Use nick name", colSpan=2,
                    get=lambda: self.airfoil_use_nick, set=self.set_airfoil_use_nick,
                    hide=lambda: not self.show_airfoils,
                    toolTip=f"Show airfoil nicknames instead of names. "
                            f"Nicknames are defined in diagram '{Diagram_Airfoils.name}'.")
            r += 1
            CheckBox (l,r,c+1, text="Also blended", colSpan=2,
                    get=lambda: self.show_strak, set=self.set_show_strak,
                    hide=lambda: not self.show_airfoils,
                    toolTip="Include blended airfoil names at intermediate wing sections.")

            # toggle fields for background image
            r += 1
            CheckBox   (l,r,c, text="Background Image", colSpan=3,
                    get=lambda: self.show_background_image, 
                    set=self.set_show_background_image, 
                    disable=lambda: not bool(self.wing.background_image.filename),
                    toolTip="Show the selected image behind the planform.")
            Button (l,r,c+2, text="Select", width=50, colSpan=4,
                    set=self._open_background_image, toolTip="Open background image as reference",
                    hide = lambda: bool(self.wing.background_image.filename))
            r += 1
            Field (l,r,c+1, 
                    get=lambda: self.wing.background_image.filename, 
                    hide = lambda: not self.show_background_image,
                    toolTip="The selected background image filename.")
            ToolButton (l,r,c+2, icon=Icon.EDIT, 
                    set=self._edit_background_image, toolTip="Edit background image settings",
                    hide = lambda: not self.show_background_image) 
            ToolButton (l,r,c+3, icon=Icon.OPEN, 
                    set=self._open_background_image, toolTip="Open new background image",
                    hide = lambda: not self.show_background_image) 
            ToolButton (l,r,c+4, icon=Icon.DELETE, 
                    set=self._remove_background_image, toolTip="Remove background image",
                    hide = lambda: not self.show_background_image)

            l.setColumnMinimumWidth (0,15)
            l.setColumnStretch (1,5)
                     
            self._section_panel = Edit_Panel (title=self.name, layout=l, auto_height=True, 
                                              switchable  = True,
                                              switched_on = lambda: self.show,  
                                              on_switched = lambda aBool: self.set_show(aBool))
        return self._section_panel 

    
    def _open_background_image (self):
        """ open background image file  """

        filters  = "Image files (*.png *.jpg *.bmp)"
        newPathFilename, _ = QFileDialog.getOpenFileName(self.section_panel, filter=filters, 
                                                         directory=self.app_model.workingDir,
                                                         caption="Open background image")

        if newPathFilename: 
            self.wing.background_image.set_pathFilename (newPathFilename)
            self._edit_background_image ()  


    def _remove_background_image (self):
        """ remove background image file  """

        self.wing.background_image.set_pathFilename (None)
        self.set_show_background_image(False)
        self.refresh ()  


    def _edit_background_image (self):
        """ edit settings of background image   """

        self.wing.background_image._qimage = None

        dialog = Dialog_Edit_Image (self.section_panel, self.wing.background_image, 
                                    parentPos=(1.1,0.5), dialogPos=(0,0.5)) 
        dialog.exec()   

        self.set_show_background_image(True)
        self.refresh()  




class Item_Chord (Item_Abstract):
    """ 
    Diagram (Plot) Item for normed Chord along span
    """

    name        = "Chord Distribution"                 # used for link and section header 

    @override
    def setup_artists (self):
        """ create and setup the artists of self"""
        
        self._add_artist (Norm_Chord_Artist     (self, lambda: self.planform, show_legend=True))
        self._add_artist (WingSections_Artist   (self, lambda: self.planform, mode=mode.NORM_TO_SPAN, show=False, show_legend=True,
                                                 wingSection_fn=lambda: self.cur_wingSection))
        self._add_artist (Ref_Planform_Artist   (self, lambda: self.ref_planform, show_chord=True,
                                                 show_legend=True, show=True))
        self._add_artist (Flaps_Artist          (self, lambda: self.planform, mode=mode.NORM_TO_SPAN, show=False, show_legend=True))

        self._add_artist (Airfoil_Name_Artist   (self, lambda: self.planform, mode=mode.NORM_TO_SPAN, 
                                                 show=False, show_legend=False))

        # connect signals from artists to app model notify
        self._setup_artists_slots()


    @override
    def setup_viewRange (self):
        """ define view range of this plotItem"""

        self.viewBox.setDefaultPadding(0.05)

        if not self.xLinked:
            self.viewBox.autoRange()

        self.viewBox.setYRange( 0, 1.1, padding=0.08)  

        y_axis : pg.AxisItem = self.getAxis ("left")
        y_axis.setLabel (units="%")
        y_axis.setScale (100)
        self.showGrid(x=True, y=True)

        logger.debug (f"{self} setup viewRange")


    @property
    def section_panel (self) -> Edit_Panel:
        """ return section panel within view panel"""

        if self._section_panel is None:    
            self._section_panel = Edit_Panel (title=self.name, auto_height=True,
                                              switchable  = True,
                                              switched_on = lambda: self.show,  
                                              on_switched = lambda aBool: self.set_show(aBool))
        return self._section_panel 




class Item_Chord_Reference (Item_Abstract):
    """ 
    Diagram (Plot) Item for Chord Reference 
    """

    name        = "Chord Reference"                    # used for link and section header 

    @override
    def setup_artists (self):
        """ create and setup the artists of self"""
        
        self._add_artist (Norm_Ref_Line_Artist  (self, lambda: self.planform, mode=mode.REF_TO_SPAN, show_legend=True))
        self._add_artist (WingSections_Artist   (self, lambda: self.planform, mode=mode.REF_TO_SPAN, show=False, show_legend=True,
                                                       wingSection_fn=lambda: self.cur_wingSection))
        self._add_artist (Flaps_Artist          (self, lambda: self.planform, mode=mode.REF_TO_SPAN, show=False, show_legend=True))

        # connect signals from artists to app model notify
        self._setup_artists_slots()


    @override
    def setup_viewRange (self):
        """ define view range of this plotItem"""

        self.viewBox.setDefaultPadding(0.05)

        if not self.xLinked:
            self.viewBox.autoRange()
        self.viewBox.setYRange( -0.1, 1.0, padding=0.08)       # then set y-Range

        y_axis : pg.AxisItem = self.getAxis ("left")
        y_axis.setLabel (units="%")
        y_axis.setScale (100)
        self.viewBox.invertY(True)

        self.showGrid(x=True, y=True)


    @property
    def section_panel (self) -> Edit_Panel:
        """ return section panel within view panel"""

        if self._section_panel is None:    
            self._section_panel = Edit_Panel (title=self.name, 
                                              switchable  = True,
                                              switched_on = lambda: self.show,  
                                              on_switched = lambda aBool: self.set_show(aBool))
        return self._section_panel 



class Item_VLM_Panels (Item_Abstract):
    """ 
    Diagram (Plot) Item to show the VLM panels of the planform  
    """

    name        = "Paneling"                           # used for link and section header 

    def __init__(self, *args, **kwargs):
        super().__init__(*args, **kwargs)

        # set margins (inset) of self - an extra column for the Cp color bar is added when shown
        self.setContentsMargins ( 0,50,10,10)

        # connect to app model signals to refresh - new wing is handled in Diagram_Abstract
        self.app_model.sig_paneling_changed.connect     (self.refresh)
        self.app_model.sig_vlm_changed.connect          (self.refresh)
        self.app_model.sig_new_polars.connect           (self.refresh)


    @override
    def _on_planform_changed (self):
        """ slot when planform changed - refresh only relevant artists """
    # self listens to paneling changes, so no need to refresh manually
    pass


    @override
    def plot_title(self, **kwargs):

        n_panels = self.wing.vlm_wing.n_panels
        subtitle = f"{n_panels} panels - {self.wing.planform_mesh.strategy_name}"

        features = []
        if self.wing.is_twisted:
            features.append ("twisted")
        if self.wing.is_dihedral:
            features.append ("dihedral")
        if features:
            subtitle += "<br>" + ", ".join (features)
        return super().plot_title(subtitle=subtitle, **kwargs)
    

    @override
    def setup_artists (self):
        """ create and setup the artists of self"""
        
        self._add_artist (VLM_Panels_Artist     (self, lambda: self.planform, 
                                                 opPoint_fn=lambda: self.app_model.cur_vlm_opPoint,
                                                 show_legend=True))
        self._add_artist (VLM_Panels_Artist     (self, lambda: self.ref_planform, 
                                                 show_legend=True))
        self._add_artist (WingSections_Artist   (self, lambda: self.planform, 
                                                 wingSection_fn=lambda: self.cur_wingSection,
                                                 show_twist_dihedral=True,
                                                 show=True, show_legend=True, show_all_sections=True))  
        self._add_artist (Ref_WingSections_Artist (self, lambda: self.ref_planform, show=True,
                                                 show_all_sections=True))
        self._add_artist (Airfoil_Name_Artist   (self, lambda: self.planform, show=False))

        # connect signals from artists to app model notify
        self._setup_artists_slots()


    @override
    def setup_viewRange (self):
        """ define view range of this plotItem"""

        self.viewBox.autoRange (padding=0.08)

        self.viewBox.setAspectLocked()
        self.viewBox.invertY(True)
        self.showGrid(x=True, y=True)

        logger.debug (f"{self} setup viewRange")


    @property
    def show_wingSections (self) -> bool: 
        artist = self._get_artist (WingSections_Artist)[0]
        return artist.show 
    
    def set_show_wingSections (self, aBool : bool): 
        self._show_artist (WingSections_Artist, show=aBool)
        self._show_artist (Ref_WingSections_Artist, show=aBool)
 

    @property
    def show_airfoils (self) -> bool: 
        artists = self._get_artist (Airfoil_Name_Artist)
        return artists[0].show if artists else False  
    
    def set_show_airfoils (self, aBool : bool): 
        self._show_artist (Airfoil_Name_Artist, aBool)

        self.setup_viewRange()                                      # ensure airfoil names fit in current view 


    @property
    def show_mouse_helper (self) -> bool:
        """ show mouse helper for all artists default"""
        return Artist.show_mouse_helper_default
    
    def set_show_mouse_helper (self, aBool : bool):
        """ global set show mouse helper default"""
        Artist.show_mouse_helper_default = aBool == True

        if aBool: 
            self._help_messages_shown = {}                      # reset list of already shown help messages
        else: 
            self._help_messages = {}                            # reset list to show 
            self._on_help_message (None, None)                  # ensure refresh of messages            

        self.refresh ()        



    @property 
    def show_cp_in_panels (self) -> bool:
        """ show colored Cp value in panels """
        artists= self._get_artist (VLM_Panels_Artist)
        if artists:
            artist : VLM_Panels_Artist = artists[0]
            return artist.show_cp_in_panels 
        else:
            return False
    
    def set_show_cp_in_panels (self, aBool: bool):
        artists= self._get_artist (VLM_Panels_Artist)
        if artists:
            artist : VLM_Panels_Artist = artists[0]
            artist.set_show_cp_in_panels (aBool)


    @property
    def section_panel (self) -> Edit_Panel:
        """ return section panel within view panel"""

        if self._section_panel is None:   

            l = QGridLayout()   
            r,c = 0, 0 
            CheckBox (l,r,c, text="Show mouse helper", 
                      get=lambda: self.show_mouse_helper, set=self.set_show_mouse_helper,
                      toolTip="Show interactive mouse helpers for editing the diagram.")
            r += 1
            CheckBox (l,r,c, text="Airfoils", 
                      get=lambda: self.show_airfoils, set=self.set_show_airfoils,
                      toolTip="Show airfoil names at their wing sections.")
            self._section_panel = Edit_Panel (title=self.name, layout=l, auto_height=True,
                                              switchable  = True,
                                              switched_on = lambda: self.show,  
                                              on_switched = lambda aBool: self.set_show(aBool))
            
        return self._section_panel 



class Item_VLM_Chord (Item_Abstract):
    """ 
    Diagram (Plot) Item for normed Chord along panels span
    """

    name        = "Chord Distribution"                
    title       = "Mesh Chord Distribution"                 

    def __init__ (self, *args, **kwargs):
        super().__init__ (*args, **kwargs)

        # connect to app model signals to refresh - new wing is handled in Diagram_Abstract
        self.app_model.sig_paneling_changed.connect     (self.refresh)


    @override
    def setup_artists (self):
        """ create and setup the artists of self"""
        
        self._add_artist (VLM_Chord_Artist      (self, lambda: self.planform, show_legend=True,
                                                 ref_wing_fn = lambda: self.ref_wing))
        self._add_artist (Norm_Chord_Artist     (self, lambda: self.planform, show_legend=True, as_contour=True))
        self._add_artist (WingSections_Artist   (self, lambda: self.planform, mode=mode.NORM_TO_SPAN, show=True, show_legend=True,
                                                 wingSection_fn=lambda: self.cur_wingSection,
                                                 show_all_sections=True))
        self._add_artist (Airfoil_Name_Artist   (self, lambda: self.planform, mode=mode.NORM_TO_SPAN, 
                                                 show=False, show_legend=False))

        # connect signals from artists to app model notify
        self._setup_artists_slots()

        # switch off mouse helper as default
        for artist in self._artists:
            artist.set_show_mouse_helper (False)


    @override
    def setup_viewRange (self):
        """ define view range of this plotItem"""

        self.viewBox.setDefaultPadding(0.05)

        if not self.xLinked:
            self.viewBox.autoRange()
            # leave some space to the right for the legend
            x_min, x_max = self.viewBox.viewRange()[0]
            x_span = x_max - x_min
            self.viewBox.setXRange(x_min, x_min + x_span / 0.9, padding=0.0)

        self.viewBox.setYRange( 0, 1.1, padding=0.08)  

        y_axis : pg.AxisItem = self.getAxis ("left")
        y_axis.setLabel (units="%")
        y_axis.setScale (100)
        self.showGrid(x=True, y=True)

        logger.debug (f"{self} setup viewRange")

    @override
    def _on_planform_changed (self):
        """ slot when planform changed - refresh only relevant artists """
        # self listens to paneling chnaged
        pass


    @property
    def show_airfoils (self) -> bool: 
        artists = self._get_artist (Airfoil_Name_Artist)
        return artists[0].show if artists else False  
    
    def set_show_airfoils (self, aBool : bool): 
        self._show_artist (Airfoil_Name_Artist, aBool)
        self.setup_viewRange()                    # ensure airfoil names fit in current view 


    @property
    def show_mouse_helper (self):
        """ show mouse helpers of self"""
        artist = self._get_artist (Norm_Chord_Artist)[0] 
        return artist.show_mouse_helper if artist else False

    def set_show_mouse_helper (self, aBool : bool):
        """ on/off for mouse helper of self - for global setting use class variable"""
        artist : Artist
        for artist in self._get_artist ([Norm_Chord_Artist, WingSections_Artist]):
            artist.set_show_mouse_helper (aBool)
            artist.refresh()


    @property
    def section_panel (self) -> Edit_Panel:
        """ return section panel within view panel"""

        if self._section_panel is None:    
            l = QGridLayout()
            r,c = 0, 0
            CheckBox (l,r,c, text="Show mouse helper", 
                      get=lambda: self.show_mouse_helper, set=self.set_show_mouse_helper,
                      toolTip="Show interactive mouse helpers for editing the chord distribution.")
            r += 1
            CheckBox (l,r,c, text="Airfoils", 
                      get=lambda: self.show_airfoils, set=self.set_show_airfoils,
                      toolTip="Show airfoil names at their wing sections.")
            
            l.setColumnStretch (0,1)

            self._section_panel = Edit_Panel (title=self.name, layout=l, auto_height=True,
                                              switchable=True, 
                                              switched_on=lambda: self.show,
                                              on_switched=self.set_show)
        return self._section_panel 




class Item_VLM_OpPoint (Item_Abstract):
    """ 
    Item to show result of aero calculation for an OpPoint along span
    """

    name        = "Aero along Span"                             

    def __init__(self, *args, **kwargs):

        self._is_alpha_fixed_max = False                    # opPoint is fixed at alpha_max 
        self._title_item = None

        super().__init__(*args, **kwargs)

        # self.setContentsMargins ( 0,30,50,10)

        # connect to app model signals to refresh - new wing is handled in Diagram_Abstract
        self.app_model.sig_vlm_changed.connect          (self.refresh)
        self.app_model.sig_new_polars.connect           (self.refresh)
        self.app_model.sig_polar_set_changed.connect    (self.section_panel.refresh)  # first step just refresh of panel

    @override
    def _settings (self) -> dict:
        """ return dictionary of self settings"""
        d = super()._settings()
        toDict (d, "plot", self.current_plot)
        return d


    @override
    def _set_settings (self, d : dict):
        """ set settings of self from dict """
        plot = fromDict(d, 'plot', None)
        if plot is not None:
            self.set_current_plot (plot)
        super()._set_settings(d)


    def plot_title(self, **kwargs):


        title = self.current_plot
        opPoint_label = self.vlm_opPoint.name if self.vlm_opPoint else ""

        return super().plot_title(title = title, subtitle=opPoint_label, **kwargs)


    @override
    def plot_title (self):
        """ override to have 'title' at x,y axis"""

        # remove existing title item 
        if isinstance (self._title_item, pg.LabelItem):
            self.scene().removeItem (self._title_item)          # was added directly to the scene via setParentItem
       
        # y-axis
        title = self.current_plot
        p = Text_Button (title, parent=self, color=QColor(Artist.COLOR_HEADER), size=f"{Artist.SIZE_HEADER}pt",
                         itemPos=(0,0), parentPos=(0,0), offset=(60,5))
        p.clicked.connect (lambda pos: self._btn_var_clicked(pos)) 
        p.setToolTip (f"Select plot along span")           
        self._title_item = p

        # hint for the user - placed below the y-axis button, shown once and until the button is used 
        #   (plot_title is also called while self is hidden e.g. when settings are applied)
        #   history of help messages is class wide - so only the first of the two polar items shows it
        if self.isVisible_effective() and not self.help_message_was_shown (self):
            self._on_help_message (self, "Click to change",
                                   anchor={'parentPos': (0,0), 'itemPos': (0,0), 'offset': (52,38)})


    def _btn_var_clicked (self, pos : QPoint):
        """ slot - polar var button in diagram clicked - show menu list of variables"""

        self._on_help_message (self, None)                          # user knows now - remove hint 

        menu = QMenu()
       
        # Build popup menu 
        for plot in VLM_OpPoint_Artist.available_plots.keys():
            action = QAction (plot, menu)
            action.setCheckable (True)
            action.setChecked (plot == self.current_plot)
            action.triggered.connect (lambda  checked, plot=plot: self.set_current_plot (plot))
            menu.addAction (action)

        # open non-modal popup menu at pos
        self._open_popup_menu (menu, pos)


    def _open_popup_menu (self, aMenu : QMenu, pos: QPoint):
        """ 
        Open a given popup menu at pos - with handling of menu open flag
        """

        # aMenu must bei instance variable to avoid garbage collection
        self._popup_menu = aMenu   

        # Mark menu open to suppress hover/UI flicker
        self._popup_menu_is_open = True

        # Show non-modal popup (no nested event loop)
        self._popup_menu.popup(pos)

        # When the menu hides, clear the flag
        def on_hide():
            self._popup_menu_is_open = False

        aMenu.aboutToHide.connect(on_hide)


    @property
    def vlm_polar (self) -> VLM_Polar:
        """ current VLM polar """
        return self.app_model.cur_vlm_polar

    @property
    def ref_vlm_polar (self) -> VLM_Polar:
        """ current reference VLM polar """
        return self.app_model.ref_vlm_polar

    @property
    def ref_vlm_opPoint (self) -> VLM_OpPoint:
        """ current reference opPoint based on vta and alpha"""
        return self.app_model.ref_vlm_opPoint

    @property
    def vlm_alpha (self) -> float:
        """ alpha for current vlm opPoint"""
        return self.app_model.cur_vlm_alpha

    def set_vlm_alpha (self, aVal : float):
        self.app_model.set_cur_vlm_alpha (aVal)
        self._set_yRange ()


    @property
    def vlm_opPoint (self) -> VLM_OpPoint:
        """ current selected opPoint based on vta and alpha"""
        return self.app_model.cur_vlm_opPoint 



    @property
    def alpha_fixed_to_max (self)-> bool:
        """ opPoint is fixed to alpha_max"""
        return self.app_model.vlm_alpha_fixed_to_max

    def set_alpha_fixed_to_max (self, aBool : bool):
        self.app_model.set_vlm_alpha_fixed_to_max (aBool)
        self._set_yRange ()


    @property
    def current_plot (self) -> str:
        """ current plot of the VLM result item"""
        artist : VLM_OpPoint_Artist = self._get_artist (VLM_OpPoint_Artist)[0]
        return artist.current_plot

    def set_current_plot (self, aPlot : str):
        artist : VLM_OpPoint_Artist = self._get_artist (VLM_OpPoint_Artist)[0]
        artist.set_current_plot (aPlot)

        self.refresh()
        self._set_yRange ()


    @property
    def opPoint_var_list (self) -> VLM_Var:
        """ variable to show in diagram"""
        return [VLM_Var.LIFT_SPAN, VLM_Var.CL, VLM_Var.ALPHA, VLM_Var.DRAG_SPAN, VLM_Var.CD_SPAN]


    # ---------------
    

    def setup_artists (self):
        """ create and setup the artists of self"""
        
        self._add_artist (VLM_OpPoint_Artist     (self, lambda:self.planform, show_legend=True,
                                                        polar_fn=lambda: self.vlm_polar,
                                                        opPoint_fn=lambda: self.vlm_opPoint,
                                                        ref_polar_fn=lambda: self.ref_vlm_polar,
                                                        ref_opPoint_fn=lambda: self.ref_vlm_opPoint ))

    def setVisible (self, aBool):
        """ Qt overloaded to signal parent """

        # overridden to check for Worker 
        super().setVisible (aBool and Worker.ready)


    def setup_viewRange (self):
        """ define view range of this plotItem"""

        self.viewBox.setDefaultPadding(0.05)

        if not self.xLinked:
            self.viewBox.autoRange()

            # leave some space to the right for the legend
            x_min, x_max = self.viewBox.viewRange()[0]
            x_span = x_max - x_min
            self.viewBox.setXRange(x_min, x_min + x_span / 0.9, padding=0.0)

        self._set_yRange ()

        self.showGrid(x=True, y=True)
        self.showAxis('left', show=True)
        self.showAxis('bottom', show=True)


    def _set_yRange (self): 
        """ set y range depending on var """

        def range_limit (value, default, step):
            """Return a default bound or round outward; the step sign selects upper/lower."""

            within_default = value < default if step > 0 else value > default
            if within_default or value == default == 0:
                return default

            whole_steps = int (value / step)
            return (whole_steps + 1) * step

        # get y data range and adjust new  
        rect = self.viewBox.childrenBoundingRect()
        max_val, min_val = rect.top(), rect.bottom() 
        max_val, min_val = (max_val, min_val) if max_val > min_val else (min_val, max_val)

        vars = VLM_OpPoint_Artist.available_plots [self.current_plot]

        if VLM_Var.ALPHA in vars:
            range_max = range_limit (max_val, default=10, step=5)
            range_min = range_limit (min_val, default=0, step=-5)
        elif VLM_Var.CL in vars:
            range_max = range_limit (max_val, default=1, step=0.5)
            range_min = range_limit (min_val, default=0, step=-0.5)
        elif VLM_Var.CD in vars:
            range_max = range_limit (max_val, default=0.05, step=0.05)
            range_min = 0  
        elif VLM_Var.DRAG_SPAN in vars:
            range_max = range_limit (max_val, default=2, step=0.5)
            range_min = 0   
        elif VLM_Var.LIFT_SPAN in vars:
            range_max = range_limit (max_val, default=50, step=50)
            range_min = 0   
        elif VLM_Var.CM in vars:
            range_max = range_limit (max_val, default=0.5,  step=0.5)
            range_min = range_limit (min_val, default=-0.5, step=-0.5)
        elif VLM_Var.MOMENT_SPAN in vars:
            range_max = range_limit (max_val, default=2,  step=2)
            range_min = range_limit (min_val, default=-2, step=-2)
        else:
            range_min = 0.0 if min_val > 0 else min_val
            range_max = max_val * 1.2 if max_val > 0 else 0

        self.viewBox.setYRange (range_min, range_max)


    @property
    def section_panel (self) -> Edit_Panel:
        """ return section panel within view panel"""

        if self._section_panel is None and Worker.ready:   

            l = QGridLayout()
            r,c = 0, 0
            FieldF     (l,r,c,  lim=(-20,20), step=0.5, width=60, unit="°", dec=1, 
                        lab="Alpha",
                        obj=self, prop=Item_VLM_OpPoint.vlm_alpha,
                        disable=lambda: self.alpha_fixed_to_max or not self.wing.vlm_data_available,
                        toolTip="Set the angle of attack for the current VLM operating point.")
            CheckBox   (l,r,c+3, text="Set to max", colSpan=4,
                        obj=self, prop=Item_VLM_OpPoint.alpha_fixed_to_max,
                        disable=lambda: not self.wing.vlm_data_available,
                        toolTip="The operating point alpha is set to the current polar’s alpha max.")

            l.setColumnStretch (3,2)
            l.setColumnMinimumWidth (0,50)
            l.setColumnMinimumWidth (2,10)

            self._section_panel = Edit_Panel (title=self.name, layout=l, 
                                              switchable  = True,
                                              switched_on = lambda: self.show,  
                                              on_switched = lambda aBool: self.set_show(aBool))

            # patch Panel Aero into head of panel 

            # if Worker.ready:
            #     l_head = self._section_panel._head.layout()
            #     Label  (l_head, get=f"by Panel Aero", style=style.COMMENT, fontSize=size.SMALL,
            #             align=Qt.AlignmentFlag.AlignBottom)


        elif self._section_panel is None and not Worker.ready:  

            l = QGridLayout()
            r,c = 0, 0
            SpaceR (l,r, height=10) 
            r += 1
            Label (l,r,c, colSpan=4, get="No polars available", style=style.ERROR, fontSize=size.HEADER_SMALL) 
            r += 1
            Label (l,r,c, colSpan=4, get="Worker not ready", style=style.ERROR) 
            r += 1
            SpaceR (l,r, height=5, stretch=0) 
            r += 1
            lab = Label (l,r,c, colSpan=6, get=Worker.ready_msg, style=style.COMMENT, height=(None,100)) 
            lab.setWordWrap(True)
            r += 1
            SpaceR (l,r, height=10, stretch=3) 
            l.setColumnStretch (3,2)
            l.setColumnMinimumWidth (0,50)

            self._section_panel = Edit_Panel (title=self.name, layout=l, height =150,
                                              switchable  = True,
                                              switched_on = lambda: self.show,  
                                              on_switched = lambda aBool: self.set_show(aBool))
        return self._section_panel 



class Item_VLM_Polar (Item_Abstract):
    """ 
    Diagram Item for VLM polars 
    """

    name        = " Polar"                          # used for link and section header 

    sig_xyVars_changed = pyqtSignal ()                  # signal emitted when xyVars are changed (refresh delta plots)

    def __init__(self, *args, **kwargs):

        self._xyVars    = None

        self._title_item2 = None                        # a second 'title' for x-axis 
        self._autoRange_not_set = True                  # to handle initial no polars to autoRange 
        self._switch_btn  = None
        self._popup_menu  = None                        # popup menu for variable selection
        self._popup_menu_is_open = False

        super().__init__(*args, **kwargs)

        self.setContentsMargins ( 0,20,10,10)

        # connect to app model signals to refresh - new wing is handled in Diagram_Abstract
        self.app_model.sig_vlm_changed.connect          (self.refresh)
        self.app_model.sig_new_polars.connect           (self.refresh)


    @property
    def vlm_polar (self) -> VLM_Polar:
        """ current VLM polar """
        return self.app_model.cur_vlm_polar

    @property
    def ref_vlm_polar (self) -> VLM_Polar:
        """ reference VLM polar """
        return self.app_model.ref_vlm_polar

    @override
    def _settings (self) -> dict:
        """ return dictionary of self settings"""
        # do not persist 'show' individually - it is driven jointly for all Item_VLM_Polar
        # instances via show_polars/set_show_polars (see Diagram_Aero_Analysis)
        d = {}
        toDict (d, "xyVars", (str(self.xVar), str(self.yVar)))
        return d


    @override
    def _set_settings (self, d : dict):
        """ set settings of self from dict """
        # do not restore 'show' individually - see _settings
        xyVars = fromDict(d, 'xyVars', None)
        if xyVars is not None:
            self.set_xyVars (xyVars)


    @override
    @property 
    def has_reset_button (self) -> bool:
        """ reset view button in the lower left corner"""
        # to be overridden
        return False 


    @override
    def plot_title (self):
        """ override to have 'title' at x,y axis"""

        # remove existing title item 
        if isinstance (self._title_item, pg.LabelItem):
            self.scene().removeItem (self._title_item)          # was added directly to the scene via setParentItem
        if isinstance (self._title_item2, pg.LabelItem):
            self.scene().removeItem (self._title_item2)         # was added directly to the scene via setParentItem
       
        # y-axis
        p = Text_Button (self.yVar, parent=self, color=QColor(Artist.COLOR_HEADER), size=f"{Artist.SIZE_HEADER}pt",
                         itemPos=(0,0), parentPos=(0,0), offset=(60,5))
        p.clicked.connect (lambda pos: self._btn_var_clicked("y",pos)) 
        p.setToolTip (f"Select polar variable for y axis")           
        self._title_item = p

        # x-axis
        p = Text_Button (self.xVar, parent=self, color=QColor(Artist.COLOR_HEADER), size=f"{Artist.SIZE_HEADER}pt",
                         itemPos=(1,1), parentPos=(1,1), offset=(-15,-50))
        p.setToolTip (f"Select polar variable for x axis")           
        p.clicked.connect (lambda pos: self._btn_var_clicked("x",pos))            
        self._title_item2 = p

        # hint for the user - placed below the y-axis button, shown once and until the button is used 
        #   (plot_title is also called while self is hidden e.g. when settings are applied)
        #   history of help messages is class wide - so only the first of the two polar items shows it
        if self.isVisible_effective() and not self.help_message_was_shown (self):
            self._on_help_message (self, "Click to change",
                                   anchor={'parentPos': (0,0), 'itemPos': (0,0), 'offset': (52,38)})


    def _btn_var_clicked (self, axis, pos : QPoint):
        """ slot - polar var button in diagram clicked - show menu list of variables"""

        self._on_help_message (self, None)                          # user knows now - remove hint 

        menu = QMenu()

        possible_vars = VLM_Polar_Artist.possible_vars

        # Build popup menu 
        for v in possible_vars:
            
            action = QAction (v.value, menu)
            action.setCheckable (True)
            if axis == "y":
                action.setChecked (v == self.yVar)
                action.triggered.connect (lambda  checked, v=v: self.set_yVar (v))
            else:
                action.setChecked (v == self.xVar)
                action.triggered.connect (lambda  checked, v=v: self.set_xVar (v))
            menu.addAction (action)

        # open non-modal popup menu at pos
        self._open_popup_menu (menu, pos)


    def _open_popup_menu (self, aMenu : QMenu, pos: QPoint):
        """ 
        Open a given popup menu at pos - with handling of menu open flag
        """

        # aMenu must bei instance variable to avoid garbage collection
        self._popup_menu = aMenu   

        # Mark menu open to suppress hover/UI flicker
        self._popup_menu_is_open = True

        # Show non-modal popup (no nested event loop)
        self._popup_menu.popup(pos)

        # When the menu hides, clear the flag
        def on_hide():
            self._popup_menu_is_open = False

        aMenu.aboutToHide.connect(on_hide)


    @override
    def hoverEvent(self, ev):
        """ overridden to show/hide switch diagram button on hover"""

        super().hoverEvent (ev)

        if self._switch_btn is not None and not self._popup_menu_is_open:
            if ev.enter:
                n_diag = len(self._xyVars_show_dict.keys())
                if n_diag > 1:
                    self._switch_btn.show()
            elif ev.exit:
                self._switch_btn.hide()


    def _refresh_artist_xy (self): 
        """ refresh polar artist with new diagram variables"""

        artist : Polar_Artist
        for artist in self._artists:
            artist.set_xyVars (self._xyVars)

        self.plot_title()


    @property
    def xVar (self) -> var:
        return self._xyVars[0]

    def set_xVar (self, varType : var):
        """ set x diagram variable """
        self.set_xyVars((varType, self._xyVars[1]))


    @property
    def yVar (self) -> var:
        return self._xyVars[1]

    def set_yVar (self, varType: var):
        """ set y diagram variable """
        self.set_xyVars((self._xyVars[0], varType))
 

    @property
    def xyVars (self) -> tuple[VLM_Var, VLM_Var]:
        """ return the current xyVars as a tuple (xVar, yVar)"""
        return self._xyVars

    def set_xyVars (self, xyVars : tuple[VLM_Var, VLM_Var] | tuple[str, str]):
        """ set xyVars from a tuple of var strings or enum var"""

        xVar = xyVars[0]
        if not isinstance (xVar, VLM_Var):
            xVar = VLM_Var(xVar)
        else: 
            xVar = xVar 

        yVar = xyVars[1]
        if not isinstance (yVar, VLM_Var):
            yVar = VLM_Var(yVar)
        else: 
            yVar = yVar 
        self._xyVars = (xVar, yVar)

        self._refresh_artist_xy ()
        self.setup_viewRange ()

        self.sig_xyVars_changed.emit()                          # notify slave delta Item


    @override
    def refresh(self): 
        """ refresh my artists and section panel """

        if self._autoRange_not_set:
            self._viewRange_set = False                     # ensure refresh will setup_viewRange (autoRange)

        super().refresh()
        return


    @override
    def setup_artists (self):
        """ create and setup the artists of self"""

        a = VLM_Polar_Artist     (self, lambda: self.planform,
                                  polar_fn=lambda: self.vlm_polar,
                                  ref_polar_fn=lambda: self.ref_vlm_polar,
                                  xyVars=self._xyVars, 
                                  show_legend=True)
        self._add_artist (a)


    @override
    def setup_viewRange (self, rect=None):
        """ define view range of this plotItem"""

        self.viewBox.setDefaultPadding(0.05)

        if rect is None: 
            self.viewBox.autoRange ()                           # ensure best range x,y 

            # it could be that there are initially no polars, so autoRange wouldn't set a range, retry at next refresh
            if  self.viewBox.childrenBounds() != [None,None] and self._autoRange_not_set:
                self._autoRange_not_set = False 
            self.viewBox.enableAutoRange(enable=False)

            self.showGrid(x=True, y=True)
        else: 

            self.viewBox.setRange(rect=rect, padding=0.0)       # restore view Range

        self._set_legend_position ()                            # find nice legend position 


    def _set_legend_position (self):
        """ try to have a good position for legend depending on xyVars"""

        if self.legend is None:
            # normally Artist adds legend  - here to set legend during init 
            self.addLegend(offset=(-10,10),  verSpacing=0 )  
            self.legend.setLabelTextColor (Artist.COLOR_LEGEND)

        if (self.yVar == VLM_Var.WING_CL or self.yVar == VLM_Var.WING_ALPHA) and self.xVar == VLM_Var.WING_CD:
            self.legend.anchor (itemPos=(1,0.5), parentPos=(1,0.5), offset=(-10,0))     # right, middle 

        elif (self.yVar == VLM_Var.WING_GLIDE) and (self.xVar == VLM_Var.WING_ALPHA or self.xVar == VLM_Var.WING_CL):
            self.legend.anchor (itemPos=(0.2,1), parentPos=(0.5,1), offset=(0,-20))     # middle, bottom

        elif (self.yVar == VLM_Var.WING_CL) and (self.xVar == VLM_Var.WING_ALPHA):
            self.legend.anchor (itemPos=(0,0), parentPos=(0,0), offset=(40,10))         # left, top

        else:  
            self.legend.anchor (itemPos=(1,0), parentPos=(1,0), offset=(-10,10))        # right, top 

        # reduce vertical spacing 
        if self.legend:
            self.legend.set_vertical_spacing(-5)



class Item_VLM_Polar_Delta (Item_Abstract):
    """ 
    Diagram Item for VLM polar delta to a reference polar.
    This item is a slave of a parent Item_VLM_Polar and show same xyVars.
    """

    name        = "Polar Delta"                    # used for link and section header 

    def __init__(self, *args, parent_item : 'Item_VLM_Polar' = None, **kwargs):

        self._parent_item = parent_item
        self._x_axis_label_item = None
        self._range_link_key = None                     # state of the current link of the cl or alpha range
        self._range_bridge_active = False               # guard against endless range updates
        self._range_bridge = None                       # (signal, slot) pairs of the y-to-x bridge

        super().__init__(*args,  **kwargs)

        self.setContentsMargins ( 0,15,10,10)

        # connect to app model signals to refresh - new wing is handled in Diagram_Abstract
        self.app_model.sig_vlm_changed.connect          (self.refresh)
        self.app_model.sig_new_polars.connect           (self.refresh)

    @override
    def _settings (self) -> dict:
        """ return dictionary of self settings"""
        # no settings for this item
        return {}


    @override
    def _set_settings (self, d : dict):
        """ set settings of self from dict """
        # do not set show
        pass


    @override
    def _on_ref_wing_changed (self):
        """ slot when reference wing changed - refresh only relevant artists """

        if not self.ref_wing:               # hide the item if there is no reference wing
            self.set_show (False)
        super()._on_ref_wing_changed()  


    @override
    def refresh (self):
        """ refresh the item """
        self._viewRange_set = False         # new y range and labels 
        super().refresh()


    @override
    @property 
    def has_reset_button (self) -> bool:
        """ reset view button in the lower left corner"""
        return False 


    @override
    def plot_title(self, **kwargs):

        if self.delta_vars:
            _, value_var = self.delta_vars
            title = f"Δ{value_var.value} vs. Reference"
            return super().plot_title (title=title, title_size=Artist.SIZE_NORMAL,**kwargs)


    @property
    def delta_vars (self) -> tuple [VLM_Var, VLM_Var] | None:
        """ return tuple of base_var and value_var to plot """

        xyVars = self._parent_item.xyVars if self._parent_item is not None else None

        if not isinstance (xyVars, tuple) or len (xyVars) != 2 or xyVars[0] == xyVars[1]:
            return None

        if VLM_Var.WING_ALPHA in xyVars:
            base_var = VLM_Var.WING_ALPHA
        elif VLM_Var.WING_CL in xyVars:
            base_var = VLM_Var.WING_CL
        else:
            return None

        value_var = xyVars[1] if xyVars[0] == base_var else xyVars[0]
        return base_var, value_var


    @override
    def setup_artists (self):
        """ create and setup the artists of self"""

        a = VLM_Polar_Delta_Artist  (self, lambda: self.planform,
                                     polar_fn=lambda: self.app_model.cur_vlm_polar,
                                     ref_polar_fn=lambda: self.app_model.ref_vlm_polar,
                                     delta_vars_fn=lambda: self.delta_vars,
                                     show=True)
        self._add_artist(a)


    def _update_range_link (self):
        """ 
        Link the range of the base variable (cl or alpha) of self to the range of the parent item.
            - base variable on the x-axis of parent: x-axes are linked 
            - base variable on the y-axis of parent: y-axis of parent and x-axis of self are bridged
        """

        parent = self._parent_item
        delta_vars = self.delta_vars

        axis = "none"
        if parent is not None and delta_vars is not None:
            if parent.xVar == delta_vars[0]:
                axis = "x"
            elif parent.yVar == delta_vars[0]:
                axis = "y"

        if axis == self._range_link_key:
            return                                          # unchanged

        # remove existing link 

        if self._range_link_key in ("x", "y"):
            self.viewBox.setXLink (None)
            for signal, slot in self._range_bridge or []:
                signal.disconnect (slot)
            self._range_bridge = None
            self.viewBox.enableAutoRange (axis=pg.ViewBox.XAxis, enable=True)    # x range of data again

        self._range_link_key = axis

        # set new link 

        if axis == "x":
            self.viewBox.setXLink (parent.viewBox)

        elif axis == "y":
            parent_vb : pg.ViewBox = parent.viewBox
            own_vb    : pg.ViewBox = self.viewBox

            slot_to_own    = lambda vb, rng: self._bridge_range (own_vb, "x", rng)
            slot_to_parent = lambda vb, rng: self._bridge_range (parent_vb, "y", rng)
            parent_vb.sigYRangeChanged.connect (slot_to_own)
            own_vb.sigXRangeChanged.connect    (slot_to_parent)
            self._range_bridge = [(parent_vb.sigYRangeChanged, slot_to_own),
                                  (own_vb.sigXRangeChanged,    slot_to_parent)]

            self._bridge_range (own_vb, "x", parent_vb.viewRange()[1])           # initial sync


    def _bridge_range (self, target_vb : pg.ViewBox, axis : str, rng):
        """ set range of axis of target_vb - guarded against endless updates between both view boxes"""

        if self._range_bridge_active:
            return

        self._range_bridge_active = True
        try:
            if axis == "x":
                target_vb.setXRange (rng[0], rng[1], padding=0)
            else:
                target_vb.setYRange (rng[0], rng[1], padding=0)
        finally:
            self._range_bridge_active = False


    @override
    def setup_viewRange (self):
        """ define view range of this plotItem"""

        self._update_range_link ()

        def range_limit (value, default, step):
            """Return a default bound or round outward; the step sign selects upper/lower."""

            within_default = value < default if step > 0 else value > default
            if within_default or value == default == 0:
                return default

            whole_steps = int (value / step)
            return (whole_steps + 1) * step

        self.viewBox.setDefaultPadding(0.05)

        # relative or absolute delta
        is_relative = bool (self.delta_vars and
                            VLM_Polar_Comparison.is_relative_deviation (self.delta_vars[1]))

        # set y range 
        rect = self.viewBox.childrenBoundingRect()
        min_val, max_val = sorted((rect.top(), rect.bottom()))

        if is_relative:
            range_max = range_limit (max_val, default= 0.05, step= 0.05)
            range_min = range_limit (min_val, default=-0.05, step=-0.05)
        else: 
            range_max = max(abs(min_val), abs(max_val)) * 1.5
            range_min = -range_max

        self.viewBox.setYRange (range_min, range_max)

        # axis label 
        y_units = ""
        y_scale = 1
        if self.delta_vars:
            base_var, value_var = self.delta_vars
            x_label = f"{base_var.value}"
            if is_relative:
                y_units = "%"
                y_scale = 100
            elif value_var == VLM_Var.WING_LIFT:
                y_units = "N"
            elif value_var == VLM_Var.WING_MOMENT:
                y_units = "N*m"
            elif value_var == VLM_Var.WING_ALPHA:
                y_units = "deg"
        else:
            x_label = "Base Variable"
        y_label = ""

        y_axis : pg.AxisItem = self.getAxis("left")
        y_axis.setLabel(y_label, units=y_units)
        y_axis.setScale(y_scale)
        # After polar regeneration, setScale can leave a stale SI prefix (m%).
        # Suppress prefixes for percentages and explicitly refresh the cached prefix.
        y_axis.setSIPrefixEnableRanges (() if is_relative else None)
        y_axis.updateAutoSIPrefix ()
        x_axis : pg.AxisItem = self.getAxis("bottom")
        x_axis.setLabel("")

        if self._x_axis_label_item is None:
            self._x_axis_label_item = pg.LabelItem(
                x_label, color=Artist.COLOR_LEGEND, size=f"{Artist.SIZE_NORMAL}pt")
            self._x_axis_label_item.setParentItem(self)
            self._x_axis_label_item.anchor(
                itemPos=(1, 1), parentPos=(0.98, 1), offset=(0, -30))

        self._x_axis_label_item.setText(x_label)

        self.showGrid(x=True, y=True)



class Item_Wing (Item_Abstract):
    """ 
    Diagram (Plot) Item for a complete Wing
    """

    name = "Wing 2D"                                           

    def __init__(self, *args, **kwargs):

        self._show_full_wing = True

        super().__init__(*args, **kwargs)

        self.app_model.sig_wing_meta_changed.connect (self.plot_title)


    @override
    def plot_title(self, **kwargs):

        title = f'<span style="font-size: 18pt; color: whitesmoke">{self.wing.name}</span>'
        description = self.wing.description.replace ("\n", "<br/>")      # textItem needs <br>
        # powered = f"<span style='font-size: 8pt; color: #606060'>Created with PC2</span>"
        description = f"{description}{"<br/>" if description else ""}" # {powered}"

        return super().plot_title (title=title, subtitle = description, **kwargs)


    @override
    def setup_artists (self):
        """ create and setup the artists of self"""

        # plot right and left wing 

        self._add_artist (Planform_Artist       (self, lambda: self.planform, mode=mode.WING_RIGHT, as_contour=True))
        self._add_artist (Ref_Planform_Artist   (self, lambda: self.ref_planform, mode=mode.WING_RIGHT))
        self._add_artist (Ref_Line_Artist       (self, lambda: self.planform, mode=mode.WING_RIGHT, show=False))
        self._add_artist (Flaps_Artist          (self, lambda: self.planform, mode=mode.WING_RIGHT, show=True))
        self._add_artist (WingSections_Artist   (self, lambda: self.planform, mode=mode.WING_RIGHT, show=False))
        self._add_artist (Airfoil_Name_Artist   (self, lambda: self.planform, mode=mode.WING_RIGHT, show=False))
        self._add_artist (Neutral_Point_Artist  (self, lambda: self.planform, mode=mode.WING_RIGHT, show=False,
                                                 centered=self.show_full_wing))

        if self.show_full_wing:
            self._add_artist (Planform_Artist       (self, lambda: self.planform, mode=mode.WING_LEFT, as_contour=True))
            self._add_artist (Ref_Planform_Artist   (self, lambda: self.ref_planform, mode=mode.WING_LEFT))
            self._add_artist (Ref_Line_Artist       (self, lambda: self.planform, mode=mode.WING_LEFT, show=False))
            self._add_artist (Flaps_Artist          (self, lambda: self.planform, mode=mode.WING_LEFT, show=True))

        # switch off mouse helper 

        for artist in self._artists: artist.set_show_mouse_helper (False) 


    @override
    def setup_viewRange (self):
        """ define view range of this plotItem"""

        self.viewBox.autoRange (padding=0.08)

        self.viewBox.setDefaultPadding(0.05)
        self.viewBox.setAspectLocked()
        self.viewBox.invertY(True)
        self.viewBox.enableAutoRange()

        self.showGrid(x=False, y=False)
        self.showAxis('left', show=False)
        self.showAxis('bottom', show=True)

    @property
    def show_full_wing (self) -> bool:
        return self._show_full_wing


    @override
    def _settings (self) -> dict:
        """ no settings - show is controlled by Diagram_Wing (2D or 3D) """
        return {}


    @override
    def _set_settings (self, aDict : dict):
        """ ignore a saved show state - show is controlled by Diagram_Wing (2D or 3D) """
        pass

    
    def set_show_full_wing (self, aBool : bool):
        self._show_full_wing = aBool
        show_np = self.show_np

        # switch off existing artists
        for artist in self._artists:
            artist.set_show (False)

        # rebuild artists with new mode
        self._artists.clear()
        if self.scene():
            try:                            # remove any connected scene mouse clickedsignals 
                self.scene().sigMouseClicked.disconnect ()
            except TypeError:
                pass
        self.setup_artists()
        self.set_show_np (show_np)                                  # NP is recreated - centered or not
        self.refresh()


    @property
    def show_wingSections (self) -> bool: 
        return self._get_artist (WingSections_Artist)[0].show

    def set_show_wingSections (self, aBool : bool): 
        self._show_artist (WingSections_Artist, aBool)


    @property
    def show_ref_line (self) -> bool: 
        return self._get_artist (Ref_Line_Artist)[0].show

    def set_show_ref_line (self, aBool : bool): 
        self._show_artist (Ref_Line_Artist, aBool)


    @property
    def show_flaps (self) -> bool: 
        return self._get_artist (Flaps_Artist)[0].show

    def set_show_flaps (self, aBool : bool): 
        self._show_artist (Flaps_Artist, aBool)


    @property
    def airfoil_name_artist (self) -> Airfoil_Name_Artist:
        return self._get_artist (Airfoil_Name_Artist) [0]

    @property
    def show_airfoils (self) -> bool: 
        return self.airfoil_name_artist.show

    def set_show_airfoils (self, aBool : bool): 
        self.airfoil_name_artist.set_show (aBool)
        self.setup_viewRange()                                      # ensure airfoil names fit in current view 
        if self._section_panel is not None:                         # lazy - not created if only panel_wing is used
            self.section_panel.refresh()                            # enable nick checkbox 


    @property
    def show_np (self) -> bool: 
        return self._get_artist (Neutral_Point_Artist)[0].show
    
    def set_show_np (self, aBool : bool): 
        self._show_artist (Neutral_Point_Artist, aBool)


    @property
    def section_panel (self) -> Edit_Panel:
        """ return section panel within view panel"""

        if self._section_panel is None:    
            l = QGridLayout()
            r,c = 0, 0 
            CheckBox (l,r,c, text="Reference Line", colSpan=2, 
                        get=lambda: self.show_ref_line,
                        set=self.set_show_ref_line,
                        toolTip="Show the chord reference line on the wing.")
            r += 1
            CheckBox (l,r,c, text="Wing Sections", colSpan=2, 
                        get=lambda: self.show_wingSections, set=self.set_show_wingSections,
                        toolTip="Show the wing section positions.")
            r += 1
            CheckBox (l,r,c, text="Flaps", colSpan=2, 
                        get=lambda: self.show_flaps, set=self.set_show_flaps,
                        toolTip="Show the flaps and their hinge line.")
            r += 1
            CheckBox (l,r,c, text="Neutral Point (geometric)", colSpan=3, 
                      get=lambda: self.show_np, set=self.set_show_np,
                      toolTip="Show the geometric neutral point of the wing.")
            r += 1
            CheckBox (l,r,c, text="Airfoils", 
                      get=lambda: self.show_airfoils, set=self.set_show_airfoils,
                      toolTip="Show airfoil names at their wing sections.")

            l.setColumnMinimumWidth (0,70)
            l.setColumnMinimumWidth (1,80)
            l.setColumnStretch (3,5)

            self._section_panel = Edit_Panel (layout=l, auto_height=True, 
                                              has_head    = True,
                                              title       = self.name,
                                              switchable  = True,               # Diagram_Wing switches 3D off/on
                                              switched_on = lambda: self.show,  
                                              on_switched = lambda aBool: self.set_show(aBool))

        return self._section_panel 




class Item_Wing_Airfoils (Item_Abstract):
    """ 
    Diagram (Plot) Item for airfoils of a wing
    """

    name        = "Airfoils"

    @override
    def _on_airfoil_changed (self):
        """ slot when airfoil changed  """

        if self.isVisible_effective():
            self.refresh_diagram()


    @override
    def refresh(self):
        """ override to set legend cols"""
        super().refresh()
        if self.legend:
            self.legend._legend.setColumnCount (4)
            self.legend.setOffset ((-10, 1))


    @override
    def setup_artists (self):
        """ create and setup the artists of self"""

        self._add_artist (Airfoil_Artist    (self, lambda: self.planform, show_legend=True,
                                             real_size = True))


    @override
    def setup_viewRange (self):
        """ define view range of this plotItem"""

        self.viewBox.setDefaultPadding(0.02)
        self.viewBox.setAspectLocked()
        self.viewBox.enableAutoRange()

        self.showGrid(x=False, y=False)
        self.showAxis('left', show=False)
        self.showAxis('bottom', show=True)

        self.setContentsMargins ( 10,10,20,20)


    @property
    def airfoil_artist (self) -> Airfoil_Artist:
        return self._get_artist (Airfoil_Artist) [0]

    @property
    def real_size (self) -> bool:
        return self.airfoil_artist.real_size
    
    def set_real_size (self, aBool : bool):
        self.airfoil_artist.set_real_size (aBool)
        self._viewRange_set = False                                 # only own view range - not the 3D camera
        self.refresh_diagram(also_viewRange=False)


    @property
    def airfoil_use_nick (self) -> bool:
        return self.wing.airfoil_use_nick

    def set_airfoil_use_nick (self, aBool : bool):
        self.wing.set_airfoil_use_nick (aBool)
        self.refresh_diagram(also_viewRange=False)

    @property
    def section_panel (self) -> Edit_Panel:
        if self._section_panel is None:
            l = QGridLayout()
            r,c = 0, 0
            CheckBox (l,r,c, text="Also blended",
                      get=lambda: self.airfoil_artist.show_strak,
                      set=self.airfoil_artist.set_show_strak,
                      toolTip="Include blended airfoils at intermediate wing sections.")
            r += 1
            CheckBox (l,r,c, text="Use airfoils nick name",
                      get=lambda: self.airfoil_use_nick, set=self.set_airfoil_use_nick,
                      toolTip=f"Show airfoil nicknames instead of names. "
                              f"Nicknames are defined in diagram '{Diagram_Airfoils.name}'.")
            r += 1
            CheckBox (l,r,c, text="In real size",
                      get=lambda: self.real_size, set=self.set_real_size,
                      toolTip="Show airfoils scaled and positioned by their wing section chords.")
            r += 1
            CheckBox (l,r,c, text="Show data",
                      get=lambda: self.airfoil_artist.show_data,
                      set=self.airfoil_artist.set_show_data,
                      toolTip="Show airfoil measurements in a table instead of the legend.")
            l.setColumnStretch (3,2)

            self._section_panel = Edit_Panel (title=self.name, layout=l, auto_height=True,
                                              switchable=True,
                                              switched_on = lambda: self.show,  
                                              on_switched = lambda aBool: self.set_show(aBool))
        return self._section_panel


class Item_Wing_Data (Item_Abstract):
    """ 
    Diagram (Plot) Item to show wing data 
    """

    name        = "Wing Data"

    show_buttons = False
    show_coords  = False

    @override
    def plot_title(self, **kwargs):

        subtitle = "without dihedral" if self.wing.is_dihedral else ""
        return super().plot_title (title=self.name, subtitle=subtitle, **kwargs)

    @override
    def setup_viewRange (self):
        """ define view range of this plotItem"""

        self.showGrid(x=False, y=False)
        self.showAxis('left', show=False)
        self.showAxis('bottom', show=False)

        self.setContentsMargins ( 10,10,20,20)

    @override
    def setup_artists(self):

        self._add_artist (Wing_Data_Artist (self, lambda: self.planform,
                                          ref_wing_fn=lambda: self.ref_wing, show_legend=True))

    @override
    @property
    def section_panel (self) -> Edit_Panel:
        """ return section panel within view panel"""

        if self._section_panel is None:    
            l = QGridLayout()
            p = Panel_Reference_Wing (self, self.app_model)
            l.addWidget (p, 0, 0)
            self._section_panel = Edit_Panel (layout=l, auto_height=True, title = self.name,
                                              switchable  = True,
                                              switched_on = lambda: self.show,  
                                              on_switched = lambda aBool: self.set_show(aBool))
        return self._section_panel 




class Item_Wing_Performance (Item_Abstract):
    """ 
    Diagram (Plot) Item to show wing vlm performancedata 
    """

    name        = "Wing Performance"

    show_buttons = False
    show_coords  = False

    def __init__(self, *args, **kwargs):
        super().__init__(*args, **kwargs)

        self.app_model.sig_vlm_changed.connect          (self.refresh)
        self.app_model.sig_new_polars.connect           (self.refresh)

    @override
    def plot_title(self, **kwargs):

        vlm_polar = self.app_model.cur_vlm_polar
        if vlm_polar.is_T1:
            speed = vlm_polar.vtas
            subtitle = f"T1, Flight speed: {speed:.1f} m/s" if speed is not None else "Flight speed not available"
        elif vlm_polar.is_T2:
            load = vlm_polar.t2_wing_load * 10.0
            subtitle = f"T2, Wing load: {load:.1f} g/dm²" if load is not None else "Wing load not available"
        else:
            subtitle = "No VLM polar available"
        return super().plot_title (subtitle=subtitle, **kwargs)

    @override
    def setup_viewRange (self):
        """ define view range of this plotItem"""

        self.showGrid(x=False, y=False)
        self.showAxis('left', show=False)
        self.showAxis('bottom', show=False)

        self.setContentsMargins ( 10,10,20,20)

    @override
    def setup_artists(self):

        self._add_artist (Wing_Performance_Artist (self, lambda: self.planform,
                                                   polar_fn=lambda: self.app_model.cur_vlm_polar,
                                                   ref_polar_fn=lambda: self.app_model.ref_vlm_polar,
                                                   ref_wing_fn=lambda: self.ref_wing,
                                                   show_legend=True))


    def _format_polar_def (self, polar_def : Polar_Definition) -> str:
        """ format a polar definition for combobox like '400k N7 | 14,6m/s'"""
        return polar_def.name_with_base (self.wing.planform.chord_root)


    @property
    def polar_def_list (self) -> list[str]:
        """ polar definitions as list of formatted strings for combobox"""
        polar_defs = self.app_model.polar_definitions
        return [self._format_polar_def (polar_def) for polar_def in polar_defs]


    @property
    def polar_def_name (self) -> str:
        """ display name of the current polar definition """
        polar_def = self.app_model.cur_polar_def
        return self._format_polar_def (polar_def) if polar_def is not None else None
    
        
    def set_polar_def_name (self, new_polar_def_name): 
        """ set polar definition of wingSection at root by name"""
        polar_defs = self.app_model.polar_definitions
        for polar_def in polar_defs:
            polar_def_name = self._format_polar_def (polar_def)
            if polar_def_name == new_polar_def_name: 
                self.app_model.set_cur_polar_def (polar_def)

    @override
    @property
    def section_panel (self) -> Edit_Panel:
        """ return section panel within view panel"""

        if self._section_panel is None:    
            l = QGridLayout()
            r,c = 0, 0

            # Polar definition for root airfoil
            
            Label    (l,r,c, colSpan=4, get=f"Polar of root section")
            r += 1
            ComboBox (l,r,c, width=None, 
                        get=lambda: self.polar_def_name, set=self.set_polar_def_name,
                        options=lambda: self.polar_def_list,
                        toolTip=lambda: f"Select the root-section polar for wing performance.\n"
                                        f"Current: {self.polar_def_name or 'none'}")
            self._section_panel = Edit_Panel (layout=l, auto_height=True, 
                                              has_head    = True, title       = self.name,
                                              switchable  = False)
        return self._section_panel 



class Item_Airfoils (Item_Abstract):
    """ 
    Diagram (Plot) Item for airfoils of a planform
    """

    name        = "Airfoils"                                   

    @override
    def _on_airfoil_changed (self):
        """ slot when airfoil changed  """

        if self.isVisible_effective():
            self.refresh()

    @override
    def setup_artists (self):
        """ create and setup the artists of self"""

        self._add_artist (Airfoil_Artist    (self, lambda: self.planform, show_legend=True))


    @override
    def setup_viewRange (self):
        """ define view range of this plotItem"""

        self.viewBox.autoRange (padding=0.08)                                         # first ensure best range x,y 
        self.viewBox.setAspectLocked()
        self.viewBox.enableAutoRange(axis=pg.ViewBox.XAxis, enable=True)
        self.showGrid(x=True, y=True)

        # reduce vertical spacing of legend as there can be many airfoils
        if self.legend:
            self.legend.set_vertical_spacing(-5)

    @property
    def airfoil_artist (self) -> Airfoil_Artist:
        return self._get_artist (Airfoil_Artist) [0]

    
    def set_real_size (self, aBool : bool):
        self.airfoil_artist.set_real_size (aBool)
        self.refresh_diagram(also_viewRange=True)
    

    @property
    def section_panel (self) -> Edit_Panel:
        """ return section panel within view panel"""

        if self._section_panel is None:    
            l = QGridLayout()
            r,c = 0, 0 
            r += 1
            CheckBox (l,r,c, text="In real size",
                        get=lambda: self.airfoil_artist.real_size,
                        set=self.set_real_size,
                        toolTip="Show airfoils scaled and positioned by their wing section chords.")
            r += 1
            CheckBox (l,r,c, text="Show data",
                        get=lambda: self.airfoil_artist.show_data,
                        set=self.airfoil_artist.set_show_data,
                        toolTip="Show airfoil measurements in a table instead of the legend.")

            self._section_panel = Edit_Panel (title=self.name, layout=l, auto_height=True,
                                              switchable  = True,
                                              switched_on = lambda: self.show,  
                                              on_switched = lambda aBool: self.set_show(aBool))
        return self._section_panel 



#-------------------------------------------------------------------------------


class Item_Polars (Item_Abstract):
    """ 
    Diagram (Plot) Item for polars 
    """

    name        = "Polar"                          # used for link and section header 

    def __init__(self, *args, **kwargs):

        self._xyVars    = None
        self._xyVars_show_dict = {}                     # dict of xyVars shown up to now 

        self._title_item2 = None                        # a second 'title' for x-axis 
        self._autoRange_not_set = True                  # to handle initial no polars to autoRange 
        self._switch_btn  = None
        self._popup_menu  = None                        # popup menu for variable selection
        self._popup_menu_is_open = False

        super().__init__(*args, **kwargs)

        # connect to model signals

        self.app_model.sig_new_polars.connect               (self.refresh)
        self.app_model.sig_polar_set_changed.connect        (self.refresh)

    @override
    def _on_airfoil_changed (self):
        """ slot when airfoil changed  """

        if self.isVisible_effective():
            self.refresh()

    @override
    def _settings (self) -> dict:
        """ return dictionary of self settings"""
        d = super()._settings()

        # axes x, y variables
        toDict (d, "xyVars", (str(self.xVar), str(self.yVar)))
        return d


    @override
    def _set_settings (self, d : dict):
        """ set settings of self from dict """

        # axes x, y variables
        xyVars = fromDict(d, 'xyVars', None)                          
        if xyVars is not None:
            self.set_xyVars (xyVars)
        super()._set_settings(d)


    @property 
    def has_reset_button (self) -> bool:
        """ reset view button in the lower left corner"""
        # to be overridden
        return False 


    @override
    def plot_title (self):
        """ override to have 'title' at x,y axis"""

        # remove existing title item 
        if isinstance (self._title_item, pg.LabelItem):
            self.scene().removeItem (self._title_item)          # was added directly to the scene via setParentItem
        if isinstance (self._title_item2, pg.LabelItem):
            self.scene().removeItem (self._title_item2)         # was added directly to the scene via setParentItem
       
        # y-axis
        p = Text_Button (self.yVar, parent=self, color=QColor(Artist.COLOR_HEADER), size=f"{Artist.SIZE_HEADER}pt",
                         itemPos=(0,0), parentPos=(0,0), offset=(60,5))
        p.clicked.connect (lambda pos: self._btn_var_clicked("y",pos)) 
        p.setToolTip (f"Select polar variable for y axis")           
        self._title_item = p

        # x-axis
        p = Text_Button (self.xVar, parent=self, color=QColor(Artist.COLOR_HEADER), size=f"{Artist.SIZE_HEADER}pt",
                         itemPos=(1,1), parentPos=(1,1), offset=(-15,-50))
        p.setToolTip (f"Select polar variable for x axis")           
        p.clicked.connect (lambda pos: self._btn_var_clicked("x",pos))            
        self._title_item2 = p

        # hint for the user - placed below the y-axis button, shown once and until the button is used 
        #   (plot_title is also called while self is hidden e.g. when settings are applied)
        #   history of help messages is class wide - so only the first of the two polar items shows it
        if self.isVisible_effective() and not self.help_message_was_shown (self):
            self._on_help_message (self, "Click to change",
                                   anchor={'parentPos': (0,0), 'itemPos': (0,0), 'offset': (52,38)})


    def _btn_var_clicked (self, axis, pos : QPoint):
        """ slot - polar var button in diagram clicked - show menu list of variables"""

        # remove help message if it was shown
        self._on_help_message (self, None)

        menu = QMenu()
       
        # Build popup menu 
        for v in var.list_small():
            action = QAction (v.value, menu)
            action.setCheckable (True)
            if axis == "y":
                action.setChecked (v == self.yVar)
                action.triggered.connect (lambda  checked, v=v: self.set_yVar (v))
            else:
                action.setChecked (v == self.xVar)
                action.triggered.connect (lambda  checked, v=v: self.set_xVar (v))
            menu.addAction (action)

        # open non-modal popup menu at pos
        self._open_popup_menu (menu, pos)


    def _add_xyVars_to_show_dict (self):
        """ add actual xyVars and viewRange to the dict of already shown combinations"""
        self._xyVars_show_dict[self._xyVars] = self.viewBox.viewRect()
        self._refresh_switch_btn ()


    def _refresh_switch_btn (self):
        """ hide/show switch diagram button"""

        l = list (self._xyVars_show_dict.keys())

        if not self._xyVars in l: return                    # not yet in dict - race condition                         
        if len(l) < 2: return                               # only one diagram shown so far
                
        if len(l) == 2:
            l.remove (self._xyVars)                             
            text = f"Switch to {l[0][1]} vs {l[0][0]}"      # switch directly to second
        else: 
            text = f"Switch to ..."

        if self._switch_btn is not None:                    # remove existing button - setText doesn't work well here
            self._switch_btn.clicked.disconnect(self._switch_btn_clicked)
            self.scene().removeItem(self._switch_btn)

        # create switch button
        p = Text_Button (text, parent=self, color=QColor(Artist.COLOR_LEGEND), size=f"{Artist.SIZE_NORMAL}pt",
                        itemPos=(0,0), parentPos=(0,0), offset=(130,2), frame_pad=0)
        p.clicked.connect(self._switch_btn_clicked)  
        p.setToolTip (f"Switch to polar diagram")
        self._switch_btn = p


    def _switch_btn_clicked (self, pos : QPoint):
        """ switch button clicked - direct switch or show menu of available diagrams"""

        l = list (self._xyVars_show_dict.keys())

        if len(l) == 2:
            # switch directly to second
            l.remove (self._xyVars)                               
            self._set_xyVars_from_switch (l[0])

        elif len(l) > 2:
            # build and open popup menu with all diagrams
            menu = QMenu()
            for xyVars in l:
                action = QAction(f"{xyVars[1]} vs {xyVars[0]}", menu)
                action.setCheckable(True)
                action.setChecked(xyVars == self._xyVars)
                action.triggered.connect(lambda checked, xy=xyVars: self._set_xyVars_from_switch(xy))
                menu.addAction(action)

            self._open_popup_menu (menu, pos)

        # refresh button after menu closed
        QTimer.singleShot (10, self._refresh_switch_btn)    


    def _open_popup_menu (self, aMenu : QMenu, pos: QPoint):
        """ 
        Open a given popup menu at pos - with handling of menu open flag
        """

        # aMenu must bei instance variable to avoid garbage collection
        self._popup_menu = aMenu   

        # Mark menu open to suppress hover/UI flicker
        self._popup_menu_is_open = True

        # Show non-modal popup (no nested event loop)
        self._popup_menu.popup(pos)

        # When the menu hides, clear the flag
        def on_hide():
            self._popup_menu_is_open = False

        aMenu.aboutToHide.connect(on_hide)


    def _set_xyVars_from_switch (self, xyVars):
        """ set xyVars from switch button menu selection"""

        # save current diagram's viewRect before switching
        self._xyVars_show_dict[self._xyVars] = self.viewBox.viewRect()

        try:
            viewRect = self._xyVars_show_dict [xyVars]
        except KeyError:
            return

        # set new xyVars
        self._xyVars = xyVars
        self.setup_viewRange (rect=viewRect)        # restore view Range
        self._refresh_artist_xy ()                  # draw new polar


    @override
    def hoverEvent(self, ev):
        """ overridden to show/hide switch diagram button on hover"""

        super().hoverEvent (ev)

        if self._switch_btn is not None and not self._popup_menu_is_open:
            if ev.enter:
                n_diag = len(self._xyVars_show_dict.keys())
                if n_diag > 1:
                    self._switch_btn.show()
            elif ev.exit:
                self._switch_btn.hide()


    def _refresh_artist_xy (self): 
        """ refresh polar artist with new diagram variables"""

        artist : Polar_Artist
        for artist in self._artists:
            artist.set_xyVars (self._xyVars)

        self.plot_title()


    @property
    def xVar (self) -> var:
        return self._xyVars[0]

    def set_xVar (self, varType : var):
        """ set x diagram variable"""

        # save current state - here: only if it is already in dict or first time
        if self._xyVars in self._xyVars_show_dict or not self._xyVars_show_dict:
            self._xyVars_show_dict[self._xyVars] = self.viewBox.viewRect()

        self._xyVars = (varType, self._xyVars[1])
        # wait a little until user is sure for new xyVars (prev/next buttons)
        QTimer.singleShot (3000, self._add_xyVars_to_show_dict)

        self._refresh_artist_xy ()
        self.setup_viewRange ()


    @property
    def yVar (self) -> var:
        return self._xyVars[1]

    def set_yVar (self, varType: var):
        """ set y diagram variable"""

        # save current state - here: only if it is already in dict or first time
        if self._xyVars in self._xyVars_show_dict or not self._xyVars_show_dict:
            self._xyVars_show_dict[self._xyVars] = self.viewBox.viewRect()

        self._xyVars = (self._xyVars[0], varType)
        # wait a little until user is sure for new xyVars (switch button)
        QTimer.singleShot (3000, self._add_xyVars_to_show_dict)

        self._refresh_artist_xy ()
        self.setup_viewRange ()


    def set_xyVars (self, xyVars : list[str]):
        """ set xyVars from a list of var strings or enum var"""

        xVar = xyVars[0]
        if not isinstance (xVar, var):
            xVar = var(xVar)
        else: 
            xVar = xVar 

        yVar = xyVars[1]
        if not isinstance (yVar, var):
            yVar = var(yVar)
        else: 
            yVar = yVar 
        self._xyVars = (xVar, yVar)

        self._refresh_artist_xy ()
        self.setup_viewRange ()


    @override
    def refresh(self): 
        """ refresh my artists and section panel """

        if self._autoRange_not_set:
            self._viewRange_set = False                     # ensure refresh will setup_viewRange (autoRange)

        super().refresh()
        return


    @override
    def setup_artists (self):
        """ create and setup the artists of self"""

        a = Polar_Artist     (self, lambda: self.planform, xyVars=self._xyVars, 
                              show_all_sections=True,
                              show_legend=True)
        self._add_artist (a)


    @override
    def setup_viewRange (self, rect=None):
        """ define view range of this plotItem"""

        self.viewBox.setDefaultPadding(0.05)

        if rect is None: 
            self.viewBox.autoRange ()                           # ensure best range x,y 

            # it could be that there are initially no polars, so autoRange wouldn't set a range, retry at next refresh
            if  self.viewBox.childrenBounds() != [None,None] and self._autoRange_not_set:
                self._autoRange_not_set = False 
            self.viewBox.enableAutoRange(enable=False)

            self.showGrid(x=True, y=True)
        else: 

            self.viewBox.setRange(rect=rect, padding=0.0)       # restore view Range

        self._set_legend_position ()                            # find nice legend position 


    def _set_legend_position (self):
        """ try to have a good position for legend depending on xyVars"""

        if self.legend is None:
            # normally Artist adds legend  - here to set legend during init 
            self.addLegend(offset=(-10,10),  verSpacing=0 )  
            self.legend.setLabelTextColor (Artist.COLOR_LEGEND)

        if (self.yVar == var.CL or self.yVar == var.ALPHA) and self.xVar == var.CD:
            self.legend.anchor (itemPos=(1,0.5), parentPos=(1,0.5), offset=(-10,0))     # right, middle 

        elif (self.yVar == var.GLIDE or self.yVar == var.SINK) and (self.xVar == var.ALPHA or self.xVar == var.CL):
            self.legend.anchor (itemPos=(0.2,1), parentPos=(0.5,1), offset=(0,-20))     # middle, bottom

        elif (self.yVar == var.CL) and (self.xVar == var.ALPHA):
            self.legend.anchor (itemPos=(0,0), parentPos=(0,0), offset=(40,10))         # left, top

        else:  
            self.legend.anchor (itemPos=(1,0), parentPos=(1,0), offset=(-10,10))        # right, top 

        # reduce vertical spacing 
        if self.legend:
            self.legend.set_vertical_spacing(-5)



#-------------------------------------------------------------------------------
# Diagrams  
#-------------------------------------------------------------------------------


class Diagram_Planform (Diagram_Abstract):
    """    
    Diagram view to show/plot Planform - Container for diagram items 
    """

    name   = "Planform"                                     # will be shown in Tabs 

    def __init__(self, *args,  **kwargs):

        self._panel_general = None                          # panel with general settings  
        self._panel_export  = None                          # panel with export buttons

        super().__init__(*args,  **kwargs)


    @property
    def show_wingSections (self) -> bool: 
        return self._get_artist (WingSections_Artist) [0].show
    
    def set_show_wingSections (self, aBool : bool): 
        self._show_artist (WingSections_Artist, show=aBool)
        self._show_artist (Ref_WingSections_Artist, show=aBool)


    @property
    def show_flaps (self) -> bool: 
        artist = self._get_artist (Flaps_Artist)[0]
        return artist.show
    
    def set_show_flaps (self, aBool : bool): 
        self._show_artist (Flaps_Artist, aBool)
        self._viewPanel.refresh()


    @property
    def show_flap_depth (self) -> bool: 
        artist : Flaps_Artist = self._get_artist (Flaps_Artist)[0]
        return artist.show_depth
    
    def set_show_flap_depth (self, aBool : bool): 
        artist : Flaps_Artist
        for artist in self._get_artist (Flaps_Artist):
            artist.set_show_depth (aBool)
                                    

    def create_diagram_items (self):
        """ create all plot Items and add them to the layout """

        i = Item_Planform (self,self.app_model)
        self._add_item (i, 0, 0, rowStretch=3)

        i = Item_Chord    (self, self.app_model, show=False)
        self._add_item (i, 1, 0, rowStretch=2)
        i.set_desired_xLink_name (Item_Planform.name)
        i.set_xLinked (True)

        i = Item_Chord_Reference  (self, self.app_model, show=False)
        self._add_item (i, 2, 0, rowStretch=2)
        i.set_desired_xLink_name (Item_Planform.name)
        i.set_xLinked (True)


    # --- view section panels ---------------------------------------------------

    @override
    def create_view_panel (self):
        """ 
        creates a view panel to the left of at least one diagram item 
        has a section_panel
        """

        l = QVBoxLayout()
        l.setContentsMargins (QMargins(0, 0, 0, 0)) 

        # commmon panel 
        add_section_caption (l, "Common")
        l.addWidget (self.panel_general,stretch=0)

        # diagrams 
        add_section_caption (l, "Diagrams")

        for item in self.diagram_items:
            if item.section_panel is not None: 
                l.addWidget (item.section_panel,stretch=0)

        l.addStretch   (3)
        l.addWidget    (self.panel_export, stretch=0)              # export at bottom

        self._viewPanel = Container_Panel (layout=l,width=250)


    @property 
    def panel_general (self) -> Edit_Panel | None:
        """ additional section panel with common settings"""

        if self._panel_general is None:

            l = QGridLayout()
            r,c = 0, 0
            CheckBox (l,r,c, text="Show mouse helper", colSpan=2,
                        get=lambda: self.show_mouse_helper, set=self.set_show_mouse_helper,
                        toolTip="Show interactive mouse helpers for editing the diagrams.")
            r += 1
            CheckBox (l,r,c, text="Wing Sections",  colSpan=2,
                        get=lambda: self.show_wingSections, set=self.set_show_wingSections,
                        toolTip="Show wing section positions in the diagrams.")

            r += 1
            p = Panel_Reference_Wing (self, self.app_model)
            l.addWidget(p, r, c, 1, 3)

            r += 1
            CheckBox (l,r,c, text="Flaps", 
                        get=lambda: self.show_flaps, set=self.set_show_flaps,
                        toolTip="Show flaps and their hinge line in the diagrams.")
            CheckBox (l,r,c+1, text="Flap Depth", 
                        get=lambda: self.show_flap_depth, set=self.set_show_flap_depth,
                        hide=lambda: not self.show_flaps,
                        toolTip="Show flap depths in millimetres and as percentages of chord.")

            l.setColumnMinimumWidth (0,70)
            l.setColumnStretch (2,5)
            l.setRowStretch (r+1,3)

            self._panel_general = Edit_Panel (title="Common Options", has_head=False, layout=l, auto_height=True,
                                        main_margins  = (10, 5, 5, 5),
                                        switchable=False, switched_on=True)
        return self._panel_general 


    @property 
    def panel_export (self) -> Edit_Panel | None:
        """ additional section panel with export buttons"""

        if self._panel_export is None:

            l = QGridLayout()
            r,c = 0, 0
            Button  (l,r,c, text="DXF...", width=100, set=self.export_dxf,
                     toolTip="Open the dialog to export the planform as DXF.")
            l.setColumnStretch (2,2)
            r += 1
            Button      (l,r,c, text="CSV...", width=100, set=self.export_csv,
                         toolTip="Export the wing sections as CSV file.")

            self._panel_export = Edit_Panel (title="Export to", layout=l,
                                             auto_height=True, main_margins = (10, 5,10, 10),
                                             switchable=False, switched_on=True)
        return self._panel_export 


    def export_dxf (self):
        """open export planform to dxf dialog """

        dialog = Dialog_Export_DXF (self.panel_export, self.wing, parentPos=(1.3,0.0), dialogPos=(0,1.2))  
        dialog.exec()     


    def export_csv (self):
        """ export the wing sections to a csv file"""

        filename = f"{self.wing.parm_path.stem}_wing.csv"
        directory = os.path.join (self.wing.workingDir, filename)
        pathFileName, _ = QFileDialog.getSaveFileName (
            self.panel_export, caption="Export Wing Sections", directory=directory,
            filter="CSV files (*.csv)")
        if pathFileName:
            self._save_csv ("Export Wing Sections", pathFileName,
                            lambda: self.planform.wingSections.export_to_csv (pathFileName))




class Diagram_Making_Of (Diagram_Abstract):
    """    
    Diagram view to with several diagram items to show, how a planform is build 
    """

    name   = "Welcome"                                        # will be shown in Tabs 

    def __init__(self, *args, **kwargs):

        self._show_wingSections = False
        self._show_flaps = False

        super().__init__(*args, **kwargs)

        self.graph_layout.setContentsMargins (10,30,20,10)     # default margins
        self.graph_layout.setHorizontalSpacing (20)


    @override
    @property
    def diagram_items (self) -> list['Item_Making_Of_Abstract']:
        """ list of my diagram items """
        return super().diagram_items


    @property
    def show_wingSections (self) -> bool: 
        return self._show_wingSections
    
    def set_show_wingSections (self, aBool : bool): 
        self._show_wingSections = aBool == True
        self._show_artist (WingSections_Artist, show=aBool)


    @property
    def show_flaps (self) -> bool: 
        return self._show_flaps
    
    def set_show_flaps (self, aBool : bool): 
        self._show_flaps = aBool == True
        self._show_artist (Flaps_Artist, aBool)


    def create_diagram_items (self):
        """ create all plot Items and add them to the layout """

        item = Item_Making_Of_Welcome (self,self.app_model)
        self._add_item (item, 0, 0)

        item = Item_Making_Of_Chord (self, self.app_model)
        self._add_item (item, 0, 1)

        item = Item_Making_Of_Chord_Reference (self, self.app_model)
        self._add_item (item, 0, 2)

        item = Item_Making_Of_Planform (self, self.app_model)
        self._add_item (item, 1, 0, colspan=2)

        item = Item_Making_Of_Paneled (self, self.app_model)
        self._add_item (item, 1, 2)

        self.graph_layout.setRowStretchFactor (0,2)
        self.graph_layout.setRowStretchFactor (1,3)

        self.graph_layout.setColumnStretchFactor (0,1)
        self.graph_layout.setColumnMinimumWidth (0,400)
        
        self.graph_layout.setColumnStretchFactor (1,3)
        self.graph_layout.setColumnStretchFactor (2,3)



    @override
    def create_view_panel (self):
        """ 
        creates a view panel to the left of at least one diagram item 
        has a section_panel
        """
        l = QVBoxLayout()
        l.setContentsMargins (QMargins(0, 0, 0, 0)) 

        add_section_caption (l, "Diagram Options")

        l.addWidget (self.section_panel,stretch=0)
        l.addStretch (1)

        self._viewPanel = Container_Panel (layout=l,width=250)


    # --- view section panels ---------------------------------------------------

    @property
    def section_panel (self) -> Edit_Panel:
 
        if self._section_panel is None:

            l = QGridLayout()
            r,c = 0, 0
            CheckBox (l,r,c, text="Show mouse helper", 
                      get=lambda: self.show_mouse_helper, set=self.set_show_mouse_helper,
                      toolTip="Show interactive points for editing the geometry.")
            r += 1
            Label    (l,r,c, get="Drag the little helper points\nto modify the geometry. ",
                      height=60, style=style.COMMENT).setAlignment(Qt.AlignmentFlag.AlignTop)
            r += 1
            CheckBox (l,r,c, text="Wing Sections", 
                      get=lambda: self.show_wingSections, set=self.set_show_wingSections,
                      toolTip="Show wing sections defining airfoils and flaps.")
            r += 1
            Label    (l,r,c, get="Show the wing sections\ndefining e.g. airfoils and flaps",
                      height=60, style=style.COMMENT).setAlignment(Qt.AlignmentFlag.AlignTop)
            r += 1
            CheckBox (l,r,c, text="Flaps", 
                      get=lambda: self.show_flaps, set=self.set_show_flaps,
                      toolTip="Show flaps defined by the hinge line and flap groups.")
            r += 1
            Label    (l,r,c, get="Show flaps defined by \nthe hinge line and flap groups.",
                      height=60, style=style.COMMENT).setAlignment(Qt.AlignmentFlag.AlignTop)
            r += 1
            SpaceR   (l,r,2)
            l.setColumnStretch (0,2)

            self._section_panel = Edit_Panel (layout=l, auto_height=True,
                                              has_head=False,
                                              switchable=False)
        return self._section_panel 





class Diagram_Wing (Diagram_Abstract):
    """    
    Diagram view to show/plot Wing overview - Container for diagram items 
    """

    name   = "Wing"                                        # will be shown in Tabs 

    def __init__(self, *args, **kwargs):

        self._item_wing     : Item_Wing | None    = None   # 2D wing
        self._item_wing_3d  : Item_Wing_3d | None = None   # 3D wing - None if no OpenGL
        self._show_3d       = True                         # show 3D instead of 2D wing
        self._panel_wing    = None                         # one panel for 2D and 3D wing
        self._panel_export  = None                         # panel with export buttons

        super().__init__(*args, **kwargs)

        # set spacing between the two items

        self.graph_layout.setContentsMargins (20,30,20,10)  # default margins
        self.graph_layout.setVerticalSpacing (50)


    def create_diagram_items (self):
        """ create all plot Items and add them to the layout """

        # 2D and 3D wing - only one of them is shown. Each needs its own row: pyqtgraph's 
        #    GraphicsLayout keeps only one item per cell - the hidden row collapses

        # 3D first - without OpenGL the 2D wing is shown

        try:
            self._item_wing_3d = Item_Wing_3d (self, self.app_model, show=self._show_3d)
            self._add_item (self._item_wing_3d, 1, 0, colspan=3, rowStretch=4)
        except RuntimeError as error:
            logger.warning (f"3D wing view unavailable: {error}")

        self._item_wing = Item_Wing (self, self.app_model, show=not self.show_3d)
        self._add_item (self._item_wing, 0, 0, colspan=3, rowStretch=4)

        # 2D and 3D wing are exclusive - like radio buttons via the header switch of their panels

        if self._item_wing_3d is not None:
            self._item_wing.sig_visible.connect    (self._on_wing_item_visible)
            self._item_wing_3d.sig_visible.connect (self._on_wing_item_visible)

        item = Item_Wing_Data (self, self.app_model)
        self._add_item (item, 2, 0, rowspan=2, columnStretch=1, rowStretch=2)
        # item = Item_Wing_Performance (self, self.app_model)
        # self._add_item (item, 2, 1, rowspan=2, columnStretch=2, rowStretch=2)

        item = Item_Wing_Airfoils (self, self.app_model)
        self._add_item (item, 2, 2, rowspan=2, columnStretch=4, rowStretch=2)


    @property
    def show_3d (self) -> bool:
        """ True if the 3D wing is shown instead of the 2D wing """
        return self._show_3d and self._item_wing_3d is not None


    def set_show_3d (self, aBool : bool):
        """ show the 3D or the 2D wing """
        self._show_3d = aBool == True
        if self._item_wing_3d is None:
            return
        self._item_wing.set_show    (not self.show_3d)
        self._item_wing_3d.set_show (self.show_3d)
        if self._panel_wing is not None:
            self._panel_wing.refresh()                     # show options of 2D or 3D


    def _on_wing_item_visible (self, aBool : bool, item : Diagram_Item):
        """ slot - 2D or 3D wing switched on/off: switch the other one off/on """
        other = self._item_wing_3d if item is self._item_wing else self._item_wing
        other.set_show (not aBool)                         # emits again - but then without change 
        self._show_3d = self._item_wing_3d.isVisible()
        if self._panel_wing is not None:
            self._panel_wing.refresh()


    @property
    def show_full_wing (self) -> bool:
        """ True if both wing halves are shown - 2D and 3D """
        return self._item_wing.show_full_wing


    def set_show_full_wing (self, aBool : bool):
        """ show both wing halves or only the right half - 2D and 3D """
        self._item_wing.set_show_full_wing (aBool)
        if self._item_wing_3d is not None:
            self._item_wing_3d.set_show_mirrored (aBool)


    @override
    def _settings (self) -> dict:
        """ return dictionary of self settings - 2D/3D and full wing (not the items' show state) """
        d = {}
        toDict (d, "show_3d",        self.show_3d)
        toDict (d, "show_full_wing", self.show_full_wing)
        return d


    @override
    def _set_settings (self, d : dict):
        """ apply settings from a dictionary """
        self.set_show_full_wing (fromDict (d, "show_full_wing", True))
        self.set_show_3d        (fromDict (d, "show_3d", False))


    @override
    def create_view_panel (self):
        """ 
        creates a view panel to the left of at least one diagram item 
        has a section_panel
        """

        l = QVBoxLayout()
        l.setContentsMargins (QMargins(0, 0, 0, 0)) 

        add_section_caption (l, "Diagrams")

        # wing 2D / 3D 
        l.addWidget (self.panel_wing,stretch=0)

        for item in self.diagram_items:
            if item in (self._item_wing, self._item_wing_3d):
                continue                                    # options are in panel_wing
            if item.section_panel is not None: 
                l.addWidget (item.section_panel,stretch=0)

        l.addStretch(1)
        l.addWidget (self.panel_export, stretch=0)          # export at bottom

        self._viewPanel = Container_Panel (layout=l,width=250)


    @property
    def panel_export (self) -> Edit_Panel:
        """ panel with export buttons """

        if self._panel_export is None:

            l = QGridLayout()
            Button  (l,0,0, text="STL...", width=100, set=self.export_stl,
                     toolTip="Open the dialog to export the 3D wing as STL file.")
            l.setColumnStretch (2,2)

            self._panel_export = Edit_Panel (title="Export to", layout=l,
                                             auto_height=True, main_margins = (10, 5,10, 10),
                                             switchable=False, switched_on=True)
        return self._panel_export 


    def export_stl (self):
        """ open export 3D wing to STL dialog """

        dialog = Dialog_Export_STL (self.panel_export, self.wing, parentPos=(1.3,0.0), dialogPos=(0,1.2))  
        dialog.exec()     


    @property
    def panel_wing (self) -> Edit_Panel:
        """ panel with options of the 2D or the 3D wing """

        if self._panel_wing is None:

            item_2d = self._item_wing
            item_3d = self._item_wing_3d
            is_2d   = lambda: not self.show_3d
            is_3d   = lambda: self.show_3d

            l = QGridLayout()
            r,c = 0, 0 
            CheckBox (l,r,c, text="Show 3D", colSpan=2,
                      get=lambda: self.show_3d, set=self.set_show_3d,
                      hide=lambda: item_3d is None,
                      toolTip="Show the 3D wing instead of the 2D wing.")
            r += 1
            CheckBox (l,r,c, text="Full Wing", colSpan=2,
                      get=lambda: self.show_full_wing, set=self.set_show_full_wing,
                      toolTip="Show both wing halves instead of only the right half.")

            # 2D wing

            r += 1
            CheckBox (l,r,c, text="Reference Line", colSpan=2, hide=lambda: not is_2d(),
                      get=lambda: item_2d.show_ref_line, set=item_2d.set_show_ref_line,
                      toolTip="Show the chord reference line on the wing.")
            r += 1
            CheckBox (l,r,c, text="Wing Sections", colSpan=2, hide=lambda: not is_2d(),
                      get=lambda: item_2d.show_wingSections, set=item_2d.set_show_wingSections,
                      toolTip="Show the wing section positions.")
            r += 1
            CheckBox (l,r,c, text="Flaps", colSpan=2, hide=lambda: not is_2d(),
                      get=lambda: item_2d.show_flaps, set=item_2d.set_show_flaps,
                      toolTip="Show the flaps and their hinge line.")
            r += 1
            CheckBox (l,r,c, text="Neutral Point (geometric)", colSpan=2, hide=lambda: not is_2d(),
                      get=lambda: item_2d.show_np, set=item_2d.set_show_np,
                      toolTip="Show the geometric neutral point of the wing.")
            r += 1
            CheckBox (l,r,c, text="Airfoils", colSpan=2, hide=lambda: not is_2d(),
                      get=lambda: item_2d.show_airfoils, set=item_2d.set_show_airfoils,
                      toolTip="Show airfoil names at their wing sections.")

            # 3D wing

            if item_3d is not None:
                r += 1
                CheckBox (l,r,c, text="Surface", colSpan=2, hide=lambda: not is_3d(),
                          get=lambda: item_3d.show_surface, set=item_3d.set_show_surface)
                if DEV_MODE:
                    r += 1
                    CheckBox (l,r,c, text="Mesh (dev mode)", colSpan=2, hide=lambda: not is_3d(),
                            get=lambda: item_3d.show_mesh, set=item_3d.set_show_mesh)
                r += 1
                CheckBox (l,r,c, text="Outline", colSpan=2, hide=lambda: not is_3d(),
                          get=lambda: item_3d.show_outline, set=item_3d.set_show_outline)
                r += 1
                CheckBox (l,r,c, text="Wing Name", colSpan=2, hide=lambda: not is_3d(),
                          get=lambda: item_3d.show_name, set=item_3d.set_show_name,
                          toolTip="Print the wing name on the upper surface.")
                r += 1
                CheckBox (l,r,c, text="Auto rotate", colSpan=2, hide=lambda: not is_3d(),
                          get=lambda: item_3d.auto_rotate, set=item_3d.set_auto_rotate,
                          toolTip="Let the wing rotate slowly.")

            l.setColumnMinimumWidth (0,70)
            l.setColumnStretch (1,5)

            self._panel_wing = Edit_Panel (layout=l, title="Wing",
                                           auto_height=True, 
                                           has_head    = True,
                                           switchable  = False)

        return self._panel_wing 


class Diagram_Airfoils (Diagram_Abstract):
    """    
    Diagram view to show/plot airfoil diagrams - Container for diagram items 
    """

    name   = "Airfoils"                                     # will be shown in Tabs 

    def __init__(self, *args, **kwargs):

        self._panel_polar   = None 
        self._panel_common  = None                          # panel with general settings  
        self._panel_export  = None

        self._show_operating_points = False                 # show polars operating points 
        self._show_strak            = False                 # show blended airfoils
        self._min_re_asK            = 10                    # minimum re number / 1000 to plot 
        self._apply_min_re          = True                  # activate min re number 
        self._show_VLM_polars       = False                 # show only VLM polars instead of normal polars

        super().__init__(*args, **kwargs)

        self._apply_min_re_to_artists ()

        # connect to app model signals for refreshing the view panel
        self.app_model.sig_polar_set_changed.connect  (self._viewPanel.refresh)     # update polar defs
        self.app_model.sig_planform_changed.connect   (self._viewPanel.refresh)     # update vtas in polar defs

    # -------------

    @property
    def polar_defs (self) -> list [Polar_Definition]:
        """ actual polar definitions"""
        return self.wing.polar_definitions

    @property
    def chord_root (self) -> float:
        """ chord at root section"""
        return self.wing.planform.chord_root


    @override
    def create_diagram_items (self):
        """ create all plot Items and add them to the layout """

        r = 0 

        self._add_item (Item_Airfoils (self, self.app_model), r, 0, colspan=2,  rowStretch=3)

        if Worker.ready:
            r += 1
            default_settings = [{"xyVars" : (var.CD,var.CL)}, {"xyVars" : (var.CL,var.GLIDE)}]

            for iItem in [0,1]:
                # create Polar items with init values vor axes variables 
                item = Item_Polars (self, self.app_model, show=False)
                item.name = f"{Item_Polars.name}_{iItem+1}"                 # set unique name as there a multiple items
                item._set_settings (default_settings[iItem])                        # set default settings first
                self._add_item (item, r, iItem, rowStretch=4)
 

    @override
    def create_view_panel (self):
        """ 
        creates a view panel to the left of at least one diagram item 
        has a section_panel
        """
        l = QVBoxLayout()
        l.setContentsMargins (QMargins(0, 0, 0, 0)) 

        # commmon panel 
        add_section_caption (l, "Common")
        l.addWidget (self.panel_common,stretch=0)

        # diagrams 
        add_section_caption (l, "Diagrams")

        for item in self.diagram_items:
            if item.section_panel is not None: 
                l.addWidget (item.section_panel,stretch=0)

        l.addWidget (self.panel_polar,stretch=0)

        l.addStretch   (3)
        l.addWidget    (self.panel_export, stretch=0)              # export at bottom

        self._viewPanel = Container_Panel (layout=l,width=250)


    @property
    def airfoil_use_nick (self) -> bool:
        return self.wing.airfoil_use_nick
    def set_airfoil_use_nick (self, aBool : bool):
        self.wing.set_airfoil_use_nick (aBool)
        self.refresh()

    @property 
    def airfoil_nick_prefix (self) -> str:
        return self.wing.airfoil_nick_prefix
    def set_airfoil_nick_prefix (self, aVal : str):
        self.wing.set_airfoil_nick_prefix (aVal)
        self.refresh()
    
    @property 
    def airfoil_nick_base (self) -> str:
        return self.wing.airfoil_nick_base
    def set_airfoil_nick_base (self, aVal : str):
        self.wing.set_airfoil_nick_base (aVal)
        self.refresh()


    @property
    def show_polars (self) -> bool:
        """ show polar diagrams """
        return self._show_item (Item_Polars)

    def set_show_polars (self, aBool : bool, silent=False):
        self._set_show_item (Item_Polars, aBool, silent=silent)


    @property 
    def show_operating_points (self) -> bool:
        """ show polar operating points """
        return self._show_operating_points

    def set_show_operating_points (self, aBool : bool):
        self._show_operating_points = aBool

        artist : Polar_Artist
        for artist in self._get_artist (Polar_Artist):
            artist.set_show_points (aBool) 


    @property 
    def show_strak (self) -> bool:
        """ show blended airfoils """
        return self._show_strak

    def set_show_strak (self, aBool : bool):
        self._show_strak = aBool

        artist : Polar_Artist
        for artist in self._get_artist ([Polar_Artist, Airfoil_Artist]):
            artist.set_show_strak (aBool) 

    @property 
    def min_re_asK (self) -> int:
        """ minimum re number / 1000 to plot  """
        return self._min_re_asK

    def set_min_re_asK (self, aVal : int):
        self._min_re_asK = clip (aVal,1,1000) 
        self._apply_min_re_to_artists ()

    @property 
    def apply_min_re (self) -> bool:
        """ should min_re be applied  """
        return self._apply_min_re

    def set_apply_min_re (self, aBool : bool):
        self._apply_min_re = aBool == True 
        self.panel_polar.refresh()
        self._apply_min_re_to_artists ()


    def _apply_min_re_to_artists (self):
        """ tell artists to apply min_re - update view range """
        artist : Polar_Artist
        for artist in self._get_artist (Polar_Artist):
            artist.set_min_re_asK (self._min_re_asK if self.apply_min_re else 0) 

        for item in self._get_items (Item_Polars):
            item.setup_viewRange ()

    @property
    def show_VLM_polars (self) -> bool:
        """ show only VLM polars instead of normal polars """
        return self._show_VLM_polars
    def set_show_VLM_polars (self, aBool : bool):
        self._show_VLM_polars = aBool == True 
        artist : Polar_Artist
        for artist in self._get_artist (Polar_Artist):
            artist.set_show_VLM_polars (aBool) 


    @property 
    def panel_common (self) -> Edit_Panel | None:
        """ additional section panel with common settings"""

        if self._panel_common is None:

            l = QGridLayout()
            r,c = 0, 0
            CheckBox (l,r,c, text="Show blended airfoils", colSpan=4,
                    get=lambda: self.show_strak, set=self.set_show_strak,
                    toolTip="Include blended airfoils and their polars at intermediate wing sections.")
            r += 1
            CheckBox (l,r,c, text="Use airfoils nick name", colSpan=4,
                    get=lambda: self.airfoil_use_nick, set=self.set_airfoil_use_nick,
                    toolTip="Show generated airfoil nicknames instead of airfoil names.")
            r += 1
            Field    (l,r,c+1, lab="Prefix", width=60,
                    get=lambda: self.airfoil_nick_prefix, set=self.set_airfoil_nick_prefix,
                    toolTip="Prefix used when generating airfoil nicknames.")
            r += 1
            FieldI   (l,r,c+1, lab="Base", width=60, step=10, lim=(10, 9990), 
                    get=lambda: self.airfoil_nick_base, set=self.set_airfoil_nick_base,
                    toolTip="The base is multiplied by the section's relative chord, rounded, "
                            "and appended to the nickname prefix.")

            r += 1
            l.setColumnMinimumWidth (0,20)
            l.setColumnMinimumWidth (1,50)
            l.setColumnMinimumWidth (2,70)
            l.setColumnStretch (2,2)
            l.setColumnStretch (3,5)

            self._panel_common = Edit_Panel (title="Common Options", has_head=False, 
                                             layout=l, auto_height=True,
                                             switchable=False, switched_on=True)
        return self._panel_common 


    @property
    def panel_polar (self) -> Edit_Panel:
        """ return polar extra panel to admin polar definitions and define polar diagrams"""

        if self._panel_polar is None:
        
            l = QGridLayout()
            r,c = 0, 0

            Label (l,r,c, colSpan=6, get="Definitions for root") 
            drivers = []
            if Worker.ready:
                drivers.append("Xfoil")
            if Neuralfoil_Evaluator.ready:
                drivers.append(Neuralfoil_Evaluator.NAME)
            text = ", ".join(drivers) + "  "
            Label  (l, r, c, colSpan=6, get=text, style=style.COMMENT, fontSize=size.SMALL,
                    align=Qt.AlignmentFlag.AlignRight)
            r += 1

            # helper panel for polar definitions 

            p = Panel_Polar_Defs (self, lambda: self.polar_defs, 
                                  auto_height=True, width=(None,250),
                                  chord_fn=lambda: self.chord_root)

            p.sig_polar_def_changed.connect (self.app_model.notify_polar_definitions_changed)

            l.addWidget (p, r, c, 1, 6)
            l.setRowStretch (r,1)

            # minimum re number to plot 

            r += 1
            CheckBox    (l,r,c, text="Exclude Re less than", colSpan=4,
                            obj=self, prop=Diagram_Airfoils.apply_min_re,
                            toolTip="Apply a minimum Re number for polars in the diagrams")
            FieldF      (l,r,c+4, width=60, step=10, lim=(1, 1000), unit="k", dec=0,
                            obj=self, prop=Diagram_Airfoils.min_re_asK,
                            hide=lambda: not self.apply_min_re,
                            toolTip="Minimum Reynolds number to display, in thousands.")
            r += 1
            CheckBox    (l,r,c, text="Forced transition versions (VLM)", colSpan=5,
                            obj=self, prop=Diagram_Airfoils.show_VLM_polars,
                            toolTip="Show VLM polars with a forced transition close to leading edge,\n" + \
                                "instead of the defined polars without forced transition.\n" + \
                                "These VLM polars are used to determine alpha0 and cl_max\n"+ \
                                "for the VLM analysis.\n"+ \
                                "VLM polars are only generated for XFoil-based polars.\n"+ \
                                "Activate 'Show blended airfoils' to see all airfoils used in VLM.")

            # polar diagrams variables setting 

            r += 1
            if not (Worker.ready or Neuralfoil_Evaluator.ready):
                SpaceR (l,r, height=10) 
                r += 1
                Label (l,r,c, colSpan=4, get="No polars available", style=style.ERROR, fontSize=size.HEADER_SMALL) 
                r += 1
                SpaceR (l,r, height=10, stretch=0) 
                r += 1
                Label (l,r,c, colSpan=4, get=f"{Worker.NAME} not ready", style=style.ERROR) 
                r += 1
                Label (l,r,c, colSpan=4, get=f"{Worker.ready_msg}", style=style.COMMENT, height=(None,50), 
                       wordWrap=True) 
                r += 1
                Label (l,r,c, colSpan=4, get=f"{Neuralfoil_Evaluator.NAME} not ready", style=style.ERROR) 
                r += 1
                Label (l,r,c, colSpan=4, get=f"{Neuralfoil_Evaluator.ready_msg}", style=style.COMMENT, 
                       height=(None,50), wordWrap=True) 

            self._panel_polar = Edit_Panel (title=" Polars", layout=l, auto_height=True,
                                            switchable  = True, 
                                            switched_on = lambda: self.show_polars, 
                                            main_margins  = (10, 5,10, 5),
                                            on_switched = lambda aBool: self.set_show_polars(aBool))

        return self._panel_polar 


    @property 
    def panel_export (self) -> Edit_Panel | None:
        """ additional section panel with export buttons"""

        if self._panel_export is None:

            l = QGridLayout()
            r,c = 0, 0
            Button      (l,r,c, text="Airfoils...", width=100, set=self.export_airfoils,
                         toolTip="Open the dialog to export the wing's airfoils.")
            l.setColumnStretch (2,2)

            self._panel_export = Edit_Panel (title="Export", layout=l,
                                             auto_height=True, main_margins = (10, 5,10, 10),
                                             switchable=False, switched_on=True)
        return self._panel_export 



    def export_airfoils (self):
        """open export airfoils of wing dialog """

        dialog = Dialog_Export_Airfoils (self.panel_export, self.wing, parentPos=(1.3,0.0), dialogPos=(0,1.2))  
        dialog.exec()    



class Diagram_Aero_Analysis (Diagram_Abstract):
    """    
    Diagram show/plot VLM aero results 
    """

    name   = "Aero Analysis"                                # will be shown in Tabs 

    def __init__(self, *args, **kwargs):

        self._panel_aero         = None                     # master panel aero analysis 
        self._panel_polar        = None                     # panel with polar settings
        self._panel_export       = None                     # export current VLM operating point

        super().__init__(*args, **kwargs)

        # Diagram refresh is handled in Diagram_Items - but view panel is owned by this class
        self.app_model.sig_vlm_changed.connect      (self._on_vlm_changed)
        self.app_model.sig_new_polars.connect       (self._on_vlm_changed)      # airfoil polars ready - enables export buttons
        self.app_model.sig_ref_wing_changed.connect (self._on_vlm_changed)
        self.app_model.sig_new_wing.connect         (self._on_new_wing)


    def _on_new_wing (self):
        """Hide polar delta items when a new wing is loaded."""
        self.set_show_polars_delta (False)


    def _on_vlm_changed (self):
        """Handle changes in the VLM model."""

        if self.isVisible():
            self._viewPanel.refresh()


    @override
    def _settings (self) -> dict:
        """Return visibility settings shared by all polar items."""
        d = super()._settings ()
        toDict (d, "show_polars", self.show_polars)
        return d


    @override
    def _set_settings (self, d: dict):
        """Restore the shared polar visibility before child item settings."""
        show_polars = fromDict (d, "show_polars", None)
        if show_polars is not None:
            self.set_show_polars (show_polars, silent=True)
        super()._set_settings (d)


    @override
    def showEvent (self, ev):
        """ QShowEvent - self becomes visible  - Tab switch or first time"""

        # force vlm_polar to enable widgets 

        if not self.wing.vlm_data_available:
            self.app_model.cur_vlm_polar

        super().showEvent (ev) 


    def create_diagram_items (self):
        """ create all plot Items and add them to the layout """

        item = Item_VLM_Chord (self, self.app_model, show=True)
        self._add_item (item, 0, 0, colspan=2, rowStretch=3)

        item = Item_VLM_OpPoint (self, self.app_model, show=True)
        self._add_item (item, 2, 0, colspan=2, rowStretch=3)
        item.set_desired_xLink_name (Item_VLM_Chord.name)
        item.set_xLinked (True)

        default_settings = [{"xyVars" : (VLM_Var.WING_CD,VLM_Var.WING_CL)}, 
                            {"xyVars" : (VLM_Var.WING_CL,VLM_Var.WING_GLIDE)}]

        for i in [0,1]:
            # create Polar items with init values vor axes variables 
            item = Item_VLM_Polar (self, self.app_model, show=False)
            item.name = f"{Item_VLM_Polar.name}_{i+1}"                  # set unique name as there a multiple items
            item._set_settings (default_settings[i])                    # set default settings first
            self._add_item (item, 3, i, rowStretch=4)

            # create slave Item_VLM_Polar_Delta to reference polar
            item_delta = Item_VLM_Polar_Delta (self, self.app_model, parent_item=item, show=False)
            item_delta.name = f"{Item_VLM_Polar_Delta.name}_{i+1}"
            self._add_item (item_delta, 4, i, rowStretch=2)
            item.sig_xyVars_changed.connect (item_delta.refresh)


    # --- view section panels ---------------------------------------------------

    @override
    def create_view_panel (self):
        """ 
        creates a view panel to the left of at least one diagram item 
        has a section_panel
        """
        # override to extra position vlm panel 

        layout = QVBoxLayout()
        layout.setContentsMargins (QMargins(0, 0, 0, 0)) 

        # diagrams 
        add_section_caption (layout, "Common")
        layout.addWidget (self.panel_aero, stretch=0)               # master aero 

        # diagrams 
        add_section_caption (layout, "Diagrams")
    
        item = self._get_items (Item_VLM_Chord)[0]
        layout.addWidget (item.section_panel, stretch=0)            # chord distribution
        # layout.addSpacing (20)

        item = self._get_items (Item_VLM_OpPoint)[0]
        layout.addWidget (item.section_panel, stretch=0)           # vlm op point panel

        layout.addWidget (self.panel_polar, stretch=0)              # vlm polar panel
    
        layout.addStretch (2)
        layout.addWidget (self.panel_export, stretch=0)

        self._viewPanel = Container_Panel(layout=layout)


    @property
    def panel_export (self) -> Edit_Panel:
        """Panel for exporting the current VLM operating point and polar."""

        if self._panel_export is None:
            l = QGridLayout()
            Button (l, 0, 0, text="OpPoint...", width=100,
                    set=self.export_opPoint,
                    disable=lambda: not self.app_model.cur_vlm_opPoint,
                    toolTip="Export the current VLM operating point as a CSV file.")
            Button (l, 1, 0, text="Polar...", width=100,
                    set=self.export_polar,
                    disable=lambda: not (self.app_model.cur_vlm_polar_available and
                                          self.app_model.cur_vlm_polar_available.is_ready),
                    toolTip="Export the current VLM polar as a CSV file.")
            l.setColumnStretch (2, 2)
            self._panel_export = Edit_Panel (title="Export", layout=l, auto_height=True,
                                             main_margins=(10, 5, 10, 10),
                                             switchable=False, switched_on=True)
        return self._panel_export


    def export_opPoint (self):
        """Save the currently selected VLM operating point as CSV."""

        opPoint = self.app_model.cur_vlm_opPoint
        if opPoint is None:
            return

        polar = opPoint.polar

        filename = f"{self.wing.parm_path.stem}_{polar.name}_alpha{opPoint.alpha:.1f}.csv"
        directory = os.path.join (self.wing.workingDir, filename)
        pathFileName, _ = QFileDialog.getSaveFileName (
            self.panel_export, caption="Export VLM Op Point", directory=directory,
            filter="CSV files (*.csv)")
        if pathFileName:
            self._save_csv ("Export VLM Op Point", pathFileName,
                            lambda: opPoint.export_to_csv (pathFileName, app_name=self.app_model.app_name,
                                                           app_version=self.app_model.version))


    def export_polar (self):
        """Save the current VLM polar as CSV."""

        polar = self.app_model.cur_vlm_polar_available
        if polar is None or not polar.is_ready:
            return

        filename = f"{self.wing.parm_path.stem}_{polar.name}.csv"
        directory = os.path.join (self.wing.workingDir, filename)
        pathFileName, _ = QFileDialog.getSaveFileName (
            self.panel_export, caption="Export VLM Polar", directory=directory,
            filter="CSV files (*.csv)")
        if pathFileName:
            self._save_csv ("Export VLM Polar", pathFileName,
                            lambda: polar.export_to_csv (pathFileName, app_name=self.app_model.app_name,
                                                         app_version=self.app_model.version))


    def _add_polar_def (self):
        """ add a new polar definition"""

        # increase re number for the new polar definition
        polar_defs = self.app_model.polar_definitions
        if polar_defs:
            new_polar_def  = deepcopy (polar_defs[-1])
            new_polar_def.set_is_mandatory (False)                  # parent could have been mandatory
            new_polar_def.set_re (new_polar_def.re + 100000)
            new_polar_def.set_active(True)
        else: 
            new_polar_def = Polar_Definition()                      # create default polar definition

        self.wing.polar_definitions.append (new_polar_def)

        # open edit dialog for new def 
        self._edit_polar_def (polar_def=new_polar_def, is_new=True)     # silent to avoid double notify


    def _delete_polar_def (self):
        """ delete current polar definition"""

        if len (self.wing.polar_definitions) <= 1:
            return                                  # cannot delete last polar definition

        polar_def = self.app_model.cur_polar_def
        self.wing.polar_definitions.remove (polar_def)

        # set new current - will signal change 
        new_cur = self.wing.polar_definitions[-1]
        self.app_model.set_cur_polar_def (new_cur)                


    def _edit_polar_def (self, polar_def: Polar_Definition = None, is_new=False):
        """ edit polar definition - currently only re number"""

        if polar_def is None:   
            polar_def = self.app_model.cur_polar_def
        chord = self.wing.planform.chord_root

        diag = Polar_Definition_Dialog (self.panel_aero, polar_def, 
                                        is_new=is_new, 
                                        fixed_chord=chord, 
                                        allow_transition=False,
                                        parentPos=(0.95, 0.5), dialogPos=(0,0.5))

        diag.sig_changed.connect (self._on_polar_def_changed)      
        diag.sig_final_changed.connect (self._on_polar_def_changed)
        diag.show()


    def _on_polar_def_changed (self, polar_def : Polar_Definition):
        """ handle changed polar def - inform parent"""

        self.app_model.notify_polar_definitions_changed ()

        # polar_def could have been added -ensure it is set as current
        self.app_model.set_cur_polar_def (polar_def)                


    def _on_flight_point_changed (self):
        """ handle changed flight point - inform parent"""
        artist : VLM_Polar_Artist
        for artist in self._get_artist (VLM_Polar_Artist):
            artist.refresh ()
        for artist in self._get_artist (VLM_Polar_Delta_Artist):
            artist.refresh()
        self.panel_polar.refresh()           # refresh wing load, mass 


    def _format_polar_def (self, polar_def : Polar_Definition) -> str:
        """ format a polar definition for combobox like '400k N7 | 14,6m/s'"""
        return polar_def.name_with_base (self.wing.planform.chord_root)


    @property
    def polar_def_list (self) -> list[str]:
        """ polar definitions as list of formatted strings for combobox"""
        polar_defs = self.app_model.polar_definitions
        return [self._format_polar_def (polar_def) for polar_def in polar_defs]


    @property
    def polar_def_name (self) -> str:
        """ display name of the current polar definition """
        polar_def = self.app_model.cur_polar_def
        return self._format_polar_def (polar_def) if polar_def is not None else None
    
        
    def set_polar_def_name (self, new_polar_def_name): 
        """ set polar definition of wingSection at root by name"""
        polar_defs = self.app_model.polar_definitions
        for polar_def in polar_defs:
            polar_def_name = self._format_polar_def (polar_def)
            if polar_def_name == new_polar_def_name: 
                self.app_model.set_cur_polar_def (polar_def)


    @property
    def show_chord (self) -> bool:
        """ show panel with chord """
        return self._show_item (Item_Chord)
    
    def set_show_chord (self, aBool : bool):
        self._set_show_item (Item_Chord, aBool, silent=False)


    @property
    def show_polars (self) -> bool:
        """ show polar diagrams """
        return self._show_item (Item_VLM_Polar)

    def set_show_polars (self, aBool : bool, silent=False):
        self._set_show_item (Item_VLM_Polar, aBool, silent=silent)
        if not aBool:
            self._set_show_item (Item_VLM_Polar_Delta, False, silent=silent)


    @property
    def show_polars_delta (self) -> bool:
        """ show polar delta diagrams """
        return self._show_item (Item_VLM_Polar_Delta) and self.show_polars

    def set_show_polars_delta (self, aBool : bool, silent=False):
        aBool = aBool and self.show_polars
        self._set_show_item (Item_VLM_Polar_Delta, aBool, silent=silent)


    @property
    def show_level_flight (self) -> bool:
        """Show the T1 level-flight or T2 flight-speed point."""
        artist : VLM_Polar_Artist = self._get_artist (VLM_Polar_Artist)[0] 
        return artist.show_level_flight if artist else False

    def set_show_level_flight (self, aBool : bool):
        artist : VLM_Polar_Artist
        for artist in self._get_artist (VLM_Polar_Artist):
            artist.set_show_level_flight (aBool)
        for artist in self._get_artist (VLM_Polar_Delta_Artist):
            artist.set_show_level_flight (aBool)
        self.panel_polar.refresh()        # ensure mass field is shown/hidden

    @property
    def show_kpis (self) -> bool:
        """ show key performance indicators (KPIs) in polar """
        artist : VLM_Polar_Artist = self._get_artist (VLM_Polar_Artist)[0] 
        return artist.show_kpis if artist else False

    def set_show_kpis (self, aBool : bool):
        artist : VLM_Polar_Artist
        for artist in self._get_artist (VLM_Polar_Artist):
            artist.set_show_kpis (aBool)
        self.panel_polar.refresh()        # ensure KPIs are shown/hidden


    @property
    def panel_aero (self) -> Edit_Panel | None:
        """ master panel to show/hide aero analysis and polar diagrams"""

        if self._panel_aero is None:

            l = QGridLayout()
            r,c = 0, 0

            # Polar definition for root airfoil
            
            Label    (l,r,c, colSpan=4, get=f"Polar of root section")
            r += 1
            ComboBox (l,r,c, width=None, 
                        get=lambda: self.polar_def_name, set=self.set_polar_def_name,
                        options=lambda: self.polar_def_list,
                        toolTip=lambda: f"Select the root-section polar for VLM analysis.\n"
                                        f"Current: {self.polar_def_name or 'none'}")
            ToolButton (l,r,c+1, icon=Icon.EDIT,   set=self._edit_polar_def, 
                        disable=lambda: not self.app_model.cur_polar_def,           
                        toolTip="Change the settings of this polar definition")                              
            ToolButton (l,r,c+2, icon=Icon.DELETE, set=self._delete_polar_def,
                        disable=lambda: not self.wing.vlm_data_available or  
                                        len(self.polar_def_list) <= 1,          # wait until VLM ended
                        toolTip="Delete this polar definition")                              
            r += 1
            ToolButton (l,r+1,c, icon=Icon.ADD, set=self._add_polar_def,
                        disable=lambda: len (self.polar_def_list) >= Polar_Definition.MAX_POLAR_DEFS,
                        toolTip="Add a polar definition <br><br>" +
                        "The root polar and the wing-section Reynolds number are used to match " +
                        "the VLM polar of the airfoil at the wing section.")                              

            # Reference wing 

            r += 1
            SpaceR (l,r, height=10)
            r += 1
            p = Panel_Reference_Wing (self, self.app_model, show_no_flap=True)
            l.addWidget(p, r, c, 1, 4)

            l.setColumnStretch(0, 1)

            self._panel_aero = Edit_Panel (title="Analysis Setup", layout=l, auto_height=True,
                                           main_margins  = (10, 5, 5, 5),
                                           switchable=False)
        return self._panel_aero 


    @property
    def panel_polar (self) -> Edit_Panel:
        """ return polar extra panel to admin polar definitions and define polar diagrams"""

        if self._panel_polar is None:
        
            l = QGridLayout()
            r,c = 0, 0
            CheckBox (l,r,c, colSpan=4, text="Key performance indicators",
                      get=lambda: self.show_kpis, set=self.set_show_kpis,
                      toolTip="Show key performance indicators on the wing polar diagrams.")
            r += 1
            CheckBox (l,r,c, colSpan=4, text="Level flight point for ...",
                      get=lambda: self.show_level_flight, set=self.set_show_level_flight,
                      hide=lambda: bool (self.app_model.cur_vlm_polar_available and
                                         self.app_model.cur_vlm_polar_available.is_T2),
                      toolTip="Show the T1 level-flight point for the specified mass or wing loading.")
            r += 1
            mass = FieldF   (l,r,c+1, lab="Mass", width=90, step=0.1, lim=(0.1, 100), dec=2, unit="kg",
                        obj=lambda: self.wing, prop=Wing.mass,
                        hide=lambda: not self.show_level_flight or
                                     bool (self.app_model.cur_vlm_polar_available and
                                           self.app_model.cur_vlm_polar_available.is_T2),
                        toolTip="Set the aircraft mass used for the level-flight point.")
            mass.sig_changed.connect (self._on_flight_point_changed)        # refresh diagram
            r += 1
            load = FieldF   (l,r,c+1, lab="Wing Load", width=90, step=1, lim=(1, 500), dec=1, unit="g/dm²",
                        obj=lambda: self.wing, prop=Wing.wing_loading,
                        hide=lambda: not self.show_level_flight or
                                     bool (self.app_model.cur_vlm_polar_available and
                                           self.app_model.cur_vlm_polar_available.is_T2),
                        toolTip="Set the wing loading used for the level-flight point.")
            load.sig_changed.connect (self._on_flight_point_changed)        # refresh diagram
            r += 1
            CheckBox (l,r,c, colSpan=4, text="Flight speed point for ...",
                      get=lambda: self.show_level_flight, set=self.set_show_level_flight,
                      hide=lambda: not (self.app_model.cur_vlm_polar_available and
                                        self.app_model.cur_vlm_polar_available.is_T2),
                      toolTip="Show the T2 operating point at the specified flight speed.")
            r += 1
            speed = FieldF (l,r,c+1, lab="Speed", width=90, step=0.5, lim=(0.1, 200),
                            dec=1, unit="m/s",
                            obj=lambda: self.wing, prop=Wing.flight_speed,
                            hide=lambda: not self.show_level_flight or
                                         not (self.app_model.cur_vlm_polar_available and
                                              self.app_model.cur_vlm_polar_available.is_T2),
                            toolTip="Flight speed for the marked T2 operating point.")
            speed.sig_changed.connect (self._on_flight_point_changed)

            r += 1
            CheckBox (l,r,c, colSpan=4, text="Delta to reference planform", fontSize=size.HEADER_SMALL,
                      get=lambda: self.show_polars_delta, set=self.set_show_polars_delta,
                      hide=lambda: self.app_model.ref_wing is None,
                      toolTip="Show differences between the wing and reference planform polars.")

            l.setColumnMinimumWidth (0,10)
            l.setColumnMinimumWidth (1,70)
            l.setColumnStretch (3,2)
            self._panel_polar = Edit_Panel (title="Wing Polars", layout=l, auto_height=True,
                                            switchable  = True, 
                                            switched_on = lambda: self.show_polars, 
                                            on_switched = lambda aBool: self.set_show_polars(aBool))
        return self._panel_polar 



class Diagram_Paneling (Diagram_Abstract):
    """    
    Diagram show/plot paneling of planform
    """

    name   = "Paneling"                                # will be shown in Tabs 

    def __init__(self, *args, **kwargs):

        self._panel_export       = None                     # export to xflr5 ...
        self._panel_common       = None                     # common options of the diagrams

        super().__init__(*args, **kwargs)

        # common panel shows the current opPoint for Cp
        self.app_model.sig_vlm_changed.connect      (self._on_vlm_changed)
        self.app_model.sig_new_polars.connect       (self._on_vlm_changed)


    def _on_vlm_changed (self):
        """Refresh view panel when VLM results changed."""
        if self.isVisible():
            self._viewPanel.refresh()


    @property
    def item_panels (self) -> Item_VLM_Panels:
        """ the 2D paneling item"""
        return self._get_first_item (Item_VLM_Panels)


    def set_show_wingSections (self, aBool : bool):
        """ show wing sections in 2D and 3D item"""
        self.item_panels.set_show_wingSections (aBool)
        self._show_artist (WingSections_Artist_3d, aBool)


    def set_show_cp_in_panels (self, aBool : bool):
        """ show Cp colored panels in 2D and 3D item"""
        self.item_panels.set_show_cp_in_panels (aBool)
        for artist in self._get_artist (VLM_Panels_Artist_3d):
            artist.set_show_cp_in_panels (aBool)


    def create_diagram_items (self):
        """ create all plot Items and add them to the layout """

        i = Item_VLM_Panels     (self, self.app_model, show=True)
        self._add_item (i, 1, 0, columnStretch=3)                  # 60:40 to the 3D item

        try:
            i = Item_VLM_panels_3d (self, self.app_model, show=True)
            self._add_item (i, 1, 1, columnStretch=2)
        except RuntimeError as error:
            logger.warning (f"3D panel view unavailable: {error}")

        # show wingSections where possible (Item_Chord) 
        for artist in self._get_artist (WingSections_Artist): 
            artist.set_show (True, refresh=False) 


    # --- view section panels ---------------------------------------------------

    @override
    def create_view_panel (self):
        """ 
        creates a view panel to the left of at least one diagram item 
        has a section_panel
        """

        l = QVBoxLayout()
        l.setContentsMargins (QMargins(0, 0, 0, 0)) 

        # commmon panel 
        add_section_caption (l, "Common")
        l.addWidget (self.panel_common, stretch=0)

        # diagrams 
        add_section_caption (l, "Diagrams")

        for item in self.diagram_items:
            if item.section_panel is not None: 
                l.addWidget (item.section_panel, stretch=0)

        l.addStretch   (3)
        l.addWidget    (self.panel_export, stretch=0)              # export at bottom

        self._viewPanel = Container_Panel (layout=l, width=250)


    @property 
    def panel_common (self) -> Edit_Panel:
        """ section panel with common options of the diagrams"""

        if self._panel_common is None:

            l = QGridLayout()
            r,c = 0, 0
            CheckBox (l,r,c, text="Wing Sections", 
                      get=lambda: self.item_panels.show_wingSections, 
                      set=self.set_show_wingSections,
                      toolTip="Show wing section positions in the paneling diagrams.")
            r += 1
            CheckBox (l,r,c, 
                      text=lambda:f"Cp of Panels at alpha {self.app_model.cur_vlm_opPoint.alpha:.1f}°" 
                                  if self.app_model.cur_vlm_opPoint else 'Cp of Panels', 
                      get=lambda: self.item_panels.show_cp_in_panels, 
                      set=self.set_show_cp_in_panels,
                      disable=lambda: not self.app_model.cur_vlm_opPoint or
                                      self.app_model.cur_vlm_opPoint.has_vlm_error,
                      toolTip="Show colored Cp values in panels. Disabled if no valid VLM "
                              "solution is available.")
            r +=1
            SpaceR   (l,r, height=5, stretch=0)
            r +=1
            Button   (l,r,c, text="Define Paneling", width=100, colSpan=3,
                      set=self.edit_paneling, toolTip="Define / Edit paneling options")
            l.setColumnStretch (2,5)

            self._panel_common = Edit_Panel (title="Common Options", has_head=False, layout=l, auto_height=True,
                                             main_margins  = (10, 5, 5, 5),
                                             switchable=False, switched_on=True)
        return self._panel_common 


    def edit_paneling (self):
        """ dialog to edit paneling parameters  """

        # show difference between original and paneled planform before dialog
        panels_artist : VLM_Panels_Artist = self.item_panels._get_artist (VLM_Panels_Artist)[0]
        panels_artist.set_show_chord_diff (True)

        dialog = Dialog_Edit_Paneling (self.panel_common, self.wing.planform_mesh,
                                       parentPos=(0.9,0.2), dialogPos=(0.0,0.2))  

        dialog.sig_paneling_changed.connect (self.app_model.notify_paneling_changed)

        # refresh will be done via signal from app

        dialog.show()   

        panels_artist.set_show_chord_diff (False)


    @property 
    def panel_export (self) -> Edit_Panel | None:
        """ additional section panel with export buttons"""

        if self._panel_export is None:

            l = QGridLayout()
            r,c = 0, 0
            Button      (l,r,c, text="Xflr5...", width=100, set=self.export_xflr5,
                         toolTip="Open the dialog to export the paneled wing for XFLR5.")
            r += 1
            Button      (l,r,c, text="flow5...", width=100, set=self.export_flow5,
                         toolTip="Open the dialog to export a plane with the paneled wing for flow5.")
            r += 1
            Button      (l,r,c, text="FLZ...", width=100, set=self.export_flz,
                         toolTip="Open the dialog to export the paneled wing for FLZ_Vortex.")
            SpaceC (l,c, width=20, stretch=0)
            c += 2
            Button      (l,r,c, text="Launch FLZ", width=80, set=self.launch_flz,hide= not os.name == 'nt',
                         toolTip="Export the wing and open the resulting file in FLZ_Vortex.")  # only Windows
            
            l.setColumnMinimumWidth (1,12)
            l.setColumnStretch (3,2)

            self._panel_export = Edit_Panel (title="Export to", layout=l,
                                             auto_height=True, main_margins = (10, 5,10, 10),
                                             switchable=False, switched_on=True)
        return self._panel_export 


    # --- public slots ---------------------------------------------------


    def _hint_trapezoidal_export (self, title: str):
        """
        Show a message if the current mesh is smooth: exports are always based on
        the trapezoidal mesh, which differs from the mesh shown in the diagram
        """

        if self.wing.planform_mesh.strategy.is_trapezoidal:
            return

        MessageBox.info (self.panel_export, title,
                         f"The current mesh type is '{self.wing.planform_mesh.strategy_name}'.<br><br>"
                         f"Export is always based on a <b>trapezoidal</b> mesh, "
                         f"so the exported panels will differ from the mesh shown.<br><br>"
                         f"To see the exported mesh, change the mesh type from 'smooth' "
                         f"to 'trapezoidal' in the paneling settings.",
                         min_width=350)


    def export_xflr5 (self): 
        """ export wing to xflr5"""

        self._hint_trapezoidal_export ("Export XFLR5")

        dialog = Dialog_Export_Xflr5 (self.panel_export, self.wing, parentPos=(1.3,0.0), dialogPos=(0,1.2))  
        dialog.exec()   


    def export_flow5 (self):
        """Export the wing as a flow5 plane."""
        self._hint_trapezoidal_export ("Export flow5")

        dialog = Dialog_Export_Flow5 (self.panel_export, self.wing, parentPos=(1.3,0.0), dialogPos=(0,1.2))
        dialog.exec()


    def export_flz (self): 
        """ export wing to flz"""

        self._hint_trapezoidal_export ("Export FLZ")

        dialog =  Dialog_Export_FLZ (self.panel_export, self.wing, parentPos=(1.3,0.0), dialogPos=(0,1.2))
        dialog.exec() 
    

    def launch_flz (self): 
        """ export wing to FLZ and launch """

        self._hint_trapezoidal_export ("Export FLZ")

        try:
            self.wing.exporter_flz.do_it ()
        except OSError as error:
            show_export_error (self, "Export FLZ", error)
            return

        pathFileName = os.path.join (self.wing.exporter_flz.export_dir_abs, self.wing.exporter_flz.flz_filename) 
        try: 
            os.startfile(pathFileName, 'open')
        except (OSError, AttributeError):
            message = "Could not launch FLZ_vortex on exported file: <br><br>" + \
                    pathFileName + \
                    "<br><br> Is FLZ_vortex neatly installed and associated with file extension '.flz'?"
            MessageBox.error (self,"Export FLZ", str(message))



# -------- Diagram Items -------------------------------------------------


class Item_Making_Of_Abstract (Item_Abstract):
    """ 
   Abstract Making Of Diagram (Plot) Item 
    """

    name = "Making Of"

    min_width   = 200                                   # min size needed - see below 
    min_height  = 100 

    def __init__(self, *args, **kwargs):
        super().__init__(*args, **kwargs)

        self.setContentsMargins (20,100,20,20)


    @override
    def _on_help_message (self, aArtist :Artist, aMessage: str | None):
        """ slot for help message signal of an artist. show it"""

        # no user help messages 
        pass



class Item_Making_Of_Planform (Item_Making_Of_Abstract):
    """ Making Of Diagram (Plot) Item for Planform  """

    title       = "3. Planform"                 
    subtitle    = "Chord Distribution and Reference are combined to form the shape. The result is scaled by span and chord.<br> " + \
                  "Finally a sweep angle is applied by shearing the planform."                         

    def setup_artists (self):
        self._add_artist (Planform_Artist     (self, lambda: self.planform))
        self._add_artist (Ref_Line_Artist     (self, lambda: self.planform, mode=mode.REF_TO_PLAN))
        self._add_artist (Planform_Box_Artist (self, lambda: self.planform))
        self._add_artist (WingSections_Artist (self, lambda: self.planform, show=False))
        self._add_artist (Flaps_Artist        (self, lambda: self.planform, show=False))

        # connect signals from artists to app model notify
        self._setup_artists_slots()

    @override
    def setup_viewRange (self):
        self.viewBox.setDefaultPadding (0.10)
        self.viewBox.enableAutoRange(enable=True)
        self.viewBox.setAspectLocked()
        self.viewBox.invertY(True)
        self.showGrid(x=False, y=False)

        self.setContentsMargins (0,70,20,20)



class Item_Making_Of_Paneled (Item_Making_Of_Abstract):
    """ Making Of Diagram (Plot) Item for Planform  """

    title       = "4. Wing Analysis"                 
    subtitle    = "The planform is idealized by panels being the starting basis <br>" + \
                  "either for aerodynamic assessment of the lift reserves of the wing<br>" + \
                  "or the export to Xflr5 or FLZ_vortex for further processing."                         

    @override
    def setup_artists (self):
        """ create and setup the artists of self"""
        
        self._add_artist (VLM_Panels_Artist     (self, lambda: self.planform, opPoint_fn=None, show_legend=False))
        self._add_artist (WingSections_Artist   (self, lambda: self.planform, show=False))
        # connect signals from artists to app model notify
        self._setup_artists_slots()


    @override
    def setup_viewRange (self):
        """ define view range of this plotItem"""

        self.viewBox.autoRange (padding=0.05)                   # first ensure best range x,y 
        self.viewBox.setAspectLocked()
        self.viewBox.invertY(True)
        self.viewBox.enableAutoRange()        

        self.showGrid(x=False, y=False)
        self.showAxis('left', show=False)
        self.showAxis('bottom', show=True)

        self.setContentsMargins (20,100,40,20)



class Item_Making_Of_Welcome (Item_Making_Of_Abstract):
    """ Making Of Diagram (Plot) Item with Welcome message  """

    title       = None                                 # title is part of message text 

    show_buttons = False
    show_coords  = False

    def __init__(self, *args, **kwargs):

        super().__init__(*args, **kwargs)

        # set margins (inset) of self 
        self.setContentsMargins ( 0,20,0,0)

        parentPos = (0.0)                               # parent x starts at PlotItem (including axis)       
        itemPos   = (0,0)
        offset    = (50,5)

        p1 = pg.LabelItem(self._welcome_message(), color=QColor(Artist.COLOR_HEADER), size=f"{Artist.SIZE_HEADER}pt")    

        p1.setParentItem(self)                            # add to self (Diagram Item) for absolute position 
        p1.anchor(itemPos=itemPos, parentPos=parentPos, offset=offset)
        self._title_item = p1


    def _welcome_message (self) -> str: 
        # use Notepad++ or https://froala.com/online-html-editor/ to edit 

        version = self.app_model._version

        message = f"""
<span style="font-size: 18pt; color: whitesmoke">Welcome to <strong>Planform<span style="color:deeppink">Creator2</span></strong></span>
    <span style="font-size: 12pt">{version}</span>  <br>
<span style="font-size: 10pt; color: darkgray">
<p>
    Design a wing planform for CAD drafting or as input for Xflr5 or FLZ_vortex<br>
    aerodynamic analysis.
</p>
<p>
    The key concept in PlanformCreator2 is the <span style="color: whitesmoke">Chord Distribution</span>. <br>
    You define it first, and it largely determines the aerodynamic behavior<br>
    of the wing. Even when the planform geometry is later distorted in the app,<br>
    this chord distribution is retained.
</p>
<p>
    This overview shows how the final planform is constructed from <br>
    <span style="color: whitesmoke">Chord Distribution</span> and <span style="color: whitesmoke">Chord Reference</span>.
</p>
<p>
    Try the functionality, or <em>Open</em> an existing
    PlanformCreator2 file.
</p>
<p>
    Use the little <span style="color: orange">mouse helper points</span> in the diagrams to explore the geometry.
</p>
</span>
"""
        return message


    def setup_artists (self):
        pass

    @override
    def setup_viewRange (self):
        self.viewBox.autoRange ()  
        self.viewBox.setXRange( 0, 1, padding=0.08)    
        self.showAxis('left', show=False)
        self.showAxis('bottom', show=False)
        self.showGrid(x=False, y=False)



class Item_Making_Of_Chord (Item_Making_Of_Abstract):
    """ Making Of Diagram (Plot) Item for Chord distribution  """

    title       = "1. Chord Distribution"                       # title of diagram item
    subtitle    = "Defines the chord along the span in a normalized system.<br>" + \
                  "Chord at root equals to 100%"

    def setup_artists (self):
        self._add_artist (Norm_Chord_Artist     (self, lambda: self.planform, mode=mode.NORM_NORM))
        self._add_artist (WingSections_Artist   (self, lambda: self.planform, mode=mode.NORM_NORM, show=False))

        # connect signals from artists to app model notify
        self._setup_artists_slots()


    @override
    def setup_viewRange (self):
        self.viewBox.autoRange ()                            
        self.viewBox.setXRange (-0.1, 1.2, padding=0.0)       
        self.viewBox.setYRange (  0, 1.2,  padding=0.1)       

        x_axis : pg.AxisItem = self.getAxis ("bottom")
        x_axis.setLabel (units="%")
        x_axis.setScale (100)

        y_axis : pg.AxisItem = self.getAxis ("left")
        y_axis.setLabel (units="%")
        y_axis.setScale (100)
        self.showGrid(x=False, y=False)



class Item_Making_Of_Chord_Reference (Item_Making_Of_Abstract):
    """ Making Of Diagram (Plot) Item for Chord distribution  """

    title       = "2. Chord Reference"                 
    subtitle    = "Describes how much of the chord is added to the leading<br>" + \
                  "and to the trailing edge in relation to the reference line."                         

    def setup_artists (self):
        self._add_artist (Norm_Ref_Line_Artist (self, lambda: self.planform))
        self._add_artist (WingSections_Artist   (self, lambda: self.planform, mode=mode.REF_TO_NORM, show=False))
        self._add_artist (Flaps_Artist          (self, lambda: self.planform, mode=mode.REF_TO_NORM, show=False))

        # connect signals from artists to app model notify
        self._setup_artists_slots()

    @override
    def setup_viewRange (self):
        self.viewBox.autoRange ()                            
        self.viewBox.setXRange (-0.1, 1.2, padding=0.0)       
        self.viewBox.setYRange (-0.1, 1.2,  padding=0.0)       

        x_axis : pg.AxisItem = self.getAxis ("bottom")
        x_axis.setLabel (units="%")
        x_axis.setScale (100)

        y_axis : pg.AxisItem = self.getAxis ("left")
        y_axis.setLabel (units="%")
        y_axis.setScale (100)
        self.viewBox.invertY(True)
        self.showGrid(x=False, y=False)



class Item_Making_Of_Wing (Item_Making_Of_Abstract):
    """ Making of Diagram (Plot) Item for a complete Wing
    """

    title       = "Wing"                 
    subtitle    = "The half wing planform is mirrored and a fuselage width added."                         

    @override
    def setup_artists (self):
        self._add_artist (Planform_Artist       (self, lambda: self.planform, mode=mode.WING_RIGHT, as_contour=True))
        self._add_artist (Ref_Line_Artist       (self, lambda: self.planform, mode=mode.WING_RIGHT))
        self._add_artist (Flaps_Artist          (self, lambda: self.planform, mode=mode.WING_RIGHT, show=False))
        self._add_artist (WingSections_Artist   (self, lambda: self.planform, mode=mode.WING_RIGHT, show=False))

        self._add_artist (Planform_Artist       (self, lambda: self.planform, mode=mode.WING_LEFT, as_contour=True))
        self._add_artist (Ref_Line_Artist       (self, lambda: self.planform, mode=mode.WING_LEFT))
        self._add_artist (Flaps_Artist          (self, lambda: self.planform, mode=mode.WING_LEFT, show=False))
        self._add_artist (WingSections_Artist   (self, lambda: self.planform, mode=mode.WING_LEFT, show=False))

        for artist in self._artists: artist.set_show_mouse_helper (False) 

        # connect signals from artists to app model notify
        self._setup_artists_slots()


    @override
    def setup_viewRange (self):
        self.viewBox.setDefaultPadding(0.02)
        self.viewBox.setAspectLocked()
        self.viewBox.invertY(True)
        self.viewBox.enableAutoRange()

        self.showGrid(x=False, y=False)
        self.showAxis('left', show=False)
        self.showAxis('bottom', show=True)

        self.setContentsMargins (50,50,20,20)                   # because no left y-axis




class Panel_Polar_Defs (Edit_Panel):
    """ Panel to add, delete, edit polar definitions """

    name = None                                                 # suppress header

    sig_polar_def_changed = pyqtSignal()                        # polar definition changed 


    def __init__(self, *args,
                 chord_fn = None,                               # optional callable: chord length in mm
                 **kwargs):

        self._chord_fn = chord_fn

        # no margins 
        super().__init__(*args, main_margins=(0,0,0,0), panel_margins=(0,0,0,0), **kwargs)

    # ---------------------------------------------

    @property
    def polar_defs (self) -> list[Polar_Definition]: 
        return self.dataObject

    @property
    def chord (self) -> float|None:
        """ Returns the optional chord length in mm"""
        return self._chord_fn () if callable (self._chord_fn) else None


    def _init_layout (self): 

        l = QGridLayout()
        r,c = 0, 0 

        for idef, polar_def in enumerate (self.polar_defs):

            #https://docs.python.org/3.4/faq/programming.html#why-do-lambdas-defined-in-a-loop-with-different-values-all-return-the-same-result
            w = CheckBox   (l,r,c  , width=20,  get=lambda p=polar_def: p.active, set=polar_def.set_active,
                            disable=lambda: len(self.polar_defs) == 1, 
                            toolTip="Show/Hide this polar in diagram")  
            w.sig_changed.connect (self._on_polar_def_changed)

            Field      (l,r,c+1, width=(80,None), get=lambda p=polar_def: p.name_with_base(self.chord),
                        click_disabled=lambda p=polar_def: self.edit_polar_def(polar_def=p),
                        toolTip=lambda p=polar_def: f"{p.name_with_base(self.chord)}\n"
                                                    "Click to edit this polar definition.")

            # either tool buttons 
            if not polar_def.is_mandatory: 
                ToolButton (l,r,c+2, icon=Icon.EDIT,   set=self.edit_polar_def,   id=idef,
                                toolTip="Change the settings of this polar definition")                              
                ToolButton (l,r,c+3, icon=Icon.DELETE, set=self.delete_polar_def, id=idef,
                                toolTip="Delete this polar definition",  
                                hide=lambda p=polar_def: (len(self.polar_defs) <= 1))           # no delete 
             # .. or info label 
            else:
                Label       (l,r,c+2, get=" Case", colSpan=3, style=style.COMMENT )

            r += 1

        if len (self.polar_defs) < Polar_Definition.MAX_POLAR_DEFS: #  and (not self.mode_optimize):
            ToolButton (l,r,c+1, icon=Icon.ADD,  
                            toolTip="Add a new polar definition",  
                            set=self.add_polar_def)

        l.setColumnStretch (c+1,2)
        l.setColumnMinimumWidth (c+2,20)

        return l 


    def edit_polar_def (self, id : int = None, polar_def : Polar_Definition = None, is_new=False):
        """ edit polar definition with index idef"""


        if isinstance (id, int):
            polar_def = self.polar_defs[id]

        diag = Polar_Definition_Dialog (self, polar_def, is_new=is_new,
                                        parentPos=(1.1, 0.5), dialogPos=(0,0.5), fixed_chord=self.chord)
        diag.show()

        diag.sig_changed.connect (self._on_polar_def_changed)           # live update with NeuralFoil polars
        diag.sig_final_changed.connect (self._on_polar_def_changed)


    def delete_polar_def (self, id : int):
        """ delete polar definition with index idef"""

        # at least one polar def needed
        if len(self.polar_defs) <= 1: return 

        del self.polar_defs[id]

        self._on_polar_def_changed ()


    def add_polar_def (self):
        """ add a new polar definition"""

        # increase re number for the new polar definition
        if self.polar_defs:
            new_polar_def  = deepcopy (self.polar_defs[-1])
            new_polar_def.set_is_mandatory (False)                  # parent could have been mandatory
            new_polar_def.set_re (new_polar_def.re + 100000)
            new_polar_def.set_active(True)
        else: 
            new_polar_def = Polar_Definition()

        self.polar_defs.append (new_polar_def)

        # open edit dialog for new def 

        self.edit_polar_def (polar_def=new_polar_def, is_new=True)


    def _on_polar_def_changed (self):
        """ handle changed polar def - inform parent"""

        # signal parent - which has to refresh self to apply changed items 
        self.sig_polar_def_changed.emit()


    @override
    def refresh(self, reinit_layout=False):
        """ refreshes all Widgets on self """

        super().refresh(reinit_layout=True)                 # always reinit layout to reflect changed polar defs



class Panel_Reference_Wing (Edit_Panel):
    """ helper panel to activate and select a reference wing"""

    def __init__(self, *args, show_no_flap=False):

        self._show_no_flap = show_no_flap                   # show the no flap checkbox
        super().__init__(*args, 
                         has_head=False,
                         auto_height=True,
                         main_margins=(0,0,0,0),
                         panel_margins=(0,0,0,0))

    @property
    def app_model(self) -> App_Model:
        return self.dataObject

    @property
    def show_ref(self) -> bool:
        return bool(self.app_model.ref_wing_filename)

    def set_show_ref (self, aBool: bool):

        # set inital reference wing if needed
        if aBool and not self.app_model.ref_wing_filename:
            self.app_model.set_ref_wing_filename(self.app_model.ref_wings_filename[0] )
        elif not aBool:
            self.app_model.set_ref_wing_filename(None)

        self.refresh()


    def _init_layout (self):
        """ initialize the layout of the panel """

        l = QGridLayout()
        r,c = 0, 0
        CheckBox   (l,r,c, text="Reference Planform", colSpan=4,
                    get=lambda: self.show_ref, set=self.set_show_ref,
                    toolTip="Enable a reference planform for comparison.")

        l.setColumnMinimumWidth (0,15)
        l.setColumnMinimumWidth (1,50)
        l.setColumnStretch (2, 3)

        r += 1
        w = ComboBox   (l,r,c+1, colSpan=2, 
                    options=lambda: self.app_model.ref_wings_filename, 
                    get=lambda: self.app_model.ref_wing_filename, 
                    set=self.app_model.set_ref_wing_filename,
                    hide = lambda: not self.show_ref,
                    toolTip="Select the reference planform.")
        w.sig_changed.connect(lambda: self.refresh())

        ToolButton (l,r,c+3, icon=Icon.ADD, 
                    set=self._add_ref_pc2, toolTip="Add a reference planform from a PC2 file.",
                    disable=lambda: len(self.app_model.ref_wings_filename) >= 10, 
                    hide = lambda: not self.show_ref)
        ToolButton (l,r,c+4, icon=Icon.DELETE, 
                    set=self._remove_planform_ref_pc2, toolTip="Remove the selected PC2 reference planform.",
                    disable=lambda: self.app_model.ref_wing_filename==Reference_Wing_Elliptical.name, 
                    hide = lambda: not self.show_ref)
        r += 1
        Label      (l,r,c+1, get="Match", # width=50,
                    hide = lambda: not self.show_ref)
        ComboBox   (l,r,c+2, options=list(Scale_Mode), 
                    get=lambda: str(self.app_model.ref_wing_scale_mode), 
                    set=self.app_model.set_ref_wing_scale_mode,
                    disable=lambda: self.app_model.ref_wing_filename==Reference_Wing_Elliptical.name,
                    hide = lambda: not self.show_ref,
                    toolTip="Choose how to scale the reference planform to match the current wing.")

        if self._show_no_flap:
            r += 1
            CheckBox   (l,r,c+1, text="Do not set flap in polar", colSpan=4,
                        get=lambda: self.app_model.ref_wing_no_flap, set=self.app_model.set_ref_wing_no_flap,
                        hide = lambda: not self.show_ref or self.app_model.cur_polar_def is None
                                       or not self.app_model.cur_polar_def.is_flap_set,
                        toolTip="Use a polar without flap deflection for the reference wing.")
        r += 1

        return l


    def _remove_planform_ref_pc2 (self):
        """ remove reference pc2 file """

        self.app_model.remove_ref_pc2_file()
        self.refresh ()  


    def _add_ref_pc2 (self):
        """ add reference pc2 file """

        filters  = "PlanformCreator2 files (*.pc2)"
        newPathFilename, _ = QFileDialog.getOpenFileName(self, filter=filters,
                                                         directory=self.app_model.workingDir,
                                                         caption="Open PlanformCreator file")
        if newPathFilename: 
            self.app_model.add_ref_pc2_file (newPathFilename)
            self.refresh ()  
