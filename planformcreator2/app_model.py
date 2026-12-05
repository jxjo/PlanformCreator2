#!/usr/bin/env python
# -*- coding: utf-8 -*-

"""

App model and state management for the PlanformCreator2.

- holding stateful data like wing, planform, etc.
- signals for changes in data to inform the UI
- watchdog thread for monitoring polar generation 
- can be notified of changes in planform geometry and other parameters

The App Model is needed as the 'real' model is QObject agnostic and stateless. 

"""

import os
from pathlib                import Path
from enum                   import Enum, auto
from typing                 import override
from PyQt6.QtCore           import pyqtSignal, QObject, QThread, QTimer

from airfoileditor.resources                import get_assets_dir as ae_assets_dir
from airfoileditor.base.common_utils        import clip
from airfoileditor.base.app_utils           import Settings, Recent_Files
from airfoileditor.model.airfoil_examples   import Example
from airfoileditor.model.xo2_driver         import Worker
from airfoileditor.model.polar_set          import Polar_Task, Polar_Definition, polarType

# --- the real model imports

from .model.wing             import Wing, FILENAME_NEW
from .model.wing_reference   import (Reference_PC2_File, Reference_Wing,
                                     Reference_Wing_Elliptical, Scale_Mode)
from .model.planform         import WingSection
from .model.VLM_wing         import VLM_OpPoint, VLM_Polar


import logging
logger = logging.getLogger(__name__)
# logger.setLevel(logging.DEBUG)


# -----------------------------------------------------------------------------

class Mode_Id(Enum):
    """ Application Mode Identifiers """
    VIEW      = auto()
    MODIFY    = auto()


# -----------------------------------------------------------------------------



class App_Model (QObject):

    """
    The App Mode is a shell around the Model enriched with App specific objects
    having a state of the current Airfoil
    and provides Signals when data is changed

    """

    WORKER_MIN_VERSION         = '1.0.10'

    sig_new_mode                = pyqtSignal()          # new mode selected
    sig_new_wing                = pyqtSignal()          # new wing loaded

    sig_planform_changed        = pyqtSignal()          # planform geometry changed
    sig_wing_meta_changed       = pyqtSignal()          # wing name or description changed
    sig_wingSection_selected    = pyqtSignal()          # current wing section selected
    sig_wingSection_changed     = pyqtSignal()          # current wing section changed
    sig_airfoil_changed         = pyqtSignal()          # airfoil in wing section changed
    sig_polar_set_changed       = pyqtSignal()          # new polar sets attached to airfoil
    sig_new_polars              = pyqtSignal()          # new polars generated
    sig_paneling_changed        = pyqtSignal()          # paneling definition changed

    sig_ref_wing_changed        = pyqtSignal()          # reference wing changed
    sig_vlm_changed             = pyqtSignal()          # current VLM polar/op-point changed


    def __init__(self, workingDir_default: str = None):
        super().__init__()

        self._workingDir_default= workingDir_default if workingDir_default else os.getcwd()

        logger.info (f"Init App_Model - working dir: {self._workingDir_default}")


        self._version           = ""                    # application version
        self._app_name          = ""                    # application name
        self._change_text       = ""                    # change text for this version
        self._is_first_run      = False                 # is first run of this version

        self._wing : Wing                   = None      # actual wing model
        self._recent_files      = Recent_Files()        # history of recently used main wings
        self._cur_wingSection : WingSection = None      # current selected wing section

        self._ref_wing : Wing               = None      # reference wing of the current planform    

        self._cur_vlm_alpha : float         = None      # current VLM opPoint alpha
        self._cur_vlm_polar : VLM_Polar     = None      # for change detection current VLM polar
        self._cur_polar_def : Polar_Definition = None   # current polar definition
        self._vlm_alpha_fixed_to_max : bool = False     # is vlm alpha fixed to max lift alpha

        self._mode_id : Mode_Id = None                  # current app mode
        self._is_lower_minimized= False                 # is lower panel minimized

        # set working dir for Example airfoils created
        Example.workingDir_default = workingDir_default   

        # setup path of worker and its working dir
        Worker    (workingDir=self.workingDir_default).isReady (ae_assets_dir(), min_version=self.WORKER_MIN_VERSION)

        # initialize watchdog thread for polars and xo2 state changes
        self._init_watchdog()


    def __repr__(self):
        """ nice representation of self """
        return f"<App_Model {self.wing}>"


    def _ensure_cur_polar_def (self):
        """
        Initialize or repair the current polar definition explicitly.
        after changing wing or polar data to ensure the current polar def is consistent."""

        # all fine
        if self._cur_polar_def in self.polar_definitions:
            return 

        # current doesn't exist, take first available polar definition
        if self.polar_definitions:
            self._cur_polar_def = self.polar_definitions[0]
        else:
            self._cur_polar_def = None
            logger.warning (f"{self}: no polar definitions available")

        if self.vlm_alpha_fixed_to_max:
            self._cur_vlm_alpha = None



    def _init_watchdog (self):
        """ initialize watchdog thread to check for new polars and xo2 state changes """

        self._watchdog = Watchdog (self) 

        # watch for new polars
        self._watchdog.sig_new_polars.connect       (self.sig_new_polars.emit)

        self._watchdog.start()


    def _finish_watchdog (self):
        """ finish watchdog thread """

        if self._watchdog:
            self._watchdog.requestInterruption()
            self._watchdog.wait (2000)                              # wait max 2s for finish
            self._watchdog = None


    def _get_vlm_alpha_max (self) -> float | None:
        """ get alpha max from VLM polar """

        if self.cur_vlm_polar is None:
            return None                                             # no polar yet - wait   
        else: 
            opPoint = self.cur_vlm_polar.opPoint_at_alpha_max ()
            if opPoint is not None: 
                return opPoint.alpha                                # we got it 
            else: 
                return None                                         # maybe polars were not ready  - so wait 


    # --- properties

    @property
    def version (self) -> str:
        """ application version """
        return self._version


    @property
    def app_name (self) -> str:
        """ application name """
        return self._app_name


    def set_app_info (self, version: str, change_text: str, is_first_run: bool, app_name: str = ""):
        """ set application info """
        self._version        = version
        self._app_name       = app_name
        self._change_text    = change_text
        self._is_first_run   = is_first_run


    @property
    def mode_id (self) -> Mode_Id:
        """ current application mode id """
        return self._mode_id
    

    def set_mode (self, mode_id : Mode_Id):
        """ set new application mode id and case """

        # sanity - ensure mode and case are compatible

        ok = False
        if mode_id == Mode_Id.MODIFY:
            ok = True

        if not ok:
            raise ValueError (f"{self} cannot set mode {mode_id}")
        
        self._mode_id = mode_id
        self.sig_new_mode.emit()


    @property
    def is_ready (self) -> bool:
        """ is app model ready to work"""
        return self.wing  

    @property
    def is_mode_view (self) -> bool:
        """ is current mode view """
        return self._mode_id == Mode_Id.VIEW

    @property
    def is_mode_modify (self) -> bool:
        """ is current mode modify """
        return self._mode_id == Mode_Id.MODIFY

    

    @property
    def wing (self) -> Wing:
        """ current wing """
        return self._wing 

    @property
    def cur_wingSection (self) -> WingSection:
        """ Dispatcher for current WingSection between Edit and Diagram """

        # ensure cur_wingSection still exists 
        if self._cur_wingSection: 
            try:
                self._cur_wingSection.index ()
            except ValueError:
                self._cur_wingSection = None

        # handle first time or not existing 
        if self._cur_wingSection is None: 
            real_sections = self.wing.planform.wingSections.without_for_panels

            if len (real_sections) > 2:
                self._cur_wingSection = real_sections[1]              # set second section as initial
            else:        
                self._cur_wingSection = real_sections[0]              # take root

        return self._cur_wingSection 


    def set_cur_wingSection (self, aSection : WingSection | str | None):
        """ set current wing section either by object or by string"""

        if isinstance (aSection, str):
            sec = next((sec for sec in self.wing.planform.wingSections if sec.name_short == aSection), None)
        else: 
            sec = aSection

        self._cur_wingSection = sec
        logger.debug (f"{sec} as current")

        self.sig_wingSection_selected.emit()


    def delete_wingSection (self, aSection : WingSection):
        """ delete a wing section and set new current wing section """

        new_current = self.wing.planform.wingSections.delete (aSection) 
        if new_current: 
            logger.debug (f"{aSection} deleted, new current is {new_current}")
            self._cur_wingSection = new_current     # silent set 
            self.notify_wingSection_changed ()


    def create_wingSection (self) -> WingSection:
        """ create and insert a new wing section after current wing section """

        new_section = self.wing.planform.wingSections.create_after (self.cur_wingSection) 
        if new_section:
            logger.debug (f"{new_section} created after {self.cur_wingSection}")
            self._cur_wingSection = new_section     # silent set 
            self.notify_wingSection_changed ()


    def create_wingSection_at (self, pos_x : float) -> WingSection:
        """ create and insert a new wing section at given x position """

        new_section = self.wing.planform.wingSections.create_at (pos_x) 
        if new_section:
            logger.debug (f"{new_section} created at x={pos_x}")
            self._cur_wingSection = new_section     # silent set 
            self.notify_wingSection_changed ()


    @property
    def ref_wings_filename (self) -> list[str]:
        """ list of available reference wing names """
        return self.wing.ref_wing_filenames


    @property
    def ref_wing_filename (self) -> str:
        """ name of the reference wing """
        if self._ref_wing:
            return self.ref_wing.filename
        else:
            return None


    def add_ref_pc2_file (self, ref_path: str):
        """ add a reference PC2 file and make this the current reference wing """

        if not Path(ref_path).is_file():
            return
        
        scale_mode = self.ref_wing.scale_mode if self._ref_wing else Scale_Mode.NO_SCALE
        pc2_file = Reference_PC2_File (
            {"path": ref_path, "scale_mode": scale_mode.value}, self.wing.workingDir_path)

        self._ref_wing = Reference_Wing (pc2_file, self.wing)

        self.wing.update_ref_pc2_files(pc2_file)
        self.notify_ref_wing_changed()


    def remove_ref_pc2_file (self):
        """ remove the current ref file and make the next ref wing the current one """

        if not self._ref_wing or self.ref_wing_filename == Reference_Wing_Elliptical.name:
            return

        # index of current reference wing 
        cur_index = self.ref_wings_filename.index(self.ref_wing_filename)

        self.wing.update_ref_pc2_files(self.ref_wing.reference_pc2_file, remove=True)

        # set the next reference wing as the current one
        next_index = cur_index if cur_index < len(self.ref_wings_filename) else len(self.ref_wings_filename) - 1
        if next_index >= 0:
            self.set_ref_wing_filename(self.ref_wings_filename[next_index])
            self.notify_ref_wing_changed()


    def set_ref_wing_filename (self, name: str):
        """ set new reference wing by (file)name"""
        if name not in self.ref_wings_filename:
            self._ref_wing = None
        elif name == Reference_Wing_Elliptical.name:
            self._ref_wing = Reference_Wing_Elliptical (self.wing)
        else :
            pc2_file = self.wing.get_ref_pc2_file(name)
            if pc2_file and pc2_file.path_abs.is_file():
                self._ref_wing = Reference_Wing (pc2_file, self.wing)
            else:
                self._ref_wing = None

        self.notify_ref_wing_changed()


    def set_ref_wing_scale_mode (self, scale_mode: Scale_Mode | str):
        if self._ref_wing:
            self.ref_wing.set_scale_mode(scale_mode)
            self.notify_ref_wing_changed()


    @property
    def ref_wing (self) -> Reference_Wing:
        """ reference wing of the current planform """
        return self._ref_wing


    @property
    def ref_wing_scale_mode (self) -> Scale_Mode:
        """ scale mode of the reference wing """
        return self.ref_wing.scale_mode if self._ref_wing else None

    @property
    def ref_wing_no_flap (self) -> bool:
        """ indicates whether the reference wing has no flap set for its polars """
        return self.ref_wing.no_flap if self._ref_wing else False

    def set_ref_wing_no_flap (self, no_flap: bool):
        if self._ref_wing:
            self.ref_wing.set_no_flap(no_flap)

            self.sig_new_polars.emit()


    # --- VLM -----

    @property
    def cur_polar_def (self) -> Polar_Definition:
        """ selected polar definition of wingSection at root"""

        # ensure that the current polar definition is valid
        self._ensure_cur_polar_def()

        return self._cur_polar_def


    def set_cur_polar_def (self, polar_def : Polar_Definition):
        """ set selected polar definition of wingSection at root"""

        if polar_def in self.polar_definitions:
            if polar_def != self._cur_polar_def:
                self._cur_polar_def = polar_def
                logger.debug (f"{self} set cur_polar_def to {polar_def}")

                if self.vlm_alpha_fixed_to_max:
                    self._cur_vlm_alpha = None

                self.sig_vlm_changed.emit()                    
        else:
            logger.error (f"{self}: tried to set cur_polar_def to {polar_def}, but it's not in the available polar definitions")
 

    @property
    def polar_definitions (self) -> list[Polar_Definition]:
        """ available polar definitions of wingSection at root"""

        return self.wing.polar_definitions 

    @property
    def cur_vlm_polar (self) -> VLM_Polar:
        """ current VLM polar based on the selected root polar definition """

        if self.wing.vlm_wing and self.cur_polar_def:
            return self.wing.vlm_wing.polar_at (self.cur_polar_def)
        else:
            return None


    @property
    def cur_vlm_polar_available (self) -> VLM_Polar | None:
        """Current VLM polar if available, without creating or loading it."""
        if not self.wing.vlm_data_available or not self.cur_polar_def:
            return None
        return self.wing.vlm_wing.existing_polar_at (self.cur_polar_def)


    @property
    def cur_vlm_alpha (self) -> float:
        """ alpha for current vlm opPoint"""
        # if fixed to max, try to get it 
        if self.vlm_alpha_fixed_to_max and self._cur_vlm_alpha is None:
            self._cur_vlm_alpha = self._get_vlm_alpha_max ()

        return self._cur_vlm_alpha if self._cur_vlm_alpha is not None else 0.0
    
    def set_cur_vlm_alpha (self, aVal : float):
        aVal = clip (aVal, -20, 20)
        if self._cur_vlm_alpha != aVal:
            self._cur_vlm_alpha = aVal
            self.sig_vlm_changed.emit()

    @property
    def vlm_alpha_fixed_to_max (self) -> bool:
        """ is vlm alpha fixed to max lift alpha """
        return self._vlm_alpha_fixed_to_max
    
    def set_vlm_alpha_fixed_to_max (self, aBool : bool):
        if self._vlm_alpha_fixed_to_max != aBool:
            self._vlm_alpha_fixed_to_max = aBool
            
            if aBool:                                               # try to set to max now  
                self._cur_vlm_alpha = self._get_vlm_alpha_max ()
            
            self.sig_vlm_changed.emit()

    @property
    def cur_vlm_opPoint (self) -> VLM_OpPoint | None:
        """ current VLM operating point based on alpha """

        # Do not create a VLM polar/wing while consumers only inspect availability.
        polar = self.cur_vlm_polar_available
        if polar is None or not self.wing.planform.wingSections.strak_done:
            return None

        return polar.opPoint_at (self.cur_vlm_alpha)


    @property
    def ref_vlm_polar (self) -> VLM_Polar:
        """ reference VLM polar based on the selected root polar definition """

        if self.ref_wing and self.cur_vlm_polar: 
            return self.ref_wing.vlm_polar_at (self.cur_polar_def)
        else:
            return None

    @property
    def ref_vlm_opPoint (self) -> VLM_OpPoint:
        """ reference VLM operating point based on the selected root polar definition """

        if self.ref_vlm_polar and self.ref_wing.planform.wingSections.strak_done:
            return self.ref_vlm_polar.opPoint_at (self.cur_vlm_alpha)
        else:
            return None
        
    # --- model methods -----


    @property
    def recent_files (self) -> Recent_Files:
        """History of main wings; record user actions via remember_wing."""
        return self._recent_files


    def remember_wing (self, wing: Wing | None):
        """Remember a saved main wing, excluding new and reference wings."""

        if wing is not None and not wing.is_new_wing and not wing.is_reference_wing:
            self._recent_files.add (wing.parm_path_abs)


    def forget_wing_file (self, pathFilename: str | Path):
        """Remove a deleted or renamed wing file from the history."""

        self._recent_files.remove (pathFilename)


    def open_wing (self, pathFilename: str | Path | None):
        """Load and remember a main wing opened by the user, including startup."""

        self.load_wing (pathFilename)
        self.remember_wing (self.wing)


    def load_wing (self, pathFilename, as_new = False): 
        """ creates / loads new wing as current"""

        self._wing = Wing (pathFilename, defaultDir=self.workingDir_default)

        if as_new:
            logger.info (f"{self} Loading new wing from {pathFilename}")

            # set working dir of new wing to default working dir
            new_pathFilename_abs = os.path.join(self.workingDir_default, FILENAME_NEW)
            self.wing.save (new_pathFilename_abs)
        
        self._ref_wing        = None
        self._cur_wingSection = None
        self._cur_vlm_alpha   = None
        self._cur_polar_def   = None

        # read and apply saved settings
        self._load_settings()

        self._ensure_cur_polar_def()

        self.sig_new_wing.emit()


    def cleanup_wing (self, all=False):
        """ close current wing - remove temp files"""

        # remove airfoil strak dir etc...
        if all:
            self.wing.remove_tmp ()
        else: 
            self.wing.remove_tmp (only_if_empty=True)

        # remove airfoils dir if new file or empty
        self.wing.remove_airfoils_dir_not_needed ()

        # remove lost worker input files 
        if Worker.ready:
            Worker().clean_workingDir (self.wing.workingDir)



    def notify_polar_definitions_changed (self):
        """ notify self that polar definitions have changed """

        polar_defs = self.wing.polar_definitions

        # sort polar definitions ascending re number 
        polar_defs.sort (key=lambda aDef : aDef.re)

        # ensure if only 1 polar def, this has to be active 
        if len(polar_defs) == 1 and not polar_defs[0].active:
            polar_defs[0].set_active(True)

        # polar definitions could have changed - sync each airfoil's Polar_Set in place
        # (keeps unrelated helper polars, e.g. a T2 Re-grid, intact - see refresh_polar_sets)
        self.wing.planform.wingSections.refresh_polar_sets (reset=False)

        self._ensure_cur_polar_def()

        self.sig_polar_set_changed.emit()

        QTimer.singleShot(0, self.sig_vlm_changed.emit)             # notify after current events processed


    def notify_planform_changed (self):
        """ notify self that planform changed """

        self.wing.planform.wingSections.reset_strak ()

        # if there is a reference wing, we have to reset its vlm_wing to be recalculated
        self.notify_ref_wing_changed(silent=True)

        self.sig_planform_changed.emit()

        # also paneling has to be updated
        self.notify_paneling_changed ()


    def notify_wing_meta_changed (self):
        """Notify consumers that non-geometric wing metadata changed."""
        self.sig_wing_meta_changed.emit ()


    def notify_wingSection_changed (self):
        """ notify self that wing section changed """

        if self.wing.planform.chord_defined_by_sections:
            # if wingSections define planform - do master notify
            self.notify_planform_changed ()
            
        else:
            self.wing.planform.wingSections.reset_strak ()
            # inform diagram
            self.sig_wingSection_changed.emit()
            # just handle new paneling
            self.notify_paneling_changed ()

        # an elliptical ref wing has wing sections of parent
        if self._ref_wing: 
            self.ref_wing.refresh_wingSections()               
            self.sig_planform_changed.emit()            # refresh diagram


    def notify_airfoil_changed (self):
        """ notify self that airfoil in wing sectionchanged """

        self.wing.handle_airfoil_change ()

        self.sig_airfoil_changed.emit()
        self.sig_vlm_changed.emit()         # inform VLM diagram of new polar


    def notify_paneling_changed (self):
        """ notify self that paneling changed """
        self.wing.vlm_wing_reset ()
        self.sig_paneling_changed.emit()

        # init VLM recalculation
        if self.vlm_alpha_fixed_to_max:
            self._cur_vlm_alpha = None 

        QTimer.singleShot(0, self.sig_vlm_changed.emit)       # notify after current events processed


    def notify_fileName_changed (self):
        """ notify self that file name has changed """
        self.sig_new_wing.emit()                                # refresh title etc.


    def notify_ref_wing_changed (self, silent=False):
        """ notify self that reference wing changed """

        if self._ref_wing:
            self._ref_wing.vlm_wing_reset()

        if not silent:
            self.sig_ref_wing_changed.emit()                        # notify reference wing changed


    @property
    def workingDir_default (self) -> str: 
        """ default working directory """
        return self._workingDir_default
    
    @property
    def workingDir (self) -> str: 
        """ directory we are currently in (equals dir of wing if loaded) """
        if self.wing and self.wing.workingDir:                                        
            return self.wing.workingDir
        else:
            return self.workingDir_default

   
    def _load_settings (self):
        """ 
        Load and apply settings for app model ...
        """

        s = Settings()

        cur_polar_name = s.get('current_polar', None)
        if cur_polar_name:
            for polar_def in self.wing.polar_definitions:
                if polar_def.name == cur_polar_name:
                    self._cur_polar_def = polar_def
                    break


    def _save_settings (self):
        """ 
        Save current settings for app model ...
        """

        s = Settings()
        if self._cur_polar_def:
            s.set('current_polar', self._cur_polar_def.name)
        s.save()


    def close (self):
        """ finish app model """

        self._finish_watchdog()
        self._save_settings()

        self.cleanup_wing ()


# -----------------------------------------------------------------------------


class Watchdog (QThread):
    """ 
    Long running QThread to check if there is some new and signal parent
    
        - new polars generated - check Polar.Tasks 
        - Xoptfoil2 state 

    """

    sig_new_polars          = pyqtSignal ()


    def __repr__(self) -> str:
        """ nice representation of self """
        return f"<{type(self).__name__}>"


    @override
    def run (self) :
        # Note: This is never called directly. It is called by Qt once the
        # thread environment has been set up. 
        # Thread is started with .start()

        logger.info (f"Starting WatchdogThread")
        self.msleep (1000)                                  # initial wait before polling begins 

        while not self.isInterruptionRequested():


            # check for new polars 

            n_polars = 0 
            n_new_polars = 0 

            polar_tasks = Polar_Task.get_instances () 

            for task in polar_tasks: 

                n_polars     += task.n_polars
                n_new_polars += task.load_polars()

                if task.isCompleted():
                    task.finalize()
                else:
                    # this ensures, that polars are returned in the order tasks were generated
                    #   and not randomly by worker execution time -> more consistent diagram updates
                    # break
                    pass        # deactivated 

            # if new polars loaded signal 

            if n_new_polars:

                self.sig_new_polars.emit()
                logger.debug (f"{self} --> {n_new_polars} new in {n_polars} polars")

            self.msleep (500)

        return 
