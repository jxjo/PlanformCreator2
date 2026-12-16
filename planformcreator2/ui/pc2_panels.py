#!/usr/bin/env python
# -*- coding: utf-8 -*-

"""  

UI panels 

"""

import os
import sys
import fnmatch        

import logging

from PyQt6.QtWidgets        import (QMenu, QFileDialog, QMessageBox, QToolButton, QTabBar,
                                    QStylePainter, QStyleOptionTab, QStyle)
from PyQt6.QtGui            import QDesktopServices, QCursor, QColor, QFont, QFontMetrics, QPalette
from PyQt6.QtCore           import QUrl, QObject, QProcess, QMetaObject, QTimer, Qt, QSize

from airfoileditor.base.widgets         import * 
from airfoileditor.base.panels          import Edit_Panel, MessageBox, Disabled_Overlay, Tab_Panel
from airfoileditor.model.airfoil        import Airfoil, GEO_BASIC, Airfoil_Bezier, Airfoil_BSpline

from ..model.wing           import Wing
from ..model.planform       import (Planform, N_Distrib_Abstract, N_Chord_Reference,
                                    N_Reference_Line_Bezier, N_Reference_Line_Polyline,
                                    Flaps, WingSections, WingSection)

from ..app_model            import App_Model
from .pc2_dialogs           import Dialog_Description
from ..resources            import _is_frozen

logger = logging.getLogger(__name__)
# logger.setLevel(logging.WARNING)


# ---------------------------------------------------------------------------


class Tab_Bar_Mini (QTabBar):
    """
    Tab bar with left-aligned names and an optional marker dot right after the name.
    Each tab is sized for its own (bold) name plus marker - so neither name nor tab
    moves when the marker toggles or the selection changes.
    """

    _PAD_LEFT   = 8                                     # inset of name within tab
    _PAD_RIGHT  = 12                                    # space after marker 
    _MARKER     = "•"
    _MARKER_GAP = 2                                     # gap between name and marker

    def __init__(self, text_color: str, selected_color: str, *args, **kwargs):
        super().__init__(*args, **kwargs)

        self._text_color     = QColor(text_color)
        self._selected_color = QColor(selected_color)
        self._marked : set[int] = set()


    def set_marked (self, index: int, marked: bool):
        """Show or hide the marker dot of tab index."""

        if marked:
            self._marked.add(index)
        else:
            self._marked.discard(index)
        self.update()


    def _bold_font (self) -> QFont:
        font = QFont(self.font())
        font.setWeight(QFont.Weight.DemiBold)
        return font


    @override
    def tabSizeHint (self, index: int) -> QSize:
        """Width fits the (bold) name of this tab plus marker."""

        fm = QFontMetrics(self._bold_font())
        text_width = fm.horizontalAdvance(self.tabText(index))
        width = (self._PAD_LEFT + text_width + self._MARKER_GAP +
                 fm.horizontalAdvance(self._MARKER) + self._PAD_RIGHT)
        return QSize(width, super().tabSizeHint(index).height())


    @override
    def minimumTabSizeHint (self, index: int) -> QSize:
        return self.tabSizeHint(index)


    @override
    def paintEvent (self, event):
        """Draw tab shape by style (stylesheet), then name and marker left-aligned."""

        painter = QStylePainter(self)

        for i in range(self.count()):
            opt = QStyleOptionTab()
            self.initStyleOption(opt, i)
            text = opt.text
            opt.text = ""
            painter.drawControl(QStyle.ControlElement.CE_TabBarTab, opt)

            selected = bool(opt.state & QStyle.StateFlag.State_Selected)
            hovered  = bool(opt.state & QStyle.StateFlag.State_MouseOver)
            enabled  = bool(opt.state & QStyle.StateFlag.State_Enabled)

            if not enabled:
                color = self.palette().color(QPalette.ColorGroup.Disabled, QPalette.ColorRole.WindowText)
            elif selected or hovered:
                color = self._selected_color
            else:
                color = self._text_color

            font = self._bold_font() if selected else self.font()
            painter.setFont(font)
            painter.setPen(color)

            rect = opt.rect.adjusted(self._PAD_LEFT, 0, 0, -2)          # -2: underline
            align = Qt.AlignmentFlag.AlignLeft | Qt.AlignmentFlag.AlignVCenter
            painter.drawText(rect, align, text)

            if i in self._marked:
                rect_marker = rect.adjusted(QFontMetrics(font).horizontalAdvance(text) + self._MARKER_GAP, 0, 0, 0)
                painter.setPen(self._selected_color if enabled else color)
                painter.drawText(rect_marker, align, self._MARKER)



class Tab_Panel_Mini (Tab_Panel):
    """Compact, flat tab panel for data groups within an edit panel."""

    _TAB_HEIGHT = 24

    def __init__(self, *args, **kwargs):
        super().__init__(*args, **kwargs)

        font = self.font()
        font.setPointSize(size.NORMAL.value[0])
        font.setWeight(size.NORMAL.value[1])
        self.setFont(font)

        if Widget.light_mode:
            text_color = "#505050"
            selected_color = "#1768B9"
            divider_color = "#D0D0D0"
            hover_color = "#E8F1FA"
        else:
            text_color = "#B8B8B8"
            selected_color = "#4AA3F0"
            divider_color = "#505050"
            hover_color = "#3A4650"

        self.setTabBar(Tab_Bar_Mini(text_color, selected_color))

        tab_bar = self.tabBar()
        tab_bar.setExpanding(False)
        tab_bar.setDrawBase(False)
        tab_bar.setFixedHeight(self._TAB_HEIGHT)

        self.setStyleSheet(f"""
            QTabWidget::pane {{
                border: none;
                padding: 0;
            }}
            QTabBar {{
                border-bottom: 1px solid {divider_color};
            }}
            QTabBar::tab {{
                background: transparent;
                color: {text_color};
                border: none;
                border-bottom: 2px solid transparent;
                min-height: {self._TAB_HEIGHT - 2}px;
                max-height: {self._TAB_HEIGHT - 2}px;
                padding: 0;
            }}
            QTabBar::tab:hover {{
                color: {selected_color};
                background: {hover_color};
            }}
            QTabBar::tab:selected {{
                color: {selected_color};
                font-weight: 600;
                border-bottom-color: {selected_color};
            }}
        """)


    def set_tab_marked (self, index: int, marked: bool, tool_tip: str):
        """Show a marker dot right after the tab name without moving the name."""

        tab_bar = self.tabBar()
        if isinstance(tab_bar, Tab_Bar_Mini):
            tab_bar.set_marked(index, marked)
        self.setTabToolTip(index, tool_tip if marked else "")



# ---------------------------------------------------------------------------


class AirfoilEditor_Launcher(QObject):
    """Manage an editor process, its modal overlay and owner shutdown."""

    edited = pyqtSignal(str)

    def __init__(self, parent: QWidget):
        super().__init__(parent)
        self._owner = parent
        self._process: QProcess | None = None
        self._shutdown_connection: QMetaObject.Connection | None = None
        self._overlay: Disabled_Overlay | None = None
        self._window: QWidget | None = None
        self._path = ""


    def start(self, path: str):
        if self._process is not None:
            MessageBox.error(self._owner, 'Edit Airfoil',
                             "AirfoilEditor is already running.", min_height=60)
            return

        if _is_frozen():
            program = os.path.join(os.path.dirname(sys.executable), 'AirfoilEditor.exe')
            if not os.path.isfile(program):
                MessageBox.error(
                    self._owner, 'Edit Airfoil',
                    f"Could not find AirfoilEditor.exe in {os.path.dirname(sys.executable)}.<br><br>"
                    "Reinstall the application<br>", min_height=110)
                return
            arguments = [path]
        else:
            program = sys.executable
            arguments = ['-m', 'airfoileditor', path]

        self._path = path
        self._window = self._owner.window()
        process = QProcess(self)
        self._process = process
        process.finished.connect(self._on_finished)
        process.errorOccurred.connect(self._on_error)

        # Destruction runs before child QProcesses are deleted. Do not call UI
        # callbacks while the owner's widget tree is being torn down.
        def stop_editor():
            process.finished.disconnect()
            process.errorOccurred.disconnect()
            if process.state() != QProcess.ProcessState.NotRunning:
                process.kill()
                if not process.waitForFinished(3000):
                    logger.error("Stopping AirfoilEditor failed: %s", process.errorString())

        self._shutdown_connection = self.destroyed.connect(stop_editor)
        try:
            self._overlay = Disabled_Overlay(
                self._window,
                text_to_show="Disabled while AirfoilEditor is running.\n\nClose AirfoilEditor to continue.")
            self._window.setEnabled(False)
            process.start(program, arguments)
        except (OSError, RuntimeError, TypeError) as error:
            self._cleanup()
            MessageBox.error(self._owner, 'Edit Airfoil',
                             f"Error launching AirfoilEditor.\n\n{error}", min_height=60)


    def _on_finished(self, exit_code: int, exit_status: QProcess.ExitStatus):
        process = self._process
        if process is None:
            return
        path = self._path
        details = (bytes(process.readAllStandardError()).decode(errors='replace') or
                   bytes(process.readAllStandardOutput()).decode(errors='replace')).strip()[:1200]
        self._cleanup()

        if exit_status == QProcess.ExitStatus.NormalExit and exit_code == 0:
            self.edited.emit(path)
        else:
            text = f"AirfoilEditor exited with error code {exit_code}."
            if details:
                text += f"\n\n{details}"
            MessageBox.error(self._owner, 'Edit Airfoil', text, min_height=90)


    def _on_error(self, error: QProcess.ProcessError):
        if self._process is None or error != QProcess.ProcessError.FailedToStart:
            return
        text = self._process.errorString()
        self._cleanup()
        MessageBox.error(self._owner, 'Edit Airfoil',
                         f"Could not open AirfoilEditor.\n\n{text}", min_height=60)

    def _cleanup(self):
        if self._shutdown_connection is not None:
            QObject.disconnect(self._shutdown_connection)
            self._shutdown_connection = None
        if self._window is not None:
            self._window.setEnabled(True)
        if self._overlay is not None:
            self._overlay.hide()
            self._overlay.close()
            self._overlay.deleteLater()
            self._overlay = None
        if self._process is not None:
            self._process.deleteLater()
            self._process = None


class Panel_Planform_Abstract (Edit_Panel):
    """ 
    Abstract superclass for Edit/View-Panels of PlanformCreator2
        - has semantics of App
        - connect / handle signals 
    """

    sig_toggle_panel_size = pyqtSignal()                # wants to toggle panel size

    MAIN_MARGINS        = (10, 5,20, 5)
    MAIN_MARGINS_MINI   = ( 0, 5,10, 5)
    MAIN_MARGINS_FILE   = (10, 5,10, 5)

    _main_margins = MAIN_MARGINS


    @property
    def app_model (self) -> App_Model:
        return self.dataObject

    @property
    def wing (self) -> Wing:
        return self.app_model.wing 

    @property    
    def planform (self) -> Planform:
        return self.wing.planform
    
    @property    
    def n_chord (self) -> N_Distrib_Abstract:
        return self.wing.planform.n_distrib
    
    @property
    def n_chord_ref (self) -> N_Chord_Reference:
        return self.wing.planform.n_chord_ref
    
    @property
    def n_ref_line_polyline (self) ->  N_Reference_Line_Polyline:
        ref_line = self.wing.planform.n_ref_line
        return ref_line if ref_line.is_polyline else None

    @property
    def n_ref_line_bezier (self) ->  N_Reference_Line_Bezier:
        ref_line = self.wing.planform.n_ref_line
        return ref_line if  ref_line.is_bezier else None

    @property    
    def flaps (self) -> Flaps:
        return self.wing.planform.flaps

    @property
    def wingSections (self) -> WingSections:
        return self.wing.planform.wingSections

    @property
    def wingSections_to_show (self) -> list[WingSection]:
        """ the wingSections to plot - without extra sections for paneling"""

        return [section for section in self.wingSections if not section.is_for_panels] 


    @override
    def _set_panel_layout (self ):
        """ Set layout of self._panel """
        # overridden to connect to widgets changed signal

        super()._set_panel_layout ()
        for w in self.widgets:
            w.sig_changed.connect (self._on_widget_changed)
        for w in self.header_widgets:
            w.sig_changed.connect (self._on_widget_changed)


    def _on_widget_changed (self, widget):
        """ user changed data in widget"""
        logger.debug (f"{self} {widget} widget changed slot")
        self.app_model.notify_planform_changed ()




# --------------------------------------------------------------------------


class Panel_File (Panel_Planform_Abstract):
    """ File panel with open / save / ... """

    name = 'File'

    sig_open = pyqtSignal()                             # wants to open a planform
    sig_open_recent = pyqtSignal(str)                   # wants to open a recent planform
    sig_new = pyqtSignal()                              # wants to create new planform
    sig_save = pyqtSignal()                             # wants to save current planform
    sig_exit = pyqtSignal()                             # wants to exit the application
    sig_save_as = pyqtSignal()                          # wants to save current planform as new file
    sig_rename = pyqtSignal()                           # wants to rename current planform
    sig_delete = pyqtSignal()                           # wants to delete current planform
    sig_delete_temp_files = pyqtSignal()                # wants to delete all temp files

    _main_margins = Panel_Planform_Abstract.MAIN_MARGINS_FILE


    @override
    def _add_to_header_layout(self, l_head: QHBoxLayout):
        """ add Widgets to header layout"""

        l_head.addStretch(1)
        ToolButton   (l_head, icon=Icon.EXPAND, set=self.sig_toggle_panel_size.emit,
                      toolTip='Minimize lower panel -<br>Alternatively, you can double click on the lower panels')


    def _init_layout (self): 

        l = QGridLayout()
        r,c = 0, 0 
        self._add_open_button (l,r,c)
        Button (l,r,c+2, text="&New", width=80, 
                set=self.sig_new.emit, toolTip="Create new Planform")
        
        r += 1
        Button (l,r,c, text="&Save", width=100, 
                set=self.sig_save.emit, toolTip="Save Planform to parameter file")
        MenuButton (l,r,c+2, text="More...", width=80, 
                menu=self._more_menu(), 
                toolTip="Choose further actions for this planform")
        r += 1
        SpaceR (l,r, stretch=1)
        r += 1
        Button (l,r,c, text="&Exit", width=100, set=self.sig_exit.emit,)
        l.setColumnMinimumWidth (1,12)
        l.setColumnStretch (3,1)

        return l 


    def _add_open_button (self, layout: QGridLayout, row: int, column: int):
        """Add the split Open button shared by both file-panel layouts."""

        button = ToolButton (layout, row, column, text="&Open", width=100,
                             set=self.sig_open.emit,
                             toolTip="Open a planform; use the arrow for recent planforms")
        button.setAutoRaise(False)
        button.setPopupMode(QToolButton.ToolButtonPopupMode.MenuButtonPopup)
        self._recent_menu = QMenu(button)
        self._recent_menu.setToolTipsVisible(True)
        self._recent_menu.aboutToShow.connect(self._fill_recent_menu)
        button.setMenu(self._recent_menu)


    def _fill_recent_menu (self):
        """Rebuild the recent menu from the shared model history."""

        self._recent_menu.clear()
        paths = self.app_model.recent_files.paths
        if self.wing is not None and not self.wing.is_new_wing:
            current_path = self.wing.parm_path_abs.resolve()
            paths = [path for path in paths if path != current_path]
        if not paths:
            self._recent_menu.addAction("No other recent planforms").setEnabled(False)
            return
        for path in paths:
            action = self._recent_menu.addAction(path.name.replace("&", "&&"))
            action.setToolTip(str(path))
            action.triggered.connect(
                lambda _checked=False, path=path: self.sig_open_recent.emit(str(path)))


    def _more_menu (self) -> QMenu:
        """ create and return sub menu for 'more' actions"""

        app_name = "PlanformCreator2"

        menue = QMenu ()
        menue.addAction (MenuAction ("Save as...", self, set=self.sig_save_as.emit,
                                     toolTip="Create a copy of the current planform with new name and filename"))
        menue.addAction (MenuAction ("Rename...", self, set=self.sig_rename.emit,
                                     toolTip="Rename name and/or filename of current planform"))
        # menue.addAction (MenuAction ("Delete", self, set=self.app.do_delete,
        #                              toolTip="Delete current planform including all temporary files created by the AirfoilEditor"))
        menue.addAction (MenuAction ("Delete temp files", self, set=self.sig_delete_temp_files.emit,
                                     toolTip=f"Delete temporary files created by {app_name} just to have a clean directoy again"))
        menue.addSeparator ()

        help_menu = menue.addMenu ("Help on Github")
        help_menu.addAction (MenuAction ("Readme", self, set=self._open_AE_url,
                                        toolTip=f"Open the Github README file of {app_name} in a browser"))
        help_menu.addAction (MenuAction ("About Version 5.0", self, set=self._open_about_url,
                                        toolTip=f"Open the Github page with the details of version 5.0 of {app_name}"))
        help_menu.addAction (MenuAction ("Releases", self, set=self._open_releases_url,
                                        toolTip=f"Open the Github page with the actual release of {app_name}"))
        help_menu.setToolTipsVisible(True)

        menue.setToolTipsVisible(True)

        return menue


    def _open_about_url (self):
        """ open Github page about version 5.0 in Browser"""

        link = "https://github.com/jxjo/PlanformCreator2/blob/main/doc/About_5.0_en.md"
        QDesktopServices.openUrl(QUrl(link))


    def _open_releases_url (self):
        """ open Github versions in Browser"""

        link = "https://github.com/jxjo/PlanformCreator2/releases"
        QDesktopServices.openUrl(QUrl(link))


    def _open_AE_url (self):
        """ open Github PlanformCreator2 repo in Browser"""

        link = "https://github.com/jxjo/PlanformCreator2"
        QDesktopServices.openUrl(QUrl(link))



class Panel_File_Small (Panel_File):
    """ File panel small height  - just exit """

    
    def _init_layout (self): 

        l = QGridLayout()
        r,c = 0, 0 
        self._add_open_button (l,r,c)
        MenuButton  (l,r,c+2, text="More...", width=80, 
                    menu=self._more_menu(), 
                    toolTip="Choose further actions for this airfoil")
        ToolButton  (l,r,c+3, icon=Icon.COLLAPSE, set=self.sig_toggle_panel_size.emit,
                    toolTip='Maximize lower panel -<br>Alternatively, you can double click on the lower panels')
        r += 1
        Button      (l,r,c, text="&Exit", width=100, set=self.sig_exit.emit)
        l.setColumnMinimumWidth (1,12)
        l.setColumnStretch (2,2)
        return l 
 

    def _more_menu (self) -> QMenu:
        """ create and return sub menu for 'more' actions"""

        menue = super()._more_menu ()
        menue.insertAction (menue.actions()[0], MenuAction ("&Save", self, set=self.sig_save.emit,   
                                    toolTip="Save Planform to parameter file"))
        menue.insertAction (menue.actions()[0], MenuAction ("&New", self, set=self.sig_new.emit,   
                                    toolTip="Create new Planform"))
        return menue



class Panel_Wing (Panel_Planform_Abstract):
    """ Main geometry data of wing"""

    name = 'Wing'

    def _init_layout (self): 

        l = QGridLayout()
        r,c = 0, 0 
        Field  (l,r,c, lab="Name", colSpan=3,
                get=lambda: self.wing.name, set=self._set_wing_name,
                signal=False)
        Button (l,r,c+4, text="Descr", width=75, set=self._edit_description)
        r += 1
        FieldF (l,r,c, lab="Wing Span", width=85, unit="mm", step=10, lim=(10, 20000), dec=0,
                obj=lambda: self.wing, prop=Wing.wingspan)
        FieldF (l,r,c+3, lab="Fuselage Width", width=75, unit="mm", step=10, lim=(0, 1000), dec=0,
                obj=lambda: self.wing, prop=Wing.fuselage_width)
        r += 1
        FieldF (l,r,c, lab="Half Wing Span", width=85, unit="mm", step=10, lim=(10, 10000), dec=0, 
                obj=lambda: self.planform, prop=Planform.span)
        r += 1
        FieldF (l,r,c, lab="Root Chord", width=85, unit="mm", step=10, lim=(10, 1000), dec=0, 
                obj=lambda: self.planform, prop=Planform.chord_root)
        FieldF (l,r,c+3, lab="Sweep Angle", width=75, unit="°", step=0.1, lim=(-45, 45), dec=1,
                obj=lambda: self.planform, prop=Planform.sweep_angle)
        r += 1
        l.setRowStretch (r,1)

        l.setColumnMinimumWidth (0,95)
        l.setColumnMinimumWidth (2,20)
        l.setColumnMinimumWidth (3,90)
        return l 


    def _set_wing_name (self, name: str):
        """Set the wing name without invalidating its aerodynamic calculation."""
        self.wing.set_name (name)
        self.app_model.notify_wing_meta_changed ()


    def _edit_description (self):
        """ open little text editor to edit description"""

        diag = Dialog_Description (self, self.wing, 
                                         parentPos=(1.0, 0.4), dialogPos=(0,1))
        diag.sig_final_changed.connect (self.app_model.notify_wing_meta_changed)
        diag.show ()



class Panel_Wing_Small (Panel_Wing):
    """ Minimized wing panel """

    _main_margins = Panel_Planform_Abstract.MAIN_MARGINS_MINI

    def _init_layout (self): 

        l = QGridLayout()
        r,c = 0, 0 
        FieldF (l,r,c, lab="Half Wing Span", width=85, unit="mm", step=10, lim=(10, 10000), dec=0, 
            obj=lambda: self.planform, prop=Planform.span)
        r += 1
        FieldF (l,r,c, lab="Root Chord", width=85, unit="mm", step=10, lim=(10, 1000), dec=0, 
            obj=lambda: self.planform, prop=Planform.chord_root)
        FieldF (l,r,c+3, lab="Sweep Angle", width=75, unit="°", step=0.1, lim=(-45, 45), dec=1,
            obj=lambda: self.planform, prop=Planform.sweep_angle)
        r += 1
        l.setRowStretch (r,1)

        l.setColumnMinimumWidth (0,95)
        l.setColumnMinimumWidth (2,15)
        l.setColumnMinimumWidth (3,90)
        return l 



class Panel_Chord_Reference (Panel_Planform_Abstract):
    """ Chord Refrerence panel"""

    name    = 'Chord Distribution and Reference'

    def _init_layout (self): 
        l = QGridLayout()
        r,c = 0, 0 
        Label  (l,r,c,   get="Chord Distribution")
        Label  (l,r,c+1, get=lambda: self.n_chord.name, fontSize=size.HEADER_SMALL)  
        r += 1
        FieldF (l,r,c,   lab="Reference at Root", width=70, unit="%", step=1, lim=(0,100), dec=1,
                obj=lambda: self.n_chord_ref, prop=N_Chord_Reference.cr_root)
        FieldF (l,r,c+3, lab="at Tip", width=70, unit="%", step=1, lim=(0,100), dec=1,
                obj=lambda: self.n_chord_ref, prop=N_Chord_Reference.cr_tip)
        r += 1
        CheckBox (l,r,c, text="Reference line is a curve (banana)", colSpan=5,
                obj=lambda: self.n_ref_line_bezier, prop=N_Reference_Line_Bezier.is_banana,
                hide=lambda: not self.planform.n_distrib.isBezier)    # banana only for Bezier
        CheckBox (l,r,c, text="Reference line has kinks bending the planform", colSpan=5,
                get=lambda: self.n_ref_line_polyline and self.n_ref_line_polyline.has_kinks,
                set=self._set_kinks, signal=False,
                hide=lambda: not self.n_ref_line_polyline)
        r += 1
        CheckBox (l,r,c, text="Flaps hinge line equals Reference line", colSpan=5,  
                  obj=lambda: self.flaps, prop=Flaps.hinge_equal_ref_line)     
        r += 1
        l.setRowStretch (r,1)

        l.setColumnMinimumWidth (0,110)
        l.setColumnMinimumWidth (2,15)
        l.setColumnMinimumWidth (3,50)
        return l 


    def _set_kinks (self, checked: bool):
        """Create a first kink, or remove all existing kinks."""
        ref_line = self.n_ref_line_polyline
        if checked:
            sections = ref_line.available_kink_sections
            if not sections:
                MessageBox.info (
                    self, "Reference line kinks",
                    "To add a kink, first create an intermediate wing section that defines "
                    "the planform chord (a double trapezoid).")
            else:
                section = sections[0]
                if ref_line.add_point (section):
                    self.app_model.notify_planform_changed ()
                    message = f"Kink {section.id} was added. Drag it vertically to bend the planform."
                    if ref_line.available_kink_sections:
                        message += "\n\nTo add another kink, Ctrl-click the reference line at a chord-defining wing section."
                    MessageBox.info (self, "Reference line kinks", message)
                else:
                    MessageBox.error (self, "Reference line kinks", "Could not add a kink at the selected section.")
        else:
            ref_line.clear_kinks ()
            self.app_model.notify_planform_changed ()
        QTimer.singleShot (0, self.refresh)



class Panel_Chord_Reference_Small (Panel_Chord_Reference):
    """ Small Chord Reference panel"""

    _main_margins = Panel_Planform_Abstract.MAIN_MARGINS_MINI

    def _init_layout (self): 
        l = QGridLayout()
        r,c = 0, 0 
        Label  (l,r,c,   get="Chord Distribution")
        Label  (l,r,c+1, get=lambda: self.n_chord.name, fontSize=size.HEADER_SMALL)  
        r += 1
        FieldF (l,r,c,   lab="Reference at Root", width=70, unit="%", step=1, lim=(0,100), dec=1,
                obj=lambda: self.n_chord_ref, prop=N_Chord_Reference.cr_root)
        FieldF (l,r,c+3, lab="at Tip", width=70, unit="%", step=1, lim=(0,100), dec=1,
                obj=lambda: self.n_chord_ref, prop=N_Chord_Reference.cr_tip)
        r += 1
        l.setRowStretch (r,1)

        l.setColumnMinimumWidth (0,110)
        l.setColumnMinimumWidth (2,15)
        l.setColumnMinimumWidth (3,50)
        return l 



class Panel_WingSection (Panel_Planform_Abstract):
    """ Main geometry data of wing"""

    name = 'Wing Section'
    _width  = (650, None)

    def __init__(self, *args, **kwargs):

        self._airfoil_issues = None
        self._data_tabs: Tab_Panel_Mini | None = None

        super().__init__(*args, **kwargs)

        # proxy for launching AirfoilEditor
        self._airfoil_editor_launcher: AirfoilEditor_Launcher | None = None

        # ensure header is not disabled (for section is_for_paneling)
        for w in self.header_widgets:
            w.refresh (False)


    @override
    def _on_widget_changed (self, widget):
        """ user changed data in widget"""
        logger.debug (f"{self} {widget} widget changed wingSection slot")

        if self.wingSection.is_tip:
            self.app_model.notify_planform_changed()            # tip will change planform
        else:
            self.app_model.notify_wingSection_changed ()


    @override
    def refresh (self, **kwargs):

        super().refresh(**kwargs)

        # ensure header is not disabled (for section is_for_paneling)
        for w in self.header_widgets:
            w.refresh (False)


    @override
    @property
    def _isDisabled (self) -> bool:
        """ overloaded: disabled if section is just for paneling """
        return self.wingSection.is_for_panels


    @override
    def _add_to_header_layout(self, l_head: QHBoxLayout):
        """ add Widgets to header layout"""

        ComboBox     (l_head, width=55,
                      get=lambda: self.wingSection_name, set=self.set_wingSection_name,
                      options= lambda: self.wingSections_list, signal=False )      # do not signal (would be double refresh)
        ToolButton   (l_head, icon=Icon.ADD,    set=self._add_wingSection,
                      disable=lambda: self.wingSection.is_tip,
                      toolTip='Add a new wing section')
        ToolButton   (l_head, icon=Icon.DELETE, set=self._delete_wingSection,
                      disable=lambda: self.wingSection.is_root_or_tip,
                      toolTip='Delete selected wing section')
        l_head.addStretch(3)

    @property
    def wingSections_list (self) -> list[str]:
        sec_list = [section.name_short for section in self.wingSections_to_show]
        return sec_list 

    @property
    def wingSection (self) -> WingSection:
        """ Dispatcher for current WingSection between Edit and Diagram """
        return self.app_model.cur_wingSection

    @property
    def wingSection_name (self) -> str:
        return self.wingSection.name_short
    
    def set_wingSection_name (self, aSection : WingSection| str):
        """ set cur wingSection by name """
        self.app_model.set_cur_wingSection (aSection)


    @property
    def airfoil (self) -> Airfoil | None:
        """ Airfoil of the winSection - return None if 'strak' """
        airfoil = self.wingSection.airfoil
        return airfoil if not airfoil.isBlendAirfoil else None


    @property
    def airfoil_fileName (self) -> str:
        """ get airfoil file name or 'strak' at section"""
        if self.airfoil is not None:
            return self.airfoil.fileName
        else:
            return Wing.STRAK_AIRFOIL_NAME

    @property
    def airfoil_issues (self) -> list[str]:
        """ get issues of airfoil at section"""
        if self._airfoil_issues is None:
            if self.airfoil is not None:
                self._airfoil_issues = self.airfoil.geo.assess_quality()
            else:
                self._airfoil_issues = []
        return self._airfoil_issues
        
    @property
    def airfoil_is_good_quality (self) -> bool:
        """ True if airfoil at section has no issues"""
        return len(self.airfoil_issues) == 0


    @override
    def refresh_panel (self, disable : bool, reinit_layout=False):
        """ refresh all panel widgets including the pages of the data tabs """

        self._airfoil_issues = None         # reset airfoil issues cache

        super().refresh_panel (disable, reinit_layout=reinit_layout)

        # tab pages are not found in layout - refresh panel directly as
        #   Edit_Panel.refresh would rebuild layout of the hidden tab page
        if self._data_tabs is not None:
            for index in range(self._data_tabs.count()):
                page = self._data_tabs.widget(index)
                if isinstance (page, Panel_WingSection):
                    page.refresh_panel (page._isDisabled, reinit_layout=reinit_layout)
            self._refresh_data_tab_markers()


    def _refresh_data_tab_markers (self):
        """Update mini-tab markers from the current section's defining values."""

        if self._data_tabs is None:
            return

        self._data_tabs.set_tab_marked(0, self.wingSection.defines_airfoil,
                                       "Section defines airfoil")
        self._data_tabs.set_tab_marked(1, self.wingSection.defines_hinge,
                                       "Section defines the flap hinge line")
        self._data_tabs.set_tab_marked(2, self.wingSection.defines_twist and not self.wingSection.is_root,
                                       "Section defines twist")
        self._data_tabs.set_tab_marked(3, self.wingSection.defines_dihedral and 
                                       not (self.wingSection.is_root and self.wingSection.dihedral == 0),
                                       "Section defines dihedral")


    def _init_layout (self): 

        p_section = QWidget()
        l_section = QGridLayout(p_section)
        r,c = 0, 0 

        # 1. column - section geometry

        Label  (l_section,r,c, get=self._section_info, colSpan=5,
                style=lambda: style.HINT if self.wingSection.is_for_panels else style.COMMENT,
                hide = lambda: self.planform.chord_defined_by_sections) 
        CheckBox (l_section,r,c, text="Section fixes its chord here", colSpan=6,               # toggle trapezoid or not
                obj=lambda: self.wingSection, prop=WingSection.defines_cn,
                disable=lambda: self.wingSection.is_root_or_tip,
                hide=lambda:  not self.planform.chord_defined_by_sections,
                toolTip="If checked, the chord of this section is fixed by you (shown in blue)\n"
                        "and will stay unchanged if span or chord distribution is modified")     
               
        r += 1
        FieldF (l_section,r,c,   lab="Position", width=85, unit="mm", step=1, lim=lambda: (0, self.planform.span), dec=1,
                obj=lambda: self.wingSection, prop=WingSection.x, 
                disable=lambda: not self.wingSection.is_set_xn_allowed,
                style=self._style_for_xn_fixed,
                toolTip=lambda: "Fixed span position - was set by you and stays unchanged\n"
                                "if span or chord distribution is modified"
                                if self.wingSection.is_xn_fix and not self.wingSection.is_root_or_tip else None)
        FieldF (l_section,r,c+3, lab="of span", width=65, unit="%", step=1, lim=(0, 100), dec=1,
                obj=lambda:self.wingSection, prop=WingSection.xn, 
                disable=lambda: not self.wingSection.is_set_xn_allowed)
        r += 1
        FieldF (l_section,r,c,   lab="Chord", width=85, unit="mm", step=1, lim=lambda:(1, self.planform.chord_root), dec=1,
                obj=lambda: self.wingSection, prop=WingSection.c, 
                disable=lambda: not self.wingSection.is_set_cn_allowed,
                style=self._style_for_cn_fixed,
                toolTip=lambda: "Fixed chord - was set by you and stays unchanged\n"
                                "if span or chord distribution is modified"
                                if self.wingSection.is_cn_fix and not self.wingSection.is_root else None)
        FieldF (l_section,r,c+3, lab="of root", width=65, unit="%", step=1, lim=(1, 100), dec=1,
                obj=lambda: self.wingSection, prop=WingSection.cn, 
                disable=lambda: not self.wingSection.is_set_cn_allowed)

        r += 1
        l_section.setRowStretch(r, 1)

        l_section.setContentsMargins(QMargins(0, 0, 0, 0))
        l_section.setSpacing(2)                                 # same spacing as Edit_Panel default
        l_section.setVerticalSpacing(4)
        l_section.setColumnMinimumWidth (0,70)
        l_section.setColumnMinimumWidth (2,5)
        l_section.setColumnMinimumWidth (3,45)

        # 2. column - airfoil, flap, twist and dihedral data
        data_tabs = Tab_Panel_Mini()
        data_tabs.add_tab(Panel_WingSection_Airfoil(self._app, self._getter), "Airfoil")
        data_tabs.add_tab(Panel_WingSection_Flap   (self._app, self._getter), "Flap")
        data_tabs.add_tab(Panel_WingSection_Twist  (self._app, self._getter), "Twist")
        data_tabs.add_tab(Panel_WingSection_Dihedral(self._app, self._getter), "Dihedral")
        data_tabs.setCurrentIndex(0)
        self._data_tabs = data_tabs
        self._refresh_data_tab_markers()

        p_tabs = QWidget()
        l_tabs = QVBoxLayout(p_tabs)
        l_tabs.setContentsMargins(QMargins(0, 0, 0, 0))
        l_tabs.addWidget(data_tabs, alignment=ALIGN_TOP)

        l = QGridLayout()
        l.setContentsMargins(QMargins(0, 0, 0, 0))
        l.setColumnMinimumWidth (1,40)
        l.addWidget(p_section, 0, 0, ALIGN_TOP)
        l.addWidget(p_tabs, 0, 2, ALIGN_TOP)
        l.setColumnStretch(0, 1)
        # l.setColumnStretch(1, 0)
        l.setColumnStretch(2, 2)

        return l


    def _show_airfoil_issues_popup (self):
        """Show all current quality issues in a compact popup menu."""

        if self.airfoil_is_good_quality:
            return

        menu = QMenu(self)
        for issue in self.airfoil_issues:
            action = menu.addAction(issue)
            action.setEnabled(False)

        menu.exec(QCursor.pos())


    def _delete_wingSection (self):
        """ delete current wingSection"""
        self.app_model.delete_wingSection (self.wingSection)


    def _add_wingSection (self):
        """ add wingSection after current"""
        self.app_model.create_wingSection ()


    def _style_for_xn_fixed (self) -> style:
        """ returns the style for the entry field dependant if xn fixed"""
        if self.wingSection.is_xn_fix and not self.wingSection.is_root_or_tip: 
            return style.HINT
        else: 
            return style.NORMAL

    def _style_for_cn_fixed (self) -> style:
        """ returns the style for the entry field dependant if cn fixed"""
        if self.wingSection.is_cn_fix and not self.wingSection.is_root: 
            return style.HINT
        else: 
            return style.NORMAL


    def _section_info (self) -> str:
        """ info text about section"""
        if self.wingSection.is_for_panels:
            text = "Section is only for paneling support"
        elif self.wingSection.defines_cn:
            text = "Section defines the planform"
        elif self.wingSection.is_xn_fix:
            text = "Section is at fixed span position"
        elif self.wingSection.is_cn_fix:
            text = "Section has a fixed relative chord"
        else: 
            text = ""
        return text 


    def _airfoil_fileNames_sameDir (self) -> list[str]: 
        """ 
        Returns list of airfoil file names in the same directory as airfoil
            airfoil can be either an Airfoil or a subdirectory
        Returns all .dat, .bez, .bsp, .cst and .hicks files 
        """

        if self.airfoil is None: return []

        if self.airfoil.pathFileName_abs is not None: 
            airfoil_dir = os.path.dirname(self.airfoil.pathFileName_abs) 
        else:
            return [] 

        if os.path.isdir (airfoil_dir):
            dat_files = fnmatch.filter(os.listdir(airfoil_dir), '*.dat')
            bez_files = fnmatch.filter(os.listdir(airfoil_dir), '*.bez')
            bsp_files = fnmatch.filter(os.listdir(airfoil_dir), '*.bsp')
            cst_files = fnmatch.filter(os.listdir(airfoil_dir), '*.cst')
            hh_files  = fnmatch.filter(os.listdir(airfoil_dir), '*.hicks')
            airfoil_files = dat_files + bez_files + bsp_files + cst_files + hh_files
            return sorted (airfoil_files, key=str.casefold)
        else:
            return []


    def _open_airfoil (self):
        """ open a new airfoil and load it"""

        airfoil = self.wingSection.airfoil

        extensions = f"*{Airfoil.Extension} *{Airfoil_Bezier.Extension} *{Airfoil_BSpline.Extension}"
        filters    = f"Airfoil files ({extensions});;All files (*.*)"

        directory = self.wing.airfoils_dir if airfoil.isBlendAirfoil else airfoil.pathName_abs
        # Validate directory, ensure caption - QFileDialog tends to crash with native WIndows Dialog
        if not (directory and os.path.isdir(directory)):
            directory = ""

        newPathFilename, _ = QFileDialog.getOpenFileName(self, filter=filters, directory=directory)

        if newPathFilename:                         # user pressed open
            self._set_airfoil_by_file (newPathFilename)


    def _edit_airfoil (self, airfoil : Airfoil = None):
        """ edit airfoil with AirfoilEditor"""

        if airfoil is None: 
            airfoil = self.wingSection.airfoil

        if airfoil.isBlendAirfoil:
            MessageBox.error(self, 'Edit Airfoil', "Cannot edit a blended (strak) airfoil.\nPlease assign a real airfoil first.", min_height=60)
            return
        
        if self._airfoil_editor_launcher is None:
            self._airfoil_editor_launcher = AirfoilEditor_Launcher(self)
            self._airfoil_editor_launcher.edited.connect(self._set_airfoil_by_file)

        self._airfoil_editor_launcher.start(airfoil.pathFileName_abs)


    def _set_airfoil_by_file (self, pathFileName : str | None):
        """ 
        Set new airfoil for current section by file name 
            - handles copying to airfoils dir and normalization """

        # if pathFileName is just fileName take dir from current airfoil location
        if pathFileName and not os.path.isabs(pathFileName):
            if self.airfoil is None: return
            pathFileName = os.path.join(self.airfoil.pathName_abs, pathFileName)

        new_pathFileName = self.wingSection.get_airfoil_file (pathFileName)

        if new_pathFileName is None:
            # remove airfoil - will blend strak
            self.wingSections.create_airfoil_for (self.wingSection, None)
            self.app_model.notify_wingSection_changed ()
            return
        
        # Check if airfoil is already in the airfoils directory
        try:
            already_there = os.path.samefile(os.path.dirname(pathFileName), self.wing.airfoils_dir)
        except (FileNotFoundError, OSError):
            already_there = False

        # Check if airfoil can be loaded and is normalized 
        airfoil = Airfoil.onFileType(new_pathFileName, geometry=GEO_BASIC)
        airfoil.load()
        
        if not airfoil.isLoaded:
            MessageBox.error(self, 'Load Airfoil', f"<b>{new_pathFileName}</b> couldn't be loaded.", min_height=60)
            return        
        
        # 1 not normalized -> normalize and copy
        if not airfoil.isNormalized:

            text = f"The airfoil '{airfoil.fileName}' is not normalized,<br>" +\
                f"but this is needed for blending (strak).<br><br>" + \
                f"It will be normalized and copied to <b>./{self.wing.airfoils_dir_rel}</b>."

            msg = MessageBox (self, "Airfoil not normalized", text, Icon (Icon.INFO), min_width=350)
            msg.setStandardButtons(QMessageBox.StandardButton.Ok | MessageBox.StandardButton.Cancel)
            button = msg.exec()

            if button == QMessageBox.StandardButton.Cancel:
                return
            do_copy = True

        # 2 normalized and not in airfoils_dir -> ask copy
        elif not already_there:    

            text = f"<b>{airfoil.fileName}</b> will be copied into directory <b>{self.wing.airfoils_dir_rel}</b><br>" +\
                f"which is the recommended location for airfoils of this planform.<br><br>" + \
                f"Copy airfoil?"
            msg = MessageBox (self, "Copy Airfoil", text, Icon (Icon.INFO), min_width=350)
            msg.setStandardButtons(QMessageBox.StandardButton.Ok | MessageBox.StandardButton.No)
            button = msg.exec()

            do_copy = button == QMessageBox.StandardButton.Ok

        # 3 already there -> no copy
        else:
            do_copy = False

        # do it - will assign polarSet and reset strak 
        self.wingSections.create_airfoil_for (self.wingSection, new_pathFileName, into_airfoils_dir=do_copy)

        self.app_model.notify_airfoil_changed ()



    def _remove_airfoil (self):
        """ remove airfoil from section"""

        self.wingSections.create_airfoil_for (self.wingSection, None)
        self.app_model.notify_wingSection_changed ()



class Panel_WingSection_Airfoil (Panel_WingSection):
    """ Airfoil data of current wing section - tab page of Panel_WingSection """

    _width  = None
    _main_margins  = (0, 0, 0, 0)
    _panel_margins = (0, 4, 0, 0)

    def __init__(self, *args, **kwargs):
        super().__init__(*args, has_head=False, **kwargs)


    def _init_layout (self):

        l = QGridLayout()
        r = 0
        CheckBox   (l,r,0, text="Section defines airfoil", colSpan=6,
                    get = lambda: self.wingSection.defines_airfoil,
                    set = self._set_defines_airfoil,
                    disable=lambda: self.wingSection.is_root_or_tip)
        r += 1
        Field      (l,r,0,  width=180,                     # no other files in dir
                    get=lambda: self.airfoil_fileName,
                    hide=lambda: len(self._airfoil_fileNames_sameDir()) >= 2 or not self.wingSection.defines_airfoil,
                    toolTip=lambda: self.wingSection.airfoil.info_as_html)
        ComboBox   (l,r,0,  width=180,                     # selection from same dir as current airfoil
                    get=lambda: self.airfoil_fileName,
                    set=self._set_airfoil_by_file,
                    options=self._airfoil_fileNames_sameDir,
                    signal=False,                                       # do not signal (would be double refresh)
                    hide=lambda: len(self._airfoil_fileNames_sameDir()) < 2 or not self.wingSection.defines_airfoil,
                    toolTip=lambda: self.wingSection.airfoil.info_as_html)
        ToolButton (l,r,2, icon=Icon.OPEN, set=self._open_airfoil,
                    hide=lambda: not self.wingSection.defines_airfoil,
                    toolTip="Select an airfoil for this wing section")
        ToolButton (l,r,3, icon=Icon.DELETE, set=self._remove_airfoil,
                    toolTip="Remove airfoil - airfoil at section will be blended",
                    hide=lambda: not self.wingSection.defines_airfoil,
                    disable=lambda: self.wingSection.airfoil.isBlendAirfoil or self.wingSection.is_root_or_tip)
        ToolButton (l,r,4, icon=Icon.AE, set=self._edit_airfoil,
                    toolTip="Edit airfoil with the AirfoilEditor",
                    hide=lambda: not self.wingSection.defines_airfoil,
                    disable=lambda: self.wingSection.airfoil.isBlendAirfoil)
        r += 1
        Label      (l,r,0, icon=Icon.WARNING, width=20,
                    hide=lambda: self.airfoil_is_good_quality)
        Label      (l,r,1, get=lambda: self.airfoil_issues[0] if self.airfoil_issues else "",
                    colSpan=4, style=style.COMMENT)
        ToolButton (l,r,5, width=50,
                    text=lambda: f"{len(self.airfoil_issues)-1} More",
                    set=self._show_airfoil_issues_popup,
                    hide=lambda: self.airfoil_is_good_quality or len(self.airfoil_issues) == 1,
                    always_enabled=True,
                    toolTip=lambda: '\n'.join(self.airfoil_issues))

        l.setColumnStretch(5,1)
        r += 1
        l.setRowStretch(r,1)
        return l


    def _set_defines_airfoil (self, value: bool):
        if self.wingSection.is_root_or_tip:
            return
        if value:
            self._open_airfoil()
        else:
            self._remove_airfoil()




class Panel_WingSection_Flap (Panel_WingSection):
    """ Flap data of current wing section - tab page of Panel_WingSection """

    _width  = None
    _main_margins  = (0, 0, 0, 0)
    _panel_margins = (0, 4, 0, 0)

    def __init__(self, *args, **kwargs):
        super().__init__(*args, has_head=False, **kwargs)


    def _init_layout (self):

        l = QGridLayout()
        r = 0

        Label  (l,r,0, get="Flaps hinge line is defined by reference line", colSpan=6, style=style.COMMENT,
                hide=lambda: not self.flaps.hinge_equal_ref_line )
        CheckBox (l,r,0, text="Section defines flaps hinge line", colSpan=6,
                obj=lambda: self.wingSection, prop=WingSection.defines_hinge,
                hide=lambda: self.flaps.hinge_equal_ref_line)
        r += 1
        FieldF (l,r,0, lab="Flap depth", width=80, unit="mm", step=1,
                lim=lambda: (0, self.planform.chord_root), dec=1,
                obj=lambda: self.wingSection, prop=WingSection.flap_c, specialText='Auto',
                disable=lambda: not self.wingSection.defines_hinge or self.wingSection.hinge_equal_ref_line)
        FieldF (l,r,3, lab="of chord", width=65, unit="%", step=1, lim=(-1, 100), dec=1,
                obj=lambda: self.wingSection, prop=WingSection.flap_cn, specialText='-',
                disable=lambda: not self.wingSection.defines_hinge or self.wingSection.hinge_equal_ref_line)
        r += 1
        FieldI (l,r,0, lab="Flap Group", width=50, step=1, lim=(0, 20), colSpan=2, specialText="-",
                obj=lambda: self.wingSection, prop=WingSection.flap_group)

        l.setColumnMinimumWidth(0,70)
        l.setColumnMinimumWidth(2,10)
        l.setColumnMinimumWidth(3,50)
        l.setColumnStretch(5,1)
        l.setRowStretch(r + 1,1)
        return l



class Panel_WingSection_Twist (Panel_WingSection):
    """ Twist data of current wing section - tab page of Panel_WingSection """

    _width  = None
    _main_margins  = (0, 0, 0, 0)
    _panel_margins = (0, 4, 0, 0)

    def __init__(self, *args, **kwargs):
        super().__init__(*args, has_head=False, **kwargs)


    def _init_layout (self):

        l = QGridLayout()
        Label (l,0,0, get="Root is the twist reference (0°)", colSpan=4,
               style=style.COMMENT, hide=lambda: not self.wingSection.is_root)
        CheckBox (l,0,0, text="Section defines twist", colSpan=4,
                obj=lambda: self.wingSection, prop=WingSection.defines_twist,
                disable=lambda: self.wingSection.is_root,
                hide=lambda: self.wingSection.is_root,
                toolTip="If unchecked, twist is interpolated between sections defining twist\n"
                        "and stays constant outboard of the last one. Root always defines twist.")
        FieldF (l,1,0, lab="Twist", width=65, unit="°", step=0.1, dec=1,
                lim=(-WingSection.MAX_TWIST, WingSection.MAX_TWIST),
                obj=lambda: self.wingSection, prop=WingSection.twist,
                disable=lambda: self.wingSection.is_root or not self.wingSection.defines_twist,
                hide=lambda: self.wingSection.is_root,
                toolTip="Twist relative to the root section, which is fixed at 0°.")
        Label  (l,3,0, get="Used for aero analysis - see tab 'Paneling'", 
                colSpan=4,style=style.COMMENT)

        l.setColumnMinimumWidth(0,70)
        l.setColumnStretch(3,1)
        l.setRowStretch(2,1)
        return l



class Panel_WingSection_Dihedral (Panel_WingSection):
    """ Dihedral data of current wing section - tab page of Panel_WingSection """

    _width  = None
    _main_margins  = (0, 0, 0, 0)
    _panel_margins = (0, 4, 0, 0)

    def __init__(self, *args, **kwargs):
        super().__init__(*args, has_head=False, **kwargs)


    @override
    def _on_widget_changed (self, widget):
        """ user changed data in widget"""
        logger.debug (f"{self} {widget} widget changed wingSection slot")

        self.app_model.notify_planform_changed()            # dihedral change affects wing data


    def _init_layout (self):

        l = QGridLayout()
        Label (l,0,0, get="No dihedral at the wing tip", colSpan=4,
               style=style.COMMENT, hide=lambda: not self.wingSection.is_tip)
        CheckBox (l,0,0, text="Section defines dihedral", colSpan=4,
                obj=lambda: self.wingSection, prop=WingSection.defines_dihedral,
                disable=lambda: self.wingSection.is_root_or_tip,
                hide=lambda: self.wingSection.is_tip,
                toolTip="If unchecked, the dihedral of the next defining section inboard is kept.\n"
                        "The root always defines dihedral.")
        FieldF (l,1,0, lab="Dihedral", width=65, unit="°", step=0.1, dec=1,
                lim=(-WingSection.MAX_DIHEDRAL, WingSection.MAX_DIHEDRAL),
                obj=lambda: self.wingSection, prop=WingSection.dihedral,
                disable=lambda: not self.wingSection.defines_dihedral,
                hide=lambda: self.wingSection.is_tip,
                toolTip="Dihedral angle - positive tips up.")

        l.setColumnMinimumWidth(0,70)
        l.setColumnStretch(3,1)
        l.setRowStretch(2,1)
        return l



class Panel_WingSection_Small (Panel_WingSection):
    """ Main geometry data of wing"""

    _width  = None
    _panel_margins = (0, 0, 0, 0)

    def _init_layout (self): 

        l = QGridLayout()
        r,c = 0, 0 

        # 0. column - select section
        Label        (l,r,c, get="Wing Section",colSpan=2)
        r += 1
        ComboBox     (l,r,c, width=55,
                      get=lambda: self.wingSection_name, set=self.set_wingSection_name,
                      options= lambda: self.wingSections_list, signal=False )      # do not signal (would be double refresh)
        ToolButton   (l,r,c+1, icon=Icon.ADD,    set=self._add_wingSection,
                      disable=lambda: self.wingSection.is_tip,
                      toolTip='Add a new wing section')
        ToolButton   (l,r,c+2, icon=Icon.DELETE, set=self._delete_wingSection,
                      disable=lambda: self.wingSection.is_root_or_tip,
                      toolTip='Delete selected wing section')

        # 1. column - section settings 

        r = 0 
        c += 4
               
        FieldF (l,r,c,   lab="Position", width=85, unit="mm", step=1, lim=lambda: (0, self.planform.span), dec=1,
                obj=lambda: self.wingSection, prop=WingSection.x, 
                disable=lambda: not self.wingSection.is_set_xn_allowed,
                style=lambda: self._style_for_fixed(self.wingSection.is_xn_fix),
                toolTip=lambda: "Fixed span position - was set by you and stays unchanged\n"
                                "if span or chord distribution is modified"
                                if self.wingSection.is_xn_fix and not self.wingSection.is_root_or_tip else None)
        FieldF (l,r,c+3, lab="of span", width=65, unit="%", step=1, lim=(0, 100), dec=1,
                obj=lambda: self.wingSection, prop=WingSection.xn, 
                disable=lambda: not self.wingSection.is_set_xn_allowed)
        r += 1
        FieldF (l,r,c,   lab="Chord", width=85, unit="mm", step=1, lim=lambda:(1, self.planform.chord_root), dec=1,
                obj=lambda: self.wingSection, prop=WingSection.c, 
                disable=lambda: not self.wingSection.is_set_cn_allowed,
                style=lambda: self._style_for_fixed(self.wingSection.is_cn_fix),
                toolTip=lambda: "Fixed chord - was set by you and stays unchanged\n"
                                "if span or chord distribution is modified"
                                if self.wingSection.is_cn_fix and not self.wingSection.is_root else None)
        FieldF (l,r,c+3, lab="of root", width=65, unit="%", step=1, lim=(1, 100), dec=1,
                obj=lambda: self.wingSection, prop=WingSection.cn, 
                disable=lambda: not self.wingSection.is_set_cn_allowed)

        r += 1
        l.setRowStretch (r,2)

        l.setColumnMinimumWidth (3,20)
        l.setColumnMinimumWidth (4,60)
        l.setColumnMinimumWidth (6,20)
        l.setColumnMinimumWidth (7,50)
        l.setColumnStretch (c+7,2)
        return l 
