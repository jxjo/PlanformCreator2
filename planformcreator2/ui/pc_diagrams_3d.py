from __future__ import annotations

from typing import TYPE_CHECKING, override

from PyQt6.QtWidgets import QGridLayout

from airfoileditor.base.panels import Edit_Panel
from airfoileditor.base.widgets import CheckBox

from ..app_model import App_Model
from ..model.VLM_wing import VLM_Wing
from .diagram_3d import Diagram_Item_3D
from .pc2_artists_3d import (
    FlowArrow_Artist_3d,
    VLM_Panels_Artist_3d,
    WingSections_Artist_3d,
    Wing_Mesh_Artist_3d,
    Wing_Name_Artist_3d,
    Wing_Outline_Artist_3d,
    Wing_Surface_Artist_3d,
)

if TYPE_CHECKING:
    from ..model.wing_3d import Wing_3d



class Item_VLM_panels_3d(Diagram_Item_3D):
    """3D item showing the VLM panel mesh of the current wing."""

    name = "Paneling 3D"


    def __init__(self, *args, **kwargs):
        super().__init__(*args, **kwargs)

        # new wing is handled by Diagram_Abstract - refresh incl. view range
        self.app_model.sig_planform_changed.connect  (self.refresh)
        self.app_model.sig_paneling_changed.connect  (self.refresh)
        self.app_model.sig_vlm_changed.connect       (self.refresh)
        self.app_model.sig_new_polars.connect        (self.refresh)


    @property
    def app_model(self) -> App_Model:
        return self._dataObject


    @property
    def vlm_wing(self) -> VLM_Wing | None:
        wing = self.app_model.wing
        return wing.vlm_wing if wing is not None else None


    @property
    def root_chord(self) -> float | None:
        """Root chord [m] of the current wing."""
        wing = self.app_model.wing
        return wing.chord_root / 1000.0 if wing is not None else None


    def plot_title(self, **kwargs) -> None:
        wing = self.app_model.wing
        subtitle = f"{wing.vlm_wing.n_panels} panels - {wing.planform_mesh.strategy_name}"

        features = []
        if wing.is_twisted:
            features.append("twisted")
        if wing.is_dihedral:
            features.append("dihedral")
        if features:
            subtitle += "<br>" + ", ".join(features)
        super().plot_title(subtitle=subtitle, **kwargs)


    def setup_artists(self) -> None:
        self._add_artist(VLM_Panels_Artist_3d(self, lambda: self.vlm_wing,
                                              opPoint_fn=lambda: self.app_model.cur_vlm_opPoint))
        self._add_artist(WingSections_Artist_3d(self, lambda: self.vlm_wing))
        self._add_artist(FlowArrow_Artist_3d(self, lambda: self.root_chord,
                                             opPoint_fn=lambda: self.app_model.cur_vlm_opPoint))


    @property
    def section_panel(self) -> Edit_Panel:
        """Section panel within view panel - switch self on/off."""
        if self._section_panel is None:
            self._section_panel = Edit_Panel(title=self.name, auto_height=True,
                                             switchable  = True,
                                             switched_on = lambda: self.show,
                                             on_switched = lambda aBool: self.set_show(aBool))
        return self._section_panel



class Item_Wing_3d(Diagram_Item_3D):
    """3D item showing the surface of the current wing."""

    name = "Wing 3D"
    initial_view = (90, 0, Diagram_Item_3D.fov_ortho)   # starts with the Top view - Iso button resets to default


    def __init__(self, *args, **kwargs):
        """Create the 3D wing item and connect it to geometry-change signals."""

        self._surface_artist = None
        self._mesh_artist    = None
        self._outline_artist = None
        self._name_artist    = None
        self._show_mirrored  = True                     # like 2D Item_Wing.show_full_wing

        super().__init__(*args, **kwargs)


        # wing_3d is reset in notify_paneling_changed (planform and wing section changes end there)
        # and in handle_airfoil_change - refreshing on earlier signals would replot the old mesh
        self.app_model.sig_paneling_changed.connect(self.refresh)
        self.app_model.sig_airfoil_changed.connect(self.refresh)
        self.app_model.sig_wing_meta_changed.connect(lambda: self._name_artist.refresh())


    @override
    @property
    def show_axis(self) -> bool:
        return False


    @property
    def app_model(self) -> App_Model:
        return self._dataObject


    def _settings(self) -> dict:
        """No settings - show is controlled by Diagram_Wing (2D or 3D)."""
        return {}


    def _set_settings(self, aDict: dict) -> None:
        """Ignore a saved show state - show is controlled by Diagram_Wing (2D or 3D)."""
        pass


    @property
    def wing_3d(self) -> Wing_3d | None:
        """Return the current wing's 3D model, creating it lazily."""
        wing = self.app_model.wing
        return wing.wing_3d if wing is not None else None


    @property
    def root_chord(self) -> float | None:
        """Root chord [m] of the current wing."""
        wing = self.app_model.wing
        return wing.chord_root / 1000.0 if wing is not None else None


    def plot_title(self, **kwargs) -> None:
        """Show mesh resolution and geometry features in the title."""

        wing = self.app_model.wing
        title = f'<span style="font-size: 18pt; color: whitesmoke">{wing.name}</span>'
        description = wing.description.replace ("\n", "<br/>")      # textItem needs <br>
        powered = f"<span style='font-size: 8pt; color: #606060'>Created with PC2</span>"
        description = f"{description}{"<br/>" if description else ""}{powered}"

        return super().plot_title (title=title, subtitle = description, **kwargs)


    def setup_artists(self) -> None:
        """Create the surface, mesh and outline artists."""
        options = dict(show_mirrored=self._show_mirrored,
                       fuselage_width_fn=lambda: self.app_model.wing.fuselage_width)
        self._surface_artist = Wing_Surface_Artist_3d(self, lambda: self.wing_3d, **options)
        self._mesh_artist    = Wing_Mesh_Artist_3d   (self, lambda: self.wing_3d, show=False, **options)
        self._outline_artist = Wing_Outline_Artist_3d(self, lambda: self.wing_3d, show=False, **options)
        arrow_artist         = FlowArrow_Artist_3d   (self, lambda: self.root_chord)
        self._name_artist    = Wing_Name_Artist_3d   (self, lambda: self.wing_3d, **options,
                                                      name_fn=lambda: self.app_model.wing.name)

        self._add_artist(arrow_artist)
        self._add_artist(self._surface_artist)
        self._add_artist(self._mesh_artist)
        self._add_artist(self._outline_artist)
        self._add_artist(self._name_artist)


    @property
    def show_mirrored(self) -> bool:
        """Whether both wing halves are shown."""
        return self._show_mirrored


    def set_show_mirrored(self, value: bool) -> None:
        """Show both wing halves or only the right one."""
        self._show_mirrored = bool(value)
        for artist in (self._surface_artist, self._mesh_artist, self._outline_artist, self._name_artist):
            artist.set_show_mirrored(self._show_mirrored)
        if self.isVisible_effective():
            self.setup_viewRange()                      # fit view to new extent - else done when shown


    @property
    def show_surface(self) -> bool:
        """Whether the wing surface is shown."""
        return self._surface_artist.show if self._surface_artist else True


    @property
    def show_mesh(self) -> bool:
        """Whether the structured mesh overlay is shown."""
        return self._mesh_artist.show if self._mesh_artist else False


    @property
    def show_outline(self) -> bool:
        """Whether the wing outlines are shown."""
        return self._outline_artist.show if self._outline_artist else True


    @property
    def show_name(self) -> bool:
        """Whether the wing name is printed on the surface."""
        return self._name_artist.show if self._name_artist else True


    def set_show_name(self, value: bool) -> None:
        """Set visibility of the wing name decal."""
        if self._name_artist is not None:
            self._name_artist.set_show(value)


    def set_show_surface(self, value: bool) -> None:
        """Set visibility of the wing surface."""
        if self._surface_artist is not None:
            self._surface_artist.set_show(value)
        if self._section_panel is not None:             # lazy - not created if only panel_wing is used
            self.section_panel.refresh()


    def set_show_mesh(self, value: bool) -> None:
        """Set visibility of the structured mesh overlay."""
        if self._mesh_artist is not None:
            self._mesh_artist.set_show(value)


    def set_show_thickness(self, value: bool) -> None:
        """Set whether the surface is colored by the local profile height."""
        if self._surface_artist is not None:
            self._surface_artist.set_show_thickness(value)


    def set_show_outline(self, value: bool) -> None:
        """Set visibility of the wing outlines."""
        if self._outline_artist is not None:
            self._outline_artist.set_show(value)


    @property
    def section_panel(self) -> Edit_Panel:
        """Section panel for toggling the surface, mesh and outline."""
        if self._section_panel is None:
            layout = QGridLayout()
            CheckBox (layout, 0, 0, text="Surface",
                      get=lambda: self._surface_artist.show if self._surface_artist else True,
                      set=self.set_show_surface)
            # CheckBox (layout, 1, 0, text="Color by thickness",
            #           get=lambda: self._surface_artist.show_thickness if self._surface_artist else True,
            #           set=self.set_show_thickness,
            #           disable=lambda: not (self._surface_artist and self._surface_artist.show),
            #           toolTip="Color the surface by the local profile height - from the chord line to the highest point.")
            CheckBox (layout, 2, 0, text="Mesh",
                      get=lambda: self._mesh_artist.show if self._mesh_artist else False,
                      set=self.set_show_mesh)
            CheckBox (layout, 3, 0, text="Outline",
                      get=lambda: self._outline_artist.show if self._outline_artist else True,
                      set=self.set_show_outline)
            self._section_panel = Edit_Panel(
                title=self.name,
                layout=layout,
                auto_height=True,
                switchable=True,                        # Diagram_Wing switches 2D off/on
                switched_on=lambda: self.show,
                on_switched=lambda value: self.set_show(value),
            )
        return self._section_panel
