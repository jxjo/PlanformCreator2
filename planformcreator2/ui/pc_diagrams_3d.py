from __future__ import annotations

from airfoileditor.base.panels import Edit_Panel

from ..app_model import App_Model
from ..model.VLM_wing import VLM_Wing
from .diagram_3d import Diagram_Item_3D
from .pc2_artists_3d import FlowArrow_Artist_3d, VLM_Panels_Artist_3d, WingSections_Artist_3d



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
        self._add_artist(FlowArrow_Artist_3d(self, lambda: self.vlm_wing,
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
