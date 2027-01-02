# Changelog

All notable changes to this project will be documented in this file.

## 5.2.0 WiP

This feature release adds STEP export.

### Added 

- Wing: STEP export of the wing as a smooth high fidelity solid - e.g. for molds. Bezier based airfoils are required - they can be created from other airfoils during export.

### Fixed

- VLM: Correct the mirrored half of the wing for wings with dihedral. Lift was too low with dihedral (thanks [brendan779](https://github.com/brendan779)!)
- VLM: Do not drop the influence of very narrow tip panels. Polars ended too early and 'Set to max' did not work for such wings (e.g. Amokka) (thanks [brendan779](https://github.com/brendan779)!)
- Airfoils: An airfoil assigned from outside the project is always copied into the airfoils directory
- Planform: Wing sections with fixed chord are placed correctly on a tapered straight part at the root of a Bezier planform


## 5.1.0

This feature release adds 3D views of the wing and its panel mesh, twist and dihedral at wing sections, and STL export.
Twist and dihedral are taken into account in the VLM analysis and in all exports.

### Added

- Wing: New 3D view of the final wing
- Wing: STL export of the final wing
- Planform: Twist of wing sections - set per section, interpolated in between, the tip inherits it unless defined
- Planform: Dihedral of wing sections - set per section, inherited from the next section inboard
- Paneling: New 3D view of the paneled wing
- Paneling: Cp colors of the panels also in the 3D view
- Paneling: Flow arrow in the 3D view showing the angle of attack of the current operating point
- VLM: Analysis takes twist and dihedral of the wing into account
- VLM: Vertical velocity for T2 polars
- XFLR5, flow5, FLZ export: Include twist and dihedral of the wing sections
- DXF export: Print twist and dihedral at the wing sections
- CSV export: Add twist and dihedral

### Changed

- PyOpenGL is a new dependency for the 3D view
- Revised Welcome diagram


## 5.0.2

### Added

- VLM: T2 polars at fixed wing loading, with airspeed varying between operating points
- VLM: Wing pitching-moment polars show total moment and its airfoil and lift contributions
- Aero Analysis: Polar delta diagrams identify ranges where no comparison is available
- Aero Analysis: Export wing polars to CSV
- Paneling: View panel pressure coefficients (Cp) for the selected operating point
- Paneling: Export a flow5 plane with the wing and its airfoils
- Paneling: Added short guides to the XFLR5 and flow5 exports, accessible from their export dialogs
- Planform: Support reference-line kinks on trapezoidal planforms
- Planform: Show leading- and trailing-edge angles at the root
- DXF export: Make the hinge line optional

### Fixed

- Aero Analysis: Hide the level-flight marker in the polar delta diagram when no comparison is available
- VLM: Determine stall using the lower maximum lift coefficient from the forced-transition and normal airfoil polars
- VLM: Remove visual artefacts from the polar delta diagram
- DXF export: Show airfoils blended by chord only with dashed lines and a hint; rotate airfoil labels for readability
- CSV export: Write CSV files as plain tables and include units in column headers
- Correct flap-group behavior in an edge case
- Many minor fixes and improvements


## 5.0.1

### Added

- Split Open buttons with recent planforms
- Help on Github submenu with Readme, About Version 5.0 and Releases
- Export filenames are now editable (thanks Christian)

### Fixed

- Reference Wings: Remove a PC2 reference
- Reference Wing: Corrected flight speed when root chord differs
- VLM: Improved sheared-panel warning
- Planform: Refresh on tip chord change (thanks Christian) 
- Planform: Background image edit enabled (thanks Christian)

## 5.0

Version 5 extends wing analysis from lift distribution and stall assessment to drag, glide performance and comparison with reference wings. Based on AirfoilEditor 5.0.

### Added

- Airfoils and Polars:
  - NeuralFoil as a fast alternative to Xfoil for airfoil polars and built-in wing analysis
- Paneling:
  - Smooth meshes for a closer representation of Bezier-based planforms in built-in analysis
  - Improved automatic mesh creation with smarter mesh control
- Aero Analysis:
  - Wing drag calculation combining airfoil and induced drag, with far-field Trefftz-plane and near-field methods for induced drag
  - Pitching-moment calculation and spanwise drag and moment distributions
  - T1 wing polars with selectable diagram variables, including lift, drag and glide ratio
  - Key performance indicators, including maximum lift coefficient, minimum drag coefficient and best glide ratio
  - Level-flight operating point for a specified mass or wing loading
  - CSV export of the current operating point, including overall wing results and spanwise data
- Reference Wings:
  - Elliptical reference planform and reference wings loaded from PC2 files
  - Optional matching of span and area, root chord and area, or root chord and span
  - Reference results overlaid on spanwise diagrams and wing polars
  - Delta diagrams showing performance differences relative to a reference wing
- App: Diagram settings are preserved between sessions

### Improved

- VLM interpolation of section airfoil polars across the span
- UI tweaks

### Fixed

- Various minor usability issues and bugs


## 4.3.2

### Fixed 

- App: Closing via the window close button now handles unsaved changes the same way as the Exit button.
- Wing Analysis: Simple trapezoid planforms are now paneled correctly.
- Wing Analysis: VLM now distinguishes airfoil polars that share the same Re number but differ in additional properties such as flap setting.
- Airfoils: Polars near "Re excluded" no longer overwrite each other.
- Airfoils: Airfoil nicknames are now set and refreshed correctly.
- Planform: Background images now switch off correctly.
- Planform: After editing, the background image is shown again reliably.
- Planform: Background image file paths are now stored as relative paths when possible.
- Planform: Airfoil names are now shown when a wing section is added.
- AirfoilEditor: Opening AirfoilEditor now shows a hint that the app is disabled.

### Added

- Airfoils: Airfoil camber lines can now be shown optionally.

### Thanks

- Special thanks to Christian for his huge support in finding bugs and improving the app.




## 4.3.1

### Fixed

- Windows installer: AirfoilEditor.exe is now installed beside PlanformCreator2.exe, so AirfoilEditor can be opened from PC2.
- AirfoilEditor 4.3.1: Change signal in modeless dialogs was lost.


## 4.3.0

This release is primarily a port to AirfoilEditor v4.3.0, which includes major refactoring.

### Added

- DXF export:
  - Export Bezier-based planforms as B-splines (Thanks to Michael!)
  - Export Bezier-based airfoils as B-splines, and .dat-based airfoils as cubic splines


### Fixed

- Various minor bugs and usability issues


## 4.0.2

### Added

- VLM: use airfoil polars with forced transition for an improved alpha0, cl_max determination
- Based on AirfoilEditor 4.2.5

### Fixed

- VLM: sometimes airfoils were not straked
- VLM: revised cl_max determination with Xfoil outlier detection


## 4.0.1

This is just a maintenance release with a bunch of bug fixes.

### Added

- Export wing sections data as CSV file (Thanks to Thomas!)
- Switch airfoil polar diagrams  
- Show full or half wing  

### Fixed

- Fix several issues in 'Save as'
- Fix refresh of VLM results
- More minor fixes ...

### Changed

- Requires AirfoilEditor 4.2.3 having additional fixes 



## 4.0

Major release with extensive refactoring and improved installation options. 
The app is now available as a package on PyPI and can be installed via pip or a Windows installer.

### Added

- New planforms are created in User data directory
- More menu options including Save as, Rename, Delete temporary files
- New project airfoil directory '<project_name>_airfoils' which makes it easier to exchange projects with other users
- Maximize / minimize the lower data panel to achieve a larger diagram area
- Export to Xflr5 allows to set a flap angle at the exported airfoils 
- Export DXF with revised parameters
- Airfoil polar diagram variables can be changed directly in the polar diagram  
- Create new polars directly in VLM analysis

### More
- A lot of minor improvements and bug fixes


## 3.1.2

This is just a maintenance release 

### Fixed

- Blending Airfoil: In many cases only linear interpolation was used to calculate the new, straked airfoil. This led to inaccurate results.
- Handle not existing reference file
- VLM Analysis: Fix 'Polar not found' message
- Some more ...

## 3.1.1

### Added

* Airfoil polars along wing span
* VLM based calculation of lift distribution 
* Determination of the span position that fails when Cl_max is reached
* Bezier chord distribution with additional control points
* Reference line to be freeform Bezier (not just banana)


## 3.0 

### Added

* Airfoil polars along wing span
* VLM based calculation of lift distribution 
* Determination of the span position that fails when Cl_max is reached
* Bezier chord distribution with additional control points
* ... many minor enhancements 
