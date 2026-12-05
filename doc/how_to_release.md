## Creating a new release 

A short guide for developers how to create a new release

### Bump Version 
- Set `__version__` in `app.py` (read by Hatch)

### Test Build

- Run all tests including slow ones (no `-m "not slow"`)
- Run `dev/package_build.bat` to create the package wheel
  - Check the wheel name in `./dist`
  - Install it in a new virtual environment  
    ```
    python -m venv .venv
    .venv\scripts\activate
    pip install <local_wheel_in_dist>
    .venv\scripts\deactivate
    ```

- Run `win_build_exe.bat` to create the Windows -onedir exe
  - Pyinstaller option `--noconsole` must be set (no console window)
  - Build against the AirfoilEditor package from the package index, not an editable checkout, local archive or Git/URL installation (the preflight rejects these)
  - `py -3 dev\win_build.py check` verifies version and origin of the installed AirfoilEditor without building (local metadata only, no PyPI lookup)
  - Check that `./dist` contains the -onedir result and that `_internal/airfoileditor/icons` has the light and dark icons; verify them in both apps

- Run `win_build_installer.bat`, install the setup.exe on the Desktop and uninstall it again

### Finishing Development

- Make sure no `logger.setLevel(logging.DEBUG)` is active (not commented out)

### Preparing Sources

- Update `README.md` and `README_PyPi.md`: version, text changes, images, dependencies
- Create `README.pdf` for Windows exe distribution using 'Markdown PDF: Export' extension
- Update `CHANGELOG.md` 
- Final commit and push of dev branch

---

### Merging dev into main on GitHub

- 'Compare and pull request'
- 'Squash and merge' 
- Delete dev branch

### Update Local Dev

- Switch to main 
- Pull main
- Check

--- 

### Build Release Artifacts

- Repeat the steps of 'Test Build' on main (wheel, win_exe, installer)

### Package upload to Pypi 

- Run `dev/package_to_PyPI.bat` to upload the wheel to PyPI using Hatch
  - Check https://pypi.org/project/planformcreator2/ that the new version is available

### New Release on Github

- 'Draft a new release' - version tag like 'v4.2.0' - target 'main'
- Copy release information from CHANGELOG.md
- Copy ...win_setup.exe to GitHub attachments 
- 'Set as the latest release'
- 'Publish'


---
Done!
