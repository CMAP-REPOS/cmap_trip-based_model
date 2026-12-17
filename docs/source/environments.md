# Environments

The CMAP Trip-Based Model uses a combination of open source and commercial software.

Commercial software include:
- Bentley's OpenPaths EMME
- Esri's ArcGIS Pro

Tools used for managing software environments include:
- [uv](https://docs.astral.sh/uv/)
- [conda](https://docs.conda.io/en/latest/)

Environments include:
- cmap_trip-based_model
- cmap-modedest
- tbm-r

## cmap_trip-based_model

This is the base Python environment for the model and uses uv for package management. It is
extended with the EMME environment.

Environment files:
- \pyproject.toml
- \packages\tbmtools\pyproject.toml
- \uv.lock
- \Scripts\manage_envs\emme.pth

Environment location: \\\\.venv

## cmap-modedest

This is the Python environment used by the mode-destination choice submodel. Both conda and uv are
used for package management. It is a conda environment with the uv package installed. The reason
for this is one dependency is only distributed on [conda-forge](https://conda-forge.org/).
Therefore, it cannot be installed to cmap_trip-based_model. uv can't install packages from
conda-forge.

Once the [cmap_modedest](https://github.com/CMAP-REPOS/cmap_modedest) package has been updated to
use a newer version of [larch](https://pypi.org/project/larch/), the package can be installed to
the cmap_trip-based_model environment and this environment will no longer be needed.

Environment files:
- \Scripts\manage_envs\cmap-modedest.yml
- \Scripts\manage_envs\requirements.txt

Environment location: $env:LOCALAPPDATA\miniconda3\envs\cmap-modedest

## tbm-r

This is the R environment used by create_distr_m01_files.R and uses conda for package management.

Once the last R script is translated to Python, this environment will no longer be needed.

Environment files:
- \Scripts\manage_envs\tbm-r.yml

Environment location: $env:LOCALAPPDATA\miniconda3\envs\tbm-r
