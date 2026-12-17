"""Utility functions for trip-based model data tasks.

The module provides environment setup, Emme network calculations,
transit matrix processing, file compression, and configuration loading
helpers.
"""
import logging
import os
import shutil
import subprocess
from copy import deepcopy
from importlib import resources
from pathlib import Path
from typing import Any
from zipfile import ZIP_DEFLATED, ZipFile

import yaml


def calculate_vadt(create_attrib: Any, net_calc: Any, scenario: Any, p: int) -> None:
    """Calculate vehicle average daily traffic for a scenario.

    Parameters
    ----------
    create_attrib
        Modeller tool used to create an extra link attribute.
    net_calc
        Modeller tool used to perform network calculations.
    scenario
        Emme scenario containing the network on which VADT is
        calculated.
    p
        Time-of-day period identifier used in the attribute description.

    Returns
    -------
    This function updates the scenario network by adding the ``@vadt``
    extra attribute and computing its values.
    """
    # Create extra attribute.
    create_attrib(extra_attribute_type='LINK',
                  extra_attribute_name='@vadt',
                  extra_attribute_description=f'adt p{p}',
                  scenario=scenario)

    # Calculate vehicle volumes.
    spec = {'type': 'NETWORK_CALCULATION',
            'result': '@vadt',
            'expression': '@avauv + @avh2v + @avh3v + @avbqv + @avlqv + (@avmqv/2) + (@avhqv/3)',
            'selections': {'link': 'all'}}
    net_calc(specification=spec, scenario=scenario)


def modify_env() -> dict[str, str]:
    """Return a copy of the environment without ``PYTHONHOME``.

    Returns
    -------
    A copy of the process environment suitable for Conda subprocesses.
    """
    env = os.environ.copy()
    del env['PYTHONHOME']  # Remove uv environment variable that causes a conflict for conda.

    return env


def clone_proenv(clone_prefix: str | Path) -> None:
    """Clone the ArcGIS Pro Conda environment.

    Parameters
    ----------
    clone_prefix
        Directory in which to create the cloned environment.
    """
    proconda_prefix = Path(os.getenv("PROGRAMFILES"), "ArcGIS", "Pro", "bin", "Python")
    conda_exe = proconda_prefix.joinpath("Scripts", "conda.exe")
    command = [str(conda_exe), "create",
               "--prefix", str(clone_prefix),
               "--clone", "arcgispro-py3",
               "--pinned"]
    subprocess.run(command, env=modify_env(), text=True, check=True)


def verify_proenv(env_name: str) -> Path:
    """Verify a Conda environment and return its Python executable.

    Parameters
    ----------
    env_name
        Name of the Conda environment.

    Returns
    -------
    Path to the environment's Python executable.
    """
    env_prefix = Path(os.getenv("LOCALAPPDATA"), "miniconda3", "envs", env_name)
    python_exe = env_prefix.joinpath("python.exe")
    if not python_exe.exists():
        clone_proenv(env_prefix)

    return python_exe


def install_tbmtools(python_exe: str | Path) -> None:
    """Install the tbmtools package in a Python environment.

    Parameters
    ----------
    python_exe
        Path to the Python executable in the target environment.
    """
    tbmtools_path = resources.files("tbmtools").parents[1]
    command = [str(python_exe), "-m", "pip", "install", "-q", "-e", str(tbmtools_path)]
    subprocess.run(command, env=modify_env(), text=True, check=True)


def verify_env(env_name: str) -> None:
    """Ensure the transit-processing environment is ready to use.

    The environment is cloned from ArcGIS Pro if it does not already
    exist, then the ``tbmtools`` package is installed in it.

    Parameters
    ----------
    env_name
        Name of the Conda environment to verify and prepare.
    """
    python_exe = verify_proenv(env_name)
    install_tbmtools(python_exe)


def conda_env(env_name: str, command: list[str], args: list[str] | None = None,
        cwd: str | Path | None = None) -> None:
    """Run a command in a named Conda environment.

    Parameters
    ----------
    env_name
        Name of the Conda environment.
    command
        Executable command and arguments to run.
    args
        Optional additional command arguments.
    cwd
        Optional working directory for the subprocess.
    """
    miniconda_prefix = Path(os.getenv("LOCALAPPDATA"), "miniconda3")
    conda_exe = miniconda_prefix.joinpath('Scripts', 'conda.exe')
    args = args or []
    conda_command = ([str(conda_exe), 'run', '--name', env_name, '--live-stream']
                     + command + [str(i) for i in args])
    subprocess.run(conda_command, env=modify_env(), cwd=cwd, text=True, check=True)


def compress(out_file_name: str | Path, source_path: str | Path, out_dir: Path) -> Path:
    """Compress a file or directory into a ZIP archive.

    Parameters
    ----------
    out_file_name
        Name of the destination ZIP file.
    source_path
        Path to the file or directory to compress.
    out_dir
        Directory where the ZIP file will be written.

    Returns
    -------
    Path to the created ZIP archive.
    """
    # Handle arguments.
    if isinstance(source_path, str):
        source_path = Path(source_path).resolve()

    # Compress content.
    out_file = out_dir.joinpath(out_file_name)
    with ZipFile(out_file, mode='w', compression=ZIP_DEFLATED, compresslevel=9) as zip:
        if source_path.is_file():
            zip.write(source_path, arcname=source_path.name)
        elif source_path.is_dir():
            for container in source_path.iterdir():
                if container.is_file():
                    zip.write(container, arcname=container.name)

    return out_file


def copy_prods_attrs(proj_dir: Path, out_dir: Path) -> Path:
    """Copy production and attraction tables into an output directory.

    Parameters
    ----------
    proj_dir
        Project directory containing the production/attraction table
        files.
    out_dir
        Directory where the copied tables will be written.

    Returns
    -------
    Path to the directory containing the copied production and
    attraction tables.
    """
    # Copy productions and attractions to output subdirectory.
    logging.info('Copying productions and attractions')
    files = [proj_dir.joinpath('Database', 'tg', 'fortran', 'TRIP49_PA_OUT.TXT'),
             proj_dir.joinpath('Database', 'tg', 'fortran', 'TRIP49_PA_WFH_OUT.TXT')]
    pa_tables_path = out_dir.joinpath('prods_attrs')
    pa_tables_path.mkdir(exist_ok=True)
    for file in files:
        shutil.copy(file, pa_tables_path)

    return pa_tables_path


def flag_disconnected_transit_ods(skim_matrix_ids: dict[str, dict[str, Any]],
        scenario_code: int | str, modeller: Any) -> None:
    """Flag transit skim O-D pairs that are not connected by transit.

    Parameters
    ----------
    skim_matrix_ids
        Dictionary of skim matrix IDs grouped by transit period,
        e.g. {'peak': {...}, 'off-peak': {...}}. Each group must include
        'in-vehicle minutes' and other skim matrix identifiers.
    scenario_code
        Scenario year code used to select the daily scenario
        (`"{scenario_code}29"`).
    modeller
        Modeller instance used to construct the matrix calculation tool.

    Returns
    -------
    The function updates skim matrices in the specified scenario by
    assigning a flag value of ``9999`` for disconnected transit O-D
    pairs.
    """
    # Flag peak and off-peak transit skim O-Ds that are not connected by
    # transit. Use a flag value of 9999.
    compute_matrices = modeller.tool('inro.emme.matrix_calculation.matrix_calculator')
    for transitnet, transitnet_skims in skim_matrix_ids.items():
        # Flag O-Ds with negative or impossibly large values for
        # in-vehicle minutes.
        spec = {'type': 'MATRIX_CALCULATION',
                'expression': '9999',
                'result': transitnet_skims['in-vehicle minutes'],
                'constraint': {'by_value': {'od_values': transitnet_skims['in-vehicle minutes'],
                                            'interval_min': 0,
                                            'interval_max': 9999,
                                            'condition': 'EXCLUDE'}}}
        compute_matrices(spec, scenario=modeller.emmebank.scenario(str(scenario_code) + '29'))

        # Apply flag to other transit skim matrices.
        spec['constraint']['by_value']['interval_min'] = 9999
        spec['constraint']['by_value']['condition'] = 'INCLUDE'
        specs = []
        for desc, mtx_id in transitnet_skims.items():
            if desc not in ['in-vehicle minutes', 'station zone']:
                spec['result'] = mtx_id
                specs.append(deepcopy(spec))
        compute_matrices(specs, scenario=modeller.emmebank.scenario(str(scenario_code) + '29'))


def load_config(file: str | Path, proj_dir: Path) -> dict[str, Any]:
    """Load model configuration values from YAML files.

    Parameters
    ----------
    file
        Path to the YAML configuration file to load.
    proj_dir
        Path to the Emme project directory containing
        `Database/batch_file.yaml`.

    Returns
    -------
    Configuration dictionary containing values from
    ``Database/batch_file.yaml`` and the supplied YAML file, with
    ``scenario_code`` and ``model_version`` added from the batch file.
    """
    with open(proj_dir.joinpath('Database/batch_file.yaml')) as f:
        batch_file_config = yaml.safe_load(f)
    with open(file) as f:
        config = yaml.safe_load(f)
    config['scenario_code'] = batch_file_config['scenario_code']
    config['model_version'] = batch_file_config['model_version']

    return config
