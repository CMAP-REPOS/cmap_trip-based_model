# Configuration file for the Sphinx documentation builder.

# For the full list of built-in configuration values, see the documentation:
# https://www.sphinx-doc.org/en/master/usage/configuration.html

# -- Path setup --------------------------------------------------------------
from pathlib import Path

pyproject_path = Path(__file__).resolve().parents[1].joinpath('pyproject.toml')

# -- Project information -----------------------------------------------------
# https://www.sphinx-doc.org/en/master/usage/configuration.html#project-information
import tomllib

with pyproject_path.open("rb") as f:
    pyproject_data = tomllib.load(f)

project = 'CMAP Trip-Based Travel Demand Model'
author = 'CMAP'
copyright = '2026, CMAP'
version = pyproject_data["project"]["version"]
release = pyproject_data["project"]["version"]

# -- General configuration ---------------------------------------------------
# https://www.sphinx-doc.org/en/master/usage/configuration.html#general-configuration
needs_sphinx = '9.0.4'
extensions = [
    'myst_parser',
    'sphinxcontrib.mermaid',
    'sphinx.ext.napoleon',
    'sphinx.ext.autosummary',
    'sphinx_rtd_theme',
    'autoapi.extension',
    'sphinx.ext.viewcode'
]

# -- Options for source files
# https://www.sphinx-doc.org/en/master/usage/configuration.html#options-for-source-files
exclude_patterns = ['_build', 'Thumbs.db', '.DS_Store', 'utils']

# -- Builder options
# -- Options for HTML output -------------------------------------------------
# https://www.sphinx-doc.org/en/master/usage/configuration.html#options-for-html-output
html_theme = 'sphinx_rtd_theme'

# -- Extension options
# -- Napoleon options for NumPy style docstring support
# https://www.sphinx-doc.org/en/master/usage/extensions/napoleon.html#configuration
napoleon_google_docstring = False
napoleon_numpy_docstring = True
napoleon_use_param = True
napoleon_use_rtype = True

# -- MyST options for parsing Markdown and rendering it
# https://myst-parser.readthedocs.io/en/v0.16.1/sphinx/reference.html
myst_heading_anchors = 2

# -- AutoAPI options for generating API documentation
# https://sphinx-autoapi.readthedocs.io/en/latest/reference/config.html
autoapi_dirs = ['../packages/tbmtools/src']
autoapi_options = ['members', 'undoc-members']
autoapi_add_toctree_entry = False
autoapi_keep_files = False

# -- Mermaid options for embedding mermaid diagrams
# https://sphinxcontrib-mermaid-demo.readthedocs.io/en/latest/src/configuration.html#
mermaid_zoom = True
