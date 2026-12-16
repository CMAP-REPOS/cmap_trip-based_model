# Environments

I used `uv add` to install a package. Why won't `uv sync --locked` restore my environment from
the lock file?

`uv add` modifies \pyproject.toml, the environment, and the lock file. To add a package to the
environment without touching the lock file, there are a few options:
- Use `uv run --with` to run in a temporary duplicate environment with the package installed.
- Use `uv pip install` to install the package in the environment without adding it to
\pyproject.toml.
- Use `uv add --frozen` followed by `uv pip install` to add the package to \pyproject.toml and
install it in the environment.

*CAUTION*: When \pyproject.toml is out of sync with \uv.lock or the packages installed in
the environment, `uv run --no-sync` must be used to keep them all from syncing to \pyproject.toml.

---

Why am I getting an error saying the inro package can't be found?

The environment will be recreated if \\\\.venv is deleted or if the project folder is moved. When
this happens, emme.pth is no longer in \\\\.venv\Lib\site-packages. Copy the file from
\Scripts\manage_envs or run \Scripts\manage_envs\install_envs.ps1 to replace it.