## Opam

Pin ocaml_of_js to '5.8.1', at least until https://github.com/webpack/webpack/issues/14166 is resolved.

## Python and Neovim

Install [uv](https://docs.astral.sh/uv/getting-started/installation/) once (`brew install uv` on macOS).
From the PLTS root, `uv sync --locked` installs uv, Ruff and ty in `.venv`.
Start Neovim with `uv run nvim mlc/training.py` so it finds `ruff server` and `ty server` on PATH.
Alternatively, run `source .venv/bin/activate` before launching your editor.

Run `uv run ruff check` and `uv run ty check` to check the Python code.
