## OCaml

From the repository root, run `./tools/setup-ocaml` once with opam initialized
and GMP installed. This extends the course switch with the dependencies for
all projects. It also patches dts_of_ocaml for the OCaml 5.5 compiler format.

In a new shell, run the following from the root.

```sh
source env.sh
dune build
dune runtest
```

For a single command without shell setup, use `opam exec -- dune build`.
Neovim's project CoC configuration runs ocamllsp through opam. Restart CoC
with `:CocRestart` after changing switches.

## Python and Neovim

Install [uv](https://docs.astral.sh/uv/getting-started/installation/) once (`brew install uv` on macOS).
From the PLTS root, `uv sync --locked` installs uv, Ruff and ty in `.venv`.
Start Neovim with `uv run nvim mlc/training.py` so it finds `ruff server` and `ty server` on PATH.
Alternatively, run `source .venv/bin/activate` before launching your editor.

Run `uv run ruff check` and `uv run ty check` to check the Python code.
