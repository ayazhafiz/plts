# Compiling a training step

Read [Chapter 0](book/0.md) or [Chapter 1](book/1.md) in the shared course reader or directly here on GitHub. Both use the Markdown in `mlc/book/` on `ml-compiler-course`. You only need to run the labs locally.

From the PLTS root on that branch, use an OCaml 4.14+ switch with Dune and Alcotest. Open [scalar.ml](scalar.ml) beside 1A. Its first check fails on purpose. For 1D install `cc` (Clang or GCC); the check compiles and runs your generated C99.

```sh
opam install dune alcotest ppx_deriving
eval $(opam env)
dune exec mlc/check.exe -- test 1A
```

Use `-- list` to see all IDs, `-- test 1` for the compiler labs, and `-- test 0` for your references in [line.ml](line.ml) and [network.ml](network.ml). Unfinished work stays outside `dune runtest`.

Work directly on `ml-compiler-course`. Pull before editing, then commit and push your lab work for [office hours and design reviews](book/review.md). Use exercise IDs for questions. The reader shares one checklist per portal, separate from Git. A checkmark means you're ready to explain the exercise, not that you passed a test.

## Inline debugging

Use `--verbose` to see stderr during a test: `dune exec mlc/check.exe -- test 1B 0 --verbose`.
`Scalar.dbg` prints its argument and returns it unchanged. Inside `scalar.ml`:

```ocaml
type state = Pending | Ready of int [@@deriving show]
let state = Ready 3 |> dbg show_state
let ids = [1; 2] |> dbg [%show: int list]
```

Use `dbg show_expr` for small expressions. It prints both operands recursively, even when they share a definition. For large graphs use `List.iter Debug.node nodes` to print just the immediate operand IDs in your traversal order.

## Maintaining the reader

Edit the chapter in place. An exercise starts with `## 0A · Title` and has a matching Alcotest group. Keep IDs stable when clarifying a lesson. After pulling a book change, rebuild the shared reader from that revision with Node 22.14+ and npm:

```sh
npm --prefix mlc/book ci
npm --prefix mlc/book run build
```

Serve the build behind an access-controlled portal with `PORT=8080 python3 mlc/book/serve.py /path/to/progress.sqlite`. Use a persistent database outside the repository and the served directory. Anyone who can open the portal can read and update the same marks. `GET /progress` returns the exercise IDs and their checked states. Changes to OCaml alone need no rebuild.
