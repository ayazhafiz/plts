# Compiling a training step

Read [Chapter 0](book/0.md), [Chapter 1](book/1.md) or [Chapter 2](book/2.md) in the shared course reader or directly here on GitHub. The reader uses the Markdown in `mlc/book/` on `ml-compiler-course`. You only need to run the labs locally.

For Chapter 2 open [tensor.ml](tensor.ml) and run `dune exec mlc/check.exe -- test 2B` with your lab ID. Each lab prints observations after the test summary. 2B automatically checks the [typed matrix snapshot](test/tensor/typed.mlc). C emission and `+eval` still require scalar programs.

From the PLTS root on that branch, use an OCaml 4.14+ switch with Dune and Alcotest. Open [scalar.ml](scalar.ml) beside 1A. For 1D and the snapshots install `cc` (Clang or GCC); the checks compile and run your generated C99.

```sh
opam install dune alcotest ppx_deriving
eval $(opam env)
dune exec mlc/check.exe -- test 1A
```

Use `-- list` to see all IDs, `-- test 1` for the compiler labs, and `-- test 0` for your references in [line.ml](line.ml) and [network.ml](network.ml). Unfinished work stays outside `dune runtest`.

Work directly on `ml-compiler-course`. Pull before editing, then commit and push your lab work for [office hours and design reviews](book/review.md). Use exercise IDs for questions. The reader shares one checklist per portal, separate from Git. A checkmark means you're ready to explain the exercise, not that you passed a test.

## Golden tests

Start with [sharing](test/sharing.mlc), [reverse mode](test/gradient.mlc) or [a training step](test/step.mlc). Each file contains source above its `>` lines, like `co_lc/test`. Edit the source and preview the result before refreshing it:

```sh
dune exec mlc/golden.exe -- mlc/test/sharing.mlc
dune runtest mlc
dune exec mlc/golden.exe -- -i mlc/test/sharing.mlc
git diff -- mlc/test/sharing.mlc
```

`dune runtest mlc` checks every `mlc/test/*.mlc` without rewriting it. Add a case by copying a file or starting with just the source and at least one `# +… -print` directive. The runner also reads stdin without a filename. Only `-i` writes files.

`input` declares a symbolic slot and gives it a value for evaluation. `let` binds a name to arithmetic (`+`, `-`, `*`, parentheses, signed decimal literals) or to the results of `grad loss wrt x, y`. Names are defined once. `return` lists outputs in order, including repeats.

Choose `ir` for the graph after differentiation, `simplify` for local rewrites, `cse` for shared computations, `c` for C99, and `eval` for the three interpreter results and an actual compiled run. Directives select what to display, not which optimizations run. Inspect numerical changes before accepting a diff: OCaml uses binary64 and C uses binary32.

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

Serve the build behind an access-controlled portal with `PORT=8080 python3 mlc/book/serve.py /path/to/progress.sqlite`. Use a persistent database outside the repository and the served directory. Anyone who can open the portal can read and update the same marks and written answers. `GET /progress` and `GET /answers` return each by exercise ID. Restart the reader when adding or removing required questions. Changes to OCaml alone need no rebuild.
