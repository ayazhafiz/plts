# Compiling a training step

**Offline CNN lab (2–3 hours).** From the PLTS root with your course switch active, run `mlc/run flight` before disconnecting. It builds the exercises, runs the previous model to verify native execution and cache MNIST, and creates `mlc/flight.md`. Open that file in your editor and write answers directly in it. It is ignored by Git and never overwritten. Keep `_build/mnist` until you land. No Node, web server or new Python packages required. Without data, every exercise through the synthetic training step still works.

[Chapter 5](book/5.md) schedules the same MNIST program. Start in [schedule.ml](schedule.ml) with `./mlc/run test 5A`. The original compiler stays available as `base`. After 5C, compare with `./mlc/run mnist bench --schedule greedy`. Use `c`, `asm` or `train` instead of `bench` to inspect or train. The later schedules are `tiled` and `blocked`.

After [Chapter 3](book/3.md), start [Chapter 4](book/4.md) with `./mlc/run mnist preview` and `./mlc/run test 4A`. The model lives in [digits.ml](digits.ml). Once you implement it, `./mlc/run mnist train` compiles a full step once and runs it across MNIST. Python 3 handles data and measurement; the generated C computes the updates.

Read [Chapter 0](book/0.md), [Chapter 1](book/1.md) or [Chapter 2](book/2.md) in the shared course reader or directly here on GitHub. The reader uses the Markdown in `mlc/book/` on `ml-compiler-course`. You only need to run the labs locally.

From the PLTS root, run `./mlc/run check 2B` with your lab ID to test the lab and compare every snapshot. For tests alone use `./mlc/run test 2B`. The Python 3 runner wraps the same Dune commands as the book. Run `./mlc/run --help` for examples.

For Chapter 2 open [tensor.ml](tensor.ml). Each lab prints observations after the test summary. 2B checks the [typed matrix snapshot](test/tensor/typed.mlc). 2F compares the interpreter and compiled C against Chapter 0. See the [XOR snapshot](test/tensor/xor.mlc) for all nine outputs.

From the PLTS root on that branch, use [opam](https://opam.ocaml.org/doc/Install.html) to set up the course. `setup` creates or upgrades the repository's local `_opam` switch to OCaml 5.5.2 and installs the lab dependencies and OCaml language server. Review opam's proposed changes if you already have a local switch. Other switches are unaffected. Chapter 6 uses `List.take`, available since OCaml 5.3.

```sh
./mlc/run setup
eval "$(opam env --switch=. --set-switch)"
./mlc/run test 1A
```

In a new shell, repeat the `eval` line before launching Neovim or running labs. Open [scalar.ml](scalar.ml) beside 1A. For 1D and the snapshots install `cc` (Clang or GCC); the checks compile and run your generated C99.

Use `./mlc/run list` to see all IDs, `./mlc/run test 1` for the scalar compiler labs, and `./mlc/run test 0` for your references in [line.ml](line.ml) and [network.ml](network.ml). Without a selector, `test` and `check` include unfinished labs.

Work directly on `ml-compiler-course`. Pull before editing, then commit and push your lab work for [office hours and design reviews](book/review.md). Use exercise IDs for questions. The reader shares one checklist per portal, separate from Git. A checkmark means you're ready to explain the exercise, not that you passed a test.

## Golden tests

Start with [sharing](test/sharing.mlc), [reverse mode](test/gradient.mlc) or [a training step](test/step.mlc). Each file contains source above its `>` lines, like `co_lc/test`. Edit the source and preview the result before refreshing it:

```sh
./mlc/run show mlc/test/sharing.mlc
./mlc/run snapshots
./mlc/run update mlc/test/sharing.mlc
git diff -- mlc/test/sharing.mlc
```

Omit filenames to operate on every `.mlc` under `mlc/test`, including tensor fixtures. Only `update` writes files. Review the diff before accepting a new baseline. Add a case by copying a file or starting with just the source and at least one `# +… -print` directive. For stdin use `dune exec mlc/golden.exe`.

`input` declares a symbolic slot and gives it a value for evaluation. `let` binds a name to arithmetic (`+`, `-`, `*`, parentheses, signed decimal literals) or to the results of `grad loss wrt x, y`. Names are defined once. `return` lists outputs in order, including repeats.

For tensors, `input x [2,2] = [1,2,3,4]` supplies a flat row-major buffer. Omit `= [...]` for shape-only examples without `+eval`. Use `@` for matrix multiplication and `*` for elementwise multiplication. `relu(x)`, `positive(x)`, `transpose(x)`, `expand(x, [2,3])` and `sum_to(x, [])` build the corresponding tensor nodes. Broadcast constants explicitly, including the minus sign in a tensor subtraction.

Choose `counts` for the operation counts by pass, `ir` for the graph after differentiation, `shapes` for its typed form, `simplify` for local rewrites, `cse` for shared computations, `c` for C99, and `eval` for the three interpreter results and an actual compiled run. Directives select what to display, not which optimizations run. Inspect numerical changes before accepting a diff: OCaml uses binary64 and C uses binary32. The reference C emitter uses one stack array per temporary, so keep examples small.

## Inspect locals without editing the lab

Copy a file and line from the failure trace. Add the names you want to see:

```sh
./mlc/run dbg 2D 0 tensor.ml:141 src_shape dst_shape i j
./mlc/run dbg 2D 0 tensor.ml:141 src_shape dst_shape i j -n 4
```

The first command stops on the first visit. The second stops on the fourth. `ocamldebug` uses the bytecode build's inferred types, including records and variants. It can stop only at executable positions, so check the printed line. The command exits after printing; use `./mlc/run test 2D 0` to run the full case.

## Inline debugging

Put a statement inside the loop and run `./mlc/run test 2D 0 -v`:

```ocaml
[%dbg src_shape, dst_shape, i, j, proj [i; j]];
```

Each visit prints the file, line, expression and value to stderr, then continues. Each expression runs once, left to right. The statement returns `unit`. `Batteries.dump` guesses from the runtime representation: it loses field and constructor names, can confuse tuples with lists, and should not be used on cycles. For exact names use the debugger above or a typed printer.

`Scalar.dbg` prints its argument and returns it unchanged. Inside `scalar.ml`:

```ocaml
type state = Pending | Ready of int [@@deriving show]
let state = Ready 3 |> dbg show_state
let ids = [1; 2] |> dbg [%show: int list]
```

Use `dbg show_expr` for small expressions. It prints both operands recursively, even when they share a definition.

## Maintaining the reader

Edit the chapter in place. An exercise starts with `## 0A · Title` and has a matching Alcotest group. Keep IDs stable when clarifying a lesson. After pulling a book change, rebuild the shared reader from that revision with Node 22.14+ and npm:

```sh
npm --prefix mlc/book ci
npm --prefix mlc/book run build
```

Serve the build behind an access-controlled portal with `PORT=8080 python3 mlc/book/serve.py /path/to/progress.sqlite`. Use a persistent database outside the repository and the served directory. Anyone who can open the portal can read and update the same marks and written answers. `GET /progress` and `GET /answers` return each by exercise ID. Restart the reader when adding or removing required questions. Changes to OCaml alone need no rebuild.
