# Compiling a training step

Read [Chapter 0](book/0.md) in the shared course reader or directly here on GitHub. Both use the Markdown in `mlc/book/` on `ml-compiler-course`. You only need to run the OCaml labs locally.

From the PLTS root on that branch, use an OCaml 4.14+ switch with Dune and Alcotest. The first check fails on purpose. Open [line.ml](line.ml) beside the chapter. Stop after 0C for the first sitting.

```sh
opam install dune alcotest
eval $(opam env)
dune exec mlc/check.exe -- test 0A
```

Use `-- list` instead of `-- test 0A` to see all IDs. Use `-- test 0` for the chapter. Unfinished work stays outside `dune runtest`. Implement 0A–0C in [line.ml](line.ml) and 0D–0F in [network.ml](network.ml).

Work directly on `ml-compiler-course`. Pull before editing, then commit and push your lab work for [office hours and design reviews](book/review.md). Use exercise IDs for questions. The reader shares one checklist per portal, separate from Git. A checkmark means you're ready to explain the exercise, not that you passed a test.

## Maintaining the reader

Edit the chapter in place. An exercise starts with `## 0A · Title` and has a matching Alcotest group. Keep IDs stable when clarifying a lesson. After pulling a book change, rebuild the shared reader from that revision with Node 22.14+ and npm:

```sh
npm --prefix mlc/book ci
npm --prefix mlc/book run build
```

Serve the build behind an access-controlled portal with `PORT=8080 python3 mlc/book/serve.py /path/to/progress.sqlite`. Use a persistent database outside the repository and the served directory. Anyone who can open the portal can read and update the same marks. `GET /progress` returns the exercise IDs and their checked states. Changes to OCaml alone need no rebuild.
