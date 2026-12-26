# Compiling a training step

[Open the workbook](book/index.md) or run the searchable reader from the PLTS root with Node 22.14+ and npm. It prints the local address, renders math, remembers completed exercises in this browser and reloads when you edit Markdown. It does not require the Gatsby site or a deployment.

```sh
npm --prefix mlc/book ci
npm --prefix mlc/book run dev
```

In another terminal, use an OCaml 4.14+ switch with Dune and Alcotest. The first check fails on purpose. Open [line.ml](line.ml) beside [chapter 0](book/0.md). Stop after 0C for the first sitting.

```sh
opam install dune alcotest
eval $(opam env)
dune exec mlc/check.exe -- test 0A
```

Use `-- list` instead of `-- test 0A` to see all IDs. Use `-- test 0` for the chapter. Unfinished work stays outside `dune runtest`. Implement 0A–0C in [line.ml](line.ml) and 0D–0F in [network.ml](network.ml).

Keep `ml-compiler-course` as the upstream course branch. For independent work, branch from it locally (`git switch -c my-mlc`) and commit your implementation there. To bring in textbook changes, fetch and merge `origin/ml-compiler-course` on your implementation branch. Share a diff or accessible commit for [office hours and design reviews](book/review.md).

The Markdown in `book/` is the textbook. An exercise starts with `## 0A · Title` and has a matching Alcotest group. Keep IDs stable when clarifying a lesson. Run `npm --prefix mlc/book run build` to check links and produce the static site in `mlc/book/.vitepress/dist`.
