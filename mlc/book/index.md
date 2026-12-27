# Compiling a training step

Train a network by hand, then build a compiler that generates gradients. Use your Chapter 0 OCaml code to check the programs you compile.

<Progress />

## Chapter 1 · Compiling gradients

Start with [1A · Evaluate a shared program](./1.md#1a) beside `mlc/scalar.ml`. Run `dune exec mlc/check.exe -- test 1A` from the PLTS root. The starter fails at the first unfinished operation.

| Sitting | Exercise | Evidence to keep |
| --- | --- | --- |
| 1 | [1A · Interpreter](./1.md#1a) | One graph evaluated with two bindings |
| 2 | [1B · Reverse mode](./1.md#1b) | Two contributions to one input |
| 3 | [1C · Simplification](./1.md#1c) | Node counts before and after rewriting |
| 4 | [1D · C emission](./1.md#1d) | A compiled step checked against 0C and [compiler snapshots](./1.md#snapshots) |

## Chapter 0 · Training by hand

Open `mlc/line.ml` beside [0A · Score a prediction](./0.md#0a). From the PLTS root:

```sh
opam install dune alcotest ppx_deriving
eval $(opam env)
dune exec mlc/check.exe -- test 0A
```

Use an existing OCaml switch or [set up opam](https://opam.ocaml.org/doc/Install.html) first. The shared branch contains your completed Chapter 0 implementation. Run `dune exec mlc/check.exe -- test 0` to check it independently of unfinished compiler labs.

| Sitting | Exercise | Evidence to keep |
| --- | --- | --- |
| 1 | [0A–0C · Fit a line](./0.md#0a) | Predicted and actual change in loss |
| 2 | [0D–0E · Backpropagate](./0.md#0d) | A derivation checked against finite differences |
| 3 | [0F · Learn XOR](./0.md#0f) | A training trace and a failed control |

Allow roughly 5–8 hours in total. After the defense, the next chapter will replace your handwritten derivatives with a compiler pass.

## How to use the book

1. Predict an output or a failure before you implement. Each numbered exercise has a check with the same ID. A bare digit selects a chapter. `dune exec mlc/check.exe -- list` lists the checks.
2. Keep the signatures at the lab boundary. Work in `mlc/`. Read the tests: they are examples of the contract, not the whole specification.
3. Do the experiments too. A single correct update doesn't establish that a model can learn. Save the run command, evidence and one counterexample in your notes.
4. Check off an exercise when you can explain it. Everyone with access to the shared reader sees the same marks. Return to the workbook to pick up at the first unchecked exercise. Ask questions by ID and keep notes alongside your code.

Read [How to defend a change](./review.md) before the first review. You can use an LLM to implement. You own the reasoning. Use libraries for tooling, external references and data loading, but write the compiler, kernels, gradients and optimizer yourself or with your coding assistant. Keep numerical libraries out of the execution path.

This is an independent adaptation of [Hotz's draft 10-411](https://10-411.com/) and [technical syllabus](https://gist.github.com/geohot/4768597d9dc536446ee2d5de1f29e89d). We move training forward and choose depth on one device over sharding and automated kernel search. The assignments and rules here are for self-study.
