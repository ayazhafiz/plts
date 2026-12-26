# Compiling a training step

Start with a line that misses three points. This chapter takes you from scoring those misses to training a two-layer network in OCaml. Keep your code: it will be the reference for the compiler you build next.

<Progress />

## Your first sitting

Open `mlc/line.ml` beside [0A · Score a prediction](./0.md#0a). From the PLTS root:

```sh
opam install dune alcotest
eval $(opam env)
dune exec mlc/check.exe -- test 0A
```

Use an existing OCaml switch or [set up opam](https://opam.ocaml.org/doc/Install.html) first. The starter should compile and fail at `0A: sum squared errors`. Replace one stub, rerun, and change the final argument to `0B`. Stop after **0C**. You don't need a GPU, a dataset or another lecture today.

## Chapter 0 · Training by hand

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
