# Compiling a training step

Train a network by hand, then build a compiler that generates gradients. Use your Chapter 0 OCaml code to check the programs you compile.

<Progress />

## Chapter 5 · Scheduling

[Follow a single multiply through three loop orders](./5.md). Keep the Chapter 4 model fixed. Write the scheduling passes in `mlc/schedule.ml` and measure the native result on your CPU.

| Lab | What you'll learn |
| --- | --- |
| [5A · Permute](./5.md#5a) | How to change execution order without moving data |
| [5B · Legality](./5.md#5b) | Which additions must stay in order? |
| [5C · Choose an order](./5.md#5c) | How to rank legal schedules using strides |
| [5D · Measure](./5.md#5d) | How to compare machine code and throughput |
| [5E · Tile](./5.md#5e) | How to reuse inputs across a rectangle of outputs |
| [5F · Register blocking](./5.md#5f) | How to keep partial sums close to the arithmetic |

## Chapter 4 · Training on MNIST

[Start with three real digits](./4.md). Write the model once in `mlc/digits.ml`. We'll use that same program to compare compiler changes. Run `./mlc/run mnist preview` from the PLTS root.

| Lab | What you'll learn |
| --- | --- |
| [4A · Scores](./4.md#4a) | How 784 pixels become a choice between ten digits |
| [4B · Loss](./4.md#4b) | Why two equally accurate predictions can train differently |
| [4C · Updates](./4.md#4c) | How to tell whether the compiled network can learn one batch |
| [4D · Baseline](./4.md#4d) | How to measure generalization and native throughput separately |
| [4E · Read MNIST](./4.md#4e) | How do two binary files describe one dataset? |
| [4F · Build a batch](./4.md#4f) | Which bytes become which rows of X and Y? |
| [4G · Run an epoch](./4.md#4g) | Which weights does the next batch see? |
| [4H · Train and validate](./4.md#4h) | Can your own loop reproduce the baseline? |

## Chapter 3 · Loops and storage

[Follow one hidden activation](./3.md) from prediction to backpropagation. Open `mlc/loops.ml` and run `./mlc/run test 3A` from the PLTS root.

| Lab | Decision |
| --- | --- |
| [3A · Lifetimes](./3.md#3a) | When can we overwrite a value? |
| [3B · Views](./3.md#3b) | Which arrays can we avoid copying? |
| [3C · Loop IR](./3.md#3c) | What does one iteration compute? |
| [3D · C generation](./3.md#3d) | How does your IR become executable code? |
| [3E · Reductions](./3.md#3e) | When is a partial result ready? |
| [3F · Fusion](./3.md#3f) | Which loops can run together? |
| [3G · Allocation](./3.md#3g) | Which XOR temporaries can share storage? |

## Chapter 2 · Tensor programs

Read [why a matrix product needs one node](./2.md), then open `mlc/tensor.ml`. Your Chapter 1 graph now represents whole arrays. The goal is to generate the gradients you wrote by hand in 0E.

| Sitting | Exercise | Evidence to keep |
| --- | --- | --- |
| 1 | [2A · Storage](./2.md#2a) | A coordinate that aliases a valid address by mistake |
| 2 | [2B · Shape checking](./2.md#2b) | One graph checked at two batch sizes |
| 3 | [2C · Execution](./2.md#2c) | A rectangular product and its transpose |
| 4 | [2D · Broadcasting](./2.md#2d) | The reads that contribute to one bias gradient |
| 5 | [2E · Differentiation](./2.md#2e) | A generated derivative with the right shape and value |
| 6 | [2F · XOR](./2.md#2f) | Two optimized steps compared to Chapter 0 |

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
opam install dune alcotest ppx_deriving ppxlib batteries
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
