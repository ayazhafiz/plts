# Compiling a training step

Train a network by hand, then build a compiler that generates gradients. Use your Chapter 0 OCaml code to check the programs you compile.

<Progress />

## Chapter 7 · From views to convolution

**Two hours offline?** Run `mlc/run flight` before disconnecting. Open `mlc/flight.md` in your editor. The [CNN route](./7.md#7e) goes from 7E to 7G, then 7F and 7H. It uses the compiler through 7B52. Leave the symbolic migration, padding and batched products for later.

[Follow a pixel through four patches](./7.md). Train a convolutional digit classifier with the same compiler. Start in `mlc/movement.ml` with `mlc/run test 7A 0`.

| Lab | Question |
| --- | --- |
| [7A · Permute](./7.md#7a) | What changes when a channel becomes the first axis? |
| [7B · Reshape](./7.md#7b) | How do we turn a feature map into a classifier row? |
| [7B2 · Index expressions](./7.md#7b2) | What can a stride fail to express? |
| [7B3 · Compose views](./7.md#7b3) | Which pixel does the consumer need? |
| [7B4 · Prove bounds](./7.md#7b4) | When can we erase a remainder? |
| [7B51 · Substitute](./7.md#7b51) | What happens to a load when we split a loop? |
| [7B52 · Estimate movement](./7.md#7b52) | Which axis has a predictable step? |
| [7B53 · Track reductions](./7.md#7b53) | Does a constant address imply a reduction? |
| [7B54 · One layout](./7.md#7b54) | Can every kernel use symbolic addresses? |
| [7B5 · Measure](./7.md#7b5) | Does avoiding a copy help on your CPU? |
| [7C · Slice and pad](./7.md#7c) | What if a requested pixel has no address? |
| [7D · Batched products](./7.md#7d) | Which matrices meet, and which axes disappear? |
| [7E · Windows](./7.md#7e) | How can nine pixels appear in sixteen places? |
| [7F · Pullbacks](./7.md#7f) | Where do overlapping gradients go? |
| [7G · Convolution](./7.md#7g) | Can an ordinary matrix product apply a filter? |
| [7H · Train](./7.md#7h) | Can a shared filter learn to read digits? |

## Chapter 6 · Autotuning

[Run a new tile before writing any code](./6.md). Can a compiler discover a faster schedule on your machine? Implement the search in `mlc/tune.ml`.

| Lab | Decision |
| --- | --- |
| [6A · Candidates](./6.md#6a) | Which tile shapes are worth compiling? |
| [6B · Grid search](./6.md#6b) | Which correct program ran fastest? |
| [6C · Beam search](./6.md#6c) | Which programs can we afford to skip? |
| [6D · Generic search](./6.md#6d) | When do two paths reach the same program? |
| [6E · Outlining](./6.md#6e) | How do we run one kernel without its producers? |
| [6F · Local search](./6.md#6f) | Which schedule wins for each matrix product? |
| [6G · Composition](./6.md#6g) | Do five local winners make a faster training step? |
| [6H · Context](./6.md#6h) | Which choices survive a full-step benchmark? |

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

Open `mlc/line.ml` beside [0A · Score a prediction](./0.md#0a). [Set up opam](https://opam.ocaml.org/doc/Install.html) first. From the PLTS root, run `setup` once to create or upgrade the local OCaml switch. Run the `eval` line in each new shell before starting your editor or the labs.

```sh
./mlc/run setup
eval "$(opam env --switch=. --set-switch)"
dune exec mlc/check.exe -- test 0A
```

The shared branch contains your completed Chapter 0 implementation. Run `dune exec mlc/check.exe -- test 0` to check it independently of unfinished compiler labs.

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

## Coverage roadmap

This independent course follows [Hotz's draft 10-411 schedule](https://10-411.com/#course) and uses the [technical syllabus](https://gist.github.com/geohot/4768597d9dc536446ee2d5de1f29e89d) for operation details. We moved training forward so we can test each optimization on the same model. The rows below track topics, not assignment equivalence. Only the linked chapters are available so far.

| 10-411 weeks | What we can run today | What we'll build or investigate next |
| --- | --- | --- |
| 1–2 · Graphs and memory | [Rewrites and CSE](./1.md), [shapes and bounds](./2.md), [buffers](./3.md) | Compare hash-consing with CSE. Add scoped calls, symbolic indexing, dtypes and explicit ordering of loads and stores. |
| 3–5 · Lowering and movement | [C loops, matrix products, reductions, views and fusion](./3.md) | [Derive convolution from movement operations](./7.md). Compare fusion with staging a temporary. |
| 6 · Models | [Tensor gradients](./2.md#2e) and [MNIST training](./4.md) | Add detach, file-backed weights and numerical primitives. Check ResNet and language model inference against reference outputs. |
| 7 · CPU parallelism | [Register blocking](./5.md#5f) and [tile search](./6.md) | Assign independent tiles to CPU threads. |
| 8 · GPU kernels | Planned | Generate CUDA or HIP, map global and local axes, synchronize shared memory, then study tensor cores and FlashAttention. |
| 9 · Sharding | Planned | Split a training step across devices. Check the combined gradients against one device and measure communication. |
| 10 · Verification | Planned | Prove a schedule rewrite preserves addresses and reduction order. Find a counterexample when a precondition is removed. |
| 11 · LLM optimization | Planned | Compare model-proposed kernels with our autotuner under the same correctness tests and timing budget. |
| 12–14 · Project | Planned | Reproduce a paper or target new hardware. Publish the experiment, baseline and limitations. |

GPU and multi-device performance require suitable hardware. Keep simulated correctness checks separate from hardware measurements.
