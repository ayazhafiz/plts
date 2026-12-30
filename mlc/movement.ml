(* Chapter 7. These are the public entry points, not a second graph IR.
   Extend Scalar.op, Tensor and Loops as needed. See book/7.md. *)
open Scalar
open Tensor

let permute (e : expr) (perms : int list) : expr =
  if List.sort compare perms <> List.init (List.length perms) Fun.id then
    invalid_arg "bad permutation";
  reify @@ Permute (e, perms)

let reshape (_ : expr) (_ : shape) : expr = failwith "7B: reshape"
let slice (_ : expr) (_ : (int * int) list) : expr = failwith "7C: slice"
let pad (_ : expr) (_ : (int * int) list) : expr = failwith "7C: pad"
let reduce (_ : expr) ~axes:(_ : int list) : expr = failwith "7D: reduce"
let batched_matmul (_ : expr) (_ : expr) : expr = failwith "7D: batched_matmul"

let windows (_ : expr) ~kernel:(_ : int * int) ~stride:(_ : int) : expr =
  failwith "7E: windows"

(* 7F extends Tensor.gradient directly. 7G builds an ordinary graph. *)
let conv2d ~image:(_ : shape) ~filter:(_ : shape) ~stride:(_ : int) (_ : expr)
    (_ : expr) : expr =
  failwith "7G: conv2d"

(* 7H: the harness owns the input slots, SGD and training loop. *)
let model = Digits.{ mnist with batch = 10; hidden = 4 }
let filter = [ 3; 3; 1; model.hidden ]
let features = 13 * 13 * model.hidden

let inputs =
  let shapes = Digits.shapes model in
  shapes.(2) <- filter;
  shapes.(4) <- [ features; model.classes ];
  shapes

let scores () : expr = failwith "7H: scores"

let graph ~lr =
  Digits.training_step model inputs ~lr (scores ())
  |> Digits.checked_graph inputs
