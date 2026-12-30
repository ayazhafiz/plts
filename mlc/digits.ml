(* The source program. Build expressions with Scalar and Tensor, not OCaml arrays.
   Slots are X, Y, W, b, V, c. The tests also use a miniature network. *)
type model = { batch : int; pixels : int; hidden : int; classes : int }

let mnist = { batch = 50; pixels = 784; hidden = 32; classes = 10 }
let lr = 0.05

let shapes { batch; pixels; hidden; classes } =
  [|
    [ batch; pixels ];
    [ batch; classes ];
    [ pixels; hidden ];
    [ 1; hidden ];
    [ hidden; classes ];
    [ 1; classes ];
  |]

let x = Scalar.input 0
let y = Scalar.input 1
let w = Scalar.input 2
let b = Scalar.input 3
let v = Scalar.input 4
let c = Scalar.input 5
let params = [ w; b; v; c ]

let scores (m : model) : Scalar.expr =
  let open Scalar in
  let open Tensor in
  let h = relu (add (matmul x w) (expand b [ m.batch; m.hidden ])) in
  let p = add (matmul h v) (expand c [ m.batch; m.classes ]) in
  p

(* 4B: take a score matrix and read the targets from y. *)
let loss (m : model) (p : Scalar.expr) : Scalar.expr =
  let open Scalar in
  let open Tensor in
  let errors = add p (mul y (expand (const (-1.)) [ m.batch; m.classes ])) in
  let errors_sq = mul errors errors in
  let error = sum_to errors_sq [] in
  mul (const @@ (0.5 /. float_of_int m.batch)) error

(* 4C: return the four new parameter expressions, in params order. *)
let update (m : model) ~(lr : float) (loss : Scalar.expr) : Scalar.expr list =
  let open Scalar in
  let open Tensor in
  let inputs = shapes m in
  let g = check inputs params in
  let grads = gradient inputs loss ~wrt:params in
  let neg_lr = const (-.lr) in
  let step param grad =
    add param (mul grad (expand neg_lr (g.shape param.id)))
  in
  List.map2 step params grads

let step model ~lr =
  let p = scores model in
  let l = loss model p in
  l :: p :: update model ~lr l

let graph model ~lr =
  let inputs = shapes model in
  let roots = step model ~lr in
  let expected =
    [] :: inputs.(1) :: List.map (fun p -> inputs.(p)) [ 2; 3; 4; 5 ]
  in
  let check roots =
    let g = Tensor.check inputs roots in
    if List.map (fun (e : Scalar.expr) -> g.shape e.id) roots <> expected then
      invalid_arg "expected scalar loss, scores, W', b', V', c'";
    g
  in
  ignore (check roots);
  check (Scalar.cse (Scalar.simplify roots))

let compile ?(schedule = Schedule.Base) model ~lr =
  Schedule.compile schedule (graph model ~lr)
