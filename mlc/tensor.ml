open Scalar

type shape = int list
type buffer = float array

let matmul a b = reify (Matmul (a, b))
let transpose a = reify (Transpose a)
let relu a = reify (Relu a)
let positive a = reify (Positive a)
let expand a dst = reify (Expand (a, dst))
let sum_to a dst = reify (Sum_to (a, dst))

(* 2A: contiguous, row-major storage. [] is a scalar. *)
let check_shape shape =
  List.iter
    (fun d ->
      if d < 1 || d == max_int then raise @@ Invalid_argument "bad shape")
    shape

let numel (shape : shape) : int =
  check_shape shape;
  List.fold_left ( * ) 1 shape

let strides (shape : shape) : int list =
  check_shape shape;
  List.rev shape
  |> List.fold_left (fun s d -> (List.hd s * d) :: s) [ 1 ]
  |> List.tl

let offset (shape : shape) (coords : int list) : int =
  check_shape shape;
  if List.length shape != List.length coords then
    raise (Invalid_argument "dims must match");
  List.iter2
    (fun d c -> if c < 0 || c >= d then raise (Invalid_argument "OOB"))
    shape coords;
  let stride = strides shape in
  List.fold_left2 (fun a s o -> a + (s * o)) 0 stride coords

(* 2B: operands have already been checked. Add Expand and Sum_to in 2D. *)
let infer (_inputs : shape array) (_ : shape op) : shape = failwith "2B: infer"

type checked = { roots : expr list; shape : tag -> shape }

let annotate roots apply =
  let table = Hashtbl.create 16 in
  let lookup = Hashtbl.find table in
  List.iter
    (fun e ->
      let args = map_op (fun x -> lookup x.id) e.op in
      Hashtbl.add table e.id (apply e.id args))
    (List.rev (reverse_topo roots));
  lookup

let check inputs roots =
  let shape = annotate roots (fun _ -> infer inputs) in
  { roots; shape }

(* 2C–D: return the flat output of one node. Read input buffers only. *)
let execute (_bindings : buffer array) (_dst : shape) (_ : (shape * buffer) op)
    : buffer =
  failwith "2C: execute"

let eval bindings { roots; shape } =
  let value =
    annotate roots (fun id args ->
        let dst = shape id in
        (dst, execute bindings dst args))
  in
  List.map (fun e -> snd (value e.id)) roots

(* 2E: return raw expressions. The caller checks the new graph. *)
let gradient (_inputs : shape array) (_loss : expr) ~(wrt : expr list) :
    expr list =
  ignore wrt;
  failwith "2E: tensor pullbacks"

(* 2F: slots X,Y,W,b,V,c. Return L, four gradients, four updated parameters. *)
let xor_step ~lr:(_ : float) : expr list = failwith "2F: build one XOR step"
