open Scalar

type shape = int list [@@deriving show]
type buffer = float array

let matmul a b = reify (Matmul (a, b))
let transpose a = reify (Transpose a)
let relu a = reify (Relu a)
let positive a = reify (Positive a)
let expand a dst = reify (Expand (a, dst))
let sum_to a dst = reify (Sum_to (a, dst))

(* 2A: contiguous, row-major storage. [] is a scalar. *)
let checked_product size d =
  if d <= 0 then invalid_arg "nonpositive dimension";
  if size > max_int / d then invalid_arg "tensor size overflow";
  size * d

let numel (shape : shape) : int = List.fold_left checked_product 1 shape

let strides (shape : shape) : int list =
  let step (size, acc) d = (checked_product size d, size :: acc) in
  snd (List.fold_left step (1, []) (List.rev shape))

let offset (shape : shape) (coords : int list) : int =
  if List.length shape != List.length coords then invalid_arg "dims must match";
  List.iter2 (fun d c -> if c < 0 || c >= d then invalid_arg "OOB") shape coords;
  let stride = strides shape in
  List.fold_left2 (fun a s o -> a + (s * o)) 0 stride coords

(* 2B: operands have already been checked. Add Expand and Sum_to in 2D. *)
let infer (inputs : shape array) (e : shape op) : shape =
  let error reason =
    invalid_arg (Format.asprintf "%a: %s" (pp_op pp_shape) e reason)
  in
  let dst =
    match e with
    | Slot i ->
        if i < 0 || i >= Array.length inputs then
          error (Printf.sprintf "unbound slot; input count: %d" (Array.length inputs));
        inputs.(i)
    | Const _ -> []
    | Add (m, n) | Mul (m, n) ->
        if m <> n then error "pointwise operands must have identical shapes";
        m
    | Matmul ([ i; j ], [ j'; k ]) ->
        if j <> j' then
          error (Printf.sprintf "left columns (%d) must equal right rows (%d)" j j');
        [ i; k ]
    | Matmul _ -> error "expected two rank-2 matrices"
    | Transpose [ i; j ] -> [ j; i ]
    | Transpose _ -> error "expected a rank-2 matrix"
    | Relu m | Positive m -> m
    | Expand (_, _) | Sum_to (_, _) -> failwith "todo"
  in
  (try ignore (numel dst) with Invalid_argument reason ->
    error (Printf.sprintf "invalid result %s: %s" (show_shape dst) reason));
  dst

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
