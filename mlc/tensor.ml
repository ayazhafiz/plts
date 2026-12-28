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

let can_expand src dst =
  let rec walk = function
    | [], _ -> true
    | _, [] -> false
    | 1 :: src', _ :: dst' -> walk (src', dst')
    | s :: src', d :: dst' -> s = d && walk (src', dst')
  in
  walk (List.rev src, List.rev dst)

(* 2B: operands have already been checked. Add Expand and Sum_to in 2D. *)
let infer_op (inputs : shape array) (e : shape op) : shape =
  let error reason =
    invalid_arg (Format.asprintf "%a: %s" (pp_op pp_shape) e reason)
  in
  let dst =
    match e with
    | Slot i ->
        if i < 0 || i >= Array.length inputs then
          error
            (Printf.sprintf "unbound slot; input count: %d"
               (Array.length inputs));
        inputs.(i)
    | Const _ -> []
    | Add (m, n) | Mul (m, n) ->
        if m <> n then error "pointwise operands must have identical shapes";
        m
    | Matmul ([ i; j ], [ j'; k ]) ->
        if j <> j' then
          error
            (Printf.sprintf "left columns (%d) must equal right rows (%d)" j j');
        [ i; k ]
    | Matmul _ -> error "expected two rank-2 matrices"
    | Transpose [ i; j ] -> [ j; i ]
    | Transpose _ -> error "expected a rank-2 matrix"
    | Relu m | Positive m -> m
    | Expand (src, dst) ->
        if not (can_expand src dst) then invalid_arg "cannot expand";
        dst
    | Sum_to (src, dst) ->
        if not (can_expand dst src) then invalid_arg "cannot expand";
        dst
  in
  (try ignore (numel dst)
   with Invalid_argument reason ->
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
  let shape = annotate roots (fun _ -> infer_op inputs) in
  { roots; shape }

(* 2C–D: return the flat output of one node. Read input buffers only. *)

(** returns a function mapping destination coordinates, e.g. (i, j, k) to source
    coordinates, e.g. (j, 0) *)
let project shape =
  let rec walk = function
    | [], _ -> []
    | d :: shape, c :: coords ->
        (* broadcasting *)
        let c' = if d = 1 then 0 else c in
        c' :: walk (shape, coords)
    | _ :: _, [] ->
        failwith
          "target shape to project into cannot be larger than source \
           coordinates"
  in
  fun coords -> walk (List.rev shape, List.rev coords) |> List.rev

type coords = int list

let iter_coords (shape : shape) (f : coords -> unit) : unit =
  let rec go shape coords =
    match shape with
    | [] -> f coords
    | d :: shape' ->
        for c = 0 to d - 1 do
          go shape' (coords @ [ c ])
        done
  in
  go shape []

type broadcaster = int -> int -> unit

let iter_broadcast ~(small : shape) ~(large : shape) (f : broadcaster) : unit =
  let proj = project small in
  iter_coords large (fun large_coords ->
      let small_coords = proj large_coords in
      let small_offset = offset small small_coords in
      let large_offset = offset large large_coords in
      f small_offset large_offset)

let eval_op (bindings : buffer array) (dst : shape) (op : (shape * buffer) op) :
    buffer =
  match op with
  | Slot i ->
      let r = bindings.(i) in
      if Array.length r <> numel dst then invalid_arg "input not valid" else r
  | Const n -> [| n |]
  | Add ((_, a), (_, b)) -> Array.map2 ( +. ) a b
  | Mul ((_, a), (_, b)) -> Array.map2 ( *. ) a b
  | Matmul ((([ m; n ] as asrc), a), (([ _; o ] as bsrc), b)) ->
      let r = Array.make (m * o) 0. in
      for i = 0 to m - 1 do
        for k = 0 to o - 1 do
          for j = 0 to n - 1 do
            let cur = r.(offset dst [ i; k ]) in
            r.(offset dst [ i; k ]) <-
              cur +. (a.(offset asrc [ i; j ]) *. b.(offset bsrc [ j; k ]))
          done
        done
      done;
      r
  | Matmul _ -> invalid_arg "Matmul is 2D"
  | Transpose (([ m; n ] as src), a) ->
      (* [1 2 3; 4 5 6] -> [1 4; 2 5; 3 6] *)
      let r = Array.make (m * n) 0. in
      for i = 0 to m - 1 do
        for j = 0 to n - 1 do
          r.(offset dst [ j; i ]) <- a.(offset src [ i; j ])
        done
      done;
      r
  | Transpose _ -> invalid_arg "Transpose is 2D"
  | Relu (_, a) -> Array.map (fun n -> if n < 0. then 0. else n) a
  | Positive (_, a) -> Array.map (fun n -> if n <= 0. then 0. else 1.) a
  | Expand ((src_shape, src_buf), dst_shape) ->
      let r = Array.make (numel dst_shape) 0. in
      iter_broadcast ~small:src_shape ~large:dst_shape (fun src_i dst_i ->
          r.(dst_i) <- src_buf.(src_i));
      r
  | Sum_to ((src_shape, src_buf), dst_shape) ->
      let r = Array.make (numel dst_shape) 0. in
      iter_broadcast ~small:dst_shape ~large:src_shape (fun dst_i src_i ->
          r.(dst_i) <- r.(dst_i) +. src_buf.(src_i));
      r

let eval bindings { roots; shape } =
  let value =
    annotate roots (fun id args ->
        let dst = shape id in
        (dst, eval_op bindings dst args))
  in
  List.map (fun e -> snd (value e.id)) roots

(* 2E: return raw expressions. The caller checks the new graph. *)
let gradient (_inputs : shape array) (_loss : expr) ~(wrt : expr list) :
    expr list =
  ignore wrt;
  failwith "2E: tensor pullbacks"

(* 2F: slots X,Y,W,b,V,c. Return L, four gradients, four updated parameters. *)
let xor_step ~lr:(_ : float) : expr list = failwith "2F: build one XOR step"
