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

let dotprod u v = List.fold_left2 (fun a s o -> a + (s * o)) 0 u v

let offset (shape : shape) (coords : int list) : int =
  if List.length shape != List.length coords then invalid_arg "dims must match";
  List.iter2 (fun d c -> if c < 0 || c >= d then invalid_arg "OOB") shape coords;
  let stride = strides shape in
  dotprod stride coords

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

let broadcast_strides ~(small : shape) ~(large : shape) : int list =
  (* Suppose we have
     large ~ [3 x 2 x 5 x 4], strides = [40 x 20 x 4 x 1]
     small ~ [    2 x 1 x 4], strides = [      4 x 4 x 1]
     Note that we have no 4th dimension in strides, so the first becomes 0
     We no longer have 5 rows, we only have 1 row, so we actually don't want to
     move along rows anymore either, as each row should be duplicated for the 5
     in large.
     So the result is [0 x 4 x 0 x 1]
  *)
  let padding = List.length large - List.length small in
  let padded_small = List.init padding (fun _ -> 1) @ small in
  let strides = strides padded_small in
  List.map2
    (* drop singleton strides *)
    (fun dim_size s -> if dim_size = 1 then 0 else s)
    padded_small strides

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
  let large_strides = strides large in
  let small_strides = broadcast_strides ~small ~large in
  iter_coords large (fun coords ->
      let small_offset = dotprod small_strides coords in
      let large_offset = dotprod large_strides coords in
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
let gradient (inputs : shape array) (loss : expr) ~(wrt : expr list) : expr list
    =
  let checked = check inputs (loss :: wrt) in
  if checked.shape loss.id <> [] then invalid_arg "loss must be scalar";

  let zero id = expand (const 0.) (checked.shape id) in

  let pullback ~add_grad e dl_de =
    match e.op with
    | Relu x ->
        (* dL/dx = dL/de * de/dx; de/dx = d/dx ReLU(x) = Positive(x) *)
        add_grad x.id @@ mul dl_de (positive x)
    | Matmul (x, y) ->
        add_grad x.id @@ matmul dl_de (transpose y);
        add_grad y.id @@ matmul (transpose x) dl_de
    | Transpose x -> add_grad x.id @@ transpose dl_de
    | Positive _ -> () (* positive is effectively constant *)
    | Expand (x, _) -> add_grad x.id @@ sum_to dl_de (checked.shape x.id)
    | Sum_to (x, _) -> add_grad x.id @@ expand dl_de (checked.shape x.id)
    | Slot _ | Const _ | Add _ | Mul _ -> assert false
  in

  Scalar.reverse ~zero ~pullback loss ~wrt

(* 2F: slots X,Y,W,b,V,c. Return L, four gradients, four updated parameters. *)
let xor_step ~(lr : float) : expr list =
  let x = input 0 and y = input 1 in
  let w = input 2 and b = input 3 in
  let v = input 4 and c = input 5 in
  let shapes =
    [| [ 4; 2 ]; [ 4; 1 ]; [ 2; 8 ]; [ 1; 8 ]; [ 8; 1 ]; [ 1; 1 ] |]
  in
  let h = relu @@ add (matmul x w) (expand b [ 4; 8 ]) in
  let p = add (matmul h v) c in
  let y_shape = shapes.(1) in
  let error = add p (mul y (expand (const (-1.)) y_shape)) in
  let error_sum = mul (transpose error) error in
  let loss = mul (expand (const (-0.5)) y_shape) error_sum in
  let grads = gradient shapes loss ~wrt:[ w; b; v; c ] in
  let dw = List.nth grads 2 and db = List.nth grads 3 in
  let dv = List.nth grads 4 and dc = List.nth grads 5 in
  let lr = const lr in
  let w' = sub w (mul dw (expand lr shapes.(2))) in
  let b' = sub b (mul db (expand lr shapes.(3))) in
  let v' = sub v (mul dv (expand lr shapes.(4))) in
  let c' = sub c (mul dc (expand lr shapes.(5))) in
  [ loss; dw; db; w'; b'; v'; c' ]
