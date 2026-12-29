open Loops

(* 5A. order[new position] = old axis. This is a mechanical rewrite; 5B
   decides whether the new traversal preserves the arithmetic. *)

module IntSet = Set.Make (struct
  type t = int

  let compare = compare
end)

let permute (k : kernel) (order : int list) : kernel =
  let permute_list a =
    if List.length a <> List.length order then invalid_arg "wrong length";
    if List.exists (fun i -> i < 0) order then invalid_arg "negatives";
    if List.exists (fun i -> i >= List.length a) order then invalid_arg "OOB";
    if IntSet.cardinal (IntSet.of_list order) <> List.length order then
      invalid_arg "duplicates";
    List.map (List.nth a) order
  in
  let permute_view (v : view) = { v with strides = permute_list v.strides } in
  let rec permute_expr e =
    match e with
    | Load v -> Load (permute_view v)
    | Const f -> Const f
    | Add (m, n) -> Add (permute_expr m, permute_expr n)
    | Mul (m, n) -> Mul (permute_expr m, permute_expr n)
    | Relu m -> Relu (permute_expr m)
    | Positive m -> Positive (permute_expr m)
  in
  let iter_axes = permute_list k.iter_axes in
  { k with dst = permute_view k.dst; iter_axes; expr = permute_expr k.expr }

(* 5B. Assume a valid permutation. Keep the order of reduction axes. *)
let legal (k : kernel) (order : int list) : bool =
  (* A schedule is legal if we don't permute any axes that are accumulators. Why?
     Consider X ~ [2; 3] = [a b c d e f], Sum_to C ~ []
     iter_axes = [2; 3]
     X strides = [3; 1]
     C strides = [0_1; 0_2]

     for (i = 0; i < 2; ++i) for (j = 0; j < 3; ++i) c[0] += x[i*3 + j]
     => c[0] = a + b + c + d + e + f

     if we instead use
     iter_axes = [3; 2]
     X strides = [1; 3]
     C strides = [0_2; 0_1]

     for (i = 0; i < 3; ++i) for (j = 0; j < 2; ++j) c[0] += x[i + j*3]
     => c[0] = a + d + b + e + c + f

     We cannot do this, because the order of FP additions has changed, which can
     lead to a different result.
     Note that the way to avoid this is to avoid changing the relative order of
     the axes that accumulate. So we must keep the relative order (0_1, 0_2).
   *)
  match k.mode with
  | Store -> true (* overwrites always ok *)
  | Accumulate ->
      let strides = k.dst.strides in
      let req_order =
        List.filter_map
          (fun (i, n) -> if n == 0 then Some i else None)
          (List.combine (List.init (List.length strides) Fun.id) strides)
      in
      let proposed_order =
        List.filter_map
          (fun i -> if List.nth strides i = 0 then Some i else None)
          order
      in
      req_order = proposed_order

(* 5C. Return (movement in elements, reduction penalty). Return the chosen
   order outermost first. On a tie put the larger original index inside. *)
let cost (_k : kernel) (_axis : int) : int * int = failwith "5C: cost"
let order (_k : kernel) : int list = failwith "5C: order"

(* 5D is a measurement lab. 5E: split one axis exactly, then tile an
   eligible [i;j;k] product into [io;jo;k;ii;jj] with a 2 x 4 output tile. *)
let split (_k : kernel) ~axis:(_ : int) ~factor:(_ : int) : kernel =
  failwith "5E: split"

let tile (_k : kernel) : kernel = failwith "5E: tile"

(* 5F. Return the C body for one tiled product, including initialization
   and final stores. base maps a view's tag to its allocated C array name. *)
let emit_block ~base:(_ : Scalar.tag -> string) (_k : kernel) : string =
  failwith "5F: emit_block"

(* Driver supplied by the workbook. Keep the baseline independent of all labs. *)
type strategy = Base | Greedy | Tiled | Blocked

let transform strategy k =
  match (strategy, k.mode, k.expr, k.iter_axes) with
  | Base, _, _, _ -> k
  | (Tiled | Blocked), Accumulate, Mul (Load _, Load _), [ m; n; _ ]
    when m mod 2 = 0 && n mod 4 = 0 ->
      tile k
  | _ ->
      let axes = order k in
      if not (legal k axes) then invalid_arg "schedule reversed a reduction";
      permute k axes

let compile strategy g =
  let schedule p =
    { p with kernels = List.map (transform strategy) p.kernels }
  in
  let _, program, plan = Loops.plan ~schedule g in
  let block ~base k =
    match (strategy, k.mode, k.expr, k.iter_axes) with
    | Blocked, Accumulate, Mul (Load _, Load _), [ _; _; _; 2; 4 ] ->
        Some (emit_block ~base k)
    | _ -> None
  in
  Loops.emit ~block ~plan program
