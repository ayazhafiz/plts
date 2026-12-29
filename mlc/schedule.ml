open Loops

(* 5A. order[new position] = old axis. This is a mechanical rewrite; 5B
   decides whether the new traversal preserves the arithmetic. *)

let axes k = List.init (List.length k.iter_axes) Fun.id

let permute (k : kernel) (order : int list) : kernel =
  let axesi = axes k in
  if List.sort compare order <> axesi then
    invalid_arg "invalid axis permutation";
  let permute_list a = List.map (List.nth a) order in
  let permute_view v = { v with strides = permute_list v.strides } in
  let iter_axes = permute_list k.iter_axes in
  let expr = map_expr permute_view k.expr in
  { k with dst = permute_view k.dst; iter_axes; expr }

let is_accumulator k i = List.nth k.dst.strides i = 0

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
      List.filter (is_accumulator k) (axes k)
      = List.filter (is_accumulator k) order

(* 5C. Return (movement in elements, reduction penalty). Return the chosen
   order outermost first. On a tie put the larger original index inside. *)
let cost (k : kernel) (axis : int) : int * int =
  (* accumulator/reducer columns cost more; as the store location doesn't
     change, they force a dependency between loop iterations *)
  let cost_accum = Bool.to_int @@ is_accumulator k axis in
  (* memory movement through the buffer on each iter *)
  let rhs_movement =
    fold_expr (fun acc v -> acc + (abs @@ List.nth v.strides axis)) 0 k.expr
  in
  let lhs_movement = abs @@ List.nth k.dst.strides axis in
  (lhs_movement + rhs_movement, cost_accum)

let order (k : kernel) : int list =
  let axes = axes k in
  (* store in reverse order for merging *)
  let reducers = List.filter (is_accumulator k) axes |> List.rev in
  let others = List.filter (fun i -> not @@ is_accumulator k i) axes in
  let others =
    List.map (fun i -> (cost k i, i)) others
    (* sort stable, keep index order on ties *)
    |> List.sort (fun (ca, a) (cb, b) -> compare (ca, -a) (cb, -b))
  in
  let rec merge acc = function
    | [], [] -> acc
    | r :: reducers, (ocost, o) :: others ->
        let rcost = cost k r in
        if ocost < rcost then merge (o :: acc) (r :: reducers, others)
        else merge (r :: acc) (reducers, (ocost, o) :: others)
    | r :: reducers, [] -> merge (r :: acc) (reducers, [])
    | [], (_, o) :: others -> merge (o :: acc) ([], others)
  in
  merge [] (reducers, others)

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
