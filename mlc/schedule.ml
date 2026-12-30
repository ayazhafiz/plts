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
  (* store in reverse order for merging *)
  let reducers, others =
    List.partition (is_accumulator k) (List.rev (axes k))
  in
  let others =
    List.map (fun i -> (cost k i, i)) others
    |> List.stable_sort (fun (a, _) (b, _) -> compare a b)
  in
  let rec merge acc = function
    | [], others -> List.rev (List.map snd others) @ acc
    | reducers, [] -> List.rev reducers @ acc
    | r :: rs, (ocost, o) :: os ->
        if ocost < cost k r then merge (o :: acc) (r :: rs, os)
        else merge (r :: acc) (rs, (ocost, o) :: os)
  in
  merge [] (reducers, others)

(* 5D is a measurement lab. 5E: split one axis exactly, then tile an
     eligible [i;j;k] product into [io;jo;k;ii;jj] with a 2 x 4 output tile. *)
let split (k : kernel) ~(axis : int) ~factor:(f : int) : kernel =
  if axis < 0 || axis >= List.length k.iter_axes then invalid_arg "invalid axis";
  if f < 1 then invalid_arg "bad factor";
  (*
    for (i = 0; i < 100; ++i) for (j = 0; j < 10; ++i) x[10*i + j]

    if we split i into [50, 2] we get

    for (i0 = 0; i0 < 50; ++i0) for (i1 = 0; i1 < 2; ++i1)
        for (j = 0; j < 10; ++i)
            x[20i0 + 10i1 + j] // = x[10*(2i0 + i1) + j]

    so for given f over axis length n, we have that iter is extended by [n/f, f]
    and splits are extended by [sf, s]
  *)
  let split_at expand xs =
    List.mapi (fun i x -> if i == axis then expand x else [ x ]) xs
    |> List.concat
  in
  let split_stride = split_at (fun s -> [ s * f; s ]) in
  let split_view v = { v with strides = split_stride v.strides } in
  let split_axes =
    split_at (fun n ->
        if n mod f <> 0 then invalid_arg "bad factor";
        [ n / f; f ])
  in
  {
    k with
    dst = split_view k.dst;
    iter_axes = split_axes k.iter_axes;
    expr = map_expr split_view k.expr;
  }

let tile ?(height = 2) ?(width = 4) (k : kernel) : kernel =
  let k = split k ~axis:0 ~factor:height in
  let k = split k ~axis:2 ~factor:width in
  (* [io ii jo jj k] -> [io jo k ii jj] *)
  permute k [ 0; 2; 4; 1; 3 ]

(* 5F. Return the C body for one tiled product, including initialization
   and final stores. base maps a view's tag to its allocated C array name. *)
let emit_block ~base (k : kernel) =
  let rows, cols, depth, height, width =
    match k.iter_axes with
    | [ rows; cols; depth; height; width ] -> (rows, cols, depth, height, width)
    | _ -> invalid_arg "emit_block: expected a tiled product"
  in
  let buf = Buffer.create 512 in
  let line indent fmt = C.line buf indent fmt in
  let cells indent =
    line indent "%s" (C.for_loop "ii" height);
    line (indent + 1) "%s" (C.for_loop "jj" width)
  in
  let indices k = [ "io"; "jo"; k; "ii"; "jj" ] in
  line 2 "%s" (C.for_loop "io" rows);
  line 3 "%s {" (C.for_loop "jo" cols);
  line 4 "float acc[%d][%d] = {0};" height width;
  line 4 "%s" (C.for_loop "k" depth);
  cells 5;
  line 7 "acc[ii][jj] += %s;" (C.expr ~base ~indices:(indices "k") k.expr);
  cells 4;
  line 6 "%s = acc[ii][jj];" (C.view ~base ~indices:(indices "0") k.dst);
  line 3 "}";
  Buffer.contents buf

(* Driver supplied by the workbook. Keep the baseline independent of all labs. *)
type strategy = Base | Greedy | Tiled | Blocked of int * int

let is_product k =
  match k.mode, k.expr, k.iter_axes with
  | Accumulate, Mul (Load _, Load _), [ _; _; _ ] -> true
  | _ -> false

let transform strategy k =
  let height, width = match strategy with Blocked (h, w) -> (h, w) | _ -> (2, 4) in
  if height <= 0 || width <= 0 then invalid_arg "nonpositive tile";
  match strategy, k.iter_axes with
  | Base, _ -> k
  | (Tiled | Blocked _), [ m; n; _ ]
    when is_product k && m mod height = 0 && n mod width = 0 ->
      tile ~height ~width k
  | _ ->
      let axes = order k in
      if not (legal k axes) then invalid_arg "schedule reversed a reduction";
      permute k axes

let block ~base k =
  match k.mode, k.expr, k.iter_axes with
  | Accumulate, Mul (Load _, Load _), [ _; _; _; _; _ ] -> Some (emit_block ~base k)
  | _ -> None

let compile strategy g =
  let schedule p =
    { p with kernels = List.map (transform strategy) p.kernels }
  in
  let _, program, plan = Loops.plan ~schedule g in
  match strategy with
  | Blocked _ -> Loops.emit ~block ~plan program
  | _ -> Loops.emit ~plan program
