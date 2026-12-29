open Loops

(* 5A. order[new position] = old axis. This is a mechanical rewrite; 5B
   decides whether the new traversal preserves the arithmetic. *)
let permute (_k : kernel) (_order : int list) : kernel = failwith "5A: permute"

(* 5B. Assume a valid permutation. Keep the order of reduction axes. *)
let legal (_k : kernel) (_order : int list) : bool = failwith "5B: legal"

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
    when m mod 2 = 0 && n mod 4 = 0 -> tile k
  | _ ->
      let axes = order k in
      if not (legal k axes) then invalid_arg "schedule reversed a reduction";
      permute k axes

let compile strategy g =
  let schedule p = { p with kernels = List.map (transform strategy) p.kernels } in
  let _, program, plan = Loops.plan ~schedule g in
  let block ~base k =
    match (strategy, k.mode, k.expr, k.iter_axes) with
    | Blocked, Accumulate, Mul (Load _, Load _), [ _; _; _; 2; 4 ] ->
        Some (emit_block ~base k)
    | _ -> None
  in
  Loops.emit ~block ~plan program
