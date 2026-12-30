(* 6D: move the search logic from 6B/6C here. Keep the tile-specific
   entry points below for MNIST, delegating to this module. *)
module Search = struct
  let compare_states key (m, t) (m', t') =
    if m < m' then -1 else if m > m' then 1 else compare (key t') (key t)
  (* lexicographical order; smallest wins *)

  let best_state key t t' = if compare_states key t t' > 0 then t else t'

  let measure_once key measure =
    let seen = Hashtbl.create 16 in
    fun st ->
      if Hashtbl.mem seen (key st) then None
      else (
        Hashtbl.add seen (key st) ();
        Some (measure st, st))

  let best ~(key : 'a -> 'key) ~(measure : 'a -> float) (states : 'a list) : 'a
      =
    let measure = measure_once key measure in
    match states with
    | [] -> invalid_arg "empty states"
    | first :: rest ->
        let process best st =
          let st = measure st |> Option.value ~default:best in
          best_state key st best
        in
        List.fold_left process (Option.get @@ measure first) rest |> snd

  let beam ~width ~(key : 'a -> 'key) ~(children : 'a -> 'a list)
      ~(measure : 'a -> float) (start : 'a) : 'a =
    if width < 1 then invalid_arg "invalid width";
    let measure = measure_once key measure in
    let rec go parents best =
      let next =
        List.concat_map children parents
        |> List.filter_map measure
        |> List.sort (compare_states key)
        (* max score first *)
        |> List.rev
        |> List.take width
      in
      match next with
      | [] -> best
      | best' :: _ -> go (List.map snd next) (best_state key best' best)
    in
    go [ start ] (Option.get @@ measure start) |> snd
end

type tile = int * int

(* 6A: exact power-of-two tiles, at most [budget] live output sums. *)
let pow2_divisors n =
  let rec go cur acc =
    if cur > n || n mod cur <> 0 then acc else go (cur * 2) (cur :: acc)
  in
  go 1 []

let candidates ~(rows : int) ~(cols : int) ~(budget : int) : tile list =
  let row_cands = pow2_divisors rows in
  let col_cands = pow2_divisors cols in
  let cands =
    List.concat_map (fun x -> List.map (fun y -> (x, y)) col_cands) row_cands
  in
  List.filter (fun (r, c) -> r <= budget / c) cands

(* 6B: [measure] returns images per second. Higher is better. *)
let best ~(measure : tile -> float) (tiles : tile list) : tile =
  Search.best ~key:Fun.id ~measure tiles

(* 6C: explore one doubling per edge. Keep the best tile across all rounds. *)
let beam ~(width : int) ~(measure : tile -> float) (tiles : tile list) : tile =
  let children (r, c) =
    [ (r * 2, c); (r, c * 2) ] |> List.filter (fun t -> List.mem t tiles)
  in
  Search.beam ~width ~key:Fun.id ~children ~measure (1, 1)

(* 6E: one executable kernel and input capacities in slot order, in floats. *)
let outline ~size (k : Loops.kernel) =
  let open Loops in
  (* Assign slots in traversal order, independent of map's evaluation order. *)
  let slots = Hashtbl.create 4 in
  let register sizes v =
    if Hashtbl.mem slots v.base then sizes
    else (
      Hashtbl.add slots v.base (`Slot (Hashtbl.length slots));
      size v.base :: sizes)
  in
  let sizes = fold_expr register [] k.expr |> List.rev in
  let input v = { v with base = Hashtbl.find slots v.base } in
  let kernel = { k with expr = map_expr input k.expr } in
  let output = { k.dst with strides = Tensor.strides k.dst_shape } in
  ({ kernels = [ kernel ]; outputs = [ (k.dst_shape, output) ] }, sizes)

(* 6F: choose a strategy for one unscheduled product. Higher scores win. *)
let choose ~budget ~measure (k : Loops.kernel) =
  let open Schedule in
  match k.dst_shape with
  | [ rows; cols ] ->
      let tiles = candidates ~rows ~cols ~budget in
      let blocked = List.map (fun (h, w) -> Blocked (h, w)) tiles in
      Search.best ~key:Fun.id ~measure (Greedy :: blocked)
  | _ -> invalid_arg "choose: expected a matrix product"

(* 6G: decisions belong to logical destinations, before storage reuse. *)
type choices = (Scalar.tag * Schedule.strategy) list

let compose (choices : choices) (p : Loops.program) =
  let schedule (k : Loops.kernel) =
    let strategy = List.assoc_opt k.dst.base choices in
    Schedule.transform (Option.value strategy ~default:Schedule.Greedy) k
  in
  { p with kernels = List.map schedule p.kernels }

(* 6H: the clock now measures an entire training step. *)
let refine ~measure (initial : choices) =
  let open Schedule in
  let try_greedy ((score, plan) as best) (dst, strategy) =
    match strategy with
    | Blocked _ ->
        let replace ((tag, _) as entry) = if tag = dst then (tag, Greedy) else entry in
        let trial = List.map replace plan in
        let rate = measure trial in
        if rate > score then (rate, trial) else best
    | _ -> best
  in
  List.fold_left try_greedy (measure initial, initial) initial |> snd
