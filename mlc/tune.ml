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

let compare_tiles (m, t) (m', t') =
  if m < m' then -1
  else if m > m' then 1
  else compare t' t (* lexicographical order; smallest wins *)

let best_tile t t' = if compare_tiles t t' > 0 then t else t'

(* 6B: [measure] returns images per second. Higher is better. *)
let best ~(measure : tile -> float) (tiles : tile list) : tile =
  match tiles with
  | [] -> invalid_arg "empty tiles"
  | first :: rest ->
      List.fold_left
        (fun (m', t') t -> best_tile (measure t, t) (m', t'))
        (measure first, first)
        rest
      |> snd

(* 6C: explore one doubling per edge. Keep the best tile across all rounds. *)
let beam ~(width : int) ~(measure : tile -> float) (tiles : tile list) : tile =
  match tiles with
  | [] -> invalid_arg "empty tiles"
  | first :: _ ->
      let is_valid =
        let tbl = Hashtbl.create (List.length tiles) in
        List.iter (fun t -> Hashtbl.add tbl t ()) tiles;
        fun tile -> Hashtbl.mem tbl tile
      in
      let go tiles best =
        let cands =
          List.map (fun t -> (measure t, t)) tiles
          |> List.sort compare_tiles |> List.rev |> List.take width
        in
        let _best = List.fold_left best_tile best cands in
        let _next =
          List.map (fun (_, (r, c)) -> [ (r * 2, c); (r, c * 2) ]) cands
          |> List.flatten |> List.filter is_valid
        in
        failwith "TODO: 6C"
      in
      go [ first ] (measure first, first)
