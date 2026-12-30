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
  if List.is_empty tiles then invalid_arg "empty tiles";
  let first, rest = (List.hd tiles, List.tl tiles) in
  List.fold_left
    (fun (m', t') t ->
      let m = measure t in
      if m > m' || (m = m' && t < t') then (m, t) else (m', t'))
    (measure first, first)
    rest
  |> snd

(* 6C: explore one doubling per edge. Keep the best tile across all rounds. *)
let beam ~width:(_ : int) ~measure:(_ : tile -> float) (_ : tile list) : tile =
  failwith "6C: beam"
