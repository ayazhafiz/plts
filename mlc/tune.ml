(* 6D: move the search logic from 6B/6C here. Keep the tile-specific
   entry points below for MNIST, delegating to this module. *)
module Search = struct
  let compare_states key (m, t) (m', t') =
    if m < m' then -1 else if m > m' then 1 else compare (key t') (key t)
  (* lexicographical order; smallest wins *)

  let best_state key t t' = if compare_states key t t' > 0 then t else t'

  let best ~(key : 'a -> 'key) ~(measure : 'a -> float) (states : 'a list) : 'a
      =
    match states with
    | [] -> invalid_arg "empty states"
    | first :: rest ->
        let seen = Hashtbl.create 16 in
        let process best st =
          if Hashtbl.mem seen (key st) then best
          else (
            Hashtbl.add seen (key st) ();
            best_state key (measure st, st) best)
        in
        Hashtbl.add seen (key first) ();
        List.fold_left process (measure first, first) rest |> snd

  let beam ~width ~(key : 'a -> 'key) ~(children : 'a -> 'a list)
      ~(measure : 'a -> float) (start : 'a) : 'a =
    if width < 1 then invalid_arg "invalid width";
    let score t = (measure t, t) in
    let seen = Hashtbl.create 16 in
    let filter_unseen s =
      let already_seen = Hashtbl.mem seen (key s) in
      Hashtbl.replace seen (key s) ();
      not already_seen
    in
    Hashtbl.replace seen (key start) ();
    let rec go parents best =
      let next =
        List.concat_map children parents
        |> List.filter filter_unseen |> List.map score
        |> List.sort (compare_states key)
        (* max score first *)
        |> List.rev
        |> List.take width
      in
      match next with
      | [] -> best
      | best' :: _ -> go (List.map snd next) (best_state key best' best)
    in
    go [ start ] (score start) |> snd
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
  if width < 1 then invalid_arg "invalid width";
  let score t = (measure t, t) in
  let children (_, (r, c)) = [ (r * 2, c); (r, c * 2) ] in
  let rec go parents best =
    let next =
      List.concat_map children parents
      |> List.sort_uniq compare
      |> List.filter (fun t -> List.mem t tiles)
      |> List.map score |> List.sort compare_tiles
      (* max score first *)
      |> List.rev
      |> List.take width
    in
    match next with [] -> best | best' :: _ -> go next (best_tile best' best)
  in
  let start = score (1, 1) in
  go [ start ] start |> snd
