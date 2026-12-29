type tile = int * int

(* 6A: exact power-of-two tiles, at most [budget] live output sums. *)
let candidates ~rows:(_ : int) ~cols:(_ : int) ~budget:(_ : int) : tile list =
  failwith "6A: candidates"

(* 6B: [measure] returns images per second. Higher is better. *)
let best ~measure:(_ : tile -> float) (_ : tile list) : tile =
  failwith "6B: best"

(* 6C: explore one doubling per edge. Keep the best tile across all rounds. *)
let beam ~width:(_ : int) ~measure:(_ : tile -> float) (_ : tile list) : tile =
  failwith "6C: beam"
