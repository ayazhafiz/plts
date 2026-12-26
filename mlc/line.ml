type params = { w : float; b : float }

type batch = (float * float) list
(** x * y pairs *)

let predict w b x : float = (w *. x) +. b

let loss ({ w; b } : params) (batch : batch) : float =
  let y' = List.map (predict w b) (List.map fst batch) in
  (* convention: error = prediction - target *)
  let errors = List.map2 ( -. ) y' (List.map snd batch) in
  List.fold_left (fun acc x -> acc +. (x *. x)) 0. errors

let gradient (_ : params) (_ : batch) : params =
  failwith "0B: differentiate by hand"

let step ~lr:(_ : float) (_ : params) (_ : batch) : params =
  failwith "0C: one update"
