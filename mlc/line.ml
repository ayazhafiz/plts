type params = { w : float; b : float }

type batch = (float * float) list
(** x * y pairs *)

let predict w b x : float = (w *. x) +. b
let error y' y = y' -. y

let loss ({ w; b } : params) (batch : batch) : float =
  (* L = \sum (wx_i + b - y_i)^2 *)
  let y' = List.map (predict w b) (List.map fst batch) in
  (* convention: error = prediction - target *)
  let errors = List.map2 error y' (List.map snd batch) in
  List.fold_left (fun acc x -> acc +. (x *. x)) 0. errors

let gradient ({ w; b } : params) (batch : batch) : params =
  let xs = List.map fst batch in
  let ys = List.map snd batch in
  let y' = List.map (predict w b) xs in
  let es = List.map2 error y' ys in
  (* dL/dw = d/dw \sum L_i = \sum d/dw L_i = \sum d(e_i^2)/de_i * d(wx_i + b - y)/dw = \sum 2e_i * x_i = 2 \sum (e_i*x_i) *)
  let w_grad =
    2. *. List.fold_left2 (fun acc e x -> acc +. (e *. x)) 0. es xs
  in
  (* dL/db = d/db \sum L_i = \sum d/db L_i = \sum d(e_i^2)/de_i * d(wx_i + b - y)/db = \sum 2e_i * 1 = 2 \sum e_i*)
  let b_grad = 2. *. List.fold_left ( +. ) 0. es in
  { w = w_grad; b = b_grad }

let step ~(lr : float) ({ w; b } : params) (batch : batch) : params =
  let { w = dw; b = db } = gradient { w; b } batch in
  { w = w -. (dw *. lr); b = b -. (db *. lr) }
