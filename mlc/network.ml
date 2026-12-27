type matrix = float array array
type params = { w : matrix; b : float array; v : matrix; c : float array }

let matmul (a : matrix) (b : matrix) : matrix =
  let m = Array.length a in
  let inner = Array.length b in
  assert (Array.length a.(0) = inner);
  let n = Array.length b.(0) in
  let c = Array.make_matrix m n 0. in
  for i = 0 to m - 1 do
    let ai = a.(i) and ci = c.(i) in
    for k = 0 to inner - 1 do
      let aik = ai.(k) and bk = b.(k) in
      for j = 0 to n - 1 do
        ci.(j) <- ci.(j) +. (aik *. bk.(j))
      done
    done
  done;
  c

let matadd (a : matrix) (b : float array) : matrix =
  assert (Array.length a.(0) = Array.length b);
  Array.map (fun row -> Array.mapi (fun j cell -> cell +. b.(j)) row) a

let matmap f (a : matrix) : matrix = Array.map (Array.map f) a
let matnrow a = Array.length a
let matncol a = Array.length a.(0)
let ( *~ ) = matmul
let ( +~ ) = matadd
let relu (n : float) : float = max 0. n

let predict ({ w; b; v; c } : params) (x : matrix) : matrix =
  (*
  Z = XW + b
  H = ReLU(Z)
  P = HV + c
  *)
  let z = (x *~ w) +~ b in
  let h = matmap relu z in
  let p = (h *~ v) +~ c in
  p

let loss (params : params) (x : matrix) (y : matrix) : float =
  (* L = 1/2 \sum (P_ij - Y_ij)^2 *)
  let p = predict params x in
  assert (matnrow p = matnrow y);
  assert (matncol p = matncol y);
  let errs =
    Array.mapi (fun i pr -> Array.mapi (fun j pc -> pc -. y.(i).(j)) pr) p
  in
  let err_squares =
    Array.fold_left
      (fun acc row -> Array.fold_left (fun acc c -> acc +. (c *. c)) acc row)
      0. errs
  in
  0.5 *. err_squares

let gradient (_ : params) (_ : matrix) (_ : matrix) : params =
  failwith "0E: backward pass"

let step ~lr:(_ : float) (_ : params) (_ : matrix) (_ : matrix) : params =
  failwith "0F: simultaneous update"
