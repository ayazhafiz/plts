type matrix = float array array [@@deriving show]
type params = { w : matrix; b : float array; v : matrix; c : float array }

let matmul (a : matrix) (b : matrix) : matrix =
  Fmt.pr "%a@." Fmt.(Dump.array (Dump.array float)) a;
  Fmt.pr "%a@." Fmt.(Dump.array (Dump.array float)) b;
  (* a = [5x10]; b = [10x2]; c = [5x2] *)
  let nr = Array.length a in
  let nc = Array.length b.(0) in
  let c : matrix = Array.make_matrix nr nc 0. in
  for i = 0 to nr - 1 do
    let a_s = Array.get a i |> Array.to_list in
    Fmt.pr "as=%a@." Fmt.(Dump.list float) a_s;
    for n_col = 0 to nc - 1 do
      let b_s = List.mapi (fun b_row _ -> b.(b_row).(n_col)) a_s in
      let result =
        List.fold_left2 (fun acc a b -> acc +. (a *. b)) 0. a_s b_s
      in
      c.(i).(n_col) <- result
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
