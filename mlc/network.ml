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

let matsub (a : matrix) (b : matrix) : matrix =
  assert (Array.length a = Array.length b);
  assert (Array.length a.(0) = Array.length b.(0));
  Array.mapi (fun i row -> Array.mapi (fun j cell -> cell -. b.(i).(j)) row) a

let matsumrows (a : matrix) : float array =
  let m = Array.length a in
  let n = Array.length a.(0) in
  let r = Array.make n 0. in
  for i = 0 to m - 1 do
    let ai = a.(i) in
    for j = 0 to n - 1 do
      r.(j) <- r.(j) +. ai.(j)
    done
  done;
  r

let ( *~ ) = matmul
let ( +~ ) = matadd
let ( -~ ) = matsub
let matmap f (a : matrix) : matrix = Array.map (Array.map f) a

let matmapi (f : int -> int -> float -> float) (a : matrix) : matrix =
  Array.mapi (fun i row -> Array.mapi (fun j x -> f i j x) row) a

let matnrow a = Array.length a
let matncol a = Array.length a.(0)

let mattrans (a : matrix) : matrix =
  let m = Array.length a in
  let n = Array.length a.(0) in
  let b = Array.make_matrix n m 0. in
  for i = 0 to m - 1 do
    for j = 0 to n - 1 do
      b.(j).(i) <- a.(i).(j)
    done
  done;
  b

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

let loss' p y =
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

let loss (params : params) (x : matrix) (y : matrix) : float =
  (* L = 1/2 \sum (P_ij - Y_ij)^2 *)
  let p = predict params x in
  loss' p y

let gradient ({ w; b; v; c } : params) (x : matrix) (y : matrix) : params =
  let z = (x *~ w) +~ b in
  let h = matmap relu z in
  let p = (h *~ v) +~ c in
  let e = p -~ y in
  let d =
    e *~ mattrans v |> matmapi (fun i j x -> if h.(i).(j) > 0. then x else 0.)
  in
  let dl_dv = mattrans h *~ e in
  let dl_dc = matsumrows e in
  let dl_dw = mattrans x *~ d in
  let dl_db = matsumrows d in
  { w = dl_dw; b = dl_db; v = dl_dv; c = dl_dc }

let step ~(lr : float) (params : params) (x : matrix) (y : matrix) : params =
  let dp = gradient params x y in
  {
    w = params.w -~ matmap (fun x -> x *. lr) dp.w;
    b = Array.mapi (fun i x -> x -. (dp.b.(i) *. lr)) params.b;
    v = params.v -~ matmap (fun x -> x *. lr) dp.v;
    c = Array.mapi (fun i x -> x -. (dp.c.(i) *. lr)) params.c;
  }
