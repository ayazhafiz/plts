(* 1A: choose a representation. A binding supplies a value for an input slot. *)
type expr =
  | Slot of int
  | Const of float
  | Add of expr * expr
  | Mul of expr * expr

let input (x : int) : expr =
  if x < 0 then raise (Invalid_argument "x must be >= 0");
  Slot x

let const (c : float) : expr = Const c
let add (a : expr) (b : expr) : expr = Add (a, b)
let mul (a : expr) (b : expr) : expr = Mul (a, b)

let eval (inp : float array) (e : expr) : float =
  let rec eval = function
    | Slot n -> inp.(n)
    | Const c -> c
    | Add (a, b) -> eval a +. eval b
    | Mul (a, b) -> eval a *. eval b
  in
  eval e

let size (_ : expr list) : int = failwith "1A: count distinct reachable nodes"

(* 1B: return expressions, in the order of the requested input slots. *)
let gradient (_ : expr) ~wrt:(_ : expr list) : expr list =
  failwith "1B: reverse mode"

let simplify (_ : expr) : expr = failwith "1C: simplify the graph"

(* 1D: [w; b; x1; y1; x2; y2; x3; y3] -> [loss; dw; db; next_w; next_b] *)
let line_step () : expr list = failwith "1D: build the training graph"
let emit_c (_ : expr list) : string = failwith "1D: emit C99"
