(* 1A: choose a representation. A binding supplies a value for an input slot. *)
type expr = { id : int; op : op }

and op =
  | Slot of int
  | Const of float
  | Add of expr * expr
  | Mul of expr * expr

let nid = ref 0

let reify op =
  incr nid;
  { id = !nid; op }

let input (x : int) : expr =
  if x < 0 then raise (Invalid_argument "x must be >= 0");
  reify @@ Slot x

let const (c : float) : expr = reify @@ Const c
let add (a : expr) (b : expr) : expr = reify @@ Add (a, b)
let mul (a : expr) (b : expr) : expr = reify @@ Mul (a, b)

let eval (inp : float array) (e : expr) : float =
  let results = Hashtbl.create 10 in
  let rec eval { id; op } =
    match Hashtbl.find_opt results id with
    | Some n -> n
    | None ->
        let r =
          match op with
          | Slot n -> inp.(n)
          | Const c -> c
          | Add (a, b) -> eval a +. eval b
          | Mul (a, b) -> eval a *. eval b
        in
        Hashtbl.add results id r;
        r
  in
  eval e

let size (es : expr list) : int =
  let visited = Hashtbl.create 10 in
  let rec walk { id; op } =
    if Hashtbl.mem visited id then 0
    else (
      Hashtbl.add visited id ();
      let within =
        match op with
        | Slot _ | Const _ -> 0
        | Add (a, b) | Mul (a, b) -> walk a + walk b
      in
      within + 1)
  in
  List.fold_left (fun acc e -> acc + walk e) 0 es

(* 1B: return expressions, in the order of the requested input slots. *)
let gradient (_ : expr) ~wrt:(_ : expr list) : expr list =
  failwith "1B: reverse mode"

let simplify (_ : expr) : expr = failwith "1C: simplify the graph"

(* 1D: [w; b; x1; y1; x2; y2; x3; y3] -> [loss; dw; db; next_w; next_b] *)
let line_step () : expr list = failwith "1D: build the training graph"
let emit_c (_ : expr list) : string = failwith "1D: emit C99"
