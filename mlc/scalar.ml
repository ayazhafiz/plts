(* 1A: choose a representation. A binding supplies a value for an input slot. *)

type tag = [ `Node of int | `Slot of int ] [@@deriving show]

type expr = { id : tag; op : op }

and op =
  | Slot of int
  | Const of float
  | Add of expr * expr
  | Mul of expr * expr
[@@deriving show { with_path = false }]

let dbg show value =
  prerr_endline (show value);
  value

let nid = ref 0

let reify op =
  incr nid;
  { id = `Node !nid; op }

let input (x : int) : expr =
  if x < 0 then raise (Invalid_argument "x must be >= 0");
  { id = `Slot x; op = Slot x }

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

let topo e =
  let visited = Hashtbl.create 10 in
  let sort = ref [] in
  let rec walk e =
    if not (Hashtbl.mem visited e.id) then (
      (match e.op with
      | Slot _ | Const _ -> ()
      | Add (a, b) | Mul (a, b) ->
          walk a;
          walk b);
      Hashtbl.replace visited e.id ();
      sort := e :: !sort)
  in
  walk e;
  List.rev !sort

let size (es : expr list) : int =
  let visited = Hashtbl.create 10 in
  let rec walk e =
    (if not (Hashtbl.mem visited e.id) then
       match e.op with
       | Slot _ | Const _ -> ()
       | Add (a, b) | Mul (a, b) ->
           walk a;
           walk b);
    Hashtbl.replace visited e.id ()
  in
  List.iter walk es;
  Hashtbl.length visited

(* 1B: return expressions, in the order of the requested input slots. *)
let gradient (l : expr) ~(wrt : expr list) : expr list =
  let rev = topo l |> List.rev in
  let grads = Hashtbl.create 10 in
  let zero = const 0. in
  let one = const 1. in
  let get_grad id = Hashtbl.find_opt grads id |> Option.value ~default:zero in
  let add_grad id e = Hashtbl.replace grads id (add (get_grad id) e) in
  add_grad l.id one;

  let rec go = function
    | [] -> ()
    | e :: rest ->
        let _ = dbg show_expr e in
        let dl_de = Hashtbl.find grads e.id in
        (match e.op with
        | Slot _ ->
            (*dl/dx = dl/de * de/dx; de/dx = 0*)
            ()
        | Const _ ->
            (*dl/dx = dl/de * de/dx; de/dx = 0*)
            ()
        | Add (a, b) ->
            (*dl/da = dl/de * de/da; de/da = d/da (a+b) = 1*)
            add_grad a.id dl_de;
            add_grad b.id dl_de
        | Mul (a, b) ->
            (*dl/da = dl/de * de/da; de/da = d/da (a*b) = b*)
            add_grad a.id (mul b dl_de);
            add_grad b.id (mul a dl_de));
        go rest
  in
  go rev;
  List.map (fun e -> get_grad e.id) wrt

let simplify (_ : expr) : expr = failwith "1C: simplify the graph"

(* 1D: [w; b; x1; y1; x2; y2; x3; y3] -> [loss; dw; db; next_w; next_b] *)
let line_step () : expr list = failwith "1D: build the training graph"
let emit_c (_ : expr list) : string = failwith "1D: emit C99"
