(* 1A: choose a representation. A binding supplies a value for an input slot. *)
type expr = { id : int; op : op }

and op =
  | Slot of int
  | Const of float
  | Add of expr * expr
  | Mul of expr * expr
[@@deriving show { with_path = false }]

let dbg show value =
  prerr_endline (show value);
  value

module Debug = struct
  let log fmt = Printf.ksprintf prerr_endline fmt

  (* Print one definition at a time, in the caller's traversal order. *)
  let node { id; op } =
    match op with
    | Slot n -> log "%%%d = input %d" id n
    | Const c -> log "%%%d = %s" id (string_of_float c)
    | Add (a, b) -> log "%%%d = %%%d + %%%d" id a.id b.id
    | Mul (a, b) -> log "%%%d = %%%d * %%%d" id a.id b.id
end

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

let topo sort e =
  let rec walk e =
    (if not (Hashtbl.mem sort e.id) then
       match e.op with
       | Slot _ | Const _ -> ()
       | Add (a, b) | Mul (a, b) ->
           walk a;
           walk b);
    Hashtbl.replace sort e.id e
  in
  walk e

let size (es : expr list) : int =
  let visited = Hashtbl.create 10 in
  List.iter (topo visited) es;
  Hashtbl.length visited

(* 1B: return expressions, in the order of the requested input slots. *)
let gradient (l : expr) ~wrt:(_wrt : expr list) : expr list =
  let sort = Hashtbl.create 10 in
  topo sort l;
  let _sort = Hashtbl.to_seq_values sort |> List.of_seq |> List.rev in
  []

let simplify (_ : expr) : expr = failwith "1C: simplify the graph"

(* 1D: [w; b; x1; y1; x2; y2; x3; y3] -> [loss; dw; db; next_w; next_b] *)
let line_step () : expr list = failwith "1D: build the training graph"
let emit_c (_ : expr list) : string = failwith "1D: emit C99"
