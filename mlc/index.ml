(* Addresses count elements. Axis 0 names the outermost loop. *)
type t =
  | Int of int
  | Axis of int
  | Add of t * t
  | Scale of t * int
  | Div of t * int
  | Mod of t * int
[@@deriving show]

let valid_div d = if d = 0 then invalid_arg "div by 0"
let valid_mod d = if d < 0 then invalid_arg "negative mod"

let eval (ns : int list) (t : t) : int =
  let rec go = function
    | Int n -> n
    | Axis i -> List.nth ns i
    | Add (x, y) -> go x + go y
    | Scale (x, n) -> go x * n
    | Div (x, n) ->
        valid_div n;
        go x / n
    | Mod (x, n) ->
        valid_mod n;
        go x mod n
  in
  go t

let emit (vs : string list) (t : t) : string =
  let open Printf in
  let rec go = function
    | Int n -> string_of_int n
    | Axis i -> List.nth vs i
    | Add (x, y) -> sprintf "(%s + %s)" (go x) (go y)
    | Scale (x, n) -> sprintf "(%s * %d)" (go x) n
    | Div (x, n) ->
        valid_div n;
        sprintf "(%s / %d)" (go x) n
    | Mod (x, n) ->
        valid_mod n;
        sprintf "(%s %% %d)" (go x) n
  in
  go t

(* Express the source coordinates in terms of the caller's indices. *)
let reshape ~src:(_ : Tensor.shape) ~dst:(_ : Tensor.shape) (_ : t list) :
    t list =
  failwith "7B3: reshape coordinates"

let permute (_ : int list) (_ : t list) : t list =
  failwith "7B3: permute coordinates"

let expand ~src:(_ : Tensor.shape) (_ : t list) : t list =
  failwith "7B3: expand coordinates"

(* Inclusive endpoints. *)
let bounds (_ : Tensor.shape) (_ : t) : int * int = failwith "7B4: bounds"
let simplify (_ : Tensor.shape) (_ : t) : t = failwith "7B4: simplify"
