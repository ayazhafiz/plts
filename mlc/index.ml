(* Addresses count elements. Axis 0 names the outermost loop. *)
type t =
  | Int of int
  | Axis of int
  | Add of t * t
  | Scale of t * int
  | Div of t * int
  | Mod of t * int
[@@deriving show]

let eval (_ : int list) (_ : t) : int = failwith "7B2: eval"
let emit (_ : string list) (_ : t) : string = failwith "7B2: emit"

(* Express the source coordinates in terms of the caller's indices. *)
let reshape ~src:(_ : Tensor.shape) ~dst:(_ : Tensor.shape) (_ : t list) : t list =
  failwith "7B3: reshape coordinates"

let permute (_ : int list) (_ : t list) : t list = failwith "7B3: permute coordinates"
let expand ~src:(_ : Tensor.shape) (_ : t list) : t list = failwith "7B3: expand coordinates"

(* Inclusive endpoints. *)
let bounds (_ : Tensor.shape) (_ : t) : int * int = failwith "7B4: bounds"
let simplify (_ : Tensor.shape) (_ : t) : t = failwith "7B4: simplify"
