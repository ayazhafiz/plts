open Scalar
open Tensor

type step = { write : tag; reads : tag list }
type lifetime = { value : tag; first : int; last : int }

let lifetimes ~outputs:(_ : tag list) (_ : step list) : lifetime list =
  failwith "3A: lifetimes"

type view = { base : tag; strides : int list }

let view (_ : checked) (_ : expr) : view = failwith "3B: view"

(* 3C: replace unit with your IR. Extend lowering and emission in 3E. *)
type program = unit [@@deriving show]

let lower (_ : checked) : program = failwith "3C: lower"
let steps (_ : program) : step list = failwith "3C: steps"
let emit ~plan:(_ : (tag * int) list) (_ : program) : string = failwith "3D: emit"
let fuse (_ : program) : program = failwith "3F: fuse"

let allocate ~size:(_ : tag -> int) (_ : lifetime list) : (tag * int) list =
  failwith "3G: allocate"
