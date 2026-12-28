open Scalar
open Tensor

type step = { write : tag; reads : tag list }
type lifetime = { value : tag; first : int; last : int }

let lifetimes ~outputs:(outs : tag list) (steps : step list) : lifetime list =
  let last_read = Hashtbl.create 10 in
  let read i tag = Hashtbl.replace last_read tag i in

  List.iteri (fun i step -> List.iter (read i) step.reads) steps;
  List.iter (read (List.length steps)) outs;

  List.mapi
    (fun first { write = value; _ } ->
      let last =
        Hashtbl.find_opt last_read value |> Option.value ~default:first
      in
      { value; first; last })
    steps

type view = { base : tag; strides : int list }

let view (_ : checked) (_ : expr) : view = failwith "3B: view"

(* 3C: replace unit with your IR. Extend lowering and emission in 3E. *)
type program = unit [@@deriving show]

let lower (_ : checked) : program = failwith "3C: lower"
let steps (_ : program) : step list = failwith "3C: steps"

let emit ~plan:(_ : (tag * int) list) (_ : program) : string =
  failwith "3D: emit"

let fuse (_ : program) : program = failwith "3F: fuse"

let allocate ~size:(_ : tag -> int) (_ : lifetime list) : (tag * int) list =
  failwith "3G: allocate"
