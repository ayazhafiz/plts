open Scalar
open Tensor

type step = { write : tag; reads : tag list }
type lifetime = { value : tag; first : int; last : int }

let lifetimes ~outputs:(outs : tag list) (steps : step list) : lifetime list =
  let lives = Hashtbl.create 10 in
  let order = ref [] in
  let assign_life i tag =
    match tag with
    | `Slot _ -> ()
    | `Node _ -> (
        match Hashtbl.find_opt lives tag with
        | Some (s, _) -> Hashtbl.replace lives tag (s, i)
        | None ->
            Hashtbl.replace lives tag (i, i);
            order := tag :: !order)
  in
  let assign_step i { write; reads } =
    assign_life i write;
    List.iter (assign_life i) reads
  in
  List.iteri assign_step steps;
  List.iter (assign_life (List.length steps)) outs;
  List.map
    (fun value ->
      let first, last = Hashtbl.find lives value in
      { value; first; last })
    (List.rev !order)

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
