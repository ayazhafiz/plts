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
(**
   Idea: encode the logical representation of an array instead of the physical
   to avoid having to physically materialize.

   For example, consider A = [1 2 3; 4 5 6] (2x3). We have that the physical
   transpose A^T is [1 4; 2 5; 3 6] (3x2).
   But could we get a view on A^T with the same buffer as A?

   Yes. strides(A) = [3, 1]. If we define strides(A^T) = rev(strides(A)) =
     [1, 3], we see that works over [1 2 3; 4 5 6] to logically provide A^T.
   e.g. @ (0, 1) we have 4
        @ (2, 0) we have 3
*)

let view (c : checked) (e : expr) : view =
  let rec go { id; op } =
    match op with
    | Slot _ | Const _
    | Add (_, _)
    | Mul (_, _)
    | Relu _ | Positive _
    | Matmul (_, _) ->
        { base = id; strides = strides (c.shape id) }
    | Transpose m ->
        let { base; strides } = go m in
        { base; strides = List.rev strides }
    | Expand (src, dst) ->
        (* 
        dst ~ [3 x 2 x 5 x 4], strides = [40 x 20 x 4 x 1]
        src ~ [    2 x 1 x 4], strides = [      4 x 4 x 1]
        Note that we have no 4th dimension in strides, so the first becomes 0
        We no longer have 5 rows, we only have 1 row, so we actually don't want to
        move along rows anymore either, as each row should be duplicated for the 5
        in large.
        So the result is [0 x 4 x 0 x 1]
       *)
        let { base; strides } = go src in
        let small = c.shape src.id in
        { base; strides = broadcast_strides ~small ~strides ~large:dst }
    | Sum_to _ -> { base = id; strides = strides (c.shape id) }
  in
  go e

(* 3C: replace unit with your IR. Extend lowering and emission in 3E. *)
type program = unit [@@deriving show]

let lower (_ : checked) : program = failwith "3C: lower"
let steps (_ : program) : step list = failwith "3C: steps"

let emit ~plan:(_ : (tag * int) list) (_ : program) : string =
  failwith "3D: emit"

let fuse (_ : program) : program = failwith "3F: fuse"

let allocate ~size:(_ : tag -> int) (_ : lifetime list) : (tag * int) list =
  failwith "3G: allocate"
