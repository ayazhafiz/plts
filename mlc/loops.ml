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

type view = { base : tag; strides : int list } [@@deriving show]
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
    | Matmul (_, _)
    | Sum_to _ ->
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
  in
  go e

(* 3C: replace unit with your IR. Extend lowering and emission in 3E. *)
type expr =
  | Load of view
  | Const of float
  | Add of expr * expr
  | Mul of expr * expr
  | Relu of expr
  | Positive of expr
[@@deriving show]

type write_mode = Store | Accumulate [@@deriving show]

type kernel = {
  dst : view;
  dst_shape : shape;
  iter_axes : int list;
  expr : expr;
  mode : write_mode;
}
[@@deriving show]

type program = { kernels : kernel list; outputs : (shape * view) list }
[@@deriving show]

let lower (g : checked) : program =
  let topo, _ = schedule g.roots in
  let lview e = Load (view g e) in
  let lower_expr (e : Scalar.expr) : kernel option =
    let dst = view g e in
    let dst_shape = g.shape e.id in
    match e.op with
    | Slot _ -> None
    | Const f ->
        Some { dst; dst_shape; iter_axes = []; expr = Const f; mode = Store }
    | Add (m, n) ->
        Some
          {
            dst;
            dst_shape;
            iter_axes = [];
            expr = Add (lview m, lview n);
            mode = Store;
          }
    | Mul (m, n) ->
        Some
          {
            dst;
            dst_shape;
            iter_axes = [];
            expr = Mul (lview m, lview n);
            mode = Store;
          }
    | Matmul (_, _) -> failwith "matmul: 3e"
    | Transpose _ -> None
    | Relu m ->
        Some
          {
            dst;
            dst_shape;
            iter_axes = [];
            expr = Relu (lview m);
            mode = Store;
          }
    | Positive m ->
        Some
          {
            dst;
            dst_shape;
            iter_axes = [];
            expr = Positive (lview m);
            mode = Store;
          }
    | Expand (_, _) -> None
    | Sum_to (_, _) -> failwith "sum_to: 3e"
  in
  let kernels = List.filter_map lower_expr topo in
  let outputs = List.map (fun e -> (g.shape e.id, view g e)) g.roots in
  { kernels; outputs }

let steps ({ kernels; _ } : program) : step list =
  let rec get_reads (e : expr) : tag list =
    match e with
    | Load v -> [ v.base ]
    | Const _ -> []
    | Add (m, n) | Mul (m, n) -> get_reads m @ get_reads n
    | Relu m | Positive m -> get_reads m
  in
  List.map
    (function
      | { dst; expr; _ } -> { write = dst.base; reads = get_reads expr })
    kernels

let emit ~plan:(_ : (tag * int) list) (_ : program) : string =
  failwith "3D: emit"

let fuse (_ : program) : program = failwith "3F: fuse"

let allocate ~size:(_ : tag -> int) (_ : lifetime list) : (tag * int) list =
  failwith "3G: allocate"
