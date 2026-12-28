open Scalar
open Tensor

type step = { write : tag; reads : tag list }
type lifetime = { value : tag; first : int; last : int }

(* 3A. The caller copies all outputs one tick past the final step. *)
let lifetimes ~(outputs : tag list) (steps : step list) : lifetime list =
  ignore (outputs, steps);
  failwith "3A: lifetimes"

type view = { base : tag; strides : int list } [@@deriving show { with_path = false }]

(* 3B. Follow movement nodes to the underlying contiguous allocation. *)
let view (g : checked) (e : expr) : view =
  ignore (g, e);
  failwith "3B: view"

type body =
  | Load of view
  | Literal of float
  | Plus of body * body
  | Times of body * body
  | Rectify of body
  | Mask of body
[@@deriving show { with_path = false }]

type mode = Store | Accumulate [@@deriving show { with_path = false }]
type kernel = { axes : shape; dst : tag; index : int list; mode : mode; body : body }
[@@deriving show { with_path = false }]

(* 3C. One loop nest per arithmetic node. *)
let pointwise (g : checked) (e : expr) : kernel =
  ignore (g, e);
  failwith "3C: pointwise"

let rec loads = function
  | Load v -> [v]
  | Literal _ -> []
  | Plus (a,b) | Times (a,b) -> loads a @ loads b
  | Rectify a | Mask a -> loads a

let steps = List.map (fun k ->
    { write = k.dst; reads = List.map (fun v -> v.base) (loads k.body) })

(* 3D. Preserve every output and the order of surviving kernels. *)
let fuse ~(outputs : tag list) (kernels : kernel list) : kernel list =
  ignore (outputs, kernels);
  failwith "3D: fuse"

(* 3E. Matmul and Sum_to only. *)
let reduction (g : checked) (e : expr) : kernel =
  ignore (g, e);
  failwith "3E: reduction"

let lower g =
  let nodes, _ = schedule g.roots in
  List.filter_map (fun e -> match e.op with
      | Slot _ | Expand _ | Transpose _ -> None
      | Matmul _ | Sum_to _ -> Some (reduction g e)
      | _ -> Some (pointwise g e)) nodes

let outputs g = List.map (fun e -> (view g e).base) g.roots

(* 3F. Return one nonnegative physical buffer number per temporary. *)
let allocate ~(size : tag -> int) (ranges : lifetime list) : (tag * int) list =
  ignore (size, ranges);
  failwith "3F: allocate"
