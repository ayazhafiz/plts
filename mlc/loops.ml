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

(** return the memory access and view for a singular expression. *)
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
  let load e = Load (view g e) in
  let lower_expr (e : Scalar.expr) : kernel option =
    let dst = view g e in
    let dst_shape = g.shape e.id in
    let pointwise expr =
      Some { dst; dst_shape; iter_axes = dst_shape; expr; mode = Store }
    in
    match e.op with
    | Slot _ | Transpose _ | Expand _ -> None
    | Const f -> pointwise (Const f)
    | Add (m, n) -> pointwise (Add (load m, load n))
    | Mul (m, n) -> pointwise (Mul (load m, load n))
    | Matmul (_, _) -> failwith "matmul: 3e"
    | Relu m -> pointwise (Relu (load m))
    | Positive m -> pointwise (Positive (load m))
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
    (function k -> { write = k.dst.base; reads = get_reads k.expr })
    kernels

let emit ~(plan : (tag * int) list) ({ kernels; outputs } : program) : string =
  let open Format in
  let buf = Buffer.create 64 in
  let ppf = Format.formatter_of_buffer buf in
  let names = Hashtbl.create 16 in
  List.iteri (fun i (t, _) -> Hashtbl.add names t i) plan;
  let ident ppf = function
    | `Node _ as id -> fprintf ppf "n%d" (Hashtbl.find names id)
    | `Slot n -> fprintf ppf "in[%d]" n
    | `Index i -> fprintf ppf "i%d" i
    | `Out i -> fprintf ppf "out[%d]" i
  in
  let pp_plan ppf (t, sz) = fprintf ppf "float %a[%d];" ident t sz in
  let pp_offset ppf (var, stride) = fprintf ppf "%a*%d" ident var stride in
  let pp_plus ppf () = fprintf ppf " + " in
  let pp_view vars ppf (view : view) =
    match view.strides with
    | [] -> fprintf ppf "%a" ident view.base
    | strides ->
        fprintf ppf "%a[%a]" ident view.base
          (pp_print_list ~pp_sep:pp_plus pp_offset)
          (List.combine vars strides)
  in
  let rec pp_expr vars ppf expr =
    match expr with
    | Load t -> fprintf ppf "%a" (pp_view vars) t
    | Const f -> fprintf ppf "%h" f
    | Add (m, n) -> fprintf ppf "(%a + %a)" (pp_expr vars) m (pp_expr vars) n
    | Mul (m, n) -> fprintf ppf "(%a * %a)" (pp_expr vars) m (pp_expr vars) n
    | Relu m ->
        fprintf ppf "(%a > 0 ? %a : 0)" (pp_expr vars) m (pp_expr vars) m
    | Positive m -> fprintf ppf "(%a > 0 ? 1 : 0)" (pp_expr vars) m
  in
  let pp_mode ppf mode =
    match mode with Store -> fprintf ppf "=" | Accumulate -> fprintf ppf "+="
  in
  let pp_loop ppf (axes, dst, mode, expr) =
    let vars = List.init (List.length axes) (fun i -> `Index i) in
    let rec go ppf (i, axes) =
      match axes with
      | [] ->
          fprintf ppf "%a %a %a;" (pp_view vars) dst pp_mode mode (pp_expr vars)
            expr
      | s :: rest ->
          let idx = `Index i in
          fprintf ppf "@[<v 2>for (int %a = 0; %a < %d; ++%a)@,%a@]" ident idx
            ident idx s ident idx go
            (i + 1, rest)
    in
    go ppf (0, axes)
  in
  let pp_kernel ppf { dst; dst_shape = _; iter_axes; expr; mode } =
    fprintf ppf "@[%a@]" pp_loop (iter_axes, dst, mode, expr)
  in
  let pp_output ppf (i, shape, view) =
    fprintf ppf "@[%a@]" pp_loop (shape, `Out i, Store, Load view)
  in
  fprintf ppf
    "@[<v 2>void run(const float *const *in, float *const *out) {@,\
     %a@,\
     %a@,\
     %a@]@,\
     }"
    (pp_print_list ~pp_sep:pp_print_cut pp_plan)
    plan
    (pp_print_list ~pp_sep:pp_print_cut pp_kernel)
    kernels
    (pp_print_list ~pp_sep:pp_print_cut pp_output)
    (List.mapi (fun i (shape, view) -> (i, shape, view)) outputs);
  pp_print_flush ppf ();
  Buffer.contents buf

let fuse (_ : program) : program = failwith "3F: fuse"

let allocate ~size:(_ : tag -> int) (_ : lifetime list) : (tag * int) list =
  failwith "3G: allocate"
