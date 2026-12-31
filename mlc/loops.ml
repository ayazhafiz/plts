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

(* 3C: replace unit with your IR. Extend lowering and emission in 3E. *)
type 'v expr =
  | Load of 'v
  | Const of float
  | Add of 'v expr * 'v expr
  | Mul of 'v expr * 'v expr
  | Relu of 'v expr
  | Positive of 'v expr
[@@deriving show, map, fold]

type write_mode = Store | Accumulate [@@deriving show]

type kernel = {
  dst : view;
  dst_shape : shape;
  iter_axes : int list;
  expr : view expr;
  mode : write_mode;
}
[@@deriving show]

type program = { kernels : kernel list; outputs : (shape * view) list }
[@@deriving show]

(* 7E. The incoming view may already be permuted. Keep its base. *)
let window_view (_image : view) ~stride:(_ : int) : view =
  failwith "7E: window_view"

let lower ?(symbolic = false) (g : checked) : program =
  if symbolic then failwith "7B5: lower symbolic addresses";
  let topo, _ = schedule g.roots in
  (* how to view kernel results in subsequent kernels *)
  let views = Hashtbl.create 64 in
  let view e = Hashtbl.find views e.id in

  let load e = Load (view e) in

  let lower_expr (e : Scalar.expr) : view * kernel option =
    let dst_shape = g.shape e.id in
    (* dense, materialized view *)
    let result = { base = e.id; strides = strides dst_shape } in
    let materialize expr =
      `Materialize
        { dst = result; dst_shape; iter_axes = dst_shape; expr; mode = Store }
    in
    let lowering =
      match e.op with
      | Slot _ -> `Viewof result
      | Windows (x, _, stride) -> `Viewof (window_view (view x) ~stride)
      | Fold_windows (_patches, _, _stride) -> failwith "7F: lower overlapping writes"
      | Permute (x, order) ->
          let v = view x in
          `Viewof { v with strides = List.map (List.nth v.strides) order }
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
          let small_view = view src in
          let small = g.shape src.id in
          let strides =
            broadcast_strides ~small ~strides:small_view.strides ~large:dst
          in
          `Viewof { small_view with strides }
      | Const f -> materialize (Const f)
      | Add (m, n) -> materialize (Add (load m, load n))
      | Mul (m, n) -> materialize (Mul (load m, load n))
      | Matmul (a, b) ->
          (*
              a ~ [m x n], b ~ [n x o]
              c ~ [m x o]
              for i in 0..m
                for j in 0..o
                  c[i*o + j] = 0
                  for k in 0..n
                    c[i*o + j] += a[i*n + k] * b[k*o + j]
            *)
          let m, n, o =
            match (g.shape a.id, g.shape b.id) with
            | [ m; n ], [ n'; o ] when n = n' -> (m, n, o)
            | _ -> failwith "not supported"
          in
          let iter_axes = [ m; o; n ] in
          let dst = { result with strides = [ o; 1; 0 ] } in
          let a = view a and b = view b in
          let a =
            match a.strides with
            | [ a0; a1 ] -> { a with strides = [ a0; 0; a1 ] }
            | _ -> assert false
          in
          let b =
            match b.strides with
            | [ b0; b1 ] -> { b with strides = [ 0; b1; b0 ] }
            | _ -> assert false
          in
          let expr = Mul (Load a, Load b) in
          `Materialize { dst; dst_shape; iter_axes; expr; mode = Accumulate }
      | Relu m -> materialize (Relu (load m))
      | Positive m -> materialize (Positive (load m))
      | Sum_to (m, _) ->
          let iter_axes = g.shape m.id in
          let strides =
            broadcast_strides ~small:dst_shape ~strides:result.strides
              ~large:iter_axes
          in
          let dst = { result with strides } in
          `Materialize
            { dst; dst_shape; iter_axes; expr = load m; mode = Accumulate }
      | Reshape (src, shape) ->
          let src_shape = g.shape src.id in
          let v = view src in
          (* The view is dense if its strides match the canonical row-major
            strides of its logical shape. We can then reshape without copying. *)
          let is_dense = v.strides = strides src_shape in
          if is_dense then `Viewof { v with strides = strides shape }
          else
            (* we need to materialize the buffer *)
            let expr = Load v in
            (* write in row-major order from the source *)
            let iter_axes = src_shape in
            let dst = { result with strides = strides src_shape } in
            let k = { dst; dst_shape; iter_axes; expr; mode = Store } in
            `Materialize k
    in
    match lowering with
    | `Materialize k -> (result, Some k)
    | `Viewof v -> (v, None)
  in
  let kernels =
    List.filter_map
      (fun e ->
        let v, kernel = lower_expr e in
        Hashtbl.add views e.id v;
        kernel)
      topo
  in
  let outputs = List.map (fun e -> (g.shape e.id, view e)) g.roots in
  { kernels; outputs }

let steps ({ kernels; _ } : program) : step list =
  let get_reads e = fold_expr (fun acc v -> v.base :: acc) [] e |> List.rev in
  List.map
    (function k -> { write = k.dst.base; reads = get_reads k.expr })
    kernels

module C = struct
  open Printf

  (* One loop variable or integer literal per stride. *)
  let access ~indices name strides =
    let term index stride = sprintf "%s*%d" index stride in
    let offset =
      match List.map2 term indices strides with
      | [] -> "0"
      | terms -> String.concat " + " terms
    in
    sprintf "%s[%s]" name offset

  let view ~base ~indices v = access ~indices (base v.base) v.strides

  let rec expr ~base ~indices e =
    let expr = expr ~base ~indices in
    match e with
    | Load v -> view ~base ~indices v
    | Const f -> sprintf "%h" f
    | Add (a, b) -> sprintf "(%s + %s)" (expr a) (expr b)
    | Mul (a, b) -> sprintf "(%s * %s)" (expr a) (expr b)
    | Relu x ->
        let x = expr x in
        sprintf "(%s > 0 ? %s : 0)" x x
    | Positive x -> sprintf "(%s > 0 ? 1 : 0)" (expr x)

  let line buf depth fmt =
    Buffer.add_string buf (String.make (2 * depth) ' ');
    bprintf buf (fmt ^^ "\n")

  let for_loop index size =
    sprintf "for (int %s = 0; %s < %d; ++%s)" index index size index
end

let emit ?(block = fun ~base:_ _ -> None) ~(plan : (tag * int) list)
    ({ kernels; outputs } : program) : string =
  let open Printf in
  let base = function
    | `Slot i -> sprintf "in[%d]" i
    | `Node _ as id -> sprintf "n%d" (List.assoc id plan)
  in
  let buf = Buffer.create 256 in
  let line depth fmt = C.line buf depth fmt in
  let loop axes mode body =
    let indices =
      List.mapi
        (fun i size ->
          let index = sprintf "i%d" i in
          line (i + 1) "%s" (C.for_loop index size);
          index)
        axes
    in
    let dst, rhs = body indices in
    let op = match mode with Store -> "=" | Accumulate -> "+=" in
    line (List.length axes + 1) "%s %s %s;" dst op rhs
  in
  let store shape name rhs =
    loop shape Store (fun indices ->
        (C.access ~indices name (strides shape), rhs indices))
  in
  line 0 "void run(const float *const *in, float *const *out) {";
  List.map (fun k -> (base k.dst.base, numel k.dst_shape)) kernels
  |> List.sort_uniq compare
  |> List.iter (fun (name, size) -> line 1 "float %s[%d];" name size);
  List.iter
    (fun k ->
      match block ~base k with
      | Some body -> line 1 "{\n%s\n  }" body
      | None ->
          if k.mode = Accumulate then
            store k.dst_shape (base k.dst.base) (Fun.const "0");
          loop k.iter_axes k.mode (fun indices ->
              (C.view ~base ~indices k.dst, C.expr ~base ~indices k.expr)))
    kernels;
  List.iteri
    (fun i (shape, src) ->
      store shape (sprintf "out[%d]" i) (fun indices ->
          C.view ~base ~indices src))
    outputs;
  line 0 "}";
  Buffer.contents buf

let uses (program : program) : tag -> int =
  let steps = steps program in
  let uses = Hashtbl.create 64 in
  let get_uses t = Hashtbl.find_opt uses t |> Option.value ~default:0 in
  let add_use t = Hashtbl.replace uses t (get_uses t + 1) in
  List.iter (fun s -> List.iter add_use s.reads) steps;
  List.iter (fun (_, v) -> add_use v.base) program.outputs;
  get_uses

module TagSet = Set.Make (struct
  type t = tag

  let compare = compare
end)

let fuse (program : program) : program =
  let uses = uses program in
  let inlined = ref @@ TagSet.empty in
  let producers = Hashtbl.create 64 in
  let can_inline producer consumer_dst consumer_src =
    (* both producer and consumer must be Stores, to avoid consuming incomplete reductions *)
    (producer.mode = Store && consumer_dst.mode = Store)
    (* iterations must match, to ensure loop bounds are compatible *)
    && producer.iter_axes = consumer_dst.iter_axes
    (* producer must have a single use, to avoid duplicate wrok *)
    && uses producer.dst.base = 1
    (* views match, to preserve memory addressing.
       important to ensure  that the element the consumer is requesting is *exactly*
       the element the producer would compute at this same iteration.
    *)
    && producer.dst.strides = consumer_src.strides
  in
  let rec goe k e =
    match e with
    | Load x -> (
        match Hashtbl.find_opt producers x.base with
        | Some k' when can_inline k' k x ->
            inlined := TagSet.add x.base !inlined;
            k'.expr
        | _ -> Load x)
    | Const f -> Const f
    | Add (m, n) -> Add (goe k m, goe k n)
    | Mul (m, n) -> Mul (goe k m, goe k n)
    | Relu m -> Relu (goe k m)
    | Positive m -> Positive (goe k m)
  in
  let handle ({ dst; expr; _ } as k) =
    let expr' = goe k expr in
    let k' = { k with expr = expr' } in
    Hashtbl.replace producers dst.base k';
    k'
  in
  let kernels =
    List.map handle program.kernels
    |> List.filter (fun k -> not @@ TagSet.mem k.dst.base !inlined)
  in
  { program with kernels }

module Buffers = Set.Make (struct
  type t = int * int
  (** last use * buffer_id *)

  let compare = compare
end)

let allocate ~(size : tag -> int) (lives : lifetime list) : (tag * int) list =
  let sized_bufs : (int, Buffers.t) Hashtbl.t = Hashtbl.create 16 in
  let set_bufs sz bufs = Hashtbl.replace sized_bufs sz bufs in
  let next_buf_id =
    let id = ref (-1) in
    fun () ->
      incr id;
      !id
  in
  let get_or_reserve (life : lifetime) =
    let sz = size life.value in
    let bufs =
      Hashtbl.find_opt sized_bufs sz |> Option.value ~default:Buffers.empty
    in
    let buf_id, bufs =
      match Buffers.min_elt_opt bufs with
      | Some ((last_use, buf_id) as old_buf) when last_use < life.first ->
          (* reuse *)
          (buf_id, Buffers.remove old_buf bufs)
      | _ ->
          (* alloc a new buffer *)
          (next_buf_id (), bufs)
    in
    set_bufs sz (Buffers.add (life.last, buf_id) bufs);
    (life.value, buf_id)
  in
  List.map get_or_reserve lives

let plan ?(schedule = Fun.id) ?(symbolic = false) g =
  let raw = lower ~symbolic g in
  let program = schedule (fuse raw) in
  let outputs = List.map (fun (_, v) -> v.base) program.outputs in
  let ranges = lifetimes ~outputs (steps program) in
  let buffers = allocate ~size:(fun id -> numel (g.shape id)) ranges in
  (List.length raw.kernels, program, buffers)
