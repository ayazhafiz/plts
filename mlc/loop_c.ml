open Scalar
open Tensor
open Loops
open Printf

(* A loop axis contributes its counter times one stride to the address. *)
let address axes extent strides =
  if List.compare_lengths axes strides <> 0 then invalid_arg "one stride per loop";
  let remaining = List.fold_left2 (fun room dim stride ->
      if dim <= 0 || stride < 0 || (stride > 0 && dim - 1 > room / stride) then
        invalid_arg (sprintf "out of bounds: axes %s strides %s in %d floats"
          (show_shape axes) (show_shape strides) extent);
      room - (dim - 1) * stride) (extent - 1) axes strides in
  ignore remaining;
  let term i = function
    | 0 -> None | 1 -> Some (sprintf "i%d" i) | s -> Some (sprintf "%d*i%d" s i)
  in
  match List.filter_map Fun.id (List.mapi term strides) with
  | [] -> "0" | terms -> String.concat " + " terms

let emit g kernels plan =
  let size id = numel (g.shape id) in
  let code = Buffer.create 1024 in
  let line fmt = bprintf code (fmt ^^ "\n") in
  line "#include <stddef.h>";
  line "static float rect(float x) { return x < 0 ? 0 : x; }";
  line "static float mask(float x) { return x <= 0 ? 0 : 1; }";
  line "void run(const float *const *in, float *const *out) {";
  let buffers = Hashtbl.create 16 in
  List.iter (fun (id,b) ->
      if b < 0 then invalid_arg "negative buffer number";
      match Hashtbl.find_opt buffers b with
      | None -> Hashtbl.add buffers b (size id); line "  float b%d[%d];" b (size id)
      | Some n when n <> size id -> invalid_arg "reuse requires equal sizes"
      | Some _ -> ()) plan;
  let name = function
    | `Slot i -> sprintf "in[%d]" i
    | `Node _ as id -> sprintf "b%d" (List.assoc id plan)
  in
  let nest axes =
    List.iteri (fun i d -> line "  %sfor (size_t i%d=0; i%d<%d; ++i%d)"
        (String.make (2*i) ' ') i i d i) axes;
    String.make (2 + 2 * List.length axes) ' '
  in
  let read axes v = sprintf "%s[%s]" (name v.base) (address axes (size v.base) v.strides) in
  List.iter (fun k ->
      let rec expr = function
        | Load v -> read k.axes v
        | Literal f -> sprintf "%hf" f
        | Plus (a,b) -> sprintf "(%s + %s)" (expr a) (expr b)
        | Times (a,b) -> sprintf "(%s * %s)" (expr a) (expr b)
        | Rectify a -> sprintf "rect(%s)" (expr a)
        | Mask a -> sprintf "mask(%s)" (expr a)
      in
      let dst = name k.dst in
      let op = match k.mode with
        | Store -> "="
        | Accumulate ->
            line "  for (size_t j=0; j<%d; ++j) %s[j]=0;" (size k.dst) dst;
            "+="
      in
      line "%s%s[%s] %s %s;" (nest k.axes) dst (address k.axes (size k.dst) k.index)
        op (expr k.body)) kernels;
  List.iteri (fun i e ->
      let axes = g.shape e.id in
      line "%sout[%d][%s] = %s;" (nest axes) i (address axes (size e.id) (strides axes))
        (read axes (view g e))) g.roots;
  line "}";
  Buffer.contents code
