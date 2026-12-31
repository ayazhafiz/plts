open Scalar
open Tensor

(* Project a flat row-major index into the smaller broadcast operand. *)
let projected_index ~small ~large =
  let terms =
    List.map2
      (fun (dim, stride) step ->
        if step = 0 then None
        else
          let index =
            if stride = 1 then "i" else Printf.sprintf "(i / %d)" stride
          in
          let coord = Printf.sprintf "(%s %% %d)" index dim in
          Some (if step = 1 then coord else Printf.sprintf "%s * %d" coord step))
      (List.combine large (strides large))
      (broadcast_strides ~small ~strides:(strides small) ~large)
  in
  match List.filter_map Fun.id terms with
  | [] -> "0"
  | xs -> String.concat " + " xs

let emit (graph : checked) =
  let nodes, ident = schedule graph.roots in
  let name e = Format.asprintf "%a" ident e.id in
  let dims e = graph.shape e.id in
  let buf = Buffer.create 4096 in
  let line fmt = Printf.bprintf buf (fmt ^^ "\n") in
  let indent d = String.make (d * 2) ' ' in
  line "#include <stddef.h>";
  line "void run(const float *const *in, float *const *out) {";
  List.iter
    (fun e ->
      let dst = name e and shape = dims e in
      let count = numel shape in
      let pointwise rhs =
        line "  for (size_t i = 0; i < %d; ++i) %s[i] = %s;" count dst rhs
      in
      (match e.op with
      | Slot _ -> ()
      | Matmul _ | Sum_to _ -> line "  float %s[%d] = {0};" dst count
      | _ -> line "  float %s[%d];" dst count);
      match e.op with
      | Slot i -> line "  const float *%s = in[%d];" dst i
      | Windows _ | Fold_windows _ -> invalid_arg "windows require the loop backend"
      | Const f -> line "  %s[0] = %h;" dst f
      | Add (a, b) ->
          pointwise (Printf.sprintf "%s[i] + %s[i]" (name a) (name b))
      | Mul (a, b) ->
          pointwise (Printf.sprintf "%s[i] * %s[i]" (name a) (name b))
      | Relu a ->
          pointwise (Printf.sprintf "%s[i] < 0 ? 0 : %s[i]" (name a) (name a))
      | Positive a -> pointwise (Printf.sprintf "%s[i] <= 0 ? 0 : 1" (name a))
      | Expand (a, _) ->
          pointwise
            (Printf.sprintf "%s[%s]" (name a)
               (projected_index ~small:(dims a) ~large:shape))
      | Sum_to (a, _) ->
          let large = dims a in
          line "  for (size_t i = 0; i < %d; ++i) %s[%s] += %s[i];"
            (numel large) dst
            (projected_index ~small:shape ~large)
            (name a)
      | Permute (a, order) ->
          let src = graph.shape a.id in
          let rec go iter_vars shap : unit =
            match shap with
            | [] ->
                let src_strides = strides src in
                let dst_strides = strides (graph.shape e.id) in
                let vars = List.rev iter_vars in
                let dst_vars = List.map (List.nth vars) order in
                line "%s%s = %s;"
                  (indent (List.length vars))
                  (Loops.C.access ~indices:dst_vars dst dst_strides)
                  (Loops.C.access ~indices:vars (name a) src_strides)
            | s :: shape ->
                let l = List.length iter_vars in
                let iterv = "i" ^ string_of_int l in
                line "%sfor (size_t %s = 0; %s < %d; ++%s)" (indent l) iterv
                  iterv s iterv;
                go (iterv :: iter_vars) shape
          in
          go [] src
      | Matmul (a, b) ->
          let m = List.hd shape
          and n = List.nth shape 1
          and k = List.hd (dims b) in
          line "  for (size_t i = 0; i < %d; ++i)" m;
          line "    for (size_t j = 0; j < %d; ++j)" n;
          line "      for (size_t k = 0; k < %d; ++k)" k;
          line "        %s[i * %d + j] += %s[i * %d + k] * %s[k * %d + j];" dst
            n (name a) k (name b) n
      | Reshape (a, _dst_shape) ->
          let src_shape = graph.shape a.id in
          let rec go iter_vars shap : unit =
            match shap with
            | [] ->
                let strides = strides src_shape in
                let vars = List.rev iter_vars in
                line "%s%s = %s;"
                  (indent (List.length vars))
                  (Loops.C.access ~indices:vars dst strides)
                  (Loops.C.access ~indices:vars (name a) strides)
            | s :: shape ->
                let l = List.length iter_vars in
                let iterv = "i" ^ string_of_int l in
                line "%sfor (size_t %s = 0; %s < %d; ++%s)" (indent l) iterv
                  iterv s iterv;
                go (iterv :: iter_vars) shape
          in
          go [] src_shape)
    nodes;
  List.iteri
    (fun i e ->
      line "  for (size_t j = 0; j < %d; ++j) out[%d][j] = %s[j];"
        (numel (dims e))
        i (name e))
    graph.roots;
  Buffer.add_char buf '}';
  Buffer.contents buf
