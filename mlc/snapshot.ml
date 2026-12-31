open Scalar

let counts graphs =
  let kind = function
    | Const f -> Printf.sprintf "Const %g" f
    | Slot _ -> "Slot"
    | Add _ -> "Add"
    | Mul _ -> "Mul"
    | Matmul _ -> "Matmul"
    | Permute _ -> "Permute"
    | Relu _ -> "Relu"
    | Positive _ -> "Positive"
    | Expand _ -> "Expand"
    | Sum_to _ -> "Sum_to"
    | Reshape _ -> "Reshape"
    | Windows _ -> "Windows"
    | Fold_windows _ -> "Fold_windows"
  in
  let rows = Hashtbl.create 16 in
  List.iteri
    (fun i (graph : Tensor.checked) ->
      List.iter
        (fun e ->
          let key = kind e.op in
          if not (Hashtbl.mem rows key) then
            Hashtbl.add rows key (Array.make 3 0);
          let row = Hashtbl.find rows key in
          row.(i) <- row.(i) + 1)
        (reverse_topo graph.roots))
    graphs;
  let line (key, row) =
    Printf.sprintf "%-12s %4d %8d %4d" key row.(0) row.(1) row.(2)
  in
  let entries = List.of_seq (Hashtbl.to_seq rows) |> List.sort compare in
  let totals =
    Array.of_list (List.map (fun (g : Tensor.checked) -> size g.roots) graphs)
  in
  String.concat "\n"
    (("operation     raw simplify  cse" :: List.map line entries)
    @ [ line ("total", totals) ])

let ir ?shape inputs outputs roots =
  let nodes, ident = schedule roots in
  let name e = Format.asprintf "%a" ident e.id in
  let line e =
    let rhs =
      match map_op name e.op with
      | Slot i -> "input " ^ fst (List.nth inputs i)
      | Const f -> Printf.sprintf "%.17g" f
      | Add (a, b) -> a ^ " + " ^ b
      | Mul (a, b) -> a ^ " * " ^ b
      | Matmul (a, b) -> a ^ " @ " ^ b
      | Permute (a, [ 1; 0 ]) -> "transpose " ^ a
      | Permute (a, order) ->
          "permute " ^ a
          ^ Printf.sprintf " %s ["
              (String.concat "; " (List.map string_of_int order))
          ^ "]"
      | Reshape (a, shape) ->
          "reshape " ^ a
          ^ Printf.sprintf " %s ["
              (String.concat "; " (List.map string_of_int shape))
          ^ "]"
      | Relu a -> "relu " ^ a
      | Windows (a, (h, w), s) -> Printf.sprintf "windows %s %dx%d step %d" a h w s
      | Fold_windows (a, shape, s) ->
          Printf.sprintf "fold_windows %s %s step %d" a (Tensor.show_shape shape) s
      | Positive a -> "positive " ^ a
      | Expand (a, dims) | Sum_to (a, dims) ->
          let op = match e.op with Expand _ -> "expand" | _ -> "sum_to" in
          Printf.sprintf "%s %s [%s]" op a
            (String.concat "," (List.map string_of_int dims))
    in
    let annotation =
      match shape with
      | None -> ""
      | Some f ->
          " : [" ^ String.concat "," (List.map string_of_int (f e.id)) ^ "]"
    in
    name e ^ annotation ^ " = " ^ rhs
  in
  let results = List.map2 (fun label e -> label ^ "=" ^ name e) outputs roots in
  String.concat "\n"
    ((Printf.sprintf "%d nodes" (List.length nodes) :: List.map line nodes)
    @ [ "return " ^ String.concat ", " results ])

let render source =
  let lex = Lexing.from_string source in
  let program =
    try Parser.program Lexer.token lex
    with Parsing.Parse_error ->
      let p = Lexing.lexeme_start_p lex in
      failwith
        (Printf.sprintf "%d:%d: unexpected %S" p.pos_lnum
           (p.pos_cnum - p.pos_bol + 1)
           (Lexing.lexeme lex))
  in
  let inputs, outputs, raw = Source.lower program in
  let tensor = Source.uses_tensors inputs raw in
  let check = Tensor.check (Source.shapes inputs) in
  let raw = check raw in
  let simple = check (simplify raw.roots) in
  let shared = check (cse simple.roots) in
  let code =
    lazy (if tensor then Tensor_c.emit shared else emit_c shared.roots)
  in
  let loops = lazy (Loops.lower shared) in
  let schedule_text () =
    let _, ident = schedule shared.roots in
    let name = Format.asprintf "%a" ident in
    let row Loops.{ write; reads } =
      name write ^ " <- " ^ String.concat ", " (List.map name reads)
    in
    String.concat "\n" (List.map row (Loops.steps (Lazy.force loops)))
  in
  let evaluate () =
    let env = Source.buffers inputs in
    let run graph =
      if tensor then Tensor.eval env graph
      else
        let scalars = Array.map (fun v -> v.(0)) env in
        List.map (fun e -> [| eval scalars e |]) graph.roots
    in
    let sizes =
      List.map (fun e -> Tensor.numel (shared.shape e.id)) shared.roots
    in
    let native = C_runner.run_buffers (Lazy.force code) sizes [ env ] in
    let row label values =
      let field name buf =
        let elements = Array.to_list (Array.map (Printf.sprintf "%.9g") buf) in
        if tensor then "  " ^ name ^ " = [" ^ String.concat ", " elements ^ "]"
        else name ^ "=" ^ List.hd elements
      in
      let fields = List.map2 field outputs values in
      if tensor then label ^ ":\n" ^ String.concat "\n" fields
      else label ^ ": " ^ String.concat ", " fields
    in
    String.concat "\n"
      [
        row "ir" (run raw);
        row "simplify" (run simple);
        row "cse" (run shared);
        row "C" (List.hd native);
      ]
  in
  let stage (graph : Tensor.checked) =
    let shape = if tensor then Some graph.shape else None in
    ir ?shape inputs outputs graph.roots
  in
  let section line =
    let text =
      match line with
      | "# +counts -print" -> counts [ raw; simple; shared ]
      | "# +ir -print" -> ir inputs outputs raw.roots
      | "# +shapes -print" -> ir ~shape:raw.shape inputs outputs raw.roots
      | "# +simplify -print" -> stage simple
      | "# +cse -print" -> stage shared
      | "# +schedule -print" -> schedule_text ()
      | "# +base -print" -> String.trim (Schedule.compile Base shared)
      | "# +greedy -print" -> String.trim (Schedule.compile Greedy shared)
      | "# +tiled -print" -> String.trim (Schedule.compile Tiled shared)
      | "# +blocked -print" ->
          String.trim (Schedule.compile (Blocked (2, 4)) shared)
      | "# +loop_c -print" ->
          let p = Lazy.force loops in
          let plan =
            List.mapi (fun i s -> (s.Loops.write, i)) (Loops.steps p)
          in
          String.trim (Loops.emit ~plan p)
      | "# +c -print" -> Lazy.force code
      | "# +eval -print" -> evaluate ()
      | _ -> failwith ("unknown snapshot command: " ^ line)
    in
    let header = String.sub line 2 (String.length line - 2) in
    String.concat "\n"
      (List.map (fun s -> "> " ^ s) (header :: String.split_on_char '\n' text))
  in
  let commands =
    String.split_on_char '\n' source
    |> List.filter (String.starts_with ~prefix:"# +")
  in
  if commands = [] then failwith "add a snapshot command, e.g. # +ir -print";
  String.concat "\n\n" (source :: List.map section commands) ^ "\n"

let render_file text =
  let rec source = function
    | [] -> []
    | line :: rest when String.starts_with ~prefix:"> +" line ->
        List.iter
          (fun s ->
            if String.trim s <> "" && not (String.starts_with ~prefix:"> " s)
            then
              failwith
                "unexpected source after snapshot; move it above the first > \
                 line")
          rest;
        []
    | line :: rest -> line :: source rest
  in
  String.split_on_char '\n' text
  |> source |> String.concat "\n" |> String.trim |> render
