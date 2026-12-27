open Scalar

let ir ?shape inputs outputs roots =
  let nodes, ident = schedule roots in
  let name e = Format.asprintf "%a" ident e.id in
  let line e =
    let rhs = match map_op name e.op with
      | Slot i -> "input " ^ fst (List.nth inputs i)
      | Const f -> Printf.sprintf "%.17g" f
      | Add (a, b) -> a ^ " + " ^ b
      | Mul (a, b) -> a ^ " * " ^ b
      | Matmul (a, b) -> a ^ " @ " ^ b
      | Transpose a -> "transpose " ^ a
      | Relu a -> "relu " ^ a
      | Positive a -> "positive " ^ a
      | Expand (a, dims) | Sum_to (a, dims) ->
          let op = match e.op with Expand _ -> "expand" | _ -> "sum_to" in
          Printf.sprintf "%s %s [%s]" op a (String.concat "," (List.map string_of_int dims))
    in
    let annotation = match shape with
      | None -> ""
      | Some f -> " : [" ^ String.concat "," (List.map string_of_int (f e.id)) ^ "]"
    in
    name e ^ annotation ^ " = " ^ rhs
  in
  let results = List.map2 (fun label e -> label ^ "=" ^ name e) outputs roots in
  String.concat "\n" (Printf.sprintf "%d nodes" (List.length nodes)
    :: List.map line nodes @ [ "return " ^ String.concat ", " results ])

let render source =
  let lex = Lexing.from_string source in
  let program =
    try Parser.program Lexer.token lex with Parsing.Parse_error ->
      let p = Lexing.lexeme_start_p lex in
      failwith (Printf.sprintf "%d:%d: unexpected %S" p.pos_lnum
        (p.pos_cnum - p.pos_bol + 1) (Lexing.lexeme lex))
  in
  let inputs, outputs, raw = Source.lower program in
  let bindings = Array.of_list (List.map snd inputs) in
  let simple = simplify raw in
  let shared = cse simple in
  let code = lazy (
    if Source.has_shapes inputs then failwith "C emission requires scalar inputs";
    emit_c shared) in
  let evaluate () =
    let env = Array.map (function Source.Value f -> f | Shape _ ->
      failwith "eval requires scalar values; use +shapes for tensor inputs") bindings in
    let row label values =
      let fields = List.map2 (Printf.sprintf "%s=%.9g") outputs values in
      label ^ ": " ^ String.concat ", " fields
    in
    let run roots = List.map (eval env) roots in
    let native = C_runner.run (Lazy.force code) (List.length outputs) [env] in
    String.concat "\n" [row "ir" (run raw); row "simplify" (run simple);
      row "cse" (run shared); row "C" (List.hd native)]
  in
  let section line =
    let text = match line with
      | "# +ir -print" -> ir inputs outputs raw
      | "# +shapes -print" ->
          let dims = Array.map (function Source.Value _ -> [] | Shape s -> s) bindings in
          let graph = Tensor.check dims raw in
          ir ~shape:graph.shape inputs outputs raw
      | "# +simplify -print" -> ir inputs outputs simple
      | "# +cse -print" -> ir inputs outputs shared
      | "# +c -print" -> Lazy.force code
      | "# +eval -print" -> evaluate ()
      | _ -> failwith ("unknown snapshot command: " ^ line)
    in
    let header = String.sub line 2 (String.length line - 2) in
    String.concat "\n" (List.map (fun s -> "> " ^ s) (header :: String.split_on_char '\n' text))
  in
  let commands = String.split_on_char '\n' source |> List.filter (String.starts_with ~prefix:"# +") in
  if commands = [] then failwith "add a snapshot command, e.g. # +ir -print";
  String.concat "\n\n" (source :: List.map section commands) ^ "\n"

let render_file text =
  let rec source = function
    | [] -> []
    | line :: rest when String.starts_with ~prefix:"> +" line ->
        List.iter (fun s ->
            if String.trim s <> "" && not (String.starts_with ~prefix:"> " s) then
              failwith "unexpected source after snapshot; move it above the first > line") rest;
        []
    | line :: rest -> line :: source rest
  in
  String.split_on_char '\n' text |> source |> String.concat "\n" |> String.trim |> render
