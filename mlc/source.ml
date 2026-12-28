(* Arithmetic lowers directly into Scalar once earlier names are in scope. *)
type binding = Value of float | Shape of int list * float array option

let uses_tensors inputs roots =
  List.exists (function _, Shape _ -> true | _ -> false) inputs
  || List.exists (fun (e : Scalar.expr) ->
      match e.op with Slot _ | Const _ | Add _ | Mul _ -> false | _ -> true)
      (Scalar.reverse_topo roots)

let shapes inputs =
  Array.of_list (List.map (function _, Value _ -> [] | _, Shape (s, _) -> s) inputs)

let buffers inputs =
  Array.of_list (List.map (function
      | _, Value f -> [| f |]
      | name, Shape (_, None) -> failwith ("eval needs values for " ^ name)
      | _, Shape (_, Some data) -> data) inputs)

let dimension n =
  if n < 1. || n >= float_of_int max_int || not (Float.is_integer n) then
    failwith "expected a positive dimension";
  int_of_float n

type statement =
  | Input of string * binding
  | Let of string * ((string -> Scalar.expr) -> Scalar.expr)
  | Grad of string list * string * string list

let lower (statements, outputs) =
  let env = Hashtbl.create 16 and inputs = ref [] in
  let lookup name : Scalar.expr =
    match Hashtbl.find_opt env name with
    | Some e -> e
    | None -> failwith ("unknown name: " ^ name)
  in
  let bind name e =
    if Hashtbl.mem env name then failwith ("duplicate name: " ^ name);
    Hashtbl.add env name e
  in
  let slot name =
    let e = lookup name in
    match e.op with
    | Scalar.Slot _ -> e
    | _ -> failwith ("wrt expects an input: " ^ name)
  in
  List.iter (function
    | Input (name, value) ->
        (match value with
         | Shape (dims, Some data) when Array.length data <> Tensor.numel dims ->
             failwith (Printf.sprintf "%s: expected %d elements, got %d" name
               (Tensor.numel dims) (Array.length data))
         | _ -> ());
        bind name (Scalar.input (List.length !inputs));
        inputs := (name, value) :: !inputs
    | Let (name, build) -> bind name (build lookup)
    | Grad (names, loss, wrt) ->
        if List.length names <> List.length wrt then
          failwith "grad needs one result name per input";
        let loss = lookup loss in
        let gradient =
          if uses_tensors !inputs [loss] then Tensor.gradient (shapes (List.rev !inputs))
          else Scalar.gradient in
        List.iter2 bind names (gradient loss ~wrt:(List.map slot wrt)))
    statements;
  (List.rev !inputs, outputs, List.map lookup outputs)
