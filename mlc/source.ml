(* Arithmetic lowers directly into Scalar once earlier names are in scope. *)
type binding = Value of float | Shape of int list

let has_shapes inputs = List.exists (function _, Shape _ -> true | _ -> false) inputs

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
        bind name (Scalar.input (List.length !inputs));
        inputs := (name, value) :: !inputs
    | Let (name, build) -> bind name (build lookup)
    | Grad (names, loss, wrt) ->
        if List.length names <> List.length wrt then
          failwith "grad needs one result name per input";
        if has_shapes !inputs then failwith "use Tensor.gradient for tensor inputs";
        List.iter2 bind names (Scalar.gradient (lookup loss) ~wrt:(List.map slot wrt)))
    statements;
  (List.rev !inputs, outputs, List.map lookup outputs)
