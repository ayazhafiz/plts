open Ppxlib

let expand ~loc ~path:_ expr =
  let pos = loc.loc_start in
  let print value =
    let label =
      Format.asprintf "[%s:%d] %a" pos.pos_fname pos.pos_lnum Pprintast.expression value
    in
    [%expr
      Stdlib.Printf.eprintf "%s = %s\n%!" [%e Ast_builder.Default.estring ~loc label]
        (Batteries.dump [%e value])]
  in
  match expr.pexp_desc with
  | Pexp_tuple values ->
      List.fold_right (fun value rest -> [%expr [%e print value]; [%e rest]]) values [%expr ()]
  | _ -> print expr

let () =
  let dbg = Extension.declare "dbg" Extension.Context.expression Ast_pattern.(single_expr_payload __) expand in
  Driver.register_transformation "mlc_dbg" ~extensions:[dbg]
