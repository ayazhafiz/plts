let () =
  let open Digits in
  let schedule =
    match Array.to_list Sys.argv with
    | [ _ ] | [ _; "base" ] -> Schedule.Base
    | [ _; "greedy" ] -> Schedule.Greedy
    | [ _; "tiled" ] -> Schedule.Tiled
    | [ _; "blocked" ] -> Schedule.Blocked
    | _ -> invalid_arg "expected base, greedy, tiled or blocked"
  in
  let code = compile ~schedule mnist ~lr in
  Printf.printf "%d %d %d %d %g\n%s" mnist.batch mnist.pixels mnist.hidden
    mnist.classes lr code
