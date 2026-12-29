let search method_ =
  let open Digits in
  let tiles = Tune.candidates ~rows:mnist.batch ~cols:mnist.hidden ~budget:64 in
  let measure (h, w) =
    Printf.printf "try %dx%d\n%!" h w;
    read_float ()
  in
  let h, w =
    match method_ with
    | "grid" -> Tune.best ~measure tiles
    | n -> Tune.beam ~width:(int_of_string n) ~measure tiles
  in
  Printf.printf "best %dx%d\n%!" h w

let render args =
  let open Digits in
  let schedule =
    match args with
    | [ _ ] | [ _; "base" ] -> Schedule.Base
    | [ _; "greedy" ] -> Schedule.Greedy
    | [ _; "tiled" ] -> Schedule.Tiled
    | [ _; "blocked" ] -> Schedule.Blocked (2, 4)
    | [ _; tile ] -> Scanf.sscanf tile "%dx%d%!" (fun h w -> Schedule.Blocked (h, w))
    | _ -> invalid_arg "expected base, greedy, tiled, blocked or HxW"
  in
  let code = compile ~schedule mnist ~lr in
  Printf.printf "%d %d %d %d %g\n%s" mnist.batch mnist.pixels mnist.hidden
    mnist.classes lr code

let () =
  match Array.to_list Sys.argv with
  | [ _; "tune"; method_ ] -> search method_
  | args -> render args
