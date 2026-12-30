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

(* The clock runs in train.py. Send one C function at a time, then wait
   for its checked score. Only the lab driver uses this protocol. *)
let experiment stage =
  let open Loops in
  let g = Digits.graph Digits.mnist ~lr:Digits.lr in
  let _, program, plan = Loops.plan g in
  let size tag = Tensor.numel (g.shape tag) in
  let products = List.filter Schedule.is_product program.kernels in
  let name = function
    | Schedule.Greedy -> "greedy"
    | Blocked (h,w) -> Printf.sprintf "%dx%d" h w
    | _ -> invalid_arg "choose Greedy or Blocked"
  in
  let send label code = Printf.printf "%s %d\n%s%!" label (String.length code) code in
  let measure label code = send label code; read_float () in
  let isolated k =
    let p, sizes = Tune.outline ~size k in
    let dst = k.dst.base in
    let single = match p.kernels with [one] -> one | _ -> failwith "expected one kernel" in
    let source strategy =
      emit ~block:Schedule.block ~plan:[dst,0]
        { p with kernels = [Schedule.transform strategy single] }
    in
    let label = Printf.sprintf "%s %s" (Scalar.show_tag dst) (Tensor.show_shape k.iter_axes) in
    let inputs = String.concat " " (List.map string_of_int sizes) in
    if stage = "outline" then (
      Printf.printf "/* %s: %s input floats\nBefore: %s\nOutlined: %s */\n%s\n"
        label inputs (show_kernel k) (show_kernel single) (source Base);
      None)
    else (
      Printf.printf "kernel %s\n" label;
      send (Printf.sprintf "reference %d %s" (size dst) inputs) (source Base);
      let score s = measure ("try " ^ name s) (source s) in
      let winner = Tune.choose ~budget:64 ~measure:score k in
      Printf.printf "winner %s\n%!" (name winner);
      Some (dst, winner))
  in
  let choices = List.filter_map isolated products in
  let step label choices =
    let names = String.concat "," (List.map (fun (_,s) -> name s) choices) in
    measure (label ^ " " ^ names)
      (emit ~block:Schedule.block ~plan (Tune.compose choices program))
  in
  match stage with
  | "compose" -> ignore (step "composed" choices)
  | "context" ->
      let selected = Tune.refine ~measure:(step "trial") choices in
      ignore (step "recheck" selected)
  | _ -> ()

let () =
  match Array.to_list Sys.argv with
  | [ _; "reshape"; layout; policy ] ->
      let open Tensor in
      let x = Scalar.input 0 in
      let shape, src = match layout with
        | "pixels" -> [10;28;28;1], Movement.permute x [0;2;1;3]
        | "channels" -> [10;13;13;4], Movement.permute x [0;3;1;2]
        | _ -> invalid_arg layout in
      let n = numel shape in
      let g = check [|shape|] [relu (Movement.reshape src [10;n/10])] in
      let _, p, plan = Loops.plan ~symbolic:(policy = "symbolic") g in
      Printf.printf "%d %d\n%s" n (List.length p.kernels) (Loops.emit ~plan p)
  | [ _; "cnn" ] ->
      let open Movement in
      let lr = 0.005 in
      let code = Schedule.compile Schedule.Base (graph ~lr) in
      Printf.printf "%d %d %d %d %g %d %d\n%s" model.batch model.pixels
        model.hidden model.classes lr (Tensor.numel filter / model.hidden) features code
  | [ _; ("outline" | "kernels" | "compose" | "context" as stage) ] -> experiment stage
  | [ _; "tune"; method_ ] -> search method_
  | args -> render args
