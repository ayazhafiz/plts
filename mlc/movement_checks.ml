open Scalar
open Tensor
open Movement
open Check_helpers

let x = input 0 and w = input 1
let seq n = Array.init n (fun i -> float (i + 1))

(* The interpreter and native backend must independently agree with the example. *)
let example shapes data root shape expected =
  let g = check shapes [ root ] in
  Tensor_checks.dims "result shape" shape (g.shape root.id);
  let verify label = Tensor_checks.buffers label [ "result" ] [ expected ] in
  verify "interpreter" (eval data g);
  let code = Schedule.compile Schedule.Base g in
  Tensor_checks.observe "\n%s\n%s\n" (show_shape shape) code;
  verify "native" (List.hd (C_runner.run_buffers code [ numel shape ] [ data ]))

let unary shape = example [| shape |] [| seq (numel shape) |]
let reject shape make = invalid (show_shape shape) (fun () -> check [| shape |] [ make x ])

let derivative shapes root arg =
  List.hd (gradient shapes (sum_to root []) ~wrt:[ arg ])

let patches x = windows x ~kernel:(2, 2) ~stride:1
let image = [ 1; 3; 3; 1 ]
let filter_shape = [ 2; 2; 1; 1 ]
let conv () = conv2d ~image ~filter:filter_shape ~stride:1 x w
let bindings = [| seq 9; [| 1.; 2.; 0.; -1. |] |]

let cnn_step () =
  let g = graph ~lr:0.5 in
  let data = Array.map (fun s -> Array.make (numel s) 0.) inputs in
  (* Only the top-left patch of image zero fires. Class zero scores 2.
     A negative bias for class one catches a ReLU on the final scores. *)
  data.(0).(0) <- 2.; data.(2).(0) <- 1.; data.(4).(0) <- 1.;
  data.(5).(1) <- -1.;
  let expected = Array.map Array.copy data in
  expected.(0) <- [| 0.7 |]; expected.(1).(0) <- 2.;
  for i = 0 to model.batch - 1 do expected.(1).(i * model.classes + 1) <- -1. done;
  expected.(2).(0) <- 0.8; expected.(3).(0) <- -0.1;
  expected.(4).(0) <- 0.8; expected.(5).(0) <- -0.1;
  expected.(4).(1) <- 0.1; expected.(5).(1) <- -0.5;
  let sizes = Array.to_list (Array.map Array.length expected) in
  let code = Schedule.compile Schedule.Base g in
  let actual = List.hd (C_runner.run_buffers code sizes [ data ]) in
  Tensor_checks.buffers "native SGD" [ "loss"; "scores"; "W'"; "b'"; "V'"; "c'" ]
    (Array.to_list expected) actual

let reference_permute shape order expected () =
  let g = check [| shape |] [ permute x order ] in
  match Tensor_c.emit g with
  | exception Invalid_argument _ -> () (* The old backend may reject new ops. *)
  | code ->
      let n = numel shape in
      let actual = List.hd (C_runner.run_buffers code [ n ] [ [| seq n |] ]) in
      Tensor_checks.buffers "reference C" [ show_shape order ] [ expected ] actual

let cases = [
  "7A", [
    test "a three-cycle changes axes without a copy" (fun () ->
      let shape = [ 2; 3; 2 ] in
      let y = permute x [ 1; 2; 0 ] in
      unary shape y [ 3; 2; 2 ] [| 1.;7.;2.;8.;3.;9.;4.;10.;5.;11.;6.;12. |];
      let p = Loops.lower (check [| shape |] [ y ]) in
      Alcotest.(check int) "movement kernels" 0 (List.length p.kernels));
    test "compose with a broadcast, preserving its zero stride" (fun () ->
      unary [ 2 ] (permute (expand x [ 3; 2 ]) [ 1; 0 ]) [ 2; 3 ] [|1.;1.;1.;2.;2.;2.|]);
    test "scalar identity" (fun () -> unary [] (permute x []) [] [|1.|]);
    test "duplicate axis" (fun () -> reject [2;3] (fun x -> permute x [1;1]));
    test "missing axis" (fun () -> reject [2;3] (fun x -> permute x [0]));
    test "axis past rank" (fun () -> reject [2;3] (fun x -> permute x [0;2]));
    test "reference C must not silently transpose an identity"
      (reference_permute [2;2] [0;1] (seq 4));
    test "reference C: rectangular three-cycle"
      (reference_permute [2;3;2] [1;2;0] [|1.;7.;2.;8.;3.;9.;4.;10.;5.;11.;6.;12.|]);
    test "reference C: scalar identity reads and writes offset zero"
      (reference_permute [] [] [|1.|]) ];
  "7B", [
    test "dense reshape is free" (fun () ->
      let y = reshape x [3;1;2] in
      unary [2;3] y [3;1;2] (seq 6);
      let p = Loops.lower (check [|[2;3]|] [y]) in
      Alcotest.(check int) "copies" 0 (List.length p.kernels));
    test "flatten a transpose in logical order" (fun () ->
      unary [2;3] (reshape (transpose x) [6]) [6] [|1.;4.;2.;5.;3.;6.|]);
    test "flatten repeated rows" (fun () ->
      unary [2] (reshape (expand x [3;2]) [6]) [6] [|1.;2.;1.;2.;1.;2.|]);
    test "a downstream consumer sees the reshaped values" (fun () ->
      let y = reshape (transpose x) [6] in
      example [|[2;3];[6]|] [|seq 6;seq 6|] (mul y w) [6] [|1.;8.;6.;20.;15.;36.|]);
    test "different volume" (fun () -> reject [2;3] (fun x -> reshape x [5])) ];
  "7C", [
    test "slice a transposed rectangle away from the origin" (fun () ->
      unary [2;4] (slice (transpose x) [1,4;1,2]) [3;1] [|6.;7.;8.|]);
    test "asymmetric zero border" (fun () ->
      unary [2;2] (pad x [1,0;0,2]) [3;4] [|0.;0.;0.;0.;1.;2.;0.;0.;3.;4.;0.;0.|]);
    test "slice beyond end" (fun () -> reject [3] (fun x -> slice x [1,4]));
    test "empty slice" (fun () -> reject [3] (fun x -> slice x [1,1]));
    test "padding overflow before allocation" (fun () -> reject [3] (fun x -> pad x [max_int,0]));
    test "negative padding" (fun () -> reject [3] (fun x -> pad x [-1,2])) ];
  "7D", [
    test "drop two nonadjacent axes" (fun () ->
      unary [2;3;2] (reduce x ~axes:[2;0]) [3] [|18.;26.;34.|]);
    test "sum all axes to scalar" (fun () -> unary [2;3] (reduce x ~axes:[0;1]) [] [|21.|]);
    test "no axes leaves values and rank intact" (fun () -> unary [2;1] (reduce x ~axes:[]) [2;1] (seq 2));
    test "duplicate reduction" (fun () -> reject [3] (fun x -> reduce x ~axes:[0;0]));
    test "broadcast two different batch axes" (fun () ->
      example [|[2;1;1;2];[1;3;2;1]|] [|seq 4;seq 6|] (batched_matmul x w)
        [2;3;1;1] [|5.;11.;17.;11.;25.;39.|]);
    test "incompatible batch prefixes" (fun () ->
      invalid "2 vs 3" (fun () -> check [|[2;1;2];[3;2;1]|] [batched_matmul x w])) ];
  "7E", [
    test "four overlapping patches in row order" (fun () ->
      unary image (patches x) [1;2;2;2;2;1] [|1.;2.;4.;5.;2.;3.;5.;6.;4.;5.;7.;8.;5.;6.;8.;9.|]);
    test "stride two, two channels, discard incomplete tail" (fun () ->
      unary [1;1;5;2] (windows x ~kernel:(1,2) ~stride:2) [1;1;2;1;2;2] (seq 8));
    test "filter wider than image" (fun () -> reject image (fun x -> windows x ~kernel:(1,4) ~stride:1));
    test "zero stride" (fun () -> reject image (fun x -> windows x ~kernel:(1,1) ~stride:0)) ];
  "7F", [
    test "overlap adds contributions" (fun () ->
      unary image (derivative [|image|] (patches x) x) image [|1.;2.;1.;2.;4.;2.;1.;2.;1.|]);
    test "identity permutation preserves unequal incoming gradients" (fun () ->
      let shapes = [|[2;2];[2;2]|] in
      let y = mul (permute x [0;1]) w in
      example shapes [|seq 4;seq 4|] (derivative shapes y x) [2;2] (seq 4));
    test "interior reduction restores the missing axis" (fun () ->
      let shapes = [|[2;3;2];[2;2]|] in
      let y = mul (reduce x ~axes:[1]) w in
      example shapes [|seq 12;seq 4|] (derivative shapes y x) [2;3;2]
        [|1.;2.;1.;2.;1.;2.;3.;4.;3.;4.;3.;4.|]);
    test "a cropped padded vector has unused inputs" (fun () ->
      let y = slice (pad x [2,1]) [1,4] in
      unary [4] (derivative [|[4]|] y x) [4] [|1.;1.;0.;0.|]);
    test "invert a non-self-inverse permutation after flattening" (fun () ->
      let s = [2;3;2] in
      let y = mul (reshape (permute x [1;2;0]) [12]) w in
      let shapes = [|s;[12]|] in
      example shapes [|seq 12;seq 12|] (derivative shapes y x) s [|1.;3.;5.;7.;9.;11.;2.;4.;6.;8.;10.;12.|]);
    test "sum batch contributions to shared weights" (fun () ->
      let shapes = [|[2;1;2];[2;1]|] in
      example shapes [|seq 4;seq 2|] (derivative shapes (batched_matmul x w) w) [2;1] [|4.;6.|]) ];
  "7G", [
    test "asymmetric filter is not flipped" (fun () ->
      example [|image;filter_shape|] bindings (conv ()) [1;2;2;1] [|0.;2.;6.;8.|]);
    test "stride skips a column between origins" (fun () ->
      let image = [1;2;4;1] in
      example [|image;filter_shape|] [|seq 8;seq 4|]
        (conv2d ~image ~filter:filter_shape ~stride:2 x w) [1;1;2;1] [|44.;64.|]);
    test "reject a filter with extra input channels" (fun () ->
      let filter = [2;2;2;1] in
      invalid "one channel vs two" (fun () ->
        check [|image;filter|] [conv2d ~image ~filter ~stride:1 x w]));
    test "two images, two channels, two filters" (fun () ->
      let image = [2;1;1;2] and filter = [1;1;2;2] in
      example [|image;filter|] [|seq 4;seq 4|] (conv2d ~image ~filter ~stride:1 x w)
        [2;1;1;2] [|7.;10.;15.;22.|]);
    test "shared filter gradient" (fun () ->
      let shapes = [|image;filter_shape|] in
      example shapes bindings (derivative shapes (conv ()) w) filter_shape [|12.;16.;24.;28.|]) ];
  "7H", [test "one active patch, full compiled training step" cnn_step] ]
