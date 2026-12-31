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

let coordinates indices point expected =
  Alcotest.(check (list int)) ("at " ^ show_shape point) expected
    (List.map (Index.eval point) indices)

let simplified shape expr expected =
  let actual = Index.simplify shape expr in
  Alcotest.(check string) (Index.show expr) (Index.show expected) (Index.show actual)

let compare_lowerings shape root expected () =
  let g = check [|shape|] [root] in
  List.iter (fun (symbolic, count, label) ->
    let _, p, plan = Loops.plan ~symbolic g in
    let code = Loops.emit ~plan p in
    Tensor_checks.observe "\n%s\n%s\n" label code;
    Alcotest.(check int) (label ^ " kernels") count (List.length p.kernels);
    let results = C_runner.run_buffers code [Array.length expected] [[|seq (numel shape)|]] in
    Tensor_checks.buffers label ["result"] [expected] (List.hd results))
    [false, 2, "copy"; true, 1, "symbolic"]

let symbolic_run ?(schedule = Fun.id) ?block shapes data roots count expected () =
  let g = check shapes roots in
  let labels = List.map (fun e -> show_shape (g.shape e.id)) roots in
  Tensor_checks.buffers "interpreter" labels expected (eval data g);
  let _, p, plan = Loops.plan ~symbolic:true ~schedule g in
  let code = Loops.emit ?block ~plan p in
  Tensor_checks.observe "\n%s\n%s\n" (Loops.show_program p) code;
  Alcotest.(check int) "kernels after fusion" count (List.length p.kernels);
  let sizes = List.map (fun e -> numel (g.shape e.id)) roots in
  let actual = List.hd (C_runner.run_buffers code sizes [data]) in
  Tensor_checks.buffers "native" labels expected actual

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
    test "different volume" (fun () -> reject [2;3] (fun x -> reshape x [5]));
    test "two images stay in separate rows" (fun () ->
      unary [2;2;3;1] (reshape x [2;6]) [2;6] (seq 12));
    test "singleton to scalar" (fun () -> unary [1;1] (reshape x []) [] [|1.|]);
    test "zero extent" (fun () -> reject [2] (fun x -> reshape x [0;2]));
    test "target volume overflow" (fun () -> reject [1] (fun x -> reshape x [max_int;max_int]));
    test "copy writes a matrix but returns a vector" (fun () ->
      let y = reshape (transpose x) [6] in
      let p = Loops.lower (check [|[2;3]|] [y]) in
      match p.kernels, p.outputs with
      | [k], [(shape, result)] ->
          Tensor_checks.dims "copy loop axes" [3;2] k.iter_axes;
          check_offsets "copy writes" k.iter_axes [2;1] k.dst;
          Tensor_checks.dims "result shape" [6] shape;
          check_offsets "result reads" shape [1] result;
          Alcotest.(check bool) "read from the copy" true (result.base = k.dst.base)
      | _ -> Alcotest.fail "expected one copy kernel and one output") ];
  "7B2", [
    test "quotient and remainder address six distinct elements" (fun () ->
      let open Index in
      let e = Add (Scale (Mod (Axis 0, 2), 3), Div (Axis 0, 2)) in
      Alcotest.(check (list int)) "offsets" [0;3;1;4;2;5] (List.init 6 (fun i -> eval [i] e)));
    test "C preserves grouping and loop variable names" (fun () ->
      let open Index in
      let e = Mod (Scale (Add (Axis 1, Div (Axis 0, 2)), 3), 7) in
      let code = Printf.sprintf "void run(const float *const *in, float *const *out) { int row=5,col=2; out[0][0]=%s; }" (emit ["row";"col"] e) in
      Tensor_checks.observe "%s\n" code;
      Alcotest.(check int) "interpreted offset" 5 (eval [5;2] e);
      Alcotest.(check (list (list (float 0.)))) "C offset" [[5.]] (C_runner.run code 1 [[||]]));
  ] @ List.concat_map (fun e ->
    let label = Index.show e in
    [ test ("eval rejects " ^ label) (fun () ->
        invalid ~show:string_of_int label (fun () -> Index.eval [] e));
      test ("emit rejects " ^ label) (fun () ->
        invalid ~show:Fun.id label (fun () -> Index.emit [] e)) ])
    Index.[Div (Int 3,0); Mod (Int 3,-1); Div (Int 3,-1); Mod (Int 3,0)];
  "7B3", [
    test "undo a three-cycle after a reshape" (fun () ->
      let open Index in
      let ix = reshape ~src:[3;4;2] ~dst:[6;4] [Axis 0;Axis 1] |> permute [1;2;0] in
      coordinates ix [3;1] [1;1;2]; coordinates ix [5;2] [0;2;3]);
    test "flatten transpose: every coordinate" (fun () ->
      let open Index in
      let ix = reshape ~src:[3;2] ~dst:[6] [Axis 0] |> permute [1;0] in
      List.iteri (fun i -> coordinates ix [i]) [[0;0];[1;0];[0;1];[1;1];[0;2];[1;2]]);
    test "discard a leading axis and repeat a singleton" (fun () ->
      let open Index in
      let ix = reshape ~src:[2;3;4] ~dst:[24] [Axis 0] |> expand ~src:[3;1] in
      coordinates ix [19] [1;0]; coordinates ix [11] [2;0]);
    test "scalar source has no indices" (fun () ->
      coordinates (Index.reshape ~src:[] ~dst:[1] [Axis 0]) [0] []) ];
  "7B4", [
    test "inclusive bounds on a strided row" (fun () ->
      let open Index in
      Alcotest.(check (pair int int)) "range" (2,14) (bounds [5] (Add (Int 2, Scale (Axis 0,3)))));
    test "nested remainder within range disappears" (fun () ->
      let open Index in simplified [4] (Mod (Add (Int 0, Axis 0),4)) (Axis 0));
    test "quotient below divisor is zero" (fun () ->
      let open Index in simplified [4] (Div (Axis 0,4)) (Int 0));
    test "remainder wraps on the last iteration" (fun () ->
      let open Index in
      let e = simplify [5] (Mod (Axis 0,4)) in
      Alcotest.(check (list int)) "i % 4" [0;1;2;3;0] (List.init 5 (fun i -> eval [i] e)));
    test "recover a split index" (fun () ->
      let open Index in simplified [23] (Add (Scale (Div (Axis 0,5),5), Mod (Axis 0,5))) (Axis 0));
    test "quotient changes on the last iteration" (fun () ->
      let open Index in
      let e = simplify [5] (Div (Axis 0,4)) in
      Alcotest.(check (list int)) "i / 4" [0;0;0;0;1] (List.init 5 (fun i -> eval [i] e)));
    test "a non-unit stride survives simplification" (fun () ->
      let open Index in
      let e = simplify [5] (Scale (Axis 0,3)) in
      Alcotest.(check int) "3*i at i=4" 12 (eval [4] e));
    test "a quotient and remainder with different divisors cannot cancel" (fun () ->
      let open Index in
      let e = simplify [10] (Add (Scale (Div (Axis 0,3),3), Mod (Axis 0,4))) in
      Alcotest.(check int) "3*(7/3) + 7%4" 9 (eval [7] e));
    test "a quotient and remainder of different axes cannot cancel" (fun () ->
      let open Index in
      let e = simplify [10;8] (Add (Scale (Div (Axis 0,3),3), Mod (Axis 1,3))) in
      Alcotest.(check int) "3*(7/3) + 5%3" 8 (eval [7;5] e));
    test "simplifying a child exposes cancellation in reverse order" (fun () ->
      let open Index in
      let i = Axis 0 in
      simplified [23] (Add (Mod (Add (i, Int 0),5), Scale (Div (i,5),5))) i);
    test "fold a remainder that is constant across the loop" (fun () ->
      let open Index in
      simplified [3] (Mod (Div (Add (Int 21, Axis 0),3),5)) (Int 2)) ];
  "7B51", [
    test "swap simultaneously, never rewrite a replacement" (fun () ->
      let open Index in
      let e = substitute [Axis 1; Axis 0] (Add (Scale (Axis 0, 3), Axis 1)) in
      coordinates [e] [2;1] [5]);
    test "split inside quotient and remainder" (fun () ->
      let open Index in
      let p = Add (Scale (Axis 0, 3), Axis 1) in
      let e = substitute [p] (Add (Scale (Mod (Axis 0, 2), 3), Div (Axis 0, 2))) in
      List.iteri (fun i n -> coordinates [e] [i/3;i mod 3] [n]) [0;3;1;4;2;5]);
    test "a three-cycle can duplicate and drop coordinates" (fun () ->
      let open Index in
      let e = Add (Scale (Axis 0,12), Add (Scale (Axis 1,4), Axis 2)) in
      let rotated = substitute [Axis 2; Axis 0; Axis 1] e in
      coordinates [rotated] [2;3;1] [23];
      coordinates [substitute [Axis 0; Int 1; Axis 0] rotated] [1] [17]);
    test "rank zero has no bindings" (fun () ->
      coordinates [Index.substitute [] (Index.Int 7)] [] [7]) ];
  "7B52", [
    test "sum all occurrences, including signed coefficients" (fun () ->
      let open Index in
      let e = Scale (Add (Scale (Axis 1, 4), Axis 1), -2) in
      Alcotest.(check (option int)) "step in j" (Some (-10)) (step 1 e));
    test "a nonlinear neighbor does not hide a known step" (fun () ->
      let open Index in
      let e = Add (Scale (Axis 0, 6), Mod (Axis 1, 3)) in
      Alcotest.(check (list (option int))) "i,j,k" [Some 6;None;Some 0]
        (List.map (fun i -> step i e) [0;1;2]));
    test "two equal samples do not prove invariance" (fun () ->
      let open Index in
      Alcotest.(check (option int)) "floor(i/2)" None (step 0 (Div (Axis 0,2))));
    test "simplification exposes a unit step" (fun () ->
      let open Index in
      Alcotest.(check (option int)) "i % 4" (Some 1)
        (step 0 (simplify [4] (Mod (Axis 0,4)))));
    test "a constant offset changes the starting address only" (fun () ->
      let open Index in
      Alcotest.(check (option int)) "3*i + 7" (Some 3)
        (step 0 (Add (Scale (Axis 0,3), Int 7))));
    test "a whole number of periods advances the quotient" (fun () ->
      let open Index in
      Alcotest.(check (option int)) "(8*i + j) / 4" (Some 2)
        (step 0 (Div (Add (Scale (Axis 0,8), Axis 1),4))));
    test "a whole number of periods preserves the remainder" (fun () ->
      let open Index in
      Alcotest.(check (option int)) "(8*i + j) % 4" (Some 0)
        (step 0 (Mod (Add (Scale (Axis 0,8), Axis 1),4)))) ];
  "7B53", [
    test "a singleton output axis can disappear from the address" (fun () ->
      let open Loops in
      let k = {dst=fixture (`Node 0) [0;0]; dst_shape=[1]; iter_axes=[1;3];
               mode=accumulating [1]; expr=Load (fixture (`Slot 0) [3;1])} in
      Alcotest.(check bool) "only axis 1 reduces" true (Schedule.legal k [1;0]));
    test "retain reduced axes even if their trip count is one" (fun () ->
      let p = Loops.lower (check [|[1;3;2]|] [sum_to x [3;1]]) in
      let k = List.hd p.kernels in
      Alcotest.(check bool) "reverse two reductions" false (Schedule.legal k [2;1;0]);
      Alcotest.(check bool) "move independent axis" true (Schedule.legal k [1;0;2]));
    test "split one reduction, then move the output axis" (fun () ->
      let p = Loops.lower (check [|[4;3;2]|] [sum_to x [3;1]]) in
      let k = Schedule.split (List.hd p.kernels) ~axis:0 ~factor:2 in
      let k = Schedule.permute k [2;0;1;3] in
      Alcotest.(check (list int)) "new reduction positions" [1;2;3]
        (List.filter (Schedule.is_accumulator k) (Schedule.axes k))) ];
  "7B54", [
    test "a view returned directly needs no kernel"
      (symbolic_run [|[2;3]|] [|seq 6|] [reshape (transpose x) [6]] 0 [[|1.;4.;2.;5.;3.;6.|]]);
    test "same shape, same buffer, two different reads"
      (symbolic_run [|[2;3]|] [|seq 6|]
         [add (reshape (transpose x) [6]) (reshape x [6])] 1 [[|2.;6.;5.;9.;8.;12.|]]);
    test "fusion cannot drop a remapping between equal iteration spaces"
      (let a = relu x in
       symbolic_run [|[2;3]|] [|[|-1.;2.;3.;4.;-5.;6.|]|]
         [relu (reshape (transpose a) [2;3])] 2 [[|0.;4.;2.;0.;3.;6.|]]);
    test "greedy scheduling preserves a nonlinear read into a sum"
      (symbolic_run ~schedule:(fun p -> {p with kernels=List.map (Schedule.transform Greedy) p.kernels})
         [|[2;3]|] [|seq 6|] [sum_to (reshape (transpose x) [2;3]) [3]] 1 [[|6.;7.;8.|]]);
    test "blocked product splits and permutes a nonlinear input"
      (symbolic_run ~block:Schedule.block
         ~schedule:(fun p -> {p with kernels=List.map (Schedule.transform (Blocked (2,2))) p.kernels})
         [|[2;3];[3;2]|] [|seq 6;seq 6|] [matmul (reshape (transpose x) [2;3]) w]
         1 [[|23.;30.;44.;58.|]]) ];
  "7B5", [
    test "one consumer of a flattened transpose" (fun () ->
      compare_lowerings [2;3] (relu (reshape (transpose x) [6])) [|1.;4.;2.;5.;3.;6.|] ());
    test "per-image channel planes" (fun () ->
      compare_lowerings [2;1;3;2] (relu (reshape (permute x [0;3;1;2]) [2;6]))
        [|1.;3.;5.;2.;4.;6.;7.;9.;11.;8.;10.;12.|] ());
    test "broadcast then flatten into a consumer" (fun () ->
      compare_lowerings [2] (relu (reshape (expand x [3;2]) [6])) [|1.;2.;1.;2.;1.;2.|] ()) ];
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
    test "zero stride" (fun () -> reject image (fun x -> windows x ~kernel:(1,1) ~stride:0));
    test "geometry only: ten MNIST images" (fun () ->
      Tensor_checks.shapes "MNIST" ["patches"] [|[10;28;28;1]|]
        [windows x ~kernel:(3,3) ~stride:2] [[10;13;13;3;3;1]]);
    test "reject wrong rank, empty kernel, negative step and partial first patch" (fun () ->
      List.iter (fun (src,kernel,stride) ->
        invalid (Printf.sprintf "%s kernel=%dx%d step=%d" (show_shape src) (fst kernel) (snd kernel) stride)
          (fun () -> check [|src|] [windows x ~kernel ~stride]))
        [ [3;3;1],(1,1),1; image,(0,1),1; image,(1,2),-1; image,(4,2),2 ]);
    test "permuted input: windows share storage and respect physical strides" (fun () ->
      let y = windows (permute x [0;2;1;3]) ~kernel:(2,2) ~stride:1 in
      let shape = [1;2;3;1] in
      let p = Loops.lower (check [|shape|] [y]) in
      Alcotest.(check int) "no copy for a window view" 0 (List.length p.kernels);
      unary shape y [1;2;1;2;2;1] [|1.;4.;2.;5.;2.;5.;3.;6.|]);
    test "two rows and two columns between patch origins" (fun () ->
      unary [1;4;4;1] (windows x ~kernel:(2,2) ~stride:2) [1;2;2;2;2;1]
        [|1.;2.;5.;6.;3.;4.;7.;8.;9.;10.;13.;14.;11.;12.;15.;16.|]) ];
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
      example shapes [|seq 4;seq 2|] (derivative shapes (batched_matmul x w) w) [2;1] [|4.;6.|]);
    test "unequal contributions land on the same pixel" (fun () ->
      let src = [1;1;3;1] in
      let shapes = [|src;[1;1;2;1;2;1]|] in
      let y = mul (windows x ~kernel:(1,2) ~stride:1) w in
      example shapes [|seq 3;[|2.;3.;7.;11.|]|] (derivative shapes y x) src [|2.;10.;11.|]);
    test "stride leaves gaps and an unread tail" (fun () ->
      let src = [1;1;6;1] in
      let y = windows x ~kernel:(1,2) ~stride:3 in
      unary src (derivative [|src|] y x) src [|1.;1.;0.;1.;1.;0.|]) ];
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
      example shapes bindings (derivative shapes (conv ()) w) filter_shape [|12.;16.;24.;28.|]);
    test "a vertical edge and its opposite have opposite signs" (fun () ->
      example [|image;filter_shape|] [|[|0.;1.;0.;0.;1.;0.;0.;1.;0.|];[|1.;-1.;1.;-1.|]|]
        (conv ()) [1;2;2;1] [|-2.;2.;-2.;2.|]);
    test "rectangular patch, two channels, two filters" (fun () ->
      let image = [1;1;3;2] and filter = [1;2;2;2] in
      example [|image;filter|] [|seq 6;[|1.;0.;0.;1.;-1.;0.;0.;2.|]|]
        (conv2d ~image ~filter ~stride:1 x w) [1;1;2;2] [|-2.;10.;-2.;16.|]);
    test "image gradient counts signed votes from each filter position" (fun () ->
      let shapes = [|image;filter_shape|] in
      example shapes bindings (derivative shapes (conv ()) x) image [|1.;3.;2.;1.;2.;1.;0.;-1.;-1.|]) ];
  "7H", [test "one active patch, full compiled training step" cnn_step] ]
