open Check_helpers
open Digits

let tiny = { batch = 2; pixels = 2; hidden = 3; classes = 2 }
let inputs = shapes tiny
let data =
  [| [|1.; 0.; 0.; 1.|]; [|1.; 0.; 0.; 1.|];
     [|1.; -2.; 0.; -1.; 1.; 2.|]; [|0.5; 0.; -0.5|];
     [|1.; -1.; 2.; 0.; 0.; 2.|]; [|-0.5; 0.5|] |]

let forward () =
  let p = scores tiny in
  let g = Tensor.check inputs [p] in
  Tensor_checks.dims "one row per image" [2;2] (g.shape p.id);
  let swapped = Array.copy data in
  swapped.(1) <- [|0.;1.;1.;0.|];
  List.iter (fun bindings ->
      Tensor_checks.buffers "scores" ["P, independent of labels"]
        [[|1.; -1.; 1.5; 3.5|]] (Tensor.eval bindings g)) [data; swapped]

let objective batch predictions targets expected =
  let m = { tiny with batch; classes = 3 } in
  let shapes = shapes m in
  shapes.(0) <- [batch;3];
  let l = loss m x in
  let g = Tensor.check shapes [l] in
  Tensor_checks.dims "loss is scalar" [] (g.shape l.id);
  Tensor_checks.buffers "half mean squared distance" ["loss"] [[|expected|]]
    (Tensor.eval [|predictions;targets|] g)

let differences () =
  let l = loss tiny (scores tiny) in
  let g = Tensor.check inputs [l] in
  let value bindings = (List.hd (Tensor.eval bindings g)).(0) in
  let rate = 0.125 in
  let next = Tensor.eval data (Tensor.check inputs (update inputs ~lr:rate l)) in
  let names = [|"W";"b";"V";"c"|] in
  Alcotest.(check int) "four updates" 4 (List.length next);
  List.iteri (fun i out ->
      let slot = i + 2 in
      Alcotest.(check int) names.(i) (Array.length data.(slot)) (Array.length out);
      Array.iteri (fun j old ->
          let at delta =
            let bindings = Array.map Array.copy data in
            bindings.(slot).(j) <- old +. delta;
            value bindings
          in
          let slope = (at 1e-5 -. at (-1e-5)) /. 2e-5 in
          near (Printf.sprintf "%s[%d] after SGD" names.(i) j)
            (old -. rate *. slope) out.(j)) data.(slot)) next

let native () =
  let g = Tensor.check inputs (step tiny ~lr) in
  let sizes = List.map (fun (e : Scalar.expr) -> Tensor.numel (g.shape e.id)) g.roots in
  let code = compile tiny ~lr in
  let other = Array.copy data in
  other.(0) <- [|0.; 1.; 1.; 0.|];
  let batches = [data; other] in
  List.iter2 (fun bindings actual ->
      Check_helpers.outputs Alcotest.(check (array (float 1e-5))) "compiled batch"
        ["loss";"scores";"W";"b";"V";"c"] (Tensor.eval bindings g) actual)
    batches (C_runner.run_buffers code sizes batches)

let cases =
  [ "4A", [test "signed scores, hidden gates and both biases" forward;
           test "MNIST outputs" (fun () -> Tensor_checks.shapes "MNIST" ["P"]
               (shapes mnist) [scores mnist] [[50;10]])];
    "4B", [test "one perfect prediction" (fun () ->
               objective 1 [|0.;1.;0.|] [|0.;1.;0.|] 0.);
           test "average over images, not classes" (fun () ->
               objective 2 [|1.;0.;0.; 0.;2.;-1.|] [|1.;0.;0.; 0.;0.;1.|] 2.)];
    "4C", [test "each parameter against finite differences" differences];
    "4D", [test "one native program, two different batches" native] ]
