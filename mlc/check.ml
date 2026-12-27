let near = Alcotest.check (Alcotest.float 1e-6)
let case name f = (name, [ Alcotest.test_case name `Quick f ])
let p = Line.{ w = 1.; b = 0. }
let batch = [ (1., 2.); (2., 1.); (4., 6.) ]

let line_loss () =
  near "empty sum" 0. (Line.loss p []);
  near "three examples" 6. (Line.loss p batch);
  near "nonzero bias" 9. (Line.loss { w = 2.; b = -1. } [ (3., 2.) ])

let line_gradient () =
  let g = Line.gradient p batch in
  near "dw" (-14.) g.w;
  near "db" (-4.) g.b;
  let g = Line.gradient p (batch @ batch) in
  near "duplicate batch" (-28.) g.w

let line_step () =
  let q = Line.step ~lr:0.01 p batch in
  near "w" 1.14 q.w;
  near "b" 0.04 q.b;
  near "new loss" 4.3748 (Line.loss q batch)

let example () =
  Network.
    {
      w = [| [| 2.; 1.; -1. |]; [| 0.; 1.; 1. |] |];
      b = [| 0.; 0.; 0. |];
      v = [| [| 1. |]; [| -2. |]; [| 1. |] |];
      c = [| 0. |];
    }

let x = [| [| 1.; -2. |]; [| -1.; 2. |] |]
let y = [| [| 1. |]; [| 0. |] |]

let two_outputs () =
  Network.
    {
      w = [| [| 2. |] |];
      b = [| -1. |];
      v = [| [| 3.; -2. |] |];
      c = [| 0.5; 1. |];
    }

let inputs = [| [| 0. |]; [| 1. |]; [| 2. |] |]

let forward () =
  let m = example () in
  let pred = Network.predict m x in
  near "first" 2. pred.(0).(0);
  near "second" 1. pred.(1).(0);
  near "loss" 1. (Network.loss m x y);
  Alcotest.(check (array (array (float 1e-6))))
    "broadcast both biases"
    [| [| 0.5; 1. |]; [| 3.5; -1. |]; [| 9.5; -5. |] |]
    (Network.predict (two_outputs ()) inputs)

let check_gradient (m : Network.params) x y =
  let g = Network.gradient m x y in
  let eps = 1e-5 in
  let row label a da =
    Array.iteri
      (fun i old ->
        let at d =
          a.(i) <- old +. d;
          Network.loss m x y
        in
        let hi = at eps in
        let lo = at (-.eps) in
        a.(i) <- old;
        near
          (Printf.sprintf "%s[%d]" label i)
          ((hi -. lo) /. (2. *. eps))
          da.(i))
      a
  in
  Array.iteri (fun i r -> row (Printf.sprintf "w[%d]" i) r g.w.(i)) m.w;
  row "b" m.b g.b;
  Array.iteri (fun i r -> row (Printf.sprintf "v[%d]" i) r g.v.(i)) m.v;
  row "c" m.c g.c

let backward =
  let test name = Alcotest.test_case name `Quick in
  let vector = Alcotest.(array (float 1e-6)) in
  let matrix = Alcotest.array vector in
  let targets = [| [| 0.; 1. |]; [| 2.; 1. |]; [| 8.; -4. |] |] in
  let errors = [| [| 0.5; 0. |]; [| 1.5; -2. |]; [| 1.5; -1. |] |] in
  [
    test "prediction errors: P - Y" (fun () ->
        let p = Network.predict (two_outputs ()) inputs in
        Alcotest.check matrix "E" errors (Network.matsub p targets));
    test "transpose: examples become columns" (fun () ->
        Alcotest.check matrix "E transposed"
          [| [| 0.5; 1.5; 1.5 |]; [| 0.; -2.; -1. |] |]
          (Network.mattrans errors));
    test "bias: sum over examples" (fun () ->
        Alcotest.check vector "one sum per output" [| 3.5; -3. |]
          (Network.matsumrows errors));
    test "output layer: dV and dc" (fun () ->
        let g = Network.gradient (two_outputs ()) inputs targets in
        Alcotest.check matrix "dV" [| [| 6.; -5. |] |] g.v;
        Alcotest.check vector "dc" [| 3.5; -3. |] g.c);
    test "incoming hidden gradient: E times V transposed" (fun () ->
        let v = (example ()).v in
        Alcotest.check matrix "dH before ReLU"
          [| [| 1.; -2.; 1. |]; [| -1.; 2.; -1. |] |]
          (Network.matmul [| [| 1. |]; [| -1. |] |] (Network.mattrans v)));
    test "ReLU backward: positive, negative and zero inputs" (fun () ->
        (* One example makes db exactly the single row of dZ. *)
        let m =
          Network.
            {
              w = [| [| 2.; -1.; 0. |] |];
              b = [| 0.; 0.; 0. |];
              v = [| [| -2. |]; [| 3. |]; [| 1. |] |];
              c = [| 0. |];
            }
        in
        let g = Network.gradient m [| [| 1. |] |] [| [| -5. |] |] in
        Alcotest.check vector "dZ for Z = [2, -1, 0], dH = [-2, 3, 1]"
          [| -2.; 0.; 0. |] g.b);
    test "finite differences: one output" (fun () ->
        check_gradient (example ()) x y);
    test "finite differences: two outputs" (fun () ->
        check_gradient (two_outputs ()) inputs targets);
  ]

let update () =
  let m = example () in
  let next = Network.step ~lr:0.01 m x y in
  Alcotest.(check bool) "original unchanged" true (m = example ());
  near "updated loss" 0.5568049 (Network.loss next x y)

let rfloat min max = min +. Random.float (max -. min)

let xor () =
  let x = [| [| 0.; 0. |]; [| 0.; 1. |]; [| 1.; 0. |]; [| 1.; 1. |] |] in
  let y = [| [| 0. |]; [| 1. |]; [| 1. |]; [| 0. |] |] in
  let w = Array.init 2 (fun _ -> Array.init 8 (fun _ -> rfloat (-0.5) 0.5)) in
  let b = Array.make 8 0. in
  let v = Array.init 8 (fun _ -> Array.init 1 (fun _ -> rfloat (-0.5) 0.5)) in
  let c = Array.make 1 0. in
  let lr = 0.1 in
  let pr_eval iter params =
    let loss = Network.loss params x y in
    let y' = Network.predict params x in
    Fmt.pr "i=%d; loss=%f; pred=%a@." iter loss
      Fmt.(Dump.array (Dump.array float))
      y'
  in
  let rec train i params =
    if i >= 20000 then pr_eval i params
    else
      let params' = Network.step ~lr params x y in
      if i = 0 || i = 10 || i = 100 || (i >= 1000 && i mod 1000 == 0) then
        pr_eval i params';
      train (i + 1) params'
  in

  train 0 { w; b; v; c }

let () =
  Random.self_init ();
  Alcotest.run "mlc"
    [
      case "0A" line_loss;
      case "0B" line_gradient;
      case "0C" line_step;
      case "0D" forward;
      ("0E", backward);
      case "0F" update;
      case "XOR" xor;
    ]
