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
  Network.{ w = [| [| 2.; 1.; -1. |]; [| 0.; 1.; 1. |] |]; b = [| 0.; 0.; 0. |];
            v = [| [| 1. |]; [| -2. |]; [| 1. |] |]; c = [| 0. |] }

let x = [| [| 1.; -2. |]; [| -1.; 2. |] |]
let y = [| [| 1. |]; [| 0. |] |]

let two_outputs () =
  Network.{ w = [| [| 2. |] |]; b = [| -1. |];
            v = [| [| 3.; -2. |] |]; c = [| 0.5; 1. |] }

let inputs = [| [| 0. |]; [| 1. |]; [| 2. |] |]

let forward () =
  let m = example () in
  let pred = Network.predict m x in
  near "first" 2. pred.(0).(0);
  near "second" 1. pred.(1).(0);
  near "loss" 1. (Network.loss m x y);
  Alcotest.(check (array (array (float 1e-6)))) "broadcast both biases"
    [| [| 0.5; 1. |]; [| 3.5; -1. |]; [| 9.5; -5. |] |]
    (Network.predict (two_outputs ()) inputs)

let check_gradient (m : Network.params) x y =
  let g = Network.gradient m x y in
  let eps = 1e-5 in
  let row label a da =
    Array.iteri (fun i old ->
      let at d = a.(i) <- old +. d; Network.loss m x y in
      let hi = at eps in
      let lo = at (-.eps) in
      a.(i) <- old;
      near (Printf.sprintf "%s[%d]" label i) ((hi -. lo) /. (2. *. eps)) da.(i)) a
  in
  Array.iteri (fun i r -> row (Printf.sprintf "w[%d]" i) r g.w.(i)) m.w;
  row "b" m.b g.b;
  Array.iteri (fun i r -> row (Printf.sprintf "v[%d]" i) r g.v.(i)) m.v;
  row "c" m.c g.c

let backward () =
  check_gradient (example ()) x y;
  check_gradient (two_outputs ()) inputs
    [| [| 0.; 1. |]; [| 2.; 1. |]; [| 8.; -4. |] |]

let update () =
  let m = example () in
  let next = Network.step ~lr:0.01 m x y in
  Alcotest.(check bool) "original unchanged" true (m = example ());
  near "updated loss" 0.5568049 (Network.loss next x y)

let () =
  Alcotest.run "mlc"
    [ case "0A" line_loss; case "0B" line_gradient; case "0C" line_step;
      case "0D" forward; case "0E" backward; case "0F" update ]
