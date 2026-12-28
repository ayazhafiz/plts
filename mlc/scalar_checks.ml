open Scalar
open Check_helpers

let graph =
  [
    test "rebind a shared expression" (fun () ->
        let x = input 0 and y = input 1 in
        let b = add (mul x y) x in
        let loss = mul b b in
        near "first binding" 64. (eval [| 2.; 3. |] loss);
        near "second binding" 9. (eval [| -1.; 2. |] loss);
        near "literal" (-0.5) (eval [||] (const (-0.5)));
        Alcotest.(check int) "union of roots" 5 (size [ b; loss; b ]));
    test "slots and missing bindings" (fun () ->
        let diff = add (input 1) (mul (const (-1.)) (input 0)) in
        near "distinct slots" 3. (eval [| 2.; 5. |] diff);
        invalid "input (-1)" (fun () -> input (-1));
        invalid "eval s1 - s0 with only s0 bound" (fun () -> eval [| 2. |] diff));
  ]

let reverse =
  [
    test "two uses of b and two paths to x" (fun () ->
        let x = input 0 and y = input 1 in
        let b = add (mul x y) x in
        let gs = gradient (mul b b) ~wrt:[ x; y ] in
        let check label = outputs near label [ "dx"; "dy" ] in
        check "x=2, y=3" [ 64.; 32. ] (List.map (eval [| 2.; 3. |]) gs);
        check "x=-1, y=2" [ -18.; 6. ] (List.map (eval [| -1.; 2. |]) gs));
    test "slot identity, request order and unused input" (fun () ->
        let y = input 1 in
        let loss = add (mul (input 0) y) (input 0) in
        let gs = gradient loss ~wrt:[ y; input 2; input 0; y ] in
        outputs near "equal values, different variables" [ "dy"; "unused"; "dx"; "dy again" ]
          [ 3.; 0.; 4.; 3. ] (List.map (eval [| 3.; 3.; 9. |]) gs));
    test "differentiate the generated program" (fun () ->
        let x = input 0 and y = input 1 in
        let dx f = List.hd (gradient f ~wrt:[ x ]) in
        let second = dx (dx (mul (mul x x) y)) in
        near "second derivative" (-6.) (eval [| 4.; -3. |] second));
  ]

let rewrites =
  [
    test "fold constants then remove both unit factors" (fun () ->
        let one = add (const 0.25) (const 0.75) in
        let half = const 0.5 in
        let roots = simplify [ mul one (mul (input 0) (mul half (const 2.))) ] in
        near "still x" (-2.) (eval [| -2. |] (List.hd roots));
        Alcotest.(check int) "one leaf" 1 (size roots));
    test "preserve sharing within and across outputs" (fun () ->
        let a = add (mul (input 0) (const 1.)) (input 1) in
        let roots = simplify [ a; mul a a; a ] in
        outputs near "simplify" [ "a"; "a * a"; "a again" ]
          [ 5.; 25.; 5. ] (List.map (eval [| 2.; 3. |]) roots);
        Alcotest.(check int) "two inputs, add, multiply" 4 (size roots);
        Alcotest.(check int) "stable size" 4 (size (simplify roots)));
    test "repeated squaring: graph sizes" (fun () ->
        let x = input 0 in
        let rec square n s =
          if n = 0 then s else square (n - 1) (mul s s)
        in
        Printf.printf "\nDepth  Original  Gradient  Simplified  After CSE\n%!";
        List.iter (fun depth ->
            let root = square depth x in
            let dx = gradient root ~wrt:[ x ] in
            let reduced = simplify dx in
            let shared = cse reduced in
            let before = size dx and after = size reduced in
            Printf.printf "%5d  %8d  %8d  %10d  %9d\n%!" depth (size [ root ]) before after (size shared);
            if after > before then
              Alcotest.failf "Depth %d: graph grew; check for lost sharing" depth;
            (* At x = 1, the derivative of x^(2^depth) is 2^depth. *)
            let expected = Float.ldexp 1. depth in
            List.iter (fun (stage, g) ->
                let actual = eval [| 1. |] (List.hd g) in
                if actual <> expected then
                  Alcotest.failf "Depth %d (%s): expected %.17g, got %.17g"
                    depth stage expected actual)
              [ ("gradient", dx); ("simplified", reduced); ("CSE", shared) ])
          [ 4; 8; 16; 32 ]);
    test "keep overflowing sums and products explicit" (fun () ->
        let big = const max_float in
        Alcotest.(check int) "sum" 2 (size (simplify [ add big big ]));
        Alcotest.(check int) "product" 3 (size (simplify [ mul big (const 2.) ])));
    test "CSE shares nested operations across roots without reordering" (fun () ->
        let x = input 0 and y = input 1 in
        let term a b = add (mul a b) (const 1.) in
        let roots = cse [ term x y; x; term x y; term y x ] in
        Alcotest.(check int) "two inputs, one literal, two products, two sums" 7 (size roots);
        outputs near "CSE" [ "xy + 1"; "x"; "xy + 1 again"; "yx + 1" ]
          [ 7.; 2.; 7.; 7. ] (List.map (eval [| 2.; 3. |]) roots));
    test "CSE preserves literal bits" (fun () ->
        let bits = [ 0L; Int64.min_int; 0x7ff8000000000001L; 0x7ff8000000000002L ] in
        let roots = cse (List.map (fun b -> const (Int64.float_of_bits b)) bits) in
        outputs Alcotest.(check int64) "literal bits" [ "+0"; "-0"; "NaN 1"; "NaN 2" ] bits
          (List.map (fun e -> Int64.bits_of_float (eval [||] e)) roots));
  ]

let training_outputs = [ "loss"; "dw"; "db"; "w'"; "b'" ]

let check_c names roots cases =
  let bindings, expected = List.split cases in
  Alcotest.(check int) "C root count" (List.length names) (List.length roots);
  let results = C_runner.run (emit_c roots) (List.length roots) bindings in
  let labels = List.mapi (fun i _ -> Printf.sprintf "binding %d" i) bindings in
  outputs (fun label -> outputs Alcotest.(check (float 2e-5)) label names)
    "C" labels expected results

let training_cases () =
  let batch = [ (1., 2.); (2., 1.); (4., 6.) ] in
  let p = Line.{ w = 1.; b = 0. } in
  let sample (p : Line.params) batch =
    let g = Line.gradient p batch and q = Line.step ~lr:0.01 p batch in
    let pairs = List.concat_map (fun (x, y) -> [ x; y ]) batch in
    (Array.of_list (p.w :: p.b :: pairs), [ Line.loss p batch; g.w; g.b; q.w; q.b ])
  in
  [ sample p batch; sample (Line.step ~lr:0.01 p batch) batch;
    sample { w = -0.5; b = 1. } [ (-2., 1.); (0., 3.); (1., -1.) ] ]

let codegen =
  [
    test "training graph vs Chapter 0" (fun () ->
        let roots = line_step () in
        List.iteri (fun i (env, expected) ->
            outputs near (Printf.sprintf "binding %d" i) training_outputs expected
              (List.map (eval env) roots)) (training_cases ()));
    test "C: shared roots in requested order" (fun () ->
        let a = add (mul (input 0) (input 1)) (const (-0.5)) in
        check_c [ "a"; "a * a"; "a again" ] [ a; mul a a; a ]
          [ ([| 3.; -2. |], [ -6.5; 42.25; -6.5 ]); ([| 2.; 1. |], [ 1.5; 2.25; 1.5 ]) ]);
    test "C: training step vs Chapter 0" (fun () ->
        let roots = line_step () in
        check_c training_outputs roots (training_cases ()));
    test "C: preserve small nonzero literals" (fun () ->
        (* Scale the result above check_c's absolute tolerance. *)
        check_c [ "1e-7 * x" ] [ mul (const 1e-7) (input 0) ] [ ([| 1e7 |], [ 1. ]) ]);
  ]

let cases = [ ("1A", graph); ("1B", reverse); ("1C", rewrites); ("1D", codegen) ]
