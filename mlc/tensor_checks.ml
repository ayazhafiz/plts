open Scalar
open Tensor
open Scalar_checks

let dims = Alcotest.(check (list int))
let buffers = Alcotest.(check (list (array (float 1e-7))))

let shapes inputs roots expected =
  let graph = check inputs roots in
  List.iter2
    (fun e want -> dims "root shape" want (graph.shape e.id))
    roots expected

let layout =
  [
    test "scalar and cube" (fun () ->
        Alcotest.(check int) "scalar" 1 (numel []);
        dims "scalar strides" [] (strides []);
        Alcotest.(check int) "scalar address" 0 (offset [] []);
        let s = [ 2; 3; 4 ] in
        Alcotest.(check int) "volume" 24 (numel s);
        dims "strides" [ 12; 4; 1 ] (strides s);
        Alcotest.(check int) "address" 18 (offset s [ 1; 1; 2 ]));
    test "reject wraparound, bad axes and bad ranks" (fun () ->
        Alcotest.(check int) "largest valid size" max_int (numel [ max_int ]);
        List.iter
          (fun s ->
            invalid (fun () -> numel s);
            invalid (fun () -> strides s);
            invalid (fun () -> offset s (List.map (fun _ -> 0) s)))
          [ [ 0 ]; [ -1; 2 ]; [ max_int; 2 ]; [ (max_int / 2) + 2; 4 ] ];
        List.iter
          (fun i -> invalid (fun () -> offset [ 2; 3 ] i))
          [ [ 0; 3 ]; [ 1; -1 ]; [ 2; 0 ]; [ 1 ]; [ 0; 1; 0 ] ]);
  ]

let typing =
  [
    test "one DAG, two batch sizes" (fun () ->
        let z = matmul (input 0) (input 1) in
        let roots = [ z; transpose (relu z); positive z; const 1. ] in
        let batch n = check [| [ n; 3 ]; [ 3; 4 ] |] roots in
        let small = batch 2 and large = batch 32 in
        dims "large" [ 32; 4 ] (large.shape z.id);
        dims "small" [ 2; 4 ] (small.shape z.id);
        shapes
          [| [ 2; 3 ]; [ 3; 4 ] |]
          roots
          [ [ 2; 4 ]; [ 4; 2 ]; [ 2; 4 ]; [] ]);
    test "reject before evaluation" (fun () ->
        let a = input 0 and b = input 1 in
        List.iter
          (fun e -> invalid (fun () -> check [| [ 2; 3 ]; [ 1; 3 ] |] [ e ]))
          [
            matmul a b; add a b; mul a (const 1.); transpose (const 0.); input 2;
          ];
        invalid (fun () -> check [| [ 2; 0 ] |] [ a ]));
  ]

let forward =
  [
    test "rectangular product, transpose, repeated root and new binding"
      (fun () ->
        let p = matmul (input 0) (input 1) in
        let g =
          check
            [| [ 2; 3 ]; [ 3; 1 ] |]
            [ p; transpose p; relu p; positive p; p ]
        in
        let run x = eval [| x; [| 1.; -2.; 3. |] |] g in
        let v = [| 6.; -4. |] in
        buffers "negative"
          [ v; v; [| 6.; 0. |]; [| 1.; 0. |]; v ]
          (run [| 1.; 2.; 3.; 0.; 2.; 0. |]);
        let z = [| 0.; 0. |] in
        buffers "zero" [ z; z; z; z; z ] (run (Array.make 6 0.));
        invalid (fun () -> run [| 0. |]));
    test "transpose actually moves data" (fun () ->
        let x = input 0 in
        let t = transpose x in
        let g =
          check [| [ 2; 3 ] |] [ t; matmul x t; add x (mul x x); const 2. ]
        in
        buffers "row major"
          [
            [| 1.; 4.; 2.; 5.; 3.; 6. |];
            [| 14.; 32.; 32.; 77. |];
            [| 2.; 6.; 12.; 20.; 30.; 42. |];
            [| 2. |];
          ]
          (eval [| [| 1.; 2.; 3.; 4.; 5.; 6. |] |] g));
  ]

let movement =
  [
    test "repeat a row, sum columns, sum rows, sum all" (fun () ->
        let a = input 0 and b = input 1 in
        let z = add a (expand b [ 2; 3 ]) in
        let roots =
          [
            z;
            sum_to z [ 1; 3 ];
            sum_to z [ 2; 1 ];
            sum_to z [];
            expand (const 2.) [ 2; 1 ];
          ]
        in
        let env = [| [ 2; 3 ]; [ 1; 3 ] |] in
        shapes env roots [ [ 2; 3 ]; [ 1; 3 ]; [ 2; 1 ]; []; [ 2; 1 ] ];
        buffers "axis"
          [
            [| 11.; 22.; 33.; 14.; 25.; 36. |];
            [| 25.; 47.; 69. |];
            [| 66.; 75. |];
            [| 141. |];
            [| 2.; 2. |];
          ]
          (eval
             [| [| 1.; 2.; 3.; 4.; 5.; 6. |]; [| 10.; 20.; 30. |] |]
             (check env roots)));
    test "equal element counts do not imply expansion" (fun () ->
        let x = input 0 in
        List.iter
          (fun e -> invalid (fun () -> check [| [ 2; 3 ] |] [ e ]))
          [
            expand x [ 3; 2 ];
            sum_to x [ 3; 2 ];
            sum_to x [ 2 ];
            expand x [ 2; 3; 1 ];
          ]);
    test "leading axis and interior singleton" (fun () ->
        let x = expand (input 0) [ 2; 2; 3 ] in
        buffers "round trip scales by six"
          [ [| 12.; 30. |] ]
          (eval [| [| 2.; 5. |] |] (check [| [ 2; 1 ] |] [ sum_to x [ 2; 1 ] ])));
  ]

let ad =
  [
    test "shared bias, repeated request and disconnected slot" (fun () ->
        let x = input 0 and b = input 1 in
        let z = relu (add x (expand b [ 2; 2 ])) in
        let env = [| [ 2; 2 ]; [ 1; 2 ]; [ 3 ] |] in
        let gs = gradient env (sum_to (mul z z) []) ~wrt:[ b; x; input 2; b ] in
        shapes env gs [ [ 1; 2 ]; [ 2; 2 ]; [ 3 ]; [ 1; 2 ] ];
        let db = [| 10.; 6. |] in
        buffers "grads"
          [ db; [| 4.; 0.; 6.; 6. |]; Array.make 3 0.; db ]
          (eval
             [| [| 1.; 0.; 2.; 4. |]; [| 1.; -1. |]; Array.make 3 9. |]
             (check env gs)));
    test "both sides of a contraction and transpose" (fun () ->
        let a = input 0 and b = input 1 in
        let env = [| [ 2; 3 ]; [ 1; 3 ] |] in
        let l = sum_to (matmul a (transpose b)) [] in
        let gs = gradient env l ~wrt:[ a; b ] in
        shapes env gs [ [ 2; 3 ]; [ 1; 3 ] ];
        buffers "grads"
          [ [| 2.; 3.; 4.; 2.; 3.; 4. |]; [| 5.; 7.; 9. |] ]
          (eval
             [| [| 1.; 2.; 3.; 4.; 5.; 6. |]; [| 2.; 3.; 4. |] |]
             (check env gs)));
    test "zero slope at zero and scalar loss only" (fun () ->
        let x = input 0 and env = [| [ 3 ] |] in
        invalid (fun () -> gradient env x ~wrt:[ x ]);
        let gs = gradient env (sum_to (relu x) []) ~wrt:[ x ] in
        buffers "mask"
          [ [| 0.; 0.; 1. |] ]
          (eval [| [| -1.; 0.; 3. |] |] (check env gs)));
  ]

let xor fixture =
  test "two optimized updates against 0F" (fun () ->
      let x, y, initial, lr = fixture () in
      let flat a = Array.concat (Array.to_list a) in
      let pack Network.{ w; b; v; c } = [ flat w; b; flat v; c ] in
      let params = [ [ 2; 8 ]; [ 1; 8 ]; [ 8; 1 ]; [ 1; 1 ] ] in
      let env = Array.of_list ([ 4; 2 ] :: [ 4; 1 ] :: params) in
      let raw = xor_step ~lr in
      let simple = simplify raw in
      let roots = cse simple in
      List.iter
        (fun rs -> shapes env rs (([] :: params) @ params))
        [ raw; simple; roots ];
      let g = check env roots in
      let step p bindings =
        let next = Network.step ~lr p x y in
        let expected =
          ([| Network.loss p x y |] :: pack (Network.gradient p x y))
          @ pack next
        in
        let actual = eval (Array.of_list (flat x :: flat y :: bindings)) g in
        buffers "loss, gradients and updates" expected actual;
        (next, List.filteri (fun i _ -> i >= 5) actual)
      in
      let next, bindings = step initial (pack initial) in
      ignore (step next bindings))

let cases fixture =
  [
    ("2A", layout);
    ("2B", typing);
    ("2C", forward);
    ("2D", movement);
    ("2E", ad);
    ("2F", [ xor fixture ]);
  ]
