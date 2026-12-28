open Scalar
open Tensor
open Check_helpers

let dims = Alcotest.(check (list int))
let buffers = outputs Alcotest.(check (array (float 1e-7)))

(* Alcotest captures each case's output and exits after reporting results. *)
let observations = Buffer.create 256
let observe fmt = Printf.bprintf observations fmt
let () = at_exit (fun () -> Buffer.output_buffer stderr observations)

let values a =
  "["
  ^ String.concat "," (Array.to_list (Array.map (Printf.sprintf "%.9g") a))
  ^ "]"

let shapes label names inputs roots expected =
  let graph = check inputs roots in
  outputs dims label names expected (List.map (fun e -> graph.shape e.id) roots)

let reject inputs e =
  let rec pp ppf node = pp_op pp ppf node.op in
  let context =
    Format.asprintf "%a with inputs %s" pp e ([%show: shape array] inputs)
  in
  invalid context
    ~show:(fun graph -> "inferred " ^ show_shape (graph.shape e.id))
    (fun () -> check inputs [ e ])

let layout =
  [
    test "scalar and cube" (fun () ->
        Alcotest.(check int) "scalar" 1 (numel []);
        dims "scalar strides" [] (strides []);
        Alcotest.(check int) "scalar address" 0 (offset [] []);
        let s = [ 2; 3; 4 ] in
        let n = numel s and steps = strides s and i = offset s [ 1; 1; 2 ] in
        observe "2A  [2,3,4]: numel=%d strides=[%s] offset[1,1,2]=%d\n" n
          (String.concat "," (List.map string_of_int steps))
          i;
        Alcotest.(check int) "volume" 24 n;
        dims "strides" [ 12; 4; 1 ] steps;
        Alcotest.(check int) "address" 18 i);
    test "reject wraparound, bad axes and bad ranks" (fun () ->
        Alcotest.(check int) "largest valid size" max_int (numel [ max_int ]);
        List.iter
          (fun s ->
            let i = List.map (fun _ -> 0) s in
            invalid ("numel " ^ show_shape s) (fun () -> numel s);
            invalid ("strides " ^ show_shape s) (fun () -> strides s);
            invalid
              ("offset " ^ show_shape s ^ " " ^ show_shape i)
              (fun () -> offset s i))
          [ [ 0 ]; [ -1; 2 ]; [ max_int; 2 ]; [ (max_int / 2) + 2; 4 ] ];
        List.iter
          (fun i ->
            invalid
              ("offset [2; 3] " ^ show_shape i)
              (fun () -> offset [ 2; 3 ] i))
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
        shapes "batch 2 shape"
          [ "z"; "transpose (relu z)"; "positive z"; "constant" ]
          [| [ 2; 3 ]; [ 3; 4 ] |]
          roots
          [ [ 2; 4 ]; [ 4; 2 ]; [ 2; 4 ]; [] ]);
    test "reject before evaluation" (fun () ->
        let a = input 0 and b = input 1 in
        List.iter
          (reject [| [ 2; 3 ]; [ 1; 3 ] |])
          [
            matmul a b; add a b; mul a (const 1.); transpose (const 0.); input 2;
          ];
        reject [| [ 2; 0 ] |] a;
        (* The final [max_int; 1] fits, but the intermediate [max_int; 2] does not. *)
        reject
          [| [ max_int; 1 ]; [ 1; 2 ]; [ 2; 1 ] |]
          (matmul (matmul a b) (input 2)));
    test "typed matrix product snapshot" (fun () ->
        let actual = Snapshot.render_file Typed_fixture.text in
        let ir =
          String.split_on_char '\n' actual
          |> List.filter (String.starts_with ~prefix:"> ")
          |> String.concat "\n"
        in
        observe "2B  %s\n" ir;
        Alcotest.(check string) "typed IR" Typed_fixture.text actual);
  ]

let forward =
  [
    test "rebind x: mixed signs, then zeros" (fun () ->
        let p = matmul (input 0) (input 1) in
        let g =
          check
            [| [ 2; 3 ]; [ 3; 1 ] |]
            [ p; transpose p; relu p; positive p; p ]
        in
        let run x = eval [| x; [| 1.; -2.; 3. |] |] g in
        let names =
          [
            "x @ w";
            "Transpose(x @ w)";
            "Relu(x @ w)";
            "Positive(x @ w), 1 only for values > 0";
            "x @ w again";
          ]
        in
        let binding label x expected =
          let actual = run x in
          (match actual with
          | p :: _ :: r :: mask :: _ ->
              observe "2C  %s: x @ w=%s relu=%s positive=%s\n" label (values p)
                (values r) (values mask)
          | _ -> ());
          buffers label names expected actual
        in
        let v = [| 6.; -4. |] in
        binding "first run (mixed signs)"
          [| 1.; 2.; 3.; 0.; 2.; 0. |]
          [ v; v; [| 6.; 0. |]; [| 1.; 0. |]; v ];
        let z = [| 0.; 0. |] in
        binding "second run (x is all zeros)" (Array.make 6 0.)
          [ z; z; z; z; z ]);
    test "transpose actually moves data" (fun () ->
        let x = input 0 in
        let t = transpose x in
        let g =
          check [| [ 2; 3 ] |] [ t; matmul x t; add x (mul x x); const 2. ]
        in
        buffers "row major"
          [ "transpose x"; "x @ transpose x"; "x + x*x"; "constant" ]
          [
            [| 1.; 4.; 2.; 5.; 3.; 6. |];
            [| 14.; 32.; 32.; 77. |];
            [| 2.; 6.; 12.; 20.; 30.; 42. |];
            [| 2. |];
          ]
          (eval [| [| 1.; 2.; 3.; 4.; 5.; 6. |] |] g));
    test "return x directly: validate each binding" (fun () ->
        let g = check [| [ 2; 3 ] |] [ input 0 ] in
        let x = [| 1.; 2.; 3.; 4.; 5.; 6. |] in
        buffers "six elements" [ "x" ] [ x ] (eval [| x |] g);
        invalid "missing slot 0" (fun () -> eval [||] g);
        List.iter
          (fun n ->
            invalid (Printf.sprintf "slot 0: [2; 3] needs 6 elements, got %d" n)
              (fun () -> eval [| Array.make n 0. |] g))
          [ 1; 7 ]);
  ]

let movement =
  [
    test "repeat a row, sum columns, sum rows, sum all" (fun () ->
        let a = input 0 and b = input 1 in
        let bias = expand b [ 2; 3 ] in
        let z = add a bias in
        let roots =
          [
            bias;
            z;
            sum_to z [ 1; 3 ];
            sum_to z [ 2; 1 ];
            sum_to z [];
            expand (const 2.) [ 2; 1 ];
          ]
        in
        let env = [| [ 2; 3 ]; [ 1; 3 ] |] in
        let names =
          [
            "expand b";
            "z";
            "sum_to [1; 3]";
            "sum_to [2; 1]";
            "sum_to []";
            "expand scalar";
          ]
        in
        shapes "shape" names env roots
          [ [ 2; 3 ]; [ 2; 3 ]; [ 1; 3 ]; [ 2; 1 ]; []; [ 2; 1 ] ];
        let actual =
          eval
            [| [| 1.; 2.; 3.; 4.; 5.; 6. |]; [| 10.; 20.; 30. |] |]
            (check env roots)
        in
        (match actual with
        | bias :: z :: sums :: _ ->
            observe "2D  expand b=%s z=a+expand b=%s sum_to z [1,3]=%s\n"
              (values bias) (values z) (values sums)
        | _ -> ());
        buffers "values" names
          [
            [| 10.; 20.; 30.; 10.; 20.; 30. |];
            [| 11.; 22.; 33.; 14.; 25.; 36. |];
            [| 25.; 47.; 69. |];
            [| 66.; 75. |];
            [| 141. |];
            [| 2.; 2. |];
          ]
          actual);
    test "shape rules for Expand and Sum_to" (fun () ->
        let x = input 0 in
        List.iter
          (reject [| [ 2; 3 ] |])
          [
            expand x [ 3; 2 ];
            sum_to x [ 3; 2 ];
            sum_to x [ 2 ];
            expand x [ 2; 3; 1 ];
          ];
        reject [| [ 2 ] |] (expand x [ 2; 3 ]);
        reject [| [ 1; 3 ] |] (expand x [ 3 ]);
        reject [| [ 3 ] |] (sum_to x [ 1; 3 ]);
        let expect name op src dst =
          let root = op x dst in
          let label = Printf.sprintf "%s %s -> %s" name (show_shape src) (show_shape dst) in
          match (check [| src |] [ root ]).shape root.id with
          | actual when actual = dst -> None
          | actual -> Some (label ^ ": inferred " ^ show_shape actual)
          | exception Invalid_argument reason -> Some (label ^ ": " ^ reason)
        in
        let failures =
          List.concat_map
            (fun (small, large) ->
              [ expect "Expand" expand small large; expect "Sum_to" sum_to large small ])
            [
              ([ 2; 3 ], [ 2; 3 ]);
              ([ 1; 3 ], [ 2; 3 ]);
              ([ 3 ], [ 2; 3 ]);
              ([ 2; 1 ], [ 2; 2; 3 ]);
              ([], [ 2; 3 ]);
            ]
          |> List.filter_map Fun.id
        in
        List.iter prerr_endline failures;
        if failures <> [] then
          Alcotest.failf "%d valid shape checks failed" (List.length failures));
    test "leading axis and interior singleton" (fun () ->
        let x = expand (input 0) [ 2; 2; 3 ] in
        buffers "round trip scales by six" [ "sum_to [2; 1]" ]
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
        let names = [ "db"; "dx"; "disconnected slot 2"; "db again" ] in
        shapes "gradient shape" names env gs
          [ [ 1; 2 ]; [ 2; 2 ]; [ 3 ]; [ 1; 2 ] ];
        let db = [| 10.; 6. |] in
        let actual =
          eval
            [| [| 1.; 0.; 2.; 4. |]; [| 1.; -1. |]; Array.make 3 9. |]
            (check env gs)
        in
        (match actual with
        | db :: dx :: unused :: _ ->
            observe "2E  db=%s dx=%s disconnected=%s\n" (values db) (values dx)
              (values unused)
        | _ -> ());
        buffers "gradient" names
          [ db; [| 4.; 0.; 6.; 6. |]; Array.make 3 0.; db ]
          actual);
    test "both sides of a contraction and transpose" (fun () ->
        let a = input 0 and b = input 1 in
        let env = [| [ 2; 3 ]; [ 1; 3 ] |] in
        let l = sum_to (matmul a (transpose b)) [] in
        let gs = gradient env l ~wrt:[ a; b ] in
        let names = [ "da"; "db" ] in
        shapes "gradient shape" names env gs [ [ 2; 3 ]; [ 1; 3 ] ];
        buffers "gradient" names
          [ [| 2.; 3.; 4.; 2.; 3.; 4. |]; [| 5.; 7.; 9. |] ]
          (eval
             [| [| 1.; 2.; 3.; 4.; 5.; 6. |]; [| 2.; 3.; 4. |] |]
             (check env gs)));
    test "zero slope at zero and scalar loss only" (fun () ->
        let x = input 0 and env = [| [ 3 ] |] in
        invalid "gradient of non-scalar loss x:[3]" (fun () ->
            gradient env x ~wrt:[ x ]);
        let gs = gradient env (sum_to (relu x) []) ~wrt:[ x ] in
        buffers "ReLU mask" [ "dx" ]
          [ [| 0.; 0.; 1. |] ]
          (eval [| [| -1.; 0.; 3. |] |] (check env gs)));
    test "Positive has zero slope below, at and above zero" (fun () ->
        let x = input 0 and env = [| [ 3 ] |] in
        let gs = gradient env (sum_to (positive x) []) ~wrt:[ x ] in
        shapes "Positive" [ "dx" ] env gs [ [ 3 ] ];
        buffers "sum(Positive(x))" [ "dx" ] [ [| 0.; 0.; 0. |] ]
          (eval [| [| -1.; 0.; 3. |] |] (check env gs)));
    test "Positive blocks the entire path through x + x" (fun () ->
        let x = input 0 and env = [| [ 3 ] |] in
        let loss = sum_to (positive (add x x)) [] in
        let gs = gradient env loss ~wrt:[ x ] in
        buffers "sum(Positive(x + x))" [ "dx" ] [ [| 0.; 0.; 0. |] ]
          (eval [| [| -1.; 0.; 3. |] |] (check env gs)));
    test "Positive leaves the other use of a shared node intact" (fun () ->
        let x = input 0 and env = [| [ 3 ] |] in
        let h = add x x in
        let gs = gradient env (sum_to (add h (positive h)) []) ~wrt:[ x ] in
        buffers "sum(h + Positive(h)), h = x + x" [ "dx" ] [ [| 2.; 2.; 2. |] ]
          (eval [| [| -1.; 0.; 3. |] |] (check env gs)));
  ]

let xor lab emit fixture =
  test "two optimized updates against 0F" (fun () ->
      let x, y, initial, lr = fixture () in
      let flat a = Array.concat (Array.to_list a) in
      let pack Network.{ w; b; v; c } = [ flat w; b; flat v; c ] in
      let params = [ [ 2; 8 ]; [ 1; 8 ]; [ 8; 1 ]; [ 1; 1 ] ] in
      let env = Array.of_list ([ 4; 2 ] :: [ 4; 1 ] :: params) in
      let raw = xor_step ~lr in
      let simple = simplify raw in
      let roots = cse simple in
      observe "%s  nodes: raw=%d simplify=%d cse=%d\n" lab (size raw) (size simple)
        (size roots);
      let names = [ "loss"; "dw"; "db"; "dv"; "dc"; "w'"; "b'"; "v'"; "c'" ] in
      List.iter
        (fun (stage, rs) ->
          shapes (stage ^ " shape") names env rs (([] :: params) @ params))
        [ ("raw", raw); ("simplify", simple); ("CSE", roots) ];
      let g = check env roots in
      let step i p bindings =
        let next = Network.step ~lr p x y in
        let expected =
          ([| Network.loss p x y |] :: pack (Network.gradient p x y))
          @ pack next
        in
        let inputs = Array.of_list (flat x :: flat y :: bindings) in
        let actual = eval inputs g in
        (match actual with
        | [| loss |] :: _ -> observe "%s  step %d loss=%.9g\n" lab i loss
        | _ -> ());
        buffers (Printf.sprintf "step %d" i) names expected actual;
        (next, List.filteri (fun i _ -> i >= 5) actual, (inputs, expected))
      in
      let next, bindings, first = step 1 initial (pack initial) in
      let _, _, second = step 2 next bindings in
      let inputs, expected = List.split [ first; second ] in
      let sizes = List.map numel ([] :: params @ params) in
      let compiled = C_runner.run_buffers (emit g) sizes inputs in
      let compare = outputs Alcotest.(check (array (float 2e-5))) in
      outputs (fun label -> compare label names) "C99" [ "step 1"; "step 2" ]
        expected compiled)

let cases fixture =
  [
    ("2A", layout);
    ("2B", typing);
    ("2C", forward);
    ("2D", movement);
    ("2E", ad);
    ("2F", [ xor "2F" Tensor_c.emit fixture ]);
  ]
