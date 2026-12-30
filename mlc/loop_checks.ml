open Scalar
open Tensor
open Loops
open Check_helpers
open Tensor_checks

let count = Alcotest.(check int)
let yes label = Alcotest.(check bool) label true

let trace name outputs steps expected =
  test name (fun () ->
      let ranges = lifetimes ~outputs steps in
      List.iter
        (fun r ->
          observe "3A  %s: %s [%d,%d]\n" name (show_tag r.value) r.first r.last)
        ranges;
      Alcotest.(check (list (triple string int int)))
        "temporary, first write, last read"
        (List.map (fun (id, a, b) -> (show_tag id, a, b)) expected)
        (List.map (fun r -> (show_tag r.value, r.first, r.last)) ranges))

let live =
  let x = `Slot 0 and a = `Node 8 and b = `Node 0 and c = `Node 4 in
  let ab = [ { write = a; reads = [ x ] }; { write = b; reads = [ a; a ] } ] in
  [
    trace "input only" [ x ] [] [];
    trace "repeated operand, dead result" [] ab [ (a, 0, 1); (b, 1, 1) ];
    trace "late read after a gap" [ c ]
      (ab @ [ { write = c; reads = [ a; b ] } ])
      [ (a, 0, 2); (b, 1, 2); (c, 2, 3) ];
    trace "early output, repeated output, borrowed input" [ a; x; a ]
      (ab @ [ { write = c; reads = [ b ] } ])
      [ (a, 0, 3); (b, 1, 2); (c, 2, 2) ];
    trace "same tags, reversed write order" [ a ]
      [ { write = b; reads = [ x ] }; { write = a; reads = [ b ] } ]
      [ (b, 0, 1); (a, 1, 2) ];
  ]

let layout name shape root base expected =
  test name (fun () ->
      let program = lower (check [| shape |] [ root ]) in
      let v =
        match program.outputs with
        | [ (_, v) ] -> v
        | outputs -> Alcotest.failf "expected one output, got %d" (List.length outputs)
      in
      observe "3B  %s: %s strides %s\n" name (show_tag v.base)
        (show_shape v.strides);
      yes "view retains its backing value" (v.base = base.id);
      dims "steps in backing buffer" expected v.strides)

let x = input 0
and y = input 1

let views =
  let h = relu x in
  let totals = sum_to x [ 1; 3 ] in
  let product = matmul x (transpose x) in
  let sums = sum_to x [ 3 ] in
  [
    layout "scalar to matrix" [] (expand x [ 2; 3 ]) x [ 0; 0 ];
    layout "transpose twice" [ 2; 3 ] (transpose (transpose x)) x [ 3; 1 ];
    layout "transpose then add leading axis" [ 2; 3 ]
      (expand (transpose h) [ 5; 3; 2 ])
      h [ 0; 1; 3 ];
    layout "expand then transpose" [ 1; 3 ]
      (transpose (expand x [ 2; 3 ]))
      x [ 1; 0 ];
    layout "interior broadcast" [ 2; 1; 4 ]
      (expand x [ 3; 2; 5; 4 ])
      x [ 0; 4; 0; 1 ];
    layout "preserve an unchanged singleton stride" [ 1; 3 ]
      (expand x [ 5; 1; 3 ])
      x [ 0; 3; 1 ];
    layout "transpose reads the reduction result" [ 2; 3 ] (transpose totals)
      totals [ 1; 3 ];
    layout "matmul result drops the contraction axis" [ 2; 3 ] product product
      [ 2; 1 ];
    layout "column sums return a vector" [ 2; 3 ] sums sums [ 1 ];
  ]

let inspect program plan =
  print_endline (show_program program);
  let code = emit ~plan program in
  print_endline code;
  code

let lowering =
  let schedule_case name shapes roots expected =
    test name (fun () ->
        let program = lower (check shapes roots) in
        print_endline (show_program program);
        let row s = (show_tag s.write, List.map show_tag s.reads) in
        Alcotest.(check (list (pair string (list string))))
          "writes and reads" (List.map row expected)
          (List.map row (steps program)))
  in
  let h = relu x in
  let z = add (transpose h) (expand y [ 3; 2 ]) in
  let square = mul z z and c = const 2. in
  let sum = add x y in
  [
    schedule_case "a returned view needs no temporary"
      [| [ 2; 3 ] |]
      [ transpose x ]
      [];
    schedule_case "literal has one write and no reads" [||] [ c ]
      [ { write = c.id; reads = [] } ];
    schedule_case "views read their owners, repeated roots share work"
      [| [ 2; 3 ]; [ 2 ] |]
      [ square; h; square ]
      [
        { write = h.id; reads = [ x.id ] };
        { write = z.id; reads = [ h.id; y.id ] };
        { write = square.id; reads = [ z.id; z.id ] };
      ];
    schedule_case "addition reads both inputs and writes only the sum"
      [| [ 3 ]; [ 3 ] |] [ sum ]
      [ { write = sum.id; reads = [ x.id; y.id ] } ];
    test "scalar and pointwise kernels use their own loop bounds" (fun () ->
        let scaled = mul (expand c [ 3; 2 ]) z in
        let p = lower (check [| [ 2; 3 ]; [ 2 ] |] [ scaled ]) in
        let axes e =
          (List.find (fun k -> k.dst.base = e.id) p.kernels).iter_axes
        in
        dims "scalar literal" [] (axes c);
        dims "ReLU before transpose" [ 2; 3 ] (axes h);
        dims "addition after transpose" [ 3; 2 ] (axes z);
        dims "multiply by expanded scalar" [ 3; 2 ] (axes scaled));
  ]

let native ?fused name shapes inputs roots =
  test name (fun () ->
      let g = check shapes roots in
      let raw = lower g in
      let program =
        match fused with
        | None -> raw
        | Some n ->
            let p = fuse raw in
            count "surviving kernels" n (List.length (steps p));
            p
      in
      let plan = List.mapi (fun i s -> (s.write, i)) (steps program) in
      observe "%s: %d → %d kernels\n" name
        (List.length (steps raw))
        (List.length plan);
      let sizes = List.map (fun e -> numel (g.shape e.id)) roots in
      let code = inspect program plan in
      let actual = C_runner.run_buffers code sizes [ inputs ] |> List.hd in
      buffers name
        (List.mapi (fun i _ -> Printf.sprintf "root %d" i) roots)
        (eval inputs g) actual)

let matrix = [| [ 2; 3 ] |]
let data = [| [| -2.; 0.; 3.; 4.; -5.; 6. |] |]

let point =
  [
    native "scalar executes once" [| [] |] [| [| 3. |] |]
      [ mul x (const (-0.5)) ];
    native "borrowed input and repeated view output" matrix data
      [ transpose x; x; transpose x ];
    native "bias and both activation cases"
      [| [ 2; 3 ]; [ 3 ] |]
      [| data.(0); [| 2.; -1.; 3. |] |]
      (let z = add x (expand y [ 2; 3 ]) in
       [ relu z; positive z; mul z x ]);
  ]

let fusion =
  let h = relu x in
  [
    native ~fused:1 "three stores become one" matrix data [ positive (mul h x) ];
    native ~fused:2 "two reads in one consumer" matrix data [ add h h ];
    native ~fused:3 "fan-out to two consumers" matrix data [ add h x; mul x h ];
    native ~fused:2 "view output pins its base" matrix data
      [ transpose h; mul h x ];
    native ~fused:2 "square transpose changes the address"
      [| [ 2; 2 ] |]
      [| [| 1.; 2.; 3.; 4. |] |]
      [ add (transpose h) x ];
    native ~fused:1 "nonadjacent producer" matrix data [ add h (positive x) ];
    native ~fused:3 "keep both sides of a reduction" matrix data
      [ relu (sum_to h [ 3 ]) ];
  ]

let reductions =
  [
    native "finish each sum before ReLU" matrix data [ relu (sum_to x [ 3 ]) ];
    native "interior reduction and scalar total"
      [| [ 2; 2; 3 ] |]
      [| Array.init 12 float_of_int |]
      [ sum_to x [ 2; 1 ]; sum_to x [] ];
    native "rectangular product through two transposes"
      [| [ 3; 2 ]; [ 4; 3 ] |]
      [| data.(0); Array.init 12 float_of_int |]
      [ matmul (transpose x) (transpose y) ];
    native "sum of broadcast view" matrix data
      [ sum_to (expand (transpose x) [ 4; 3; 2 ]) [ 3; 1 ] ];
    native "contiguous dot product sums products"
      [| [ 1; 2 ]; [ 2; 1 ] |]
      [| [| 2.; 3. |]; [| 4.; 5. |] |]
      [ matmul x y ];
  ]

let planned g =
  let before, optimized, plan = Loops.plan g in
  let after = List.length optimized.kernels in
  let unique = List.sort_uniq Int.compare (List.map snd plan) in
  observe "3G  %d → %d kernels, %d buffers\n" before after (List.length unique);
  yes "XOR eliminates at least one store" (after < before);
  yes "XOR reuses at least one buffer" (List.length unique < after);
  inspect optimized plan

let reuse =
  test "touching endpoints, different sizes and a reusable hole" (fun () ->
      let a = `Node 0 and b = `Node 1 and c = `Node 2 and d = `Node 3 in
      let size id = if id = c then 8 else 4 in
      let plan =
        allocate ~size
          [
            { value = a; first = 0; last = 1 };
            { value = b; first = 1; last = 4 };
            { value = c; first = 2; last = 2 };
            { value = d; first = 3; last = 4 };
          ]
      in
      count "one assignment per value" 4 (List.length plan);
      let buf id = List.assoc id plan in
      yes "touching intervals overlap" (buf a <> buf b);
      yes "size classes stay separate" (buf c <> buf a && buf c <> buf b);
      count "reuse expired 4-float buffer" (buf a) (buf d))

let cases fixture =
  [
    ("3A", live);
    ("3B", views);
    ("3C", lowering);
    ("3D", point);
    ("3E", reductions);
    ("3F", fusion);
    ("3G", [ reuse; xor "3G" planned fixture ]);
  ]
