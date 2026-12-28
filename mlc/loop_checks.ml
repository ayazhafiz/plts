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
      List.iter (fun r -> observe "3A  %s: %s [%d,%d]\n" name (show_tag r.value) r.first r.last) ranges;
      Alcotest.(check (list (triple string int int))) "temporary, first write, last read"
        (List.map (fun (id,a,b) -> show_tag id,a,b) expected)
        (List.map (fun r -> show_tag r.value,r.first,r.last) ranges))

let live =
  let x = `Slot 0 and a = `Node 8 and b = `Node 0 and c = `Node 4 in
  let ab = [{write=a; reads=[x]}; {write=b; reads=[a;a]}] in
  [trace "input only" [x] [] [];
   trace "repeated operand, dead result" [] ab [a,0,1; b,1,1];
   trace "late read after a gap" [c] (ab @ [{write=c; reads=[a;b]}]) [a,0,2; b,1,2; c,2,3];
   trace "early output, repeated output, borrowed input" [a;x;a] (ab @ [{write=c; reads=[b]}])
     [a,0,3; b,1,2; c,2,2]]

let layout name shape root base expected =
  test name (fun () ->
      let v = view (check [|shape|] [root]) root in
      observe "3B  %s: %s strides %s\n" name (show_tag v.base) (show_shape v.strides);
      yes "view retains its backing value" (v.base = base.id);
      dims "steps in backing buffer" expected v.strides)

let x = input 0 and y = input 1
let views =
  let h = relu x in
  [layout "scalar to matrix" [] (expand x [2;3]) x [0;0];
   layout "transpose twice" [2;3] (transpose (transpose x)) x [3;1];
   layout "transpose then add leading axis" [2;3] (expand (transpose h) [5;3;2]) h [0;1;3];
   layout "expand then transpose" [1;3] (transpose (expand x [2;3])) x [1;0];
   layout "interior broadcast" [2;1;4] (expand x [3;2;5;4]) x [0;4;0;1]]

let emit g kernels plan =
  List.iter (fun k -> Printf.printf "b%d ← %s\n" (List.assoc k.dst plan) (show_kernel k)) kernels;
  let code = Loop_c.emit g kernels plan in
  print_endline code;
  code

let native ?fused name shapes inputs roots =
  test name (fun () ->
      let g = check shapes roots in
      let raw = lower g in
      let ks = match fused with
        | None -> raw
        | Some n ->
            let ks = fuse ~outputs:(Loops.outputs g) raw in
            count "surviving kernels" n (List.length ks); ks
      in
      observe "%s: %d → %d kernels\n" name (List.length raw) (List.length ks);
      let plan = List.mapi (fun i k -> k.dst,i) ks in
      let sizes = List.map (fun e -> numel (g.shape e.id)) roots in
      let code = emit g ks plan in
      let actual = C_runner.run_buffers code sizes [inputs] |> List.hd in
      buffers name (List.mapi (fun i _ -> Printf.sprintf "root %d" i) roots)
        (eval inputs g) actual)

let matrix = [|[2;3]|]
let data = [|[|-2.;0.;3.;4.;-5.;6.|]|]
let point =
  [native "scalar executes once" [|[]|] [|[|3.|]|] [mul x (const (-0.5))];
   native "borrowed input and repeated view output" matrix data [transpose x;x;transpose x];
   native "bias and both activation cases" [|[2;3];[3]|] [|data.(0);[|2.;-1.;3.|]|]
     (let z = add x (expand y [2;3]) in [relu z;positive z;mul z x])]

let fusion =
  let h = relu x in
  [native ~fused:1 "three stores become one" matrix data [positive (mul h x)];
   native ~fused:2 "two reads in one consumer" matrix data [add h h];
   native ~fused:3 "fan-out to two consumers" matrix data [add h x;mul x h];
   native ~fused:2 "view output pins its base" matrix data [transpose h;mul h x];
   native ~fused:2 "square transpose changes the address" [|[2;2]|] [|[|1.;2.;3.;4.|]|]
     [add (transpose h) x];
   native ~fused:1 "nonadjacent producer" matrix data [add h (positive x)]]

let reductions =
  [native ~fused:3 "keep both sides of a reduction" matrix data [relu (sum_to (relu x) [3])];
   native "interior reduction and scalar total" [|[2;2;3]|] [|Array.init 12 float_of_int|]
     [sum_to x [2;1];sum_to x []];
   native "rectangular product through two transposes" [|[3;2];[4;3]|]
     [|data.(0);Array.init 12 float_of_int|] [matmul (transpose x) (transpose y)];
   native "sum of broadcast view" matrix data [sum_to (expand (transpose x) [4;3;2]) [3;1]]]

let planned g =
  let outputs = Loops.outputs g in
  let raw = lower g in
  let ks = fuse ~outputs raw in
  let ranges = lifetimes ~outputs (steps ks) in
  let size id = numel (g.shape id) in
  let plan = allocate ~size ranges in
  let unique = List.sort_uniq Int.compare (List.map snd plan) in
  observe "3F  %d → %d kernels, %d buffers\n" (List.length raw) (List.length ks) (List.length unique);
  yes "XOR eliminates at least one store" (List.length ks < List.length raw);
  yes "XOR reuses at least one buffer" (List.length unique < List.length ks);
  emit g ks plan

let reuse = test "touching endpoints, different sizes and a reusable hole" (fun () ->
    let a = `Node 0 and b = `Node 1 and c = `Node 2 and d = `Node 3 in
    let size id = if id = c then 8 else 4 in
    let plan = allocate ~size [{value=a;first=0;last=1};{value=b;first=1;last=4};
                               {value=c;first=2;last=2};{value=d;first=3;last=4}] in
    count "one assignment per value" 4 (List.length plan);
    let buf id = List.assoc id plan in
    yes "touching intervals overlap" (buf a <> buf b);
    yes "size classes stay separate" (buf c <> buf a && buf c <> buf b);
    count "reuse expired 4-float buffer" (buf a) (buf d))

let cases fixture =
  ["3A",live; "3B",views; "3C",point; "3D",fusion; "3E",reductions;
   "3F",[reuse;xor "3F" planned fixture]]
