open Loops
open Schedule
open Check_helpers

let ints = Alcotest.(check (list int))

(* Compare every address in these small fixtures, independent of AST spelling. *)
let accesses axes v =
  let offsets = ref [] in
  Tensor.iter_coords axes (fun p -> offsets := Index.eval p (address v) :: !offsets);
  (v.base, !offsets)

let kernel =
  let trace k =
    let at = accesses k.iter_axes in
    (k.mode, k.dst_shape, k.iter_axes, at k.dst, map_expr at k.expr)
  in
  Alcotest.testable (fun f k -> Format.pp_print_string f (show_kernel k))
    (fun a b -> trace a = trace b)

let load n strides = Load (fixture (`Slot n) strides)

let product =
  {
    dst = fixture (`Node 0) [ 8; 1; 0 ];
    dst_shape = [ 6; 8 ];
    iter_axes = [ 6; 8; 5 ];
    mode = accumulating [2];
    expr = Mul (load 0 [ 5; 0; 1 ], load 1 [ 0; 1; 8 ]);
  }

let point =
  {
    dst = fixture (`Node 1) [ 3; 1 ];
    dst_shape = [ 2; 3 ];
    iter_axes = [ 2; 3 ];
    mode = Store;
    expr =
      Relu (Add (load 0 [ 1; 2 ], Mul (Positive (load 1 [ 0; 1 ]), Const 2.)));
  }

let scalar =
  {
    dst = fixture (`Node 2) [];
    dst_shape = [];
    iter_axes = [];
    mode = Store;
    expr = Const 1.;
  }

let permutations n =
  let rec go = function
    | [] -> [ [] ]
    | xs ->
        List.concat_map
          (fun i -> List.map (List.cons i) (go (List.filter (( <> ) i) xs)))
          xs
  in
  go (List.init n Fun.id)

(* Independent oracle: record which source offsets arrive at each output,
   in order. Enumerate coordinates, not the student's legality predicate. *)
let trace k strides axes =
  let result = Array.make (Tensor.numel k.dst_shape) [] in
  let src = Tensor.strides k.iter_axes in
  let rec visit x y = function
    | [] -> result.(y) <- x :: result.(y)
    | a :: more ->
        for i = 0 to List.nth k.iter_axes a - 1 do
          visit
            (x + (i * List.nth src a))
            (y + (i * List.nth strides a))
            more
        done
  in
  visit 0 0 axes;
  result

let reductions f =
  let axes = [ 2; 3; 2; 2 ] in
  for mask = 0 to 15 do
    let shape =
      List.mapi (fun i n -> if mask land (1 lsl i) = 0 then n else 1) axes
    in
    let strides =
      List.map2 (fun n s -> if n = 1 then 0 else s) shape (Tensor.strides shape)
    in
    let k =
      {
        dst = fixture product.dst.base strides;
        mode = accumulating (List.filter (fun i -> List.nth shape i = 1) [0;1;2;3]);
        dst_shape = shape;
        iter_axes = axes;
        expr = load 0 (Tensor.strides axes);
      }
    in
    let original = trace k strides [ 0; 1; 2; 3 ] in
    f k strides (fun p -> trace k strides p = original)
  done

let legality () =
  reductions (fun k strides valid ->
      List.iter
        (fun p ->
          let label =
            Printf.sprintf "dst=%s order=%s"
              (Tensor.show_shape strides)
              (Tensor.show_shape p)
          in
          Alcotest.(check bool) label (valid p) (legal k p))
        (permutations 4))

let greedy () =
  reductions (fun k strides valid ->
      let key p =
        List.rev_map
          (fun a ->
            let d = List.nth strides a in
            (d + List.nth (Tensor.strides k.iter_axes) a, d = 0, -a))
          p
      in
      let candidates = List.filter valid (permutations 4) in
      let best =
        List.hd (List.sort (fun a b -> compare (key a) (key b)) candidates)
      in
      ints ("greedy for dst=" ^ Tensor.show_shape strides) best (order k))

let native strategy =
  let open Tensor in
  let x = Scalar.input 0 and w = Scalar.input 1 and b = Scalar.input 2 in
  let z = matmul (transpose x) (transpose w) in
  let h = relu (Scalar.add z (expand b [ 6; 8 ])) in
  let g =
    check
      [| [ 5; 6 ]; [ 8; 5 ]; [ 8 ] |]
      [
        h;
        sum_to h [ 8 ];
        transpose z;
        sum_to h [];
        matmul (expand b [ 2; 8 ]) w;
      ]
  in
  let values n = Array.init n (fun i -> float ((((i * 7) + 3) mod 13) - 6)) in
  let data = [| values 30; values 40; values 8 |] in
  let actual =
    C_runner.run_buffers (compile strategy g) [ 48; 8; 48; 1; 10 ] [ data ]
  in
  outputs
    Alcotest.(check (array (float 0.)))
    "native"
    [
      "fused activation";
      "column sums";
      "transposed product";
      "total";
      "ragged fallback";
    ]
    (eval data g) (List.hd actual)

let training strategy =
  let m = Digits.{ batch = 4; pixels = 6; hidden = 8; classes = 4 } in
  let data =
    Array.map
      (fun s ->
        Array.init (Tensor.numel s) (fun i -> float ((i * 11 mod 17) - 8) /. 9.))
      (Digits.shapes m)
  in
  let run schedule =
    let code = Digits.compile ~schedule m ~lr:Digits.lr in
    C_runner.run_buffers code [ 1; 16; 48; 8; 32; 4 ]
      [ data; Array.map (Array.map ( ~-. )) data ]
  in
  List.iter2
    (outputs
       Alcotest.(check (array (float 0.)))
       "vs base"
       [ "loss"; "scores"; "W'"; "b'"; "V'"; "c'" ])
    (run Base) (run strategy)

let tiles = Alcotest.(list (pair int int))

let race search scores expected visited =
  let seen = ref [] in
  let measure tile =
    if List.mem tile !seen then Alcotest.fail "measured a tile twice";
    seen := tile :: !seen;
    match List.assoc_opt tile scores with
    | Some score -> score
    | None -> Alcotest.fail "measured a tile outside the search space"
  in
  let winner = search ~measure (List.map fst scores) in
  Alcotest.(check (pair int int)) "winner" expected winner;
  Alcotest.check tiles "measured tiles"
    (List.sort compare visited)
    (List.sort compare !seen)

(* Different paths can name the same schedule. Only its name affects timing. *)
let search_graph width graph expected visited =
  let lookup name = List.assoc name graph in
  let seen = ref [] in
  let measure (_, name) =
    if List.mem name !seen then Alcotest.failf "timed %s twice" name;
    seen := name :: !seen;
    fst (lookup name)
  in
  let children (path, name) =
    List.map (fun child -> (name :: path, child)) (snd (lookup name))
  in
  let _, winner =
    Tune.Search.beam ~width ~key:snd ~measure ~children ([], "S")
  in
  Alcotest.(check string) "winning schedule" expected winner;
  Alcotest.(check (list string)) "timed keys" visited (List.sort compare !seen)

let outlined k capacities sizes expected =
  let p, actual = Tune.outline ~size:(fun id -> List.assoc id capacities) k in
  ints "input capacities in slot order" sizes actual;
  Alcotest.(check (list kernel)) "single kernel" [expected] p.kernels;
  let result = fixture k.dst.base (Tensor.strides k.dst_shape) in
  Alcotest.(check (list (pair (list int) (testable (fun f v ->
      Format.pp_print_string f (show_view v)) (fun a b -> accesses k.dst_shape a = accesses k.dst_shape b)))))
    "dense result view" [k.dst_shape, result] p.outputs;
  p

let strategy = Alcotest.testable (fun f -> function
    | Base -> Format.fprintf f "base" | Greedy -> Format.fprintf f "greedy"
    | Tiled -> Format.fprintf f "tiled"
    | Blocked (h,w) -> Format.fprintf f "%dx%d" h w) (=)

let local_race budget scores expected =
  let seen = ref [] in
  let measure s =
    seen := s :: !seen;
    match List.assoc_opt s scores with
    | Some v -> v
    | None -> Alcotest.fail "unexpected strategy for 6x8 output with depth 5"
  in
  let actual = Tune.choose ~budget ~measure product in
  Alcotest.(check (list strategy)) "strategies timed, with multiplicity"
    (List.sort compare (List.map fst scores)) (List.sort compare !seen);
  Alcotest.check strategy "local winner" expected actual

let context_race initial trials expected =
  let remaining = ref trials in
  let decisions = Alcotest.(list (pair int strategy)) in
  let tag = List.map (fun (i,s) -> `Node i,s) in
  let check label want got =
    Alcotest.check decisions label want (List.map (function
        | `Node i,s -> i,s | `Slot _,_ -> Alcotest.fail "expected a destination") got)
  in
  let measure plan = match !remaining with
    | [] -> Alcotest.fail "unexpected extra full-step timing"
    | (want,score) :: rest ->
        check "full plan offered to clock" want plan;
        remaining := rest;
        score
  in
  check "selected plan" expected (Tune.refine ~measure (tag initial));
  Alcotest.(check int) "unmeasured trials" 0 (List.length !remaining)

let cases =
  [
    ( "5A",
      [
        test "non-self-inverse cycle moves all three views" (fun () ->
            Alcotest.check kernel "k,i,j"
              {
                product with
                iter_axes = [ 5; 6; 8 ];
                mode = accumulating [0];
                dst = fixture product.dst.base [ 0; 8; 1 ];
                expr = Mul (load 0 [ 1; 5; 0 ], load 1 [ 8; 0; 1 ]);
              }
              (permute product [ 2; 0; 1 ]));
        test "fused tree, transpose, broadcast and constant" (fun () ->
            Alcotest.check kernel "j,i"
              {
                point with
                iter_axes = [ 3; 2 ];
                dst = fixture point.dst.base [ 1; 3 ];
                expr =
                  Relu
                    (Add
                       ( load 0 [ 2; 1 ],
                         Mul (Positive (load 1 [ 1; 0 ]), Const 2.) ));
              }
              (permute point [ 1; 0 ]));
        test "rank zero" (fun () ->
            Alcotest.check kernel "scalar" scalar (permute scalar []));
        test "reject short, duplicate, negative and out of range" (fun () ->
            List.iter
              (fun p ->
                invalid (Tensor.show_shape p) (fun () -> permute product p))
              [
                [ 0; 1 ]; [ 0; 1; 2; 3 ]; [ 0; 1; 1 ]; [ -1; 0; 1 ]; [ 0; 1; 3 ];
              ]);
      ] );
    ( "5B",
      [
        test "384 schedules compared with per-output traces" legality;
        test "one reduction, six legal traversals" (fun () ->
            List.iter
              (fun p ->
                Alcotest.(check bool)
                  (Tensor.show_shape p) true (legal product p))
              (permutations 3));
        test "strict policy retains even a singleton reduction axis" (fun () ->
            let k =
              {
                scalar with
                mode = accumulating [0;1];
                iter_axes = [ 1; 3 ];
                dst = fixture scalar.dst.base [ 0; 0 ];
                expr = load 0 [ 3; 1 ];
              }
            in
            Alcotest.(check bool) "two zero strides" false (legal k [ 1; 0 ]));
      ] );
    ( "5C",
      [
        test "stride sum counts destination and each load occurrence" (fun () ->
            let costs k = List.mapi (fun i _ -> cost k i) k.iter_axes in
            let check = Alcotest.(check (list (pair int int))) in
            check "product" [ (13, 0); (2, 0); (9, 1) ] (costs product);
            check "nested" [ (4, 0); (4, 0) ] (costs point);
            check "twice"
              [ (5, 0); (5, 0) ]
              (costs
                 { point with expr = Add (load 0 [ 1; 2 ], load 0 [ 1; 2 ]) }));
        test "equal costs put the larger axis inside" (fun () ->
            ints "tie retains order" [ 0; 1 ] (order point));
        test "independent beats equal-cost reduction" (fun () ->
            let sum =
              {
                point with
                mode = accumulating [1];
                dst_shape = [ 2 ];
                dst = fixture point.dst.base [ 1; 0 ];
                expr = load 0 [ 0; 1 ];
              }
            in
            ints "independent beats equal-cost reduction" [ 1; 0 ] (order sum));
        test "scalar has no loops" (fun () -> ints "scalar" [] (order scalar));
        test "product emits each axis once" (fun () ->
            ints "i,k,j" [ 0; 2; 1 ] (order product));
        test "full sum keeps both reduction axes in order" (fun () ->
            let sum =
              {
                scalar with
                mode = accumulating [0;1];
                iter_axes = [ 2; 3 ];
                dst = fixture scalar.dst.base [ 0; 0 ];
                expr = load 0 [ 3; 1 ];
              }
            in
            ints "row before column" [ 0; 1 ] (order sum));
        test "cheapest eligible axis, all rank-four reduction masks" greedy;
        test "movement counts distance in either direction" (fun () ->
            let k = { point with expr = load 0 [ -3; 1 ] } in
            Alcotest.(check (pair int int))
              "three forward, three backward" (6, 0) (cost k 0));
      ] );
    ( "5D",
      [
        test "strided products and reductions in C" (fun () -> native Greedy);
        test "all six SGD outputs on two batches" (fun () -> training Greedy);
      ] );
    ( "5E",
      [
        test "split a strided input and a broadcast together" (fun () ->
            Alcotest.check kernel "row split"
              {
                point with
                iter_axes = [ 1; 2; 3 ];
                dst = fixture point.dst.base [ 6; 3; 1 ];
                expr =
                  Relu
                    (Add
                       ( load 0 [ 2; 1; 2 ],
                         Mul (Positive (load 1 [ 0; 0; 1 ]), Const 2.) ));
              }
              (split point ~axis:0 ~factor:2));
        test "unit factor retains both axes, even on a reduction" (fun () ->
            Alcotest.check kernel "k becomes k_outer, k_inner"
              {
                product with
                iter_axes = [ 6; 8; 5; 1 ];
                mode = accumulating [2;3];
                dst = fixture product.dst.base [ 8; 1; 0; 0 ];
                expr = Mul (load 0 [ 5; 0; 1; 1 ], load 1 [ 0; 1; 8; 8 ]);
              }
              (split product ~axis:2 ~factor:1));
        test "reject partial tile, bad factor and missing axis" (fun () ->
            List.iter
              (fun (axis, factor) ->
                invalid (Printf.sprintf "axis=%d factor=%d" axis factor)
                  (fun () -> split product ~axis ~factor))
              [ (0, 4); (1, 0); (1, -1); (3, 2); (-1, 2) ]);
        test "2 by 4 tiles preserve physical shape" (fun () ->
            Alcotest.check kernel "io,jo,k,ii,jj"
              {
                product with
                iter_axes = [ 3; 2; 5; 2; 4 ];
                dst = fixture product.dst.base [ 16; 4; 0; 8; 1 ];
                expr = Mul (load 0 [ 10; 0; 1; 5; 0 ], load 1 [ 0; 4; 8; 0; 1 ]);
              }
              (tile product));
        test "tiled transposes, reductions and fallback" (fun () ->
            native Tiled);
        test "tiled training step" (fun () -> training Tiled);
      ] );
    ( "5F",
      [
        test "blocked transposed operands and multiple tiles" (fun () ->
            native (Blocked (2, 4)));
        test "blocked forward and backward products" (fun () ->
            training (Blocked (2, 4)));
      ] );
    ( "6A",
      [
        test "one row, eight columns: transposes and fallback" (fun () ->
            native (Blocked (1, 8)));
        test "non-square budget boundary and non-power-of-two dimensions"
          (fun () ->
            Alcotest.check tiles "6x12, budget 4"
              [ (1, 1); (1, 2); (1, 4); (2, 1); (2, 2) ]
              (List.sort compare (Tune.candidates ~rows:6 ~cols:12 ~budget:4)));
        test "odd columns and an exact row split" (fun () ->
            Alcotest.check tiles "8x5, budget 8"
              [ (1, 1); (2, 1); (4, 1); (8, 1) ]
              (List.sort compare (Tune.candidates ~rows:8 ~cols:5 ~budget:8)));
        test "no zero-sized tiles" (fun () ->
            Alcotest.check tiles "zero budget" []
              (Tune.candidates ~rows:2 ~cols:8 ~budget:0));
        test "overflowing tile areas cannot sneak under budget" (fun () ->
            let side = 1 lsl (Sys.int_size / 2) in
            Alcotest.check tiles "only 1x1 fits one accumulator"
              [ (1, 1) ]
              (Tune.candidates ~rows:side ~cols:side ~budget:1));
      ] );
    ( "6B",
      [
        test "maximize throughput, not the last measurement" (fun () ->
            race Tune.best
              [ ((1, 1), 3.); ((1, 2), 9.); ((2, 1), 5.) ]
              (1, 2)
              [ (1, 1); (1, 2); (2, 1) ]);
        test "lexicographically smallest tile wins ties" (fun () ->
            race Tune.best
              [ ((2, 2), 8.); ((1, 4), 8.) ]
              (1, 4)
              [ (2, 2); (1, 4) ]);
        test "empty grid" (fun () ->
            invalid "empty" (fun () -> Tune.best ~measure:(Fun.const 1.) []));
      ] );
    ( "6C",
      [
        test "narrow beam prunes a promising branch" (fun () ->
            race (Tune.beam ~width:1)
              [
                ((1, 1), 1.);
                ((2, 1), 8.);
                ((1, 2), 7.);
                ((1, 4), 12.);
                ((2, 2), 6.);
              ]
              (2, 1)
              [ (1, 1); (2, 1); (1, 2); (2, 2) ]);
        test "wider beam finds a late win and measures shared children once"
          (fun () ->
            race (Tune.beam ~width:2)
              [
                ((1, 1), 10.);
                ((2, 1), 8.);
                ((1, 2), 7.);
                ((1, 4), 12.);
                ((2, 2), 6.);
              ]
              (1, 4)
              [ (1, 1); (2, 1); (1, 2); (1, 4); (2, 2) ]);
        test "ties keep the smaller parent; an isolated tile is unreachable"
          (fun () ->
            race (Tune.beam ~width:1)
              [
                ((2, 1), 5.);
                ((1, 1), 1.);
                ((1, 2), 5.);
                ((4, 1), 9.);
                ((8, 8), 20.);
              ]
              (1, 2)
              [ (1, 1); (1, 2); (2, 1) ]);
        test "invalid width" (fun () ->
            invalid "width=0" (fun () ->
                Tune.beam ~width:0 ~measure:(Fun.const 1.) [ (1, 1) ]));
      ] );
    ( "6D",
      [
        test "grid: distinct keys, first representative, ties by key" (fun () ->
            let seen = ref [] in
            let measure (path, _) =
              seen := path :: !seen;
              7.
            in
            let winner =
              Tune.Search.best ~key:snd ~measure
                [ (0, "B"); (2, "A"); (1, "A"); (3, "B") ]
            in
            Alcotest.(check (pair int string)) "first A" (2, "A") winner;
            ints "timed paths" [ 0; 2 ] (List.sort compare !seen));
        test "grid: empty input" (fun () ->
            invalid "no states" (fun () ->
                Tune.Search.best ~key:String.length ~measure:(Fun.const 1.) []));
        test "beam: swapping twice returns to the start" (fun () ->
            search_graph 1
              [ ("S", (9., [ "A" ])); ("A", (2., [ "S" ])) ]
              "S" [ "A"; "S" ]);
        test "beam: two paths reach D, then D improves on the start" (fun () ->
            search_graph 2
              [
                ("S", (9., [ "A"; "B" ]));
                ("A", (2., [ "D" ]));
                ("B", (3., [ "D" ]));
                ("D", (12., []));
              ]
              "D" [ "A"; "B"; "D"; "S" ]);
        test "beam: a pruned key cannot reenter through a later round"
          (fun () ->
            search_graph 1
              [
                ("S", (1., [ "B"; "A" ]));
                ("A", (4., [ "B" ]));
                ("B", (4., [ "C" ]));
                ("C", (12., []));
              ]
              "A" [ "A"; "B"; "S" ]);
        test "beam: tied scores across rounds use keys, not paths" (fun () ->
            search_graph 1
              [ ("S", (3., [ "A" ])); ("A", (3., [])) ]
              "A" [ "A"; "S" ]);
        test "beam: reject negative width before timing" (fun () ->
            invalid "width=-1" (fun () ->
                Tune.Search.beam ~width:(-1) ~key:Fun.id
                  ~children:(Fun.const [])
                  ~measure:(fun _ -> Alcotest.fail "timed start")
                  "S"));
      ] );
    ("6E", [
      test "two views share one original allocation" (fun () ->
          let a strides = Load (fixture (`Node 7) strides) in
          let k = {point with dst_shape=[2;2]; iter_axes=[2;2];
                   dst=fixture point.dst.base [2;1]; expr=Add(a [2;1], a [1;2])} in
          let p = outlined k [`Node 7, 8] [8]
              {k with expr=Add(load 0 [2;1], load 0 [1;2])} in
          let code = emit ~plan:[k.dst.base,0] p in
          let result = C_runner.run_buffers code [4] [[|[|1.;2.;5.;9.;0.;0.;0.;0.|]|]] in
          Alcotest.(check (list (list (array (float 0.))))) "A plus its transpose"
            [[[|2.;7.;7.;18.|]]] result);
      test "node 7 and slot 7 differ; left load gets slot zero" (fun () ->
          let k = {product with expr=Mul(Load (fixture (`Node 7) [5;0;1]),load 7 [0;1;8])} in
          ignore (outlined k [`Slot 7,40; `Node 7,30] [30;40] product));
      test "nested activation and broadcast preserve strides" (fun () ->
          let k = {point with expr=Relu (Add(load 9 [1;2], Mul(Positive(load 3 [0;1]),Const 2.)))} in
          ignore (outlined k [`Slot 9,6; `Slot 3,3] [6;3] point));
      test "scalar constant needs no inputs" (fun () -> ignore (outlined scalar [] [] scalar)) ]);
    ("6F", [
      test "use output axes, not depth; include greedy and exact budget" (fun () ->
          local_race 4 [Greedy,8.; Blocked(1,1),1.; Blocked(2,1),3.;
                        Blocked(1,2),4.; Blocked(1,4),10.; Blocked(2,2),10.] (Blocked(1,4)));
      test "greedy wins an exact tie" (fun () ->
          local_race 1 [Blocked(1,1),5.; Greedy,5.] Greedy);
      test "no affordable tiles still leaves greedy" (fun () -> local_race 0 [Greedy,3.] Greedy);
      test "two identical shapes can have different clocks" (fun () ->
          local_race 1 [Greedy,2.; Blocked(1,1),3.] (Blocked(1,1));
          local_race 1 [Greedy,4.; Blocked(1,1),3.] Greedy) ]);
    ("6G", [
      test "equal shapes, different tags, shuffled decisions and repeated outputs" (fun () ->
          let other = {product with dst={product.dst with base=`Node 9}} in
          let out = [6;8], fixture product.dst.base [8;1] in
          let p = {kernels=[product;point;other]; outputs=[out;out]} in
          let q = Tune.compose [`Node 9,Blocked(1,4); `Node 0,Blocked(2,2)] p in
          Alcotest.(check (list kernel)) "schedule by destination, retain execution order"
            [transform (Blocked(2,2)) product; transform Greedy point;
             transform (Blocked(1,4)) other] q.kernels;
          Alcotest.(check bool) "unchanged outputs" true (q.outputs = p.outputs));
      test "unlisted products use greedy" (fun () ->
          let q = Tune.compose [] {kernels=[product];outputs=[]} in
          Alcotest.(check (list kernel)) "fallback" [transform Greedy product] q.kernels);
      test "mixed native forward and backward match the six base outputs" (fun () ->
          let g = Digits.graph Digit_checks.tiny ~lr:Digits.lr in
          let _,p,plan = plan g in
          let choices = List.filter is_product p.kernels |> List.mapi (fun i k ->
              k.dst.base, if i mod 2 = 0 then Blocked(1,1) else Greedy) in
          let run code = C_runner.run_buffers code [1;4;6;3;6;2] [Digit_checks.data] |> List.hd in
          outputs Alcotest.(check (array (float 0.))) "mixed vs base"
            ["loss";"scores";"W'";"b'";"V'";"c'"] (run (compile Base g))
            (run (emit ~block ~plan (Tune.compose choices p)))) ]);
    ("6H", [
      test "keep an improvement, reject a regression, skip existing greedy" (fun () ->
          let a = [8,Blocked(2,2); 5,Greedy; 3,Blocked(1,4)] in
          let b = [8,Greedy; 5,Greedy; 3,Blocked(1,4)] in
          let c = [8,Greedy; 5,Greedy; 3,Greedy] in
          context_race a [a,10.;b,13.;c,12.] b);
      test "a tie retains the incumbent for the next trial" (fun () ->
          let a = [2,Blocked(1,2); 1,Blocked(2,1)] in
          let b = [2,Greedy; 1,Blocked(2,1)] and c = [2,Blocked(1,2); 1,Greedy] in
          context_race a [a,8.;b,8.;c,11.] c);
      test "only the initial timing when all decisions are greedy" (fun () ->
          context_race [4,Greedy] [[4,Greedy],2.] [4,Greedy]) ]);
  ]
