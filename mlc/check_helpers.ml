let test name = Alcotest.test_case name `Quick
let near = Alcotest.check (Alcotest.float 1e-6)

(* The only representation-dependent pieces of the old fixtures. In 7B53
   pass the axes to Accumulate. In 7B54 use {base; index = ...} and v.index. *)
let accumulating (_axes : int list) = Loops.Accumulate
let affine strides =
  List.mapi (fun i s -> Index.Scale (Index.Axis i, s)) strides
  |> List.fold_left Index.add (Index.Int 0)
let fixture base strides : Loops.view = { base; strides }
let address (v : Loops.view) = affine v.strides

let check_offsets label shape strides v =
  Tensor.iter_coords shape (fun coords ->
      let expected = List.fold_left2 (fun p i s -> p + (i * s)) 0 coords strides in
      Alcotest.(check int) (label ^ " at " ^ Tensor.show_shape coords) expected
        (Index.eval coords (address v)))

let invalid ?(show = fun _ -> "returned normally") label f =
  match f () with
  | exception Invalid_argument _ -> ()
  | exception exn ->
      Alcotest.failf "%s: expected Invalid_argument, got %s" label
        (Printexc.to_string exn)
  | result -> Alcotest.failf "%s: expected Invalid_argument, %s" label (show result)

let outputs check label names expected actual =
  if List.compare_lengths names expected <> 0 then
    Alcotest.failf "%s: missing output labels for test fixture" label;
  if List.compare_lengths expected actual <> 0 then
    Alcotest.failf "%s: expected %d outputs (%s), got %d" label
      (List.length expected) (String.concat ", " names) (List.length actual);
  List.iter2
    (fun name (want, got) -> check (label ^ ": " ^ name) want got)
    names (List.combine expected actual)
