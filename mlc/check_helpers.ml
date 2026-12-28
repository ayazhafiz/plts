let test name = Alcotest.test_case name `Quick
let near = Alcotest.check (Alcotest.float 1e-6)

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
