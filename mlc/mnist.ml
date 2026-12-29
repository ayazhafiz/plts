let () =
  let open Digits in
  let code = compile mnist ~lr in
  Printf.printf "%d %d %d %d %g\n%s" mnist.batch mnist.pixels mnist.hidden
    mnist.classes lr code
