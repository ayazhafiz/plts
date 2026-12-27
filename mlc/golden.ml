let () =
  let mode = ref `Print and files = ref [] in
  Arg.parse [ ("-i", Arg.Unit (fun () -> mode := `Update), "Refresh inline snapshots");
              ("--check", Arg.Unit (fun () -> mode := `Check), "Diff without writing") ]
    (fun f -> files := f :: !files) "golden [-i | --check] [file.mlc ...]";
  let failed = ref false in
  let process file =
    let write path text = Out_channel.with_open_bin path (fun ch -> output_string ch text) in
    try
      let text = In_channel.with_open_bin file In_channel.input_all in
      let actual = Snapshot.render_file text in
      match !mode with
      | `Print -> print_string actual
      | `Update -> if actual <> text then write file actual
      | `Check when text = actual -> ()
      | `Check ->
          failed := true;
          Printf.eprintf "%s: snapshot differs\n%!" file;
          let tmp = Filename.temp_file "mlc" ".actual" in
          Fun.protect ~finally:(fun () -> Sys.remove tmp) (fun () ->
              write tmp actual;
              let cmd = Printf.sprintf "diff -u -- %s %s" (Filename.quote file) (Filename.quote tmp) in
              if Sys.command cmd > 1 then failwith "could not run diff")
    with Failure msg | Invalid_argument msg | Sys_error msg ->
      failed := true;
      Printf.eprintf "%s: %s\n" file msg
  in
  match !files, !mode with
  | [], `Print -> (try print_string (Snapshot.render_file (In_channel.input_all stdin))
                   with Failure msg | Invalid_argument msg -> prerr_endline msg; exit 1)
  | [], _ -> failwith "expected at least one snapshot file"
  | files, _ -> List.iter process (List.rev files); if !failed then exit 1
