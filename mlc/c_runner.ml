(* Compile once and call the same generated function with several bindings. *)
let run code outputs bindings =
  let src = Filename.temp_file "mlc" ".c" in
  let bin = src ^ ".exe" and data = src ^ ".txt" in
  let cleanup () =
    List.iter (fun p -> if Sys.file_exists p then Sys.remove p) [ src; bin; data ]
  in
  Fun.protect ~finally:cleanup (fun () ->
      Out_channel.with_open_text src (fun ch ->
          let print fmt = Printf.fprintf ch fmt in
          print "#include <stdio.h>\n%s\nint main(void) {\n" code;
          List.iter (fun env ->
              print "{ const float *in[] = {";
              Array.iter (fun v -> print "(const float[]){%h}," v) env;
              print "0}; float *out[] = {";
              for _ = 1 to outputs do print "(float[]){0}," done;
              print "}; run(in, out);\n";
              for i = 0 to outputs - 1 do
                print "printf(\"%%.9g\\n\", out[%d][0]);\n" i
              done;
              print "}\n") bindings;
          print "return 0; }\n");
      let q = Filename.quote in
      let cmd = Printf.sprintf "cc -std=c99 -O2 -ffp-contract=off %s -o %s && %s > %s"
          (q src) (q bin) (q bin) (q data) in
      if Sys.command cmd <> 0 then failwith "C compilation or execution failed";
      In_channel.with_open_text data (fun ch ->
          List.map (fun _ -> List.init outputs (fun _ -> float_of_string (input_line ch))) bindings))
