let set_signals () =
  Sys.set_signal 2

    (Sys.Signal_handle
       (fun _ ->
         print_newline ();
         Interpret.print_prompt ()))

let () =
  set_signals ();
  try Interpret.run_eval_loop ()
  with e ->
    print_endline (Printexc.to_string e);
    Interpret.run_eval_loop ()
