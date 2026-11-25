(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* Two handlers of one signal, the first raising. The second must still run,
   and the exception must come out of the loop. *)

let () =
  (* A hang shows as a failure. *)
  ignore (Unix.alarm 30);
  let second_runs = ref 0 in
  let first =
    Lwt_unix.on_signal Sys.sigusr1 (fun _ -> failwith "first handler")
  in
  let second = Lwt_unix.on_signal Sys.sigusr1 (fun _ -> incr second_runs) in
  Unix.kill (Unix.getpid ()) Sys.sigusr1;
  let raised =
    match Lwt_main.run (Lwt_unix.sleep 0.05) with
    | () -> None
    | exception Failure msg -> Some msg
  in
  (* Anything left over is handled now. *)
  (try Lwt_main.run (Lwt_unix.sleep 0.05) with Failure _ -> ());
  Lwt_unix.disable_signal_handler first;
  Lwt_unix.disable_signal_handler second;
  if !second_runs <> 1
  then begin
    Printf.eprintf
      "FAILED: the handler after the one that raises ran %d times, not once\n"
      !second_runs;
    exit 1
  end;
  if raised <> Some "first handler"
  then begin
    prerr_endline "FAILED: the exception of the first handler does not come out";
    exit 1
  end;
  print_endline "signal handlers that raise: ok"
