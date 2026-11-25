(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A notification still pending at a fork. The child keeps the notification
   buffer, but the wake-up went to the parent's descriptor, so the child must
   write one to its own, or its loop never reads the buffer. *)

let () =
  (* A hang shows as a failure. *)
  ignore (Unix.alarm 30);
  let received = ref 0 in
  let id = Lwt_unix.make_notification (fun () -> incr received) in
  (* Pending: the loop has not run since. *)
  Lwt_unix.send_notification id;
  match Lwt_unix.fork () with
  | 0 ->
      Lwt_main.run (Lwt_unix.sleep 0.2);
      Unix._exit (if !received = 1 then 0 else 1)
  | child ->
      let _, status = Unix.waitpid [] child in
      Lwt_main.run (Lwt_unix.sleep 0.05);
      Lwt_unix.stop_notification id;
      if status <> Unix.WEXITED 0
      then begin
        prerr_endline
          "FAILED: the child does not receive the notification pending at the fork";
        exit 1
      end;
      if !received <> 1
      then begin
        Printf.eprintf "FAILED: the parent received it %d times, not once\n"
          !received;
        exit 1
      end;
      print_endline "a notification pending at a fork: ok"
