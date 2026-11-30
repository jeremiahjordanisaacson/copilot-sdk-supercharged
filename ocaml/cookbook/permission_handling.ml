(* Cookbook: Permission Handling
   Demonstrates custom permission handling with selective approval. The
   handler is part of the session config: that sends permissions.request when
   the session is created, so the runtime asks it (permission.requested
   events). Approved is sent as "approve-once" and DeniedByUser as "reject". *)

open Copilot_sdk

(** A permission handler that approves read operations but
    denies everything else. *)
let selective_handler : Types.permission_request_handler =
  fun request _session_id ->
    let open Yojson.Safe.Util in
    let kind =
      try request |> member "kind" |> to_string with _ -> "unknown"
    in
    Printf.printf "Permission request: %s\n" kind;
    if kind = "read" then
      Lwt.return Types.{ decision = Approved; rules = None }
    else (
      Printf.printf "Denied permission: %s\n" kind;
      Lwt.return Types.{ decision = DeniedByUser; rules = None })

let () =
  Lwt_main.run
    (let open Lwt.Syntax in
     let client = Client.create () in
     let* () = Client.start client in

     (* Use the selective handler *)
     let config =
       { (Types.default_session_config ()) with on_permission_request = Some selective_handler }
     in
     let* session = Client.create_session ~config client in

     Session.on session (fun event ->
       (match event.event_type with
        | Types.AssistantMessage ->
          let open Yojson.Safe.Util in
          let content =
            try event.data |> member "content" |> to_string
            with _ -> ""
          in
          Printf.printf "Assistant: %s\n" content
        | Types.PermissionRequested ->
          Printf.printf "[Permission event received]\n"
        | _ -> ());
       Lwt.return_unit);

     let msg = Types.make_message "Read the file README.md and summarize it." in
     let* _response = Session.send_and_wait session msg in

     let* () = Client.disconnect_session client session in
     let* () = Client.stop client in
     Lwt.return_unit)
