(* Copyright (c) Microsoft Corporation. All rights reserved. *)

(* Conformance client for the protocol conformance suite
   (test/conformance/README.md). It uses only the SDK's public API, so it also
   shows a complete custom tool, permission, tool progress and ask_user flow. *)

open Copilot_sdk
open Lwt.Syntax

let tool_prompt = "Use encrypt_string to encrypt this string: Hello"

let ask_user_prompt =
  "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my \
   response before continuing."

let string_member key (json : Yojson.Safe.t) =
  match json with
  | `Assoc fields -> (match List.assoc_opt key fields with Some (`String s) -> s | _ -> "")
  | _ -> ""

let () =
  let scenario = Option.value (Sys.getenv_opt "CONFORMANCE_SCENARIO") ~default:"" in
  let work_dir = Sys.getenv_opt "CONFORMANCE_WORK_DIR" in
  let limit =
    Option.value (Option.bind (Sys.getenv_opt "CONFORMANCE_TIMEOUT_SECONDS") int_of_string_opt) ~default:180
  in
  let wait_seconds = float_of_int (max 10 (limit - 20)) in
  let tool_calls = ref [] in
  let permission_requests = ref [] in
  let progress_messages = ref [] in
  let user_input_requests = ref [] in
  let final_message = ref "" in
  let session_error = ref None in
  let record items item = items := !items @ [ item ] in
  (* Progress notes on stderr; the runner shows them when a scenario fails. *)
  let note message = prerr_endline ("[conformance] " ^ message) in
  let run () =
    if not (List.mem scenario [ "tools"; "permission-reject"; "tool-progress"; "ask-user" ]) then
      Lwt.fail_with ("unknown scenario: " ^ scenario)
    else begin
      let ask_user = scenario = "ask-user" in
      (* The CLI comes from COPILOT_CLI_PATH and inherits this process's
         environment; no token is configured. *)
      let client = Client.create () in
      note "starting the client";
      let* () = Client.start client in
      note "client started";
      Lwt.finalize
        (fun () ->
          let definition, handler =
            Tools.define_tool ~name:"encrypt_string" ~description:"Encrypts a string"
              ~parameters:
                (Tools.make_object_schema
                   ~properties:[ Tools.make_string_param ~name:"input" ~description:"String to encrypt" () ]
                   ~required:[ "input" ] ())
              (fun (invocation : Types.tool_invocation) ->
                record tool_calls
                  (`Assoc
                    [ ("name", `String invocation.Types.tool_name)
                    ; ("arguments", invocation.Types.arguments)
                    ]);
                let* () =
                  if scenario = "tool-progress" then Session.report_progress invocation "encrypting"
                  else Lwt.return_unit
                in
                Lwt.return
                  (Types.make_tool_result
                     (String.uppercase_ascii (string_member "input" invocation.Types.arguments))))
          in
          let on_permission (request : Yojson.Safe.t) (_session_id : string) =
            record permission_requests (`Assoc [ ("kind", `String (string_member "kind" request)) ]);
            Lwt.return
              Types.
                { decision = (if scenario = "permission-reject" then DeniedByUser else Approved)
                ; rules = None
                }
          in
          let on_user_input (request : Types.user_input_request) =
            record user_input_requests (`Assoc [ ("question", `String request.Types.uir_question) ]);
            Lwt.return (Types.make_user_input_response ~was_freeform:false "Option A")
          in
          let config =
            { (Types.default_session_config ()) with
              model = Some "claude-sonnet-4.5"
            ; working_directory = work_dir
            ; streaming = false
            ; tools = (if ask_user then [] else [ definition ])
            ; on_permission_request = Some on_permission
            ; on_user_input_request = (if ask_user then Some on_user_input else None)
            }
          in
          let* session = Client.create_session ~config client in
          note ("session created: " ^ Session.session_id session);
          if not ask_user then Session.register_tool session "encrypt_string" handler;
          (* Subscribe before sending; sub-agent events (non-empty agentId) are ignored. *)
          let idle, idle_resolver = Lwt.wait () in
          Session.on session (fun (event : Types.session_event) ->
            (match event.Types.agent_id with
             | Some agent_id when agent_id <> "" -> ()
             | _ ->
               (match event.Types.event_type with
                | Types.AssistantMessage -> final_message := string_member "content" event.Types.data
                | Types.Unknown "tool.execution_progress" ->
                  record progress_messages (`String (string_member "progressMessage" event.Types.data))
                | Types.SessionError ->
                  if !session_error = None then
                    session_error := Some (string_member "message" event.Types.data)
                | Types.SessionIdle -> if Lwt.is_sleeping idle then Lwt.wakeup_later idle_resolver ()
                | _ -> ()));
            Lwt.return_unit);
          let* () =
            Session.send session (Types.make_message (if ask_user then ask_user_prompt else tool_prompt))
          in
          note "prompt sent";
          let* () = idle in
          note "session idle";
          Lwt.return_unit)
        (fun () -> Lwt.catch (fun () -> Client.stop client) (fun _ -> Lwt.return_unit))
    end
  in
  let outcome =
    Lwt_main.run
      (Lwt.catch
         (fun () ->
           let* () =
             (* Give up before the runner's limit so the result line explains a hang. *)
             Lwt.pick
               [ run ()
               ; (let* () = Lwt_unix.sleep wait_seconds in
                  Lwt.fail_with "timed out waiting for session.idle")
               ]
           in
           Lwt.return_none)
         (fun exn -> Lwt.return_some exn))
  in
  let error =
    match outcome, !session_error with
    | _, Some message -> `String ("session.error: " ^ message)
    | None, None -> `Null
    | Some (Failure message), None -> `String message
    | Some exn, None -> `String (Printexc.to_string exn)
  in
  let result =
    `Assoc
      [ ("scenario", `String scenario)
      ; ("toolCalls", `List !tool_calls)
      ; ("permissionRequests", `List !permission_requests)
      ; ("progressMessages", `List !progress_messages)
      ; ("userInputRequests", `List !user_input_requests)
      ; ("finalMessage", `String !final_message)
      ; ("error", error)
      ]
  in
  print_string ("CONFORMANCE_RESULT " ^ Yojson.Safe.to_string result ^ "\n");
  flush stdout
