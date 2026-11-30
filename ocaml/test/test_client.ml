(* Copyright (c) Microsoft Corporation. All rights reserved. *)

(** Alcotest tests for the Copilot OCaml SDK. *)

open Copilot_sdk

(* ========================================================================== *)
(* Types tests                                                                *)
(* ========================================================================== *)

let test_connection_state_to_string () =
  Alcotest.(check string) "disconnected"
    "disconnected"
    (Types.connection_state_to_string Disconnected);
  Alcotest.(check string) "connecting"
    "connecting"
    (Types.connection_state_to_string Connecting);
  Alcotest.(check string) "connected"
    "connected"
    (Types.connection_state_to_string Connected);
  Alcotest.(check string) "error"
    "error"
    (Types.connection_state_to_string Error)

let test_tool_result_type_roundtrip () =
  let types =
    [ Types.Success; Failure; Rejected; Denied; Timeout ]
  in
  List.iter
    (fun t ->
      let s = Types.tool_result_type_to_string t in
      let t' = Types.tool_result_type_of_string s in
      Alcotest.(check string)
        (Printf.sprintf "roundtrip %s" s)
        s
        (Types.tool_result_type_to_string t'))
    types

let test_reasoning_effort_to_string () =
  Alcotest.(check string) "low" "low"
    (Types.reasoning_effort_to_string Low);
  Alcotest.(check string) "medium" "medium"
    (Types.reasoning_effort_to_string Medium);
  Alcotest.(check string) "high" "high"
    (Types.reasoning_effort_to_string High);
  Alcotest.(check string) "xhigh" "xhigh"
    (Types.reasoning_effort_to_string Xhigh)

let test_default_session_config () =
  let config = Types.default_session_config () in
  Alcotest.(check bool) "streaming default" true config.streaming;
  Alcotest.(check bool) "no model" true (config.model = None);
  Alcotest.(check bool) "no system_prompt" true (config.system_prompt = None);
  Alcotest.(check bool) "empty tools" true (config.tools = [])

let test_make_message () =
  let msg = Types.make_message "Hello" in
  Alcotest.(check string) "prompt" "Hello" msg.prompt;
  Alcotest.(check bool) "no mode" true (msg.mode = None);
  let msg2 = Types.make_message ~mode:"chat" "Hello" in
  Alcotest.(check (option string)) "with mode" (Some "chat") msg2.mode

let test_make_tool_result () =
  let r = Types.make_tool_result "output" in
  Alcotest.(check string) "text_result" "output" r.text_result;
  Alcotest.(check string) "result_type" "success"
    (Types.tool_result_type_to_string r.result_type);
  Alcotest.(check bool) "no error" true (r.error = None)

let test_make_tool_result_with_error () =
  let r = Types.make_tool_result ~result_type:Failure ~error:"boom" "oops" in
  Alcotest.(check string) "result_type" "failure"
    (Types.tool_result_type_to_string r.result_type);
  Alcotest.(check (option string)) "error" (Some "boom") r.error

let test_make_tool_definition () =
  let td = Types.make_tool_definition "my_tool" "A test tool" in
  Alcotest.(check string) "name" "my_tool" td.tool_name;
  Alcotest.(check string) "description" "A test tool" td.tool_description;
  Alcotest.(check bool) "no parameters" true (td.tool_parameters = None)

let test_default_client_options () =
  let opts = Types.default_client_options () in
  Alcotest.(check bool) "no cli_path" true (opts.cli_path = None);
  Alcotest.(check bool) "no cli_url" true (opts.cli_url = None);
  Alcotest.(check bool) "no log_level" true (opts.log_level = None)

(* ========================================================================== *)
(* JSON serialization tests                                                   *)
(* ========================================================================== *)

let test_tool_result_to_yojson () =
  let r = Types.make_tool_result "hello" in
  let json = Types.tool_result_to_yojson r in
  let open Yojson.Safe.Util in
  Alcotest.(check string) "textResultForLlm"
    "hello"
    (json |> member "textResultForLlm" |> to_string);
  Alcotest.(check string) "resultType"
    "success"
    (json |> member "resultType" |> to_string)

let test_message_options_to_yojson () =
  let msg = Types.make_message ~mode:"agent" "test" in
  let json = Types.message_options_to_yojson msg in
  let open Yojson.Safe.Util in
  Alcotest.(check string) "prompt"
    "test"
    (json |> member "prompt" |> to_string);
  Alcotest.(check string) "mode"
    "agent"
    (json |> member "mode" |> to_string)

let test_tool_definition_to_yojson () =
  let td = Types.make_tool_definition "calc" "Calculator" in
  let json = Types.tool_definition_to_yojson td in
  let open Yojson.Safe.Util in
  Alcotest.(check string) "name"
    "calc"
    (json |> member "name" |> to_string);
  Alcotest.(check string) "description"
    "Calculator"
    (json |> member "description" |> to_string)

let test_session_config_to_yojson () =
  let config =
    { (Types.default_session_config ()) with
      model = Some "claude-sonnet-4.5o"
    ; reasoning_effort = Some High
    }
  in
  let json = Types.session_config_to_yojson config in
  let open Yojson.Safe.Util in
  Alcotest.(check string) "model"
    "claude-sonnet-4.5o"
    (json |> member "model" |> to_string);
  Alcotest.(check bool) "streaming"
    true
    (json |> member "streaming" |> to_bool);
  Alcotest.(check string) "reasoningEffort"
    "high"
    (json |> member "reasoningEffort" |> to_string)

let test_permission_result_to_yojson () =
  let r = Types.{ decision = Approved; rules = None } in
  let json = Types.permission_result_to_yojson r in
  let open Yojson.Safe.Util in
  Alcotest.(check string) "kind"
    "approve-once"
    (json |> member "kind" |> to_string);
  Alcotest.(check string) "denied by user" "reject"
    (Types.permission_decision_to_string DeniedByUser);
  Alcotest.(check string) "denied by policy" "reject"
    (Types.permission_decision_to_string DeniedByPolicy)

(* ========================================================================== *)
(* JSON deserialization tests                                                  *)
(* ========================================================================== *)

let test_tool_invocation_of_yojson () =
  let json =
    `Assoc
      [ ("sessionId", `String "s1")
      ; ("toolCallId", `String "tc1")
      ; ("toolName", `String "calc")
      ; ("arguments", `Assoc [ ("x", `Int 42) ])
      ]
  in
  match Types.tool_invocation_of_yojson json with
  | Ok inv ->
    Alcotest.(check string) "session_id" "s1" inv.session_id;
    Alcotest.(check string) "tool_call_id" "tc1" inv.tool_call_id;
    Alcotest.(check string) "tool_name" "calc" inv.tool_name
  | Error msg -> Alcotest.fail msg

let test_session_event_of_yojson () =
  let json =
    `Assoc
      [ ("type", `String "assistant.message")
      ; ("data", `Assoc [ ("content", `String "Hello!") ])
      ]
  in
  match Types.session_event_of_yojson json with
  | Ok ev ->
    Alcotest.(check bool) "is AssistantMessage"
      true
      (ev.event_type = Types.AssistantMessage)
  | Error msg -> Alcotest.fail msg

let test_session_event_unknown_type () =
  let json =
    `Assoc
      [ ("type", `String "custom.event")
      ; ("data", `Null)
      ]
  in
  match Types.session_event_of_yojson json with
  | Ok ev ->
    (match ev.event_type with
     | Types.Unknown s -> Alcotest.(check string) "unknown type" "custom.event" s
     | _ -> Alcotest.fail "Expected Unknown variant")
  | Error msg -> Alcotest.fail msg

let test_get_status_response_of_yojson () =
  let json =
    `Assoc
      [ ("protocolVersion", `Int 4)
      ; ("serverVersion", `String "1.2.3")
      ]
  in
  match Types.get_status_response_of_yojson json with
  | Ok resp ->
    Alcotest.(check int) "protocol_version" 4 resp.protocol_version;
    Alcotest.(check (option string)) "server_version"
      (Some "1.2.3") resp.server_version
  | Error msg -> Alcotest.fail msg

(* ========================================================================== *)
(* Version tests                                                              *)
(* ========================================================================== *)

let test_version_constants () =
  Alcotest.(check int) "sdk_protocol_version" 4 Version.sdk_protocol_version;
  Alcotest.(check int) "min_protocol_version" 4 Version.min_protocol_version;
  Alcotest.(check int) "max_protocol_version" 4 Version.max_protocol_version;
  Alcotest.(check string) "sdk_name"
    "copilot-sdk-supercharged-ocaml" Version.sdk_name

(* ========================================================================== *)
(* SDK protocol 4 tests                                                       *)
(* ========================================================================== *)

let test_group_session_params_resume () =
  let flat =
    `Assoc
      [ ("sessionId", `String "s1")
      ; ("model", `String "m")
      ; ("streaming", `Bool true)
      ; ("requestPermission", `Bool true)
      ; ("tools", `List [ `Assoc [ ("name", `String "t"); ("idempotent", `Bool true) ] ])
      ; ("hooks", `Bool true)
      ; ("disableResume", `Bool true)
      ; ("trustWorkingDirectory", `String "session")
      ; ("mcpServers", `Assoc [ ("a", `Assoc []) ])
      ; ("events", `Assoc [ ("bogusMember", `Int 1) ])
      ; ("customKey", `Int 1)
      ]
  in
  let grouped = Session_wire.group_session_params ~resume:true flat in
  let open Yojson.Safe.Util in
  Alcotest.(check string) "model" "m" (grouped |> member "model" |> to_string);
  Alcotest.(check bool) "events.streaming" true
    (grouped |> member "events" |> member "streaming" |> to_bool);
  Alcotest.(check bool) "unknown group member dropped" true
    ((grouped |> member "events" |> member "bogusMember") = `Null);
  Alcotest.(check bool) "permissions.request" true
    (grouped |> member "permissions" |> member "request" |> to_bool);
  Alcotest.(check bool) "tools.definitions idempotent" true
    (grouped |> member "tools" |> member "definitions" |> index 0 |> member "idempotent"
     |> to_bool);
  Alcotest.(check bool) "hooks.hasHandlers" true
    (grouped |> member "hooks" |> member "hasHandlers" |> to_bool);
  Alcotest.(check bool) "suppressResumeEvent" true
    (grouped |> member "suppressResumeEvent" |> to_bool);
  Alcotest.(check string) "mcp.envValueMode" "direct"
    (grouped |> member "mcp" |> member "envValueMode" |> to_string);
  Alcotest.(check bool) "create-only member dropped on resume" true
    ((grouped |> member "filesystem") = `Null);
  Alcotest.(check bool) "flat key not left at root" true
    ((grouped |> member "streaming") = `Null);
  Alcotest.(check int) "unknown root key kept" 1 (grouped |> member "customKey" |> to_int)

let test_group_session_params_legacy_provider () =
  let provider =
    Types.make_provider_config ~provider_type:"openai" ~api_key_command:"op read key"
      "http://localhost:11434/v1"
  in
  let flat =
    `Assoc
      [ ("model", `String "llama")
      ; ("provider", Types.provider_config_to_yojson provider)
      ]
  in
  let grouped = Session_wire.group_session_params ~resume:false flat in
  let open Yojson.Safe.Util in
  let connection = grouped |> member "inference" |> member "providers" |> index 0 in
  Alcotest.(check string) "provider name" "default" (connection |> member "name" |> to_string);
  Alcotest.(check string) "apiKeyCommand" "op read key"
    (connection |> member "apiKeyCommand" |> to_string);
  Alcotest.(check string) "defaultProvider" "default"
    (grouped |> member "inference" |> member "defaultProvider" |> to_string);
  Alcotest.(check bool) "capi disabled" false
    (grouped |> member "github" |> member "capi" |> member "enabled" |> to_bool);
  Alcotest.(check bool) "no flat provider" true ((grouped |> member "provider") = `Null)

let test_empty_mode_defaults () =
  let flat =
    `Assoc
      [ ("enableSessionStore", `Bool true)
      ; ("availableTools", `List [ `String "view" ])
      ]
  in
  let grouped =
    Session_wire.apply_empty_mode_defaults
      (Session_wire.group_session_params ~resume:false flat)
  in
  let open Yojson.Safe.Util in
  Alcotest.(check bool) "caller value kept" true
    (grouped |> member "state" |> member "enableCrossSessionStore" |> to_bool);
  Alcotest.(check bool) "default applied" true
    (grouped |> member "state" |> member "skipEmbeddingRetrieval" |> to_bool);
  Alcotest.(check string) "legacy mode alias" "coding-agent"
    (Types.normalize_client_mode (Some "copilot-cli"));
  let rejected =
    try
      ignore (Types.normalize_client_mode (Some "bogus"));
      false
    with Invalid_argument _ -> true
  in
  Alcotest.(check bool) "unknown mode rejected" true rejected

let test_shell_output_and_policy_failure () =
  let data =
    `Assoc
      [ ("toolCallId", `String "tc1")
      ; ("text", `String "hi")
      ; ("sequence", `Int 3)
      ; ("stream", `String "stderr")
      ]
  in
  (match Types.tool_shell_output_of_yojson data with
   | Some output ->
     Alcotest.(check int) "sequence" 3 output.so_sequence;
     Alcotest.(check (option string)) "stream" (Some "stderr") output.so_stream
   | None -> Alcotest.fail "expected shell output");
  Alcotest.(check bool) "tool.shell_output event type" true
    (Types.session_event_type_of_string "tool.shell_output" = Types.ToolShellOutput);
  let error_data =
    Some
      (`Assoc
         [ ( "policyHelperFailure"
           , `Assoc
               [ ("category", `String "timeout")
               ; ("failureMode", `String "failClosed")
               ; ("message", `String "helper timed out")
               ; ("previousPolicyRetained", `Bool true)
               ; ("reason", `String "sessionStart")
               ] )
         ])
  in
  match Types.policy_helper_failure_of_error_data error_data with
  | Some failure ->
    Alcotest.(check string) "category" "timeout" failure.phf_category;
    Alcotest.(check bool) "retained" true failure.phf_previous_policy_retained
  | None -> Alcotest.fail "expected policy helper failure"

(* ========================================================================== *)
(* v3.1.0 ask-user image attachment tests                                     *)
(* ========================================================================== *)

let test_user_input_image_attachments () =
  let request =
    Types.user_input_request_of_yojson
      (`Assoc
         [ ("sessionId", `String "s1")
         ; ("question", `String "Share a screenshot?")
         ; ("requestId", `String "req-1")
         ; ( "imageAttachmentConstraints"
           , `Assoc
               [ ("allowedMimeTypes", `List [ `String "image/png" ])
               ; ("maxBytesPerImage", `Int 1024)
               ; ("maxCount", `Int 2)
               ] )
         ])
  in
  (match request with
   | Some r ->
     Alcotest.(check (option string)) "requestId" (Some "req-1") r.Types.uir_request_id;
     (match r.Types.uir_image_attachment_constraints with
      | Some c ->
        Alcotest.(check (list string)) "allowedMimeTypes" [ "image/png" ]
          c.Types.uiac_allowed_mime_types;
        Alcotest.(check int) "maxBytesPerImage" 1024 c.Types.uiac_max_bytes_per_image;
        Alcotest.(check int) "maxCount" 2 c.Types.uiac_max_count
      | None -> Alcotest.fail "expected imageAttachmentConstraints")
   | None -> Alcotest.fail "expected user input request");
  let open Yojson.Safe.Util in
  let plain =
    Types.user_input_response_to_yojson (Types.make_user_input_response ~was_freeform:true "yes")
  in
  Alcotest.(check bool) "attachments omitted when unset" true
    ((plain |> member "attachments") = `Null);
  let with_image =
    Types.user_input_response_to_yojson
      (Types.make_user_input_response ~was_freeform:true
         ~attachments:[ Types.make_user_input_image_attachment ~mime_type:"image/png" "aGk=" ]
         "")
  in
  let image = with_image |> member "attachments" |> index 0 in
  Alcotest.(check string) "type" "image" (image |> member "type" |> to_string);
  Alcotest.(check string) "data" "aGk=" (image |> member "data" |> to_string);
  Alcotest.(check string) "mimeType" "image/png" (image |> member "mimeType" |> to_string);
  let config =
    { (Types.default_session_config ()) with
      on_user_input_request =
        Some (fun _request -> Lwt.return (Types.make_user_input_response ~was_freeform:false "ok"))
    }
  in
  Alcotest.(check bool) "requestUserInput" true
    (Types.session_config_to_yojson config |> member "requestUserInput" |> to_bool)

(* ========================================================================== *)
(* Tools helper tests                                                         *)
(* ========================================================================== *)

let test_make_string_param () =
  let name, json = Tools.make_string_param ~name:"city" ~description:"City name" () in
  Alcotest.(check string) "param name" "city" name;
  let open Yojson.Safe.Util in
  Alcotest.(check string) "type"
    "string"
    (json |> member "type" |> to_string)

let test_make_object_schema () =
  let props = [ Tools.make_string_param ~name:"x" ~description:"X" () ] in
  let schema = Tools.make_object_schema ~properties:props ~required:["x"] () in
  let open Yojson.Safe.Util in
  Alcotest.(check string) "type"
    "object"
    (schema |> member "type" |> to_string);
  let required = schema |> member "required" |> to_list |> List.map to_string in
  Alcotest.(check (list string)) "required" ["x"] required

(* ========================================================================== *)
(* Client construction tests                                                  *)
(* ========================================================================== *)

let test_client_initial_state () =
  let client = Client.create () in
  Alcotest.(check string) "initial state"
    "disconnected"
    (Types.connection_state_to_string (Client.connection_state client))

let test_client_with_options () =
  let opts =
    { (Types.default_client_options ()) with
      cli_path = Some "/usr/bin/copilot-cli"
    ; log_level = Some "debug"
    }
  in
  let client = Client.create ~options:opts () in
  Alcotest.(check string) "still disconnected"
    "disconnected"
    (Types.connection_state_to_string (Client.connection_state client))

let test_cli_command () =
  let base = { (Types.default_client_options ()) with cli_path = Some "/opt/copilot" } in
  let program, args = Client.cli_command base in
  Alcotest.(check string) "program" "/opt/copilot" program;
  Alcotest.(check (list string)) "default arguments"
    [ "/opt/copilot"; "--headless"; "--no-auto-update"; "--stdio" ]
    (Array.to_list args);
  let _, args =
    Client.cli_command
      { base with
        log_level = Some "debug"
      ; github_token = Some "tok"
      ; session_idle_timeout_seconds = Some 30
      ; remote = Some true
      }
  in
  Alcotest.(check (list string)) "every option"
    [ "/opt/copilot"; "--headless"; "--no-auto-update"; "--log-level"; "debug"; "--stdio"
    ; "--auth-token-env"; "COPILOT_SDK_AUTH_TOKEN"; "--no-auto-login"
    ; "--session-idle-timeout"; "30"; "--remote"
    ]
    (Array.to_list args);
  let _, args = Client.cli_command { base with use_logged_in_user = Some false } in
  Alcotest.(check (list string)) "no logged-in user"
    [ "/opt/copilot"; "--headless"; "--no-auto-update"; "--stdio"; "--no-auto-login" ]
    (Array.to_list args);
  let _, args = Client.cli_command { base with github_token = Some "tok"; use_logged_in_user = Some true } in
  Alcotest.(check bool) "explicit logged-in user keeps auto login" false
    (List.mem "--no-auto-login" (Array.to_list args));
  let program, args = Client.cli_command { base with cli_path = Some "/opt/npm-loader.js" } in
  Alcotest.(check string) "node program" "node" program;
  Alcotest.(check (list string)) "node arguments"
    [ "node"; "/opt/npm-loader.js"; "--headless"; "--no-auto-update"; "--stdio" ]
    (Array.to_list args)

let test_cli_environment () =
  let base = Types.default_client_options () in
  Alcotest.(check bool) "inherited unchanged by default" true (Client.cli_environment base = None);
  Unix.putenv "COPILOT_HOME" "/previous";
  match Client.cli_environment { base with github_token = Some "tok"; copilot_home = Some "/srv/copilot" } with
  | None -> Alcotest.fail "expected an environment"
  | Some env ->
    let env = Array.to_list env in
    let has_prefix prefix entry =
      String.length entry >= String.length prefix && String.sub entry 0 (String.length prefix) = prefix
    in
    Alcotest.(check (list string)) "token" [ "COPILOT_SDK_AUTH_TOKEN=tok" ]
      (List.filter (has_prefix "COPILOT_SDK_AUTH_TOKEN=") env);
    Alcotest.(check (list string)) "home replaces the inherited value" [ "COPILOT_HOME=/srv/copilot" ]
      (List.filter (has_prefix "COPILOT_HOME=") env);
    let others =
      List.filter
        (fun entry -> not (has_prefix "COPILOT_HOME=" entry || has_prefix "COPILOT_SDK_AUTH_TOKEN=" entry))
        (Array.to_list (Unix.environment ()))
    in
    Alcotest.(check bool) "other variables are inherited" true
      (others <> [] && List.for_all (fun entry -> List.mem entry env) others)

(* ========================================================================== *)
(* JSON-RPC unit tests                                                        *)
(* ========================================================================== *)

let test_jsonrpc_create () =
  let ic = Lwt_io.of_bytes ~mode:Lwt_io.Input (Lwt_bytes.create 0) in
  let oc = Lwt_io.of_bytes ~mode:Lwt_io.Output (Lwt_bytes.create 1024) in
  let rpc = Jsonrpc.create ic oc in
  Alcotest.(check bool) "not running initially" false (Jsonrpc.is_running rpc)

(* ========================================================================== *)
(* Protocol 4 event dispatch and v3.2.0 (in-memory fake server)               *)
(* ========================================================================== *)

open Lwt.Syntax

(* An in-memory byte pipe: bytes written to the output channel are read from
   the input channel. *)
let memory_pipe () : Lwt_io.input_channel * Lwt_io.output_channel =
  let stream, push = Lwt_stream.create () in
  let pending = ref "" in
  let rec read buf off len =
    if !pending = "" then
      let* chunk = Lwt_stream.get stream in
      match chunk with
      | None -> Lwt.return 0
      | Some chunk ->
        pending := chunk;
        read buf off len
    else begin
      let n = min len (String.length !pending) in
      Lwt_bytes.blit_from_string !pending 0 buf off n;
      pending := String.sub !pending n (String.length !pending - n);
      Lwt.return n
    end
  in
  let write buf off len =
    push (Some (Lwt_bytes.to_string (Lwt_bytes.proxy buf off len)));
    Lwt.return len
  in
  (Lwt_io.make ~mode:Lwt_io.Input read, Lwt_io.make ~mode:Lwt_io.Output write)

(* The server end of a connection: frames written to [to_client] reach the
   client; every frame the client writes arrives on [inbox]. *)
type fake = {
  to_client : Lwt_io.output_channel;
  inbox : Yojson.Safe.t Lwt_stream.t;
}

let write_frame oc json =
  let body = Yojson.Safe.to_string json in
  let* () = Lwt_io.write oc (Printf.sprintf "Content-Length: %d\r\n\r\n%s" (String.length body) body) in
  Lwt_io.flush oc

(* Frames read by a background loop, so waiting on [inbox] (and giving up
   after a timeout) never cancels a read in progress. *)
let read_frames ic : Yojson.Safe.t Lwt_stream.t =
  let stream, push = Lwt_stream.create () in
  let read_frame () =
    let rec headers len =
      let* line = Lwt_io.read_line ic in
      let line = String.trim line in
      if line = "" then Lwt.return len
      else
        match String.index_opt line ':' with
        | Some i when String.lowercase_ascii (String.sub line 0 i) = "content-length" ->
          headers (int_of_string (String.trim (String.sub line (i + 1) (String.length line - i - 1))))
        | _ -> headers len
    in
    let* len = headers 0 in
    let buf = Bytes.create len in
    let* () = Lwt_io.read_into_exactly ic buf 0 len in
    Lwt.return (Yojson.Safe.from_string (Bytes.to_string buf))
  in
  let rec loop () =
    let* frame = Lwt.catch (fun () -> Lwt.map Option.some (read_frame ())) (fun _ -> Lwt.return_none) in
    push frame;
    match frame with Some _ -> loop () | None -> Lwt.return_unit
  in
  Lwt.async loop;
  stream

(* A fake server and the channels a client uses (input, output). *)
let new_fake () =
  let client_in, server_out = memory_pipe () in
  let server_in, client_out = memory_pipe () in
  ({ to_client = server_out; inbox = read_frames server_in }, client_in, client_out)

let with_timeout seconds what promise =
  Lwt.pick
    [ promise
    ; (let* () = Lwt_unix.sleep seconds in
       Lwt.fail_with ("timed out waiting for " ^ what))
    ]

let run test = Lwt_main.run (with_timeout 60. "the test" (test ()))

let next_message fake =
  with_timeout 10. "a message from the client"
    (let* msg = Lwt_stream.get fake.inbox in
     match msg with
     | Some msg -> Lwt.return msg
     | None -> Lwt.fail_with "the client closed the connection")

let expect_silence fake =
  let* seen =
    Lwt.pick
      [ Lwt_stream.peek fake.inbox
      ; (let* () = Lwt_unix.sleep 0.4 in
         Lwt.return_none)
      ]
  in
  match seen with
  | Some msg -> Alcotest.failf "unexpected message: %s" (Yojson.Safe.to_string msg)
  | None -> Lwt.return_unit

let member key json = Yojson.Safe.Util.member key json

(* JSON with object members sorted, for order-insensitive comparison. *)
let rec sorted (json : Yojson.Safe.t) : Yojson.Safe.t =
  match json with
  | `Assoc fields ->
    `Assoc (List.sort (fun (a, _) (b, _) -> compare a b) (List.map (fun (k, v) -> (k, sorted v)) fields))
  | `List items -> `List (List.map sorted items)
  | other -> other

let json_t = Alcotest.testable (fun fmt j -> Yojson.Safe.pp fmt j) (fun a b -> sorted a = sorted b)

let has_member key json =
  match json with `Assoc fields -> List.mem_assoc key fields | _ -> false

let expect_request fake method_ =
  let* msg = next_message fake in
  Alcotest.(check string) "method" method_
    (match member "method" msg with `String m -> m | other -> Yojson.Safe.to_string other);
  Lwt.return (member "id" msg, member "params" msg)

let respond fake id result =
  write_frame fake.to_client (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ])

let respond_error fake id code message =
  write_frame fake.to_client
    (`Assoc
      [ ("jsonrpc", `String "2.0"); ("id", id)
      ; ("error", `Assoc [ ("code", `Int code); ("message", `String message) ])
      ])

let notify fake method_ params =
  write_frame fake.to_client (`Assoc [ ("jsonrpc", `String "2.0"); ("method", `String method_); ("params", params) ])

(* Sends a server-to-client request and returns the client's response. *)
let request fake id method_ params =
  let* () =
    write_frame fake.to_client
      (`Assoc [ ("jsonrpc", `String "2.0"); ("id", `Int id); ("method", `String method_); ("params", params) ])
  in
  let* msg = next_message fake in
  Alcotest.check json_t "response id" (`Int id) (member "id" msg);
  Lwt.return msg

let success = `Assoc [ ("success", `Bool true) ]

let send_event ?(session_id = "s1") fake event_type data =
  notify fake "session.event"
    (`Assoc
      [ ("sessionId", `String session_id)
      ; ( "event"
        , `Assoc
            [ ("id", `String "evt-1"); ("timestamp", `String "2026-11-25T00:00:00.000Z")
            ; ("type", `String event_type); ("data", `Assoc data)
            ] )
      ])

(* Session "s1" on a fake connection. *)
let with_session ?(config = Types.default_session_config ()) body =
  let fake, ic, oc = new_fake () in
  let rpc = Jsonrpc.create ic oc in
  let* () = Jsonrpc.start rpc in
  let session = Session.create ~rpc ~session_id:"s1" ~config in
  Session.setup_notifications session;
  body fake session

(* A client connected to a fake server (the handshake is answered). *)
let with_client body =
  let fake, ic, oc = new_fake () in
  let client = Client.create () in
  let starting = Client.start_on_channels client ic oc in
  let* id, _ = expect_request fake "connect" in
  let* () = respond fake id (`Assoc [ ("protocolVersion", `Int 4) ]) in
  let* () = starting in
  body fake client

(* Creates session "s1" and returns it with the session.create params. *)
let create_s1 ?(config = Types.default_session_config ()) fake client =
  let creating = Client.create_session ~config client in
  let* id, params = expect_request fake "session.create" in
  let* () = respond fake id (`Assoc [ ("sessionId", `String "s1") ]) in
  let* session = creating in
  Lwt.return (session, params)

let encrypt (invocation : Types.tool_invocation) =
  let input = match member "input" invocation.Types.arguments with `String s -> s | _ -> "" in
  Lwt.return (Types.make_tool_result (String.uppercase_ascii input))

let tool_requested ?(extra = []) request_id tool_name =
  [ ("requestId", `String request_id); ("sessionId", `String "s1")
  ; ("toolCallId", `String "toolcall_0"); ("toolName", `String tool_name)
  ; ("arguments", `Assoc [ ("input", `String "Hello") ])
  ]
  @ extra

let hello_result = `Assoc [ ("textResultForLlm", `String "HELLO"); ("resultType", `String "success") ]

let test_tool_event_answered () =
  run (fun () ->
    with_session (fun fake session ->
      Session.register_tool session "encrypt_string" encrypt;
      let* () = send_event fake "external_tool.requested" (tool_requested "req-1" "encrypt_string") in
      let* id, params = expect_request fake "session.tools.handlePendingToolCall" in
      Alcotest.check json_t "params"
        (`Assoc [ ("sessionId", `String "s1"); ("requestId", `String "req-1"); ("result", hello_result) ])
        params;
      let* () = respond fake id success in
      expect_silence fake))

let test_tool_event_failure () =
  run (fun () ->
    with_session (fun fake session ->
      Session.register_tool session "encrypt_string" (fun _ -> Lwt.fail_with "boom");
      let* () = send_event fake "external_tool.requested" (tool_requested "req-1" "encrypt_string") in
      let* id, params = expect_request fake "session.tools.handlePendingToolCall" in
      Alcotest.check json_t "error" (`String "boom") (member "error" params);
      Alcotest.(check bool) "no result" false (has_member "result" params);
      respond fake id success))

let test_tool_event_not_owned () =
  run (fun () ->
    with_session (fun fake session ->
      Session.register_tool session "encrypt_string" encrypt;
      let* () = send_event fake "external_tool.requested" (tool_requested "req-1" "someone_elses_tool") in
      let* () =
        send_event fake "external_tool.requested"
          (tool_requested ~extra:[ ("hasHandler", `Bool false) ] "req-2" "encrypt_string")
      in
      expect_silence fake))

let test_tool_event_duplicate () =
  run (fun () ->
    with_session (fun fake session ->
      let calls = ref 0 in
      let gate, open_gate = Lwt.wait () in
      Session.register_tool session "encrypt_string" (fun invocation ->
        incr calls;
        let* () = gate in
        encrypt invocation);
      let* () = send_event fake "external_tool.requested" (tool_requested "req-1" "encrypt_string") in
      let* () = send_event fake "external_tool.requested" (tool_requested "req-1" "encrypt_string") in
      let* () = Lwt_unix.sleep 0.2 in
      Lwt.wakeup open_gate ();
      let* id, _ = expect_request fake "session.tools.handlePendingToolCall" in
      let* () = respond fake id success in
      let* () = expect_silence fake in
      Alcotest.(check int) "handler runs once" 1 !calls;
      Lwt.return_unit))

let test_tool_event_completed () =
  run (fun () ->
    with_session (fun fake session ->
      Session.register_tool session "encrypt_string" encrypt;
      let* () = send_event fake "external_tool.requested" (tool_requested "req-1" "encrypt_string") in
      let* id, _ = expect_request fake "session.tools.handlePendingToolCall" in
      (* completed arrives before the answer's response, which reports
         success false: neither is an error, and nothing more is sent *)
      let* () = send_event fake "external_tool.completed" [ ("requestId", `String "req-1") ] in
      let* () = respond fake id (`Assoc [ ("success", `Bool false) ]) in
      let* () = expect_silence fake in
      (* a call the runtime completes while the handler runs is not answered *)
      let gate, open_gate = Lwt.wait () in
      Session.register_tool session "encrypt_string" (fun invocation ->
        let* () = gate in
        encrypt invocation);
      let* () = send_event fake "external_tool.requested" (tool_requested "req-2" "encrypt_string") in
      let* () = send_event fake "external_tool.completed" [ ("requestId", `String "req-2") ] in
      let* () = Lwt_unix.sleep 0.2 in
      Lwt.wakeup open_gate ();
      expect_silence fake))

let test_tool_progress () =
  run (fun () ->
    with_session (fun fake session ->
      let retained = ref None in
      Session.register_tool session "encrypt_string" (fun invocation ->
        let* () = Session.report_progress invocation "encrypting" in
        retained := Some (invocation, Session.tool_request_id invocation);
        encrypt invocation);
      let* () = send_event fake "external_tool.requested" (tool_requested "req-1" "encrypt_string") in
      let* pid, progress = expect_request fake "session.tools.reportProgress" in
      Alcotest.check json_t "progress params"
        (`Assoc [ ("sessionId", `String "s1"); ("requestId", `String "req-1"); ("message", `String "encrypting") ])
        progress;
      (* Older runtimes answer method-not-found; the call still succeeds. *)
      let* () = respond_error fake pid (-32601) "Unhandled method session.tools.reportProgress" in
      let* id, params = expect_request fake "session.tools.handlePendingToolCall" in
      Alcotest.check json_t "result" hello_result (member "result" params);
      let* () = respond fake id success in
      match !retained with
      | None -> Alcotest.fail "handler did not run"
      | Some (invocation, request_id) ->
        Alcotest.(check (option string)) "request id during the call" (Some "req-1") request_id;
        let* () = Session.report_progress invocation "too late" in
        let* () = expect_silence fake in
        Alcotest.(check (option string)) "no request id after" None (Session.tool_request_id invocation);
        Lwt.return_unit))

let permission_requested ?(extra = []) () =
  [ ("requestId", `String "perm-1")
  ; ( "permissionRequest"
    , `Assoc
        [ ("kind", `String "custom-tool"); ("toolCallId", `String "toolcall_0")
        ; ("toolName", `String "encrypt_string")
        ] )
  ]
  @ extra

(* The result a permission handler outcome is answered with. *)
let permission_answer decide =
  let config = { (Types.default_session_config ()) with on_permission_request = Some decide } in
  with_session ~config (fun fake _session ->
    let* () = send_event fake "permission.requested" (permission_requested ()) in
    let* id, params = expect_request fake "session.permissions.handlePendingPermissionRequest" in
    let* () = respond fake id success in
    Lwt.return params)

let test_permission_event () =
  run (fun () ->
    let seen = ref None in
    let* params =
      permission_answer (fun request session_id ->
        seen := Some (member "kind" request, session_id);
        Lwt.return Types.{ decision = Approved; rules = None })
    in
    Alcotest.check json_t "approve-once"
      (`Assoc
        [ ("sessionId", `String "s1"); ("requestId", `String "perm-1")
        ; ("result", `Assoc [ ("kind", `String "approve-once") ])
        ])
      params;
    (match !seen with
     | Some (kind, session_id) ->
       Alcotest.check json_t "request kind" (`String "custom-tool") kind;
       Alcotest.(check string) "session id" "s1" session_id
     | None -> Alcotest.fail "handler not called");
    let* denied = permission_answer (fun _ _ -> Lwt.return Types.{ decision = DeniedByUser; rules = None }) in
    Alcotest.check json_t "reject" (`Assoc [ ("kind", `String "reject") ]) (member "result" denied);
    let* policy = permission_answer (fun _ _ -> Lwt.return Types.{ decision = DeniedByPolicy; rules = None }) in
    Alcotest.check json_t "policy reject" (`Assoc [ ("kind", `String "reject") ]) (member "result" policy);
    let* failed = permission_answer (fun _ _ -> Lwt.fail_with "no") in
    Alcotest.check json_t "user-not-available" (`Assoc [ ("kind", `String "user-not-available") ])
      (member "result" failed);
    Lwt.return_unit)

let test_permission_event_ignored () =
  run (fun () ->
    let config = { (Types.default_session_config ()) with on_permission_request = Some Tools.approve_all } in
    let* () =
      with_session ~config (fun fake _session ->
        let* () =
          send_event fake "permission.requested" (permission_requested ~extra:[ ("resolvedByHook", `Bool true) ] ())
        in
        expect_silence fake)
    in
    with_session (fun fake _session ->
      let* () = send_event fake "permission.requested" (permission_requested ()) in
      expect_silence fake))

let test_elicitation_event () =
  run (fun () ->
    let elicitation =
      [ ("requestId", `String "el-1"); ("message", `String "Your name?")
      ; ("requestedSchema", `Assoc [ ("type", `String "object") ]); ("mode", `String "form")
      ]
    in
    let accept (context : Types.elicitation_context) =
      Lwt.return
        (Types.make_elicitation_result ~content:(`Assoc [ ("name", `String context.Types.ec_message) ]) "accept")
    in
    let config = { (Types.default_session_config ()) with elicitation_handler = Some accept } in
    let* () =
      with_session ~config (fun fake _session ->
        let* () = send_event fake "elicitation.requested" elicitation in
        let* id, params = expect_request fake "session.ui.handlePendingElicitation" in
        Alcotest.check json_t "accept"
          (`Assoc
            [ ("sessionId", `String "s1"); ("requestId", `String "el-1")
            ; ( "result"
              , `Assoc [ ("action", `String "accept"); ("content", `Assoc [ ("name", `String "Your name?") ]) ] )
            ])
          params;
        respond fake id success)
    in
    with_session (fun fake session ->
      Session.register_elicitation_handler session (fun _ -> Lwt.fail_with "no");
      let* () = send_event fake "elicitation.requested" elicitation in
      let* id, params = expect_request fake "session.ui.handlePendingElicitation" in
      Alcotest.check json_t "cancel" (`Assoc [ ("action", `String "cancel") ]) (member "result" params);
      respond fake id success))

let test_command_event () =
  run (fun () ->
    with_session (fun fake session ->
      let ran = ref None in
      Session.register_command session "deploy" (fun context ->
        ran := Some context.Types.cc_args;
        Lwt.return_unit);
      Session.register_command session "broken" (fun _ -> Lwt.fail_with "nope");
      let execute request_id name =
        send_event fake "command.execute"
          [ ("requestId", `String request_id); ("command", `String ("/" ^ name ^ " prod"))
          ; ("commandName", `String name); ("args", `String "prod")
          ]
      in
      let* () = execute "c-1" "deploy" in
      let* id, ok = expect_request fake "session.commands.handlePendingCommand" in
      Alcotest.check json_t "ok" (`Assoc [ ("sessionId", `String "s1"); ("requestId", `String "c-1") ]) ok;
      Alcotest.(check (option string)) "args" (Some "prod") !ran;
      let* () = respond fake id success in
      let* () = execute "c-2" "broken" in
      let* id, failed = expect_request fake "session.commands.handlePendingCommand" in
      Alcotest.check json_t "error" (`String "nope") (member "error" failed);
      let* () = respond fake id success in
      let* () = execute "c-3" "missing" in
      let* id, unknown = expect_request fake "session.commands.handlePendingCommand" in
      Alcotest.check json_t "unknown" (`String "Unknown command: missing") (member "error" unknown);
      respond fake id success))

let test_create_payload () =
  run (fun () ->
    with_client (fun fake client ->
      let server url : Types.mcp_server_config =
        { Types.mcp_type = Types.Http; command = None; args = []; url = Some url; env = []; headers = [] }
      in
      let config =
        { (Types.default_session_config ()) with
          tools = [ Types.make_tool_definition "encrypt_string" "Encrypts a string" ]
        ; on_permission_request = Some Tools.approve_all
        ; elicitation_handler = Some (fun _ -> Lwt.return (Types.make_elicitation_result "cancel"))
        ; mcp_servers = [ ("docs", server "https://example.com/mcp"); ("plain", server "https://example.com/other") ]
        ; mcp_defer_tools = [ ("docs", Types.DeferNever) ]
        ; extension_sources = Some (Types.make_extension_sources ~plugins:false ())
        ; extension_paths = Some []
        }
      in
      let* _session, params = create_s1 ~config fake client in
      Alcotest.check json_t "permissions.request" (`Bool true) (member "request" (member "permissions" params));
      let definition = Yojson.Safe.Util.index 0 (member "definitions" (member "tools" params)) in
      Alcotest.check json_t "hasHandler" (`Bool true) (member "hasHandler" definition);
      Alcotest.check json_t "requestElicitation" (`Bool true)
        (member "requestElicitation" (member "interaction" params));
      let servers = member "servers" (member "mcp" params) in
      Alcotest.check json_t "deferTools" (`String "never") (member "deferTools" (member "docs" servers));
      Alcotest.(check bool) "no deferTools" false (has_member "deferTools" (member "plain" servers));
      Alcotest.check json_t "extensionSources" (`Assoc [ ("plugins", `Bool false) ]) (member "extensionSources" params);
      Alcotest.check json_t "extensionPaths" (`List []) (member "extensionPaths" params);
      Lwt.return_unit))

let test_resume_payload () =
  run (fun () ->
    with_client (fun fake client ->
      let resume config =
        let resuming = Client.resume_session client "s1" ~config () in
        let* id, params = expect_request fake "session.resume" in
        let* () = respond fake id (`Assoc [ ("sessionId", `String "s1") ]) in
        let* _session = resuming in
        Lwt.return params
      in
      let* plain = resume (Types.default_session_config ()) in
      Alcotest.(check bool) "no extensionSources" false (has_member "extensionSources" plain);
      Alcotest.(check bool) "no extensionPaths" false (has_member "extensionPaths" plain);
      let* explicit =
        resume
          { (Types.default_session_config ()) with
            extension_paths = Some []
          ; extension_sources = Some (Types.make_extension_sources ~user:true ())
          }
      in
      Alcotest.check json_t "empty extensionPaths" (`List []) (member "extensionPaths" explicit);
      Alcotest.check json_t "extensionSources" (`Assoc [ ("user", `Bool true) ]) (member "extensionSources" explicit);
      Lwt.return_unit))

let test_client_routes_events () =
  run (fun () ->
    with_client (fun fake client ->
      let config =
        { (Types.default_session_config ()) with
          tools = [ Types.make_tool_definition "encrypt_string" "Encrypts a string" ]
        ; on_permission_request = Some Tools.approve_all
        }
      in
      let* session, _ = create_s1 ~config fake client in
      Session.register_tool session "encrypt_string" encrypt;
      let* () = send_event fake "permission.requested" (permission_requested ()) in
      let* id, permission = expect_request fake "session.permissions.handlePendingPermissionRequest" in
      Alcotest.check json_t "approve-once" (`Assoc [ ("kind", `String "approve-once") ]) (member "result" permission);
      let* () = respond fake id success in
      (* events of an unknown session are not answered *)
      let* () =
        send_event ~session_id:"other" fake "external_tool.requested" (tool_requested "req-0" "encrypt_string")
      in
      let* () = expect_silence fake in
      let* () = send_event fake "external_tool.requested" (tool_requested "req-1" "encrypt_string") in
      let* id, tool = expect_request fake "session.tools.handlePendingToolCall" in
      Alcotest.check json_t "result" hello_result (member "result" tool);
      respond fake id success))

let pre_check_params session_id =
  `Assoc
    [ ("sessionId", `String session_id); ("requestId", `String "hp-1")
    ; ("permissionRequest", `Assoc [ ("kind", `String "shell") ])
    ; ("promptRequest", `Assoc [ ("kind", `String "shell") ])
    ; ("policyRevision", `Int 7)
    ]

let unavailable =
  `Assoc [ ("code", `Int (-32600)); ("message", `String "Host policy pre-check owner is unavailable") ]

let test_host_policy_pre_check () =
  run (fun () ->
    with_client (fun fake client ->
      let seen = ref None in
      let pre_check =
        { Types.hp_policy_revision = 7
        ; hp_on_request =
            (fun request ->
              seen := Some request;
              Lwt.return { Types.hpd_decision = Types.Host_policy_approve; hpd_policy_revision = 7 })
        }
      in
      let config = { (Types.default_session_config ()) with host_policy_pre_check = Some pre_check } in
      let creating = Client.create_session ~config client in
      let* id, params = expect_request fake "session.create" in
      Alcotest.(check bool) "never sent" false
        (has_member "hostPolicyPreCheck" params || has_member "hostPolicyPreCheck" (member "permissions" params));
      let* () = respond fake id (`Assoc [ ("sessionId", `String "s1") ]) in
      let* cid, capabilities = expect_request fake "session.permissions.getCapabilities" in
      Alcotest.check json_t "capabilities params" (`Assoc [ ("sessionId", `String "s1") ]) capabilities;
      let* () =
        respond fake cid
          (`Assoc
            [ ("assistedApproval", `Bool true); ("bypassPermissions", `Bool true)
            ; ("hostPolicyPreCheck", `Bool true)
            ])
      in
      let* fid, configure = expect_request fake "session.permissions.configure" in
      Alcotest.check json_t "configure params"
        (`Assoc
          [ ("sessionId", `String "s1")
          ; ("hostPolicyPreCheck", `Assoc [ ("enabled", `Bool true); ("policyRevision", `Int 7) ])
          ])
        configure;
      let* () = respond fake fid success in
      let* _session = creating in
      let* answer = request fake 900 "hostPolicy.preCheck" (pre_check_params "s1") in
      Alcotest.check json_t "decision"
        (`Assoc [ ("decision", `String "approve"); ("policyRevision", `Int 7) ])
        (member "result" answer);
      (match !seen with
       | Some request -> Alcotest.(check string) "request id" "hp-1" request.Types.hpr_request_id
       | None -> Alcotest.fail "pre-check not called");
      let* missing = request fake 901 "hostPolicy.preCheck" (pre_check_params "unknown") in
      Alcotest.check json_t "unknown session" unavailable (member "error" missing);
      Lwt.return_unit))

let test_host_policy_without_capability () =
  run (fun () ->
    with_client (fun fake client ->
      let pre_check =
        { Types.hp_policy_revision = 1
        ; hp_on_request =
            (fun _ -> Lwt.return { Types.hpd_decision = Types.Host_policy_defer; hpd_policy_revision = 1 })
        }
      in
      let config = { (Types.default_session_config ()) with host_policy_pre_check = Some pre_check } in
      let creating = Client.create_session ~config client in
      let* id, _ = expect_request fake "session.create" in
      let* () = respond fake id (`Assoc [ ("sessionId", `String "s1") ]) in
      let* cid, _ = expect_request fake "session.permissions.getCapabilities" in
      let* () = respond fake cid (`Assoc [ ("assistedApproval", `Bool true); ("bypassPermissions", `Bool false) ]) in
      let* _session = creating in
      let* () = expect_silence fake in
      let creating = Client.create_session client in
      let* id, _ = expect_request fake "session.create" in
      let* () = respond fake id (`Assoc [ ("sessionId", `String "s2") ]) in
      let* _session = creating in
      let* missing = request fake 902 "hostPolicy.preCheck" (pre_check_params "s2") in
      Alcotest.check json_t "no handler" unavailable (member "error" missing);
      Lwt.return_unit))

let test_runtime_commands_and_context_board () =
  run (fun () ->
    with_client (fun fake client ->
      let catalog = `Assoc [ ("commands", `List []) ] in
      let listing = Client.list_runtime_commands ~include_unavailable:true client in
      let* id, params = expect_request fake "commands.list" in
      Alcotest.check json_t "includeUnavailable" (`Assoc [ ("includeUnavailable", `Bool true) ]) params;
      let* () = respond fake id catalog in
      let* listed = listing in
      Alcotest.check json_t "catalog" catalog listed;
      let listing = Client.list_runtime_commands client in
      let* id, params = expect_request fake "commands.list" in
      Alcotest.check json_t "no params" (`Assoc []) params;
      let* () = respond fake id catalog in
      let* _ = listing in
      let getting = Client.get_context_board_consolidation_prompt client in
      let* id, params = expect_request fake "contextBoard.getConsolidationPrompt" in
      Alcotest.check json_t "prompt params" (`Assoc []) params;
      let* () = respond fake id (`Assoc [ ("prompt", `String "Consolidate the board.") ]) in
      let* prompt = getting in
      Alcotest.(check string) "prompt" "Consolidate the board." prompt;
      Lwt.return_unit))

let test_occurred_at () =
  let parse text =
    match Types.session_event_of_yojson (Yojson.Safe.from_string text) with
    | Ok event -> event
    | Error message -> Alcotest.fail message
  in
  let with_it =
    parse {|{"id":"e1","timestamp":"2026-11-25T00:00:02Z","occurredAt":"2026-11-25T00:00:01Z","type":"assistant.message","data":{}}|}
  in
  Alcotest.(check (option string)) "occurredAt" (Some "2026-11-25T00:00:01Z")
    (Types.session_event_occurred_at with_it);
  Alcotest.(check string) "timestamp" "2026-11-25T00:00:02Z" with_it.Types.timestamp;
  let without = parse {|{"id":"e1","timestamp":"t","type":"x","data":null}|} in
  Alcotest.(check (option string)) "absent" None (Types.session_event_occurred_at without);
  (* Events built in code still compile and have none. *)
  let built =
    { Types.event_type = Types.SessionIdle; id = "e1"; timestamp = "t"; parent_id = None
    ; agent_id = None; ephemeral = None; data = `Null }
  in
  Alcotest.(check (option string)) "built" None (Types.session_event_occurred_at built)

(* A malformed frame ends the connection; a request waiting for its response
   fails instead of hanging. *)
let test_jsonrpc_read_failure () =
  run (fun () ->
    let fake, ic, oc = new_fake () in
    let rpc = Jsonrpc.create ic oc in
    let* () = Jsonrpc.start rpc in
    let pending = Jsonrpc.send_request rpc "ping" (`Assoc []) in
    let* _ = expect_request fake "ping" in
    let* () = Lwt_io.write fake.to_client "Content-Length: 5\r\n\r\n{oops" in
    let* () = Lwt_io.flush fake.to_client in
    let* outcome =
      with_timeout 10. "the request to fail"
        (Lwt.catch
           (fun () ->
             let* _ = pending in
             Lwt.return "answered")
           (function
             | Jsonrpc.Process_exited _ -> Lwt.return "failed"
             | exn -> Lwt.return (Printexc.to_string exn)))
    in
    Alcotest.(check string) "pending request" "failed" outcome;
    Alcotest.(check bool) "stopped" false (Jsonrpc.is_running rpc);
    Lwt.return_unit)

(* ========================================================================== *)
(* Test runner                                                                *)
(* ========================================================================== *)

let () =
  Alcotest.run "copilot-sdk-ocaml"
    [ ( "types"
      , [ Alcotest.test_case "connection_state_to_string" `Quick
            test_connection_state_to_string
        ; Alcotest.test_case "tool_result_type_roundtrip" `Quick
            test_tool_result_type_roundtrip
        ; Alcotest.test_case "reasoning_effort_to_string" `Quick
            test_reasoning_effort_to_string
        ; Alcotest.test_case "default_session_config" `Quick
            test_default_session_config
        ; Alcotest.test_case "make_message" `Quick test_make_message
        ; Alcotest.test_case "make_tool_result" `Quick test_make_tool_result
        ; Alcotest.test_case "make_tool_result_with_error" `Quick
            test_make_tool_result_with_error
        ; Alcotest.test_case "make_tool_definition" `Quick test_make_tool_definition
        ; Alcotest.test_case "default_client_options" `Quick
            test_default_client_options
        ] )
    ; ( "json_serialization"
      , [ Alcotest.test_case "tool_result_to_yojson" `Quick
            test_tool_result_to_yojson
        ; Alcotest.test_case "message_options_to_yojson" `Quick
            test_message_options_to_yojson
        ; Alcotest.test_case "tool_definition_to_yojson" `Quick
            test_tool_definition_to_yojson
        ; Alcotest.test_case "session_config_to_yojson" `Quick
            test_session_config_to_yojson
        ; Alcotest.test_case "permission_result_to_yojson" `Quick
            test_permission_result_to_yojson
        ] )
    ; ( "json_deserialization"
      , [ Alcotest.test_case "tool_invocation_of_yojson" `Quick
            test_tool_invocation_of_yojson
        ; Alcotest.test_case "session_event_of_yojson" `Quick
            test_session_event_of_yojson
        ; Alcotest.test_case "session_event_unknown_type" `Quick
            test_session_event_unknown_type
        ; Alcotest.test_case "get_status_response_of_yojson" `Quick
            test_get_status_response_of_yojson
        ] )
    ; ( "version"
      , [ Alcotest.test_case "version_constants" `Quick test_version_constants
        ] )
    ; ( "protocol_v4"
      , [ Alcotest.test_case "group_session_params_resume" `Quick
            test_group_session_params_resume
        ; Alcotest.test_case "group_session_params_legacy_provider" `Quick
            test_group_session_params_legacy_provider
        ; Alcotest.test_case "empty_mode_defaults" `Quick test_empty_mode_defaults
        ; Alcotest.test_case "shell_output_and_policy_failure" `Quick
            test_shell_output_and_policy_failure
        ] )
    ; ( "user_input"
      , [ Alcotest.test_case "image_attachments" `Quick test_user_input_image_attachments
        ] )
    ; ( "tools"
      , [ Alcotest.test_case "make_string_param" `Quick test_make_string_param
        ; Alcotest.test_case "make_object_schema" `Quick test_make_object_schema
        ] )
    ; ( "client"
      , [ Alcotest.test_case "initial_state" `Quick test_client_initial_state
        ; Alcotest.test_case "with_options" `Quick test_client_with_options
        ; Alcotest.test_case "cli_command" `Quick test_cli_command
        ; Alcotest.test_case "cli_environment" `Quick test_cli_environment
        ] )
    ; ( "jsonrpc"
      , [ Alcotest.test_case "create" `Quick test_jsonrpc_create
        ; Alcotest.test_case "read failure fails pending requests" `Quick test_jsonrpc_read_failure
        ] )
    ; ( "protocol_4_dispatch"
      , [ Alcotest.test_case "tool event answered" `Quick test_tool_event_answered
        ; Alcotest.test_case "tool event failure" `Quick test_tool_event_failure
        ; Alcotest.test_case "tool event not owned" `Quick test_tool_event_not_owned
        ; Alcotest.test_case "tool event duplicate" `Quick test_tool_event_duplicate
        ; Alcotest.test_case "tool event completed" `Quick test_tool_event_completed
        ; Alcotest.test_case "tool progress" `Quick test_tool_progress
        ; Alcotest.test_case "permission event" `Quick test_permission_event
        ; Alcotest.test_case "permission event ignored" `Quick test_permission_event_ignored
        ; Alcotest.test_case "elicitation event" `Quick test_elicitation_event
        ; Alcotest.test_case "command event" `Quick test_command_event
        ; Alcotest.test_case "client routes events" `Quick test_client_routes_events
        ] )
    ; ( "v3_2"
      , [ Alcotest.test_case "create payload" `Quick test_create_payload
        ; Alcotest.test_case "resume payload" `Quick test_resume_payload
        ; Alcotest.test_case "host policy pre-check" `Quick test_host_policy_pre_check
        ; Alcotest.test_case "host policy without capability" `Quick
            test_host_policy_without_capability
        ; Alcotest.test_case "commands.list and context board" `Quick
            test_runtime_commands_and_context_board
        ; Alcotest.test_case "occurredAt" `Quick test_occurred_at
        ] )
    ]
