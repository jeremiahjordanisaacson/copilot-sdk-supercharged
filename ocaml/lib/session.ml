(* Copyright (c) Microsoft Corporation. All rights reserved. *)

(** Copilot session -- manages a single conversation. *)

(* ========================================================================== *)
(* Types                                                                      *)
(* ========================================================================== *)

type event_handler = Types.session_event -> unit Lwt.t

type tool_handler =
  Types.tool_invocation -> Types.tool_result Lwt.t

type permission_handler =
  Yojson.Safe.t -> string -> Types.permission_result Lwt.t

type exit_plan_mode_handler =
  Types.exit_plan_mode_request -> Types.exit_plan_mode_response Lwt.t

type t = {
  rpc : Jsonrpc.t;
  session_id : string;
  config : Types.session_config;
  mutable event_handlers : event_handler list;
  tool_handlers : (string, tool_handler) Hashtbl.t;
  mutable permission_handler : permission_handler option;
  mutable exit_plan_mode_handler : exit_plan_mode_handler option;
  mutable trace_context_provider : (unit -> Types.trace_context) option;
  mutable idle : bool;
  (* Pending shell authentication prompts, keyed by request id. *)
  pending_shell_auth : (string, unit Lwt.u) Hashtbl.t;
  (* External tool calls in flight, by request id, with the token of the run
     that owns each. *)
  pending_tools : (string, int) Hashtbl.t;
  mutable next_token : int;
  mutable elicitation_handler : Types.elicitation_handler option;
  command_handlers : (string, Types.command_handler) Hashtbl.t;
  mutable host_policy_pre_check : Types.host_policy_pre_check option;
  mutable disconnected : bool;
}

(* ========================================================================== *)
(* Construction                                                               *)
(* ========================================================================== *)

(* Under SDK protocol 4 custom tools, permission prompts, elicitation and
   slash commands arrive as broadcast session events (see dispatch_event);
   the client routes exitPlanMode.request and hostPolicy.preCheck by
   session id. *)
let create ~rpc ~session_id ~(config : Types.session_config) =
  { rpc
  ; session_id
  ; config
  ; event_handlers = []
  ; tool_handlers = Hashtbl.create 8
  ; permission_handler = config.Types.on_permission_request
  ; exit_plan_mode_handler = None
  ; trace_context_provider = None
  ; idle = false
  ; pending_shell_auth = Hashtbl.create 4
  ; pending_tools = Hashtbl.create 4
  ; next_token = 0
  ; elicitation_handler = config.Types.elicitation_handler
  ; command_handlers = Hashtbl.create 4
  ; host_policy_pre_check = config.Types.host_policy_pre_check
  ; disconnected = false
  }

(* ========================================================================== *)
(* Protocol 4 broadcast requests                                              *)
(* ========================================================================== *)

let json_member (json : Yojson.Safe.t) (key : string) : Yojson.Safe.t option =
  match json with
  | `Assoc fields -> (match List.assoc_opt key fields with Some `Null -> None | v -> v)
  | _ -> None

let json_string (json : Yojson.Safe.t) (key : string) : string option =
  match json_member json key with Some (`String s) -> Some s | _ -> None

let json_bool (json : Yojson.Safe.t) (key : string) : bool option =
  match json_member json key with Some (`Bool b) -> Some b | _ -> None

let request_with_session (t : t) (method_ : string) (extra : (string * Yojson.Safe.t) list)
    : Yojson.Safe.t Lwt.t =
  Jsonrpc.send_request t.rpc method_ (`Assoc (("sessionId", `String t.session_id) :: extra))

(* Sends a session request; [Some exn] when it failed. *)
let try_request (t : t) (method_ : string) (extra : (string * Yojson.Safe.t) list)
    : exn option Lwt.t =
  Lwt.catch
    (fun () ->
      let open Lwt.Syntax in
      let* _result = request_with_session t method_ extra in
      Lwt.return_none)
    (fun exn -> Lwt.return_some exn)

(* A non-empty message for an exception. *)
let exn_message (exn : exn) : string =
  let message =
    match exn with
    | Failure m | Invalid_argument m -> m
    | Jsonrpc.Jsonrpc_error err -> err.Jsonrpc.message
    | exn -> Printexc.to_string exn
  in
  if String.trim message = "" then "Error" else message

(* Running tool calls by (session id, tool call id), for report_progress. *)
type tool_call_context = {
  tc_id : int;
  tc_request_id : string;
  tc_report : string -> unit Lwt.t;
}

let active_tool_calls : (string * string, tool_call_context list) Hashtbl.t = Hashtbl.create 16

let tool_call_counter = ref 0

let report_progress (invocation : Types.tool_invocation) (message : string) : unit Lwt.t =
  match Hashtbl.find_opt active_tool_calls (invocation.Types.session_id, invocation.Types.tool_call_id) with
  | Some (context :: _) -> Lwt.catch (fun () -> context.tc_report message) (fun _ -> Lwt.return_unit)
  | _ -> Lwt.return_unit

let tool_request_id (invocation : Types.tool_invocation) : string option =
  match Hashtbl.find_opt active_tool_calls (invocation.Types.session_id, invocation.Types.tool_call_id) with
  | Some (context :: _) -> Some context.tc_request_id
  | _ -> None

let with_tool_call_context (invocation : Types.tool_invocation) (request_id : string)
    (report : string -> unit Lwt.t) (run : unit -> 'a Lwt.t) : 'a Lwt.t =
  incr tool_call_counter;
  let context = { tc_id = !tool_call_counter; tc_request_id = request_id; tc_report = report } in
  let key = (invocation.Types.session_id, invocation.Types.tool_call_id) in
  let existing = Option.value (Hashtbl.find_opt active_tool_calls key) ~default:[] in
  Hashtbl.replace active_tool_calls key (context :: existing);
  Lwt.finalize run (fun () ->
    (match Hashtbl.find_opt active_tool_calls key with
     | Some contexts ->
       (match List.filter (fun c -> c.tc_id <> context.tc_id) contexts with
        | [] -> Hashtbl.remove active_tool_calls key
        | rest -> Hashtbl.replace active_tool_calls key rest)
     | None -> ());
    Lwt.return_unit)

(* Only the run that still owns the request answers it, and never after the
   session disconnected. *)
let claim_pending_tool (t : t) (request_id : string) (token : int) : bool =
  if t.disconnected then false
  else
    match Hashtbl.find_opt t.pending_tools request_id with
    | Some owner when owner = token ->
      Hashtbl.remove t.pending_tools request_id;
      true
    | _ -> false

let execute_tool_and_respond (t : t) (request_id : string) (token : int)
    (invocation : Types.tool_invocation) (handler : tool_handler) : unit Lwt.t =
  let open Lwt.Syntax in
  let active = ref true in
  (* Best effort: failures, including method-not-found on older runtimes,
     never reach the handler or fail the call. *)
  let report message =
    if !active && not t.disconnected then
      let* _failure =
        try_request t "session.tools.reportProgress"
          [ ("requestId", `String request_id); ("message", `String message) ]
      in
      Lwt.return_unit
    else Lwt.return_unit
  in
  let* outcome =
    with_tool_call_context invocation request_id report (fun () ->
      Lwt.finalize
        (fun () ->
          Lwt.catch
            (fun () ->
              let* result = handler invocation in
              Lwt.return_ok (Types.tool_result_to_yojson result))
            (fun exn -> Lwt.return_error exn))
        (fun () ->
          active := false;
          Lwt.return_unit))
  in
  let answer_error message =
    let* _failure =
      try_request t "session.tools.handlePendingToolCall"
        [ ("requestId", `String request_id); ("error", `String message) ]
    in
    Lwt.return_unit
  in
  (* Claimed before answering: external_tool.completed can arrive before the
     answer's response and must not cancel it. *)
  if not (claim_pending_tool t request_id token) then Lwt.return_unit
  else
    match outcome with
    | Ok result ->
      let* failure =
        try_request t "session.tools.handlePendingToolCall"
          [ ("requestId", `String request_id); ("result", result) ]
      in
      (* {"success": false} (another connection answered first) is not an
         error; a JSON-RPC error leaves the call pending, so answer it. *)
      (match failure with
       | Some (Jsonrpc.Jsonrpc_error err) -> answer_error (exn_message (Jsonrpc.Jsonrpc_error err))
       | _ -> Lwt.return_unit)
    | Error exn -> answer_error (exn_message exn)

let on_external_tool_requested (t : t) (data : Yojson.Safe.t) : unit =
  match json_string data "requestId", json_string data "toolName" with
  (* hasHandler false: declared without a handler. A tool this session did not
     register belongs to another connection and is never answered here. *)
  | Some request_id, Some tool_name when json_bool data "hasHandler" <> Some false ->
    (match Hashtbl.find_opt t.tool_handlers tool_name with
     | Some handler when not (Hashtbl.mem t.pending_tools request_id) ->
       t.next_token <- t.next_token + 1;
       let token = t.next_token in
       Hashtbl.replace t.pending_tools request_id token;
       let invocation : Types.tool_invocation =
         { Types.session_id = t.session_id
         ; tool_call_id = Option.value (json_string data "toolCallId") ~default:""
         ; tool_name
         ; arguments = Option.value (json_member data "arguments") ~default:`Null
         }
       in
       Lwt.async (fun () -> execute_tool_and_respond t request_id token invocation handler)
     | _ -> ())
  | _ -> ()

(* The runtime settled the call: a run still in progress no longer answers. *)
let on_external_tool_completed (t : t) (data : Yojson.Safe.t) : unit =
  match json_string data "requestId" with
  | Some request_id -> Hashtbl.remove t.pending_tools request_id
  | None -> ()

let on_permission_requested (t : t) (data : Yojson.Safe.t) : unit =
  (* Already settled by a permissionRequest hook; no answer is needed. *)
  if json_bool data "resolvedByHook" = Some true then ()
  else
    match t.permission_handler, json_string data "requestId", json_member data "permissionRequest" with
    | Some handler, Some request_id, Some request ->
      Lwt.async (fun () ->
        let open Lwt.Syntax in
        let answer kind =
          if t.disconnected then Lwt.return_none
          else
            try_request t "session.permissions.handlePendingPermissionRequest"
              [ ("requestId", `String request_id); ("result", `Assoc [ ("kind", `String kind) ]) ]
        in
        let* decided =
          Lwt.catch
            (fun () ->
              let* result = handler request t.session_id in
              Lwt.return_ok (Types.permission_decision_to_string result.Types.decision))
            (fun exn -> Lwt.return_error exn)
        in
        match decided with
        | Ok kind ->
          let* failure = answer kind in
          (match failure with
           | Some _ ->
             let* _ = answer "user-not-available" in
             Lwt.return_unit
           | None -> Lwt.return_unit)
        | Error _ ->
          let* _ = answer "user-not-available" in
          Lwt.return_unit)
    | _ -> ()

let on_elicitation_requested (t : t) (data : Yojson.Safe.t) : unit =
  match t.elicitation_handler, json_string data "requestId" with
  | Some handler, Some request_id ->
    Lwt.async (fun () ->
      let open Lwt.Syntax in
      let context : Types.elicitation_context =
        { Types.ec_session_id = t.session_id
        ; ec_request_id = request_id
        ; ec_message = Option.value (json_string data "message") ~default:""
        ; ec_requested_schema = json_member data "requestedSchema"
        ; ec_mode = json_string data "mode"
        ; ec_elicitation_source = json_string data "elicitationSource"
        ; ec_url = json_string data "url"
        }
      in
      let answer result =
        try_request t "session.ui.handlePendingElicitation"
          [ ("requestId", `String request_id); ("result", result) ]
      in
      let cancel = `Assoc [ ("action", `String "cancel") ] in
      let* outcome =
        Lwt.catch
          (fun () ->
            let* result = handler context in
            Lwt.return_ok (Types.elicitation_result_to_yojson result))
          (fun exn -> Lwt.return_error exn)
      in
      match outcome with
      | Ok result ->
        let* failure = answer result in
        (match failure with
         | Some _ ->
           let* _ = answer cancel in
           Lwt.return_unit
         | None -> Lwt.return_unit)
      | Error _ ->
        let* _ = answer cancel in
        Lwt.return_unit)
  | _ -> ()

let on_command_execute (t : t) (data : Yojson.Safe.t) : unit =
  match json_string data "requestId" with
  | None -> ()
  | Some request_id ->
    Lwt.async (fun () ->
      let open Lwt.Syntax in
      let name = Option.value (json_string data "commandName") ~default:"" in
      let answer extra =
        let* _failure =
          try_request t "session.commands.handlePendingCommand"
            (("requestId", `String request_id) :: extra)
        in
        Lwt.return_unit
      in
      match Hashtbl.find_opt t.command_handlers name with
      | None -> answer [ ("error", `String ("Unknown command: " ^ name)) ]
      | Some handler ->
        let context : Types.command_context =
          { Types.cc_session_id = t.session_id
          ; cc_command = Option.value (json_string data "command") ~default:""
          ; cc_command_name = name
          ; cc_args = Option.value (json_string data "args") ~default:""
          }
        in
        let* outcome =
          Lwt.catch
            (fun () ->
              let* () = handler context in
              Lwt.return_ok ())
            (fun exn -> Lwt.return_error exn)
        in
        if t.disconnected then Lwt.return_unit
        else
          match outcome with
          | Ok () -> answer []
          | Error exn -> answer [ ("error", `String (exn_message exn)) ])

(* Answers the broadcast request an event carries, if any. Handlers run as
   separate Lwt threads, so the transport's read loop never waits on them. *)
let handle_broadcast_event (t : t) (event : Types.session_event) : unit =
  if not t.disconnected then
    match event.Types.event_type with
    | Types.Unknown "external_tool.requested" -> on_external_tool_requested t event.Types.data
    | Types.Unknown "external_tool.completed" -> on_external_tool_completed t event.Types.data
    | Types.PermissionRequested -> on_permission_requested t event.Types.data
    | Types.Unknown "elicitation.requested" -> on_elicitation_requested t event.Types.data
    | Types.Unknown "command.execute" -> on_command_execute t event.Types.data
    | _ -> ()

(* ========================================================================== *)
(* Event dispatching                                                          *)
(* ========================================================================== *)

let dispatch_event (t : t) (event : Types.session_event) : unit Lwt.t =
  handle_broadcast_event t event;
  (match event.event_type with
   | SessionIdle -> t.idle <- true
   | _ -> t.idle <- false);
  Lwt_list.iter_s (fun handler -> handler event) t.event_handlers

(* Events of other sessions are ignored. The client routes events by session
   id itself and does not call this. *)
let setup_notifications (t : t) : unit =
  Jsonrpc.set_notification_handler t.rpc
    (fun method_ params ->
      if method_ = "session.event" || method_ = "session/event" then begin
        (* Protocol 4 wraps the event as {sessionId, event}; older payloads
           carry the event itself. *)
        let event_json =
          match params with
          | `Assoc fields ->
            (match List.assoc_opt "event" fields with
             | Some event -> (match event with `Assoc _ -> event | _ -> params)
             | None -> params)
          | _ -> params
        in
        let for_this_session =
          match json_string params "sessionId" with
          | Some session_id -> session_id = t.session_id
          | None -> true
        in
        match Types.session_event_of_yojson event_json with
        | Ok event when for_this_session -> dispatch_event t event
        | _ -> Lwt.return_unit
      end
      else Lwt.return_unit)

(* ========================================================================== *)
(* Public API                                                                 *)
(* ========================================================================== *)

let session_id (t : t) : string = t.session_id

let on (t : t) (handler : event_handler) : unit =
  t.event_handlers <- handler :: t.event_handlers

let inject_trace_context (t : t) (params : Yojson.Safe.t) : Yojson.Safe.t =
  match t.trace_context_provider with
  | None -> params
  | Some provider ->
    (try
       let ctx = provider () in
       let fields = match params with `Assoc fs -> fs | _ -> [] in
       let fields = match ctx.traceparent with
         | Some tp -> ("traceparent", `String tp) :: fields
         | None -> fields
       in
       let fields = match ctx.tracestate with
         | Some ts -> ("tracestate", `String ts) :: fields
         | None -> fields
       in
       `Assoc fields
     with _ -> params)

let send (t : t) (msg : Types.message_options) : unit Lwt.t =
  (* session.send takes the message fields (prompt, source, responseFormat,
     clientTurnId, ...) next to the session id. *)
  let message_fields =
    match Types.message_options_to_yojson msg with
    | `Assoc fields -> fields
    | _ -> []
  in
  let params = `Assoc (("sessionId", `String t.session_id) :: message_fields) in
  let params = inject_trace_context t params in
  let open Lwt.Syntax in
  let* _result = Jsonrpc.send_request t.rpc "session.send" params in
  Lwt.return_unit

let send_and_wait ?(timeout = 60.0) (t : t) (msg : Types.message_options)
    : Types.session_event option Lwt.t =
  let open Lwt.Syntax in
  let waiter, resolver = Lwt.wait () in
  let resolved = ref false in
  let handler (event : Types.session_event) : unit Lwt.t =
    if not !resolved then
      (match event.event_type with
       | AssistantMessage | SessionIdle | SessionError ->
         resolved := true;
         Lwt.wakeup resolver (Some event);
         Lwt.return_unit
       | _ -> Lwt.return_unit)
    else Lwt.return_unit
  in
  on t handler;
  let* () = send t msg in
  let timeout_thread =
    let* () = Lwt_unix.sleep timeout in
    if not !resolved then (
      resolved := true;
      Lwt.wakeup resolver None);
    Lwt.return_unit
  in
  Lwt.async (fun () -> timeout_thread);
  waiter

let register_tool (t : t) (name : string) (handler : tool_handler) : unit =
  Hashtbl.replace t.tool_handlers name handler

let register_permission_handler (t : t) (handler : permission_handler) : unit =
  t.permission_handler <- Some handler

let register_exit_plan_mode_handler (t : t) (handler : exit_plan_mode_handler) : unit =
  t.exit_plan_mode_handler <- Some handler

let register_trace_context_provider (t : t) (provider : unit -> Types.trace_context) : unit =
  t.trace_context_provider <- Some provider

let register_elicitation_handler (t : t) (handler : Types.elicitation_handler) : unit =
  t.elicitation_handler <- Some handler

let register_command (t : t) (name : string) (handler : Types.command_handler) : unit =
  Hashtbl.replace t.command_handlers name handler

let host_policy_pre_check (t : t) : Types.host_policy_pre_check option =
  if t.disconnected then None else t.host_policy_pre_check

(* Stops answering broadcast requests: running tool calls are not answered,
   progress reports do nothing, and the host policy pre-check is dropped. *)
let mark_disconnected (t : t) : unit =
  t.disconnected <- true;
  Hashtbl.reset t.pending_tools;
  t.host_policy_pre_check <- None

let destroy (t : t) : unit Lwt.t =
  let params = `Assoc [ ("sessionId", `String t.session_id) ] in
  let open Lwt.Syntax in
  let* _result = Jsonrpc.send_request t.rpc "session/destroy" params in
  Lwt.return_unit

let is_idle (t : t) : bool = t.idle

(* ========================================================================== *)
(* v2.6.0 / v3.0.0 session RPCs and host callbacks                            *)
(* ========================================================================== *)

let switch_auto_tier (t : t) (auto_tier : string option) : Yojson.Safe.t Lwt.t =
  let tier = match auto_tier with Some value -> `String value | None -> `Null in
  request_with_session t "session.model.switchAutoTier" [ ("autoTier", tier) ]

let detach (t : t) : unit Lwt.t =
  let open Lwt.Syntax in
  let* _result = request_with_session t "session.detach" [] in
  mark_disconnected t;
  Hashtbl.iter (fun _request_id cancel -> Lwt.wakeup_later cancel ()) t.pending_shell_auth;
  Hashtbl.reset t.pending_shell_auth;
  Lwt.return_unit

let get_managed_settings (t : t) : Yojson.Safe.t Lwt.t =
  request_with_session t "session.managedSettings.get" []

let recheck_policy_helper (t : t) : Yojson.Safe.t Lwt.t =
  request_with_session t "session.managedSettings.recheckPolicyHelper" []

let set_permission_mode (t : t) (mode : string) : Types.permission_mode_set_result Lwt.t =
  let open Lwt.Syntax in
  let* result = request_with_session t "session.permissions.setMode" [ ("mode", `String mode) ] in
  Lwt.return (Types.permission_mode_set_result_of_yojson result)

let handle_hooks_invoke (t : t) (hook_type : string) (input : Yojson.Safe.t)
    : Yojson.Safe.t option Lwt.t =
  let handler =
    match hook_type with
    | "subagentStart" -> t.config.Types.on_subagent_start
    | "subagentStop" -> t.config.Types.on_subagent_stop
    | _ -> None
  in
  match handler with
  | Some hook -> hook input
  | None -> Lwt.return_none

let handle_shell_authentication (t : t) (request : Types.shell_authentication_request)
    : Types.shell_authentication_response Lwt.t =
  let open Lwt.Syntax in
  let request_id = request.Types.sar_request_id in
  match t.config.Types.on_shell_authentication_request with
  | None -> Lwt.return Types.Shell_auth_cancel
  | Some _ when Hashtbl.mem t.pending_shell_auth request_id ->
    Lwt.return Types.Shell_auth_cancel
  | Some handler ->
    let cancelled, cancel = Lwt.wait () in
    Hashtbl.replace t.pending_shell_auth request_id cancel;
    let answer =
      Lwt.catch (fun () -> handler request) (fun _exn -> Lwt.return Types.Shell_auth_cancel)
    in
    let on_cancel =
      let* () = cancelled in
      Lwt.return Types.Shell_auth_cancel
    in
    let* response = Lwt.pick [ answer; on_cancel ] in
    Hashtbl.remove t.pending_shell_auth request_id;
    Lwt.return response

let cancel_shell_authentication (t : t) (request_id : string) : unit =
  match Hashtbl.find_opt t.pending_shell_auth request_id with
  | Some cancel ->
    Hashtbl.remove t.pending_shell_auth request_id;
    Lwt.wakeup_later cancel ()
  | None -> ()

let handle_memory_store (t : t) (memory : Types.stored_memory) : unit Lwt.t =
  match t.config.Types.on_store_memory with
  | Some store -> store memory
  | None -> Lwt.fail_with "No memory store is registered for this session"

let handle_user_input_request (t : t) (request : Types.user_input_request)
    : Types.user_input_response Lwt.t =
  match t.config.Types.on_user_input_request with
  | Some handler -> handler request
  | None -> Lwt.fail_with "No user input handler registered"

let handle_exit_plan_mode_request (t : t) (params : Yojson.Safe.t)
    : Types.exit_plan_mode_response Lwt.t =
  match t.exit_plan_mode_handler with
  | None -> Lwt.return (Types.default_exit_plan_mode_response ())
  | Some handler ->
    (match Types.exit_plan_mode_request_of_yojson params with
     | Error _ -> Lwt.return (Types.default_exit_plan_mode_response ())
     | Ok request ->
       Lwt.catch
         (fun () -> handler request)
         (fun _exn -> Lwt.return (Types.default_exit_plan_mode_response ())))

(* ========================================================================== *)
(* v3.2.0 permission capabilities and configuration                           *)
(* ========================================================================== *)

let get_permission_capabilities (t : t) : Types.permissions_capabilities Lwt.t =
  let open Lwt.Syntax in
  let* result = request_with_session t "session.permissions.getCapabilities" [] in
  Lwt.return (Types.permissions_capabilities_of_yojson result)

let configure_permissions (t : t) (params : Yojson.Safe.t) : bool Lwt.t =
  let open Lwt.Syntax in
  let members =
    match params with
    | `Assoc fields -> List.filter (fun (key, value) -> value <> `Null && key <> "sessionId") fields
    | _ -> []
  in
  let* result = request_with_session t "session.permissions.configure" members in
  Lwt.return (json_bool result "success" = Some true)
