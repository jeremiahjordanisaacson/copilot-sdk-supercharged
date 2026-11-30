(* Copyright (c) Microsoft Corporation. All rights reserved. *)

(** Copilot session -- a single conversation with the Copilot CLI.

    Each session manages its own event stream, tool handlers, and
    permission handling. *)

(** {1 Types} *)

type event_handler = Types.session_event -> unit Lwt.t
(** Callback invoked for every session event. *)

type tool_handler =
  Types.tool_invocation -> Types.tool_result Lwt.t
(** Callback invoked when the agent calls a registered tool. *)

type permission_handler =
  Yojson.Safe.t -> string -> Types.permission_result Lwt.t
(** [permission_handler request session_id] decides whether a permission
    request should be approved or denied. *)

type exit_plan_mode_handler =
  Types.exit_plan_mode_request -> Types.exit_plan_mode_response Lwt.t
(** Callback invoked when the agent requests to exit plan mode. *)

(** {1 Session handle} *)

type t

val create :
  rpc:Jsonrpc.t ->
  session_id:string ->
  config:Types.session_config ->
  t
(** [create ~rpc ~session_id ~config] builds a new session handle. The
    underlying RPC connection must already be started. *)

val session_id : t -> string
(** [session_id t] returns the unique identifier of this session. *)

val on : t -> event_handler -> unit
(** [on t handler] registers an event listener. *)

val send : t -> Types.message_options -> unit Lwt.t
(** [send t msg] sends a user message into the session. *)

val send_and_wait :
  ?timeout:float -> t -> Types.message_options -> Types.session_event option Lwt.t
(** [send_and_wait ?timeout t msg] sends a message and waits for the
    terminal [assistant.message] or [session.idle] event. Returns [None]
    on timeout (default 60 s). *)

val register_tool : t -> string -> tool_handler -> unit
(** [register_tool t name handler] registers the handler for a tool declared
    in [session_config.tools]. The runtime requests a call with the
    [external_tool.requested] session event; the session runs the handler and
    answers with [session.tools.handlePendingToolCall] (an exception becomes
    the call's [error]). Events for tools without a registered handler are
    left to other connections. *)

val register_permission_handler : t -> permission_handler -> unit
(** [register_permission_handler t handler] replaces the permission callback.
    The runtime only asks sessions created with
    [session_config.on_permission_request] set ([permissions.request: true]
    is sent at creation), so set that option and use this to change it. *)

val register_exit_plan_mode_handler : t -> exit_plan_mode_handler -> unit
(** [register_exit_plan_mode_handler t handler] sets the exit plan mode callback. *)

val register_trace_context_provider : t -> (unit -> Types.trace_context) -> unit
(** [register_trace_context_provider t provider] sets a trace context provider
    that injects traceparent/tracestate into outgoing requests. *)

val register_elicitation_handler : t -> Types.elicitation_handler -> unit
(** [register_elicitation_handler t handler] replaces the elicitation handler
    ([session_config.elicitation_handler]). [elicitation.requested] events
    are answered with [session.ui.handlePendingElicitation]; a failing
    handler answers [{"action": "cancel"}]. *)

val register_command : t -> string -> Types.command_handler -> unit
(** [register_command t name handler] runs [handler] for the slash command
    [name] declared in [session_config.commands]. [command.execute] events
    are answered with [session.commands.handlePendingCommand]; an unknown
    command answers ["Unknown command: <name>"]. *)

(** {1 Tool progress (experimental)} *)

val report_progress : Types.tool_invocation -> string -> unit Lwt.t
(** [report_progress invocation message] reports progress for a running tool
    call; call it from the tool handler with the invocation it received. The
    runtime turns each report into a [tool.execution_progress] session event
    with the call's [toolCallId] and [message] as [progressMessage]. It is
    best effort: failures, including runtimes without
    [session.tools.reportProgress], are ignored and never fail the call. After
    the handler returns or the session disconnects it does nothing. *)

val tool_request_id : Types.tool_invocation -> string option
(** [tool_request_id invocation] is the runtime's pending request id of a
    running tool call (its [external_tool.requested] [requestId]). *)

(** {1 Permission capabilities and configuration} *)

val get_permission_capabilities : t -> Types.permissions_capabilities Lwt.t
(** [get_permission_capabilities t] calls [session.permissions.getCapabilities]. *)

val configure_permissions : t -> Yojson.Safe.t -> bool Lwt.t
(** [configure_permissions t params] calls [session.permissions.configure]
    with the members of the JSON object [params] (for example
    [`Assoc [ ("approveAllReadPermissionRequests", `Bool true) ]]); null
    members are not sent. Returns the runtime's [success] flag. *)

val destroy : t -> unit Lwt.t
(** [destroy t] terminates the session on the server side. *)

val setup_notifications : t -> unit
(** [setup_notifications t] makes [t] the receiver of the connection's
    [session.event] notifications (events of other sessions are ignored).
    {!Client} routes events by session id itself and does not call it; use
    it only for a session created directly with {!create}. *)

val dispatch_event : t -> Types.session_event -> unit Lwt.t
(** Delivers an event to the session: answers the protocol 4 broadcast
    requests it carries ([external_tool.requested], [permission.requested],
    [elicitation.requested], [command.execute]) on separate Lwt threads, then
    calls the event listeners. Used by {!Client}. *)

val host_policy_pre_check : t -> Types.host_policy_pre_check option
(** The session's host policy pre-check, unless it disconnected. Used by
    {!Client}. *)

val handle_exit_plan_mode_request : t -> Yojson.Safe.t -> Types.exit_plan_mode_response Lwt.t
(** Answers an [exitPlanMode.request] (approves without a handler). Used by
    {!Client}. *)

val mark_disconnected : t -> unit
(** Stops answering the session's broadcast requests. Used by {!Client}. *)

val is_idle : t -> bool
(** [is_idle t] is [true] when the last event was [session.idle]. *)

(** {1 v2.6.0 / v3.0.0 session operations} *)

val switch_auto_tier : t -> string option -> Yojson.Safe.t Lwt.t
(** [switch_auto_tier t tier] changes the Auto routing preference
    ([session.model.switchAutoTier]); [None] returns to the default
    routing. Experimental. *)

val detach : t -> unit Lwt.t
(** [detach t] sends [session.detach]: the session is released from this
    connection and can be resumed later. *)

val get_managed_settings : t -> Yojson.Safe.t Lwt.t
(** [get_managed_settings t] returns the managed settings in effect. *)

val recheck_policy_helper : t -> Yojson.Safe.t Lwt.t
(** [recheck_policy_helper t] re-runs the managed-settings policy helper
    ([session.managedSettings.recheckPolicyHelper]). *)

val set_permission_mode : t -> string -> Types.permission_mode_set_result Lwt.t
(** [set_permission_mode t mode] calls [session.permissions.setMode]. A
    refused change reports [pms_success = false] and may carry the reason
    {!Types.permission_mode_refusal_managed_policy}. *)

val handle_hooks_invoke : t -> string -> Yojson.Safe.t -> Yojson.Safe.t option Lwt.t
(** Dispatches a [hooks.invoke] request ("subagentStart" / "subagentStop")
    to the session's hook handlers. Used by {!Client}. *)

val handle_shell_authentication :
  t -> Types.shell_authentication_request -> Types.shell_authentication_response Lwt.t
(** Answers a [shellAuthentication.request] with the session's handler;
    cancels when no handler is set or the request is cancelled first. *)

val cancel_shell_authentication : t -> string -> unit
(** Cancels a pending shell authentication prompt by request id. *)

val handle_memory_store : t -> Types.stored_memory -> unit Lwt.t
(** Delivers a [memoryStore.store] request to the session's callback. *)

val handle_user_input_request :
  t -> Types.user_input_request -> Types.user_input_response Lwt.t
(** Answers a [userInput.request] (ask_user) with the session's
    [on_user_input_request] handler, passing through the request's
    [imageAttachmentConstraints], [requestId], and [_meta]. Used by {!Client}. *)
