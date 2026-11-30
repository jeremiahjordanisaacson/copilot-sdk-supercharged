#' CopilotSession
#'
#' Represents a single conversation session with the Copilot CLI.
#'
#' @description
#' A session maintains conversation state, handles events, and manages tool execution.
#' Sessions are created via \code{CopilotClient$create_session()} or resumed via
#' \code{CopilotClient$resume_session()}.
#'
#' @export
CopilotSession <- R6::R6Class(
  "CopilotSession",
  public = list(
    #' @field session_id Character. The unique identifier for this session.
    session_id = NULL,

    #' @field workspace_path Character or NULL. Path to workspace directory
    #'   when infinite sessions are enabled.
    workspace_path = NULL,

    #' @description Create a new CopilotSession.
    #'
    #' Note: This constructor is internal. Use CopilotClient$create_session()
    #' to create sessions.
    #'
    #' @param session_id Character. Session identifier.
    #' @param client JsonRpcClient R6 object.
    #' @param workspace_path Character or NULL.
    initialize = function(session_id, client, workspace_path = NULL) {
      self$session_id <- session_id
      self$workspace_path <- workspace_path
      private$client <- client
      private$event_handlers <- list()
      private$tool_handlers <- list()
      private$permission_handler <- NULL
      private$user_input_handler <- NULL
      private$exit_plan_mode_handler <- NULL
      private$trace_context_provider <- NULL
      private$hooks <- NULL
      private$disconnect_callbacks <- list()
      private$pending_tools <- new.env(parent = emptyenv())
      private$disconnected <- FALSE
    },

    #' @description Send a message to this session.
    #'
    #' @param prompt Character. The prompt/message text to send.
    #' @param attachments List or NULL. Optional file/directory attachments.
    #' @param mode Character or NULL. "enqueue" or "immediate".
    #' @param agent_mode Character or NULL. Agent mode for this message.
    #' @param display_prompt Character or NULL. Alternate prompt text to display.
    #' @param request_headers Named list or NULL. Extra HTTP headers for this message.
    #' @param response_format Character or NULL. Response format ("text", "image", or "json_object").
    #' @param image_options List or NULL. Image generation options (from \code{image_options()}).
    #' @param source Character or NULL. Message source: \code{MessageSource$USER},
    #'   \code{MessageSource$SYSTEM}, or \code{MessageSource$agent(id)}.
    #' @param response_schema Named list or NULL. JSON Schema for a structured response; sent as
    #'   a \code{json_schema} \code{responseFormat} (takes precedence over \code{response_format}).
    #' @param client_turn_id Character or NULL. Opaque caller-chosen ID for this turn, echoed on
    #'   the turn's events so the application can correlate them.
    #'
    #' @return Character. The message ID of the response.
    send = function(prompt, attachments = NULL, mode = NULL,
                    agent_mode = NULL, display_prompt = NULL, request_headers = NULL,
                    response_format = NULL, image_options = NULL,
                    source = NULL, response_schema = NULL, client_turn_id = NULL) {
      agent_mode <- agent_mode %||% private$default_agent_mode
      display_prompt <- display_prompt %||% private$default_display_prompt
      payload <- list(
        sessionId = self$session_id,
        prompt = prompt
      )
      if (!is.null(source)) payload$source <- source
      if (!is.null(client_turn_id)) payload$clientTurnId <- client_turn_id
      if (!is.null(attachments)) payload$attachments <- attachments
      if (!is.null(mode)) payload$mode <- mode
      if (!is.null(agent_mode)) payload$agentMode <- agent_mode
      if (!is.null(display_prompt)) payload$displayPrompt <- display_prompt
      if (!is.null(request_headers)) payload$requestHeaders <- request_headers
      if (!is.null(response_format)) payload$responseFormat <- response_format
      if (!is.null(response_schema)) {
        payload$responseFormat <- structured_response_format(response_schema)
      }
      if (!is.null(image_options)) payload$imageOptions <- image_options

      response <- private$client$request("session.send", payload)
      response$messageId
    },

    #' @description Send a message and wait until the session becomes idle.
    #'
    #' This is a convenience method that sends a message and then polls for
    #' events until session.idle is received. The event handlers registered
    #' via \code{on()} are still called for each event during the wait.
    #'
    #' @param prompt Character. The prompt/message text.
    #' @param attachments List or NULL. Optional attachments.
    #' @param mode Character or NULL. Processing mode.
    #' @param response_format Character or NULL. Response format ("text", "image", or "json_object").
    #' @param image_options List or NULL. Image generation options (from \code{image_options()}).
    #' @param timeout Numeric. Timeout in seconds (default 60).
    #' @param source Character or NULL. Message source (see \code{MessageSource}).
    #' @param response_schema Named list or NULL. JSON Schema for a structured response.
    #' @param client_turn_id Character or NULL. Opaque caller-chosen ID for this turn.
    #'
    #' @return The last assistant.message SessionEvent, or NULL if none received.
    send_and_wait = function(prompt, attachments = NULL, mode = NULL,
                             agent_mode = NULL, display_prompt = NULL,
                             request_headers = NULL,
                             response_format = NULL, image_options = NULL,
                             timeout = 60, source = NULL, response_schema = NULL,
                             client_turn_id = NULL) {
      last_assistant_message <- NULL
      error_event <- NULL
      idle_received <- FALSE

      # Temporary event handler to track idle and messages
      temp_handler <- function(event) {
        if (identical(event$type, "assistant.message")) {
          last_assistant_message <<- event
        } else if (identical(event$type, "session.idle")) {
          idle_received <<- TRUE
        } else if (identical(event$type, "session.error")) {
          error_msg <- if (!is.null(event$data$message)) event$data$message else "Unknown error"
          error_event <<- paste0("Session error: ", error_msg)
          idle_received <<- TRUE
        }
      }

      unsubscribe <- self$on(temp_handler)
      on.exit(unsubscribe(), add = TRUE)

      # Send the message
      self$send(prompt = prompt, attachments = attachments, mode = mode,
                agent_mode = agent_mode, display_prompt = display_prompt,
                request_headers = request_headers,
                response_format = response_format, image_options = image_options,
                source = source, response_schema = response_schema,
                client_turn_id = client_turn_id)

      # Poll until idle or timeout
      start_time <- proc.time()[["elapsed"]]
      while (!idle_received) {
        elapsed <- proc.time()[["elapsed"]] - start_time
        if (elapsed > timeout) {
          stop(paste0("Timeout after ", timeout, "s waiting for session.idle"))
        }
        # Poll processes incoming messages (notifications, requests)
        private$client$poll(timeout_ms = 500L)
      }

      if (!is.null(error_event)) {
        stop(error_event)
      }

      last_assistant_message
    },

    #' @description Send a message with a JSON Schema and return the parsed structured result.
    #'
    #' Sets \code{response_schema}, waits via \code{send_and_wait()}, and parses the final
    #' assistant message content as JSON.
    #'
    #' @param prompt Character. The prompt/message text.
    #' @param response_schema Named list. JSON Schema describing the expected result
    #'   (use \code{list(...)} for JSON arrays such as \code{required}).
    #' @param attachments List or NULL. Optional attachments.
    #' @param mode Character or NULL. Processing mode.
    #' @param agent_mode Character or NULL. Agent mode for this message.
    #' @param display_prompt Character or NULL. Alternate prompt text to display.
    #' @param request_headers Named list or NULL. Extra HTTP headers for this message.
    #' @param source Character or NULL. Message source (see \code{MessageSource}).
    #' @param timeout Numeric. Timeout in seconds (default 60).
    #' @param client_turn_id Character or NULL. Opaque caller-chosen ID for this turn.
    #'
    #' @return The parsed JSON result (named list / list).
    send_and_wait_structured = function(prompt, response_schema, attachments = NULL,
                                        mode = NULL, agent_mode = NULL,
                                        display_prompt = NULL, request_headers = NULL,
                                        source = NULL, timeout = 60, client_turn_id = NULL) {
      if (is.null(response_schema)) stop("response_schema is required")
      event <- self$send_and_wait(
        prompt = prompt, attachments = attachments, mode = mode,
        agent_mode = agent_mode, display_prompt = display_prompt,
        request_headers = request_headers, timeout = timeout,
        source = source, response_schema = response_schema,
        client_turn_id = client_turn_id
      )
      content <- if (is.null(event)) NULL else event$data[["content"]]
      if (!is.character(content) || length(content) != 1 || !nzchar(trimws(content))) {
        stop("The requested run completed without a structured assistant response")
      }
      jsonlite::fromJSON(content, simplifyVector = FALSE)
    },

    #' @description Subscribe to events from this session.
    #'
    #' @param handler Function(event). Called with each SessionEvent.
    #'
    #' @return A function that when called, unsubscribes the handler.
    on = function(handler) {
      private$event_handlers <- c(private$event_handlers, list(handler))
      local_handler <- handler
      function() {
        private$event_handlers <- Filter(
          function(h) !identical(h, local_handler),
          private$event_handlers
        )
      }
    },

    #' @description Dispatch an event to all registered handlers.
    #' @param event SessionEvent R6 object.
    #' @keywords internal
    dispatch_event = function(event) {
      for (handler in private$event_handlers) {
        tryCatch(
          handler(event),
          error = function(e) {
            message(paste("Error in session event handler:", e$message))
          }
        )
      }
    },

    #' @description Answer a protocol 4 broadcast request event.
    #'
    #' The runtime delivers custom tool calls, permission prompts, elicitations, slash commands
    #' and MCP OAuth requests as session events (\code{external_tool.requested},
    #' \code{permission.requested}, \code{elicitation.requested}, \code{command.execute},
    #' \code{mcp.oauth_required}) that this session answers with session RPCs. Answers are sent
    #' without waiting for their response because this runs inside the message loop; a
    #' \code{{success: false}} answer (another client answered first) is not an error.
    #' @param event_dict Named list. The raw event (\code{type}, \code{data}, ...).
    #' @keywords internal
    handle_broadcast_event = function(event_dict) {
      if (isTRUE(private$disconnected)) return(invisible(NULL))
      type <- event_dict[["type"]]
      data <- event_dict[["data"]]
      if (!is_single_string(type) || !is.list(data)) return(invisible(NULL))
      switch(type,
        "external_tool.requested" = private$handle_external_tool_requested(data),
        "external_tool.completed" = private$handle_external_tool_completed(data),
        "permission.requested" = private$handle_permission_requested(data),
        "elicitation.requested" = private$handle_elicitation_requested(data),
        "command.execute" = private$handle_command_execute(data),
        "mcp.oauth_required" = private$handle_mcp_oauth_required(data),
        NULL
      )
      invisible(NULL)
    },

    #' @description Register custom tool handlers.
    #' @param tools List of Tool R6 objects or NULL.
    #' @keywords internal
    register_tools = function(tools) {
      private$tool_handlers <- list()
      if (is.null(tools)) return(invisible(NULL))
      for (tool in tools) {
        if (!is.null(tool$name) && !is.null(tool$handler)) {
          private$tool_handlers[[tool$name]] <- tool$handler
        }
      }
    },

    #' @description Get a registered tool handler by name.
    #' @param name Character. Tool name.
    #' @return Function or NULL.
    #' @keywords internal
    get_tool_handler = function(name) {
      private$tool_handlers[[name]]
    },

    #' @description Register a permission request handler.
    #' @param handler Function or NULL.
    #' @keywords internal
    register_permission_handler = function(handler) {
      private$permission_handler <- handler
    },

    #' @description Whether a permission request handler is registered.
    #' @return Logical.
    #' @keywords internal
    has_permission_handler = function() {
      !is.null(private$permission_handler)
    },

    #' @description Register a user input handler.
    #' @param handler Function or NULL.
    #' @keywords internal
    register_user_input_handler = function(handler) {
      private$user_input_handler <- handler
    },

    #' @description Handle a user input request from the CLI.
    #' @param request Named list. The user input request data.
    #' @return Named list with answer, was_freeform and attachments.
    #' @keywords internal
    handle_user_input_request = function(request) {
      if (is.null(private$user_input_handler)) {
        stop("User input requested but no handler registered")
      }

      input_req <- UserInputRequest$new(
        question = request$question %||% "",
        choices = request$choices,
        allow_freeform = if (!is.null(request$allowFreeform)) request$allowFreeform else TRUE,
        image_attachment_constraints = user_input_image_attachment_constraints_from_list(
          request[["imageAttachmentConstraints"]]
        ),
        request_id = request[["requestId"]],
        meta = request[["_meta"]]
      )

      result <- private$user_input_handler(
        input_req,
        list(session_id = self$session_id)
      )

      if (inherits(result, "UserInputResponse")) {
        list(answer = result$answer, was_freeform = result$was_freeform,
             attachments = result$attachments)
      } else {
        list(answer = result$answer, was_freeform = isTRUE(result$wasFreeform %||% result$was_freeform),
             attachments = result[["attachments"]])
      }
    },

    #' @description Register hook handlers.
    #' @param hooks Named list of hook handler functions.
    #' @keywords internal
    register_hooks = function(hooks) {
      private$hooks <- hooks
    },

    #' @description Register an elicitation request handler.
    #' @param handler Function or NULL. Called with a context list (\code{session_id},
    #'   \code{request_id}, \code{message}, \code{requested_schema}, \code{mode},
    #'   \code{elicitation_source}, \code{url}, \code{meta}); returns an ElicitationResult or a
    #'   list with \code{action} ("accept", "decline" or "cancel") and optional \code{content}.
    #' @keywords internal
    register_elicitation_handler = function(handler) {
      private$elicitation_handler <- handler
    },

    #' @description Register an exit-plan-mode request handler.
    #' @param handler Function or NULL. Called with ExitPlanModeRequest.
    #' @keywords internal
    register_exit_plan_mode_handler = function(handler) {
      private$exit_plan_mode_handler <- handler
    },

    #' @description Register a shell authentication request handler.
    #' @param handler Function or NULL. Called with (ShellAuthenticationRequest, context).
    #' @keywords internal
    register_shell_authentication_handler = function(handler) {
      private$shell_authentication_handler <- handler
    },

    #' @description Answer a \code{shellAuthentication.request} from the CLI.
    #'
    #' Handler failures and any answer other than an accepted string become a cancellation.
    #' The answer is never logged.
    #' @param params Named list. The request payload.
    #' @return Named list: \code{list(action = "accept", value = ...)} or
    #'   \code{list(action = "cancel")}.
    #' @keywords internal
    handle_shell_authentication_request = function(params) {
      cancel <- list(action = "cancel")
      handler <- private$shell_authentication_handler
      if (is.null(handler)) return(cancel)
      request <- ShellAuthenticationRequest$new(
        request_id = params$requestId,
        program = params$program,
        prompt = params$prompt,
        input_kind = params$inputKind,
        command = if (is.character(params$command)) params$command else "",
        cwd = if (is.character(params$cwd)) params$cwd else ""
      )
      result <- tryCatch(
        handler(request, list(session_id = self$session_id)),
        error = function(e) NULL
      )
      result <- config_to_wire(result)
      if (!is.list(result) || !identical(result[["action"]], "accept")) return(cancel)
      value <- result[["value"]]
      if (!is.character(value) || length(value) != 1 || is.na(value)) return(cancel)
      list(action = "accept", value = value)
    },

    #' @description Register a memory store callback.
    #' @param handler Function or NULL. Called with (StoredMemory, context).
    #' @keywords internal
    register_memory_store = function(handler) {
      private$memory_store_handler <- handler
    },

    #' @description Handle a \code{memoryStore.store} request from the CLI.
    #' @param params Named list. The stored memory payload.
    #' @keywords internal
    handle_memory_store = function(params) {
      handler <- private$memory_store_handler
      if (is.null(handler)) stop("No memory store is registered")
      memory <- StoredMemory$new(
        session_id = params$sessionId,
        subject = params$subject,
        fact = params$fact,
        citations = params$citations,
        reason = params$reason
      )
      tryCatch(
        handler(memory, list(session_id = self$session_id)),
        error = function(e) {
          warning(paste("Memory store callback failed:", conditionMessage(e)))
          stop("Memory store callback failed")
        }
      )
      invisible(NULL)
    },

    #' @description Handle an exit-plan-mode request from the CLI.
    #' @param params Named list. The exit-plan-mode request data.
    #' @return Named list with approval decision.
    #' @keywords internal
    handle_exit_plan_mode_request = function(params) {
      if (is.null(private$exit_plan_mode_handler)) {
        return(list(approved = TRUE))
      }
      request <- ExitPlanModeRequest$new(
        summary = params$summary %||% "",
        actions = params$actions %||% character(0),
        recommended_action = params$recommendedAction %||% "",
        plan_content = params$planContent
      )
      result <- private$exit_plan_mode_handler(request)
      if (inherits(result, "ExitPlanModeResult")) {
        return(result$to_list())
      }
      return(result)
    },

    #' @description Register a trace context provider.
    #' @param provider Function or NULL. Called with no arguments, returns TraceContext or list.
    #' @keywords internal
    register_trace_context_provider = function(provider) {
      private$trace_context_provider <- provider
    },

    #' @description Register slash commands for this session.
    #' @param commands List of CommandDefinition objects (or lists with \code{name} and
    #'   \code{handler}) or NULL. A handler is called with a context list
    #'   (\code{session_id}, \code{command}, \code{command_name}, \code{args}) when the command
    #'   runs (\code{command.execute}); an error it raises is reported to the runtime.
    #' @keywords internal
    register_commands = function(commands) {
      private$commands <- commands
      private$command_handlers <- list()
      for (command in commands) {
        name <- command[["name"]]
        handler <- command[["handler"]]
        if (is_single_string(name) && is.function(handler)) {
          private$command_handlers[[name]] <- handler
        }
      }
      invisible(NULL)
    },

    #' @description Register the MCP OAuth handler (\code{on_mcp_auth_request}).
    #' @param handler Function or NULL. Called with the \code{mcp.oauth_required} event data
    #'   and a context list (\code{session_id}).
    #' @keywords internal
    register_mcp_auth_handler = function(handler) {
      private$mcp_auth_handler <- handler
      invisible(NULL)
    },

    #' @description Register the experimental host policy pre-check option.
    #' @param options List with \code{policy_revision} and \code{on_request}, or NULL.
    #' @keywords internal
    register_host_policy_pre_check = function(options) {
      private$host_policy_pre_check <- options
      invisible(NULL)
    },

    #' @description Whether a host policy pre-check handler is registered.
    #' @return Logical.
    #' @keywords internal
    has_host_policy_pre_check = function() {
      !isTRUE(private$disconnected) && is.function(private$host_policy_pre_check[["on_request"]])
    },

    #' @description Answer a \code{hostPolicy.preCheck} request with the registered handler.
    #' @param params Named list. The HostPolicyPreCheckRequest.
    #' @return Named list \code{list(decision = "approve" | "defer", policyRevision = ...)}.
    #' @keywords internal
    handle_host_policy_pre_check = function(params) {
      handler <- private$host_policy_pre_check[["on_request"]]
      if (!is.function(handler)) stop("Host policy pre-check owner is unavailable")
      request <- list(
        session_id = params[["sessionId"]],
        request_id = params[["requestId"]],
        permission_request = params[["permissionRequest"]],
        prompt_request = params[["promptRequest"]],
        agent_mode = params[["agentMode"]],
        policy_revision = params[["policyRevision"]]
      )
      host_policy_result_to_wire(handler(request), params[["policyRevision"]])
    },

    #' @description Read the session's permission capabilities
    #'   (\code{session.permissions.getCapabilities}, experimental).
    #' @return Named list (\code{assistedApproval}, \code{bypassPermissions}, and
    #'   \code{hostPolicyPreCheck} when the runtime supports it).
    get_permission_capabilities = function() {
      private$client$request(
        "session.permissions.getCapabilities",
        list(sessionId = self$session_id)
      )
    },

    #' @description Configure the session's permission behavior
    #'   (\code{session.permissions.configure}, experimental).
    #' @param params Named list of PermissionsConfigureParams members, all optional and sent
    #'   as given, for example
    #'   \code{list(hostPolicyPreCheck = list(enabled = TRUE, policyRevision = 1))},
    #'   \code{approveAllToolPermissionRequests}, \code{approveAllReadPermissionRequests},
    #'   \code{assistedApprovalInstructions} or \code{hostPolicyPermissionHandler}.
    #' @return Named list (\code{success}).
    configure_permissions = function(params = list()) {
      payload <- list(sessionId = self$session_id)
      for (key in names(params)) {
        if (!is.null(params[[key]])) payload[[key]] <- params[[key]]
      }
      private$client$request("session.permissions.configure", payload)
    },

    #' @description Set default message-send options applied to subsequent sends.
    #' @param agent_mode Character or NULL. Default agent mode.
    #' @param display_prompt Character or NULL. Default display prompt.
    #' @keywords internal
    set_default_message_options = function(agent_mode = NULL, display_prompt = NULL) {
      if (!is.null(agent_mode)) private$default_agent_mode <- agent_mode
      if (!is.null(display_prompt)) private$default_display_prompt <- display_prompt
      invisible(NULL)
    },

    #' @description Handle a hooks invocation from the CLI.
    #' @param hook_type Character. Hook type.
    #' @param input_data Any. Hook input.
    #' @return Hook output or NULL.
    #' @keywords internal
    handle_hooks_invoke = function(hook_type, input_data) {
      if (is.null(private$hooks)) return(NULL)

      handler_map <- list(
        preToolUse = private$hooks$on_pre_tool_use,
        postToolUse = private$hooks$on_post_tool_use,
        preMcpToolCall = private$hooks$on_pre_mcp_tool_call,
        userPromptSubmitted = private$hooks$on_user_prompt_submitted,
        userPromptTransformed = private$hooks$on_user_prompt_transformed,
        sessionStart = private$hooks$on_session_start,
        sessionEnd = private$hooks$on_session_end,
        errorOccurred = private$hooks$on_error_occurred,
        subagentStart = private$hooks$on_subagent_start,
        subagentStop = private$hooks$on_subagent_stop
      )

      handler <- handler_map[[hook_type]]
      if (is.null(handler)) return(NULL)

      tryCatch(
        handler(input_data, list(session_id = self$session_id)),
        error = function(e) NULL
      )
    },

    #' @description Retrieve metadata for this session.
    #' @return A named list containing the session metadata.
    get_metadata = function() {
      private$client$request(
        "session.getMetadata",
        list(sessionId = self$session_id)
      )
    },

    #' @description Retrieve all events/messages from this session's history.
    #' @return A list of SessionEvent R6 objects.
    get_messages = function() {
      response <- private$client$request(
        "session.getMessages",
        list(sessionId = self$session_id)
      )
      events_dicts <- response$events %||% list()
      lapply(events_dicts, session_event_from_list)
    },

    #' @description Destroy this session and release resources.
    #'
    #' Sends \code{session.detach} (falling back to \code{session.destroy} on CLIs that
    #' do not implement it). Session state on disk is preserved for later resume.
    destroy = function() {
      params <- list(sessionId = self$session_id)
      tryCatch(
        private$client$request("session.detach", params),
        json_rpc_error = function(e) {
          if (!identical(as.integer(e$code), -32601L)) stop(e)
          private$client$request("session.destroy", params)
        }
      )
      private$event_handlers <- list()
      private$tool_handlers <- list()
      private$permission_handler <- NULL
      private$user_input_handler <- NULL
      private$hooks <- NULL
      private$shell_authentication_handler <- NULL
      private$memory_store_handler <- NULL
      private$elicitation_handler <- NULL
      private$command_handlers <- list()
      private$mcp_auth_handler <- NULL
      private$host_policy_pre_check <- NULL
      private$disconnected <- TRUE
      callbacks <- private$disconnect_callbacks
      private$disconnect_callbacks <- list()
      for (callback in callbacks) {
        tryCatch(callback(), error = function(e) NULL)
      }
      invisible(NULL)
    },

    #' @description Register a callback run once when this session is destroyed.
    #' @param callback Function with no arguments.
    #' @keywords internal
    register_disconnect_callback = function(callback) {
      private$disconnect_callbacks <- c(private$disconnect_callbacks, list(callback))
      invisible(NULL)
    },

    #' @description Change the experimental Auto routing preference without changing the model.
    #' @param auto_tier Character ("efficiency", "balance", "intelligence", "fast") or NULL to
    #'   return to the provider's default Auto routing (sent as JSON null).
    #' @return Named list (status, effectiveAutoTier, pendingAutoTier, activatingAutoTier,
    #'   supersededAutoTier).
    set_auto_tier = function(auto_tier) {
      private$client$request(
        "session.model.switchAutoTier",
        list(sessionId = self$session_id, autoTier = auto_tier)
      )
    },

    #' @description Get the managed (enterprise) settings resolved for this session.
    #' @return Named list with the resolved managed settings.
    get_managed_settings = function() {
      private$client$request(
        "session.managedSettings.get",
        list(sessionId = self$session_id)
      )
    },

    #' @description Re-run the managed-settings policy helper for this session.
    #' @return Named list with the refreshed managed settings.
    recheck_policy_helper = function() {
      private$client$request(
        "session.managedSettings.recheckPolicyHelper",
        list(sessionId = self$session_id)
      )
    },

    #' @description Change the session's permission mode.
    #' @param mode Character. Permission mode to apply.
    #' @return A PermissionModeSetResult. When the runtime refuses the mode, \code{success} is
    #'   FALSE and \code{reason} explains why when known (for example
    #'   \code{PermissionModeRefusalReason$MANAGED_POLICY}).
    set_permission_mode = function(mode) {
      result <- private$client$request(
        "session.permissions.setMode",
        list(sessionId = self$session_id, mode = mode)
      )
      PermissionModeSetResult$new(
        success = result$success,
        mode = result$mode,
        reason = result$reason
      )
    },

    #' @description Abort the currently processing message.
    abort = function() {
      private$client$request("session.abort", list(sessionId = self$session_id))
      invisible(NULL)
    }
  ),

  private = list(
    client = NULL,
    event_handlers = NULL,
    tool_handlers = NULL,
    permission_handler = NULL,
    user_input_handler = NULL,
    exit_plan_mode_handler = NULL,
    trace_context_provider = NULL,
    hooks = NULL,
    elicitation_handler = NULL,
    commands = NULL,
    default_agent_mode = NULL,
    default_display_prompt = NULL,
    disconnect_callbacks = NULL,
    shell_authentication_handler = NULL,
    memory_store_handler = NULL,
    command_handlers = NULL,
    mcp_auth_handler = NULL,
    host_policy_pre_check = NULL,
    pending_tools = NULL,
    disconnected = FALSE,

    # Send a session RPC answer without waiting for its response (we may be inside the message
    # loop). A transport failure is reported as a warning: the runtime still owns the request.
    answer = function(method, params) {
      if (isTRUE(private$disconnected)) return(invisible(NULL))
      tryCatch(
        private$client$request_no_wait(method, params),
        error = function(e) {
          warning(paste0("Failed to send ", method, ": ", conditionMessage(e)), call. = FALSE)
        }
      )
      invisible(NULL)
    },

    handle_external_tool_requested = function(data) {
      request_id <- data[["requestId"]]
      tool_name <- data[["toolName"]]
      if (!is_single_string(request_id) || !is_single_string(tool_name)) return(invisible(NULL))
      # Another connection may own the tool: never answer for a tool without a local handler.
      if (isFALSE(data[["hasHandler"]])) return(invisible(NULL))
      handler <- private$tool_handlers[[tool_name]]
      if (!is.function(handler)) return(invisible(NULL))
      pending <- private$pending_tools
      if (exists(request_id, envir = pending, inherits = FALSE)) return(invisible(NULL))
      assign(request_id, "running", envir = pending)

      invocation <- ToolInvocation$new(
        session_id = self$session_id,
        tool_call_id = data[["toolCallId"]] %||% "",
        tool_name = tool_name,
        arguments = data[["arguments"]],
        request_id = request_id
      )
      session_id <- self$session_id
      client <- private$client
      invocation$set_progress_reporter(function(message) {
        if (isTRUE(private$disconnected)) return(invisible(NULL))
        client$request_no_wait("session.tools.reportProgress", list(
          sessionId = session_id, requestId = request_id, message = message
        ))
      })
      outcome <- tryCatch(
        list(result = tool_result_to_wire(handler(invocation))),
        error = function(e) list(error = condition_message_or_default(e))
      )
      # The handler is done: progress reports from a retained invocation do nothing.
      invocation$set_progress_reporter(NULL)

      # Claim the request before answering. external_tool.completed for a request that has
      # not been claimed (it can only arrive while the handler ran) means another client
      # answered or the call was cancelled: do not answer it.
      state <- get0(request_id, envir = pending, inherits = FALSE)
      if (!is.null(state)) rm(list = request_id, envir = pending)
      if (!identical(state, "running")) return(invisible(NULL))

      params <- list(sessionId = self$session_id, requestId = request_id)
      if (is.null(outcome$error)) {
        # A result that cannot be encoded would leave the call unanswered: answer an error.
        encoded <- tryCatch(
          {
            jsonlite::toJSON(outcome$result, auto_unbox = TRUE, null = "null")
            TRUE
          },
          error = function(e) conditionMessage(e)
        )
        if (isTRUE(encoded)) {
          params$result <- outcome$result
        } else {
          params$error <- paste0("failed to serialize tool result: ", encoded)
        }
      } else {
        params$error <- outcome$error
      }
      private$answer("session.tools.handlePendingToolCall", params)
    },

    handle_external_tool_completed = function(data) {
      request_id <- data[["requestId"]]
      if (!is_single_string(request_id)) return(invisible(NULL))
      if (exists(request_id, envir = private$pending_tools, inherits = FALSE)) {
        assign(request_id, "completed", envir = private$pending_tools)
      }
      invisible(NULL)
    },

    handle_permission_requested = function(data) {
      request_id <- data[["requestId"]]
      if (!is_single_string(request_id)) return(invisible(NULL))
      # Already resolved by a permissionRequest hook: no client action needed.
      if (isTRUE(data[["resolvedByHook"]])) return(invisible(NULL))
      handler <- private$permission_handler
      if (!is.function(handler)) return(invisible(NULL))

      context <- list(session_id = self$session_id, request_id = request_id)
      optional <- c(
        prompt_request = "promptRequest", agent_mode = "agentMode",
        permission_mode = "permissionMode", owner_session_id = "ownerSessionId",
        assisted_approval_assessment = "assistedApprovalAssessment",
        program_tool_call_id = "programToolCallId"
      )
      for (name in names(optional)) {
        value <- data[[optional[[name]]]]
        if (!is.null(value)) context[[name]] <- value
      }

      decision <- tryCatch(
        {
          result <- handler(data[["permissionRequest"]], context)
          if (inherits(result, "PermissionRequestResult")) result <- result$to_list()
          permission_decision_to_v4(result)
        },
        error = function(e) list(kind = "user-not-available")
      )
      # "no-result" leaves the request for another client.
      if (is.null(decision)) return(invisible(NULL))
      private$answer("session.permissions.handlePendingPermissionRequest", list(
        sessionId = self$session_id, requestId = request_id, result = decision
      ))
    },

    handle_elicitation_requested = function(data) {
      handler <- private$elicitation_handler
      request_id <- data[["requestId"]]
      if (!is.function(handler) || !is_single_string(request_id)) return(invisible(NULL))
      context <- list(
        session_id = self$session_id,
        request_id = request_id,
        message = data[["message"]],
        requested_schema = data[["requestedSchema"]],
        mode = data[["mode"]],
        elicitation_source = data[["elicitationSource"]],
        url = data[["url"]],
        meta = data[["_meta"]]
      )
      result <- tryCatch(
        elicitation_result_to_wire(handler(context)),
        error = function(e) NULL
      )
      # A failed handler cancels so the request does not hang.
      if (!is.list(result) || !is_single_string(result[["action"]])) {
        result <- list(action = "cancel")
      }
      private$answer("session.ui.handlePendingElicitation", list(
        sessionId = self$session_id, requestId = request_id, result = result
      ))
    },

    handle_command_execute = function(data) {
      request_id <- data[["requestId"]]
      if (!is_single_string(request_id)) return(invisible(NULL))
      command_name <- data[["commandName"]] %||% ""
      params <- list(sessionId = self$session_id, requestId = request_id)
      handler <- if (is_single_string(command_name)) private$command_handlers[[command_name]]
      if (!is.function(handler)) {
        params$error <- paste0("Unknown command: ", command_name)
      } else {
        context <- list(
          session_id = self$session_id,
          command = data[["command"]] %||% "",
          command_name = command_name,
          args = data[["args"]] %||% ""
        )
        failure <- tryCatch(
          {
            handler(context)
            NULL
          },
          error = function(e) condition_message_or_default(e)
        )
        if (!is.null(failure)) params$error <- failure
      }
      private$answer("session.commands.handlePendingCommand", params)
    },

    handle_mcp_oauth_required = function(data) {
      request_id <- data[["requestId"]]
      if (!is_single_string(request_id)) return(invisible(NULL))
      handler <- private$mcp_auth_handler
      if (!is.function(handler)) {
        warning(paste0(
          "Received MCP OAuth request without a registered MCP auth handler. SessionId=",
          self$session_id, ", RequestId=", request_id
        ), call. = FALSE)
        return(invisible(NULL))
      }
      response <- tryCatch(
        mcp_auth_result_to_wire(
          handler(data, list(session_id = self$session_id)),
          isTRUE(data[["runtimeRefreshSupported"]])
        ),
        error = function(e) list(kind = "cancelled")
      )
      private$answer("session.mcp.oauth.handlePendingRequest", list(
        sessionId = self$session_id, requestId = request_id, result = response
      ))
    }
  )
)

#' TRUE for a single non-NA string.
#' @keywords internal
is_single_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x)
}

#' The message of a condition, or its class when the message is empty (an empty error would
#' read as no error).
#' @keywords internal
condition_message_or_default <- function(e) {
  message <- conditionMessage(e)
  if (!is_single_string(message) || !nzchar(message)) message <- class(e)[[1]] %||% "Error"
  message
}

#' Convert a tool handler's return value to the \code{result} of
#' \code{session.tools.handlePendingToolCall}.
#'
#' A ToolResultObject or a list with \code{textResultForLlm} is sent as a tool result object, a
#' string as a success result, NULL as a failure ("Tool returned no result."), and anything
#' else is JSON-encoded as a success result.
#' @keywords internal
tool_result_to_wire <- function(res) {
  result <- if (is.null(res)) {
    list(
      textResultForLlm = "Tool returned no result.",
      resultType = "failure",
      error = "tool returned no result"
    )
  } else if (inherits(res, "ToolResultObject")) {
    res$to_list()
  } else if (is.list(res) && !is.null(res[["textResultForLlm"]])) {
    res
  } else if (is.character(res) && length(res) == 1L) {
    list(textResultForLlm = res, resultType = "success")
  } else {
    list(
      textResultForLlm = as.character(jsonlite::toJSON(res, auto_unbox = TRUE)),
      resultType = "success"
    )
  }
  # Empty telemetry would encode as a JSON array; the runtime expects an object.
  if (length(result[["toolTelemetry"]]) == 0) result[["toolTelemetry"]] <- NULL
  result
}

#' Convert an \code{on_mcp_auth_request} result to the \code{session.mcp.oauth.handlePendingRequest}
#' result: a non-empty \code{accessToken} (or a single string) becomes \code{kind = "token"},
#' \code{kind = "runtimeRefresh"} is kept when the request supports it, anything else cancels.
#' @keywords internal
mcp_auth_result_to_wire <- function(result, runtime_refresh_supported = FALSE) {
  if (is_single_string(result) && nzchar(result)) return(list(kind = "token", accessToken = result))
  result <- config_to_wire(result)
  if (!is.list(result)) return(list(kind = "cancelled"))
  kind <- result[["kind"]]
  if (identical(kind, "cancelled")) return(list(kind = "cancelled"))
  token <- result[["accessToken"]] %||% result[["access_token"]]
  if (is_single_string(token) && nzchar(token)) {
    wire <- list(kind = "token", accessToken = token)
    token_type <- result[["tokenType"]] %||% result[["token_type"]]
    if (!is.null(token_type)) wire$tokenType <- token_type
    expires_in <- result[["expiresIn"]] %||% result[["expires_in"]]
    if (!is.null(expires_in)) wire$expiresIn <- expires_in
    refresh_token <- result[["refreshToken"]] %||% result[["refresh_token"]]
    if (!is.null(refresh_token)) wire$refreshToken <- refresh_token
    return(wire)
  }
  if (identical(kind, "runtimeRefresh") && isTRUE(runtime_refresh_supported)) {
    return(list(kind = "runtimeRefresh"))
  }
  list(kind = "cancelled")
}

#' Convert a host policy pre-check handler result to a HostPolicyPreCheckResult.
#'
#' Accepts \code{"approve"} / \code{"defer"} or a list with \code{decision} and an optional
#' \code{policy_revision} (or \code{policyRevision}); the revision defaults to the request's.
#' @keywords internal
host_policy_result_to_wire <- function(result, policy_revision) {
  if (is_single_string(result)) result <- list(decision = result)
  result <- config_to_wire(result)
  decision <- if (is.list(result)) result[["decision"]]
  if (!is_single_string(decision) || !(decision %in% c("approve", "defer"))) {
    stop("Host policy pre-check handler must return decision \"approve\" or \"defer\"")
  }
  revision <- result[["policyRevision"]] %||% result[["policy_revision"]] %||% policy_revision
  list(decision = decision, policyRevision = revision)
}
