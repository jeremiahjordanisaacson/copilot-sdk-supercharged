# v3.2 features: tool progress, MCP tool deferral, extension sources and paths, host policy
# pre-check, the runtime command catalog, the context board prompt, and event occurredAt.

test_that("tool handlers report progress best-effort with session.tools.reportProgress", {
  env <- new_fake_client(list(
    "session.tools.reportProgress" = function(params, fake) {
      fake_error(-32601L, "Unhandled method session.tools.reportProgress")
    }
  ))
  kept <- NULL
  session <- env$client$create_session(tools = list(encrypt_tool(function(invocation) {
    kept <<- invocation
    invocation$report_progress("encrypting")
    "HELLO"
  })))
  env$fake$push_event(session$session_id, "external_tool.requested", tool_request())
  drain(env$client)

  progress <- env$fake$sent("session.tools.reportProgress")
  expect_length(progress, 1)
  expect_identical(progress[[1]]$params,
                   list(sessionId = session$session_id, requestId = "req-1", message = "encrypting"))
  # The method-not-found answer did not fail the call.
  answer <- env$fake$sent("session.tools.handlePendingToolCall")[[1]]$params
  expect_identical(answer$result$textResultForLlm, "HELLO")

  # After the handler returned, a retained invocation reports nothing.
  kept$report_progress("late")
  drain(env$client)
  expect_length(env$fake$sent("session.tools.reportProgress"), 1)
})

test_that("MCP server configs send deferTools only when set", {
  env <- new_fake_client()
  env$client$create_session(mcp_servers = list(
    local = MCPLocalServerConfig$new(command = "node", args = c("server.js"),
                                     defer_tools = MCP_DEFER_TOOLS_NEVER),
    remote = MCPRemoteServerConfig$new(url = "https://example.com/mcp",
                                       defer_tools = MCP_DEFER_TOOLS_AUTO),
    plain = list(type = "stdio", command = "tool", tools = list("*"), defer_tools = "never"),
    unset = MCPLocalServerConfig$new(command = "other")
  ))
  servers <- create_flag(env$fake, "mcp", "servers")
  expect_identical(servers$local$deferTools, "never")
  expect_identical(servers$remote$deferTools, "auto")
  expect_identical(servers$plain$deferTools, "never")
  expect_null(servers$plain$defer_tools)
  expect_false("deferTools" %in% names(servers$unset))
})

test_that("extensionSources sends only set keys and extensionPaths is sent when supplied", {
  env <- new_fake_client()
  env$client$create_session(extension_sources = list(plugins = FALSE),
                            extension_paths = c("ext/extension.mjs"))
  create <- env$fake$sent("session.create")[[1]]
  expect_identical(create$params$extensionSources, list(plugins = FALSE))
  expect_identical(create$params$extensionPaths, list("ext/extension.mjs"))
  expect_null(create$params$extensions)

  env$client$resume_session("resume-1", extension_paths = character(0))
  resume <- env$fake$sent("session.resume")[[1]]
  expect_match(resume$raw_json, "\"extensionPaths\":[]", fixed = TRUE)
  expect_null(resume$params$extensionSources)

  env$client$create_session()
  expect_false(grepl("extension", env$fake$sent("session.create")[[2]]$raw_json))
})

test_that("host policy pre-check is configured only when the runtime supports it", {
  supported <- TRUE
  env <- new_fake_client(list(
    "session.permissions.getCapabilities" = function(params, fake) {
      list(assistedApproval = TRUE, bypassPermissions = TRUE, hostPolicyPreCheck = supported)
    }
  ))
  requests <- list()
  options <- list(policy_revision = 7, on_request = function(request) {
    requests[[length(requests) + 1L]] <<- request
    "approve"
  })
  session <- env$client$create_session(host_policy_pre_check = options)

  create <- env$fake$sent("session.create")[[1]]
  expect_false(grepl("hostPolicy", create$raw_json))
  expect_identical(env$fake$sent("session.permissions.getCapabilities")[[1]]$params,
                   list(sessionId = session$session_id))
  configure <- env$fake$sent("session.permissions.configure")
  expect_length(configure, 1)
  expect_identical(configure[[1]]$params, list(
    sessionId = session$session_id,
    hostPolicyPreCheck = list(enabled = TRUE, policyRevision = 7L)
  ))

  env$fake$push_request(90L, "hostPolicy.preCheck", list(
    sessionId = session$session_id, requestId = "hp-1", policyRevision = 7,
    permissionRequest = list(kind = "shell"), promptRequest = list(kind = "shell"),
    agentMode = "autopilot"
  ))
  drain(env$client)
  expect_identical(env$fake$response_to(90L)$result,
                   list(decision = "approve", policyRevision = 7L))
  expect_identical(requests[[1]]$request_id, "hp-1")
  expect_identical(requests[[1]]$permission_request$kind, "shell")
  expect_identical(requests[[1]]$agent_mode, "autopilot")

  supported <- FALSE
  env$client$create_session(host_policy_pre_check = options)
  expect_length(env$fake$sent("session.permissions.getCapabilities"), 2)
  expect_length(env$fake$sent("session.permissions.configure"), 1)
})

test_that("hostPolicy.preCheck without an owner answers -32600", {
  env <- new_fake_client()
  bare <- env$client$create_session()
  env$fake$push_request(91L, "hostPolicy.preCheck",
                        list(sessionId = bare$session_id, requestId = "x", policyRevision = 1))
  env$fake$push_request(92L, "hostPolicy.preCheck",
                        list(sessionId = "unknown", requestId = "y", policyRevision = 1))
  drain(env$client)
  for (id in c(91L, 92L)) {
    error <- env$fake$response_to(id)$error
    expect_identical(error$code, -32600L)
    expect_identical(error$message, "Host policy pre-check owner is unavailable")
  }
  expect_error(
    env$client$create_session(host_policy_pre_check = list(policy_revision = -1,
                                                            on_request = identity)),
    "host_policy_pre_check"
  )
})

test_that("permission capability and configure wrappers send the session id", {
  env <- new_fake_client()
  session <- env$client$create_session()
  expect_true(session$get_permission_capabilities()$assistedApproval)
  session$configure_permissions(list(approveAllReadPermissionRequests = TRUE, skipped = NULL))
  expect_identical(env$fake$sent("session.permissions.configure")[[1]]$params,
                   list(sessionId = session$session_id, approveAllReadPermissionRequests = TRUE))
})

test_that("commands.list and contextBoard.getConsolidationPrompt are server-scoped", {
  env <- new_fake_client(list(
    "commands.list" = function(params, fake) {
      list(commands = list(list(name = "help", description = "Help", kind = "runtime",
                                allowDuringAgentExecution = TRUE)))
    },
    "contextBoard.getConsolidationPrompt" = function(params, fake) list(prompt = "Consolidate")
  ))
  catalog <- env$client$list_commands(include_unavailable = TRUE)
  expect_identical(catalog$commands[[1]]$name, "help")
  env$client$list_commands()
  sent <- env$fake$sent("commands.list")
  expect_identical(sent[[1]]$params, list(includeUnavailable = TRUE))
  expect_match(sent[[2]]$raw_json, "\"params\":{}", fixed = TRUE)

  expect_identical(env$client$get_context_board_consolidation_prompt(), "Consolidate")
  expect_match(env$fake$sent("contextBoard.getConsolidationPrompt")[[1]]$raw_json,
               "\"params\":{}", fixed = TRUE)
})

test_that("session events expose occurredAt and agentId", {
  event <- session_event_from_list(list(
    type = "assistant.message", id = "e1", timestamp = "2026-11-25T10:00:01Z",
    occurredAt = "2026-11-25T10:00:00Z", agentId = "sub-1", data = list(content = "hi")
  ))
  expect_identical(event$occurred_at, "2026-11-25T10:00:00Z")
  expect_identical(event$agent_id, "sub-1")
  expect_identical(event$to_list()$occurredAt, "2026-11-25T10:00:00Z")
  expect_null(session_event_from_list(list(type = "session.idle"))$occurred_at)

  env <- new_fake_client()
  session <- env$client$create_session()
  seen <- NULL
  session$on(function(e) seen <<- e)
  env$fake$push(list(jsonrpc = "2.0", method = "session.event", params = list(
    sessionId = session$session_id,
    event = list(type = "tool.execution_progress", id = "e2", timestamp = "t2",
                 occurredAt = "t1", data = list(toolCallId = "toolcall_0",
                                                progressMessage = "encrypting"))
  )))
  drain(env$client)
  expect_identical(seen$occurred_at, "t1")
  expect_identical(seen$data$progressMessage, "encrypting")
})
