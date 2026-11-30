# SDK protocol 4 dispatch: custom tools, permission prompts, elicitations, slash commands and
# MCP OAuth arrive as broadcast session events that the SDK answers with session RPCs. The
# protocol 4 CLI never sends the legacy server-to-client requests for tools or permissions.

permission_event <- function(request_id = "perm-1", ...) {
  c(list(
    requestId = request_id,
    permissionRequest = list(kind = "custom-tool", toolCallId = "toolcall_0",
                             toolName = "encrypt_string"),
    promptRequest = list(kind = "custom-tool", toolName = "encrypt_string"),
    permissionMode = "manual"
  ), list(...))
}

answered_kind <- function(fake, request_id) {
  for (m in fake$sent("session.permissions.handlePendingPermissionRequest")) {
    if (identical(m$params$requestId, request_id)) return(m$params$result$kind)
  }
  NULL
}

test_that("create payload declares handled tools and the permission handler", {
  env <- new_fake_client()
  tool <- encrypt_tool(function(invocation) "HELLO")
  session <- env$client$create_session(
    tools = list(tool),
    on_permission_request = function(request, context) list(kind = "approve-once")
  )

  create <- env$fake$sent("session.create")[[1]]$params
  expect_identical(create$sessionId, session$session_id)
  definition <- create$tools$definitions[[1]]
  expect_identical(definition$name, "encrypt_string")
  expect_identical(definition$description, "Encrypts a string")
  expect_identical(definition$parameters$required[[1]], "input")
  expect_true(definition$hasHandler)
  expect_true(create$permissions$request)
  expect_null(create$requestPermission)

  plain <- env$client$create_session()
  expect_null(env$fake$sent("session.create")[[2]]$params$permissions$request)
  expect_false(identical(plain$session_id, session$session_id))
})

test_that("no legacy request handlers are registered", {
  env <- new_fake_client()
  env$fake$push_request(41L, paste0("tool", ".call"), list(sessionId = "s"))
  env$fake$push_request(42L, paste0("permission", ".request"), list(sessionId = "s"))
  drain(env$client)
  expect_identical(env$fake$response_to(41L)$error$code, -32601L)
  expect_identical(env$fake$response_to(42L)$error$code, -32601L)
})

test_that("protocol 4 server requests are answered like the Node SDK without handlers", {
  env <- new_fake_client()
  session <- env$client$create_session()
  env$fake$push_request(43L, "exitPlanMode.request",
                        list(sessionId = session$session_id, summary = "plan"))
  env$fake$push_request(44L, "autoModeSwitch.request", list(sessionId = session$session_id))
  env$fake$push_request(45L, "systemMessage.transform", list(
    sessionId = session$session_id, sections = list(tone = list(content = "Be brief."))
  ))
  drain(env$client)
  expect_true(env$fake$response_to(43L)$result$approved)
  expect_identical(env$fake$response_to(44L)$result$response, "no")
  expect_identical(env$fake$response_to(45L)$result$sections$tone$content, "Be brief.")
})

test_that("external_tool.requested runs the handler and answers handlePendingToolCall", {
  env <- new_fake_client()
  seen <- NULL
  session <- env$client$create_session(tools = list(encrypt_tool(function(invocation) {
    seen <<- invocation
    toupper(invocation$arguments$input)
  })))

  env$fake$push_event(session$session_id, "external_tool.requested", tool_request())
  drain(env$client)

  expect_identical(seen$session_id, session$session_id)
  expect_identical(seen$tool_call_id, "toolcall_0")
  expect_identical(seen$tool_name, "encrypt_string")
  expect_identical(seen$request_id, "req-1")
  answers <- env$fake$sent("session.tools.handlePendingToolCall")
  expect_length(answers, 1)
  params <- answers[[1]]$params
  expect_identical(params$sessionId, session$session_id)
  expect_identical(params$requestId, "req-1")
  expect_identical(params$result$textResultForLlm, "HELLO")
  expect_identical(params$result$resultType, "success")
  expect_null(params$error)
})

test_that("a throwing tool handler answers with an error", {
  env <- new_fake_client()
  session <- env$client$create_session(
    tools = list(encrypt_tool(function(invocation) stop("encryption failed")))
  )
  env$fake$push_event(session$session_id, "external_tool.requested", tool_request())
  drain(env$client)

  params <- env$fake$sent("session.tools.handlePendingToolCall")[[1]]$params
  expect_identical(params$error, "encryption failed")
  expect_null(params$result)
})

test_that("tool events this session does not own get no answer", {
  env <- new_fake_client()
  calls <- 0
  session <- env$client$create_session(
    tools = list(encrypt_tool(function(invocation) {
      calls <<- calls + 1
      "HELLO"
    }))
  )
  env$fake$push_event(session$session_id, "external_tool.requested",
                      tool_request("req-1", tool_name = "other_tool"))
  env$fake$push_event(session$session_id, "external_tool.requested",
                      tool_request("req-2", hasHandler = FALSE))
  env$fake$push_event("another-session", "external_tool.requested", tool_request("req-3"))
  drain(env$client)

  expect_identical(calls, 0)
  expect_length(env$fake$sent("session.tools.handlePendingToolCall"), 0)
})

test_that("external_tool.completed and success false do not break the answer", {
  # The runtime publishes external_tool.completed before the answer's RPC response and may
  # answer {success: false} when another client answered first.
  env <- new_fake_client(list(
    "session.tools.handlePendingToolCall" = function(params, fake) {
      fake$push_event(params$sessionId, "external_tool.completed",
                      list(requestId = params$requestId))
      list(success = FALSE)
    }
  ))
  session <- env$client$create_session(tools = list(encrypt_tool(function(inv) "HELLO")))
  env$fake$push_event(session$session_id, "external_tool.requested", tool_request())
  expect_no_warning(expect_no_error(drain(env$client)))

  expect_length(env$fake$sent("session.tools.handlePendingToolCall"), 1)
  expect_identical(env$client$get_status(), structure(list(), names = character(0)))
})

test_that("a tool call completed elsewhere while its handler runs is not answered", {
  env <- new_fake_client(list(
    "status.get" = function(params, fake) {
      fake$push_event(fake$session_id, "external_tool.completed", list(requestId = "req-1"))
      list(version = "test")
    }
  ))
  session <- env$client$create_session(tools = list(encrypt_tool(function(invocation) {
    # A blocking SDK call inside the handler runs the message loop re-entrantly.
    env$client$get_status()
    "HELLO"
  })))
  env$fake$session_id <- session$session_id
  env$fake$push_event(session$session_id, "external_tool.requested", tool_request())
  drain(env$client)

  expect_length(env$fake$sent("status.get"), 1)
  expect_length(env$fake$sent("session.tools.handlePendingToolCall"), 0)
})

test_that("a response read by a nested request is delivered to the outer request", {
  env <- new_fake_client(list(
    "status.get" = function(params, fake) {
      # A server request that arrives before the response runs a handler that makes its own
      # (nested) request; the outer response must still reach the outer request.
      fake$push_request(77L, "userInput.request", list(sessionId = fake$session_id, question = "Q?"))
      list(version = "outer")
    }
  ))
  session <- env$client$create_session(on_user_input_request = function(request, context) {
    env$client$get_auth_status()
    list(answer = "A", wasFreeform = TRUE)
  })
  env$fake$session_id <- session$session_id

  expect_identical(env$client$get_status()$version, "outer")
  expect_identical(env$fake$response_to(77L)$result$answer, "A")
})

test_that("duplicate external_tool.requested events run the handler once", {
  env <- new_fake_client()
  calls <- 0
  session <- NULL
  session <- env$client$create_session(tools = list(encrypt_tool(function(invocation) {
    calls <<- calls + 1
    if (calls == 1) {
      env$fake$push_event(session$session_id, "external_tool.requested", tool_request())
      env$client$get_status()
    }
    "HELLO"
  })))
  env$fake$push_event(session$session_id, "external_tool.requested", tool_request())
  drain(env$client)

  expect_identical(calls, 1)
  expect_length(env$fake$sent("session.tools.handlePendingToolCall"), 1)
})

test_that("permission.requested answers handlePendingPermissionRequest with protocol 4 kinds", {
  results <- list(
    "p-approved" = list(kind = "approved"),
    "p-legacy-deny" = list(kind = "denied-interactively-by-user"),
    "p-rules" = PermissionRequestResult$new(kind = "denied-by-rules"),
    "p-no-rule" = "denied-no-approval-rule-and-could-not-request-from-user",
    "p-session" = list(kind = "approve-for-session"),
    "p-reject" = list(kind = "reject", feedback = "not now"),
    "p-true" = TRUE,
    "p-false" = FALSE,
    "p-throw" = NULL
  )
  contexts <- list()
  env <- new_fake_client()
  session <- env$client$create_session(on_permission_request = function(request, context) {
    contexts[[context$request_id]] <<- list(request = request, context = context)
    if (identical(context$request_id, "p-throw")) stop("handler failed")
    results[[context$request_id]]
  })
  for (id in names(results)) env$fake$push_event(session$session_id, "permission.requested",
                                                 permission_event(id))
  drain(env$client)

  expect_identical(answered_kind(env$fake, "p-approved"), "approve-once")
  expect_identical(answered_kind(env$fake, "p-legacy-deny"), "reject")
  expect_identical(answered_kind(env$fake, "p-rules"), "reject")
  expect_identical(answered_kind(env$fake, "p-no-rule"), "reject")
  expect_identical(answered_kind(env$fake, "p-session"), "approve-for-session")
  expect_identical(answered_kind(env$fake, "p-reject"), "reject")
  expect_identical(answered_kind(env$fake, "p-true"), "approve-once")
  expect_identical(answered_kind(env$fake, "p-false"), "reject")
  expect_identical(answered_kind(env$fake, "p-throw"), "user-not-available")

  answer <- env$fake$sent("session.permissions.handlePendingPermissionRequest")[[1]]$params
  expect_identical(answer$sessionId, session$session_id)
  feedback <- Filter(function(m) identical(m$params$requestId, "p-reject"),
                     env$fake$sent("session.permissions.handlePendingPermissionRequest"))
  expect_identical(feedback[[1]]$params$result$feedback, "not now")

  seen <- contexts[["p-approved"]]
  expect_identical(seen$request$kind, "custom-tool")
  expect_identical(seen$context$session_id, session$session_id)
  expect_identical(seen$context$prompt_request$toolName, "encrypt_string")
  expect_identical(seen$context$permission_mode, "manual")
})

test_that("permission events resolved by a hook, no-result, or without a handler get no answer", {
  env <- new_fake_client()
  session <- env$client$create_session(on_permission_request = function(request, context) {
    list(kind = "no-result")
  })
  bare <- env$client$create_session()
  env$fake$push_event(session$session_id, "permission.requested",
                      permission_event("p-hook", resolvedByHook = TRUE))
  env$fake$push_event(session$session_id, "permission.requested", permission_event("p-none"))
  env$fake$push_event(bare$session_id, "permission.requested", permission_event("p-bare"))
  drain(env$client)

  expect_length(env$fake$sent("session.permissions.handlePendingPermissionRequest"), 0)
})

test_that("elicitation.requested answers handlePendingElicitation", {
  env <- new_fake_client()
  seen <- NULL
  session <- env$client$create_session(on_elicitation_request = function(context) {
    seen <<- context
    if (identical(context$request_id, "e-fail")) stop("no")
    ElicitationResult$new(action = "accept", content = list(choice = "A"))
  })
  data <- list(requestId = "e-ok", message = "Pick one", mode = "form",
               requestedSchema = list(type = "object"))
  env$fake$push_event(session$session_id, "elicitation.requested", data)
  data$requestId <- "e-fail"
  env$fake$push_event(session$session_id, "elicitation.requested", data)
  drain(env$client)

  answers <- env$fake$sent("session.ui.handlePendingElicitation")
  expect_length(answers, 2)
  expect_identical(answers[[1]]$params$sessionId, session$session_id)
  expect_identical(answers[[1]]$params$requestId, "e-ok")
  expect_identical(answers[[1]]$params$result$action, "accept")
  expect_identical(answers[[1]]$params$result$content$choice, "A")
  expect_identical(answers[[2]]$params$result, list(action = "cancel"))
  expect_identical(seen$message, "Pick one")
  expect_identical(create_flag(env$fake, "interaction", "requestElicitation"), TRUE)
})

test_that("command.execute answers handlePendingCommand", {
  env <- new_fake_client()
  ran <- NULL
  session <- env$client$create_session(commands = list(
    CommandDefinition$new(name = "deploy", description = "Deploy", handler = function(context) {
      ran <<- context
    }),
    list(name = "broken", handler = function(context) stop("deploy failed"))
  ))
  env$fake$push_event(session$session_id, "command.execute",
                      list(requestId = "c-1", command = "/deploy prod", commandName = "deploy",
                           args = "prod"))
  env$fake$push_event(session$session_id, "command.execute",
                      list(requestId = "c-2", command = "/broken", commandName = "broken", args = ""))
  env$fake$push_event(session$session_id, "command.execute",
                      list(requestId = "c-3", command = "/nope", commandName = "nope", args = ""))
  drain(env$client)

  answers <- env$fake$sent("session.commands.handlePendingCommand")
  expect_length(answers, 3)
  expect_identical(answers[[1]]$params, list(sessionId = session$session_id, requestId = "c-1"))
  expect_identical(answers[[2]]$params$error, "deploy failed")
  expect_identical(answers[[3]]$params$error, "Unknown command: nope")
  expect_identical(ran$args, "prod")
  expect_identical(ran$command_name, "deploy")
  expect_identical(create_flag(env$fake, "interaction", "commands")[[1]]$name, "deploy")
})

test_that("mcp.oauth_required answers session.mcp.oauth.handlePendingRequest", {
  env <- new_fake_client()
  session <- env$client$create_session(on_mcp_auth_request = function(request, context) {
    if (identical(request$requestId, "m-1")) list(accessToken = "tok", expiresIn = 60) else NULL
  })
  interest <- env$fake$sent("session.eventLog.registerInterest")
  expect_identical(interest[[1]]$params$eventType, "mcp.oauth_required")

  env$fake$push_event(session$session_id, "mcp.oauth_required",
                      list(requestId = "m-1", serverName = "srv"))
  env$fake$push_event(session$session_id, "mcp.oauth_required",
                      list(requestId = "m-2", serverName = "srv"))
  drain(env$client)

  answers <- env$fake$sent("session.mcp.oauth.handlePendingRequest")
  expect_identical(answers[[1]]$params$result,
                   list(kind = "token", accessToken = "tok", expiresIn = 60L))
  expect_identical(answers[[2]]$params$result, list(kind = "cancelled"))
})
