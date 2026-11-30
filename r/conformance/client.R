# Conformance client for the R SDK. Implements every scenario of test/conformance/README.md
# with the SDK's public API and prints one CONFORMANCE_RESULT line. Run it through the runner
# (see conformance/README.md); conformance/build.sh installs the SDK it loads.

script_dir <- local({
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(file_arg) == 1) dirname(normalizePath(sub("^--file=", "", file_arg))) else getwd()
})
local_lib <- file.path(script_dir, ".rlib")
if (dir.exists(local_lib)) .libPaths(c(local_lib, .libPaths()))
suppressPackageStartupMessages(library(copilot.sdk.supercharged))

`%||%` <- function(x, y) if (is.null(x)) y else x

MODEL <- "claude-sonnet-4.5"
TOOL_PROMPT <- "Use encrypt_string to encrypt this string: Hello"
ASK_USER_PROMPT <- paste(
  "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool.",
  "Wait for my response before continuing."
)
SCENARIOS <- c("tools", "permission-reject", "tool-progress", "ask-user")

scenario <- Sys.getenv("CONFORMANCE_SCENARIO")
tool_calls <- list()
permission_requests <- list()
progress_messages <- list()
user_input_requests <- list()
final_message <- ""
error_text <- NULL

append_to <- function(items, item) c(items, list(item))

run_scenario <- function() {
  work_dir <- Sys.getenv("CONFORMANCE_WORK_DIR")
  # Report our own timeout before the runner's limit kills us.
  limit <- suppressWarnings(as.numeric(Sys.getenv("CONFORMANCE_TIMEOUT_SECONDS", "180")))
  if (is.na(limit)) limit <- 180
  wait_seconds <- max(10, limit - 20)

  # Spawns the CLI at COPILOT_CLI_PATH over stdio with the inherited environment.
  client <- CopilotClient$new(cli_path = Sys.getenv("COPILOT_CLI_PATH"), cwd = work_dir)
  on.exit(
    tryCatch(client$stop(), error = function(e) {
      tryCatch(client$force_stop(), error = function(e2) NULL)
    }),
    add = TRUE
  )
  client$start()

  tools <- NULL
  if (!identical(scenario, "ask-user")) {
    tools <- list(define_tool(
      name = "encrypt_string",
      description = "Encrypts a string",
      parameters = list(
        type = "object",
        properties = list(input = list(type = "string", description = "String to encrypt")),
        required = list("input")
      ),
      handler = function(invocation) {
        arguments <- invocation$arguments
        if (is.character(arguments)) arguments <- jsonlite::fromJSON(arguments, simplifyVector = FALSE)
        tool_calls <<- append_to(tool_calls, list(name = invocation$tool_name, arguments = arguments))
        if (identical(scenario, "tool-progress")) {
          # Best-effort: never fails the call, also on runtimes without the method.
          invocation$report_progress("encrypting")
        }
        toupper(arguments$input)
      }
    ))
  }

  on_permission_request <- function(request, context) {
    permission_requests <<- append_to(permission_requests, list(kind = request$kind))
    if (identical(scenario, "permission-reject")) list(kind = "reject") else list(kind = "approve-once")
  }
  on_user_input_request <- NULL
  if (identical(scenario, "ask-user")) {
    on_user_input_request <- function(request, context) {
      user_input_requests <<- append_to(user_input_requests, list(question = request$question))
      list(answer = "Option A", wasFreeform = FALSE)
    }
  }

  session <- client$create_session(
    model = MODEL,
    working_directory = work_dir,
    tools = tools,
    on_permission_request = on_permission_request,
    on_user_input_request = on_user_input_request
  )

  done <- FALSE
  sent <- FALSE
  last_message <- ""
  session$on(function(event) {
    # Sub-agent events never end the main turn.
    if (!is.null(event$agent_id) && nzchar(event$agent_id)) return(invisible(NULL))
    data <- event$data
    if (identical(event$type, "assistant.message")) {
      last_message <<- data$content %||% ""
    } else if (identical(event$type, "tool.execution_progress")) {
      progress_messages <<- append_to(progress_messages, data$progressMessage)
    } else if (identical(event$type, "session.error")) {
      if (is.null(error_text)) error_text <<- paste0("session.error: ", data$message %||% "")
    } else if (identical(event$type, "session.idle") && sent) {
      done <<- TRUE
    }
  })

  sent <- TRUE
  session$send(if (identical(scenario, "ask-user")) ASK_USER_PROMPT else TOOL_PROMPT)
  started <- proc.time()[["elapsed"]]
  while (!done) {
    if (proc.time()[["elapsed"]] - started > wait_seconds) {
      if (is.null(error_text)) {
        error_text <<- sprintf("timed out after %.0fs waiting for session.idle", wait_seconds)
      }
      break
    }
    client$poll(timeout_ms = 200L)
  }
  final_message <<- last_message
  session$destroy()
}

if (!(scenario %in% SCENARIOS)) {
  error_text <- sprintf("unknown scenario '%s'; expected one of %s", scenario,
                        paste(SCENARIOS, collapse = ", "))
} else {
  tryCatch(run_scenario(), error = function(e) {
    message("conformance client error: ", conditionMessage(e))
    if (is.null(error_text)) error_text <<- conditionMessage(e)
  })
}

result <- list(
  scenario = scenario,
  toolCalls = tool_calls,
  permissionRequests = permission_requests,
  progressMessages = progress_messages,
  userInputRequests = user_input_requests,
  finalMessage = final_message,
  error = error_text
)
cat("CONFORMANCE_RESULT ",
    as.character(jsonlite::toJSON(result, auto_unbox = TRUE, null = "null")), "\n", sep = "")
