# A scripted stand-in for the Copilot CLI process: it speaks Content-Length framed JSON-RPC
# through the processx methods JsonRpcClient uses, records every message the SDK sends, and
# answers requests with `responders` (method -> function(params, fake)). A responder may return
# fake_error(code, message) to answer with a JSON-RPC error, or push messages first to model
# what the runtime sends before its response. Unknown methods are answered with `{}`.
FakeCli <- R6::R6Class(
  "FakeCli",
  public = list(
    received = NULL,
    responders = NULL,
    alive = TRUE,
    # Free slot for tests (for example the session a responder should target).
    session_id = NULL,

    initialize = function(responders = list()) {
      self$received <- list()
      self$responders <- responders
      private$inbox <- raw(0)
      private$outbox <- raw(0)
    },

    # processx::process methods used by JsonRpcClient and CopilotClient$stop().
    write_input = function(bytes) {
      private$outbox <- c(private$outbox, bytes)
      repeat {
        frame <- take_frame(private$outbox)
        if (is.null(frame)) break
        private$outbox <- frame$rest
        msg <- jsonlite::fromJSON(frame$json, simplifyVector = FALSE)
        self$received[[length(self$received) + 1L]] <- c(msg, list(raw_json = frame$json))
        if (!is.null(msg$id) && !is.null(msg$method)) private$reply(msg)
      }
      invisible(self)
    },
    poll_io = function(timeout) {
      list(output = if (length(private$inbox) > 0) "ready" else "timeout")
    },
    read_output = function() {
      out <- rawToChar(private$inbox)
      private$inbox <- raw(0)
      out
    },
    is_alive = function() self$alive,
    signal = function(signal) {
      self$alive <- FALSE
      invisible(TRUE)
    },
    wait = function(timeout = -1) invisible(self),
    kill = function() {
      self$alive <- FALSE
      invisible(TRUE)
    },

    # Runtime -> SDK messages.
    push = function(msg) {
      json <- as.character(jsonlite::toJSON(msg, auto_unbox = TRUE, null = "null", digits = NA))
      bytes <- charToRaw(enc2utf8(json))
      header <- charToRaw(paste0("Content-Length: ", length(bytes), "\r\n\r\n"))
      private$inbox <- c(private$inbox, header, bytes)
      invisible(self)
    },
    push_event = function(session_id, type, data) {
      self$push(list(jsonrpc = "2.0", method = "session.event", params = list(
        sessionId = session_id,
        event = list(type = type, data = data, id = "evt-1", timestamp = "2026-11-25T00:00:00Z")
      )))
    },
    push_request = function(id, method, params) {
      self$push(list(jsonrpc = "2.0", id = id, method = method, params = params))
    },

    # Messages the SDK sent with this method (requests and notifications).
    sent = function(method) {
      Filter(function(m) identical(m$method, method), self$received)
    },
    # The SDK's response to a runtime request with this id.
    response_to = function(id) {
      for (m in self$received) {
        if (is.null(m$method) && identical(m$id, id)) return(m)
      }
      NULL
    }
  ),
  private = list(
    inbox = NULL,
    outbox = NULL,
    reply = function(msg) {
      responder <- self$responders[[msg$method]]
      result <- if (is.function(responder)) responder(msg$params, self) else default_result(msg)
      if (inherits(result, "fake_error")) {
        self$push(list(jsonrpc = "2.0", id = msg$id, error = unclass(result)))
      } else {
        if (is.null(result)) result <- structure(list(), names = character(0))
        self$push(list(jsonrpc = "2.0", id = msg$id, result = result))
      }
    }
  )
)

fake_error <- function(code, message) {
  structure(list(code = code, message = message), class = "fake_error")
}

default_result <- function(msg) {
  switch(msg$method,
    "session.create" = list(sessionId = msg$params$sessionId),
    "session.resume" = list(sessionId = msg$params$sessionId),
    "ping" = list(message = "pong", timestamp = 1, protocolVersion = 4L),
    "session.permissions.getCapabilities" = list(assistedApproval = TRUE, bypassPermissions = TRUE),
    structure(list(), names = character(0))
  )
}

take_frame <- function(buf) {
  if (length(buf) == 0) return(NULL)
  text <- rawToChar(buf)
  header_end <- regexpr("\r\n\r\n", text, fixed = TRUE)
  if (header_end == -1L) return(NULL)
  length_str <- sub(".*Content-Length:\\s*(\\d+).*", "\\1", substr(text, 1, header_end - 1L))
  content_length <- as.integer(length_str)
  start <- header_end + 4L
  if (length(buf) < start + content_length - 1L) return(NULL)
  body <- buf[start:(start + content_length - 1L)]
  rest <- if (length(buf) > start + content_length - 1L) buf[(start + content_length):length(buf)] else raw(0)
  list(json = rawToChar(body), rest = rest)
}

# A connected CopilotClient whose CLI process is a FakeCli.
new_fake_client <- function(responders = list()) {
  client <- CopilotClient$new(cli_path = "fake-copilot", auto_start = FALSE)
  fake <- FakeCli$new(responders)
  priv <- client$.__enclos_env__$private
  priv$process <- fake
  priv$connect_to_server()
  priv$state <- "connected"
  list(client = client, fake = fake)
}

# Process every message the fake has queued for the SDK.
drain <- function(client) {
  while (client$poll(timeout_ms = 0L)) NULL
  invisible(NULL)
}

# Member `group.member` of the first session.create payload.
create_flag <- function(fake, group, member) {
  fake$sent("session.create")[[1]]$params[[group]][[member]]
}

encrypt_tool <- function(handler) {
  Tool$new(
    name = "encrypt_string",
    description = "Encrypts a string",
    handler = handler,
    parameters = list(
      type = "object",
      properties = list(input = list(type = "string", description = "String to encrypt")),
      required = list("input")
    )
  )
}

tool_request <- function(request_id = "req-1", tool_name = "encrypt_string", ...) {
  c(list(
    requestId = request_id,
    sessionId = "ignored",
    toolCallId = "toolcall_0",
    toolName = tool_name,
    arguments = list(input = "Hello")
  ), list(...))
}
