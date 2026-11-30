## Session management for the GitHub Copilot SDK for Nim.
##
## A CopilotSession represents one conversation with the Copilot model.
## It supports sending messages, streaming events, subscribing to
## event callbacks, and managing the session lifecycle.
##
## SDK protocol 4 runtimes deliver custom tool calls, permission prompts,
## elicitations, slash commands and MCP OAuth requests as broadcast session
## events (`external_tool.requested`, `permission.requested`,
## `elicitation.requested`, `command.execute`, `mcp.oauth_required`). The session
## answers them with the registered handlers through session RPCs
## (`session.tools.handlePendingToolCall`,
## `session.permissions.handlePendingPermissionRequest`,
## `session.ui.handlePendingElicitation`, `session.commands.handlePendingCommand`,
## `session.mcp.oauth.handlePendingRequest`).

import std/[json, options, tables, asyncdispatch, strutils, sets]
import ./types
import ./jsonrpc

type
  EventCallback* = proc(event: SessionEvent) {.closure.}

  CopilotSession* = ref object
    sessionId*: string
    config*: SessionConfig
    sendRpc: proc(`method`: string; params: JsonNode): Future[JsonNode] {.closure.}
    sendNotification: proc(`method`: string; params: JsonNode) {.closure.}
    listeners: Table[string, seq[EventCallback]]
    messages: seq[Message]
    turnCounter: int
    exitPlanModeHandler*: ExitPlanModeHandler
    closeCallbacks: seq[proc() {.closure.}]
    clientPermissionHandler: proc(): PermissionHandler {.closure.}
    clientTools: proc(): seq[Tool] {.closure.}
    disconnected: bool
    pendingToolCalls: HashSet[string]
    waiters: seq[tuple[id: int, callback: EventCallback]]
    nextWaiterId: int

# ---------------------------------------------------------------------------
# Constructor
# ---------------------------------------------------------------------------

proc newCopilotSession*(sessionId: string; config: SessionConfig;
    sendRpc: proc(`method`: string; params: JsonNode): Future[JsonNode];
    sendNotification: proc(`method`: string; params: JsonNode);
    clientPermissionHandler: proc(): PermissionHandler {.closure.} = nil;
    clientTools: proc(): seq[Tool] {.closure.} = nil): CopilotSession =
  ## Creates a session. The client passes `clientPermissionHandler` and
  ## `clientTools` so the session can also use the client-wide permission
  ## handler and tools.
  CopilotSession(
    sessionId: sessionId,
    config: config,
    sendRpc: sendRpc,
    sendNotification: sendNotification,
    listeners: initTable[string, seq[EventCallback]](),
    messages: @[],
    turnCounter: 0,
    clientPermissionHandler: clientPermissionHandler,
    clientTools: clientTools,
    pendingToolCalls: initHashSet[string](),
  )

# ---------------------------------------------------------------------------
# Event subscription
# ---------------------------------------------------------------------------

proc on*(session: CopilotSession; eventName: string; cb: EventCallback) =
  ## Subscribe to a session event by its type, for example "assistant.message"
  ## or "tool.execution_progress". Use "*" for all events.
  if not session.listeners.hasKey(eventName):
    session.listeners[eventName] = @[]
  session.listeners[eventName].add(cb)

proc addWaiter(session: CopilotSession; callback: EventCallback): int =
  inc session.nextWaiterId
  result = session.nextWaiterId
  session.waiters.add((id: result, callback: callback))

proc removeWaiter(session: CopilotSession; id: int) =
  for i in countdown(session.waiters.high, 0):
    if session.waiters[i].id == id:
      session.waiters.delete(i)

proc emit*(session: CopilotSession; event: SessionEvent) =
  ## Dispatch an event to registered listeners: those for its type, those for
  ## its `kind` name when that differs, and "*".
  let name = if event.eventType.len > 0: event.eventType else: $event.kind
  var callbacks: seq[EventCallback] = @[]
  if session.listeners.hasKey(name):
    callbacks.add(session.listeners[name])
  let kindName = $event.kind
  if event.kind != sekUnknown and kindName != name and session.listeners.hasKey(kindName):
    callbacks.add(session.listeners[kindName])
  if session.listeners.hasKey("*"):
    callbacks.add(session.listeners["*"])
  for waiter in session.waiters:
    callbacks.add(waiter.callback)
  for cb in callbacks:
    cb(event)

# ---------------------------------------------------------------------------
# Internal event helpers
# ---------------------------------------------------------------------------

proc parseEventKind(raw: string): SessionEventKind =
  case raw
  of "assistant.message": sekAssistantMessage
  of "assistant.message_delta": sekAssistantMessageDelta
  of "assistant.reasoning": sekAssistantReasoning
  of "assistant.reasoning_delta": sekAssistantReasoningDelta
  of "session.idle": sekSessionIdle
  of "external_tool.requested": sekToolCall
  of "tool.execution_complete": sekToolResult
  of "permission.requested": sekPermissionRequest
  of "user_input.requested": sekUserInputRequest
  of "hooks.invoke": sekHooksInvoke
  of "elicitation.requested": sekElicitationRequest
  of "session.compaction_start": sekSessionCompactionStart
  of "session.compaction_complete": sekSessionCompactionComplete
  of "tool.shell_output": sekToolShellOutput
  else: sekUnknown

proc isDisconnected*(session: CopilotSession): bool =
  ## Whether the session was disconnected, destroyed or detached, or its client stopped.
  session.disconnected

proc markDisconnected*(session: CopilotSession) =
  ## Stops answering the runtime's requests for this session. Called by the client
  ## when it stops; `disconnect`, `destroy` and `detach` call it too.
  session.disconnected = true
  session.pendingToolCalls.clear()

proc errorText(e: ref Exception): string =
  ## A failure message that is never empty (an empty error reads as a success).
  if e.msg.len > 0: e.msg else: $e.name

proc findTool(session: CopilotSession; name: string): Option[Tool] =
  for tool in session.config.tools:
    if tool.name == name and tool.hasHandler:
      return some(tool)
  if not session.clientTools.isNil:
    for tool in session.clientTools():
      if tool.name == name and tool.hasHandler:
        return some(tool)
  none(Tool)

proc deliver(session: CopilotSession; `method`: string; params: JsonNode;
             fallback: JsonNode = nil) {.async.} =
  ## Sends an answer RPC. A `{"success": false}` result (already answered, or
  ## another client answered first) is not an error. When delivery fails, the
  ## `fallback` answer is tried once.
  var failed = false
  try:
    discard await session.sendRpc(`method`, params)
  except CatchableError:
    failed = true
  if failed and not fallback.isNil and not session.disconnected:
    try:
      discard await session.sendRpc(`method`, fallback)
    except CatchableError:
      discard

proc sendToolProgress(session: CopilotSession; requestId, message: string) {.async.} =
  ## Best effort: failures (including method-not-found on older runtimes) are ignored.
  try:
    discard await session.sendRpc("session.tools.reportProgress", %*{
      "sessionId": session.sessionId,
      "requestId": requestId,
      "message": message,
    })
  except CatchableError:
    discard

proc onExternalToolRequested(session: CopilotSession; data: JsonNode) =
  ## Runs the tool's handler and answers with `session.tools.handlePendingToolCall`.
  ## Calls for tools this session has no handler for (another client may own
  ## them), declaration-only calls (`hasHandler: false`) and duplicate request
  ## IDs are ignored.
  let hasHandler = data{"hasHandler"}
  if not hasHandler.isNil and hasHandler.kind == JBool and not hasHandler.getBool():
    return
  let requestId = data{"requestId"}.getStr()
  let toolName = data{"toolName"}.getStr()
  if requestId.len == 0 or toolName.len == 0:
    return
  let tool = session.findTool(toolName)
  if tool.isNone or requestId in session.pendingToolCalls:
    return
  session.pendingToolCalls.incl(requestId)

  let arguments = if data.hasKey("arguments"): data["arguments"] else: newJNull()
  let toolCallId = data{"toolCallId"}.getStr()
  let active = new(bool)
  active[] = true
  let reporter = proc(message: string) =
    if active[] and not session.disconnected:
      asyncCheck session.sendToolProgress(requestId, message)
  let invocation = ToolInvocation(
    callId: toolCallId,
    toolName: toolName,
    parameters: arguments,
    sessionId: session.sessionId,
    toolCallId: toolCallId,
    requestId: requestId,
    arguments: arguments,
    progressReporter: reporter,
  )
  var resultText = ""
  var failure = ""
  try:
    let handler = tool.get()
    resultText =
      if not handler.invocationHandler.isNil: handler.invocationHandler(arguments, invocation)
      else: handler.handler(arguments)
  except CatchableError as e:
    failure = errorText(e)
  active[] = false

  # Claim the call before answering: an `external_tool.completed` for our own
  # answer must not count as a cancellation.
  if session.disconnected or requestId notin session.pendingToolCalls:
    return
  session.pendingToolCalls.excl(requestId)
  let answer = %*{"sessionId": session.sessionId, "requestId": requestId}
  if failure.len > 0:
    answer["error"] = %failure
  else:
    answer["result"] = %resultText
  let fallback = %*{
    "sessionId": session.sessionId,
    "requestId": requestId,
    "error": "Tool result could not be delivered",
  }
  asyncCheck session.deliver("session.tools.handlePendingToolCall", answer,
                             if failure.len > 0: nil else: fallback)

proc permissionDecision(req: PermissionRequest;
                        sessionHandler: PermissionRequestHandler;
                        clientHandler: PermissionHandler;
                        decisionContext: var JsonNode): JsonNode =
  ## The protocol 4 decision for the wire, or nil for `no-result`. Raises when
  ## the handler fails.
  if not sessionHandler.isNil:
    let answer = sessionHandler(req)
    if answer.kind != prkNoResult:
      result = %*{"kind": $answer.kind}
      if answer.kind == prkReject and answer.feedback.len > 0:
        result["feedback"] = %answer.feedback
      decisionContext = answer.decisionContext
  else:
    # The legacy decisions map onto protocol 4 decisions.
    let answer = clientHandler(req)
    result = %*{"kind": (if answer == pdAllow: "approve-once" else: "reject")}

proc onPermissionRequested(session: CopilotSession; data: JsonNode) =
  ## Asks the permission handler and answers with
  ## `session.permissions.handlePendingPermissionRequest`. Requests a
  ## `permissionRequest` hook already resolved, and all requests while no handler
  ## is registered, are ignored.
  if data{"resolvedByHook"}.getBool(false):
    return
  let requestId = data{"requestId"}.getStr()
  if requestId.len == 0:
    return
  let sessionHandler = session.config.onPermissionRequest
  let clientHandler =
    if session.clientPermissionHandler.isNil: nil
    else: session.clientPermissionHandler()
  if sessionHandler.isNil and clientHandler.isNil:
    return
  let request = data{"permissionRequest"}
  let description =
    if request{"toolDescription"}.getStr().len > 0: request{"toolDescription"}.getStr()
    else: request{"intention"}.getStr()
  let req = PermissionRequest(
    id: requestId,
    toolName: request{"toolName"}.getStr(),
    description: description,
    kind: request{"kind"}.getStr(),
    requestId: requestId,
    sessionId: session.sessionId,
    toolCallId: request{"toolCallId"}.getStr(),
    data: request,
  )
  let unavailable = %*{
    "sessionId": session.sessionId,
    "requestId": requestId,
    "result": {"kind": "user-not-available"},
  }
  var decision: JsonNode = nil
  var decisionContext: JsonNode = nil
  var failed = false
  try:
    decision = permissionDecision(req, sessionHandler, clientHandler, decisionContext)
  except CatchableError:
    failed = true
  if failed:
    asyncCheck session.deliver("session.permissions.handlePendingPermissionRequest",
                               unavailable)
    return
  if decision.isNil:
    return
  let params = %*{
    "sessionId": session.sessionId,
    "requestId": requestId,
    "result": decision,
  }
  if not decisionContext.isNil and decisionContext.kind != JNull:
    params["decisionContext"] = decisionContext
  asyncCheck session.deliver("session.permissions.handlePendingPermissionRequest",
                             params, unavailable)

proc elicitationAnswer(handler: ElicitationRequestHandler;
                       context: ElicitationContext): JsonNode =
  ## The `result` of `session.ui.handlePendingElicitation`. Raises when the
  ## handler fails.
  let reply = handler(context)
  result = %*{"action": reply.action}
  if not reply.content.isNil and reply.content.kind != JNull:
    result["content"] = reply.content
  if not reply.meta.isNil and reply.meta.kind != JNull:
    result["_meta"] = reply.meta

proc onElicitationRequested(session: CopilotSession; data: JsonNode) =
  ## Asks the elicitation handler and answers with
  ## `session.ui.handlePendingElicitation` (`cancel` when the handler fails).
  ## Ignored while no handler is registered.
  let handler = session.config.onElicitationRequest
  let requestId = data{"requestId"}.getStr()
  if handler.isNil or requestId.len == 0:
    return
  let context = ElicitationContext(
    sessionId: session.sessionId,
    requestId: requestId,
    message: data{"message"}.getStr(),
    requestedSchema: data{"requestedSchema"},
    mode: data{"mode"}.getStr(),
    elicitationSource: data{"elicitationSource"}.getStr(),
    url: data{"url"}.getStr(),
    meta: data{"_meta"},
  )
  let cancel = %*{
    "sessionId": session.sessionId,
    "requestId": requestId,
    "result": {"action": "cancel"},
  }
  var answer: JsonNode = nil
  try:
    answer = elicitationAnswer(handler, context)
  except CatchableError:
    answer = nil
  if answer.isNil:
    asyncCheck session.deliver("session.ui.handlePendingElicitation", cancel)
    return
  asyncCheck session.deliver("session.ui.handlePendingElicitation", %*{
    "sessionId": session.sessionId,
    "requestId": requestId,
    "result": answer,
  }, cancel)

proc onCommandExecute(session: CopilotSession; data: JsonNode) =
  ## Runs the registered slash command handler and answers with
  ## `session.commands.handlePendingCommand` (with `error` when it fails or no
  ## handler is registered for the command).
  let requestId = data{"requestId"}.getStr()
  if requestId.len == 0:
    return
  let commandName = data{"commandName"}.getStr()
  var error = "Unknown command: " & commandName
  for command in session.config.commands:
    if command.name == commandName and not command.handler.isNil:
      try:
        command.handler(CommandContext(
          sessionId: session.sessionId,
          command: data{"command"}.getStr(),
          commandName: commandName,
          args: data{"args"}.getStr(),
        ))
        error = ""
      except CatchableError as e:
        error = errorText(e)
      break
  let params = %*{"sessionId": session.sessionId, "requestId": requestId}
  if error.len > 0:
    params["error"] = %error
  asyncCheck session.deliver("session.commands.handlePendingCommand", params)

proc mcpAuthToken(handler: McpAuthHandler; args: ProviderTokenArgs): string =
  ## The handler's access token. Raises when the handler fails.
  handler(args)

proc onMcpOauthRequired(session: CopilotSession; data: JsonNode) =
  ## Asks `SessionConfig.onMcpAuthRequest` for an access token and answers with
  ## `session.mcp.oauth.handlePendingRequest` (`cancelled` when the handler fails
  ## or returns an empty token). Ignored while no handler is registered.
  let handler = session.config.onMcpAuthRequest
  let requestId = data{"requestId"}.getStr()
  if handler.isNil or requestId.len == 0:
    return
  let args = ProviderTokenArgs(
    sessionId: session.sessionId,
    serverUrl: data{"serverUrl"}.getStr(),
    scopes: data{"wwwAuthenticateParams"}{"scope"}.getStr().splitWhitespace(),
  )
  let cancelled = %*{
    "sessionId": session.sessionId,
    "requestId": requestId,
    "result": {"kind": "cancelled"},
  }
  var token = ""
  try:
    token = mcpAuthToken(handler, args)
  except CatchableError:
    token = ""
  if token.len == 0:
    asyncCheck session.deliver("session.mcp.oauth.handlePendingRequest", cancelled)
    return
  asyncCheck session.deliver("session.mcp.oauth.handlePendingRequest", %*{
    "sessionId": session.sessionId,
    "requestId": requestId,
    "result": {"kind": "token", "accessToken": token},
  }, cancelled)

proc handleBroadcastEvent(session: CopilotSession; event: SessionEvent) =
  if session.disconnected:
    return
  case event.eventType
  of "external_tool.requested":
    session.onExternalToolRequested(event.data)
  of "external_tool.completed":
    # Answered elsewhere or gone: a call still running is no longer answered.
    session.pendingToolCalls.excl(event.data{"requestId"}.getStr())
  of "permission.requested":
    session.onPermissionRequested(event.data)
  of "elicitation.requested":
    session.onElicitationRequested(event.data)
  of "command.execute":
    session.onCommandExecute(event.data)
  of "mcp.oauth_required":
    session.onMcpOauthRequired(event.data)
  else:
    discard

proc handleNotification*(session: CopilotSession; `method`: string;
                         params: JsonNode) =
  ## Process an incoming notification from the server. `session.event`
  ## notifications are unwrapped into their event type and data (unknown event
  ## types are delivered as `sekUnknown` with their `eventType`); the runtime's
  ## broadcast requests are answered with the registered handlers first.
  var event = SessionEvent(kind: parseEventKind(`method`), data: params,
                           eventType: `method`)
  if `method` == "session.event" and params.hasKey("event") and
      params["event"].kind == JObject:
    let raw = params["event"]
    let eventType = raw{"type"}.getStr()
    event = SessionEvent(
      kind: parseEventKind(eventType),
      data: if raw.hasKey("data"): raw["data"] else: newJObject(),
      id: raw{"id"}.getStr(),
      timestamp: raw{"timestamp"}.getStr(),
      parentId: raw{"parentId"}.getStr(),
      agentId: raw{"agentId"}.getStr(),
      ephemeral: raw{"ephemeral"}.getBool(),
      eventType: eventType,
      occurredAt: raw{"occurredAt"}.getStr(),
    )
  let kind = event.kind
  let data = event.data
  session.handleBroadcastEvent(event)
  session.emit(event)

  # Track assistant messages in local history
  if kind == sekAssistantMessage:
    let content = if data.hasKey("content"): data["content"].getStr()
                  elif data.hasKey("message"): data["message"].getStr()
                  else: ""
    session.messages.add(Message(
      role: mrAssistant,
      content: content,
      turnId: if data.hasKey("turnId"): data["turnId"].getStr() else: "",
    ))

# ---------------------------------------------------------------------------
# Host policy pre-check and permission RPCs
# ---------------------------------------------------------------------------

proc hostPolicyOwnerUnavailable*(): ref CopilotRpcError =
  ## The JSON-RPC error (-32600) for a `hostPolicy.preCheck` request no session
  ## handler owns.
  newCopilotRpcError(JsonRpcError(
    code: -32600,
    message: "Host policy pre-check owner is unavailable",
    data: newJNull(),
  ))

proc handleHostPolicyPreCheck*(session: CopilotSession; params: JsonNode): JsonNode =
  ## Answers a `hostPolicy.preCheck` request with the session's pre-check
  ## callback. Raises `CopilotRpcError` -32600 when the session has none.
  let options = session.config.hostPolicyPreCheck
  if session.disconnected or options.isNone or options.get().onRequest.isNil:
    raise hostPolicyOwnerUnavailable()
  let request = HostPolicyPreCheckRequest(
    sessionId: params{"sessionId"}.getStr(),
    requestId: params{"requestId"}.getStr(),
    permissionRequest: params{"permissionRequest"},
    promptRequest: params{"promptRequest"},
    agentMode: params{"agentMode"}.getStr(),
    policyRevision: params{"policyRevision"}.getBiggestInt(),
  )
  let answer = options.get().onRequest(request)
  %*{"decision": $answer.decision, "policyRevision": answer.policyRevision}

proc getPermissionCapabilities*(session: CopilotSession): Future[PermissionsCapabilities] {.async.} =
  ## Get the session's permission capabilities
  ## (`session.permissions.getCapabilities`). Experimental.
  let res = await session.sendRpc("session.permissions.getCapabilities", %*{
    "sessionId": session.sessionId,
  })
  result = parsePermissionsCapabilities(res)

proc configurePermissions*(session: CopilotSession; params: JsonNode): Future[bool] {.async.} =
  ## Apply a patch of permission policy fields (`session.permissions.configure`),
  ## for example `%*{"hostPolicyPreCheck": {"enabled": true, "policyRevision": 1}}`.
  ## Every field is optional; returns `success`. Experimental.
  let payload = newJObject()
  if not params.isNil and params.kind == JObject:
    for key, value in params.pairs:
      payload[key] = value
  payload["sessionId"] = %session.sessionId
  let res = await session.sendRpc("session.permissions.configure", payload)
  result = res{"success"}.getBool()

proc configureHostPolicyPreCheck*(session: CopilotSession) {.async.} =
  ## Declares `SessionConfig.hostPolicyPreCheck` after create or resume: calls
  ## `session.permissions.getCapabilities` and, only when the runtime reports
  ## `hostPolicyPreCheck: true`, `session.permissions.configure`. Errors propagate.
  let options = session.config.hostPolicyPreCheck
  if options.isNone:
    return
  let capabilities = await session.getPermissionCapabilities()
  if capabilities.hostPolicyPreCheck != some(true):
    return
  discard await session.configurePermissions(%*{
    "hostPolicyPreCheck": {
      "enabled": true,
      "policyRevision": options.get().policyRevision,
    },
  })

proc registerMcpOauthInterest*(session: CopilotSession) {.async.} =
  ## With `SessionConfig.onMcpAuthRequest`, asks the runtime to emit
  ## `mcp.oauth_required` events for this session after create or resume
  ## (`session.eventLog.registerInterest`). Runtimes without the method
  ## (method not found) are ignored; other errors propagate.
  if session.config.onMcpAuthRequest.isNil:
    return
  try:
    discard await session.sendRpc("session.eventLog.registerInterest", %*{
      "sessionId": session.sessionId,
      "eventType": "mcp.oauth_required",
    })
  except CopilotRpcError as e:
    if e.code != -32601:
      raise

# ---------------------------------------------------------------------------
# Sending messages
# ---------------------------------------------------------------------------

proc buildSendParams(session: CopilotSession; opts: MessageOptions): JsonNode =
  inc session.turnCounter
  let turnId = "turn-" & $session.turnCounter

  session.messages.add(Message(
    role: mrUser,
    content: opts.message,
    turnId: turnId,
  ))

  result = %*{
    "sessionId": session.sessionId,
    "prompt": opts.message,
    "turnId": turnId,
  }
  if opts.streaming:
    result["streaming"] = %true
  if opts.agentMode.len > 0:
    result["agentMode"] = %opts.agentMode
  if opts.displayPrompt.len > 0:
    result["displayPrompt"] = %opts.displayPrompt
  if opts.requestHeaders.len > 0:
    let headers = newJObject()
    for k, v in opts.requestHeaders:
      headers[k] = %v
    result["requestHeaders"] = headers
  if opts.source.len > 0:
    result["source"] = %opts.source
  if opts.clientTurnId.len > 0:
    result["clientTurnId"] = %opts.clientTurnId
  if opts.responseSchemaJson.len > 0:
    result["responseFormat"] = %*{
      "type": "json_schema",
      "jsonSchema": {
        "name": "response",
        "strict": true,
        "schema": parseJson(opts.responseSchemaJson),
      },
    }

proc send*(session: CopilotSession; opts: MessageOptions): Future[JsonNode] {.async.} =
  ## Send a message to the session without waiting for idle.
  ## Returns the immediate RPC response.
  let params = session.buildSendParams(opts)
  result = await session.sendRpc("session.send", params)

type
  SendWaitState = ref object
    done: Future[void]
    events: seq[SessionEvent]
    message: string
    turnId: string
    error: string

proc sendAndWait*(session: CopilotSession; opts: MessageOptions;
                  timeoutMs = 60_000): Future[SendResult] {.async.} =
  ## Send a message and wait for the `session.idle` event that ends the turn.
  ## Returns the last assistant message and the turn's events. Raises
  ## `IOError` on a `session.error` event or after `timeoutMs` (0 waits forever).
  let state = SendWaitState(done: newFuture[void]("sendAndWait"))
  let waiter = session.addWaiter(proc(event: SessionEvent) =
    if state.done.finished or event.agentId.len > 0:
      return
    state.events.add(event)
    if event.kind == sekAssistantMessage:
      state.message = event.data{"content"}.getStr(event.data{"message"}.getStr())
      state.turnId = event.data{"turnId"}.getStr(state.turnId)
    elif event.kind == sekSessionIdle:
      state.done.complete()
    elif event.eventType == "session.error":
      state.error = event.data{"message"}.getStr("Unknown error")
      state.done.complete()
  )
  try:
    discard await session.send(opts)
    if timeoutMs > 0:
      let finished = await state.done.withTimeout(timeoutMs)
      if not finished:
        raise newException(IOError,
          "Timed out after " & $timeoutMs & "ms waiting for session.idle")
    else:
      await state.done
  finally:
    session.removeWaiter(waiter)
  if state.error.len > 0:
    raise newException(IOError, "Session error: " & state.error)
  result = SendResult(
    message: state.message,
    turnId: state.turnId,
    rawEvents: state.events,
  )

# ---------------------------------------------------------------------------
# Session lifecycle
# ---------------------------------------------------------------------------

proc getMessages*(session: CopilotSession): seq[Message] =
  ## Return the local message history for this session.
  session.messages

proc addCloseCallback*(session: CopilotSession; callback: proc() {.closure.}) =
  ## Register a callback that runs once when the session is disconnected,
  ## destroyed, or detached. The client uses it to unregister per-session
  ## callbacks such as the GitHub token provider.
  session.closeCallbacks.add(callback)

proc runCloseCallbacks*(session: CopilotSession) =
  ## Run and clear the registered close callbacks.
  let callbacks = session.closeCallbacks
  session.closeCallbacks = @[]
  for callback in callbacks:
    callback()

proc disconnect*(session: CopilotSession) {.async.} =
  ## Disconnect this session gracefully (`session.detach`). The session state is
  ## kept, so it can be resumed later; this client stops answering its requests.
  discard await session.sendRpc("session.detach", %*{
    "sessionId": session.sessionId,
  })
  session.markDisconnected()
  session.runCloseCallbacks()

proc destroy*(session: CopilotSession) {.async.} =
  ## Destroy this session and release server resources.
  discard await session.sendRpc("session.destroy", %*{
    "sessionId": session.sessionId,
  })
  session.markDisconnected()
  session.runCloseCallbacks()

proc abort*(session: CopilotSession) {.async.} =
  ## Abort the current turn for this session.
  discard await session.sendRpc("session.abort", %*{
    "sessionId": session.sessionId,
  })

proc detach*(session: CopilotSession) {.async.} =
  ## Detach this client from the session without ending it (`session.detach`).
  ## The session keeps running in the runtime and can be resumed later.
  discard await session.sendRpc("session.detach", %*{
    "sessionId": session.sessionId,
  })
  session.markDisconnected()
  session.runCloseCallbacks()

proc switchAutoTier*(session: CopilotSession; tier: AutoTier): Future[JsonNode] {.async.} =
  ## Switch the Auto model routing tier (`session.model.switchAutoTier`).
  result = await session.sendRpc("session.model.switchAutoTier", %*{
    "sessionId": session.sessionId,
    "autoTier": $tier,
  })

proc recheckPolicyHelper*(session: CopilotSession): Future[JsonNode] {.async.} =
  ## Ask the runtime for a fresh Policy Helper evaluation
  ## (`session.managedSettings.recheckPolicyHelper`).
  result = await session.sendRpc("session.managedSettings.recheckPolicyHelper", %*{
    "sessionId": session.sessionId,
  })

proc setPermissionMode*(session: CopilotSession;
                        mode: string): Future[PermissionModeResult] {.async.} =
  ## Set the session permission mode (`session.permissions.setMode`). When the
  ## mode is refused, `reason` explains why (for example
  ## `PermissionModeRefusalManagedPolicy`).
  let res = await session.sendRpc("session.permissions.setMode", %*{
    "sessionId": session.sessionId,
    "mode": mode,
  })
  result = parsePermissionModeResult(res)

# ---------------------------------------------------------------------------
# Session state for persistence
# ---------------------------------------------------------------------------

proc getState*(session: CopilotSession): JsonNode =
  ## Serialize session state for persistence.
  let msgs = newJArray()
  for m in session.messages:
    msgs.add(%*{
      "role": $m.role,
      "content": m.content,
      "turnId": m.turnId,
    })
  result = %*{
    "sessionId": session.sessionId,
    "turnCounter": session.turnCounter,
    "messages": msgs,
  }
