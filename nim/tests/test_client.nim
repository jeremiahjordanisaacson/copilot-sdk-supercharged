## Unit tests for the GitHub Copilot SDK for Nim.
##
## Tests cover JSON-RPC framing, message building, types, tool schema
## generation, session event dispatch, and client configuration.

import std/[unittest, json, options, tables, asyncdispatch, strutils, streams]
import ../src/copilot_sdk/types
import ../src/copilot_sdk/jsonrpc
import ../src/copilot_sdk/tools
import ../src/copilot_sdk/session
import ../src/copilot_sdk/session_params
import ../src/copilot_sdk/sdk_protocol_version
import ../src/copilot_sdk/client

# ===========================================================================
# JSON-RPC tests
# ===========================================================================

suite "JSON-RPC message framing":
  test "encodeMessage produces Content-Length header":
    let payload = %*{"jsonrpc": "2.0", "id": 1, "method": "ping"}
    let encoded = encodeMessage(payload)
    check encoded.startsWith("Content-Length: ")
    check "\r\n\r\n" in encoded

  test "encodeMessage body length matches header":
    let payload = %*{"test": "data"}
    let encoded = encodeMessage(payload)
    let parts = encoded.split("\r\n\r\n", maxsplit = 1)
    let headerVal = parseContentLength(parts[0])
    check headerVal == parts[1].len

  test "parseContentLength extracts value":
    check parseContentLength("Content-Length: 42") == 42
    check parseContentLength("Content-Length: 0") == 0

  test "parseContentLength rejects invalid header":
    expect ValueError:
      discard parseContentLength("Invalid-Header: 10")

suite "JSON-RPC message builders":
  test "buildRequest creates valid request":
    let req = buildRequest("test.method", %*{"key": "value"}, id = 99)
    check req["jsonrpc"].getStr() == "2.0"
    check req["id"].getInt() == 99
    check req["method"].getStr() == "test.method"
    check req["params"]["key"].getStr() == "value"

  test "buildNotification has no id":
    let notif = buildNotification("test.event", %*{"data": 1})
    check notif["jsonrpc"].getStr() == "2.0"
    check notif["method"].getStr() == "test.event"
    check not notif.hasKey("id")

  test "buildResponse creates success response":
    let resp = buildResponse(5, %*{"status": "ok"})
    check resp["id"].getInt() == 5
    check resp["result"]["status"].getStr() == "ok"
    check not resp.hasKey("error")

  test "buildErrorResponse creates error response":
    let resp = buildErrorResponse(7, -32600, "Invalid request")
    check resp["id"].getInt() == 7
    check resp["error"]["code"].getInt() == -32600
    check resp["error"]["message"].getStr() == "Invalid request"

suite "JSON-RPC message classification":
  test "isRequest identifies request messages":
    let req = buildRequest("foo", id = 1)
    check req.isRequest()
    check not req.isResponse()
    check not req.isNotification()

  test "isResponse identifies response messages":
    let resp = buildResponse(1, %*{})
    check resp.isResponse()
    check not resp.isRequest()
    check not resp.isNotification()

  test "isNotification identifies notification messages":
    let notif = buildNotification("bar")
    check notif.isNotification()
    check not notif.isRequest()
    check not notif.isResponse()

  test "getMethod extracts method name":
    let req = buildRequest("session.send", id = 1)
    check req.getMethod() == "session.send"

  test "getParams returns params or empty object":
    let req = buildRequest("test", %*{"a": 1}, id = 1)
    check req.getParams()["a"].getInt() == 1

    let req2 = %*{"jsonrpc": "2.0", "id": 2, "method": "nop"}
    check req2.getParams().kind == JObject

  test "getError returns none for success response":
    let resp = buildResponse(1, %*{})
    check resp.getError().isNone

  test "getError returns error object for error response":
    let resp = buildErrorResponse(1, -32601, "Method not found")
    let err = resp.getError()
    check err.isSome
    check err.get().code == -32601
    check err.get().message == "Method not found"

# ===========================================================================
# Pending requests tests
# ===========================================================================

suite "PendingRequests tracker":
  test "register and resolve":
    let pr = newPendingRequests()
    let fut = pr.register(1)
    pr.resolve(1, %*{"ok": true})
    let val = waitFor fut
    check val["ok"].getBool() == true

  test "reject causes future to fail":
    let pr = newPendingRequests()
    let fut = pr.register(2)
    pr.reject(2, "test error")
    var caught = false
    try:
      discard waitFor fut
    except IOError:
      caught = true
    check caught

  test "rejectAll clears all pending":
    let pr = newPendingRequests()
    let f1 = pr.register(10)
    let f2 = pr.register(11)
    pr.rejectAll("shutdown")
    var errors = 0
    try: discard waitFor f1
    except IOError: inc errors
    try: discard waitFor f2
    except IOError: inc errors
    check errors == 2

# ===========================================================================
# Types tests
# ===========================================================================

suite "Type constructors":
  test "newClientConfig defaults":
    let cfg = newClientConfig()
    check cfg.cliPath == ""
    check cfg.cliUrl == ""
    check cfg.extraArgs.len == 0

  test "newClientConfig with values":
    let cfg = newClientConfig(cliPath = "/usr/bin/copilot",
                              extraArgs = @["--verbose"])
    check cfg.cliPath == "/usr/bin/copilot"
    check cfg.extraArgs == @["--verbose"]

  test "newSessionConfig defaults":
    let cfg = newSessionConfig()
    check cfg.systemPrompt == ""
    check cfg.sessionIdleTimeoutSeconds == 0
    check cfg.skillDirectories.len == 0

  test "newSessionConfig with prompt":
    let cfg = newSessionConfig(systemPrompt = "Be helpful")
    check cfg.systemPrompt == "Be helpful"

  test "newResumeSessionConfig":
    let cfg = newResumeSessionConfig("sess-123", systemPrompt = "Resume")
    check cfg.sessionId == "sess-123"
    check cfg.systemPrompt == "Resume"

  test "newMessageOptions defaults":
    let opts = newMessageOptions("Hello")
    check opts.message == "Hello"
    check opts.streaming == false
    check opts.requestHeaders.len == 0

  test "newMessageOptions with streaming":
    let opts = newMessageOptions("Hi", streaming = true)
    check opts.streaming == true

  test "MessageRole enum string values":
    check $mrUser == "user"
    check $mrAssistant == "assistant"
    check $mrSystem == "system"

  test "ConnectionState enum values":
    check $csDisconnected == "disconnected"
    check $csConnected == "connected"

  test "PermissionDecision enum values":
    check $pdAllow == "allow"
    check $pdDeny == "deny"

# ===========================================================================
# Tool tests
# ===========================================================================

suite "Tool definition and schema":
  test "toJsonSchema generates valid schema":
    let params = @[
      newToolParameter("city", "string", "City name"),
      newToolParameter("units", "string", "Temperature units", required = false),
    ]
    let schema = toJsonSchema(params)
    check schema["type"].getStr() == "object"
    check schema["properties"]["city"]["type"].getStr() == "string"
    check schema["properties"]["city"]["description"].getStr() == "City name"
    check schema["required"].len == 1
    check schema["required"][0].getStr() == "city"

  test "toJsonSchema with no required fields":
    let params = @[
      newToolParameter("opt", "string", "Optional", required = false),
    ]
    let schema = toJsonSchema(params)
    check not schema.hasKey("required")

  test "toJsonSchema with all required":
    let params = @[
      newToolParameter("a", "string", "A"),
      newToolParameter("b", "integer", "B"),
    ]
    let schema = toJsonSchema(params)
    check schema["required"].len == 2

  test "newTool constructs tool with handler":
    var called = false
    let tool = newTool("test", "A test tool", @[], proc(p: JsonNode): string =
      called = true
      "result"
    )
    check tool.name == "test"
    check tool.description == "A test tool"
    discard tool.handler(newJObject())
    check called

  test "defineTool template works":
    let tool = defineTool("greet", "Greet by name", @[
      newToolParameter("name", "string", "Name"),
    ]):
      let name = params{"name"}.getStr("World")
      "Hello, " & name & "!"

    check tool.name == "greet"
    let result = tool.handler(%*{"name": "Nim"})
    check result == "Hello, Nim!"

  test "toRegistrationJson serializes tool":
    let tool = newTool("calc", "Calculator", @[
      newToolParameter("expr", "string", "Expression"),
    ], proc(p: JsonNode): string = "42")
    let j = tool.toRegistrationJson()
    check j["name"].getStr() == "calc"
    check j["description"].getStr() == "Calculator"
    check j["parameters"]["properties"]["expr"]["type"].getStr() == "string"

  test "toolsToJson creates array":
    let t1 = newTool("a", "Tool A", @[], proc(p: JsonNode): string = "a")
    let t2 = newTool("b", "Tool B", @[], proc(p: JsonNode): string = "b")
    let arr = toolsToJson(@[t1, t2])
    check arr.len == 2
    check arr[0]["name"].getStr() == "a"
    check arr[1]["name"].getStr() == "b"

# ===========================================================================
# Session tests
# ===========================================================================

suite "CopilotSession event dispatch":
  test "on and emit deliver events":
    var received = ""
    let sess = newCopilotSession(
      "test-sess",
      newSessionConfig(),
      proc(m: string; p: JsonNode): Future[JsonNode] =
        let f = newFuture[JsonNode]("mock")
        f.complete(newJObject())
        f,
      proc(m: string; p: JsonNode) = discard,
    )

    sess.on("assistant.message", proc(e: SessionEvent) =
      received = e.data{"message"}.getStr()
    )

    sess.emit(SessionEvent(
      kind: sekAssistantMessage,
      data: %*{"message": "Hello from test"},
    ))

    check received == "Hello from test"

  test "wildcard listener receives all events":
    var count = 0
    let sess = newCopilotSession(
      "test-sess",
      newSessionConfig(),
      proc(m: string; p: JsonNode): Future[JsonNode] =
        let f = newFuture[JsonNode]("mock")
        f.complete(newJObject())
        f,
      proc(m: string; p: JsonNode) = discard,
    )

    sess.on("*", proc(e: SessionEvent) = inc count)

    sess.emit(SessionEvent(kind: sekAssistantMessage, data: newJObject()))
    sess.emit(SessionEvent(kind: sekSessionIdle, data: newJObject()))

    check count == 2

  test "handleNotification dispatches to listeners":
    var receivedKind = sekUnknown
    let sess = newCopilotSession(
      "test-sess",
      newSessionConfig(),
      proc(m: string; p: JsonNode): Future[JsonNode] =
        let f = newFuture[JsonNode]("mock")
        f.complete(newJObject())
        f,
      proc(m: string; p: JsonNode) = discard,
    )

    sess.on("session.idle", proc(e: SessionEvent) =
      receivedKind = e.kind
    )

    sess.handleNotification("session.idle", %*{"sessionId": "test-sess"})
    check receivedKind == sekSessionIdle

  test "handleNotification tracks assistant messages":
    let sess = newCopilotSession(
      "test-sess",
      newSessionConfig(),
      proc(m: string; p: JsonNode): Future[JsonNode] =
        let f = newFuture[JsonNode]("mock")
        f.complete(newJObject())
        f,
      proc(m: string; p: JsonNode) = discard,
    )

    sess.handleNotification("assistant.message", %*{
      "sessionId": "test-sess",
      "message": "Response text",
      "turnId": "turn-1",
    })

    let msgs = sess.getMessages()
    check msgs.len == 1
    check msgs[0].role == mrAssistant
    check msgs[0].content == "Response text"

  test "getState returns serializable state":
    let sess = newCopilotSession(
      "persist-sess",
      newSessionConfig(),
      proc(m: string; p: JsonNode): Future[JsonNode] =
        let f = newFuture[JsonNode]("mock")
        f.complete(newJObject())
        f,
      proc(m: string; p: JsonNode) = discard,
    )

    sess.handleNotification("assistant.message", %*{
      "sessionId": "persist-sess",
      "message": "Stored message",
      "turnId": "t-1",
    })

    let state = sess.getState()
    check state["sessionId"].getStr() == "persist-sess"
    check state["messages"].len == 1
    check state["messages"][0]["content"].getStr() == "Stored message"

# ===========================================================================
# Client config tests
# ===========================================================================

suite "CopilotClient construction":
  test "newCopilotClient creates disconnected client":
    let client = newCopilotClient()
    check client.state == csDisconnected

  test "newCopilotClient accepts config":
    let cfg = newClientConfig(cliPath = "/my/copilot")
    let client = newCopilotClient(cfg)
    check client.config.cliPath == "/my/copilot"

# ===========================================================================
# SDK protocol 4
# ===========================================================================

suite "SDK protocol 4":
  test "protocol version is 4 and only 4 is accepted":
    check SdkProtocolVersion == 4
    verifyProtocolVersion(%*{"protocolVersion": 4})
    expect IOError:
      verifyProtocolVersion(%*{"protocolVersion": 3})
    try:
      verifyProtocolVersion(%*{"message": "pong"})
      check false
    except IOError as e:
      check "does not report a protocol version" in e.msg

  test "groupSessionParams nests flat keys and renames resume keys":
    let flat = %*{
      "model": "m",
      "streaming": true,
      "requestPermission": true,
      "tools": [{"name": "t", "idempotent": true}],
      "hooks": true,
      "disableResume": true,
      "trustWorkingDirectory": "session",
      "mcpServers": {"s": {"command": "x"}},
      "futureKey": 1,
    }
    let grouped = groupSessionParams(flat, isResume = true)
    check grouped["model"].getStr() == "m"
    check grouped["events"]["streaming"].getBool()
    check grouped["permissions"]["request"].getBool()
    check grouped["tools"]["definitions"][0]["idempotent"].getBool()
    check grouped["hooks"]["hasHandlers"].getBool()
    check grouped["suppressResumeEvent"].getBool()
    check grouped["mcp"]["envValueMode"].getStr() == "direct"
    check grouped["futureKey"].getInt() == 1
    check not grouped.hasKey("filesystem")
    check not grouped.hasKey("streaming")

  test "legacy provider becomes the named default provider":
    let flat = %*{
      "model": "gpt",
      "provider": {"type": "openai", "baseUrl": "https://x", "apiKeyCommand": "k",
                   "maxOutputTokens": 100},
      "enableWebSocketResponses": true,
    }
    let grouped = groupSessionParams(flat, isResume = false)
    let inference = grouped["inference"]
    check inference["providers"][0]["name"].getStr() == "default"
    check inference["providers"][0]["apiKeyCommand"].getStr() == "k"
    check not inference["providers"][0].hasKey("maxOutputTokens")
    check inference["defaultProvider"].getStr() == "default"
    check inference["models"][0]["id"].getStr() == "gpt"
    check inference["models"][0]["maxOutputTokens"].getInt() == 100
    check not grouped["github"]["capi"]["enabled"].getBool()
    check grouped["github"]["capi"]["enableWebSocketResponses"].getBool()
    check not grouped.hasKey("provider")
    check not grouped.hasKey("enableWebSocketResponses")

  test "empty mode defaults never override user values":
    let payload = %*{"state": {"memory": {"enabled": true}}}
    applyEmptyModeDefaults(payload)
    check payload["state"]["memory"]["enabled"].getBool()
    check payload["state"]["skipEmbeddingRetrieval"].getBool()
    check payload["mcp"]["oauthTokenStorage"].getStr() == "in-memory"
    check parseClientMode("copilot-cli") == cmCodingAgent

# ===========================================================================
# v3.1.0: ask-user image attachments
# ===========================================================================

suite "Ask-user image attachments":
  test "user input request passes image constraints, requestId and _meta through":
    let req = parseUserInputRequest(%*{
      "sessionId": "s1",
      "question": "Attach a screenshot",
      "requestId": "req-1",
      "imageAttachmentConstraints": {
        "allowedMimeTypes": ["image/png"],
        "maxBytesPerImage": 1024,
        "maxCount": 2,
      },
      "_meta": {"ext": {"v": 1}},
    })
    check req.question == "Attach a screenshot"
    check req.allowFreeform
    check req.requestId == "req-1"
    check req.imageAttachmentConstraints.isSome
    check req.imageAttachmentConstraints.get().allowedMimeTypes == @["image/png"]
    check req.imageAttachmentConstraints.get().maxBytesPerImage == 1024
    check req.imageAttachmentConstraints.get().maxCount == 2
    check req.meta["ext"]["v"].getInt() == 1
    check parseUserInputRequest(%*{"question": "q"}).imageAttachmentConstraints.isNone

  test "user input response sends attachments only when set":
    let plain = UserInputResponse(answer: "yes", wasFreeform: true).toWireJson()
    check plain["answer"].getStr() == "yes"
    check plain["wasFreeform"].getBool()
    check not plain.hasKey("attachments")

    let image = UserInputImageAttachment(data: "aGVsbG8=", mimeType: "image/png")
    let wire = UserInputResponse(answer: "", wasFreeform: true,
                                 attachments: @[image]).toWireJson()
    check wire["attachments"].len == 1
    check wire["attachments"][0]["type"].getStr() == "image"
    check wire["attachments"][0]["data"].getStr() == "aGVsbG8="
    check wire["attachments"][0]["mimeType"].getStr() == "image/png"
    check not wire["attachments"][0].hasKey("displayName")

# ===========================================================================
# v3.2.0: protocol 4 event path and new features
# ===========================================================================

type
  RpcLog = ref object
    calls: seq[tuple[meth: string, params: JsonNode]]
    failing: seq[string]
    pendingFutures: seq[Future[JsonNode]]
    holdMethod: string

proc mockSession(config: SessionConfig; log: RpcLog;
                 clientPermission: PermissionHandler = nil): CopilotSession =
  newCopilotSession(
    "s1",
    config,
    proc(m: string; p: JsonNode): Future[JsonNode] =
      log.calls.add((meth: m, params: p))
      let f = newFuture[JsonNode]("mock-" & m)
      if m in log.failing:
        f.fail(newException(IOError, "method not found"))
      elif m == log.holdMethod:
        log.pendingFutures.add(f)
      else:
        f.complete(%*{"success": true})
      f,
    proc(m: string; p: JsonNode) = discard,
    clientPermissionHandler = proc(): PermissionHandler = clientPermission,
  )

proc sessionEvent(eventType: string; data: JsonNode): JsonNode =
  %*{
    "sessionId": "s1",
    "event": {"id": "e1", "timestamp": "2026-11-25T00:00:00Z", "type": eventType,
              "data": data},
  }

proc toolRequested(requestId: string; toolName = "encrypt_string"): JsonNode =
  %*{"requestId": requestId, "sessionId": "s1", "toolCallId": "call-" & requestId,
     "toolName": toolName, "arguments": {"input": "Hello"}}

proc encryptTool(handler: ToolInvocationHandler): Tool =
  newTool("encrypt_string", "Encrypts a string",
          @[newToolParameter("input", "string", "String to encrypt")], handler)

proc pump() =
  ## Runs the async continuations that are ready.
  while hasPendingOperations():
    poll(0)

proc framedMessages(data: string): seq[JsonNode] =
  var pos = 0
  while pos < data.len:
    let headerEnd = data.find("\r\n\r\n", pos)
    if headerEnd < 0:
      break
    let length = parseContentLength(data[pos ..< headerEnd])
    let bodyStart = headerEnd + 4
    result.add(parseJson(data[bodyStart ..< bodyStart + length]))
    pos = bodyStart + length

suite "Protocol 4 custom tools (external_tool.requested)":
  test "handler result answers session.tools.handlePendingToolCall":
    let log = RpcLog()
    var seen: ToolInvocation
    let sess = mockSession(newSessionConfig(tools = @[encryptTool(
      proc(params: JsonNode; invocation: ToolInvocation): string =
        seen = invocation
        params{"input"}.getStr().toUpperAscii())]), log)
    sess.handleNotification("session.event",
                            sessionEvent("external_tool.requested", toolRequested("r1")))
    check log.calls.len == 1
    check log.calls[0].meth == "session.tools.handlePendingToolCall"
    check log.calls[0].params == %*{"sessionId": "s1", "requestId": "r1", "result": "HELLO"}
    check seen.requestId == "r1"
    check seen.toolCallId == "call-r1"
    check seen.toolName == "encrypt_string"
    check seen.arguments["input"].getStr() == "Hello"

  test "a failing handler answers with an error":
    let log = RpcLog()
    let sess = mockSession(newSessionConfig(tools = @[encryptTool(
      proc(params: JsonNode; invocation: ToolInvocation): string =
        raise newException(ValueError, "encryption key missing"))]), log)
    sess.handleNotification("session.event",
                            sessionEvent("external_tool.requested", toolRequested("r1")))
    check log.calls.len == 1
    check log.calls[0].params["error"].getStr() == "encryption key missing"
    check not log.calls[0].params.hasKey("result")

  test "calls this client does not own are not answered":
    let log = RpcLog()
    let sess = mockSession(newSessionConfig(tools = @[encryptTool(
      proc(params: JsonNode; invocation: ToolInvocation): string = "HELLO")]), log)
    sess.handleNotification("session.event",
      sessionEvent("external_tool.requested", toolRequested("r1", "other_tool")))
    var declarationOnly = toolRequested("r2")
    declarationOnly["hasHandler"] = %false
    sess.handleNotification("session.event",
                            sessionEvent("external_tool.requested", declarationOnly))
    check log.calls.len == 0

  test "completion before the answer response and success false are not errors":
    let log = RpcLog(holdMethod: "session.tools.handlePendingToolCall")
    let sess = mockSession(newSessionConfig(tools = @[encryptTool(
      proc(params: JsonNode; invocation: ToolInvocation): string = "HELLO")]), log)
    sess.handleNotification("session.event",
                            sessionEvent("external_tool.requested", toolRequested("r1")))
    sess.handleNotification("session.event",
                            sessionEvent("external_tool.completed", %*{"requestId": "r1"}))
    check log.pendingFutures.len == 1
    log.pendingFutures[0].complete(%*{"success": false})
    pump()
    check log.calls.len == 1

  test "tool progress is best effort and ends with the handler":
    let log = RpcLog(failing: @["session.tools.reportProgress"])
    var retained: ToolInvocation
    let sess = mockSession(newSessionConfig(tools = @[encryptTool(
      proc(params: JsonNode; invocation: ToolInvocation): string =
        retained = invocation
        invocation.reportProgress("encrypting")
        "HELLO")]), log)
    sess.handleNotification("session.event",
                            sessionEvent("external_tool.requested", toolRequested("r1")))
    check log.calls.len == 2
    check log.calls[0].meth == "session.tools.reportProgress"
    check log.calls[0].params == %*{"sessionId": "s1", "requestId": "r1",
                                    "message": "encrypting"}
    check log.calls[1].meth == "session.tools.handlePendingToolCall"
    check log.calls[1].params["result"].getStr() == "HELLO"
    retained.reportProgress("too late")
    check log.calls.len == 2

suite "Protocol 4 permissions (permission.requested)":
  proc permissionEvent(requestId, kind: string): JsonNode =
    sessionEvent("permission.requested", %*{
      "requestId": requestId,
      "permissionRequest": {"kind": kind, "toolName": "encrypt_string",
                            "toolCallId": "call-1"},
    })

  test "session handler decisions are sent as protocol 4 kinds":
    let log = RpcLog()
    var kinds: seq[string]
    let sess = mockSession(newSessionConfig(
      onPermissionRequest = proc(req: PermissionRequest): PermissionResult =
        kinds.add(req.kind)
        case req.kind
        of "custom-tool": PermissionResult(kind: prkApproveOnce)
        of "write": PermissionResult(kind: prkReject, feedback: "read only")
        of "mcp": PermissionResult(kind: prkNoResult)
        else: raise newException(ValueError, "no policy")
    ), log)
    sess.handleNotification("session.event", permissionEvent("p1", "custom-tool"))
    sess.handleNotification("session.event", permissionEvent("p2", "write"))
    sess.handleNotification("session.event", permissionEvent("p3", "shell"))
    sess.handleNotification("session.event", permissionEvent("p4", "mcp"))
    var resolved = permissionEvent("p5", "custom-tool")
    resolved["event"]["data"]["resolvedByHook"] = %true
    sess.handleNotification("session.event", resolved)
    check kinds == @["custom-tool", "write", "shell", "mcp"]
    check log.calls.len == 3
    check log.calls[0].meth == "session.permissions.handlePendingPermissionRequest"
    check log.calls[0].params == %*{"sessionId": "s1", "requestId": "p1",
                                    "result": {"kind": "approve-once"}}
    check log.calls[1].params["result"] == %*{"kind": "reject", "feedback": "read only"}
    check log.calls[2].params["result"] == %*{"kind": "user-not-available"}

  test "legacy client-wide decisions map to approve-once and reject":
    let log = RpcLog()
    let sess = mockSession(newSessionConfig(), log,
      proc(req: PermissionRequest): PermissionDecision =
        if req.kind == "custom-tool": pdAllow else: pdDeny)
    sess.handleNotification("session.event", permissionEvent("p1", "custom-tool"))
    sess.handleNotification("session.event", permissionEvent("p2", "write"))
    check log.calls.len == 2
    check log.calls[0].params["result"] == %*{"kind": "approve-once"}
    check log.calls[1].params["result"] == %*{"kind": "reject"}

  test "requests are ignored without a permission handler":
    let log = RpcLog()
    let sess = mockSession(newSessionConfig(), log)
    sess.handleNotification("session.event", permissionEvent("p1", "custom-tool"))
    check log.calls.len == 0

suite "Protocol 4 elicitation and commands":
  test "elicitation.requested answers session.ui.handlePendingElicitation":
    let log = RpcLog()
    var failNext = false
    let sess = mockSession(newSessionConfig(
      onElicitationRequest = proc(ctx: ElicitationContext): ElicitationResult =
        if failNext:
          raise newException(ValueError, "no UI")
        ElicitationResult(action: "accept", content: %*{"region": ctx.message})
    ), log)
    sess.handleNotification("session.event", sessionEvent("elicitation.requested",
      %*{"requestId": "e1", "message": "eu", "mode": "form"}))
    failNext = true
    sess.handleNotification("session.event", sessionEvent("elicitation.requested",
      %*{"requestId": "e2", "message": "eu"}))
    check log.calls.len == 2
    check log.calls[0].meth == "session.ui.handlePendingElicitation"
    check log.calls[0].params == %*{"sessionId": "s1", "requestId": "e1",
                                    "result": {"action": "accept",
                                               "content": {"region": "eu"}}}
    check log.calls[1].params["result"] == %*{"action": "cancel"}

  test "command.execute answers session.commands.handlePendingCommand":
    let log = RpcLog()
    var ran: seq[string]
    let sess = mockSession(newSessionConfig(commands = @[
      CommandDefinition(name: "deploy", description: "Deploy",
        handler: proc(ctx: CommandContext) = ran.add(ctx.args)),
      CommandDefinition(name: "fail", description: "",
        handler: proc(ctx: CommandContext) = raise newException(ValueError, "boom")),
    ]), log)
    for (requestId, name) in [("c1", "deploy"), ("c2", "fail"), ("c3", "missing")]:
      sess.handleNotification("session.event", sessionEvent("command.execute",
        %*{"requestId": requestId, "command": "/" & name & " prod",
           "commandName": name, "args": "prod"}))
    check ran == @["prod"]
    check log.calls.len == 3
    check log.calls[0].params == %*{"sessionId": "s1", "requestId": "c1"}
    check log.calls[1].params == %*{"sessionId": "s1", "requestId": "c2", "error": "boom"}
    check log.calls[2].params["error"].getStr() == "Unknown command: missing"

  test "mcp.oauth_required answers session.mcp.oauth.handlePendingRequest":
    let log = RpcLog()
    var seen: seq[ProviderTokenArgs]
    let sess = mockSession(newSessionConfig(
      onMcpAuthRequest = proc(args: ProviderTokenArgs): string =
        seen.add(args)
        if args.serverUrl == "https://fail.example/mcp":
          raise newException(ValueError, "no token")
        if args.serverUrl == "https://empty.example/mcp": "" else: "tok-1"
    ), log)
    for (requestId, url) in [("o1", "https://ok.example/mcp"),
                             ("o2", "https://fail.example/mcp"),
                             ("o3", "https://empty.example/mcp")]:
      sess.handleNotification("session.event", sessionEvent("mcp.oauth_required",
        %*{"requestId": requestId, "serverName": "srv", "serverUrl": url,
           "reason": "initial", "wwwAuthenticateParams": {"scope": "read write"}}))
    check seen.len == 3
    check seen[0].sessionId == "s1"
    check seen[0].scopes == @["read", "write"]
    check log.calls.len == 3
    check log.calls[0].meth == "session.mcp.oauth.handlePendingRequest"
    check log.calls[0].params == %*{"sessionId": "s1", "requestId": "o1",
                                    "result": {"kind": "token", "accessToken": "tok-1"}}
    check log.calls[1].params["result"] == %*{"kind": "cancelled"}
    check log.calls[2].params["result"] == %*{"kind": "cancelled"}
    let plain = mockSession(newSessionConfig(), log)
    plain.handleNotification("session.event", sessionEvent("mcp.oauth_required",
      %*{"requestId": "o4", "serverName": "srv", "serverUrl": "https://ok.example/mcp"}))
    check log.calls.len == 3

  test "mcp.oauth_required interest is registered only with a handler":
    for registered in [true, false]:
      let log = RpcLog()
      let config =
        if registered: newSessionConfig(onMcpAuthRequest = proc(args: ProviderTokenArgs): string = "t")
        else: newSessionConfig()
      let sess = newCopilotSession("s1", config,
        proc(m: string; p: JsonNode): Future[JsonNode] =
          log.calls.add((meth: m, params: p))
          let f = newFuture[JsonNode]("mock")
          # Runtimes without the method answer method-not-found; that is not an error.
          f.fail(newCopilotRpcError(JsonRpcError(code: -32601,
            message: "Unhandled method session.eventLog.registerInterest", data: newJNull())))
          f,
        proc(m: string; p: JsonNode) = discard)
      waitFor sess.registerMcpOauthInterest()
      if registered:
        check log.calls.len == 1
        check log.calls[0].meth == "session.eventLog.registerInterest"
        check log.calls[0].params == %*{"sessionId": "s1", "eventType": "mcp.oauth_required"}
      else:
        check log.calls.len == 0

suite "v3.2.0 session options and events":
  test "payload carries permissions, tools, commands and extension options":
    let config = newSessionConfig(
      model = "claude-sonnet-4.5",
      workingDirectory = "/work",
      tools = @[encryptTool(proc(params: JsonNode; invocation: ToolInvocation): string = "")],
      onPermissionRequest = proc(req: PermissionRequest): PermissionResult =
        PermissionResult(kind: prkApproveOnce),
      onElicitationRequest = proc(ctx: ElicitationContext): ElicitationResult =
        ElicitationResult(action: "decline"),
      commands = @[CommandDefinition(name: "deploy", description: "Deploy")],
      extensionSources = some(ExtensionSources(plugins: some(false))),
      extensionPaths = some(newSeq[string]()),
      mcpServersJson = """{"github": {"type": "http", "url": "https://example.com/mcp", "tools": ["*"]}}""",
      mcpServerOptions = {"github": McpServerOptions(deferTools: mdtNever)}.toTable,
    )
    let payload = groupSessionParams(buildSessionParams(config), isResume = false)
    check payload["workingDirectory"].getStr() == "/work"
    check payload["permissions"]["request"].getBool()
    check payload["tools"]["definitions"][0]["hasHandler"].getBool()
    check payload["interaction"]["requestElicitation"].getBool()
    check payload["interaction"]["commands"] == %*[{"name": "deploy", "description": "Deploy"}]
    check payload["extensionSources"] == %*{"plugins": false}
    check payload["extensionPaths"] == newJArray()
    check payload["mcp"]["servers"]["github"]["deferTools"].getStr() == "never"
    let plain = groupSessionParams(buildSessionParams(newSessionConfig()), isResume = true)
    check not plain.hasKey("extensionSources")
    check not plain.hasKey("extensionPaths")
    check not plain.hasKey("permissions")

  test "events expose their type and occurredAt":
    let log = RpcLog()
    let sess = mockSession(newSessionConfig(), log)
    var received: seq[SessionEvent]
    sess.on("tool.execution_progress", proc(e: SessionEvent) = received.add(e))
    var notification = sessionEvent("tool.execution_progress",
      %*{"toolCallId": "call-1", "progressMessage": "encrypting"})
    notification["event"]["occurredAt"] = %"2026-11-25T10:00:00Z"
    sess.handleNotification("session.event", notification)
    check received.len == 1
    check received[0].kind == sekUnknown
    check received[0].eventType == "tool.execution_progress"
    check received[0].occurredAt == "2026-11-25T10:00:00Z"
    check parseToolExecutionProgressData(received[0].data).progressMessage == "encrypting"

  test "sendAndWait waits for session.idle":
    let log = RpcLog()
    let sess = mockSession(newSessionConfig(), log)
    let reply = sess.sendAndWait(newMessageOptions("Hi"))
    check log.calls[0].meth == "session.send"
    sess.handleNotification("session.event",
      sessionEvent("assistant.message", %*{"content": "Hello!"}))
    check not reply.finished
    sess.handleNotification("session.event", sessionEvent("session.idle", newJObject()))
    let res = waitFor reply
    check res.message == "Hello!"
    check res.rawEvents.len == 2

suite "Host policy pre-check":
  test "the session callback answers and a missing one is -32600":
    let log = RpcLog()
    let sess = mockSession(newSessionConfig(hostPolicyPreCheck = some(HostPolicyPreCheckOptions(
      policyRevision: 7,
      onRequest: proc(req: HostPolicyPreCheckRequest): HostPolicyPreCheckResult =
        HostPolicyPreCheckResult(decision: hpdApprove, policyRevision: req.policyRevision),
    ))), log)
    let answer = sess.handleHostPolicyPreCheck(%*{
      "sessionId": "s1", "requestId": "hp1", "permissionRequest": {"kind": "read"},
      "promptRequest": {}, "policyRevision": 7,
    })
    check answer == %*{"decision": "approve", "policyRevision": 7}
    let plain = mockSession(newSessionConfig(), log)
    try:
      discard plain.handleHostPolicyPreCheck(%*{"sessionId": "s1"})
      check false
    except CopilotRpcError as e:
      check e.code == -32600
      check e.msg == "Host policy pre-check owner is unavailable"

  test "getCapabilities then configure only when the runtime supports it":
    for supported in [true, false]:
      let log = RpcLog()
      let caps = if supported: %*{"assistedApproval": true, "bypassPermissions": false,
                                  "hostPolicyPreCheck": true}
                 else: %*{"assistedApproval": true, "bypassPermissions": false}
      let sess = newCopilotSession("s1", newSessionConfig(hostPolicyPreCheck = some(
        HostPolicyPreCheckOptions(policyRevision: 3,
          onRequest: proc(req: HostPolicyPreCheckRequest): HostPolicyPreCheckResult =
            HostPolicyPreCheckResult(decision: hpdDefer, policyRevision: 3)))),
        proc(m: string; p: JsonNode): Future[JsonNode] =
          log.calls.add((meth: m, params: p))
          let f = newFuture[JsonNode]("mock")
          f.complete(if m == "session.permissions.getCapabilities": caps
                     else: %*{"success": true})
          f,
        proc(m: string; p: JsonNode) = discard)
      waitFor sess.configureHostPolicyPreCheck()
      check log.calls[0].meth == "session.permissions.getCapabilities"
      check log.calls[0].params == %*{"sessionId": "s1"}
      if supported:
        check log.calls.len == 2
        check log.calls[1].meth == "session.permissions.configure"
        check log.calls[1].params == %*{"hostPolicyPreCheck": {"enabled": true,
                                        "policyRevision": 3}, "sessionId": "s1"}
      else:
        check log.calls.len == 1

suite "Client over an attached transport":
  test "creates a session, routes its tool calls and answers hostPolicy.preCheck":
    let client = newCopilotClient()
    let wire = newStringStream()
    client.attachTransport(wire)
    let created = client.createSession(newSessionConfig(
      tools = @[encryptTool(proc(params: JsonNode; invocation: ToolInvocation): string =
        "HELLO")],
      onPermissionRequest = proc(req: PermissionRequest): PermissionResult =
        PermissionResult(kind: prkApproveOnce),
    ))
    let create = framedMessages(wire.data)[^1]
    check create["method"].getStr() == "session.create"
    check create["params"]["permissions"]["request"].getBool()
    check create["params"]["tools"]["definitions"][0]["hasHandler"].getBool()
    client.processMessage(%*{"jsonrpc": "2.0", "id": create["id"],
                             "result": {"sessionId": "s1"}})
    let session = waitFor created
    check session.sessionId == "s1"

    client.processMessage(%*{"jsonrpc": "2.0", "method": "session.event",
      "params": sessionEvent("external_tool.requested", toolRequested("r1"))})
    let answer = framedMessages(wire.data)[^1]
    check answer["method"].getStr() == "session.tools.handlePendingToolCall"
    check answer["params"] == %*{"sessionId": "s1", "requestId": "r1", "result": "HELLO"}

    client.processMessage(%*{"jsonrpc": "2.0", "id": 41, "method": "hostPolicy.preCheck",
      "params": {"sessionId": "s1", "requestId": "hp1", "permissionRequest": {},
                 "promptRequest": {}, "policyRevision": 1}})
    let reply = framedMessages(wire.data)[^1]
    check reply["id"].getInt() == 41
    check reply["error"]["code"].getInt() == -32600
    check reply["error"]["message"].getStr() == "Host policy pre-check owner is unavailable"

  test "tools registered on the client are declared for new sessions":
    let client = newCopilotClient()
    let wire = newStringStream()
    client.attachTransport(wire)
    waitFor client.defineTool("get_time", "Returns the time", @[],
      proc(params: JsonNode): string = "noon")
    check framedMessages(wire.data).len == 0
    let created = client.createSession(newSessionConfig())
    let create = framedMessages(wire.data)[^1]
    check create["params"]["tools"]["definitions"][0]["name"].getStr() == "get_time"
    check create["params"]["tools"]["definitions"][0]["hasHandler"].getBool()
    client.processMessage(%*{"jsonrpc": "2.0", "id": create["id"],
                             "result": {"sessionId": "s1"}})
    discard waitFor created
    client.processMessage(%*{"jsonrpc": "2.0", "method": "session.event",
      "params": sessionEvent("external_tool.requested", toolRequested("r1", "get_time"))})
    check framedMessages(wire.data)[^1]["params"]["result"].getStr() == "noon"

  test "commands.list and contextBoard.getConsolidationPrompt":
    let client = newCopilotClient()
    let wire = newStringStream()
    client.attachTransport(wire)
    let listing = client.listCommands(includeUnavailable = some(true))
    let list = framedMessages(wire.data)[^1]
    check list["method"].getStr() == "commands.list"
    check list["params"] == %*{"includeUnavailable": true}
    client.processMessage(%*{"jsonrpc": "2.0", "id": list["id"], "result": {
      "commands": [{"name": "compact", "description": "Compact", "kind": "runtime",
                    "allowDuringAgentExecution": false}]}})
    check (waitFor listing)["commands"][0]["name"].getStr() == "compact"

    let prompt = client.getContextBoardConsolidationPrompt()
    let request = framedMessages(wire.data)[^1]
    check request["method"].getStr() == "contextBoard.getConsolidationPrompt"
    check request["params"] == newJObject()
    client.processMessage(%*{"jsonrpc": "2.0", "id": request["id"],
                             "result": {"prompt": "Consolidate the board."}})
    check (waitFor prompt) == "Consolidate the board."

echo "\nAll tests passed."
