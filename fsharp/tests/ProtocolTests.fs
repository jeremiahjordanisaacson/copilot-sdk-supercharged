module CopilotSDK.Supercharged.FSharp.Tests.ProtocolTests

// Protocol 4 event-path dispatch and v3.2 features, exercised through the public API against a
// fake CLI that speaks Content-Length framed JSON-RPC over TCP (CopilotClientOptions.CliUrl).

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.IO
open System.Net
open System.Net.Sockets
open System.Text
open System.Text.Json
open System.Threading
open System.Threading.Tasks
open Xunit
open FsUnit.Xunit
open CopilotSDK.Supercharged.FSharp

/// How the fake CLI answers one request from the SDK.
type FakeReply =
    | Reply of string
    | Fail of int * string

/// A fake Copilot CLI: records every request from the SDK and answers it.
type FakeCli() =
    let listener = new TcpListener(IPAddress.Loopback, 0)
    do listener.Start()
    let port = (listener.LocalEndpoint :?> IPEndPoint).Port
    let received = ResizeArray<string * JsonElement>()
    let receivedLock = obj()
    let responders = ConcurrentDictionary<string, JsonElement -> FakeReply>()
    let serverRequests = ConcurrentDictionary<int, TaskCompletionSource<JsonElement>>()
    let writeLock = obj()
    let mutable nextId = 1000
    let mutable stream : NetworkStream = null
    let connected = new ManualResetEventSlim(false)

    let defaultReply (methodName: string) (parameters: JsonElement) =
        match methodName with
        | "ping" -> Reply """{"message":"pong","protocolVersion":4}"""
        | "session.create"
        | "session.resume" ->
            Reply (sprintf """{"sessionId":%s}""" (parameters.GetProperty("sessionId").GetRawText()))
        | "session.permissions.getCapabilities" -> Reply """{"assistedApproval":false,"bypassPermissions":false}"""
        | "session.tools.handlePendingToolCall"
        | "session.permissions.handlePendingPermissionRequest"
        | "session.ui.handlePendingElicitation"
        | "session.commands.handlePendingCommand"
        | "session.permissions.configure" -> Reply """{"success":true}"""
        | _ -> Reply "{}"

    let write (json: string) =
        let body = Encoding.UTF8.GetBytes(json)
        let header = Encoding.ASCII.GetBytes(sprintf "Content-Length: %d\r\n\r\n" body.Length)
        lock writeLock (fun () ->
            stream.Write(header, 0, header.Length)
            stream.Write(body, 0, body.Length)
            stream.Flush())

    let readExactly (s: Stream) (count: int) =
        let buffer = Array.zeroCreate<byte> count
        let mutable filled = 0
        while filled < count do
            let n = s.Read(buffer, filled, count - filled)
            if n <= 0 then raise (EndOfStreamException())
            filled <- filled + n
        buffer

    let readHeaderLine (s: Stream) =
        let bytes = ResizeArray<byte>()
        let mutable reading = true
        while reading do
            let b = s.ReadByte()
            if b < 0 then raise (EndOfStreamException())
            elif b = int '\n' then reading <- false
            elif b <> int '\r' then bytes.Add(byte b)
        Encoding.ASCII.GetString(bytes.ToArray())

    let handle (json: string) =
        let root = JsonDocument.Parse(json).RootElement.Clone()
        let hasMethod, methodElem = root.TryGetProperty("method")
        let hasId, idElem = root.TryGetProperty("id")
        if hasMethod then
            let methodName = methodElem.GetString()
            let parameters =
                match root.TryGetProperty("params") with
                | true, p -> p
                | _ -> JsonDocument.Parse("{}").RootElement.Clone()
            lock receivedLock (fun () -> received.Add((methodName, parameters)))
            if hasId then
                let reply =
                    match responders.TryGetValue(methodName) with
                    | true, responder -> responder parameters
                    | _ -> defaultReply methodName parameters
                match reply with
                | Reply result ->
                    write (sprintf """{"jsonrpc":"2.0","id":%s,"result":%s}""" (idElem.GetRawText()) result)
                | Fail (code, message) ->
                    write (
                        sprintf
                            """{"jsonrpc":"2.0","id":%s,"error":{"code":%d,"message":%s}}"""
                            (idElem.GetRawText())
                            code
                            (JsonSerializer.Serialize(message)))
        elif hasId then
            match serverRequests.TryRemove(idElem.GetInt32()) with
            | true, tcs -> tcs.TrySetResult(root) |> ignore
            | _ -> ()

    let serve () =
        try
            let client = listener.AcceptTcpClient()
            stream <- client.GetStream()
            connected.Set()
            while true do
                let mutable contentLength = -1
                let mutable inHeaders = true
                while inHeaders do
                    let line = readHeaderLine stream
                    if line.Length = 0 then
                        if contentLength >= 0 then inHeaders <- false
                    elif line.StartsWith("Content-Length:", StringComparison.OrdinalIgnoreCase) then
                        contentLength <- Int32.Parse(line.Substring(15).Trim())
                let body = readExactly stream contentLength
                handle (Encoding.UTF8.GetString(body))
        with _ -> ()

    do Task.Run(serve) |> ignore

    member _.Port = port

    /// Answer `methodName` with a custom reply.
    member _.SetResponder(methodName: string, responder: JsonElement -> FakeReply) =
        responders.[methodName] <- responder

    /// Every request or notification received for `methodName` so far (params).
    member _.Received(methodName: string) : JsonElement list =
        lock receivedLock (fun () ->
            received |> Seq.filter (fun (m, _) -> m = methodName) |> Seq.map snd |> Seq.toList)

    /// Wait until `count` messages for `methodName` arrived; returns their params.
    member this.WaitFor(methodName: string, ?count: int, ?timeoutMs: int) : JsonElement list =
        let count = defaultArg count 1
        let deadline = DateTime.UtcNow.AddMilliseconds(float (defaultArg timeoutMs 10000))
        let mutable result = this.Received(methodName)
        while result.Length < count && DateTime.UtcNow < deadline do
            Thread.Sleep(20)
            result <- this.Received(methodName)
        if result.Length < count then
            failwithf "Timed out waiting for %d %s message(s); got %d" count methodName result.Length
        result

    /// Send a notification to the SDK.
    member _.Notify(methodName: string, parametersJson: string) =
        connected.Wait(10000) |> ignore
        write (sprintf """{"jsonrpc":"2.0","method":"%s","params":%s}""" methodName parametersJson)

    /// Broadcast a session event (`session.event` with `{ sessionId, event }`).
    member this.SendEvent(sessionId: string, eventType: string, dataJson: string, ?extraEnvelopeJson: string) =
        let extra =
            match extraEnvelopeJson with
            | Some e -> "," + e
            | None -> ""
        this.Notify(
            "session.event",
            sprintf
                """{"sessionId":"%s","event":{"type":"%s","data":%s,"id":"%s","timestamp":"2026-11-25T00:00:00.000Z","parentId":null%s}}"""
                sessionId
                eventType
                dataJson
                (Guid.NewGuid().ToString())
                extra)

    /// Send a server-to-client request and wait for the SDK's response message.
    member _.Request(methodName: string, parametersJson: string) : JsonElement =
        connected.Wait(10000) |> ignore
        let id = Interlocked.Increment(&nextId)
        let tcs = TaskCompletionSource<JsonElement>(TaskCreationOptions.RunContinuationsAsynchronously)
        serverRequests.[id] <- tcs
        write (sprintf """{"jsonrpc":"2.0","id":%d,"method":"%s","params":%s}""" id methodName parametersJson)
        if not (tcs.Task.Wait(10000)) then failwithf "No response to %s" methodName
        tcs.Task.Result

    interface IDisposable with
        member _.Dispose() =
            try listener.Stop() with _ -> ()
            try (if not (isNull stream) then stream.Dispose()) with _ -> ()

let private startClient (fake: FakeCli) =
    let client =
        CopilotClient.create { CopilotClientOptions.defaults with CliUrl = Some (sprintf "127.0.0.1:%d" fake.Port) }
    client.StartAsync() |> Async.RunSynchronously
    client

let private createSession (client: CopilotClient) (config: SessionConfig) =
    client.CreateSessionAsync(config) |> Async.RunSynchronously

let private str (element: JsonElement) (name: string) = element.GetProperty(name).GetString()

let private encryptSchema =
    JsonDocument
        .Parse("""{"type":"object","properties":{"input":{"type":"string"}},"required":["input"]}""")
        .RootElement.Clone()

let private encryptTool (handler: ToolInvocation -> Async<obj>) =
    DefineTool.create "encrypt_string" "Encrypts a string" (Some encryptSchema) handler

let private toolRequested (requestId: string) (toolName: string) =
    sprintf
        """{"requestId":"%s","sessionId":"s","toolCallId":"call-1","toolName":"%s","arguments":{"input":"Hello"}}"""
        requestId
        toolName

let private noMessages (fake: FakeCli) (methodName: string) =
    Thread.Sleep(400)
    fake.Received(methodName) |> should be Empty

// ---------------------------------------------------------------------------
// A1: custom tools
// ---------------------------------------------------------------------------

[<Fact>]
let ``create payload declares tools with hasHandler and permissions.request`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let tool = encryptTool (fun _ -> async { return box "x" })
    createSession client { SessionConfig.defaults with Tools = Some [ tool ] } |> ignore
    let create = fake.WaitFor("session.create") |> List.head
    let definition = create.GetProperty("tools").GetProperty("definitions").[0]
    str definition "name" |> should equal "encrypt_string"
    definition.GetProperty("hasHandler").GetBoolean() |> should equal true
    create.GetProperty("permissions").GetProperty("request").GetBoolean() |> should equal true
    // The session id is chosen by the client so the session is routed before the answer.
    (str create "sessionId").Length |> should be (greaterThan 0)

[<Fact>]
let ``external_tool.requested runs the handler and answers handlePendingToolCall`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let mutable seen : ToolInvocation option = None
    let tool =
        encryptTool (fun invocation -> async {
            seen <- Some invocation
            let input = invocation.Arguments.Value.GetProperty("input").GetString()
            return box (input.ToUpperInvariant()) })
    let session = createSession client { SessionConfig.defaults with Tools = Some [ tool ] }
    fake.SendEvent(session.SessionId, "external_tool.requested", toolRequested "req-1" "encrypt_string")
    let answer = fake.WaitFor("session.tools.handlePendingToolCall") |> List.head
    str answer "sessionId" |> should equal session.SessionId
    str answer "requestId" |> should equal "req-1"
    str answer "result" |> should equal "HELLO"
    seen.Value.ToolCallId |> should equal "call-1"
    seen.Value.RequestId |> should equal (Some "req-1")

[<Fact>]
let ``a ToolResultObject result is sent as an object without unset fields`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let tool = encryptTool (fun _ -> async { return box (ToolResultObject.success "done") })
    let session = createSession client { SessionConfig.defaults with Tools = Some [ tool ] }
    fake.SendEvent(session.SessionId, "external_tool.requested", toolRequested "req-1" "encrypt_string")
    let result = (fake.WaitFor("session.tools.handlePendingToolCall") |> List.head).GetProperty("result")
    str result "textResultForLlm" |> should equal "done"
    str result "resultType" |> should equal "success"
    result.TryGetProperty("error") |> fst |> should equal false

[<Fact>]
let ``a throwing tool handler answers with error`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let tool = encryptTool (fun _ -> async { return failwith "boom" })
    let session = createSession client { SessionConfig.defaults with Tools = Some [ tool ] }
    fake.SendEvent(session.SessionId, "external_tool.requested", toolRequested "req-1" "encrypt_string")
    let answer = fake.WaitFor("session.tools.handlePendingToolCall") |> List.head
    str answer "error" |> should equal "boom"
    answer.TryGetProperty("result") |> fst |> should equal false

[<Fact>]
let ``tools this session does not own, and hasHandler false, are never answered`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let tool = encryptTool (fun _ -> async { return box "x" })
    let session = createSession client { SessionConfig.defaults with Tools = Some [ tool ] }
    fake.SendEvent(session.SessionId, "external_tool.requested", toolRequested "req-1" "someone_elses_tool")
    fake.SendEvent(
        session.SessionId,
        "external_tool.requested",
        """{"requestId":"req-2","toolCallId":"c","toolName":"encrypt_string","arguments":{},"hasHandler":false}""")
    noMessages fake "session.tools.handlePendingToolCall"

[<Fact>]
let ``external_tool.completed before the answer's response and success false do not break the answer`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let mutable sessionId = ""
    fake.SetResponder(
        "session.tools.handlePendingToolCall",
        fun parameters ->
            // The runtime settles the call before it answers the RPC; another connection won.
            fake.SendEvent(sessionId, "external_tool.completed", sprintf """{"requestId":"%s"}""" (str parameters "requestId"))
            Reply """{"success":false}""")
    let tool = encryptTool (fun _ -> async { return box "HELLO" })
    let session = createSession client { SessionConfig.defaults with Tools = Some [ tool ] }
    sessionId <- session.SessionId
    fake.SendEvent(session.SessionId, "external_tool.requested", toolRequested "req-1" "encrypt_string")
    fake.WaitFor("session.tools.handlePendingToolCall") |> ignore
    Thread.Sleep(400)
    // Exactly one answer: no error retry, and the duplicate event did not run the tool again.
    let answers = fake.Received("session.tools.handlePendingToolCall")
    answers.Length |> should equal 1
    str answers.Head "result" |> should equal "HELLO"

[<Fact>]
let ``external_tool.completed for a running call stops it from being answered`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let release = new ManualResetEventSlim(false)
    let tool =
        encryptTool (fun _ -> async {
            release.Wait(5000) |> ignore
            return box "late" })
    let session = createSession client { SessionConfig.defaults with Tools = Some [ tool ] }
    fake.SendEvent(session.SessionId, "external_tool.requested", toolRequested "req-1" "encrypt_string")
    Thread.Sleep(200)
    fake.SendEvent(session.SessionId, "external_tool.completed", """{"requestId":"req-1"}""")
    Thread.Sleep(200)
    release.Set()
    noMessages fake "session.tools.handlePendingToolCall"

// ---------------------------------------------------------------------------
// B1: tool progress
// ---------------------------------------------------------------------------

[<Fact>]
let ``ReportProgressAsync sends reportProgress and a failing report does not fail the tool`` () =
    use fake = new FakeCli()
    use client = startClient fake
    fake.SetResponder("session.tools.reportProgress", fun _ -> Fail (-32601, "Unhandled method session.tools.reportProgress"))
    let mutable retained : ToolInvocation option = None
    let tool =
        encryptTool (fun invocation -> async {
            retained <- Some invocation
            do! invocation.ReportProgressAsync "encrypting"
            return box "HELLO" })
    let session = createSession client { SessionConfig.defaults with Tools = Some [ tool ] }
    fake.SendEvent(session.SessionId, "external_tool.requested", toolRequested "req-9" "encrypt_string")
    let answer = fake.WaitFor("session.tools.handlePendingToolCall") |> List.head
    str answer "result" |> should equal "HELLO"
    let progress = fake.Received("session.tools.reportProgress") |> List.exactlyOne
    str progress "sessionId" |> should equal session.SessionId
    str progress "requestId" |> should equal "req-9"
    str progress "message" |> should equal "encrypting"
    // After the handler returned, a retained invocation reports nothing.
    retained.Value.ReportProgressAsync "too late" |> Async.RunSynchronously
    Thread.Sleep(200)
    fake.Received("session.tools.reportProgress").Length |> should equal 1
    // An invocation the SDK did not create does nothing either.
    { retained.Value with ToolName = "copy" }.ReportProgressAsync "copy" |> Async.RunSynchronously
    { retained.Value with ToolName = "copy" }.RequestId |> should equal None

[<Fact>]
let ``tool.execution_progress events are typed`` () =
    let data = JsonDocument.Parse("""{"toolCallId":"call-1","progressMessage":"encrypting"}""").RootElement.Clone()
    match SessionEvent.parse "tool.execution_progress" (Some data) with
    | ToolExecutionProgress progress ->
        progress.ToolCallId |> should equal "call-1"
        progress.ProgressMessage |> should equal "encrypting"
    | other -> failwithf "Expected ToolExecutionProgress but got %A" other

// ---------------------------------------------------------------------------
// A2: permissions
// ---------------------------------------------------------------------------

let private permissionRequested (requestId: string) (extra: string) =
    sprintf
        """{"requestId":"%s","permissionRequest":{"kind":"custom-tool","toolCallId":"call-1","toolName":"encrypt_string","args":{"input":"Hello"}}%s}"""
        requestId
        extra

[<Fact>]
let ``permission.requested calls the handler and answers with the protocol 4 kind`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let mutable seen : PermissionRequest option = None
    let handler : PermissionRequestHandler =
        fun request -> async {
            seen <- Some request
            return { Kind = ApproveOnce; UpdraftMessage = None; DecisionContext = None } }
    let session = createSession client { SessionConfig.defaults with OnPermissionRequest = handler }
    fake.SendEvent(session.SessionId, "permission.requested", permissionRequested "perm-1" "")
    let answer = fake.WaitFor("session.permissions.handlePendingPermissionRequest") |> List.head
    str answer "sessionId" |> should equal session.SessionId
    str answer "requestId" |> should equal "perm-1"
    str (answer.GetProperty("result")) "kind" |> should equal "approve-once"
    seen.Value.ToolName |> should equal "encrypt_string"
    PermissionRequest.tryGetKind seen.Value |> should equal (Some "custom-tool")

[<Fact>]
let ``a rejection is sent as reject with its feedback`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let handler : PermissionRequestHandler =
        fun _ -> async { return { Kind = Reject; UpdraftMessage = Some "not today"; DecisionContext = None } }
    let session = createSession client { SessionConfig.defaults with OnPermissionRequest = handler }
    fake.SendEvent(session.SessionId, "permission.requested", permissionRequested "perm-1" "")
    let result = (fake.WaitFor("session.permissions.handlePendingPermissionRequest") |> List.head).GetProperty("result")
    str result "kind" |> should equal "reject"
    str result "feedback" |> should equal "not today"

[<Fact>]
let ``a throwing permission handler answers user-not-available and NoResult answers nothing`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let failing : PermissionRequestHandler = fun _ -> async { return failwith "boom" }
    let session = createSession client { SessionConfig.defaults with OnPermissionRequest = failing }
    fake.SendEvent(session.SessionId, "permission.requested", permissionRequested "perm-1" "")
    let result = (fake.WaitFor("session.permissions.handlePendingPermissionRequest") |> List.head).GetProperty("result")
    str result "kind" |> should equal "user-not-available"

    use fake2 = new FakeCli()
    use client2 = startClient fake2
    let silent : PermissionRequestHandler =
        fun _ -> async { return { Kind = NoResult; UpdraftMessage = None; DecisionContext = None } }
    let session2 = createSession client2 { SessionConfig.defaults with OnPermissionRequest = silent }
    fake2.SendEvent(session2.SessionId, "permission.requested", permissionRequested "perm-2" "")
    noMessages fake2 "session.permissions.handlePendingPermissionRequest"

[<Fact>]
let ``permission requests resolved by a hook are not answered`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let session = createSession client SessionConfig.defaults
    fake.SendEvent(session.SessionId, "permission.requested", permissionRequested "perm-1" ""","resolvedByHook":true""")
    noMessages fake "session.permissions.handlePendingPermissionRequest"

// ---------------------------------------------------------------------------
// A3: elicitation and slash commands
// ---------------------------------------------------------------------------

[<Fact>]
let ``elicitation.requested answers handlePendingElicitation, or cancel when the handler fails`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let mutable seen : ElicitationContext option = None
    let handler : ElicitationHandler =
        fun context -> async {
            seen <- Some context
            if context.Message = "fail" then failwith "boom"
            return { Action = "accept"; Content = Some (dict [ "name", box "Mona" ]) } }
    let session = createSession client { SessionConfig.defaults with OnElicitationRequest = Some handler }
    let create = fake.WaitFor("session.create") |> List.head
    create.GetProperty("interaction").GetProperty("requestElicitation").GetBoolean() |> should equal true
    fake.SendEvent(
        session.SessionId,
        "elicitation.requested",
        """{"requestId":"el-1","message":"Your name?","mode":"form","requestedSchema":{"type":"object","properties":{"name":{"type":"string"}}}}""")
    let answer = fake.WaitFor("session.ui.handlePendingElicitation") |> List.head
    str answer "requestId" |> should equal "el-1"
    str (answer.GetProperty("result")) "action" |> should equal "accept"
    str (answer.GetProperty("result").GetProperty("content")) "name" |> should equal "Mona"
    seen.Value.Mode |> should equal (Some "form")
    seen.Value.RequestedSchema.Value.ContainsKey("properties") |> should equal true
    fake.SendEvent(session.SessionId, "elicitation.requested", """{"requestId":"el-2","message":"fail"}""")
    let failed = fake.WaitFor("session.ui.handlePendingElicitation", 2) |> List.last
    str failed "requestId" |> should equal "el-2"
    str (failed.GetProperty("result")) "action" |> should equal "cancel"

[<Fact>]
let ``command.execute runs the command handler and answers handlePendingCommand`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let mutable seen : CommandContext option = None
    let config =
        { SessionConfig.defaults with
            Commands = Some [ { Name = "deploy"; Description = Some "Deploy"; ArgsSchema = None } ]
            OnCommand =
                Some (fun context -> async {
                    seen <- Some context
                    if context.Args = "fail" then failwith "deploy failed" }) }
    let session = createSession client config
    let create = fake.WaitFor("session.create") |> List.head
    str (create.GetProperty("interaction").GetProperty("commands").[0]) "name" |> should equal "deploy"
    fake.SendEvent(
        session.SessionId,
        "command.execute",
        """{"requestId":"cmd-1","command":"/deploy prod","commandName":"deploy","args":"prod"}""")
    let ok = fake.WaitFor("session.commands.handlePendingCommand") |> List.head
    str ok "requestId" |> should equal "cmd-1"
    ok.TryGetProperty("error") |> fst |> should equal false
    seen.Value.Args |> should equal "prod"
    fake.SendEvent(
        session.SessionId,
        "command.execute",
        """{"requestId":"cmd-2","command":"/deploy fail","commandName":"deploy","args":"fail"}""")
    str (fake.WaitFor("session.commands.handlePendingCommand", 2) |> List.last) "error" |> should equal "deploy failed"
    fake.SendEvent(
        session.SessionId,
        "command.execute",
        """{"requestId":"cmd-3","command":"/nope","commandName":"nope","args":""}""")
    str (fake.WaitFor("session.commands.handlePendingCommand", 3) |> List.last) "error"
    |> should equal "Unknown command: nope"

// ---------------------------------------------------------------------------
// B2 / B3: MCP deferTools, extension sources and paths
// ---------------------------------------------------------------------------

[<Fact>]
let ``mcp.oauth_required asks the MCP auth handler and answers handlePendingRequest`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let handler : McpAuthRequestHandler =
        fun data -> async {
            let server = data.Value.GetProperty("serverName").GetString()
            return (if server = "declined" then "" else "token-123") }
    let session = createSession client { SessionConfig.defaults with OnMcpAuthRequest = Some handler }
    let interest = fake.WaitFor("session.eventLog.registerInterest") |> List.head
    str interest "eventType" |> should equal "mcp.oauth_required"
    fake.SendEvent(
        session.SessionId,
        "mcp.oauth_required",
        """{"requestId":"oauth-1","serverName":"github","serverUrl":"https://mcp.example.com","reason":"initial"}""")
    let answer = fake.WaitFor("session.mcp.oauth.handlePendingRequest") |> List.head
    str answer "requestId" |> should equal "oauth-1"
    str (answer.GetProperty("result")) "kind" |> should equal "token"
    str (answer.GetProperty("result")) "accessToken" |> should equal "token-123"
    fake.SendEvent(
        session.SessionId,
        "mcp.oauth_required",
        """{"requestId":"oauth-2","serverName":"declined","serverUrl":"https://mcp.example.com","reason":"initial"}""")
    let declined = fake.WaitFor("session.mcp.oauth.handlePendingRequest", 2) |> List.last
    str (declined.GetProperty("result")) "kind" |> should equal "cancelled"

[<Fact>]
let ``extensionSources sends only set keys and extensionPaths is sent even when empty`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let session =
        createSession
            client
            { SessionConfig.defaults with
                ExtensionSources = Some { ExtensionSources.empty with Plugins = Some false }
                ExtensionPaths = Some [ "./ext/extension.mjs" ] }
    let create = fake.WaitFor("session.create") |> List.head
    create.GetProperty("extensionSources").GetRawText() |> should equal """{"plugins":false}"""
    create.GetProperty("extensionPaths").[0].GetString() |> should equal "./ext/extension.mjs"
    client.ResumeSessionAsync({ ResumeSessionConfig.create session.SessionId with ExtensionPaths = Some [] })
    |> Async.RunSynchronously
    |> ignore
    let resume = fake.WaitFor("session.resume") |> List.head
    resume.GetProperty("extensionPaths").GetArrayLength() |> should equal 0
    resume.TryGetProperty("extensionSources") |> fst |> should equal false

[<Fact>]
let ``MCP server records are sent with camelCase keys and deferTools`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let local : MCPStdioServerConfig =
        { Tools = Some [ "*" ]; Type = Some "local"; Timeout = None; Command = "npx"; Args = Some [ "server" ]; Env = None; Cwd = None }
    let remote : MCPHttpServerConfig =
        { Tools = None; Type = "http"; Timeout = Some 5000; Url = "https://mcp.example.com"; Headers = None }
    let servers =
        dict [ "local", box (MCPStdioServerConfig.withDeferTools McpDeferTools.Never local)
               "remote", box (MCPHttpServerConfig.withDeferTools McpDeferTools.Auto remote)
               "plain", box local ]
    createSession client { SessionConfig.defaults with McpServers = Some servers } |> ignore
    let mcp = (fake.WaitFor("session.create") |> List.head).GetProperty("mcp").GetProperty("servers")
    str (mcp.GetProperty("local")) "deferTools" |> should equal "never"
    str (mcp.GetProperty("local")) "command" |> should equal "npx"
    str (mcp.GetProperty("remote")) "deferTools" |> should equal "auto"
    mcp.GetProperty("remote").GetProperty("timeout").GetInt32() |> should equal 5000
    mcp.GetProperty("plain").TryGetProperty("deferTools") |> fst |> should equal false
    mcp.GetProperty("plain").TryGetProperty("cwd") |> fst |> should equal false

// ---------------------------------------------------------------------------
// B4: host policy pre-check
// ---------------------------------------------------------------------------

let private preCheckOptions =
    { PolicyRevision = 7L
      OnRequest =
        fun request -> async {
            return { Decision = HostPolicyPreCheckDecision.Approve; PolicyRevision = request.PolicyRevision } } }

[<Fact>]
let ``host policy pre-check is configured only when the capability is true and answers requests`` () =
    use fake = new FakeCli()
    use client = startClient fake
    fake.SetResponder(
        "session.permissions.getCapabilities",
        fun _ -> Reply """{"assistedApproval":true,"bypassPermissions":true,"hostPolicyPreCheck":true}""")
    let session = createSession client { SessionConfig.defaults with HostPolicyPreCheck = Some preCheckOptions }
    let create = fake.WaitFor("session.create") |> List.head
    create.TryGetProperty("hostPolicyPreCheck") |> fst |> should equal false
    let configure = fake.WaitFor("session.permissions.configure") |> List.head
    str configure "sessionId" |> should equal session.SessionId
    configure.GetProperty("hostPolicyPreCheck").GetRawText() |> should equal """{"enabled":true,"policyRevision":7}"""
    let response =
        fake.Request(
            "hostPolicy.preCheck",
            sprintf
                """{"sessionId":"%s","requestId":"p-1","permissionRequest":{"kind":"read"},"promptRequest":{"kind":"read"},"policyRevision":7}"""
                session.SessionId)
    let result = response.GetProperty("result")
    str result "decision" |> should equal "approve"
    result.GetProperty("policyRevision").GetInt64() |> should equal 7L

[<Fact>]
let ``host policy pre-check is not configured when the capability is missing`` () =
    use fake = new FakeCli()
    use client = startClient fake
    createSession client { SessionConfig.defaults with HostPolicyPreCheck = Some preCheckOptions } |> ignore
    fake.WaitFor("session.permissions.getCapabilities") |> ignore
    noMessages fake "session.permissions.configure"

[<Fact>]
let ``host policy pre-check without an owner fails with -32600`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let session = createSession client SessionConfig.defaults
    for sessionId in [ "unknown-session"; session.SessionId ] do
        let response =
            fake.Request(
                "hostPolicy.preCheck",
                sprintf
                    """{"sessionId":"%s","requestId":"p-1","permissionRequest":{},"promptRequest":{},"policyRevision":1}"""
                    sessionId)
        let error = response.GetProperty("error")
        error.GetProperty("code").GetInt32() |> should equal -32600
        str error "message" |> should equal "Host policy pre-check owner is unavailable"

// ---------------------------------------------------------------------------
// B5 / B6 / B7: commands.list, context board prompt, occurredAt
// ---------------------------------------------------------------------------

[<Fact>]
let ``ListCommandsAsync sends includeUnavailable and parses the catalog`` () =
    use fake = new FakeCli()
    use client = startClient fake
    fake.SetResponder(
        "commands.list",
        fun _ ->
            Reply
                """{"commands":[{"name":"model","description":"Pick a model","kind":"builtin","allowDuringAgentExecution":false,"aliases":["m"],"input":{"hint":"<model>","required":true}}]}""")
    let catalog = client.ListCommandsAsync(includeUnavailable = true) |> Async.RunSynchronously
    let parameters = fake.WaitFor("commands.list") |> List.head
    parameters.GetRawText() |> should equal """{"includeUnavailable":true}"""
    let command = catalog.Commands |> List.exactlyOne
    command.Name |> should equal "model"
    command.Kind |> should equal "builtin"
    command.Aliases |> should equal (Some [ "m" ])
    command.Input.Value.Required |> should equal (Some true)
    client.ListCommandsAsync() |> Async.RunSynchronously |> ignore
    (fake.WaitFor("commands.list", 2) |> List.last).GetRawText() |> should equal "{}"

[<Fact>]
let ``GetContextBoardConsolidationPromptAsync returns the prompt`` () =
    use fake = new FakeCli()
    use client = startClient fake
    fake.SetResponder("contextBoard.getConsolidationPrompt", fun _ -> Reply """{"prompt":"Consolidate the board."}""")
    client.GetContextBoardConsolidationPromptAsync() |> Async.RunSynchronously |> should equal "Consolidate the board."

[<Fact>]
let ``occurredAt is parsed from the event envelope`` () =
    let json =
        JsonDocument
            .Parse("""{"id":"e1","timestamp":"2026-11-25T10:00:01Z","occurredAt":"2026-11-25T10:00:00Z","parentId":null,"type":"session.idle","data":{}}""")
            .RootElement.Clone()
    let envelope = SessionEventEnvelope.parse json
    envelope.Id |> should equal "e1"
    envelope.OccurredAt |> should equal (Some "2026-11-25T10:00:00Z")
    envelope.Event |> should equal SessionIdle
    let plain =
        SessionEventEnvelope.parse (JsonDocument.Parse("""{"id":"e2","timestamp":"t","type":"session.idle"}""").RootElement.Clone())
    plain.OccurredAt |> should equal None

[<Fact>]
let ``live session.event notifications reach On and OnEnvelope`` () =
    use fake = new FakeCli()
    use client = startClient fake
    let session = createSession client SessionConfig.defaults
    let received = new BlockingCollection<SessionEventEnvelope>()
    use _ = session.OnEnvelope(fun envelope -> received.Add(envelope))
    let messages = ConcurrentQueue<string>()
    use _ = session.On(function
        | AssistantMessage data -> messages.Enqueue(data.Content)
        | _ -> ())
    fake.SendEvent(session.SessionId, "assistant.message", """{"content":"hi","messageId":"m1"}""", "\"occurredAt\":\"2026-11-25T09:59:59Z\"")
    let mutable envelope = Unchecked.defaultof<SessionEventEnvelope>
    received.TryTake(&envelope, 10000) |> should equal true
    envelope.OccurredAt |> should equal (Some "2026-11-25T09:59:59Z")
    messages.ToArray() |> should equal [| "hi" |]
