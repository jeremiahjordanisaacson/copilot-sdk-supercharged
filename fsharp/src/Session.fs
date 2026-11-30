namespace CopilotSDK.Supercharged.FSharp

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Text.Json
open System.Threading
open System.Threading.Tasks

/// A Copilot conversation session.
///
/// Sessions are created via CopilotClient.createSession or resumed via
/// CopilotClient.resumeSession. They manage event subscriptions, tool
/// registration, and message exchange with the assistant.
///
/// Under SDK protocol 4 the runtime broadcasts custom tool calls, permission
/// prompts, elicitations, slash commands and MCP OAuth requests as session
/// events (`external_tool.requested`, `permission.requested`,
/// `elicitation.requested`, `command.execute`, `mcp.oauth_required`). The
/// session runs the matching handler off the transport's read loop and answers
/// with the corresponding session RPC.
type CopilotSession internal (sessionId: string, rpc: JsonRpcTransport, initialWorkspacePath: string option) =

    let eventHandlers = ResizeArray<SessionEvent -> unit>()
    let envelopeHandlers = ResizeArray<SessionEventEnvelope -> unit>()
    let handlersLock = obj()
    let toolHandlers = ConcurrentDictionary<string, ToolHandler>()
    let mutable workspacePath = initialWorkspacePath
    let mutable subagentStartHook : SubagentStartHandler option = None
    let mutable subagentStopHook : SubagentStopHandler option = None
    let mutable shellAuthenticationHandler : ShellAuthenticationHandler option = None
    let mutable storeMemoryHandler : StoreMemoryHandler option = None
    let mutable userInputHandler : UserInputHandler option = None
    let mutable permissionHandler : PermissionRequestHandler option = None
    let mutable elicitationHandler : ElicitationHandler option = None
    let mutable commandHandler : CommandHandler option = None
    let mutable commandNames : Set<string> = Set.empty
    let mutable mcpAuthHandler : McpAuthRequestHandler option = None
    let mutable hostPolicyPreCheckHandler : HostPolicyPreCheckHandler option = None
    let hostPolicyPreCheckCancellation = new CancellationTokenSource()
    let pendingShellAuthentications =
        System.Collections.Concurrent.ConcurrentDictionary<string, CancellationTokenSource>()
    // External tool requests this session is running, keyed by requestId. An entry is removed
    // (claimed) right before the answer is sent, so a later external_tool.completed for the same
    // request is not mistaken for a cancellation.
    let pendingExternalTools = ConcurrentDictionary<string, CancellationTokenSource>()
    let mutable disconnected = false
    let mutable disconnectCallbacks : (unit -> unit) list = []

    let dispatchEvent (evt: SessionEvent) =
        let handlers =
            lock handlersLock (fun () -> eventHandlers |> Seq.toList)
        for handler in handlers do
            try handler evt
            with _ -> ()

    let dispatchEnvelope (envelope: SessionEventEnvelope) =
        let handlers =
            lock handlersLock (fun () -> envelopeHandlers |> Seq.toList)
        for handler in handlers do
            try handler envelope
            with _ -> ()

    let tryString (elem: JsonElement) (name: string) =
        if elem.ValueKind <> JsonValueKind.Object then None
        else
            match elem.TryGetProperty(name) with
            | true, v when v.ValueKind = JsonValueKind.String -> Some (v.GetString())
            | _ -> None

    let tryBool (elem: JsonElement) (name: string) =
        if elem.ValueKind <> JsonValueKind.Object then None
        else
            match elem.TryGetProperty(name) with
            | true, v when v.ValueKind = JsonValueKind.True -> Some true
            | true, v when v.ValueKind = JsonValueKind.False -> Some false
            | _ -> None

    let tryElement (elem: JsonElement) (name: string) =
        if elem.ValueKind <> JsonValueKind.Object then None
        else
            match elem.TryGetProperty(name) with
            | true, v when v.ValueKind <> JsonValueKind.Null -> Some (v.Clone())
            | _ -> None

    let errorMessage (error: exn) =
        let error =
            match error with
            | :? AggregateException as aggregate when aggregate.InnerExceptions.Count = 1 -> aggregate.InnerException
            | other -> other
        // An empty error reads as no error, so the call would count as a success.
        if String.IsNullOrEmpty error.Message then error.GetType().Name else error.Message

    /// Start fire-and-forget work on the thread pool (never on the read loop) and never let a
    /// failure escape (an exception escaping Async.Start would end the process).
    let startBackground (work: Async<unit>) =
        Async.Start(
            async {
                try
                    do! work
                with _ -> ()
            })

    let sessionPayload (requestId: string) =
        let payload = Dictionary<string, obj>()
        payload.["sessionId"] <- box sessionId
        payload.["requestId"] <- box requestId
        payload

    /// Send a session RPC whose answer may be `{ success: false }` (another connection answered
    /// first, or the request is gone). That is not an error and is not raised.
    let sendAnswer (methodName: string) (payload: Dictionary<string, obj>) =
        rpc.SendRequestAsync<JsonElement>(methodName, payload) |> Async.Ignore

    // ------------------------------------------------------------------
    // Custom tools (external_tool.requested / external_tool.completed)
    // ------------------------------------------------------------------

    let claimExternalTool (requestId: string) (cts: CancellationTokenSource) =
        not disconnected && pendingExternalTools.TryRemove(KeyValuePair(requestId, cts))

    let toWireToolResult (raw: obj) : obj =
        match raw with
        | null -> box ""
        | :? string as text -> box text
        | :? ToolResultObject as result -> box (ToolResultObject.toWire result)
        | :? JsonElement as element when element.ValueKind = JsonValueKind.String -> box (element.GetString())
        | other -> box (JsonSerializer.Serialize(other))

    let sendToolAnswer (requestId: string) (key: string) (value: obj) =
        let payload = sessionPayload requestId
        payload.[key] <- value
        sendAnswer "session.tools.handlePendingToolCall" payload

    let executeToolAndRespond
            (requestId: string)
            (toolName: string)
            (toolCallId: string)
            (arguments: JsonElement option)
            (handler: ToolHandler)
            (cts: CancellationTokenSource) = async {
        try
            let invocation =
                { SessionId = sessionId
                  ToolCallId = toolCallId
                  ToolName = toolName
                  Arguments = arguments }
            let report (message: string) = async {
                if not disconnected then
                    let payload = sessionPayload requestId
                    payload.["message"] <- box message
                    // Progress is best-effort: older runtimes answer method-not-found.
                    try
                        do! sendAnswer "session.tools.reportProgress" payload
                    with _ -> ()
            }
            let state = ToolInvocationState(requestId, report)
            ToolInvocationRegistry.attach invocation state
            let handlerTask =
                Async.StartAsTask(async { return! handler invocation }, cancellationToken = cts.Token)
            let! finished =
                handlerTask.ContinueWith((fun (t: Task<obj>) -> t), TaskScheduler.Default) |> Async.AwaitTask
            // A handler can keep its invocation: reports after it returned do nothing.
            state.Disable()
            let outcome =
                if finished.Status = TaskStatus.RanToCompletion then
                    try
                        Choice1Of2 (toWireToolResult finished.Result)
                    with ex ->
                        Choice2Of2 (errorMessage ex)
                elif finished.IsFaulted then
                    Choice2Of2 (errorMessage finished.Exception)
                else
                    Choice2Of2 "The tool call was cancelled."
            match outcome with
            | Choice1Of2 result ->
                if claimExternalTool requestId cts then
                    try
                        do! sendToolAnswer requestId "result" result
                    with ex ->
                        // The result never reached the runtime, which is still waiting: answer
                        // the call with the delivery failure.
                        if not disconnected then
                            try
                                do! sendToolAnswer requestId "error" (box (errorMessage ex))
                            with _ -> ()
            | Choice2Of2 message ->
                // Answer only a call this session still owns (external_tool.completed or a
                // disconnect stops tracking it).
                if claimExternalTool requestId cts then
                    try
                        do! sendToolAnswer requestId "error" (box message)
                    with ex ->
                        if not disconnected then
                            try
                                do! sendToolAnswer requestId "error" (box (errorMessage ex))
                            with _ -> ()
        finally
            pendingExternalTools.TryRemove(KeyValuePair(requestId, cts)) |> ignore
    }

    let onExternalToolRequested (data: JsonElement) =
        // Another connection may own the tool: never answer for a tool this session lacks.
        if tryBool data "hasHandler" <> Some false then
            match tryString data "requestId", tryString data "toolName" with
            | Some requestId, Some toolName ->
                match toolHandlers.TryGetValue(toolName) with
                | true, handler ->
                    let cts = new CancellationTokenSource()
                    // A requestId already in flight is a duplicate.
                    if pendingExternalTools.TryAdd(requestId, cts) then
                        let toolCallId = tryString data "toolCallId" |> Option.defaultValue ""
                        startBackground (
                            executeToolAndRespond requestId toolName toolCallId (tryElement data "arguments") handler cts)
                | _ -> ()
            | _ -> ()

    let onExternalToolCompleted (data: JsonElement) =
        match tryString data "requestId" with
        | Some requestId ->
            // Still running and not claimed: stop tracking it and cancel the handler. Cancel off
            // the read loop, because cancellation callbacks run synchronously.
            match pendingExternalTools.TryRemove(requestId) with
            | true, cts -> Task.Run(fun () -> try cts.Cancel() with _ -> ()) |> ignore
            | _ -> ()
        | None -> ()

    // ------------------------------------------------------------------
    // Permissions (permission.requested)
    // ------------------------------------------------------------------

    let permissionResultToWire (result: PermissionRequestResult) =
        let wire = Dictionary<string, obj>()
        wire.["kind"] <- box (PermissionResultKind.toWireString result.Kind)
        match result.Kind, result.UpdraftMessage with
        | Reject, Some feedback -> wire.["feedback"] <- box feedback
        | _ -> ()
        wire

    let executePermissionAndRespond (requestId: string) (request: PermissionRequest) (handler: PermissionRequestHandler) = async {
        let sendResult (result: Dictionary<string, obj>) (decisionContext: IDictionary<string, obj> option) =
            let payload = sessionPayload requestId
            payload.["result"] <- box result
            decisionContext |> Option.iter (fun context -> payload.["decisionContext"] <- box context)
            sendAnswer "session.permissions.handlePendingPermissionRequest" payload
        let! answered =
            async {
                let! result = async { return! handler request }
                match result.Kind with
                | NoResult -> ()
                | _ when disconnected -> ()
                | _ -> do! sendResult (permissionResultToWire result) result.DecisionContext
            }
            |> Async.Catch
        match answered with
        | Choice1Of2 () -> ()
        | Choice2Of2 _ ->
            // The handler failed (or its answer could not be delivered): no user can decide.
            if not disconnected then
                let unavailable = Dictionary<string, obj>()
                unavailable.["kind"] <- box "user-not-available"
                try
                    do! sendResult unavailable None
                with _ -> ()
    }

    let onPermissionRequested (data: JsonElement) =
        // Already resolved by a permissionRequest hook: no client action is needed.
        if tryBool data "resolvedByHook" <> Some true then
            match tryString data "requestId", permissionHandler with
            | Some requestId, Some handler ->
                let request = PermissionRequest.ofWire (tryElement data "permissionRequest")
                startBackground (executePermissionAndRespond requestId request handler)
            | _ -> ()

    // ------------------------------------------------------------------
    // Elicitation (elicitation.requested)
    // ------------------------------------------------------------------

    let toDictionary (element: JsonElement) : IDictionary<string, obj> =
        let values = Dictionary<string, obj>()
        for property in element.EnumerateObject() do
            values.[property.Name] <- box (property.Value.Clone())
        values :> IDictionary<string, obj>

    let onElicitationRequested (data: JsonElement) =
        match tryString data "requestId", elicitationHandler with
        | Some requestId, Some handler ->
            let context : ElicitationContext =
                { SessionId = sessionId
                  Message = tryString data "message" |> Option.defaultValue ""
                  RequestedSchema =
                    tryElement data "requestedSchema"
                    |> Option.filter (fun s -> s.ValueKind = JsonValueKind.Object)
                    |> Option.map toDictionary
                  Mode = tryString data "mode" }
            let send (result: Dictionary<string, obj>) =
                let payload = sessionPayload requestId
                payload.["result"] <- box result
                sendAnswer "session.ui.handlePendingElicitation" payload
            startBackground (
                async {
                    let! answered =
                        async {
                            let! response = async { return! handler context }
                            let result = Dictionary<string, obj>()
                            result.["action"] <- box response.Action
                            response.Content
                            |> Option.iter (fun content -> result.["content"] <- box (Dictionary<string, obj>(content)))
                            do! send result
                        }
                        |> Async.Catch
                    match answered with
                    | Choice1Of2 () -> ()
                    | Choice2Of2 _ ->
                        // The handler failed: cancel so the request does not hang.
                        let cancel = Dictionary<string, obj>()
                        cancel.["action"] <- box "cancel"
                        try
                            do! send cancel
                        with _ -> ()
                })
        | _ -> ()

    // ------------------------------------------------------------------
    // Slash commands (command.execute)
    // ------------------------------------------------------------------

    let onCommandExecute (data: JsonElement) =
        match tryString data "requestId" with
        | Some requestId ->
            let commandName = tryString data "commandName" |> Option.defaultValue ""
            let send (error: string option) =
                let payload = sessionPayload requestId
                error |> Option.iter (fun message -> payload.["error"] <- box message)
                sendAnswer "session.commands.handlePendingCommand" payload
            match commandHandler with
            | Some handler when commandNames.Contains commandName ->
                let context : CommandContext =
                    { SessionId = sessionId
                      Command = tryString data "command" |> Option.defaultValue ""
                      CommandName = commandName
                      Args = tryString data "args" |> Option.defaultValue "" }
                startBackground (
                    async {
                        let! outcome = Async.Catch(async { return! handler context })
                        if not disconnected then
                            match outcome with
                            | Choice1Of2 () -> do! send None
                            | Choice2Of2 ex -> do! send (Some (errorMessage ex))
                    })
            | _ -> startBackground (send (Some (sprintf "Unknown command: %s" commandName)))
        | None -> ()

    // ------------------------------------------------------------------
    // MCP OAuth (mcp.oauth_required)
    // ------------------------------------------------------------------

    let onMcpOAuthRequired (data: JsonElement) =
        match tryString data "requestId", mcpAuthHandler with
        | Some requestId, Some handler ->
            let send (result: Dictionary<string, obj>) =
                let payload = sessionPayload requestId
                payload.["result"] <- box result
                sendAnswer "session.mcp.oauth.handlePendingRequest" payload
            let cancelled () =
                let result = Dictionary<string, obj>()
                result.["kind"] <- box "cancelled"
                result
            startBackground (
                async {
                    let! answered =
                        async {
                            let! token = async { return! handler (Some data) }
                            if String.IsNullOrEmpty token then
                                do! send (cancelled ())
                            else
                                let result = Dictionary<string, obj>()
                                result.["kind"] <- box "token"
                                result.["accessToken"] <- box token
                                do! send result
                        }
                        |> Async.Catch
                    match answered with
                    | Choice1Of2 () -> ()
                    | Choice2Of2 _ ->
                        try
                            do! send (cancelled ())
                        with _ -> ()
                })
        | _ -> ()

    /// Handle broadcast request events. Handlers run on the thread pool, never on the read loop.
    let handleBroadcastEvent (eventType: string) (data: JsonElement option) =
        if not disconnected then
            match eventType, data with
            | "external_tool.requested", Some d -> onExternalToolRequested d
            | "external_tool.completed", Some d -> onExternalToolCompleted d
            | "permission.requested", Some d -> onPermissionRequested d
            | "elicitation.requested", Some d -> onElicitationRequested d
            | "command.execute", Some d -> onCommandExecute d
            | "mcp.oauth_required", Some d -> onMcpOAuthRequired d
            | _ -> ()

    /// Alternate constructor without workspace path.
    internal new(sessionId: string, rpc: JsonRpcTransport) =
        CopilotSession(sessionId, rpc, None)

    /// The unique identifier for this session.
    member _.SessionId = sessionId

    /// The workspace path if infinite sessions are enabled.
    member _.WorkspacePath = workspacePath

    /// Subscribe to all session events. Returns an IDisposable that
    /// removes the handler when disposed.
    ///
    /// Use pattern matching in F# to handle events idiomatically:
    ///   session.On(function
    ///       | AssistantMessage data -> printfn "%s" data.Content
    ///       | SessionIdle -> printfn "Done"
    ///       | _ -> ())
    member _.On(handler: SessionEvent -> unit) : IDisposable =
        lock handlersLock (fun () -> eventHandlers.Add(handler))
        { new IDisposable with
            member _.Dispose() =
                lock handlersLock (fun () -> eventHandlers.Remove(handler) |> ignore) }

    /// Subscribe to session events via an IObservable.
    member this.Events : IObservable<SessionEvent> =
        { new IObservable<SessionEvent> with
            member _.Subscribe(observer) =
                this.On(fun evt -> observer.OnNext(evt)) }

    /// Subscribe to session events together with their envelope metadata (Id, Timestamp,
    /// ParentId, AgentId, Ephemeral and the OccurredAt member). Returns an IDisposable that
    /// removes the handler when disposed.
    member _.OnEnvelope(handler: SessionEventEnvelope -> unit) : IDisposable =
        lock handlersLock (fun () -> envelopeHandlers.Add(handler))
        { new IDisposable with
            member _.Dispose() =
                lock handlersLock (fun () -> envelopeHandlers.Remove(handler) |> ignore) }

    /// Register a tool that the assistant can invoke during this session. Its handler runs when
    /// the runtime broadcasts `external_tool.requested` for the tool name.
    member _.RegisterTool(registeredTool: RegisteredTool) =
        toolHandlers.[registeredTool.Tool.Name] <- registeredTool.Handler

    /// Register multiple tools at once.
    member this.RegisterTools(tools: RegisteredTool list) =
        tools |> List.iter this.RegisterTool

    /// Get the session's permission capabilities (`session.permissions.getCapabilities`, experimental).
    member _.GetPermissionCapabilitiesAsync(?cancellationToken: CancellationToken) : Async<PermissionsCapabilities> = async {
        let! result =
            rpc.SendRequestAsync<JsonElement>("session.permissions.getCapabilities", {| sessionId = sessionId |})
        return PermissionsCapabilities.parse result
    }

    /// Patch the session's permission policy (`session.permissions.configure`, experimental).
    /// Only the fields that are Some are sent. Returns the runtime's `success` flag.
    member _.ConfigurePermissionsAsync(parameters: PermissionsConfigureParams, ?cancellationToken: CancellationToken) : Async<bool> = async {
        let payload = PermissionsConfigureParams.toWire parameters
        payload.["sessionId"] <- box sessionId
        let! result = rpc.SendRequestAsync<JsonElement>("session.permissions.configure", payload)
        return
            result.ValueKind = JsonValueKind.Object
            && (match result.TryGetProperty("success") with
                | true, v -> v.ValueKind = JsonValueKind.True
                | _ -> false)
    }

    /// Route one `session.event` notification (the `event` member) to this session: broadcast
    /// requests start their handlers off the read loop, then subscribers see the event.
    member internal _.DispatchWireEvent(eventJson: JsonElement) =
        let envelope = SessionEventEnvelope.parse eventJson
        let eventType =
            match tryString eventJson "type" with
            | Some value -> value
            | None -> "unknown"
        handleBroadcastEvent eventType (tryElement eventJson "data")
        dispatchEvent envelope.Event
        dispatchEnvelope envelope

    /// Register the permission handler (`permission.requested`).
    member internal _.SetPermissionHandler(handler: PermissionRequestHandler option) =
        permissionHandler <- handler

    /// Register the elicitation handler (`elicitation.requested`).
    member internal _.SetElicitationHandler(handler: ElicitationHandler option) =
        elicitationHandler <- handler

    /// Register the slash command handler and the command names it serves (`command.execute`).
    member internal _.SetCommandHandler(handler: CommandHandler option, commands: CommandDefinition list option) =
        commandHandler <- handler
        commandNames <-
            commands
            |> Option.defaultValue []
            |> List.map (fun c -> c.Name)
            |> Set.ofList

    /// Register the MCP OAuth handler (`mcp.oauth_required`).
    member internal _.SetMcpAuthHandler(handler: McpAuthRequestHandler option) =
        mcpAuthHandler <- handler

    /// Register the host policy pre-check handler (`hostPolicy.preCheck`).
    member internal _.SetHostPolicyPreCheckHandler(handler: HostPolicyPreCheckHandler option) =
        hostPolicyPreCheckHandler <- handler

    /// Answer a `hostPolicy.preCheck` request. Without a handler (or after a disconnect) the
    /// request fails with -32600 "Host policy pre-check owner is unavailable".
    member internal _.HandleHostPolicyPreCheckAsync(request: HostPolicyPreCheckRequest) : Async<HostPolicyPreCheckResult> = async {
        match hostPolicyPreCheckHandler with
        | Some handler when not disconnected ->
            // Disconnecting the session also cancels the callback.
            let task =
                Async.StartAsTask(
                    async { return! handler request },
                    cancellationToken = hostPolicyPreCheckCancellation.Token)
            let! finished = task.ContinueWith((fun (t: Task<HostPolicyPreCheckResult>) -> t), TaskScheduler.Default) |> Async.AwaitTask
            if finished.Status = TaskStatus.RanToCompletion then
                return finished.Result
            elif finished.IsFaulted then
                return raise (InvalidOperationException(errorMessage finished.Exception))
            else
                return raise (InvalidOperationException("The host policy pre-check was cancelled."))
        | _ -> return raise (RpcRequestException(-32600, "Host policy pre-check owner is unavailable"))
    }

    /// Set the workspace path reported by session.create / session.resume.
    member internal _.SetWorkspacePath(path: string option) =
        workspacePath <- path

    /// Whether the session was disconnected.
    member internal _.IsDisconnected = disconnected

    /// Stop answering broadcast requests: pending tool calls are dropped (and cancelled), the
    /// host policy pre-check is cleared, and later progress reports do nothing.
    member internal _.MarkDisconnected() =
        disconnected <- true
        hostPolicyPreCheckHandler <- None
        try hostPolicyPreCheckCancellation.Cancel()
        with _ -> ()
        for pending in pendingExternalTools.ToArray() do
            if pendingExternalTools.TryRemove(pending) then
                try pending.Value.Cancel()
                with _ -> ()

    /// Send a message to the session. Returns the response message ID.
    member _.SendAsync(options: MessageOptions, ?cancellationToken: CancellationToken) : Async<string> = async {
        let request =
            WireJson.toObject (
                box
                    {| sessionId = sessionId
                       prompt = options.Prompt
                       attachments = options.Attachments |> Option.defaultValue []
                       mode = options.Mode
                       agentMode = options.AgentMode
                       displayPrompt = options.DisplayPrompt
                       requestHeaders = options.RequestHeaders |})
        WireJson.setOpt request "source" options.Source
        WireJson.setOpt request "clientTurnId" options.ClientTurnId
        match options.ResponseSchema with
        | Some schema -> WireJson.set request "responseFormat" (box (MessageOptions.responseFormatFor schema))
        | None -> ()
        let! response = rpc.SendRequestAsync<{| messageId: string |}>("session.send", request)
        return response.messageId
    }

    /// Send a message and wait until the session becomes idle.
    /// Returns the final assistant message, or None if no message was received.
    member this.SendAndWaitAsync(
            options: MessageOptions,
            ?timeout: TimeSpan,
            ?cancellationToken: CancellationToken) : Async<AssistantMessageData option> = async {
        let effectiveTimeout = defaultArg timeout (TimeSpan.FromSeconds(60.0))
        // Completed from the read loop: run the caller's continuation on the thread pool.
        let tcs = TaskCompletionSource<AssistantMessageData option>(TaskCreationOptions.RunContinuationsAsynchronously)
        let mutable lastMessage : AssistantMessageData option = None

        use _ = this.On(fun evt ->
            match evt with
            | AssistantMessage data ->
                lastMessage <- Some data
            | SessionIdle ->
                tcs.TrySetResult(lastMessage) |> ignore
            | _ -> ())

        let! _messageId = this.SendAsync(options)

        use ctSource = new CancellationTokenSource(effectiveTimeout)
        use _reg = ctSource.Token.Register(fun () ->
            tcs.TrySetException(TimeoutException("SendAndWait timed out")) |> ignore)

        return! tcs.Task |> Async.AwaitTask
    }

    /// Send a message with a JSON Schema for structured output and wait until
    /// the session becomes idle. Returns the final assistant content parsed as JSON.
    /// Fails when the run produced no assistant content.
    member this.SendAndWaitStructuredAsync(
            options: MessageOptions,
            responseSchema: JsonElement,
            ?timeout: TimeSpan,
            ?cancellationToken: CancellationToken) : Async<JsonElement> = async {
        let effectiveTimeout = defaultArg timeout (TimeSpan.FromSeconds(60.0))
        let! reply =
            this.SendAndWaitAsync(
                { options with ResponseSchema = Some responseSchema },
                timeout = effectiveTimeout)
        match reply with
        | Some data when not (String.IsNullOrWhiteSpace data.Content) ->
            use doc = JsonDocument.Parse(data.Content)
            return doc.RootElement.Clone()
        | _ ->
            return failwith "The requested run completed without a structured assistant response."
    }

    /// Retrieve the conversation history for this session.
    member _.GetHistoryAsync(?cancellationToken: CancellationToken) : Async<JsonElement> = async {
        return! rpc.SendRequestAsync<JsonElement>("session.getHistory", {| sessionId = sessionId |})
    }

    /// Stop the session (notifies the server).
    member _.StopAsync(?cancellationToken: CancellationToken) : Async<unit> = async {
        do! rpc.SendNotificationAsync("session.stop", {| sessionId = sessionId |})
    }

    /// Change the Auto routing preference without changing the selected model
    /// (experimental). Pass None to return to the default Auto routing (sent as
    /// JSON null). Returns the runtime's acknowledgement.
    member _.SetAutoTierAsync(autoTier: string option, ?cancellationToken: CancellationToken) : Async<JsonElement> = async {
        return!
            rpc.SendRequestAsync<JsonElement>(
                "session.model.switchAutoTier",
                {| sessionId = sessionId; autoTier = autoTier |})
    }

    /// Get the managed settings in effect for this session.
    member _.GetManagedSettingsAsync(?cancellationToken: CancellationToken) : Async<JsonElement> = async {
        return! rpc.SendRequestAsync<JsonElement>("session.managedSettings.get", {| sessionId = sessionId |})
    }

    /// Re-run the managed-settings policy helper for this session.
    member _.RecheckPolicyHelperAsync(?cancellationToken: CancellationToken) : Async<JsonElement> = async {
        return!
            rpc.SendRequestAsync<JsonElement>(
                "session.managedSettings.recheckPolicyHelper",
                {| sessionId = sessionId |})
    }

    /// Change the session's permission mode. When the runtime refuses the
    /// change, Success is false and Reason may be
    /// PermissionModeRefusalReason.ManagedPolicy ("managed_policy").
    member _.SetPermissionModeAsync(mode: string, ?cancellationToken: CancellationToken) : Async<PermissionModeSetResult> = async {
        let! result =
            rpc.SendRequestAsync<JsonElement>(
                "session.permissions.setMode",
                {| sessionId = sessionId; mode = mode |})
        let tryString (name: string) =
            if result.ValueKind <> JsonValueKind.Object then None
            else
                match result.TryGetProperty(name) with
                | true, v when v.ValueKind = JsonValueKind.String -> Some (v.GetString())
                | _ -> None
        let success =
            result.ValueKind = JsonValueKind.Object
            && (match result.TryGetProperty("success") with
                | true, v -> v.ValueKind = JsonValueKind.True
                | _ -> false)
        return
            ({ Success = success
               Mode = tryString "mode" |> Option.defaultValue mode
               Reason = tryString "reason" } : PermissionModeSetResult)
    }

    /// Disconnect this session and release its in-memory resources. Session
    /// state on disk is preserved so it can be resumed later. Sends
    /// `session.detach`, falling back to `session.destroy` on older CLIs.
    member this.DisconnectAsync(?cancellationToken: CancellationToken) : Async<unit> = async {
        let request = {| sessionId = sessionId |}
        try
            do! rpc.SendRequestAsync<JsonElement>("session.detach", request) |> Async.Ignore
        with
        | :? JsonRpcException as ex when ex.Code = -32601 ->
            do! rpc.SendRequestAsync<JsonElement>("session.destroy", request) |> Async.Ignore
        this.MarkDisconnected()
        lock handlersLock (fun () ->
            eventHandlers.Clear()
            envelopeHandlers.Clear())
        toolHandlers.Clear()
        subagentStartHook <- None
        subagentStopHook <- None
        shellAuthenticationHandler <- None
        storeMemoryHandler <- None
        userInputHandler <- None
        permissionHandler <- None
        elicitationHandler <- None
        commandHandler <- None
        mcpAuthHandler <- None
        for pending in pendingShellAuthentications.Values do
            try pending.Cancel()
            with _ -> ()
        let callbacks = disconnectCallbacks
        disconnectCallbacks <- []
        for callback in callbacks do
            try callback ()
            with _ -> ()
    }

    /// Register the sub-agent lifecycle hooks for this session.
    member internal _.SetSubagentHooks(onStart: SubagentStartHandler option, onStop: SubagentStopHandler option) =
        subagentStartHook <- onStart
        subagentStopHook <- onStop

    /// Register the shell authentication handler for this session.
    member internal _.SetShellAuthenticationHandler(handler: ShellAuthenticationHandler option) =
        shellAuthenticationHandler <- handler

    /// Register the store-memory callback for this session.
    member internal _.SetMemoryStoreHandler(handler: StoreMemoryHandler option) =
        storeMemoryHandler <- handler

    /// Register the user input (ask_user) handler for this session.
    member internal _.SetUserInputHandler(handler: UserInputHandler option) =
        userInputHandler <- handler

    /// Answer a `userInput.request` with the registered handler. The request carries
    /// ImageAttachmentConstraints, RequestId and Meta when the runtime sends them.
    member internal _.HandleUserInputRequestAsync(request: UserInputRequest) : Async<UserInputResponse> = async {
        match userInputHandler with
        | Some handler -> return! handler request
        | None -> return raise (InvalidOperationException("User input requested but no handler registered"))
    }

    /// Answer a `shellAuthentication.request`. Returns ShellAuthenticationCancel
    /// when no handler is registered, the request id is already pending, the
    /// handler fails, or the request is cancelled before the handler answers.
    member internal _.HandleShellAuthenticationAsync(request: ShellAuthenticationRequest) : Async<ShellAuthenticationResult> = async {
        match shellAuthenticationHandler with
        | None -> return ShellAuthenticationCancel
        | Some handler ->
            let cts = new CancellationTokenSource()
            if not (pendingShellAuthentications.TryAdd(request.RequestId, cts)) then
                cts.Dispose()
                return ShellAuthenticationCancel
            else
                try
                    let answer = Async.StartAsTask(handler request cts.Token, cancellationToken = cts.Token)
                    let cancelled = Task.Delay(Timeout.Infinite, cts.Token)
                    let! winner = Task.WhenAny(answer :> Task, cancelled) |> Async.AwaitTask
                    if cts.IsCancellationRequested || not (obj.ReferenceEquals(winner, answer)) then
                        return ShellAuthenticationCancel
                    elif answer.Status = TaskStatus.RanToCompletion then
                        return answer.Result
                    else
                        return ShellAuthenticationCancel
                finally
                    pendingShellAuthentications.TryRemove(request.RequestId) |> ignore
                    try cts.Cancel()
                    with _ -> ()
                    cts.Dispose()
    }

    /// Cancel a pending shell authentication prompt (`shellAuthentication.cancel`).
    member internal _.CancelShellAuthentication(requestId: string) =
        match pendingShellAuthentications.TryGetValue(requestId) with
        | true, cts ->
            try cts.Cancel()
            with _ -> ()
        | _ -> ()

    /// Deliver a `memoryStore.store` request to the store-memory callback.
    member internal _.HandleMemoryStoreAsync(memory: StoredMemory) : Async<unit> = async {
        match storeMemoryHandler with
        | Some handler -> do! handler memory
        | None -> return raise (InvalidOperationException("No memory store is registered for this session"))
    }

    /// Register a callback invoked once the session is disconnected.
    member internal _.AddDisconnectCallback(callback: unit -> unit) =
        disconnectCallbacks <- callback :: disconnectCallbacks

    /// Dispatch a `hooks.invoke` request to the matching hook. Returns the hook
    /// output wire payload, or None when no hook handled the request.
    member internal _.HandleHooksInvokeAsync(hookType: string, input: JsonElement option) : Async<IDictionary<string, obj> option> = async {
        match hookType, input with
        | "subagentStart", Some elem ->
            match subagentStartHook with
            | Some handler ->
                let! output = handler (SubagentHooks.parseStartInput elem)
                return output |> Option.map SubagentHooks.startOutputToWire
            | None -> return None
        | "subagentStop", Some elem ->
            match subagentStopHook with
            | Some handler ->
                let! output = handler (SubagentHooks.parseStopInput elem)
                return output |> Option.map SubagentHooks.stopOutputToWire
            | None -> return None
        | _ -> return None
    }
