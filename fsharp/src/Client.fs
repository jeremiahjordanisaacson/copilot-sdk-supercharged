namespace CopilotSDK.Supercharged.FSharp

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Net.Sockets
open System.Text
open System.Text.Json
open System.Text.Json.Nodes
open System.Threading
open System.Threading.Tasks

/// A GitHub token provider registered for one session (client-level registry).
type internal GitHubTokenRegistration(provider: GitHubTokenProvider, sessionId: string option) =
    member _.Provider = provider
    member val SessionId = sessionId with get, set

/// Main client for interacting with the GitHub Copilot CLI.
///
/// CopilotClient manages the connection to the Copilot CLI server and
/// provides methods to create and manage conversation sessions. It can
/// either spawn a CLI server process or connect to an existing server.
///
/// Example:
///   async {
///       use client = CopilotClient.create CopilotClientOptions.defaults
///       do! client.StartAsync()
///       let! session =
///           client.CreateSessionAsync(SessionConfig.defaults)
///       let! reply =
///           session.SendAndWaitAsync(MessageOptions.create "Hello!")
///       reply |> Option.iter (fun data -> printfn "%s" data.Content)
///       do! client.StopAsync()
///   } |> Async.RunSynchronously
type CopilotClient(options: CopilotClientOptions) =

    /// Client mode, validated at construction ("coding-agent" or "empty").
    let clientMode = ClientMode.normalize options.Mode

    let sessions = ConcurrentDictionary<string, CopilotSession>()
    let gitHubTokenProviders = ConcurrentDictionary<string, GitHubTokenRegistration>()
    let mutable transport : JsonRpcTransport option = None
    let mutable cliProcess : Process option = None
    let mutable connectionState = Disconnected
    let mutable negotiatedProtocolVersion : int option = None
    let mutable actualPort : int option = None
    let stateLock = obj()

    // ------------------------------------------------------------------
    // Connection helpers (let bindings must precede members)
    // ------------------------------------------------------------------

    let resolveCliPath () =
        match options.CliPath with
        | Some path -> path
        | None ->
            match Environment.GetEnvironmentVariable("COPILOT_CLI_PATH") with
            | null | "" ->
                failwith
                    "No CLI path specified. Set CliPath in options, or the \
                     COPILOT_CLI_PATH environment variable."
            | envPath -> envPath

    let buildCliArgs () =
        let args = ResizeArray<string>()
        args.AddRange(options.CliArgs)
        // Run as a headless JSON-RPC server (without --headless the CLI never answers on stdio).
        args.Add("--headless")
        args.Add("--no-auto-update")
        args.Add("--log-level")
        args.Add(options.LogLevel)
        if options.UseStdio then
            args.Add("--stdio")
        else
            args.Add("--port")
            args.Add(string options.Port)
        match options.SessionIdleTimeoutSeconds with
        | Some t ->
            args.Add("--session-idle-timeout")
            args.Add(string t)
        | None -> ()
        args |> Seq.toList

    let spawnCliProcess () =
        let cliPath = resolveCliPath ()
        let args = buildCliArgs ()
        let psi = ProcessStartInfo(cliPath)
        psi.Arguments <- String.Join(" ", args)
        psi.UseShellExecute <- false
        psi.RedirectStandardInput <- true
        psi.RedirectStandardOutput <- true
        psi.RedirectStandardError <- true
        psi.CreateNoWindow <- true

        match options.Cwd with
        | Some cwd -> psi.WorkingDirectory <- cwd
        | None -> ()

        match options.Environment with
        | Some env ->
            for kvp in env do
                psi.EnvironmentVariables.[kvp.Key] <- kvp.Value
        | None -> ()

        match options.GitHubToken with
        | Some token ->
            psi.EnvironmentVariables.["GITHUB_TOKEN"] <- token
        | None -> ()

        match options.UseLoggedInUser with
        | Some false ->
            psi.EnvironmentVariables.["COPILOT_USE_LOGGED_IN_USER"] <- "false"
        | _ -> ()

        let proc = Process.Start(psi)
        // Drain stderr: a full pipe would block the CLI.
        proc.ErrorDataReceived.Add(fun _ -> ())
        proc.BeginErrorReadLine()
        cliProcess <- Some proc
        proc

    let connectStdio (proc: Process) =
        let t = new JsonRpcTransport(proc.StandardOutput.BaseStream, proc.StandardInput.BaseStream)
        t.StartReadLoop()
        transport <- Some t

    let connectTcp (host: string) (port: int) = async {
        let client = new TcpClient()
        do! client.ConnectAsync(host, port) |> Async.AwaitTask
        let stream = client.GetStream()
        let t = new JsonRpcTransport(stream, stream)
        t.StartReadLoop()
        transport <- Some t
    }

    let getTransport () =
        match transport with
        | Some t -> t
        | None -> failwith "Client is not started. Call StartAsync first."

    let tryGetString (elem: JsonElement) (name: string) =
        if elem.ValueKind <> JsonValueKind.Object then None
        else
            match elem.TryGetProperty(name) with
            | true, v when v.ValueKind = JsonValueKind.String -> Some (v.GetString())
            | _ -> None

    let tryGetInt (elem: JsonElement) (name: string) =
        if elem.ValueKind <> JsonValueKind.Object then None
        else
            match elem.TryGetProperty(name) with
            | true, v when v.ValueKind = JsonValueKind.Number ->
                match v.TryGetInt32() with
                | true, n -> Some n
                | _ -> None
            | _ -> None

    let tryGetBool (elem: JsonElement) (name: string) =
        if elem.ValueKind <> JsonValueKind.Object then None
        else
            match elem.TryGetProperty(name) with
            | true, v when v.ValueKind = JsonValueKind.True -> Some true
            | true, v when v.ValueKind = JsonValueKind.False -> Some false
            | _ -> None

    /// Send the `connect` request carrying clientInfo before the handshake.
    /// Older CLIs that do not implement `connect` are tolerated. Returns the
    /// protocol version reported by `connect`, when any.
    let sendClientInfo () = async {
        match options.ClientInfo |> Option.bind CopilotClientInfo.toWire with
        | Some info ->
            let t = getTransport ()
            try
                let! result = t.SendRequestAsync<JsonElement>("connect", {| clientInfo = info |})
                return tryGetInt result "protocolVersion"
            with
            | :? JsonRpcException as ex when ex.Code = -32601 || ex.Message.Contains("Unhandled method connect") ->
                return None
        | None -> return None
    }

    /// Fail unless the server speaks exactly SdkProtocolVersion.Version.
    let verifyProtocolVersion (serverVersion: int option) =
        let expected = SdkProtocolVersion.Version
        match serverVersion with
        | None ->
            failwithf
                "SDK protocol version mismatch: SDK supports version %d, but server does not report a protocol version. Please update your SDK or server to ensure compatibility."
                expected
        | Some actual when actual <> expected ->
            failwithf
                "SDK protocol version mismatch: SDK supports version %d, but server reports version %d. Please update your SDK or server to ensure compatibility."
                expected actual
        | Some _ -> ()

    /// Read the server protocol version (from `connect`, else `ping`) and verify it.
    let initializeHandshake (connectVersion: int option) = async {
        let t = getTransport ()
        let! serverVersion =
            async {
                match connectVersion with
                | Some v -> return Some v
                | None ->
                    let! pong = t.SendRequestAsync<JsonElement>("ping", {| message = "ping" |})
                    return tryGetInt pong "protocolVersion"
            }
        verifyProtocolVersion serverVersion
        negotiatedProtocolVersion <- serverVersion
    }

    /// Handle a `gitHubToken.getToken` request by invoking the registered provider.
    let acquireGitHubToken (parameters: JsonElement option) : Async<obj> = async {
        let field name = parameters |> Option.bind (fun p -> tryGetString p name)
        let registrationId = field "registrationId" |> Option.defaultValue ""
        match gitHubTokenProviders.TryGetValue(registrationId) with
        | true, registration ->
            let args : GitHubTokenProviderArgs =
                { Host = field "host" |> Option.defaultValue ""
                  SessionId = field "sessionId" |> Option.orElse registration.SessionId
                  Reason = field "reason" |> Option.defaultValue "initial" }
            let provider = registration.Provider
            let! result = provider args
            return box (GitHubTokenProviderResult.toWire result)
        | _ ->
            return
                raise (
                    InvalidOperationException(
                        sprintf "No GitHub token provider registered for registration ID \"%s\"" registrationId))
    }

    /// Handle a `hooks.invoke` request by dispatching to the target session.
    let handleHooksInvoke (parameters: JsonElement option) : Async<obj> = async {
        let field name = parameters |> Option.bind (fun p -> tryGetString p name)
        let input =
            parameters
            |> Option.bind (fun p ->
                if p.ValueKind <> JsonValueKind.Object then None
                else
                    match p.TryGetProperty("input") with
                    | true, v -> Some (v.Clone())
                    | _ -> None)
        let result = Dictionary<string, obj>()
        match field "sessionId" with
        | Some sid ->
            match sessions.TryGetValue(sid) with
            | true, session ->
                let! output = session.HandleHooksInvokeAsync(field "hookType" |> Option.defaultValue "", input)
                output |> Option.iter (fun o -> result.["output"] <- box o)
            | _ -> ()
        | None -> ()
        return box result
    }

    /// Handle a `shellAuthentication.request` by asking the session's handler.
    /// Malformed requests and sessions without a handler are cancelled.
    let handleShellAuthentication (parameters: JsonElement option) : Async<obj> = async {
        let field name = parameters |> Option.bind (fun p -> tryGetString p name)
        let cancel = box (ShellAuthenticationResult.toWire ShellAuthenticationCancel)
        let validKind (kind: string) =
            kind = ShellAuthenticationInputKind.Secret
            || kind = ShellAuthenticationInputKind.Text
            || kind = ShellAuthenticationInputKind.Confirm
        match field "sessionId", field "requestId", field "program", field "prompt", field "inputKind" with
        | Some sid, Some requestId, Some program, Some prompt, Some inputKind when validKind inputKind ->
            match sessions.TryGetValue(sid) with
            | true, session ->
                let request : ShellAuthenticationRequest =
                    { SessionId = sid
                      RequestId = requestId
                      Program = program
                      Prompt = prompt
                      InputKind = inputKind
                      Command = field "command" |> Option.defaultValue ""
                      Cwd = field "cwd" |> Option.defaultValue "" }
                let! result = session.HandleShellAuthenticationAsync(request)
                return box (ShellAuthenticationResult.toWire result)
            | _ -> return cancel
        | _ -> return cancel
    }

    /// Handle a `shellAuthentication.cancel` by cancelling the pending prompt.
    let handleShellAuthenticationCancel (parameters: JsonElement option) : Async<obj> = async {
        let field name = parameters |> Option.bind (fun p -> tryGetString p name)
        match field "sessionId", field "requestId" with
        | Some sid, Some requestId ->
            match sessions.TryGetValue(sid) with
            | true, session -> session.CancelShellAuthentication(requestId)
            | _ -> ()
        | _ -> ()
        return box (Dictionary<string, obj>())
    }

    /// Handle a `memoryStore.store` request by invoking the session's store-memory callback.
    let handleMemoryStore (parameters: JsonElement option) : Async<obj> = async {
        let field name = parameters |> Option.bind (fun p -> tryGetString p name)
        let sid = field "sessionId" |> Option.defaultValue ""
        match sessions.TryGetValue(sid) with
        | true, session ->
            let memory : StoredMemory =
                { SessionId = sid
                  Subject = field "subject" |> Option.defaultValue ""
                  Fact = field "fact" |> Option.defaultValue ""
                  Citations = field "citations" |> Option.defaultValue ""
                  Reason = field "reason" |> Option.defaultValue "" }
            do! session.HandleMemoryStoreAsync(memory)
            return null
        | _ ->
            return raise (InvalidOperationException("Memory store owner is unavailable"))
    }

    /// Handle a `userInput.request` (ask_user) by asking the session's handler. The
    /// request's imageAttachmentConstraints, requestId and _meta are passed through.
    let handleUserInputRequest (parameters: JsonElement option) : Async<obj> = async {
        match parameters |> Option.bind UserInputRequest.tryParse with
        | Some request ->
            match sessions.TryGetValue(request.SessionId) with
            | true, session ->
                let! response = session.HandleUserInputRequestAsync(request)
                return box (UserInputResponse.toWire response)
            | _ ->
                return raise (InvalidOperationException(sprintf "Session not found: %s" request.SessionId))
        | None ->
            return raise (InvalidOperationException("Invalid user input request payload"))
    }

    /// Handle `network.resolveProxy` {url} -> {proxy?}.
    let handleResolveProxy (parameters: JsonElement option) : Async<obj> = async {
        let result = Dictionary<string, obj>()
        match options.Network |> Option.bind (fun n -> n.ResolveProxy) with
        | Some resolve ->
            let url = parameters |> Option.bind (fun p -> tryGetString p "url") |> Option.defaultValue ""
            let! proxy = resolve url
            match proxy with
            | Some value when not (String.IsNullOrEmpty value) -> result.["proxy"] <- box value
            | _ -> ()
        | None -> ()
        return box result
    }

    /// Handle `network.authenticateNegotiate` {spn} -> {token?}. Tokens are never logged.
    let handleAuthenticateNegotiate (parameters: JsonElement option) : Async<obj> = async {
        let result = Dictionary<string, obj>()
        match options.Network |> Option.bind (fun n -> n.AuthenticateNegotiate) with
        | Some authenticate ->
            let spn = parameters |> Option.bind (fun p -> tryGetString p "spn") |> Option.defaultValue ""
            let! token = authenticate spn
            match token with
            | Some value when not (String.IsNullOrEmpty value) -> result.["token"] <- box value
            | _ -> ()
        | None -> ()
        return box result
    }

    /// Handle `network.authenticateBasic` {proxy, realm?, previousRejected} -> {username?, password?}.
    /// Credentials are never logged.
    let handleAuthenticateBasic (parameters: JsonElement option) : Async<obj> = async {
        let result = Dictionary<string, obj>()
        match options.Network |> Option.bind (fun n -> n.AuthenticateBasic) with
        | Some authenticate ->
            let request : NetworkBasicAuthRequest =
                { Proxy = parameters |> Option.bind (fun p -> tryGetString p "proxy") |> Option.defaultValue ""
                  Realm = parameters |> Option.bind (fun p -> tryGetString p "realm")
                  PreviousRejected =
                    parameters |> Option.bind (fun p -> tryGetBool p "previousRejected") |> Option.defaultValue false }
            let! credentials = authenticate request
            match credentials with
            | Some creds ->
                creds.Username |> Option.iter (fun v -> result.["username"] <- box v)
                creds.Password |> Option.iter (fun v -> result.["password"] <- box v)
            | None -> ()
        | None -> ()
        return box result
    }

    /// Route a `session.event` notification (`{ sessionId, event }`) to its session.
    let routeSessionEvent (parameters: JsonElement option) =
        match parameters with
        | Some p when p.ValueKind = JsonValueKind.Object ->
            let eventJson =
                match p.TryGetProperty("event") with
                | true, e when e.ValueKind = JsonValueKind.Object -> e
                | _ -> p
            let sessionId =
                tryGetString p "sessionId" |> Option.orElse (tryGetString eventJson "sessionId")
            match sessionId with
            | Some sid ->
                match sessions.TryGetValue(sid) with
                | true, session -> session.DispatchWireEvent(eventJson)
                | _ -> ()
            | None -> ()
        | _ -> ()

    /// Handle `hostPolicy.preCheck` by asking the owning session's pre-check callback. An unknown
    /// session, or one without the callback, gets -32600 "Host policy pre-check owner is unavailable".
    let handleHostPolicyPreCheck (parameters: JsonElement option) : Async<obj> = async {
        let request = parameters |> Option.bind HostPolicyPreCheckRequest.tryParse
        match request with
        | Some r ->
            match sessions.TryGetValue(r.SessionId) with
            | true, session ->
                let! result = session.HandleHostPolicyPreCheckAsync(r)
                return box (HostPolicyPreCheckResult.toWire result)
            | _ -> return raise (RpcRequestException(-32600, "Host policy pre-check owner is unavailable"))
        | None -> return raise (RpcRequestException(-32600, "Host policy pre-check owner is unavailable"))
    }

    /// Register the client-level server-to-client request handlers.
    let registerServerHandlers (t: JsonRpcTransport) =
        t.OnNotification("session.event", routeSessionEvent)
        t.OnRequest("gitHubToken.getToken", acquireGitHubToken)
        t.OnRequest("hooks.invoke", handleHooksInvoke)
        t.OnRequest("shellAuthentication.request", handleShellAuthentication)
        t.OnRequest("shellAuthentication.cancel", handleShellAuthenticationCancel)
        t.OnRequest("memoryStore.store", handleMemoryStore)
        t.OnRequest("userInput.request", handleUserInputRequest)
        t.OnRequest("hostPolicy.preCheck", handleHostPolicyPreCheck)
        match options.Network with
        | Some network ->
            if network.ResolveProxy.IsSome then t.OnRequest("network.resolveProxy", handleResolveProxy)
            if network.AuthenticateNegotiate.IsSome then
                t.OnRequest("network.authenticateNegotiate", handleAuthenticateNegotiate)
            if network.AuthenticateBasic.IsSome then t.OnRequest("network.authenticateBasic", handleAuthenticateBasic)
        | None -> ()

    /// Register the network callbacks with the runtime (`network.setProvider`).
    let registerNetworkProvider () = async {
        match options.Network with
        | Some network when NetworkOptions.hasCallbacks network ->
            let t = getTransport ()
            do! t.SendRequestAsync<JsonElement>("network.setProvider", NetworkOptions.toSetProviderParams network)
                |> Async.Ignore
        | _ -> ()
    }

    /// Store a GitHub token provider and return its registration id.
    let registerGitHubTokenProvider (provider: GitHubTokenProvider option) (sessionId: string option) =
        provider
        |> Option.map (fun p ->
            let registrationId = Guid.NewGuid().ToString()
            gitHubTokenProviders.[registrationId] <- GitHubTokenRegistration(p, sessionId)
            registrationId)

    let removeGitHubTokenProvider (registrationId: string option) =
        registrationId |> Option.iter (fun id -> gitHubTokenProviders.TryRemove(id) |> ignore)

    /// Add the options shared by session.create and session.resume.
    let addSharedSessionOptions
            (request: JsonObject)
            (autoTier: string option)
            (enableWebSocketResponses: bool option)
            (askUserVariant: string option)
            (sandboxConfig: SandboxConfig option)
            (featureFlags: IDictionary<string, bool> option)
            (allowedModels: string list option)
            (authClientIdMetadataUrl: string option)
            (agentDirectories: string list option)
            (hookDirectories: string list option)
            (interactiveUser: bool option)
            (excludedManagedSettings: string list option)
            (enforceManagedModelDefaults: bool option)
            (imageGeneration: ImageGenerationConfig option)
            (autopilot: AutopilotConfig option)
            (hasSubagentHooks: bool)
            (provider: ProviderConfig option)
            (registrationId: string option) =
        // enableWebSocketResponses lives under "capi" together with autoTier.
        let capi = Dictionary<string, obj>()
        autoTier |> Option.iter (fun v -> capi.["autoTier"] <- box v)
        enableWebSocketResponses |> Option.iter (fun v -> capi.["enableWebSocketResponses"] <- box v)
        if capi.Count > 0 then WireJson.set request "capi" (box capi)
        WireJson.setOpt request "askUserVariant" askUserVariant
        sandboxConfig |> Option.iter (fun c -> WireJson.set request "sandboxConfig" (box (SandboxConfig.toWire c)))
        featureFlags |> Option.iter (fun f -> WireJson.set request "featureFlags" (box (Dictionary<string, bool>(f))))
        WireJson.setOpt request "allowedModels" allowedModels
        WireJson.setOpt request "authClientIdMetadataUrl" authClientIdMetadataUrl
        WireJson.setOpt request "agentDirectories" agentDirectories
        WireJson.setOpt request "hookDirectories" hookDirectories
        WireJson.setOpt request "interactiveUser" interactiveUser
        WireJson.setOpt request "excludedManagedSettings" excludedManagedSettings
        WireJson.setOpt request "enforceManagedModelDefaults" enforceManagedModelDefaults
        imageGeneration |> Option.iter (fun c -> WireJson.set request "imageGeneration" (box (ImageGenerationConfig.toWire c)))
        autopilot |> Option.iter (fun c -> WireJson.set request "autopilot" (box (AutopilotConfig.toWire c)))
        if hasSubagentHooks then WireJson.set request "hooks" (box true)
        provider |> Option.iter (fun c -> WireJson.set request "provider" (box (ProviderConfig.toWire c)))
        WireJson.setOpt request "gitHubTokenProviderRegistrationId" registrationId

    /// Add the SDK protocol 4 options shared by session.create and session.resume.
    let addV4SessionOptions
            (request: JsonObject)
            (tools: RegisteredTool list option)
            (availableTools: string list option)
            (excludedTools: string list option)
            (providers: NamedProviderConfig list option)
            (models: ProviderModelConfig list option)
            (defaultProvider: string option)
            (capiEnabled: bool option)
            (hasShellAuthentication: bool)
            (hasMemoryStore: bool)
            (hasUserInput: bool) =
        tools
        |> Option.iter (fun registered ->
            let definitions =
                registered
                |> List.map (fun r ->
                    let wire = Tool.toWire r.Tool
                    // The runtime only routes external_tool.requested for tools with a handler.
                    if not (isNull (box r.Handler)) then wire.["hasHandler"] <- box true
                    wire)
            WireJson.set request "tools" (box definitions))
        WireJson.setOpt request "availableTools" availableTools
        WireJson.setOpt request "excludedTools" excludedTools
        providers
        |> Option.iter (fun ps -> WireJson.set request "providers" (box (ps |> List.map NamedProviderConfig.toWire)))
        models
        |> Option.iter (fun ms -> WireJson.set request "models" (box (ms |> List.map ProviderModelConfig.toWire)))
        WireJson.setOpt request "defaultProvider" defaultProvider
        // capi.enabled joins autoTier / enableWebSocketResponses under "capi" (github.capi on the wire).
        capiEnabled
        |> Option.iter (fun enabled ->
            match request.["capi"] with
            | :? JsonObject as capi -> capi.["enabled"] <- JsonValue.Create(enabled)
            | _ ->
                let capi = JsonObject()
                capi.["enabled"] <- JsonValue.Create(enabled)
                request.["capi"] <- capi)
        if hasShellAuthentication then WireJson.set request "requestShellAuthentication" (box true)
        if hasMemoryStore then WireJson.set request "hasMemoryStore" (box true)
        if hasUserInput then WireJson.set request "requestUserInput" (box true)

    /// Add the protocol 4 event-dispatch declarations and the v3.2 root options shared by
    /// session.create and session.resume.
    let addEventDispatchOptions
            (request: JsonObject)
            (hasPermissionHandler: bool)
            (hasElicitationHandler: bool)
            (commands: CommandDefinition list option)
            (extensionSources: ExtensionSources option)
            (extensionPaths: string list option) =
        // Without permissions.request the runtime denies custom tools instead of asking.
        WireJson.set request "requestPermission" (box hasPermissionHandler)
        if hasElicitationHandler then WireJson.set request "requestElicitation" (box true)
        commands
        |> Option.iter (fun definitions ->
            let wire =
                definitions
                |> List.map (fun c ->
                    let entry = Dictionary<string, obj>()
                    entry.["name"] <- box c.Name
                    entry.["description"] <- box (c.Description |> Option.defaultValue "")
                    entry)
            WireJson.set request "commands" (box wire))
        extensionSources |> Option.iter (fun s -> WireJson.set request "extensionSources" (box (ExtensionSources.toWire s)))
        // Sent whenever supplied, including an empty list (on resume it removes earlier entries).
        extensionPaths |> Option.iter (fun paths -> WireJson.set request "extensionPaths" (box paths))

    /// Translate MCP server records into their wire entries; other values (dictionaries, JSON)
    /// pass through unchanged.
    let toWireMcpServers (servers: IDictionary<string, obj>) : IDictionary<string, obj> =
        let wire = Dictionary<string, obj>()
        for KeyValue(name, server) in servers do
            wire.[name] <-
                match server with
                | :? MCPStdioServerConfig as local -> box (MCPStdioServerConfig.toWire local)
                | :? MCPHttpServerConfig as remote -> box (MCPHttpServerConfig.toWire remote)
                | other -> other
        wire :> IDictionary<string, obj>

    /// Fail when an empty-mode client creates or resumes a session without AvailableTools.
    let requireAvailableToolsForMode (availableTools: string list option) =
        if clientMode = ClientMode.Empty && availableTools.IsNone then
            invalidOp
                "CopilotClient is in mode 'empty' but the session config did not specify AvailableTools. \
                 Empty mode requires every session to opt into the tools it wants."

    /// Translate the flat payload into the SDK protocol 4 grouped payload and
    /// apply the client-mode defaults (called right before sending).
    let finalizeSessionParams (request: JsonObject) (isResume: bool) : JsonObject =
        let grouped = SessionWire.groupSessionParams request isResume
        if clientMode = ClientMode.Empty then SessionWire.applyEmptyModeDefaults grouped else grouped

    /// Event-path handlers a session answers (`permission.requested`, `elicitation.requested`,
    /// `command.execute`, `mcp.oauth_required`) plus the host policy pre-check.
    let configureEventHandlers
            (session: CopilotSession)
            (onPermission: PermissionRequestHandler option)
            (onElicitation: ElicitationHandler option)
            (onCommand: CommandHandler option)
            (commands: CommandDefinition list option)
            (onMcpAuth: McpAuthRequestHandler option)
            (hostPolicyPreCheck: HostPolicyPreCheckOptions option) =
        session.SetPermissionHandler(onPermission)
        session.SetElicitationHandler(onElicitation)
        session.SetCommandHandler(onCommand, commands)
        session.SetMcpAuthHandler(onMcpAuth)
        session.SetHostPolicyPreCheckHandler(hostPolicyPreCheck |> Option.map (fun options -> options.OnRequest))

    /// Wire up a new or resumed session and route it. Called before session.create /
    /// session.resume is sent, so requests that arrive while it is processed reach the session.
    let trackSession
            (session: CopilotSession)
            (registrationId: string option)
            onStart
            onStop
            (tools: RegisteredTool list option)
            (onShellAuthentication: ShellAuthenticationHandler option)
            (onStoreMemory: StoreMemoryHandler option)
            (onUserInput: UserInputHandler option) =
        let sid = session.SessionId
        registrationId
        |> Option.iter (fun id ->
            match gitHubTokenProviders.TryGetValue(id) with
            | true, registration -> registration.SessionId <- Some sid
            | _ -> ())
        session.SetSubagentHooks(onStart, onStop)
        tools |> Option.iter session.RegisterTools
        session.SetShellAuthenticationHandler(onShellAuthentication)
        session.SetMemoryStoreHandler(onStoreMemory)
        session.SetUserInputHandler(onUserInput)
        session.AddDisconnectCallback(fun () ->
            removeGitHubTokenProvider registrationId
            // Only forget the session if a later create/resume did not replace it.
            sessions.TryRemove(KeyValuePair(sid, session)) |> ignore)
        sessions.[sid] <- session

    /// Undo trackSession after a failed create/resume: stop the session and restore the
    /// session it replaced, if any.
    let untrackSession (session: CopilotSession) (replaced: CopilotSession option) =
        session.MarkDisconnected()
        let sid = session.SessionId
        match replaced with
        | Some previous when not previous.IsDisconnected -> sessions.TryUpdate(sid, previous, session) |> ignore
        | _ -> sessions.TryRemove(KeyValuePair(sid, session)) |> ignore

    /// After create/resume: declare the host policy pre-check when the session supports it.
    /// Errors propagate like any other session-creation error.
    let configureHostPolicyPreCheck (session: CopilotSession) (options: HostPolicyPreCheckOptions option) = async {
        match options with
        | Some preCheck ->
            let! capabilities = session.GetPermissionCapabilitiesAsync()
            if capabilities.HostPolicyPreCheck = Some true then
                let declaration = { Enabled = true; PolicyRevision = preCheck.PolicyRevision }
                let! _ =
                    session.ConfigurePermissionsAsync(
                        { PermissionsConfigureParams.empty with HostPolicyPreCheck = Some declaration })
                ()
        | None -> ()
    }

    /// Create a client with default options.
    new() = new CopilotClient(CopilotClientOptions.defaults)

    /// Current connection state.
    member _.ConnectionState = connectionState

    /// Client mode in effect: ClientMode.CodingAgent or ClientMode.Empty.
    member _.Mode = clientMode

    /// Negotiated protocol version with the server.
    member _.NegotiatedProtocolVersion = negotiatedProtocolVersion

    /// Actual TCP port when not using stdio.
    member _.ActualPort = actualPort

    /// Start the client, spawning the CLI process or connecting to an
    /// existing server.
    member _.StartAsync(?cancellationToken: CancellationToken) : Async<unit> = async {
        lock stateLock (fun () -> connectionState <- Connecting)
        try
            match options.CliUrl with
            | Some url ->
                let parts = url.Split(':')
                let host = parts.[0]
                let port = Int32.Parse(parts.[1])
                actualPort <- Some port
                do! connectTcp host port
            | None ->
                let proc = spawnCliProcess ()
                if options.UseStdio then
                    connectStdio proc
                else
                    // Wait briefly for the server to print its port
                    do! Async.Sleep 500
                    let port = if options.Port = 0 then 3000 else options.Port
                    actualPort <- Some port
                    do! connectTcp "127.0.0.1" port

            transport |> Option.iter registerServerHandlers

            let! connectVersion = sendClientInfo ()

            do! initializeHandshake connectVersion

            do! registerNetworkProvider ()

            // Set up session filesystem provider if configured
            match options.SessionFs with
            | Some fs ->
                let fsParams =
                    {| initialCwd = fs.InitialCwd
                       sessionStatePath = fs.SessionStatePath
                       conventions = fs.Conventions |}
                let t = transport |> Option.get
                do! t.SendRequestAsync<obj>("sessionFs.setProvider", fsParams)
                    |> Async.Ignore
            | None -> ()

            lock stateLock (fun () -> connectionState <- Connected)
        with ex ->
            lock stateLock (fun () -> connectionState <- Error)
            raise ex
    }

    /// Stop the client, killing the CLI process if one was spawned.
    member _.StopAsync(?cancellationToken: CancellationToken) : Async<unit> = async {
        lock stateLock (fun () -> connectionState <- Disconnected)
        gitHubTokenProviders.Clear()
        // Sessions stop answering broadcast requests and progress reports become no-ops.
        for session in sessions.Values do
            session.MarkDisconnected()
        transport |> Option.iter (fun t -> (t :> IDisposable).Dispose())
        transport <- None
        cliProcess |> Option.iter (fun p ->
            try
                if not p.HasExited then p.Kill()
                p.Dispose()
            with _ -> ())
        cliProcess <- None
    }

    // ------------------------------------------------------------------
    // Session management
    // ------------------------------------------------------------------

    /// Create a new conversation session.
    member _.CreateSessionAsync(config: SessionConfig, ?cancellationToken: CancellationToken) : Async<CopilotSession> = async {
        let t = getTransport ()
        if config.GitHubToken.IsSome && config.GitHubTokenProvider.IsSome then
            invalidArg "config" "GitHubToken and GitHubTokenProvider are mutually exclusive"
        requireAvailableToolsForMode config.AvailableTools
        let tools =
            config.SkillDirectories
            |> Option.map (fun dirs -> {| skillDirectories = dirs |})

        let request =
            WireJson.toObject (
                box
                    {| model = config.Model
                       systemMessage = config.SystemMessage
                       streaming = config.Streaming
                       agent = config.Agent
                       sdkProtocolVersion = SdkProtocolVersion.getVersion ()
                       includeSubAgentStreamingEvents = config.IncludeSubAgentStreamingEvents
                       // --- Upstream-sync session options (parity with @github/copilot-sdk) ---
                       enableCitations = config.EnableCitations
                       excludedBuiltinAgents = config.ExcludedBuiltinAgents
                       sessionLimits = (config.SessionLimits |> Option.map SessionLimitsConfig.toWire)
                       memory = (config.Memory |> Option.map MemoryConfiguration.toWire)
                       otlpProtocol = config.OtlpProtocol
                       expAssignments = config.ExpAssignments
                       rewindEnabled = config.RewindEnabled
                       additionalDirectories = config.AdditionalDirectories
                       disabledMcpServers = config.DisabledMcpServers
                       githubMcpToolConfig = config.GithubMcpToolConfig
                       canvasProvider = config.CanvasProvider
                       customAgentsLocalOnly = config.CustomAgentsLocalOnly
                       toolSearch = config.ToolSearch
                       enableExperimentalMode = config.ExperimentalMode
                       contentExclusion = config.ContentExclusion
                       reasoningEffort = config.ReasoningEffort
                       // Signal to the runtime that a user-prompt-transformed hook is registered.
                       userPromptTransformed = (config.OnUserPromptTransformed |> Option.map (fun _ -> true))
                       // Signal to the runtime that an MCP OAuth host-token handler is registered.
                       mcpAuthHandler = (config.OnMcpAuthRequest |> Option.map (fun _ -> true)) |})

        let registrationId = registerGitHubTokenProvider config.GitHubTokenProvider None
        addSharedSessionOptions
            request
            config.AutoTier
            config.EnableWebSocketResponses
            config.AskUserVariant
            config.SandboxConfig
            config.FeatureFlags
            config.AllowedModels
            config.AuthClientIdMetadataUrl
            config.AgentDirectories
            config.HookDirectories
            config.InteractiveUser
            config.ExcludedManagedSettings
            config.EnforceManagedModelDefaults
            config.ImageGeneration
            config.Autopilot
            (config.OnSubagentStart.IsSome || config.OnSubagentStop.IsSome)
            config.Provider
            registrationId
        addV4SessionOptions
            request
            config.Tools
            config.AvailableTools
            config.ExcludedTools
            config.Providers
            config.Models
            config.DefaultProvider
            config.CapiEnabled
            config.OnShellAuthenticationRequest.IsSome
            config.OnStoreMemory.IsSome
            config.OnUserInputRequest.IsSome
        addEventDispatchOptions
            request
            (not (isNull (box config.OnPermissionRequest)))
            config.OnElicitationRequest.IsSome
            config.Commands
            config.ExtensionSources
            config.ExtensionPaths
        WireJson.setOpt request "gitHubToken" config.GitHubToken
        WireJson.setOpt request "modelCapabilities" config.ModelCapabilities
        WireJson.setOpt request "mcpServers" (config.McpServers |> Option.map toWireMcpServers)
        // Create-only options.
        WireJson.setOpt request "name" config.Name
        WireJson.setOpt request "trustWorkingDirectory" config.TrustWorkingDirectory
        WireJson.setOpt request "refreshCustomInstructions" config.RefreshCustomInstructions
        // The session id is chosen here so the session can be routed before session.create is
        // answered: the runtime may send session-scoped requests while it processes the call.
        let localSessionId = Guid.NewGuid().ToString()
        WireJson.set request "sessionId" (box localSessionId)
        let wireRequest = finalizeSessionParams request false

        let session = CopilotSession(localSessionId, t, None)
        configureEventHandlers
            session
            (if isNull (box config.OnPermissionRequest) then None else Some config.OnPermissionRequest)
            config.OnElicitationRequest
            config.OnCommand
            config.Commands
            config.OnMcpAuthRequest
            config.HostPolicyPreCheck
        trackSession
            session
            registrationId
            config.OnSubagentStart
            config.OnSubagentStop
            config.Tools
            config.OnShellAuthenticationRequest
            config.OnStoreMemory
            config.OnUserInputRequest

        try
            let! response =
                t.SendRequestAsync<{| sessionId: string; workspacePath: string option |}>("session.create", wireRequest)
            if not (String.IsNullOrEmpty response.sessionId) && response.sessionId <> localSessionId then
                failwithf
                    "session.create returned sessionId %s but the caller requested %s"
                    response.sessionId
                    localSessionId
            session.SetWorkspacePath(response.workspacePath)
            do! configureHostPolicyPreCheck session config.HostPolicyPreCheck
            if config.OnMcpAuthRequest.IsSome then
                // The runtime asks the host for MCP OAuth tokens (mcp.oauth_required) only when a
                // client registered interest in that event.
                do!
                    t.SendRequestAsync<JsonElement>(
                        "session.eventLog.registerInterest",
                        {| sessionId = localSessionId; eventType = "mcp.oauth_required" |})
                    |> Async.Ignore
        with ex ->
            untrackSession session None
            removeGitHubTokenProvider registrationId
            return raise ex
        return session
    }

    /// Resume an existing session by ID.
    member _.ResumeSessionAsync(config: ResumeSessionConfig, ?cancellationToken: CancellationToken) : Async<CopilotSession> = async {
        let t = getTransport ()
        requireAvailableToolsForMode config.AvailableTools
        let request =
            WireJson.toObject (
                box
                    {| sessionId = config.SessionId
                       model = config.Model
                       sdkProtocolVersion = SdkProtocolVersion.getVersion () |})

        let registrationId = registerGitHubTokenProvider config.GitHubTokenProvider (Some config.SessionId)
        addSharedSessionOptions
            request
            config.AutoTier
            None
            config.AskUserVariant
            config.SandboxConfig
            config.FeatureFlags
            config.AllowedModels
            config.AuthClientIdMetadataUrl
            config.AgentDirectories
            config.HookDirectories
            config.InteractiveUser
            config.ExcludedManagedSettings
            config.EnforceManagedModelDefaults
            config.ImageGeneration
            config.Autopilot
            (config.OnSubagentStart.IsSome || config.OnSubagentStop.IsSome)
            config.Provider
            registrationId
        addV4SessionOptions
            request
            config.Tools
            config.AvailableTools
            config.ExcludedTools
            config.Providers
            config.Models
            config.DefaultProvider
            config.CapiEnabled
            config.OnShellAuthenticationRequest.IsSome
            config.OnStoreMemory.IsSome
            config.OnUserInputRequest.IsSome
        addEventDispatchOptions
            request
            (not (isNull (box config.OnPermissionRequest)))
            config.OnElicitationRequest.IsSome
            config.Commands
            config.ExtensionSources
            config.ExtensionPaths
        // Resume-only options.
        WireJson.setOpt request "allowTranscriptRecovery" config.AllowTranscriptRecovery
        WireJson.setOpt request "suppressResumeEvent" config.SuppressResumeEvent
        if config.ClearDefaultProvider = Some true then
            // An explicit null clears the provider stored with the session.
            let inference = JsonObject()
            inference.["defaultProvider"] <- null
            request.["inference"] <- inference
        let wireRequest = finalizeSessionParams request true

        // Route the session before session.resume is sent (see CreateSessionAsync).
        let replaced =
            match sessions.TryGetValue(config.SessionId) with
            | true, existing -> Some existing
            | _ -> None
        let session = CopilotSession(config.SessionId, t, None)
        configureEventHandlers
            session
            (if isNull (box config.OnPermissionRequest) then None else Some config.OnPermissionRequest)
            config.OnElicitationRequest
            config.OnCommand
            config.Commands
            None
            config.HostPolicyPreCheck
        trackSession
            session
            registrationId
            config.OnSubagentStart
            config.OnSubagentStop
            config.Tools
            config.OnShellAuthenticationRequest
            config.OnStoreMemory
            config.OnUserInputRequest

        try
            let! response =
                t.SendRequestAsync<{| sessionId: string; workspacePath: string option |}>("session.resume", wireRequest)
            if not (String.IsNullOrEmpty response.sessionId) && response.sessionId <> config.SessionId then
                failwithf
                    "session.resume returned sessionId %s but the caller requested %s"
                    response.sessionId
                    config.SessionId
            session.SetWorkspacePath(response.workspacePath)
            do! configureHostPolicyPreCheck session config.HostPolicyPreCheck
        with ex ->
            untrackSession session replaced
            removeGitHubTokenProvider registrationId
            return raise ex
        return session
    }

    /// Clear the server's managed-settings cache.
    member _.ClearManagedSettingsCacheAsync(?cancellationToken: CancellationToken) : Async<JsonElement> = async {
        let t = getTransport ()
        return! t.SendRequestAsync<JsonElement>("managedSettings.clearCache", {||})
    }

    /// List the runtime's slash command catalog (`commands.list`, experimental). This is the
    /// server-scoped catalog, not a session's commands. includeUnavailable also returns commands
    /// that are unavailable in the current context; each flag is sent only when supplied.
    member _.ListCommandsAsync(?includeUnavailable: bool, ?forgeAgentEnabled: bool, ?cancellationToken: CancellationToken) : Async<CommandList> = async {
        let t = getTransport ()
        let request = JsonObject()
        WireJson.setOpt request "includeUnavailable" includeUnavailable
        WireJson.setOpt request "forgeAgentEnabled" forgeAgentEnabled
        let! result = t.SendRequestAsync<JsonElement>("commands.list", request)
        return CommandList.parse result
    }

    /// Get the runtime-owned instructions for an agent that consolidates a session context board
    /// (`contextBoard.getConsolidationPrompt`, experimental).
    member _.GetContextBoardConsolidationPromptAsync(?cancellationToken: CancellationToken) : Async<string> = async {
        let t = getTransport ()
        let! result = t.SendRequestAsync<JsonElement>("contextBoard.getConsolidationPrompt", JsonObject())
        return tryGetString result "prompt" |> Option.defaultValue ""
    }

    /// Save an MCP server secret in the runtime-owned secret store (`mcp.secrets.save`).
    /// The value is a credential: it is sent to the runtime and never logged. configDir
    /// selects the configuration directory (the runtime's default when omitted).
    /// UsedKeychain is true when the OS keychain stored the secret and false for the file
    /// backend. Requires Copilot CLI 1.0.116 or newer; older runtimes fail with a
    /// method-not-found JsonRpcException.
    member _.McpSecretsSaveAsync(secretId: string, value: string, ?configDir: string, ?cancellationToken: CancellationToken) : Async<McpSecretsSaveResult> = async {
        let t = getTransport ()
        let request = WireJson.toObject (box {| secretId = secretId; value = value |})
        WireJson.setOpt request "configDir" configDir
        let! result = t.SendRequestAsync<JsonElement>("mcp.secrets.save", request)
        return McpSecretsSaveResult.parse result
    }

    /// Delete one secret from the runtime-owned MCP secret store (`mcp.secrets.delete`).
    /// configDir selects the configuration directory. Requires Copilot CLI 1.0.116 or newer.
    member _.McpSecretsDeleteAsync(secretId: string, ?configDir: string, ?cancellationToken: CancellationToken) : Async<unit> = async {
        let t = getTransport ()
        let request = WireJson.toObject (box {| secretId = secretId |})
        WireJson.setOpt request "configDir" configDir
        do! t.SendRequestAsync<JsonElement>("mcp.secrets.delete", request) |> Async.Ignore
    }

    /// Delete every stored secret of one MCP server (`mcp.secrets.deleteServer`).
    /// configDir selects the configuration directory. Requires Copilot CLI 1.0.116 or newer.
    member _.McpSecretsDeleteServerAsync(serverName: string, ?configDir: string, ?cancellationToken: CancellationToken) : Async<unit> = async {
        let t = getTransport ()
        let request = WireJson.toObject (box {| serverName = serverName |})
        WireJson.setOpt request "configDir" configDir
        do! t.SendRequestAsync<JsonElement>("mcp.secrets.deleteServer", request) |> Async.Ignore
    }

    /// Persist a pending plugin extension permission request as a user-scoped approval,
    /// before answering that request normally (`permissions.extensionApprovals.grant`).
    /// Requires Copilot CLI 1.0.116 or newer.
    member _.ExtensionApprovalsGrantAsync(sessionId: string, requestId: string, ?cancellationToken: CancellationToken) : Async<PermissionsExtensionApprovalsGrantResult> = async {
        let t = getTransport ()
        let! result =
            t.SendRequestAsync<JsonElement>(
                "permissions.extensionApprovals.grant",
                {| sessionId = sessionId; requestId = requestId |})
        return PermissionsExtensionApprovalsGrantResult.parse result
    }

    /// List the persisted plugin extension approvals (`permissions.extensionApprovals.list`).
    /// sessionId lists the configuration profile of that attached session. Requires Copilot
    /// CLI 1.0.116 or newer.
    member _.ExtensionApprovalsListAsync(?sessionId: string, ?cancellationToken: CancellationToken) : Async<PermissionsExtensionApprovalsListResult> = async {
        let t = getTransport ()
        let request = JsonObject()
        WireJson.setOpt request "sessionId" sessionId
        let! result = t.SendRequestAsync<JsonElement>("permissions.extensionApprovals.list", request)
        return PermissionsExtensionApprovalsListResult.parse result
    }

    /// Revoke a persisted plugin extension approval (`permissions.extensionApprovals.revoke`).
    /// Pass the approval's ExtensionName and InstallationKey unchanged; sessionId selects the
    /// attached session's configuration profile. Requires Copilot CLI 1.0.116 or newer.
    member _.ExtensionApprovalsRevokeAsync(extensionName: string, installationKey: string, ?sessionId: string, ?cancellationToken: CancellationToken) : Async<PermissionsExtensionApprovalsRevokeResult> = async {
        let t = getTransport ()
        let request =
            WireJson.toObject (box {| extensionName = extensionName; installationKey = installationKey |})
        WireJson.setOpt request "sessionId" sessionId
        let! result = t.SendRequestAsync<JsonElement>("permissions.extensionApprovals.revoke", request)
        return PermissionsExtensionApprovalsRevokeResult.parse result
    }

    /// Get metadata for a session.
    member _.GetSessionMetadataAsync(sessionId: string, ?cancellationToken: CancellationToken) : Async<SessionMetadata option> = async {
        let t = getTransport ()
        try
            let! meta = t.SendRequestAsync<SessionMetadata>("session.getMetadata", {| sessionId = sessionId |})
            return Some meta
        with
        | :? JsonRpcException -> return None
    }

    /// List available models.
    member _.ListModelsAsync(?cancellationToken: CancellationToken) : Async<ModelInfo list> = async {
        let t = getTransport ()
        let! models = t.SendRequestAsync<ModelInfo list>("models.list")
        return models
    }

    /// Get the authentication status.
    member _.GetAuthStatusAsync(?cancellationToken: CancellationToken) : Async<GetAuthStatusResponse> = async {
        let t = getTransport ()
        return! t.SendRequestAsync<GetAuthStatusResponse>("auth.getStatus")
    }

    /// Get the server status.
    member _.GetStatusAsync(?cancellationToken: CancellationToken) : Async<GetStatusResponse> = async {
        let t = getTransport ()
        return! t.SendRequestAsync<GetStatusResponse>("status.get")
    }

    /// Get the ID of the most recently updated session.
    member _.GetLastSessionIdAsync(?cancellationToken: CancellationToken) : Async<string option> = async {
        let t = getTransport ()
        try
            let! result = t.SendRequestAsync<{| sessionId: string option |}>("session.getLastId", {||})
            return result.sessionId
        with
        | :? JsonRpcException -> return None
    }

    /// Ping the server to verify connectivity.
    member _.PingAsync(?message: string, ?cancellationToken: CancellationToken) : Async<{| message: string; timestamp: string |}> = async {
        let t = getTransport ()
        let msg = defaultArg message "ping"
        return! t.SendRequestAsync<{| message: string; timestamp: string |}>("ping", {| message = msg |})
    }

    /// Delete a session permanently. Failures surface as JsonRpcException.
    member _.DeleteSessionAsync(sessionId: string, ?cancellationToken: CancellationToken) : Async<unit> = async {
        let t = getTransport ()
        let! result = t.SendRequestAsync<JsonElement>("session.delete", {| sessionId = sessionId |})
        match tryGetBool result "success" with
        | Some false ->
            let errMsg = tryGetString result "error" |> Option.defaultValue "Unknown error"
            failwithf "Failed to delete session %s: %s" sessionId errMsg
        | _ -> ()
        sessions.TryRemove(sessionId) |> ignore
    }

    /// Get the foreground session ID.
    member _.GetForegroundSessionIdAsync(?cancellationToken: CancellationToken) : Async<string option> = async {
        let t = getTransport ()
        try
            let! result = t.SendRequestAsync<{| sessionId: string option |}>("session.getForeground")
            return result.sessionId
        with
        | :? JsonRpcException -> return None
    }

    /// List all sessions known to the server.
    member _.ListSessionsAsync(?cancellationToken: CancellationToken) : Async<SessionMetadata list> = async {
        let t = getTransport ()
        let! sessions = t.SendRequestAsync<SessionMetadata list>("session.list")
        return sessions
    }

    /// Set the foreground session ID.
    member _.SetForegroundSessionIdAsync(sessionId: string, ?cancellationToken: CancellationToken) : Async<unit> = async {
        let t = getTransport ()
        let! result = t.SendRequestAsync<{| success: bool; error: string option |}>("session.setForeground", {| sessionId = sessionId |})
        if not result.success then
            let errMsg = result.error |> Option.defaultValue "Unknown error"
            failwithf "Failed to set foreground session: %s" errMsg
    }

    // ------------------------------------------------------------------
    // IDisposable
    // ------------------------------------------------------------------

    interface IDisposable with
        member this.Dispose() =
            this.StopAsync() |> Async.RunSynchronously

module CopilotClient =
    /// Create a CopilotClient with the given options.
    let create (options: CopilotClientOptions) = new CopilotClient(options)

    /// Create a CopilotClient with default options.
    let createDefault () = new CopilotClient()

    /// Start the client asynchronously.
    let start (client: CopilotClient) = client.StartAsync()

    /// Stop the client asynchronously.
    let stop (client: CopilotClient) = client.StopAsync()
