/// Conformance client for the F# SDK: runs one scenario of test/conformance/README.md against
/// the real Copilot CLI using only the SDK's public API, then prints one CONFORMANCE_RESULT line.
module CopilotSDK.Supercharged.FSharp.Conformance.Program

open System
open System.Collections.Generic
open System.Text.Json
open System.Threading.Tasks
open CopilotSDK.Supercharged.FSharp

let private model = "claude-sonnet-4.5"
let private toolPrompt = "Use encrypt_string to encrypt this string: Hello"
let private askUserPrompt =
    "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing."
let private scenarios = [ "tools"; "permission-reject"; "tool-progress"; "ask-user" ]

/// What the client observed; serialized as the CONFORMANCE_RESULT line.
type private Observed(scenario: string) =
    member val ToolCalls = ResizeArray<Dictionary<string, obj>>()
    member val PermissionRequests = ResizeArray<Dictionary<string, obj>>()
    member val ProgressMessages = ResizeArray<string>()
    member val UserInputRequests = ResizeArray<Dictionary<string, obj>>()
    member val FinalMessage = "" with get, set
    member val Error : string = null with get, set

    member this.ToJson() =
        let result = Dictionary<string, obj>()
        result.["scenario"] <- box scenario
        lock this.ToolCalls (fun () -> result.["toolCalls"] <- box (this.ToolCalls.ToArray()))
        lock this.PermissionRequests (fun () -> result.["permissionRequests"] <- box (this.PermissionRequests.ToArray()))
        lock this.ProgressMessages (fun () -> result.["progressMessages"] <- box (this.ProgressMessages.ToArray()))
        lock this.UserInputRequests (fun () -> result.["userInputRequests"] <- box (this.UserInputRequests.ToArray()))
        result.["finalMessage"] <- box this.FinalMessage
        result.["error"] <- (if isNull this.Error then null else box this.Error)
        JsonSerializer.Serialize(result)

let private entry (key: string) (value: obj) =
    let d = Dictionary<string, obj>()
    d.[key] <- value
    d

let private run (scenario: string) (observed: Observed) = async {
    let cliPath = Environment.GetEnvironmentVariable("COPILOT_CLI_PATH")
    let workDir = Environment.GetEnvironmentVariable("CONFORMANCE_WORK_DIR")
    // Report our own timeout before the runner's per-scenario limit kills us.
    let waitSeconds =
        match Double.TryParse(Environment.GetEnvironmentVariable("CONFORMANCE_TIMEOUT_SECONDS")) with
        | true, limit -> max 10.0 (limit - 20.0)
        | _ -> 160.0

    let schema =
        JsonDocument
            .Parse("""{"type":"object","properties":{"input":{"type":"string","description":"String to encrypt"}},"required":["input"]}""")
            .RootElement.Clone()
    let encryptString =
        DefineTool.create "encrypt_string" "Encrypts a string" (Some schema) (fun invocation -> async {
            let arguments =
                match invocation.Arguments with
                | Some a -> box a
                | None -> box (Dictionary<string, obj>())
            let call = Dictionary<string, obj>()
            call.["name"] <- box invocation.ToolName
            call.["arguments"] <- arguments
            lock observed.ToolCalls (fun () -> observed.ToolCalls.Add(call))
            if scenario = "tool-progress" then
                // Best-effort by contract: never throws, also on runtimes without the method.
                do! invocation.ReportProgressAsync "encrypting"
            return box "HELLO" })

    let onPermissionRequest : PermissionRequestHandler =
        fun request -> async {
            let kind = PermissionRequest.tryGetKind request |> Option.defaultValue ""
            lock observed.PermissionRequests (fun () -> observed.PermissionRequests.Add(entry "kind" (box kind)))
            let decision = if scenario = "permission-reject" then Reject else ApproveOnce
            return { Kind = decision; UpdraftMessage = None; DecisionContext = None } }

    let onUserInputRequest : UserInputHandler =
        fun request -> async {
            lock observed.UserInputRequests (fun () -> observed.UserInputRequests.Add(entry "question" (box request.Question)))
            return UserInputResponse.create "Option A" false }

    // Spawn the CLI over stdio with the inherited environment; no explicit token is needed.
    use client =
        CopilotClient.create
            { CopilotClientOptions.defaults with
                CliPath = Some cliPath
                Cwd = Some workDir }
    do! client.StartAsync()
    try
        let config =
            { SessionConfig.defaults with
                Model = Some model
                Streaming = false
                OnPermissionRequest = onPermissionRequest
                Tools = (if scenario = "ask-user" then None else Some [ encryptString ])
                OnUserInputRequest = (if scenario = "ask-user" then Some onUserInputRequest else None) }
        let! session = client.CreateSessionAsync(config)

        let idle = TaskCompletionSource<bool>(TaskCreationOptions.RunContinuationsAsynchronously)
        let mutable lastMessage = ""
        let mutable sent = false
        use _ =
            session.OnEnvelope(fun envelope ->
                // Sub-agent events never end the main turn.
                if String.IsNullOrEmpty(envelope.AgentId |> Option.defaultValue "") then
                    match envelope.Event with
                    | AssistantMessage data -> lastMessage <- (if isNull data.Content then "" else data.Content)
                    | ToolExecutionProgress data ->
                        lock observed.ProgressMessages (fun () -> observed.ProgressMessages.Add(data.ProgressMessage))
                    | UnknownEvent ("session.error", data) when isNull observed.Error ->
                        let message =
                            match data with
                            | Some d when d.ValueKind = JsonValueKind.Object ->
                                match d.TryGetProperty("message") with
                                | true, m when m.ValueKind = JsonValueKind.String -> m.GetString()
                                | _ -> d.GetRawText()
                            | _ -> ""
                        observed.Error <- sprintf "session.error: %s" message
                    | SessionIdle when sent -> idle.TrySetResult(true) |> ignore
                    | _ -> ())
        sent <- true
        let! _ = session.SendAsync(MessageOptions.create (if scenario = "ask-user" then askUserPrompt else toolPrompt))
        let! finished =
            Task.WhenAny(idle.Task :> Task, Task.Delay(TimeSpan.FromSeconds(waitSeconds))) |> Async.AwaitTask
        if not (obj.ReferenceEquals(finished, idle.Task)) && isNull observed.Error then
            observed.Error <- sprintf "timed out after %.0fs waiting for session.idle" waitSeconds
        observed.FinalMessage <- lastMessage
        do! session.DisconnectAsync()
    finally
        client.StopAsync() |> Async.RunSynchronously
}

[<EntryPoint>]
let main _ =
    let scenario = Environment.GetEnvironmentVariable("CONFORMANCE_SCENARIO") |> Option.ofObj |> Option.defaultValue ""
    let observed = Observed(scenario)
    if not (List.contains scenario scenarios) then
        observed.Error <- sprintf "unknown scenario '%s'; expected one of %s" scenario (String.Join(", ", scenarios))
    else
        try
            run scenario observed |> Async.RunSynchronously
        with ex ->
            eprintfn "%O" ex
            if isNull observed.Error then
                observed.Error <- sprintf "%s: %s" (ex.GetType().Name) ex.Message
    Console.Out.WriteLine("CONFORMANCE_RESULT " + observed.ToJson())
    Console.Out.Flush()
    0
