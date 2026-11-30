' Copyright (c) Microsoft Corporation. All rights reserved.

' Conformance client for the Visual Basic SDK: runs one scenario of test/conformance/README.md
' against the real Copilot CLI using only the SDK's public API, then prints one
' CONFORMANCE_RESULT line.

Imports System.Text.Json
Imports System.Threading
Imports GitHub.Copilot.SDK

Module Program

    Private Const Model As String = "claude-sonnet-4.5"
    Private Const ToolPrompt As String = "Use encrypt_string to encrypt this string: Hello"
    Private Const AskUserPrompt As String =
        "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing."
    Private ReadOnly Scenarios As String() = {"tools", "permission-reject", "tool-progress", "ask-user"}

    ''' <summary>What the client observed; serialized as the CONFORMANCE_RESULT line.</summary>
    Private Class Observed
        Public ReadOnly Property ToolCalls As New List(Of Dictionary(Of String, Object))
        Public ReadOnly Property PermissionRequests As New List(Of Dictionary(Of String, Object))
        Public ReadOnly Property ProgressMessages As New List(Of String)
        Public ReadOnly Property UserInputRequests As New List(Of Dictionary(Of String, Object))
        Public Property FinalMessage As String = ""
        Public Property [Error] As String

        Public Function ToJson(scenario As String) As String
            Dim result As New Dictionary(Of String, Object)
            result("scenario") = scenario
            SyncLock Me
                result("toolCalls") = ToolCalls.ToArray()
                result("permissionRequests") = PermissionRequests.ToArray()
                result("progressMessages") = ProgressMessages.ToArray()
                result("userInputRequests") = UserInputRequests.ToArray()
            End SyncLock
            result("finalMessage") = FinalMessage
            result("error") = [Error]
            Return JsonSerializer.Serialize(result)
        End Function
    End Class

    Private Async Function RunAsync(scenario As String, observed As Observed) As Task
        Dim cliPath = Environment.GetEnvironmentVariable("COPILOT_CLI_PATH")
        Dim workDir = Environment.GetEnvironmentVariable("CONFORMANCE_WORK_DIR")
        ' Report our own timeout before the runner's per-scenario limit kills us.
        Dim limit As Double
        Dim waitSeconds = If(Double.TryParse(Environment.GetEnvironmentVariable("CONFORMANCE_TIMEOUT_SECONDS"), limit),
                             Math.Max(10.0, limit - 20.0), 160.0)

        Dim schema = JsonDocument.Parse(
            "{""type"":""object"",""properties"":{""input"":{""type"":""string"",""description"":""String to encrypt""}},""required"":[""input""]}").RootElement.Clone()
        Dim encryptString As New DefineTool With {
            .Name = "encrypt_string",
            .Description = "Encrypts a string",
            .ParametersSchema = schema,
            .InvocationHandler = Async Function(input As Object, invocation As ToolInvocation) As Task(Of String)
                                     SyncLock observed
                                         observed.ToolCalls.Add(New Dictionary(Of String, Object) From {
                                             {"name", invocation.ToolName},
                                             {"arguments", invocation.Arguments}
                                         })
                                     End SyncLock
                                     If scenario = "tool-progress" Then
                                         ' Best-effort by contract: never throws, also on runtimes without the method.
                                         Await invocation.ReportProgressAsync("encrypting")
                                     End If
                                     Return "HELLO"
                                 End Function
        }

        ' Spawn the CLI over stdio with the inherited environment; no explicit token is needed.
        Using client As New CopilotClient(New CopilotClientOptions With {.CliPath = cliPath, .Cwd = workDir})
            Await client.StartAsync()
            Try
                Dim config As New SessionConfig With {
                    .Model = Model,
                    .OnPermissionRequest = Function(request As PermissionRequest) As Task(Of PermissionResponse)
                                               SyncLock observed
                                                   observed.PermissionRequests.Add(New Dictionary(Of String, Object) From {{"kind", request.Kind}})
                                               End SyncLock
                                               Dim kind = If(scenario = "permission-reject", PermissionDecisionKind.Reject, PermissionDecisionKind.ApproveOnce)
                                               Return Task.FromResult(New PermissionResponse With {.Kind = kind})
                                           End Function
                }
                If scenario = "ask-user" Then
                    config.OnUserInputRequest = Function(request As UserInputRequest) As Task(Of UserInputResponse)
                                                    SyncLock observed
                                                        observed.UserInputRequests.Add(New Dictionary(Of String, Object) From {{"question", request.Question}})
                                                    End SyncLock
                                                    Return Task.FromResult(New UserInputResponse With {.Answer = "Option A", .WasFreeform = False})
                                                End Function
                Else
                    config.Tools = New List(Of DefineTool) From {encryptString}
                End If
                Dim session = Await client.CreateSessionAsync(config)

                Dim idle As New TaskCompletionSource(Of Boolean)(TaskCreationOptions.RunContinuationsAsynchronously)
                Dim lastMessage = ""
                Dim sent = False
                Using session.On(Sub(e As SessionEvent)
                                     ' Sub-agent events never end the main turn.
                                     If Not String.IsNullOrEmpty(e.AgentId) Then Return
                                     If TypeOf e Is AssistantMessageEvent Then
                                         lastMessage = If(DirectCast(e, AssistantMessageEvent).Data?.Content, "")
                                     ElseIf TypeOf e Is ToolExecutionProgressEvent Then
                                         SyncLock observed
                                             observed.ProgressMessages.Add(DirectCast(e, ToolExecutionProgressEvent).Data?.ProgressMessage)
                                         End SyncLock
                                     ElseIf TypeOf e Is SessionErrorEvent Then
                                         If observed.Error Is Nothing Then
                                             observed.Error = $"session.error: {DirectCast(e, SessionErrorEvent).Data?.Message}"
                                         End If
                                     ElseIf TypeOf e Is SessionIdleEvent AndAlso sent Then
                                         idle.TrySetResult(True)
                                     End If
                                 End Sub)
                    sent = True
                    Await session.SendAsync(New MessageOptions With {.Prompt = If(scenario = "ask-user", AskUserPrompt, ToolPrompt)})
                    Dim finished = Await Task.WhenAny(idle.Task, Task.Delay(TimeSpan.FromSeconds(waitSeconds)))
                    If finished IsNot idle.Task AndAlso observed.Error Is Nothing Then
                        observed.Error = $"timed out after {waitSeconds:0}s waiting for session.idle"
                    End If
                    observed.FinalMessage = lastMessage
                End Using
                Await session.DisconnectAsync()
            Finally
                client.StopAsync().GetAwaiter().GetResult()
            End Try
        End Using
    End Function

    Function Main() As Integer
        Dim scenario = If(Environment.GetEnvironmentVariable("CONFORMANCE_SCENARIO"), "")
        Dim observed As New Observed()
        If Not Scenarios.Contains(scenario) Then
            observed.Error = $"unknown scenario '{scenario}'; expected one of {String.Join(", ", Scenarios)}"
        Else
            Try
                RunAsync(scenario, observed).GetAwaiter().GetResult()
            Catch ex As Exception
                Console.Error.WriteLine(ex)
                If observed.Error Is Nothing Then observed.Error = $"{ex.GetType().Name}: {ex.Message}"
            End Try
        End If
        Console.Out.WriteLine("CONFORMANCE_RESULT " & observed.ToJson(scenario))
        Console.Out.Flush()
        Return 0
    End Function

End Module
