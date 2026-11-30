' Copyright (c) Microsoft Corporation. All rights reserved.

' Protocol 4 event-path dispatch and v3.2 features, exercised through the public API against a
' fake CLI that speaks Content-Length framed JSON-RPC over TCP (CopilotClientOptions.CliUrl).

Imports System.Collections.Concurrent
Imports System.IO
Imports System.Net
Imports System.Net.Sockets
Imports System.Text
Imports System.Text.Json
Imports System.Threading
Imports Xunit
Imports GitHub.Copilot.SDK

''' <summary>A fake Copilot CLI: records every request from the SDK and answers it.</summary>
Public Class FakeCli
    Implements IDisposable

    Private ReadOnly _listener As New TcpListener(IPAddress.Loopback, 0)
    Private ReadOnly _received As New List(Of Tuple(Of String, JsonElement))
    Private ReadOnly _responders As New ConcurrentDictionary(Of String, Func(Of JsonElement, String))
    Private ReadOnly _serverRequests As New ConcurrentDictionary(Of Integer, TaskCompletionSource(Of JsonElement))
    Private ReadOnly _writeLock As New Object()
    Private ReadOnly _connected As New ManualResetEventSlim(False)
    Private _stream As NetworkStream
    Private _nextId As Integer = 1000

    Public Sub New()
        _listener.Start()
        Task.Run(AddressOf Serve)
    End Sub

    Public ReadOnly Property Port As Integer
        Get
            Return DirectCast(_listener.LocalEndpoint, IPEndPoint).Port
        End Get
    End Property

    ''' <summary>Answers <paramref name="method"/> with a custom reply: a JSON result, or "error:code:message".</summary>
    Public Sub SetResponder(method As String, responder As Func(Of JsonElement, String))
        _responders(method) = responder
    End Sub

    Private Function DefaultReply(method As String, parameters As JsonElement) As String
        Select Case method
            Case "connect"
                Return "{""ok"":true,""protocolVersion"":4}"
            Case "session.create", "session.resume"
                Return $"{{""sessionId"":{parameters.GetProperty("sessionId").GetRawText()}}}"
            Case "session.permissions.getCapabilities"
                Return "{""assistedApproval"":false,""bypassPermissions"":false}"
            Case "session.tools.handlePendingToolCall", "session.permissions.handlePendingPermissionRequest",
                 "session.ui.handlePendingElicitation", "session.commands.handlePendingCommand",
                 "session.permissions.configure"
                Return "{""success"":true}"
        End Select
        Return "{}"
    End Function

    Private Sub Write(json As String)
        Dim body = Encoding.UTF8.GetBytes(json)
        Dim header = Encoding.ASCII.GetBytes($"Content-Length: {body.Length}" & vbCrLf & vbCrLf)
        SyncLock _writeLock
            _stream.Write(header, 0, header.Length)
            _stream.Write(body, 0, body.Length)
            _stream.Flush()
        End SyncLock
    End Sub

    Private Sub Handle(json As String)
        Dim root = JsonDocument.Parse(json).RootElement.Clone()
        Dim methodElement As JsonElement = Nothing
        Dim idElement As JsonElement = Nothing
        Dim hasMethod = root.TryGetProperty("method", methodElement)
        Dim hasId = root.TryGetProperty("id", idElement)
        If hasMethod Then
            Dim method = methodElement.GetString()
            Dim parameters As JsonElement = Nothing
            If Not root.TryGetProperty("params", parameters) Then parameters = JsonDocument.Parse("{}").RootElement.Clone()
            SyncLock _received
                _received.Add(Tuple.Create(method, parameters))
            End SyncLock
            If hasId Then
                Dim responder As Func(Of JsonElement, String) = Nothing
                Dim reply = If(_responders.TryGetValue(method, responder), responder(parameters), DefaultReply(method, parameters))
                If reply.StartsWith("error:") Then
                    Dim parts = reply.Split({":"c}, 3)
                    Write($"{{""jsonrpc"":""2.0"",""id"":{idElement.GetRawText()},""error"":{{""code"":{parts(1)},""message"":{JsonSerializer.Serialize(parts(2))}}}}}")
                Else
                    Write($"{{""jsonrpc"":""2.0"",""id"":{idElement.GetRawText()},""result"":{reply}}}")
                End If
            End If
        ElseIf hasId Then
            Dim tcs As TaskCompletionSource(Of JsonElement) = Nothing
            If _serverRequests.TryRemove(idElement.GetInt32(), tcs) Then tcs.TrySetResult(root)
        End If
    End Sub

    Private Shared Function ReadHeaderLine(stream As Stream) As String
        Dim bytes As New List(Of Byte)
        Do
            Dim b = stream.ReadByte()
            If b < 0 Then Throw New EndOfStreamException()
            If b = 10 Then Exit Do
            If b <> 13 Then bytes.Add(CByte(b))
        Loop
        Return Encoding.ASCII.GetString(bytes.ToArray())
    End Function

    Private Sub Serve()
        Try
            Dim client = _listener.AcceptTcpClient()
            _stream = client.GetStream()
            _connected.Set()
            Do
                Dim contentLength = -1
                Do
                    Dim line = ReadHeaderLine(_stream)
                    If line.Length = 0 Then
                        If contentLength >= 0 Then Exit Do
                    ElseIf line.StartsWith("Content-Length:", StringComparison.OrdinalIgnoreCase) Then
                        contentLength = Integer.Parse(line.Substring(15).Trim())
                    End If
                Loop
                Dim body(contentLength - 1) As Byte
                Dim filled = 0
                While filled < contentLength
                    Dim n = _stream.Read(body, filled, contentLength - filled)
                    If n <= 0 Then Throw New EndOfStreamException()
                    filled += n
                End While
                Handle(Encoding.UTF8.GetString(body))
            Loop
        Catch
        End Try
    End Sub

    ''' <summary>Every message received for <paramref name="method"/> so far (params).</summary>
    Public Function Received(method As String) As List(Of JsonElement)
        SyncLock _received
            Return _received.Where(Function(m) m.Item1 = method).Select(Function(m) m.Item2).ToList()
        End SyncLock
    End Function

    ''' <summary>Waits until <paramref name="count"/> messages for <paramref name="method"/> arrived.</summary>
    Public Function WaitFor(method As String, Optional count As Integer = 1) As List(Of JsonElement)
        Dim deadline = DateTime.UtcNow.AddSeconds(10)
        Dim result = Received(method)
        While result.Count < count AndAlso DateTime.UtcNow < deadline
            Thread.Sleep(20)
            result = Received(method)
        End While
        If result.Count < count Then Throw New TimeoutException($"Timed out waiting for {count} {method} message(s); got {result.Count}")
        Return result
    End Function

    ''' <summary>Asserts that no <paramref name="method"/> message arrives within a short wait.</summary>
    Public Sub AssertNone(method As String)
        Thread.Sleep(400)
        Assert.Empty(Received(method))
    End Sub

    Public Sub Notify(method As String, parametersJson As String)
        _connected.Wait(10000)
        Write($"{{""jsonrpc"":""2.0"",""method"":""{method}"",""params"":{parametersJson}}}")
    End Sub

    ''' <summary>Broadcasts a session event (<c>session.event</c> with <c>{ sessionId, event }</c>).</summary>
    Public Sub SendEvent(sessionId As String, eventType As String, dataJson As String, Optional extraEnvelopeJson As String = Nothing)
        Dim extra = If(extraEnvelopeJson Is Nothing, "", "," & extraEnvelopeJson)
        Notify("session.event",
               $"{{""sessionId"":""{sessionId}"",""event"":{{""type"":""{eventType}"",""data"":{dataJson},""id"":""{Guid.NewGuid()}"",""timestamp"":""2026-11-25T00:00:00.000Z"",""parentId"":null{extra}}}}}")
    End Sub

    ''' <summary>Sends a server-to-client request and waits for the SDK's response message.</summary>
    Public Function Request(method As String, parametersJson As String) As JsonElement
        _connected.Wait(10000)
        Dim id = Interlocked.Increment(_nextId)
        Dim tcs As New TaskCompletionSource(Of JsonElement)(TaskCreationOptions.RunContinuationsAsynchronously)
        _serverRequests(id) = tcs
        Write($"{{""jsonrpc"":""2.0"",""id"":{id},""method"":""{method}"",""params"":{parametersJson}}}")
        If Not tcs.Task.Wait(10000) Then Throw New TimeoutException($"No response to {method}")
        Return tcs.Task.Result
    End Function

    Public Sub Dispose() Implements IDisposable.Dispose
        Try
            _listener.Stop()
        Catch
        End Try
        Try
            _stream?.Dispose()
        Catch
        End Try
    End Sub

End Class

Public Class ProtocolEventPathTests

    Private Shared Function StartClient(fake As FakeCli) As CopilotClient
        Dim client As New CopilotClient(New CopilotClientOptions With {.CliUrl = $"127.0.0.1:{fake.Port}"})
        client.StartAsync().GetAwaiter().GetResult()
        Return client
    End Function

    Private Shared Function Str(element As JsonElement, name As String) As String
        Return element.GetProperty(name).GetString()
    End Function

    Private Shared Function EncryptTool() As DefineTool
        Return New DefineTool With {
            .Name = "encrypt_string",
            .Description = "Encrypts a string",
            .ParametersSchema = New Dictionary(Of String, Object) From {{"type", "object"}},
            .Handler = Function(input) Task.FromResult(DirectCast(input, JsonElement).GetProperty("input").GetString().ToUpperInvariant())
        }
    End Function

    Private Shared Function ToolRequested(requestId As String, toolName As String) As String
        Return $"{{""requestId"":""{requestId}"",""toolCallId"":""call-1"",""toolName"":""{toolName}"",""arguments"":{{""input"":""Hello""}}}}"
    End Function

    Private Shared Function PermissionRequested(requestId As String, Optional extra As String = "") As String
        Return $"{{""requestId"":""{requestId}"",""permissionRequest"":{{""kind"":""custom-tool"",""toolCallId"":""call-1"",""toolName"":""encrypt_string"",""toolDescription"":""Encrypts a string"",""args"":{{""input"":""Hello""}}}}{extra}}}"
    End Function

    ' ----- A1: custom tools -----

    <Fact>
    Public Sub CreatePayload_DeclaresToolsWithHasHandlerAndPermissionRequest()
        Using fake As New FakeCli(), client = StartClient(fake)
            client.CreateSessionAsync(New SessionConfig With {
                .Tools = New List(Of DefineTool) From {EncryptTool()},
                .OnPermissionRequest = PermissionHandlers.ApproveAll()
            }).GetAwaiter().GetResult()
            Dim create = fake.WaitFor("session.create")(0)
            Dim definition = create.GetProperty("tools").GetProperty("definitions")(0)
            Assert.Equal("encrypt_string", Str(definition, "name"))
            Assert.True(definition.GetProperty("hasHandler").GetBoolean())
            Assert.True(create.GetProperty("permissions").GetProperty("request").GetBoolean())
            Assert.False(String.IsNullOrEmpty(Str(create, "sessionId")))
        End Using
    End Sub

    <Fact>
    Public Sub CreatePayload_WithoutPermissionHandler_SendsRequestFalse()
        Using fake As New FakeCli(), client = StartClient(fake)
            client.CreateSessionAsync(New SessionConfig()).GetAwaiter().GetResult()
            Dim create = fake.WaitFor("session.create")(0)
            Assert.False(create.GetProperty("permissions").GetProperty("request").GetBoolean())
        End Using
    End Sub

    <Fact>
    Public Sub ExternalToolRequested_RunsHandlerAndAnswersHandlePendingToolCall()
        Using fake As New FakeCli(), client = StartClient(fake)
            Dim session = client.CreateSessionAsync(New SessionConfig With {
                .Tools = New List(Of DefineTool) From {EncryptTool()}
            }).GetAwaiter().GetResult()
            fake.SendEvent(session.SessionId, "external_tool.requested", ToolRequested("req-1", "encrypt_string"))
            Dim answer = fake.WaitFor("session.tools.handlePendingToolCall")(0)
            Assert.Equal(session.SessionId, Str(answer, "sessionId"))
            Assert.Equal("req-1", Str(answer, "requestId"))
            Assert.Equal("HELLO", Str(answer, "result"))
        End Using
    End Sub

    <Fact>
    Public Sub ThrowingToolHandler_AnswersWithError()
        Using fake As New FakeCli(), client = StartClient(fake)
            Dim tool As New DefineTool With {
                .Name = "encrypt_string",
                .Description = "Encrypts a string",
                .Handler = Function(input) As Task(Of String)
                               Throw New InvalidOperationException("boom")
                           End Function
            }
            Dim session = client.CreateSessionAsync(New SessionConfig With {.Tools = New List(Of DefineTool) From {tool}}).GetAwaiter().GetResult()
            fake.SendEvent(session.SessionId, "external_tool.requested", ToolRequested("req-1", "encrypt_string"))
            Dim answer = fake.WaitFor("session.tools.handlePendingToolCall")(0)
            Assert.Equal("boom", Str(answer, "error"))
            Assert.False(answer.TryGetProperty("result", Nothing))
        End Using
    End Sub

    <Fact>
    Public Sub ToolsThisSessionDoesNotOwn_AreNeverAnswered()
        Using fake As New FakeCli(), client = StartClient(fake)
            Dim session = client.CreateSessionAsync(New SessionConfig With {
                .Tools = New List(Of DefineTool) From {EncryptTool()}
            }).GetAwaiter().GetResult()
            fake.SendEvent(session.SessionId, "external_tool.requested", ToolRequested("req-1", "someone_elses_tool"))
            fake.SendEvent(session.SessionId, "external_tool.requested",
                           "{""requestId"":""req-2"",""toolCallId"":""c"",""toolName"":""encrypt_string"",""arguments"":{},""hasHandler"":false}")
            fake.AssertNone("session.tools.handlePendingToolCall")
        End Using
    End Sub

    <Fact>
    Public Sub CompletedBeforeAnswerResponse_AndSuccessFalse_DoNotBreakTheAnswer()
        Using fake As New FakeCli(), client = StartClient(fake)
            Dim sessionId As String = Nothing
            fake.SetResponder("session.tools.handlePendingToolCall",
                              Function(parameters)
                                  ' The runtime settles the call before it answers the RPC; another connection won.
                                  fake.SendEvent(sessionId, "external_tool.completed", $"{{""requestId"":""{Str(parameters, "requestId")}""}}")
                                  Return "{""success"":false}"
                              End Function)
            Dim session = client.CreateSessionAsync(New SessionConfig With {
                .Tools = New List(Of DefineTool) From {EncryptTool()}
            }).GetAwaiter().GetResult()
            sessionId = session.SessionId
            fake.SendEvent(session.SessionId, "external_tool.requested", ToolRequested("req-1", "encrypt_string"))
            fake.WaitFor("session.tools.handlePendingToolCall")
            Thread.Sleep(400)
            Dim answers = fake.Received("session.tools.handlePendingToolCall")
            Assert.Single(answers)
            Assert.Equal("HELLO", Str(answers(0), "result"))
        End Using
    End Sub

    ' ----- B1: tool progress -----

    <Fact>
    Public Sub ReportProgressAsync_SendsReportProgress_AndFailureDoesNotFailTheTool()
        Using fake As New FakeCli(), client = StartClient(fake)
            fake.SetResponder("session.tools.reportProgress", Function(p) "error:-32601:Unhandled method session.tools.reportProgress")
            Dim retained As ToolInvocation = Nothing
            Dim tool As New DefineTool With {
                .Name = "encrypt_string",
                .Description = "Encrypts a string",
                .InvocationHandler = Async Function(input, invocation)
                                         retained = invocation
                                         Await invocation.ReportProgressAsync("encrypting")
                                         Return "HELLO"
                                     End Function
            }
            Dim session = client.CreateSessionAsync(New SessionConfig With {.Tools = New List(Of DefineTool) From {tool}}).GetAwaiter().GetResult()
            fake.SendEvent(session.SessionId, "external_tool.requested", ToolRequested("req-9", "encrypt_string"))
            Dim answer = fake.WaitFor("session.tools.handlePendingToolCall")(0)
            Assert.Equal("HELLO", Str(answer, "result"))
            Dim progress = Assert.Single(fake.Received("session.tools.reportProgress"))
            Assert.Equal(session.SessionId, Str(progress, "sessionId"))
            Assert.Equal("req-9", Str(progress, "requestId"))
            Assert.Equal("encrypting", Str(progress, "message"))
            Assert.Equal("req-9", retained.RequestId)
            Assert.Equal("call-1", retained.ToolCallId)
            ' After the handler returned, a retained invocation reports nothing.
            retained.ReportProgressAsync("too late").GetAwaiter().GetResult()
            Thread.Sleep(200)
            Assert.Single(fake.Received("session.tools.reportProgress"))
        End Using
    End Sub

    ' ----- A2: permissions -----

    <Fact>
    Public Sub PermissionRequested_MapsLegacyApprovalToApproveOnce()
        Using fake As New FakeCli(), client = StartClient(fake)
            Dim seen As PermissionRequest = Nothing
            Dim session = client.CreateSessionAsync(New SessionConfig With {
                .OnPermissionRequest = Function(request)
                                           seen = request
                                           Return Task.FromResult(New PermissionResponse With {.Allowed = True})
                                       End Function
            }).GetAwaiter().GetResult()
            fake.SendEvent(session.SessionId, "permission.requested", PermissionRequested("perm-1"))
            Dim answer = fake.WaitFor("session.permissions.handlePendingPermissionRequest")(0)
            Assert.Equal(session.SessionId, Str(answer, "sessionId"))
            Assert.Equal("perm-1", Str(answer, "requestId"))
            Assert.Equal("approve-once", Str(answer.GetProperty("result"), "kind"))
            Assert.Equal("custom-tool", seen.Kind)
            Assert.Equal("encrypt_string", seen.ToolName)
            Assert.Equal("perm-1", seen.RequestId)
        End Using
    End Sub

    <Fact>
    Public Sub PermissionRequested_MapsLegacyDenialsToReject()
        For Each legacy In {"", "denied-interactively-by-user", "denied-by-rules", "deny"}
            Using fake As New FakeCli(), client = StartClient(fake)
                Dim kind = legacy
                Dim session = client.CreateSessionAsync(New SessionConfig With {
                    .OnPermissionRequest = Function(request) Task.FromResult(New PermissionResponse With {
                        .Allowed = False, .Reason = "not today", .Kind = If(kind = "", Nothing, kind)})
                }).GetAwaiter().GetResult()
                fake.SendEvent(session.SessionId, "permission.requested", PermissionRequested("perm-1"))
                Dim result = fake.WaitFor("session.permissions.handlePendingPermissionRequest")(0).GetProperty("result")
                Assert.Equal("reject", Str(result, "kind"))
                Assert.Equal("not today", Str(result, "feedback"))
            End Using
        Next
    End Sub

    <Fact>
    Public Sub ThrowingPermissionHandler_AnswersUserNotAvailable()
        Using fake As New FakeCli(), client = StartClient(fake)
            Dim session = client.CreateSessionAsync(New SessionConfig With {
                .OnPermissionRequest = Function(request) As Task(Of PermissionResponse)
                                           Throw New InvalidOperationException("boom")
                                       End Function
            }).GetAwaiter().GetResult()
            fake.SendEvent(session.SessionId, "permission.requested", PermissionRequested("perm-1"))
            Dim result = fake.WaitFor("session.permissions.handlePendingPermissionRequest")(0).GetProperty("result")
            Assert.Equal("user-not-available", Str(result, "kind"))
        End Using
    End Sub

    <Fact>
    Public Sub PermissionsResolvedByHook_OrNoResult_AreNotAnswered()
        Using fake As New FakeCli(), client = StartClient(fake)
            Dim session = client.CreateSessionAsync(New SessionConfig With {
                .OnPermissionRequest = Function(request) Task.FromResult(New PermissionResponse With {
                    .Kind = If(request.RequestId = "perm-2", PermissionDecisionKind.NoResult, PermissionDecisionKind.ApproveOnce)})
            }).GetAwaiter().GetResult()
            fake.SendEvent(session.SessionId, "permission.requested", PermissionRequested("perm-1", ",""resolvedByHook"":true"))
            fake.SendEvent(session.SessionId, "permission.requested", PermissionRequested("perm-2"))
            fake.AssertNone("session.permissions.handlePendingPermissionRequest")
        End Using
    End Sub

    ' ----- A3: elicitation and slash commands -----

    <Fact>
    Public Sub ElicitationRequested_AnswersHandlePendingElicitation_OrCancelOnFailure()
        Using fake As New FakeCli(), client = StartClient(fake)
            Dim session = client.CreateSessionAsync(New SessionConfig With {
                .OnElicitation = Function(request)
                                     If request.Message = "fail" Then Throw New InvalidOperationException("boom")
                                     Return Task.FromResult(New ElicitationResponse With {
                                         .Action = "accept",
                                         .Content = New Dictionary(Of String, Object) From {{"name", "Mona"}}})
                                 End Function
            }).GetAwaiter().GetResult()
            Dim create = fake.WaitFor("session.create")(0)
            Assert.True(create.GetProperty("interaction").GetProperty("requestElicitation").GetBoolean())
            fake.SendEvent(session.SessionId, "elicitation.requested",
                           "{""requestId"":""el-1"",""message"":""Your name?"",""mode"":""form"",""requestedSchema"":{""type"":""object"",""properties"":{""name"":{""type"":""string""}}}}")
            Dim answer = fake.WaitFor("session.ui.handlePendingElicitation")(0)
            Assert.Equal("el-1", Str(answer, "requestId"))
            Assert.Equal("accept", Str(answer.GetProperty("result"), "action"))
            Assert.Equal("Mona", Str(answer.GetProperty("result").GetProperty("content"), "name"))
            fake.SendEvent(session.SessionId, "elicitation.requested", "{""requestId"":""el-2"",""message"":""fail""}")
            Dim failed = fake.WaitFor("session.ui.handlePendingElicitation", 2)(1)
            Assert.Equal("el-2", Str(failed, "requestId"))
            Assert.Equal("cancel", Str(failed.GetProperty("result"), "action"))
        End Using
    End Sub

    <Fact>
    Public Sub CommandExecute_RunsCommandHandlerAndAnswersHandlePendingCommand()
        Using fake As New FakeCli(), client = StartClient(fake)
            Dim seenArgs As String = Nothing
            Dim session = client.CreateSessionAsync(New SessionConfig With {
                .Commands = New List(Of CommandDefinition) From {
                    New CommandDefinition With {
                        .Name = "deploy",
                        .Description = "Deploy",
                        .Handler = Function(args)
                                       seenArgs = args
                                       If args = "fail" Then Throw New InvalidOperationException("deploy failed")
                                       Return Task.FromResult("ok")
                                   End Function}}
            }).GetAwaiter().GetResult()
            Dim create = fake.WaitFor("session.create")(0)
            Assert.Equal("deploy", Str(create.GetProperty("interaction").GetProperty("commands")(0), "name"))
            fake.SendEvent(session.SessionId, "command.execute",
                           "{""requestId"":""cmd-1"",""command"":""/deploy prod"",""commandName"":""deploy"",""args"":""prod""}")
            Dim ok = fake.WaitFor("session.commands.handlePendingCommand")(0)
            Assert.Equal("cmd-1", Str(ok, "requestId"))
            Assert.False(ok.TryGetProperty("error", Nothing))
            Assert.Equal("prod", seenArgs)
            fake.SendEvent(session.SessionId, "command.execute",
                           "{""requestId"":""cmd-2"",""command"":""/deploy fail"",""commandName"":""deploy"",""args"":""fail""}")
            Assert.Equal("deploy failed", Str(fake.WaitFor("session.commands.handlePendingCommand", 2)(1), "error"))
            fake.SendEvent(session.SessionId, "command.execute",
                           "{""requestId"":""cmd-3"",""command"":""/nope"",""commandName"":""nope"",""args"":""""}")
            Assert.Equal("Unknown command: nope", Str(fake.WaitFor("session.commands.handlePendingCommand", 3)(2), "error"))
        End Using
    End Sub

    ' ----- B2 / B3: MCP deferTools, extension sources and paths -----

    <Fact>
    Public Sub McpOAuthRequired_AsksTheMcpAuthHandlerAndAnswersHandlePendingRequest()
        Using fake As New FakeCli(), client = StartClient(fake)
            Dim session = client.CreateSessionAsync(New SessionConfig With {
                .OnMcpAuthRequest = Function(request) Task.FromResult(If(request.ServerName = "declined", "", "token-123"))
            }).GetAwaiter().GetResult()
            Assert.Equal("mcp.oauth_required", Str(fake.WaitFor("session.eventLog.registerInterest")(0), "eventType"))
            fake.SendEvent(session.SessionId, "mcp.oauth_required",
                           "{""requestId"":""oauth-1"",""serverName"":""github"",""serverUrl"":""https://mcp.example.com"",""reason"":""initial""}")
            Dim answer = fake.WaitFor("session.mcp.oauth.handlePendingRequest")(0)
            Assert.Equal("oauth-1", Str(answer, "requestId"))
            Assert.Equal("token", Str(answer.GetProperty("result"), "kind"))
            Assert.Equal("token-123", Str(answer.GetProperty("result"), "accessToken"))
            fake.SendEvent(session.SessionId, "mcp.oauth_required",
                           "{""requestId"":""oauth-2"",""serverName"":""declined"",""serverUrl"":""https://mcp.example.com"",""reason"":""initial""}")
            Dim declined = fake.WaitFor("session.mcp.oauth.handlePendingRequest", 2)(1)
            Assert.Equal("cancelled", Str(declined.GetProperty("result"), "kind"))
        End Using
    End Sub

    <Fact>
    Public Sub ExtensionSources_SendsOnlySetKeys_AndExtensionPathsIsSentEvenWhenEmpty()
        Using fake As New FakeCli(), client = StartClient(fake)
            Dim session = client.CreateSessionAsync(New SessionConfig With {
                .ExtensionSources = New ExtensionSources With {.Plugins = False},
                .ExtensionPaths = New List(Of String) From {"./ext/extension.mjs"}
            }).GetAwaiter().GetResult()
            Dim create = fake.WaitFor("session.create")(0)
            Assert.Equal("{""plugins"":false}", create.GetProperty("extensionSources").GetRawText())
            Assert.Equal("./ext/extension.mjs", create.GetProperty("extensionPaths")(0).GetString())
            client.ResumeSessionAsync(session.SessionId, New ResumeSessionConfig With {
                .ExtensionPaths = New List(Of String)()
            }).GetAwaiter().GetResult()
            Dim resumed = fake.WaitFor("session.resume")(0)
            Assert.Equal(0, resumed.GetProperty("extensionPaths").GetArrayLength())
            Assert.False(resumed.TryGetProperty("extensionSources", Nothing))
        End Using
    End Sub

    <Fact>
    Public Sub McpServerConfigs_AreSentWithCamelCaseKeysAndDeferTools()
        Using fake As New FakeCli(), client = StartClient(fake)
            client.CreateSessionAsync(New SessionConfig With {
                .McpServers = New Dictionary(Of String, Object) From {
                    {"local", New MCPStdioServerConfig With {.Type = "local", .Command = "npx", .Tools = New List(Of String) From {"*"}, .DeferTools = McpDeferTools.Never}},
                    {"remote", New MCPHttpServerConfig With {.Type = "http", .Url = "https://mcp.example.com", .Timeout = 5000, .DeferTools = McpDeferTools.Auto}},
                    {"plain", New MCPStdioServerConfig With {.Command = "npx"}}
                }
            }).GetAwaiter().GetResult()
            Dim servers = fake.WaitFor("session.create")(0).GetProperty("mcp").GetProperty("servers")
            Assert.Equal("never", Str(servers.GetProperty("local"), "deferTools"))
            Assert.Equal("npx", Str(servers.GetProperty("local"), "command"))
            Assert.Equal("auto", Str(servers.GetProperty("remote"), "deferTools"))
            Assert.Equal(5000, servers.GetProperty("remote").GetProperty("timeout").GetInt32())
            Assert.False(servers.GetProperty("plain").TryGetProperty("deferTools", Nothing))
            Assert.False(servers.GetProperty("plain").TryGetProperty("cwd", Nothing))
        End Using
    End Sub

    ' ----- B4: host policy pre-check -----

    Private Shared Function PreCheckOptions() As HostPolicyPreCheckOptions
        Return New HostPolicyPreCheckOptions With {
            .PolicyRevision = 7,
            .OnRequest = Function(request) Task.FromResult(New HostPolicyPreCheckResult With {
                .Decision = HostPolicyPreCheckDecision.Approve,
                .PolicyRevision = request.PolicyRevision})
        }
    End Function

    <Fact>
    Public Sub HostPolicyPreCheck_IsConfiguredOnlyWhenCapabilityIsTrue_AndAnswersRequests()
        Using fake As New FakeCli(), client = StartClient(fake)
            fake.SetResponder("session.permissions.getCapabilities",
                              Function(p) "{""assistedApproval"":true,""bypassPermissions"":true,""hostPolicyPreCheck"":true}")
            Dim session = client.CreateSessionAsync(New SessionConfig With {.HostPolicyPreCheck = PreCheckOptions()}).GetAwaiter().GetResult()
            Dim create = fake.WaitFor("session.create")(0)
            Assert.False(create.TryGetProperty("hostPolicyPreCheck", Nothing))
            Dim configure = fake.WaitFor("session.permissions.configure")(0)
            Assert.Equal(session.SessionId, Str(configure, "sessionId"))
            Assert.Equal("{""enabled"":true,""policyRevision"":7}", configure.GetProperty("hostPolicyPreCheck").GetRawText())
            Dim response = fake.Request("hostPolicy.preCheck",
                                        $"{{""sessionId"":""{session.SessionId}"",""requestId"":""p-1"",""permissionRequest"":{{""kind"":""read""}},""promptRequest"":{{""kind"":""read""}},""policyRevision"":7}}")
            Dim result = response.GetProperty("result")
            Assert.Equal("approve", Str(result, "decision"))
            Assert.Equal(7L, result.GetProperty("policyRevision").GetInt64())
        End Using
    End Sub

    <Fact>
    Public Sub HostPolicyPreCheck_IsNotConfiguredWhenCapabilityIsMissing()
        Using fake As New FakeCli(), client = StartClient(fake)
            client.CreateSessionAsync(New SessionConfig With {.HostPolicyPreCheck = PreCheckOptions()}).GetAwaiter().GetResult()
            fake.WaitFor("session.permissions.getCapabilities")
            fake.AssertNone("session.permissions.configure")
        End Using
    End Sub

    <Fact>
    Public Sub HostPolicyPreCheck_WithoutOwner_FailsWithInvalidRequest()
        Using fake As New FakeCli(), client = StartClient(fake)
            Dim session = client.CreateSessionAsync(New SessionConfig()).GetAwaiter().GetResult()
            For Each sessionId In {"unknown-session", session.SessionId}
                Dim response = fake.Request("hostPolicy.preCheck",
                                            $"{{""sessionId"":""{sessionId}"",""requestId"":""p-1"",""permissionRequest"":{{}},""promptRequest"":{{}},""policyRevision"":1}}")
                Dim [error] = response.GetProperty("error")
                Assert.Equal(-32600, [error].GetProperty("code").GetInt32())
                Assert.Equal("Host policy pre-check owner is unavailable", Str([error], "message"))
            Next
        End Using
    End Sub

    ' ----- B5 / B6 / B7: commands.list, context board prompt, occurredAt -----

    <Fact>
    Public Sub ListCommandsAsync_SendsIncludeUnavailable_AndParsesTheCatalog()
        Using fake As New FakeCli(), client = StartClient(fake)
            fake.SetResponder("commands.list",
                              Function(p) "{""commands"":[{""name"":""model"",""description"":""Pick a model"",""kind"":""builtin"",""allowDuringAgentExecution"":false,""aliases"":[""m""],""input"":{""hint"":""<model>"",""required"":true}}]}")
            Dim catalog = client.ListCommandsAsync(includeUnavailable:=True).GetAwaiter().GetResult()
            Assert.Equal("{""includeUnavailable"":true}", fake.WaitFor("commands.list")(0).GetRawText())
            Dim command = Assert.Single(catalog.Commands)
            Assert.Equal("model", command.Name)
            Assert.Equal("builtin", command.Kind)
            Assert.Equal("m", command.Aliases(0))
            Assert.True(command.Input.Required)
            client.ListCommandsAsync().GetAwaiter().GetResult()
            Assert.Equal("{}", fake.WaitFor("commands.list", 2)(1).GetRawText())
        End Using
    End Sub

    <Fact>
    Public Sub GetContextBoardConsolidationPromptAsync_ReturnsThePrompt()
        Using fake As New FakeCli(), client = StartClient(fake)
            fake.SetResponder("contextBoard.getConsolidationPrompt", Function(p) "{""prompt"":""Consolidate the board.""}")
            Assert.Equal("Consolidate the board.", client.GetContextBoardConsolidationPromptAsync().GetAwaiter().GetResult())
        End Using
    End Sub

    <Fact>
    Public Sub SessionEvents_CarryOccurredAtAndTypedProgress()
        Using fake As New FakeCli(), client = StartClient(fake)
            Dim session = client.CreateSessionAsync(New SessionConfig()).GetAwaiter().GetResult()
            Dim received As New BlockingCollection(Of SessionEvent)
            session.On(Sub(e As SessionEvent) received.Add(e))
            fake.SendEvent(session.SessionId, "tool.execution_progress",
                           "{""toolCallId"":""call-1"",""progressMessage"":""encrypting""}",
                           """occurredAt"":""2026-11-25T09:59:59Z""")
            Dim evt As SessionEvent = Nothing
            Assert.True(received.TryTake(evt, 10000))
            Dim progress = Assert.IsType(Of ToolExecutionProgressEvent)(evt)
            Assert.Equal("call-1", progress.Data.ToolCallId)
            Assert.Equal("encrypting", progress.Data.ProgressMessage)
            Assert.Equal("2026-11-25T09:59:59Z", progress.OccurredAt)
            Assert.Equal(session.SessionId, progress.SessionId)
        End Using
    End Sub

End Class
