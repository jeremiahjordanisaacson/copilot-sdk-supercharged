' Copyright (c) Microsoft Corporation. All rights reserved.

Imports System.Text.Json
Imports System.Threading

Namespace GitHub.Copilot.SDK

    ''' <summary>
    ''' Represents a single conversation session with the Copilot CLI.
    ''' </summary>
    ''' <remarks>
    ''' Sessions are created via <see cref="CopilotClient.CreateSessionAsync"/> or
    ''' resumed via <see cref="CopilotClient.ResumeSessionAsync"/>.
    ''' Disposing a session releases in-memory resources but preserves session data
    ''' on disk so the conversation can be resumed later.
    ''' Under SDK protocol 4 the runtime broadcasts custom tool calls, permission prompts,
    ''' elicitations, slash commands and MCP OAuth requests as session events
    ''' (<c>external_tool.requested</c>, <c>permission.requested</c>, <c>elicitation.requested</c>,
    ''' <c>command.execute</c>, <c>mcp.oauth_required</c>). The session runs the matching handler
    ''' off the transport's read loop and answers with the corresponding session RPC.
    ''' </remarks>
    Public Class CopilotSession
        Implements IDisposable

        Private ReadOnly _rpc As JsonRpcClient
        Private ReadOnly _eventHandlers As New List(Of Action(Of SessionEvent))
        Private ReadOnly _handlersLock As New Object()
        Private ReadOnly _toolHandlers As New System.Collections.Concurrent.ConcurrentDictionary(Of String, DefineTool)
        Private ReadOnly _pendingShellAuthentications As New System.Collections.Concurrent.ConcurrentDictionary(Of String, CancellationTokenSource)
        ' External tool requests this session is running, keyed by requestId. An entry is removed
        ' (claimed) right before the answer is sent, so a later external_tool.completed for the same
        ' request is not mistaken for a cancellation.
        Private ReadOnly _pendingExternalTools As New System.Collections.Concurrent.ConcurrentDictionary(Of String, Object)
        Private _permissionHandler As PermissionHandler
        Private _exitPlanModeHandler As ExitPlanModeHandler
        Private _traceContextProvider As TraceContextProvider
        Private _subagentStartHandler As Func(Of SubagentStartHookInput, Task(Of SubagentStartHookOutput))
        Private _subagentStopHandler As Func(Of SubagentStopHookInput, Task(Of SubagentStopHookOutput))
        Private _shellAuthenticationHandler As ShellAuthenticationHandler
        Private _storeMemoryHandler As Func(Of StoredMemory, Task)
        Private _userInputHandler As Func(Of UserInputRequest, Task(Of UserInputResponse))
        Private _elicitationHandler As Func(Of ElicitationRequest, Task(Of ElicitationResponse))
        Private _commands As New Dictionary(Of String, CommandDefinition)
        Private _mcpAuthHandler As Func(Of McpAuthRequest, Task(Of String))
        Private _hostPolicyPreCheckHandler As Func(Of HostPolicyPreCheckRequest, Task(Of HostPolicyPreCheckResult))
        Private _eventSubscription As IDisposable
        Private _onDetached As Action
        Private _disconnected As Boolean = False
        Private _disposed As Boolean = False

        ''' <summary>Gets the unique identifier for this session.</summary>
        Public ReadOnly Property SessionId As String

        ''' <summary>Gets the path to the session workspace directory (Nothing if infinite sessions are disabled).</summary>
        Public Property WorkspacePath As String

        ''' <summary>Gets the capabilities reported by the host for this session.</summary>
        Public Property Capabilities As SessionCapabilities

        ''' <summary>
        ''' Initializes a new session instance.
        ''' </summary>
        Friend Sub New(sessionId As String, rpc As JsonRpcClient, Optional workspacePath As String = Nothing)
            Me.SessionId = sessionId
            _rpc = rpc
            Me.WorkspacePath = workspacePath
            Me.Capabilities = New SessionCapabilities()

            SetupNotificationHandlers()
        End Sub

        ' -----------------------------------------------------------------------
        '  Send
        ' -----------------------------------------------------------------------

        ''' <summary>
        ''' Sends a message to the session and returns the message ID.
        ''' </summary>
        ''' <param name="options">Message options including the prompt.</param>
        ''' <param name="cancellationToken">Cancellation token.</param>
        ''' <returns>The message ID for correlation.</returns>
        Public Async Function SendAsync(options As MessageOptions, Optional cancellationToken As CancellationToken = Nothing) As Task(Of String)
            ThrowIfDisposed()

            Dim request As New SendMessageRequest With {
                .SessionId = SessionId,
                .Prompt = options.Prompt,
                .Attachments = options.Attachments,
                .Mode = options.Mode,
                .AgentMode = options.AgentMode,
                .DisplayPrompt = options.DisplayPrompt,
                .RequestHeaders = options.RequestHeaders,
                .Source = options.Source,
                .ResponseFormat = BuildResponseFormat(options.ResponseSchema),
                .ClientTurnId = options.ClientTurnId
            }

            Dim response = Await _rpc.InvokeAsync(Of SendMessageResponse)("session.send", request, cancellationToken)
            Return response.MessageId
        End Function

        ''' <summary>
        ''' Builds the structured-output <c>responseFormat</c> for a JSON Schema
        ''' (<c>{type:"json_schema", jsonSchema:{name:"response", strict:true, schema}}</c>).
        ''' Returns Nothing when no schema is set.
        ''' </summary>
        Friend Shared Function BuildResponseFormat(schema As Object) As Dictionary(Of String, Object)
            If schema Is Nothing Then Return Nothing
            Return New Dictionary(Of String, Object) From {
                {"type", "json_schema"},
                {"jsonSchema", New Dictionary(Of String, Object) From {
                    {"name", "response"},
                    {"strict", True},
                    {"schema", schema}
                }}
            }
        End Function

        ''' <summary>
        ''' Sends a message and waits until the session becomes idle.
        ''' </summary>
        ''' <param name="options">Message options including the prompt.</param>
        ''' <param name="timeout">How long to wait (default: 60 seconds).</param>
        ''' <param name="cancellationToken">Cancellation token.</param>
        ''' <returns>The final assistant message, or Nothing if none was received.</returns>
        Public Async Function SendAndWaitAsync(
            options As MessageOptions,
            Optional timeout As TimeSpan? = Nothing,
            Optional cancellationToken As CancellationToken = Nothing
        ) As Task(Of AssistantMessageEvent)

            ThrowIfDisposed()

            Dim effectiveTimeout = If(timeout, TimeSpan.FromSeconds(60))
            Dim tcs As New TaskCompletionSource(Of AssistantMessageEvent)(TaskCreationOptions.RunContinuationsAsynchronously)
            Dim lastMessage As AssistantMessageEvent = Nothing

            Dim handler As Action(Of SessionEvent) = Sub(evt)
                                                         If TypeOf evt Is AssistantMessageEvent Then
                                                             lastMessage = DirectCast(evt, AssistantMessageEvent)
                                                         ElseIf TypeOf evt Is SessionIdleEvent Then
                                                             tcs.TrySetResult(lastMessage)
                                                         ElseIf TypeOf evt Is SessionErrorEvent Then
                                                             Dim errEvt = DirectCast(evt, SessionErrorEvent)
                                                             Dim msg = If(errEvt.Data?.Message, "session error")
                                                             tcs.TrySetException(New InvalidOperationException($"Session error: {msg}"))
                                                         End If
                                                     End Sub

            Dim subscription = [On](handler)

            Try
                Await SendAsync(options, cancellationToken)

                Using cts = CancellationTokenSource.CreateLinkedTokenSource(cancellationToken)
                    cts.CancelAfter(effectiveTimeout)

                    Using reg = cts.Token.Register(Sub()
                                                       If cancellationToken.IsCancellationRequested Then
                                                           tcs.TrySetCanceled(cancellationToken)
                                                       Else
                                                           tcs.TrySetException(New TimeoutException(
                                                               $"SendAndWaitAsync timed out after {effectiveTimeout}"))
                                                       End If
                                                   End Sub)
                        Return Await tcs.Task
                    End Using
                End Using
            Finally
                subscription.Dispose()
            End Try
        End Function

        ' -----------------------------------------------------------------------
        '  Event subscription
        ' -----------------------------------------------------------------------

        ''' <summary>
        ''' Registers a callback for session events.
        ''' </summary>
        ''' <param name="handler">Callback invoked for each event.</param>
        ''' <returns>An <see cref="IDisposable"/> that unsubscribes when disposed.</returns>
        Public Function [On](handler As Action(Of SessionEvent)) As IDisposable
            SyncLock _handlersLock
                _eventHandlers.Add(handler)
            End SyncLock

            Return New EventSubscription(Sub()
                                             SyncLock _handlersLock
                                                 _eventHandlers.Remove(handler)
                                             End SyncLock
                                         End Sub)
        End Function

        ''' <summary>
        ''' Registers a callback for a specific event type.
        ''' </summary>
        ''' <typeparam name="T">The event type to listen for.</typeparam>
        ''' <param name="handler">Callback invoked when a matching event arrives.</param>
        ''' <returns>An <see cref="IDisposable"/> that unsubscribes when disposed.</returns>
        Public Function [On](Of T As SessionEvent)(handler As Action(Of T)) As IDisposable
            Return [On](Sub(evt)
                            If TypeOf evt Is T Then
                                handler(DirectCast(evt, T))
                            End If
                        End Sub)
        End Function

        ' -----------------------------------------------------------------------
        '  Tool registration
        ' -----------------------------------------------------------------------

        ''' <summary>
        ''' Registers a tool handler that the assistant can invoke. Its handler runs when the runtime
        ''' broadcasts <c>external_tool.requested</c> for the tool name.
        ''' </summary>
        ''' <param name="tool">The tool definition.</param>
        Public Sub RegisterTool(tool As DefineTool)
            If tool Is Nothing Then Throw New ArgumentNullException(NameOf(tool))
            _toolHandlers(tool.Name) = tool
        End Sub

        ''' <summary>
        ''' Registers a permission handler for this session.
        ''' </summary>
        Public Sub SetPermissionHandler(handler As PermissionHandler)
            _permissionHandler = handler
        End Sub

        ''' <summary>
        ''' Registers a handler for exit-plan-mode requests.
        ''' </summary>
        Friend Sub RegisterExitPlanModeHandler(handler As ExitPlanModeHandler)
            _exitPlanModeHandler = handler
        End Sub

        ''' <summary>
        ''' Handles an exit-plan-mode request from the CLI.
        ''' </summary>
        Friend Async Function HandleExitPlanModeRequest(request As ExitPlanModeRequest) As Task(Of ExitPlanModeResult)
            If _exitPlanModeHandler Is Nothing Then
                Return New ExitPlanModeResult With {.Approved = True}
            End If
            Return Await _exitPlanModeHandler(request)
        End Function

        ''' <summary>
        ''' Sets the W3C Trace Context provider.
        ''' </summary>
        Friend Sub SetTraceContextProvider(provider As TraceContextProvider)
            _traceContextProvider = provider
        End Sub

        ' -----------------------------------------------------------------------
        '  Session lifecycle
        ' -----------------------------------------------------------------------

        ''' <summary>
        ''' Aborts the current in-flight operation.
        ''' </summary>
        Public Async Function AbortAsync(Optional cancellationToken As CancellationToken = Nothing) As Task
            ThrowIfDisposed()
            Await _rpc.InvokeAsync(Of Object)("session.abort", New With {.sessionId = SessionId}, cancellationToken)
        End Function

        ''' <summary>
        ''' Retrieves the conversation message history.
        ''' </summary>
        Public Async Function GetMessagesAsync(Optional cancellationToken As CancellationToken = Nothing) As Task(Of List(Of Object))
            ThrowIfDisposed()
            Return Await _rpc.InvokeAsync(Of List(Of Object))("session.getMessages", New With {.sessionId = SessionId}, cancellationToken)
        End Function

        ''' <summary>
        ''' Disconnects from this session without deleting server-side data. Sends
        ''' <c>session.detach</c> (falling back to <c>session.destroy</c> on older CLIs) so the
        ''' session can be resumed later.
        ''' </summary>
        Public Async Function DisconnectAsync(Optional cancellationToken As CancellationToken = Nothing) As Task
            ThrowIfDisposed()
            Dim request = New With {.sessionId = SessionId}
            Dim fallback = False
            Try
                Await _rpc.InvokeAsync(Of Object)("session.detach", request, cancellationToken)
            Catch ex As JsonRpcException When ex.Code = -32601
                fallback = True
            End Try
            If fallback Then
                Await _rpc.InvokeAsync(Of Object)("session.destroy", request, cancellationToken)
            End If
            MarkDisconnected()
            CancelPendingShellAuthentications()
            Dim onDetached = _onDetached
            _onDetached = Nothing
            onDetached?.Invoke()
        End Function

        ''' <summary>
        ''' Changes the Auto routing preference without changing the selected model (experimental).
        ''' Pass Nothing to return to the default Auto routing. Returns the runtime's acknowledgement.
        ''' </summary>
        Public Async Function SetAutoTierAsync(autoTier As String, Optional cancellationToken As CancellationToken = Nothing) As Task(Of JsonElement)
            ThrowIfDisposed()
            Dim request As New Dictionary(Of String, Object) From {
                {"sessionId", SessionId},
                {"autoTier", autoTier}
            }
            Return Await _rpc.InvokeAsync(Of JsonElement)("session.model.switchAutoTier", request, cancellationToken)
        End Function

        ''' <summary>
        ''' Gets the managed (enterprise) settings in effect for this session.
        ''' </summary>
        Public Async Function GetManagedSettingsAsync(Optional cancellationToken As CancellationToken = Nothing) As Task(Of JsonElement)
            ThrowIfDisposed()
            Return Await _rpc.InvokeAsync(Of JsonElement)(
                "session.managedSettings.get", New With {.sessionId = SessionId}, cancellationToken)
        End Function

        ''' <summary>
        ''' Re-runs the managed-settings policy helper for this session and returns the resolved settings.
        ''' </summary>
        Public Async Function RecheckPolicyHelperAsync(Optional cancellationToken As CancellationToken = Nothing) As Task(Of JsonElement)
            ThrowIfDisposed()
            Return Await _rpc.InvokeAsync(Of JsonElement)(
                "session.managedSettings.recheckPolicyHelper", New With {.sessionId = SessionId}, cancellationToken)
        End Function

        ''' <summary>
        ''' Changes the session's permission mode (see <see cref="PermissionMode"/>). When the runtime
        ''' refuses the change, <see cref="PermissionModeSetResult.Success"/> is False and
        ''' <see cref="PermissionModeSetResult.Reason"/> may be <see cref="PermissionModeRefusalReason.ManagedPolicy"/>.
        ''' </summary>
        Public Async Function SetPermissionModeAsync(mode As String, Optional cancellationToken As CancellationToken = Nothing) As Task(Of PermissionModeSetResult)
            ThrowIfDisposed()
            Return Await _rpc.InvokeAsync(Of PermissionModeSetResult)(
                "session.permissions.setMode", New With {.sessionId = SessionId, .mode = mode}, cancellationToken)
        End Function

        ''' <summary>
        ''' Gets the session's permission capabilities (<c>session.permissions.getCapabilities</c>, experimental).
        ''' </summary>
        Public Async Function GetPermissionCapabilitiesAsync(Optional cancellationToken As CancellationToken = Nothing) As Task(Of PermissionsCapabilities)
            ThrowIfDisposed()
            Dim result = Await _rpc.InvokeAsync(Of PermissionsCapabilities)(
                "session.permissions.getCapabilities",
                New Dictionary(Of String, Object) From {{"sessionId", SessionId}},
                cancellationToken)
            Return If(result, New PermissionsCapabilities())
        End Function

        ''' <summary>
        ''' Patches the session's permission policy (<c>session.permissions.configure</c>, experimental).
        ''' Only the members that are set are sent. Returns the runtime's <c>success</c> flag.
        ''' </summary>
        Public Async Function ConfigurePermissionsAsync(
            parameters As PermissionsConfigureParams,
            Optional cancellationToken As CancellationToken = Nothing) As Task(Of Boolean)

            ThrowIfDisposed()
            If parameters Is Nothing Then Throw New ArgumentNullException(NameOf(parameters))
            Dim payload = parameters.ToWire()
            payload("sessionId") = SessionId
            Dim result = Await _rpc.InvokeAsync(Of JsonElement)("session.permissions.configure", payload, cancellationToken)
            Dim success As JsonElement = Nothing
            Return result.ValueKind = JsonValueKind.Object AndAlso
                   result.TryGetProperty("success", success) AndAlso
                   success.ValueKind = JsonValueKind.True
        End Function

        ' -----------------------------------------------------------------------
        '  Host callbacks (hooks, shell authentication, memory store)
        ' -----------------------------------------------------------------------

        ''' <summary>Registers the sub-agent lifecycle hooks for this session.</summary>
        Friend Sub SetSubagentHooks(onStart As Func(Of SubagentStartHookInput, Task(Of SubagentStartHookOutput)),
                                    onStop As Func(Of SubagentStopHookInput, Task(Of SubagentStopHookOutput)))
            _subagentStartHandler = onStart
            _subagentStopHandler = onStop
        End Sub

        ''' <summary>Registers the shell authentication handler for this session.</summary>
        Friend Sub SetShellAuthenticationHandler(handler As ShellAuthenticationHandler)
            _shellAuthenticationHandler = handler
        End Sub

        ''' <summary>Registers the store-memory callback for this session.</summary>
        Friend Sub SetMemoryStoreHandler(handler As Func(Of StoredMemory, Task))
            _storeMemoryHandler = handler
        End Sub

        ''' <summary>Registers the user input (ask_user) handler for this session.</summary>
        Friend Sub SetUserInputHandler(handler As Func(Of UserInputRequest, Task(Of UserInputResponse)))
            _userInputHandler = handler
        End Sub

        ''' <summary>Registers a callback run once after the session is detached.</summary>
        Friend Sub SetDetachedCallback(callback As Action)
            _onDetached = callback
        End Sub

        ''' <summary>Registers the elicitation handler (<c>elicitation.requested</c>).</summary>
        Friend Sub SetElicitationHandler(handler As Func(Of ElicitationRequest, Task(Of ElicitationResponse)))
            _elicitationHandler = handler
        End Sub

        ''' <summary>Registers the slash commands this session runs (<c>command.execute</c>).</summary>
        Friend Sub SetCommands(commands As List(Of CommandDefinition))
            Dim byName As New Dictionary(Of String, CommandDefinition)
            If commands IsNot Nothing Then
                For Each definition In commands
                    If definition IsNot Nothing AndAlso Not String.IsNullOrEmpty(definition.Name) Then byName(definition.Name) = definition
                Next
            End If
            _commands = byName
        End Sub

        ''' <summary>Registers the MCP OAuth handler (<c>mcp.oauth_required</c>).</summary>
        Friend Sub SetMcpAuthHandler(handler As Func(Of McpAuthRequest, Task(Of String)))
            _mcpAuthHandler = handler
        End Sub

        ''' <summary>Registers the host policy pre-check handler (<c>hostPolicy.preCheck</c>).</summary>
        Friend Sub SetHostPolicyPreCheckHandler(handler As Func(Of HostPolicyPreCheckRequest, Task(Of HostPolicyPreCheckResult)))
            _hostPolicyPreCheckHandler = handler
        End Sub

        ''' <summary>
        ''' Answers a <c>hostPolicy.preCheck</c> request. Without a handler (or after a disconnect) the
        ''' request fails with -32600 "Host policy pre-check owner is unavailable".
        ''' </summary>
        Friend Async Function HandleHostPolicyPreCheckAsync(request As HostPolicyPreCheckRequest) As Task(Of HostPolicyPreCheckResult)
            Dim handler = _hostPolicyPreCheckHandler
            If handler Is Nothing OrElse _disconnected Then
                Throw New RpcRequestException(-32600, "Host policy pre-check owner is unavailable")
            End If
            Dim result = Await handler(request)
            If result Is Nothing Then Throw New InvalidOperationException("Host policy pre-check handler returned no result")
            Return result
        End Function

        ''' <summary>Whether the session was disconnected.</summary>
        Friend ReadOnly Property IsDisconnected As Boolean
            Get
                Return _disconnected
            End Get
        End Property

        ''' <summary>
        ''' Stops answering broadcast requests: pending tool calls are dropped, the host policy
        ''' pre-check is cleared, and later progress reports do nothing.
        ''' </summary>
        Friend Sub MarkDisconnected()
            _disconnected = True
            _hostPolicyPreCheckHandler = Nothing
            _pendingExternalTools.Clear()
        End Sub

        ''' <summary>
        ''' Dispatches a <c>hooks.invoke</c> request. Returns the hook output wire payload, or
        ''' Nothing when no hook handled the request.
        ''' </summary>
        Friend Async Function HandleHooksInvokeAsync(hookType As String, input As JsonElement) As Task(Of Object)
            If input.ValueKind <> JsonValueKind.Object Then Return Nothing
            Select Case hookType
                Case "subagentStart"
                    Dim handler = _subagentStartHandler
                    If handler Is Nothing Then Return Nothing
                    Dim payload = JsonSerializer.Deserialize(Of SubagentStartHookInput)(input.GetRawText())
                    Dim output = Await handler(payload)
                    Return output?.ToWire()
                Case "subagentStop"
                    Dim handler = _subagentStopHandler
                    If handler Is Nothing Then Return Nothing
                    Dim payload = JsonSerializer.Deserialize(Of SubagentStopHookInput)(input.GetRawText())
                    Dim output = Await handler(payload)
                    Return output?.ToWire()
            End Select
            Return Nothing
        End Function

        ''' <summary>
        ''' Answers a <c>shellAuthentication.request</c>. Cancels when no handler is registered, the
        ''' request id is already pending, the handler fails, or the request is cancelled first.
        ''' </summary>
        Friend Async Function HandleShellAuthenticationAsync(request As ShellAuthenticationRequest) As Task(Of ShellAuthenticationResponse)
            Dim handler = _shellAuthenticationHandler
            If handler Is Nothing Then Return ShellAuthenticationResponse.Cancel()
            Dim cts As New CancellationTokenSource()
            If Not _pendingShellAuthentications.TryAdd(request.RequestId, cts) Then
                cts.Dispose()
                Return ShellAuthenticationResponse.Cancel()
            End If
            Try
                Dim answer = handler(request, cts.Token)
                Dim cancelled = Task.Delay(Timeout.Infinite, cts.Token)
                Dim winner = Await Task.WhenAny(answer, cancelled)
                If cts.IsCancellationRequested OrElse winner IsNot answer OrElse answer.Status <> TaskStatus.RanToCompletion Then
                    Return ShellAuthenticationResponse.Cancel()
                End If
                Return If(answer.Result, ShellAuthenticationResponse.Cancel())
            Catch
                Return ShellAuthenticationResponse.Cancel()
            Finally
                Dim removed As CancellationTokenSource = Nothing
                _pendingShellAuthentications.TryRemove(request.RequestId, removed)
                Try
                    cts.Cancel()
                Catch
                End Try
                cts.Dispose()
            End Try
        End Function

        ''' <summary>Cancels a pending shell authentication prompt (<c>shellAuthentication.cancel</c>).</summary>
        Friend Sub CancelShellAuthentication(requestId As String)
            Dim cts As CancellationTokenSource = Nothing
            If requestId IsNot Nothing AndAlso _pendingShellAuthentications.TryGetValue(requestId, cts) Then
                Try
                    cts.Cancel()
                Catch
                End Try
            End If
        End Sub

        Private Sub CancelPendingShellAuthentications()
            For Each pending In _pendingShellAuthentications.Values
                Try
                    pending.Cancel()
                Catch
                End Try
            Next
        End Sub

        ''' <summary>Delivers a <c>memoryStore.store</c> request to the store-memory callback.</summary>
        Friend Async Function HandleMemoryStoreAsync(memory As StoredMemory) As Task
            Dim handler = _storeMemoryHandler
            If handler Is Nothing Then
                Throw New InvalidOperationException("No memory store is registered for this session")
            End If
            Await handler(memory)
        End Function

        ''' <summary>
        ''' Answers a <c>userInput.request</c> with the registered handler. Fails (a JSON-RPC error)
        ''' when no handler is registered or the handler returns Nothing.
        ''' </summary>
        Friend Async Function HandleUserInputRequestAsync(request As UserInputRequest) As Task(Of UserInputResponse)
            Dim handler = _userInputHandler
            If handler Is Nothing Then
                Throw New InvalidOperationException("User input requested but no handler registered")
            End If
            Dim response = Await handler(request)
            If response Is Nothing Then
                Throw New InvalidOperationException("User input handler returned no response")
            End If
            Return response
        End Function

        ' -----------------------------------------------------------------------
        '  Internal notification routing (SDK protocol 4 event path)
        ' -----------------------------------------------------------------------

        Private Sub SetupNotificationHandlers()
            _eventSubscription = _rpc.OnNotification("session.event", AddressOf OnSessionEventNotification)
        End Sub

        ''' <summary>
        ''' Handles a <c>session.event</c> notification (<c>{ sessionId, event }</c>): broadcast requests
        ''' start their handlers off the read loop, then subscribers see the event.
        ''' </summary>
        Private Sub OnSessionEventNotification(params As JsonElement)
            If params.ValueKind <> JsonValueKind.Object Then Return
            Dim eventElement As JsonElement = Nothing
            If Not params.TryGetProperty("event", eventElement) OrElse eventElement.ValueKind <> JsonValueKind.Object Then
                eventElement = params
            End If
            Dim eventSessionId = ReadString(params, "sessionId")
            If eventSessionId Is Nothing Then eventSessionId = ReadString(eventElement, "sessionId")
            If eventSessionId <> SessionId Then Return
            eventElement = eventElement.Clone()

            Dim eventType = ReadString(eventElement, "type")
            Dim data As JsonElement = Nothing
            If Not _disconnected AndAlso eventType IsNot Nothing AndAlso
               eventElement.TryGetProperty("data", data) AndAlso data.ValueKind = JsonValueKind.Object Then
                HandleBroadcastEvent(eventType, data)
            End If

            Dim evt = DeserializeEvent(eventElement)
            If evt Is Nothing Then Return
            evt.SessionId = eventSessionId
            DispatchEvent(evt)
        End Sub

        Private Sub DispatchEvent(evt As SessionEvent)
            Dim snapshot As Action(Of SessionEvent)()
            SyncLock _handlersLock
                snapshot = _eventHandlers.ToArray()
            End SyncLock

            For Each handler In snapshot
                Try
                    handler(evt)
                Catch
                    ' Swallow handler exceptions
                End Try
            Next
        End Sub

        Private Function DeserializeEvent(eventElement As JsonElement) As SessionEvent
            Try
                Dim typeProp As JsonElement = Nothing
                If Not eventElement.TryGetProperty("type", typeProp) Then Return Nothing

                Dim eventType = typeProp.GetString()
                Dim raw = eventElement.GetRawText()

                Select Case eventType
                    Case "assistant.message"
                        Return JsonSerializer.Deserialize(Of AssistantMessageEvent)(raw)
                    Case "assistant.message_delta"
                        Return JsonSerializer.Deserialize(Of AssistantMessageDeltaEvent)(raw)
                    Case "assistant.reasoning"
                        Return JsonSerializer.Deserialize(Of AssistantReasoningEvent)(raw)
                    Case "session.idle"
                        Return JsonSerializer.Deserialize(Of SessionIdleEvent)(raw)
                    Case "session.error"
                        Return JsonSerializer.Deserialize(Of SessionErrorEvent)(raw)
                    Case "session.compaction_start"
                        Return JsonSerializer.Deserialize(Of SessionCompactionStartEvent)(raw)
                    Case "session.compaction_complete"
                        Return JsonSerializer.Deserialize(Of SessionCompactionCompleteEvent)(raw)
                    Case "tool.shell_output"
                        Return JsonSerializer.Deserialize(Of ToolShellOutputEvent)(raw)
                    Case "tool.execution_progress"
                        Return JsonSerializer.Deserialize(Of ToolExecutionProgressEvent)(raw)
                    Case Else
                        Return JsonSerializer.Deserialize(Of SessionEvent)(raw)
                End Select
            Catch
                Return Nothing
            End Try
        End Function

        Private Shared Function ReadString(element As JsonElement, name As String) As String
            Dim prop As JsonElement = Nothing
            If element.ValueKind = JsonValueKind.Object AndAlso element.TryGetProperty(name, prop) AndAlso
               prop.ValueKind = JsonValueKind.String Then
                Return prop.GetString()
            End If
            Return Nothing
        End Function

        Private Shared Function ReadBool(element As JsonElement, name As String) As Boolean?
            Dim prop As JsonElement = Nothing
            If element.ValueKind = JsonValueKind.Object AndAlso element.TryGetProperty(name, prop) Then
                If prop.ValueKind = JsonValueKind.True Then Return True
                If prop.ValueKind = JsonValueKind.False Then Return False
            End If
            Return Nothing
        End Function

        Private Shared Function ReadElement(element As JsonElement, name As String) As JsonElement?
            Dim prop As JsonElement = Nothing
            If element.ValueKind = JsonValueKind.Object AndAlso element.TryGetProperty(name, prop) AndAlso
               prop.ValueKind <> JsonValueKind.Null Then
                Return prop.Clone()
            End If
            Return Nothing
        End Function

        Private Shared Function ErrorMessage(ex As Exception) As String
            Dim inner = If(TypeOf ex Is AggregateException AndAlso ex.InnerException IsNot Nothing, ex.InnerException, ex)
            ' An empty error reads as no error, so the call would count as a success.
            Return If(String.IsNullOrEmpty(inner.Message), inner.GetType().Name, inner.Message)
        End Function

        Private Function SessionPayload(requestId As String) As Dictionary(Of String, Object)
            Return New Dictionary(Of String, Object) From {
                {"sessionId", SessionId},
                {"requestId", requestId}
            }
        End Function

        ''' <summary>
        ''' Sends a session RPC whose answer may be <c>{ success: false }</c> (another connection answered
        ''' first, or the request is gone). That is not an error and is not raised.
        ''' </summary>
        Private Async Function SendAnswerAsync(method As String, payload As Dictionary(Of String, Object)) As Task
            Await _rpc.InvokeAsync(Of JsonElement)(method, payload)
        End Function

        ''' <summary>Handles broadcast request events. Handlers run on the thread pool, never on the read loop.</summary>
        Private Sub HandleBroadcastEvent(eventType As String, data As JsonElement)
            Select Case eventType
                Case "external_tool.requested"
                    OnExternalToolRequested(data)
                Case "external_tool.completed"
                    ' Still running and not claimed: stop tracking it, so it is not answered.
                    Dim requestId = ReadString(data, "requestId")
                    Dim removed As Object = Nothing
                    If requestId IsNot Nothing Then _pendingExternalTools.TryRemove(requestId, removed)
                Case "permission.requested"
                    OnPermissionRequested(data)
                Case "elicitation.requested"
                    OnElicitationRequested(data)
                Case "command.execute"
                    OnCommandExecute(data)
                Case "mcp.oauth_required"
                    OnMcpOAuthRequired(data)
            End Select
        End Sub

        ' ----- custom tools -----

        Private Sub OnExternalToolRequested(data As JsonElement)
            ' Another connection may own the tool: never answer for a tool this session lacks.
            If ReadBool(data, "hasHandler").GetValueOrDefault(True) = False Then Return
            Dim requestId = ReadString(data, "requestId")
            Dim toolName = ReadString(data, "toolName")
            If requestId Is Nothing OrElse toolName Is Nothing Then Return
            Dim tool As DefineTool = Nothing
            If Not _toolHandlers.TryGetValue(toolName, tool) Then Return
            If tool.Handler Is Nothing AndAlso tool.InvocationHandler Is Nothing Then Return
            Dim claim As New Object()
            ' A requestId already in flight is a duplicate.
            If Not _pendingExternalTools.TryAdd(requestId, claim) Then Return
            Dim toolCallId = If(ReadString(data, "toolCallId"), "")
            Dim argumentsElement = ReadElement(data, "arguments")
            Dim arguments = If(argumentsElement.HasValue, argumentsElement.Value, New JsonElement())
            Task.Run(Function() ExecuteToolAndRespondAsync(requestId, toolCallId, toolName, arguments, tool, claim))
        End Sub

        Private Function ClaimExternalTool(requestId As String, claim As Object) As Boolean
            Return Not _disconnected AndAlso
                   _pendingExternalTools.TryRemove(New KeyValuePair(Of String, Object)(requestId, claim))
        End Function

        Private Async Function SendToolAnswerAsync(requestId As String, key As String, value As Object) As Task
            Dim payload = SessionPayload(requestId)
            payload(key) = value
            Await SendAnswerAsync("session.tools.handlePendingToolCall", payload)
        End Function

        Private Async Function ExecuteToolAndRespondAsync(
            requestId As String,
            toolCallId As String,
            toolName As String,
            arguments As JsonElement,
            tool As DefineTool,
            claim As Object) As Task

            Try
                Dim invocation As New ToolInvocation(
                    Async Function(message As String) As Task
                        If _disconnected Then Return
                        Dim payload = SessionPayload(requestId)
                        payload("message") = message
                        ' Progress is best-effort: older runtimes answer method-not-found.
                        Try
                            Await SendAnswerAsync("session.tools.reportProgress", payload)
                        Catch
                        End Try
                    End Function) With {
                    .SessionId = SessionId,
                    .ToolCallId = toolCallId,
                    .ToolName = toolName,
                    .Arguments = arguments,
                    .RequestId = requestId
                }

                Dim result As String = Nothing
                Dim failure As String = Nothing
                Try
                    If tool.InvocationHandler IsNot Nothing Then
                        result = Await tool.InvocationHandler(arguments, invocation)
                    Else
                        result = Await tool.Handler(arguments)
                    End If
                Catch ex As Exception
                    failure = ErrorMessage(ex)
                Finally
                    ' A handler can keep its invocation: reports after it returned do nothing.
                    invocation.Disable()
                End Try

                ' Answer only a call this session still owns (external_tool.completed or a disconnect
                ' stops tracking it).
                If Not ClaimExternalTool(requestId, claim) Then Return
                Dim deliveryFailure As String = Nothing
                Try
                    If failure Is Nothing Then
                        Await SendToolAnswerAsync(requestId, "result", If(result, ""))
                    Else
                        Await SendToolAnswerAsync(requestId, "error", failure)
                    End If
                Catch ex As Exception
                    deliveryFailure = ErrorMessage(ex)
                End Try
                If deliveryFailure IsNot Nothing AndAlso Not _disconnected Then
                    ' The runtime is still waiting on the call: answer it with the delivery failure.
                    Try
                        Await SendToolAnswerAsync(requestId, "error", deliveryFailure)
                    Catch
                    End Try
                End If
            Catch
                ' Never let a background failure escape.
            Finally
                _pendingExternalTools.TryRemove(New KeyValuePair(Of String, Object)(requestId, claim))
            End Try
        End Function

        ' ----- permissions -----

        Private Sub OnPermissionRequested(data As JsonElement)
            ' Already resolved by a permissionRequest hook: no client action is needed.
            If ReadBool(data, "resolvedByHook").GetValueOrDefault(False) Then Return
            Dim handler = _permissionHandler
            Dim requestId = ReadString(data, "requestId")
            If handler Is Nothing OrElse requestId Is Nothing Then Return

            Dim permissionRequest = ReadElement(data, "permissionRequest")
            Dim kind As String = Nothing
            Dim toolName As String = Nothing
            Dim toolCallId As String = Nothing
            Dim description As String = Nothing
            Dim args As JsonElement? = Nothing
            If permissionRequest.HasValue Then
                kind = ReadString(permissionRequest.Value, "kind")
                toolName = ReadString(permissionRequest.Value, "toolName")
                toolCallId = ReadString(permissionRequest.Value, "toolCallId")
                description = If(ReadString(permissionRequest.Value, "toolDescription"), ReadString(permissionRequest.Value, "intention"))
                args = ReadElement(permissionRequest.Value, "args")
            End If
            Dim request As New PermissionRequest With {
                .Kind = kind,
                .Type = kind,
                .ToolName = toolName,
                .Tool = toolName,
                .ToolCallId = toolCallId,
                .Description = description,
                .Input = If(args.HasValue, CObj(args.Value), Nothing),
                .RequestId = requestId,
                .SessionId = SessionId,
                .PermissionRequestJson = permissionRequest,
                .PromptRequest = ReadElement(data, "promptRequest"),
                .AgentMode = ReadString(data, "agentMode"),
                .PermissionMode = ReadString(data, "permissionMode")
            }
            Task.Run(Function() ExecutePermissionAndRespondAsync(requestId, request, handler))
        End Sub

        Private Async Function ExecutePermissionAndRespondAsync(requestId As String, request As PermissionRequest, handler As PermissionHandler) As Task
            Dim failed = False
            Try
                Dim response = Await handler(request)
                Dim kind = PermissionDecisionKind.ToWireKind(response)
                If kind = PermissionDecisionKind.NoResult OrElse _disconnected Then Return
                Dim result As New Dictionary(Of String, Object) From {{"kind", kind}}
                If kind = PermissionDecisionKind.Reject AndAlso Not String.IsNullOrEmpty(response?.Reason) Then
                    result("feedback") = response.Reason
                End If
                Dim payload = SessionPayload(requestId)
                payload("result") = result
                Await SendAnswerAsync("session.permissions.handlePendingPermissionRequest", payload)
            Catch
                failed = True
            End Try
            If failed AndAlso Not _disconnected Then
                ' The handler failed (or its answer could not be delivered): no user can decide.
                Try
                    Dim payload = SessionPayload(requestId)
                    payload("result") = New Dictionary(Of String, Object) From {{"kind", PermissionDecisionKind.UserNotAvailable}}
                    Await SendAnswerAsync("session.permissions.handlePendingPermissionRequest", payload)
                Catch
                End Try
            End If
        End Function

        ' ----- elicitation -----

        Private Sub OnElicitationRequested(data As JsonElement)
            Dim handler = _elicitationHandler
            Dim requestId = ReadString(data, "requestId")
            If handler Is Nothing OrElse requestId Is Nothing Then Return
            Dim request As New ElicitationRequest With {
                .RequestId = requestId,
                .SessionId = SessionId,
                .Message = If(ReadString(data, "message"), ""),
                .RequestedSchema = ReadElement(data, "requestedSchema"),
                .Mode = ReadString(data, "mode"),
                .Type = ReadString(data, "mode"),
                .ElicitationSource = ReadString(data, "elicitationSource"),
                .Url = ReadString(data, "url"),
                .Meta = ReadElement(data, "_meta")
            }
            Task.Run(Function() ExecuteElicitationAndRespondAsync(requestId, request, handler))
        End Sub

        Private Async Function ExecuteElicitationAndRespondAsync(
            requestId As String,
            request As ElicitationRequest,
            handler As Func(Of ElicitationRequest, Task(Of ElicitationResponse))) As Task

            Dim failed = False
            Try
                Dim response = Await handler(request)
                Dim action = If(response?.Action, response?.Result)
                action = If(action, "").ToLowerInvariant()
                If action <> "accept" AndAlso action <> "decline" AndAlso action <> "cancel" Then action = "cancel"
                Dim result As New Dictionary(Of String, Object) From {{"action", action}}
                If response?.Content IsNot Nothing Then result("content") = response.Content
                Dim payload = SessionPayload(requestId)
                payload("result") = result
                Await SendAnswerAsync("session.ui.handlePendingElicitation", payload)
            Catch
                failed = True
            End Try
            If failed Then
                ' The handler failed: cancel so the request does not hang.
                Try
                    Dim payload = SessionPayload(requestId)
                    payload("result") = New Dictionary(Of String, Object) From {{"action", "cancel"}}
                    Await SendAnswerAsync("session.ui.handlePendingElicitation", payload)
                Catch
                End Try
            End If
        End Function

        ' ----- slash commands -----

        Private Sub OnCommandExecute(data As JsonElement)
            Dim requestId = ReadString(data, "requestId")
            If requestId Is Nothing Then Return
            Dim commandName = If(ReadString(data, "commandName"), "")
            Dim args = If(ReadString(data, "args"), "")
            Dim definition As CommandDefinition = Nothing
            _commands.TryGetValue(commandName, definition)
            Task.Run(Async Function()
                         Dim payload = SessionPayload(requestId)
                         If definition Is Nothing OrElse definition.Handler Is Nothing Then
                             payload("error") = $"Unknown command: {commandName}"
                         Else
                             Try
                                 Await definition.Handler(args)
                             Catch ex As Exception
                                 payload("error") = ErrorMessage(ex)
                             End Try
                             If _disconnected Then Return
                         End If
                         Try
                             Await SendAnswerAsync("session.commands.handlePendingCommand", payload)
                         Catch
                         End Try
                     End Function)
        End Sub

        ' ----- MCP OAuth -----

        Private Sub OnMcpOAuthRequired(data As JsonElement)
            Dim handler = _mcpAuthHandler
            Dim requestId = ReadString(data, "requestId")
            If handler Is Nothing OrElse requestId Is Nothing Then Return
            Dim request As New McpAuthRequest With {
                .SessionId = SessionId,
                .RequestId = requestId,
                .ServerName = ReadString(data, "serverName"),
                .ServerUrl = ReadString(data, "serverUrl"),
                .Reason = ReadString(data, "reason")
            }
            Task.Run(Async Function()
                         Dim cancelled As New Dictionary(Of String, Object) From {{"kind", "cancelled"}}
                         Dim result As Dictionary(Of String, Object) = cancelled
                         Try
                             Dim token = Await handler(request)
                             If Not String.IsNullOrEmpty(token) Then
                                 result = New Dictionary(Of String, Object) From {{"kind", "token"}, {"accessToken", token}}
                             End If
                         Catch
                             result = cancelled
                         End Try
                         Try
                             Dim payload = SessionPayload(requestId)
                             payload("result") = result
                             Await SendAnswerAsync("session.mcp.oauth.handlePendingRequest", payload)
                         Catch
                         End Try
                     End Function)
        End Sub

        Private Async Function GetTraceContextAsync() As Task(Of TraceContext)
            If _traceContextProvider Is Nothing Then
                Return New TraceContext()
            End If
            Try
                Return Await _traceContextProvider()
            Catch
                Return New TraceContext()
            End Try
        End Function

        ' -----------------------------------------------------------------------
        '  Disposal
        ' -----------------------------------------------------------------------

        Private Sub ThrowIfDisposed()
            If _disposed Then Throw New ObjectDisposedException(NameOf(CopilotSession))
        End Sub

        Public Sub Dispose() Implements IDisposable.Dispose
            If _disposed Then Return
            _disposed = True

            MarkDisconnected()
            _eventSubscription?.Dispose()
            CancelPendingShellAuthentications()
            SyncLock _handlersLock
                _eventHandlers.Clear()
            End SyncLock
        End Sub

        ' ----- helper -----

        Private Class EventSubscription
            Implements IDisposable

            Private ReadOnly _onDispose As Action

            Public Sub New(onDispose As Action)
                _onDispose = onDispose
            End Sub

            Public Sub Dispose() Implements IDisposable.Dispose
                _onDispose?.Invoke()
            End Sub
        End Class

    End Class

End Namespace
