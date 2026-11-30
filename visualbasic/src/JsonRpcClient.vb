' Copyright (c) Microsoft Corporation. All rights reserved.

Imports System.Collections.Concurrent
Imports System.IO
Imports System.Text
Imports System.Text.Json
Imports System.Threading

Namespace GitHub.Copilot.SDK

    ''' <summary>
    ''' JSON-RPC 2.0 client that communicates over streams with Content-Length (LSP-style) framing,
    ''' the framing the Copilot CLI uses on stdio and TCP.
    ''' </summary>
    Public Class JsonRpcClient
        Implements IDisposable

        Private ReadOnly _pendingRequests As New ConcurrentDictionary(Of Integer, TaskCompletionSource(Of JsonElement))
        Private ReadOnly _notificationHandlers As New ConcurrentDictionary(Of String, List(Of Action(Of JsonElement)))
        Private ReadOnly _requestHandlers As New ConcurrentDictionary(Of String, Func(Of JsonElement, Task(Of Object)))
        Private ReadOnly _inputStream As Stream
        Private ReadOnly _outputStream As Stream
        Private ReadOnly _writeLock As New SemaphoreSlim(1, 1)
        ' Content-Length counts bytes, so frames are read from the raw stream, not through a text reader.
        Private ReadOnly _readBuffer(8191) As Byte
        Private _readPos As Integer = 0
        Private _readLen As Integer = 0
        Private _nextId As Integer = 0
        Private _readTask As Task
        Private _disposed As Boolean = False
        Private _closed As Boolean = False
        Private _cts As New CancellationTokenSource()

        ''' <summary>
        ''' Creates a new JSON-RPC client over the given streams.
        ''' </summary>
        ''' <param name="inputStream">Stream to read responses and notifications from (CLI stdout).</param>
        ''' <param name="outputStream">Stream to write requests to (CLI stdin).</param>
        Public Sub New(inputStream As Stream, outputStream As Stream)
            _inputStream = inputStream
            _outputStream = outputStream
        End Sub

        ''' <summary>
        ''' Starts the background reader loop for incoming messages.
        ''' </summary>
        Public Sub StartListening()
            _readTask = Task.Run(Function() ReadLoopAsync(_cts.Token))
        End Sub

        ''' <summary>
        ''' Sends a JSON-RPC request and waits for the matching response.
        ''' </summary>
        ''' <typeparam name="T">Expected result type.</typeparam>
        ''' <param name="method">RPC method name.</param>
        ''' <param name="params">Parameters to include in the request.</param>
        ''' <param name="cancellationToken">Cancellation token.</param>
        ''' <returns>Deserialized result of type <typeparamref name="T"/>.</returns>
        Public Async Function InvokeAsync(Of T)(method As String, params As Object, Optional cancellationToken As CancellationToken = Nothing) As Task(Of T)
            Dim id = Interlocked.Increment(_nextId)
            Dim tcs As New TaskCompletionSource(Of JsonElement)(TaskCreationOptions.RunContinuationsAsynchronously)

            _pendingRequests.TryAdd(id, tcs)

            Try
                If _closed Then Throw New IOException("The JSON-RPC connection was closed.")
                Dim request = New Dictionary(Of String, Object) From {
                    {"jsonrpc", "2.0"},
                    {"id", id},
                    {"method", method},
                    {"params", params}
                }

                Dim json = JsonSerializer.Serialize(request)
                Await WriteMessageAsync(json)

                ' Register cancellation
                Using reg = cancellationToken.Register(Sub() tcs.TrySetCanceled(cancellationToken))
                    Dim resultElement = Await tcs.Task
                    Return JsonSerializer.Deserialize(Of T)(resultElement.GetRawText())
                End Using
            Finally
                Dim removed As TaskCompletionSource(Of JsonElement) = Nothing
                _pendingRequests.TryRemove(id, removed)
            End Try
        End Function

        ''' <summary>
        ''' Sends a JSON-RPC notification (no response expected).
        ''' </summary>
        ''' <param name="method">RPC method name.</param>
        ''' <param name="params">Parameters to include.</param>
        Public Async Function NotifyAsync(method As String, params As Object) As Task
            Dim request = New Dictionary(Of String, Object) From {
                {"jsonrpc", "2.0"},
                {"method", method},
                {"params", params}
            }

            Dim json = JsonSerializer.Serialize(request)
            Await WriteMessageAsync(json)
        End Function

        ''' <summary>
        ''' Registers a handler for incoming notifications of the given method.
        ''' </summary>
        ''' <param name="method">Notification method name to listen for.</param>
        ''' <param name="handler">Callback invoked with the params element.</param>
        ''' <returns>An <see cref="IDisposable"/> that unsubscribes the handler when disposed.</returns>
        Public Function OnNotification(method As String, handler As Action(Of JsonElement)) As IDisposable
            Dim handlers = _notificationHandlers.GetOrAdd(method, Function(k) New List(Of Action(Of JsonElement)))

            SyncLock handlers
                handlers.Add(handler)
            End SyncLock

            Return New NotificationSubscription(Sub()
                                                    SyncLock handlers
                                                        handlers.Remove(handler)
                                                    End SyncLock
                                                End Sub)
        End Function

        ''' <summary>
        ''' Registers a handler for incoming server-to-client requests of the given method.
        ''' The handler's return value is sent back as the JSON-RPC result; an exception is
        ''' sent back as a JSON-RPC error.
        ''' </summary>
        ''' <param name="method">Request method name to handle.</param>
        ''' <param name="handler">Callback invoked with the params element.</param>
        Public Sub OnRequest(method As String, handler As Func(Of JsonElement, Task(Of Object)))
            _requestHandlers(method) = handler
        End Sub

        ' ----- internal helpers -----

        Private Async Function WriteMessageAsync(json As String) As Task
            Dim body = Encoding.UTF8.GetBytes(json)
            Dim header = Encoding.ASCII.GetBytes($"Content-Length: {body.Length}" & vbCrLf & vbCrLf)
            Await _writeLock.WaitAsync()
            Try
                Await _outputStream.WriteAsync(header, 0, header.Length)
                Await _outputStream.WriteAsync(body, 0, body.Length)
                Await _outputStream.FlushAsync()
            Finally
                _writeLock.Release()
            End Try
        End Function

        Private Async Function ReadByteAsync(ct As CancellationToken) As Task(Of Integer)
            If _readPos < _readLen Then
                Dim b = _readBuffer(_readPos)
                _readPos += 1
                Return b
            End If
            Dim n = Await _inputStream.ReadAsync(_readBuffer, 0, _readBuffer.Length, ct)
            If n <= 0 Then Return -1
            _readPos = 1
            _readLen = n
            Return _readBuffer(0)
        End Function

        ''' <summary>Reads one ASCII header line (CRLF or LF terminated); Nothing at end of stream.</summary>
        Private Async Function ReadHeaderLineAsync(ct As CancellationToken) As Task(Of String)
            Dim bytes As New List(Of Byte)
            Do
                Dim b = Await ReadByteAsync(ct)
                If b < 0 Then
                    If bytes.Count = 0 Then Return Nothing
                    Exit Do
                End If
                If b = 10 Then Exit Do
                bytes.Add(CByte(b))
            Loop
            Dim count = If(bytes.Count > 0 AndAlso bytes(bytes.Count - 1) = 13, bytes.Count - 1, bytes.Count)
            Return Encoding.ASCII.GetString(bytes.ToArray(), 0, count)
        End Function

        ''' <summary>Reads the next framed message body; Nothing at end of stream.</summary>
        Private Async Function ReadMessageAsync(ct As CancellationToken) As Task(Of String)
            Dim contentLength = -1
            Do
                Dim line = Await ReadHeaderLineAsync(ct)
                If line Is Nothing Then Return Nothing
                If line.Length = 0 Then
                    If contentLength >= 0 Then Exit Do
                ElseIf line.StartsWith("Content-Length:", StringComparison.OrdinalIgnoreCase) Then
                    contentLength = Integer.Parse(line.Substring("Content-Length:".Length).Trim())
                End If
            Loop
            Dim body(contentLength - 1) As Byte
            Dim filled = Math.Min(_readLen - _readPos, contentLength)
            If filled > 0 Then
                Buffer.BlockCopy(_readBuffer, _readPos, body, 0, filled)
                _readPos += filled
            End If
            While filled < contentLength
                Dim n = Await _inputStream.ReadAsync(body, filled, contentLength - filled, ct)
                If n <= 0 Then Throw New IOException("Unexpected end of stream")
                filled += n
            End While
            Return Encoding.UTF8.GetString(body)
        End Function

        Private Async Function ReadLoopAsync(ct As CancellationToken) As Task
            Try
                While Not ct.IsCancellationRequested
                    Dim message = Await ReadMessageAsync(ct)
                    If message Is Nothing Then Exit While ' stream closed

                    Try
                        Dim doc = JsonDocument.Parse(message)
                        Dim root = doc.RootElement

                        If root.TryGetProperty("method", Nothing) AndAlso root.TryGetProperty("id", Nothing) Then
                            HandleRequest(root)
                        ElseIf root.TryGetProperty("id", Nothing) Then
                            HandleResponse(root)
                        Else
                            HandleNotification(root)
                        End If
                    Catch ex As Exception
                        ' One malformed message must not stop the loop.
                    End Try
                End While
            Catch ex As OperationCanceledException
                ' Normal shutdown
            Catch ex As IOException
                ' Stream closed
            Catch ex As ObjectDisposedException
                ' Stream closed
            End Try
            FailPendingRequests()
        End Function

        ''' <summary>Fails every request still waiting for a response (the connection is gone).</summary>
        Private Sub FailPendingRequests()
            _closed = True
            For Each id In _pendingRequests.Keys.ToArray()
                Dim tcs As TaskCompletionSource(Of JsonElement) = Nothing
                If _pendingRequests.TryRemove(id, tcs) Then
                    tcs.TrySetException(New IOException("The JSON-RPC connection was closed."))
                End If
            Next
        End Sub

        Private Sub HandleRequest(root As JsonElement)
            Dim idProp As JsonElement = root.GetProperty("id").Clone()
            Dim methodProp As JsonElement = Nothing
            If Not root.TryGetProperty("method", methodProp) OrElse methodProp.ValueKind <> JsonValueKind.String Then Return
            Dim method = methodProp.GetString()

            Dim paramsProp As JsonElement = Nothing
            If root.TryGetProperty("params", paramsProp) Then
                paramsProp = paramsProp.Clone()
            End If

            Dim handler As Func(Of JsonElement, Task(Of Object)) = Nothing
            If Not _requestHandlers.TryGetValue(method, handler) Then
                ' Legacy notification-style handlers still see the payload.
                HandleNotification(root)
                Dim unused = SendErrorResponseAsync(idProp, -32601, $"Method not found: {method}")
                Return
            End If

            Task.Run(Async Function()
                         Dim result As Object = Nothing
                         Dim failure As Exception = Nothing
                         Try
                             result = Await handler(paramsProp)
                         Catch ex As Exception
                             failure = ex
                         End Try
                         If failure Is Nothing Then
                             Await SendResultResponseAsync(idProp, result)
                         Else
                             Dim requestError = TryCast(failure, RpcRequestException)
                             Dim code = If(requestError IsNot Nothing, requestError.Code, -32603)
                             Await SendErrorResponseAsync(idProp, code, failure.Message)
                         End If
                     End Function)
        End Sub

        Private Async Function SendResultResponseAsync(id As JsonElement, result As Object) As Task
            Dim response = New Dictionary(Of String, Object) From {
                {"jsonrpc", "2.0"},
                {"id", id},
                {"result", result}
            }
            Await WriteMessageAsync(JsonSerializer.Serialize(response))
        End Function

        Private Async Function SendErrorResponseAsync(id As JsonElement, code As Integer, message As String) As Task
            Try
                Dim response = New Dictionary(Of String, Object) From {
                    {"jsonrpc", "2.0"},
                    {"id", id},
                    {"error", New Dictionary(Of String, Object) From {
                        {"code", code},
                        {"message", If(message, "Internal error")}
                    }}
                }
                Await WriteMessageAsync(JsonSerializer.Serialize(response))
            Catch
                ' The connection may already be closed.
            End Try
        End Function

        Private Sub HandleResponse(root As JsonElement)
            Dim idProp As JsonElement = Nothing
            If Not root.TryGetProperty("id", idProp) Then Return

            Dim id As Integer
            If idProp.ValueKind = JsonValueKind.Number Then
                id = idProp.GetInt32()
            Else
                Return
            End If

            Dim tcs As TaskCompletionSource(Of JsonElement) = Nothing
            If Not _pendingRequests.TryRemove(id, tcs) Then Return

            Dim errorProp As JsonElement = Nothing
            If root.TryGetProperty("error", errorProp) Then
                Dim message = "JSON-RPC error"
                Dim msgProp As JsonElement = Nothing
                If errorProp.ValueKind = JsonValueKind.Object AndAlso errorProp.TryGetProperty("message", msgProp) Then
                    message = msgProp.GetString()
                End If
                Dim code = 0
                Dim codeProp As JsonElement = Nothing
                If errorProp.ValueKind = JsonValueKind.Object AndAlso
                   errorProp.TryGetProperty("code", codeProp) AndAlso
                   codeProp.ValueKind = JsonValueKind.Number Then
                    code = codeProp.GetInt32()
                End If
                Dim data As JsonElement? = Nothing
                Dim dataProp As JsonElement = Nothing
                If errorProp.ValueKind = JsonValueKind.Object AndAlso errorProp.TryGetProperty("data", dataProp) Then
                    data = dataProp.Clone()
                End If
                tcs.TrySetException(New JsonRpcException(message) With {.Code = code, .ErrorData = data})
            Else
                Dim resultProp As JsonElement = Nothing
                If root.TryGetProperty("result", resultProp) Then
                    tcs.TrySetResult(resultProp.Clone())
                Else
                    tcs.TrySetResult(Nothing)
                End If
            End If
        End Sub

        Private Sub HandleNotification(root As JsonElement)
            Dim methodProp As JsonElement = Nothing
            If Not root.TryGetProperty("method", methodProp) Then Return

            Dim method = methodProp.GetString()
            If method Is Nothing Then Return

            Dim handlers As List(Of Action(Of JsonElement)) = Nothing
            If Not _notificationHandlers.TryGetValue(method, handlers) Then Return

            Dim paramsProp As JsonElement = Nothing
            root.TryGetProperty("params", paramsProp)

            Dim snapshot As Action(Of JsonElement)()
            SyncLock handlers
                snapshot = handlers.ToArray()
            End SyncLock

            For Each h In snapshot
                Try
                    h(paramsProp)
                Catch
                    ' Swallow handler exceptions to keep the read loop alive
                End Try
            Next
        End Sub

        ' ----- IDisposable -----

        Public Sub Dispose() Implements IDisposable.Dispose
            If _disposed Then Return
            _disposed = True

            _cts.Cancel()

            ' Complete any pending requests
            _closed = True
            For Each kvp In _pendingRequests
                kvp.Value.TrySetCanceled()
            Next
            _pendingRequests.Clear()

            Try
                _inputStream.Dispose()
            Catch
            End Try
            Try
                _outputStream.Dispose()
            Catch
            End Try
        End Sub

        ' ----- Subscription helper -----

        Private Class NotificationSubscription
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

    ''' <summary>
    ''' Exception thrown when the JSON-RPC server returns an error response.
    ''' </summary>
    Public Class JsonRpcException
        Inherits Exception

        Public Sub New(message As String)
            MyBase.New(message)
        End Sub

        Public Sub New(message As String, innerException As Exception)
            MyBase.New(message, innerException)
        End Sub

        ''' <summary>JSON-RPC error code (for example -32601 when the method is unknown).</summary>
        Public Property Code As Integer

        ''' <summary>The error's <c>data</c> member, when the server sent one.</summary>
        Public Property ErrorData As JsonElement?

        ''' <summary>
        ''' Policy Helper failure carried in <c>error.data.policyHelperFailure</c>, for example when
        ''' <c>session.create</c> or <c>session.resume</c> is blocked by managed policy. Nothing otherwise.
        ''' </summary>
        Public ReadOnly Property PolicyHelperFailure As PolicyHelperFailure
            Get
                If Not ErrorData.HasValue OrElse ErrorData.Value.ValueKind <> JsonValueKind.Object Then Return Nothing
                Dim failure As JsonElement = Nothing
                If Not ErrorData.Value.TryGetProperty("policyHelperFailure", failure) Then Return Nothing
                Return Global.GitHub.Copilot.SDK.PolicyHelperFailure.FromJson(failure)
            End Get
        End Property
    End Class

    ''' <summary>
    ''' Raised by a server-to-client request handler to answer with a specific JSON-RPC error code.
    ''' </summary>
    Friend Class RpcRequestException
        Inherits Exception

        Public Sub New(code As Integer, message As String)
            MyBase.New(message)
            Me.Code = code
        End Sub

        Public ReadOnly Property Code As Integer
    End Class

End Namespace
