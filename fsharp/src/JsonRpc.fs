namespace CopilotSDK.Supercharged.FSharp

open System
open System.Buffers
open System.IO
open System.Text
open System.Text.Json
open System.Threading
open System.Threading.Tasks

// ---------------------------------------------------------------------------
// JSON-RPC 2.0 transport with Content-Length header framing (LSP style)
// ---------------------------------------------------------------------------

/// A JSON-RPC 2.0 request envelope.
type JsonRpcRequest =
    { [<System.Text.Json.Serialization.JsonPropertyName("jsonrpc")>]
      JsonRpc: string
      [<System.Text.Json.Serialization.JsonPropertyName("id")>]
      Id: int
      [<System.Text.Json.Serialization.JsonPropertyName("method")>]
      Method: string
      [<System.Text.Json.Serialization.JsonPropertyName("params")>]
      Params: obj option }

/// A JSON-RPC 2.0 response envelope.
type JsonRpcResponse =
    { [<System.Text.Json.Serialization.JsonPropertyName("jsonrpc")>]
      JsonRpc: string
      [<System.Text.Json.Serialization.JsonPropertyName("id")>]
      Id: int option
      [<System.Text.Json.Serialization.JsonPropertyName("result")>]
      Result: JsonElement option
      [<System.Text.Json.Serialization.JsonPropertyName("error")>]
      Error: JsonRpcError option }

/// A JSON-RPC 2.0 error object.
and JsonRpcError =
    { [<System.Text.Json.Serialization.JsonPropertyName("code")>]
      Code: int
      [<System.Text.Json.Serialization.JsonPropertyName("message")>]
      Message: string
      [<System.Text.Json.Serialization.JsonPropertyName("data")>]
      Data: JsonElement option }

/// A JSON-RPC 2.0 notification (no id, no response expected).
type JsonRpcNotification =
    { [<System.Text.Json.Serialization.JsonPropertyName("jsonrpc")>]
      JsonRpc: string
      [<System.Text.Json.Serialization.JsonPropertyName("method")>]
      Method: string
      [<System.Text.Json.Serialization.JsonPropertyName("params")>]
      Params: obj option }

/// Exception raised when a JSON-RPC error response is received.
type JsonRpcException(code: int, message: string, data: JsonElement option) =
    inherit Exception(sprintf "JSON-RPC error %d: %s" code message)
    member _.Code = code
    member _.ErrorData = data
    /// Policy Helper failure attached to the error data (`error.data.policyHelperFailure`),
    /// for example when session.create or session.resume is blocked by managed policy.
    member _.PolicyHelperFailure : PolicyHelperFailure option = PolicyHelperFailure.tryFromErrorData data

/// Raised by a server-to-client request handler to answer with a specific JSON-RPC error.
type internal RpcRequestException(code: int, message: string) =
    inherit Exception(message)
    member _.Code = code

/// Low-level JSON-RPC transport over streams with Content-Length framing.
type JsonRpcTransport(input: Stream, output: Stream) =
    let jsonOpts = JsonSerializerOptions(PropertyNamingPolicy = JsonNamingPolicy.CamelCase)
    let mutable nextId = 0
    let pendingRequests = System.Collections.Concurrent.ConcurrentDictionary<int, TaskCompletionSource<JsonRpcResponse>>()
    let notificationHandlers = System.Collections.Concurrent.ConcurrentDictionary<string, Action<JsonElement option>>()
    let requestHandlers = System.Collections.Concurrent.ConcurrentDictionary<string, JsonElement option -> Async<obj>>()
    let writeLock = new SemaphoreSlim(1, 1)
    let cts = new CancellationTokenSource()
    let mutable closed = false
    // Content-Length counts bytes, so frames are read from the raw stream, not through a text reader.
    let readBuffer = Array.zeroCreate<byte> 8192
    let mutable readPos = 0
    let mutable readLen = 0

    let readByte () = async {
        if readPos < readLen then
            let b = readBuffer.[readPos]
            readPos <- readPos + 1
            return int b
        else
            let! n = input.ReadAsync(readBuffer, 0, readBuffer.Length) |> Async.AwaitTask
            if n <= 0 then
                return -1
            else
                readPos <- 1
                readLen <- n
                return int readBuffer.[0]
    }

    /// Read one header line (ASCII, CRLF or LF terminated). None at end of stream.
    let readHeaderLine () = async {
        let bytes = ResizeArray<byte>()
        let mutable reading = true
        let mutable endOfStream = false
        while reading do
            let! b = readByte ()
            if b < 0 then
                endOfStream <- true
                reading <- false
            elif b = int '\n' then
                reading <- false
            else
                bytes.Add(byte b)
        if endOfStream && bytes.Count = 0 then
            return None
        else
            let count = if bytes.Count > 0 && bytes.[bytes.Count - 1] = byte '\r' then bytes.Count - 1 else bytes.Count
            return Some (Encoding.ASCII.GetString(bytes.ToArray(), 0, count))
    }

    let readBody (length: int) = async {
        let body = Array.zeroCreate<byte> length
        let buffered = min (readLen - readPos) length
        if buffered > 0 then
            Buffer.BlockCopy(readBuffer, readPos, body, 0, buffered)
            readPos <- readPos + buffered
        let mutable filled = buffered
        while filled < length do
            let! n = input.ReadAsync(body, filled, length - filled) |> Async.AwaitTask
            if n <= 0 then
                failwith "Unexpected end of stream"
            filled <- filled + n
        return body
    }

    /// Read the next framed message. None at end of stream.
    let readMessage () = async {
        let mutable contentLength = -1
        let mutable inHeaders = true
        let mutable endOfStream = false
        while inHeaders do
            let! line = readHeaderLine ()
            match line with
            | None ->
                endOfStream <- true
                inHeaders <- false
            | Some l when l.Length = 0 ->
                if contentLength >= 0 then inHeaders <- false
            | Some l when l.StartsWith("Content-Length:", StringComparison.OrdinalIgnoreCase) ->
                contentLength <- Int32.Parse(l.Substring("Content-Length:".Length).Trim())
            | Some _ -> ()
        if endOfStream then
            return None
        else
            let! body = readBody contentLength
            return Some (Encoding.UTF8.GetString(body))
    }

    let writeMessage (json: string) = async {
        let bytes = Encoding.UTF8.GetBytes(json)
        let header = sprintf "Content-Length: %d\r\n\r\n" bytes.Length
        let headerBytes = Encoding.UTF8.GetBytes(header)
        do! writeLock.WaitAsync() |> Async.AwaitTask
        try
            do! output.WriteAsync(headerBytes, 0, headerBytes.Length) |> Async.AwaitTask
            do! output.WriteAsync(bytes, 0, bytes.Length) |> Async.AwaitTask
            do! output.FlushAsync() |> Async.AwaitTask
        finally
            writeLock.Release() |> ignore
    }

    let sendJsonRpcResponse (idRawText: string) (result: obj) = async {
        let resultJson = JsonSerializer.Serialize(result, jsonOpts)
        let responseMsg = sprintf """{"jsonrpc":"2.0","id":%s,"result":%s}""" idRawText resultJson
        do! writeMessage responseMsg
    }

    let sendJsonRpcErrorResponse (idRawText: string) (code: int) (errMessage: string) = async {
        let escapedMsg = JsonSerializer.Serialize(errMessage)
        let responseMsg = sprintf """{"jsonrpc":"2.0","id":%s,"error":{"code":%d,"message":%s}}""" idRawText code escapedMsg
        do! writeMessage responseMsg
    }

    /// Run a server-to-client request handler off the read loop and send its response.
    let runRequestHandler (idRawText: string) (handler: JsonElement option -> Async<obj>) (paramData: JsonElement option) =
        async {
            try
                try
                    let! result = handler paramData
                    do! sendJsonRpcResponse idRawText result
                with
                | :? RpcRequestException as ex -> do! sendJsonRpcErrorResponse idRawText ex.Code ex.Message
                | ex -> do! sendJsonRpcErrorResponse idRawText -32000 ex.Message
            with _ ->
                // The connection is gone; there is nobody left to answer.
                ()
        } |> Async.Start

    let invokeNotificationHandler (methodName: string) (paramData: JsonElement option) =
        match notificationHandlers.TryGetValue(methodName) with
        | true, handler ->
            // A failing handler must not stop the read loop.
            try handler.Invoke(paramData)
            with _ -> ()
        | _ -> ()

    /// Dispatch an incoming JSON message to pending requests or notification handlers.
    let dispatchMessage (json: string) =
        let doc = JsonDocument.Parse(json)
        let root = doc.RootElement

        // Check if this is a response (has "id" and either "result" or "error")
        let hasId =
            match root.TryGetProperty("id") with
            | true, idElem when idElem.ValueKind <> JsonValueKind.Null -> true
            | _ -> false

        let hasResult =
            match root.TryGetProperty("result") with
            | true, _ -> true
            | _ -> false

        let hasError =
            match root.TryGetProperty("error") with
            | true, _ -> true
            | _ -> false

        if hasId && (hasResult || hasError) then
            // It is a response
            let response = JsonSerializer.Deserialize<JsonRpcResponse>(json, jsonOpts)
            match response.Id with
            | Some id ->
                match pendingRequests.TryRemove(id) with
                | true, tcs -> tcs.TrySetResult(response) |> ignore
                | _ -> ()
            | None -> ()
        else
            // It is a notification or a server-initiated request
            match root.TryGetProperty("method") with
            | true, methodElem ->
                let methodName = methodElem.GetString()
                let paramData =
                    match root.TryGetProperty("params") with
                    | true, p -> Some (p.Clone())
                    | _ -> None
                if hasId then
                    // Server-initiated request — dispatch and send response
                    let idRawText =
                        match root.TryGetProperty("id") with
                        | true, idElem -> idElem.GetRawText()
                        | _ -> "null"
                    match requestHandlers.TryGetValue(methodName) with
                    | true, handler -> runRequestHandler idRawText handler paramData
                    | _ ->
                        invokeNotificationHandler methodName paramData
                        // Every request needs an answer, or the server waits forever.
                        async {
                            try
                                do! sendJsonRpcErrorResponse idRawText -32601 (sprintf "Method not found: %s" methodName)
                            with _ -> ()
                        } |> Async.Start
                else
                    invokeNotificationHandler methodName paramData
            | _ -> ()

    /// Fail every request still waiting for a response (the connection is gone).
    let failPendingRequests (error: exn) =
        closed <- true
        for kvp in pendingRequests do
            match pendingRequests.TryRemove(kvp.Key) with
            | true, tcs -> tcs.TrySetException(error) |> ignore
            | _ -> ()

    /// Start the read loop that dispatches incoming messages.
    member _.StartReadLoop() =
        let loop = async {
            try
                let mutable running = true
                while running && not cts.Token.IsCancellationRequested do
                    let! msg = readMessage ()
                    match msg with
                    | Some json ->
                        // One malformed message must not stop the loop.
                        try dispatchMessage json
                        with _ -> ()
                    | None -> running <- false
                failPendingRequests (IOException("The JSON-RPC connection was closed."))
            with
            | :? OperationCanceledException -> ()
            | ex ->
                // Signal all pending requests
                failPendingRequests ex
        }
        Async.Start(loop, cts.Token)

    /// Send a JSON-RPC request and wait for the response.
    member _.SendRequestAsync<'T>(method: string, ?parameters: obj) : Async<'T> = async {
        let id = Interlocked.Increment(&nextId)
        let request =
            { JsonRpc = "2.0"
              Id = id
              Method = method
              Params = parameters }
        // Continuations run on the thread pool, never on the read loop that completes them.
        let tcs = TaskCompletionSource<JsonRpcResponse>(TaskCreationOptions.RunContinuationsAsynchronously)
        pendingRequests.TryAdd(id, tcs) |> ignore
        if closed then
            failPendingRequests (IOException("The JSON-RPC connection was closed."))

        let json = JsonSerializer.Serialize(request, jsonOpts)
        try
            do! writeMessage json
        with ex ->
            pendingRequests.TryRemove(id) |> ignore
            return raise ex

        let! response = tcs.Task |> Async.AwaitTask

        match response.Error with
        | Some err ->
            return raise (JsonRpcException(err.Code, err.Message, err.Data))
        | None ->
            match response.Result with
            | Some result ->
                let opts = JsonSerializerOptions(PropertyNameCaseInsensitive = true)
                return JsonSerializer.Deserialize<'T>(result.GetRawText(), opts)
            | None ->
                return Unchecked.defaultof<'T>
    }

    /// Send a JSON-RPC notification (no response expected).
    member _.SendNotificationAsync(method: string, ?parameters: obj) : Async<unit> = async {
        let notification =
            { JsonRpc = "2.0"
              Method = method
              Params = parameters }
        let json = JsonSerializer.Serialize(notification, jsonOpts)
        do! writeMessage json
    }

    /// Register a handler for a server-initiated notification method.
    member _.OnNotification(method: string, handler: JsonElement option -> unit) =
        notificationHandlers.[method] <- Action<JsonElement option>(handler)

    /// Remove a previously registered notification handler.
    member _.RemoveNotification(method: string) =
        notificationHandlers.TryRemove(method) |> ignore

    /// Register a handler for a server-initiated request method.
    /// The handler receives params and returns a result sent back as the JSON-RPC response.
    member _.OnRequest(method: string, handler: JsonElement option -> Async<obj>) =
        requestHandlers.[method] <- handler

    /// Remove a previously registered request handler.
    member _.RemoveRequest(method: string) =
        requestHandlers.TryRemove(method) |> ignore

    /// Shut down the transport, cancelling any pending reads and failing waiting requests.
    member _.Dispose() =
        if not cts.IsCancellationRequested then
            cts.Cancel()
        failPendingRequests (ObjectDisposedException("JsonRpcTransport"))

    interface IDisposable with
        member this.Dispose() = this.Dispose()
