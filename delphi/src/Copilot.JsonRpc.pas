{---------------------------------------------------------------------------------------------
 Copyright (c) Microsoft Corporation. All rights reserved.
 --------------------------------------------------------------------------------------------}

unit Copilot.JsonRpc;

{ JSON-RPC 2.0 over Content-Length framed streams.

  A reader thread reads the server's messages: responses complete pending
  requests, notifications go to their handler on the reader thread, and
  server-to-client requests run on worker threads, so a request handler may
  itself send requests (the reader thread is never blocked waiting for a
  response it must read). RunWork runs other work on tracked worker threads;
  Stop waits for them. }

{$IFDEF FPC}
  {$MODE DELPHIUNICODE}
  {$H+}
{$ENDIF}

interface

uses
{$IFDEF FPC}
  SysUtils, Classes, SyncObjs, Generics.Collections,
{$ELSE}
  System.SysUtils, System.Classes, System.JSON, System.SyncObjs,
  System.Generics.Collections,
{$ENDIF}
  Copilot.JsonCompat;

const
  // JSON-RPC error codes used when answering server-to-client requests.
  JSONRPC_INVALID_REQUEST = -32600;
  JSONRPC_METHOD_NOT_FOUND = -32601;
  JSONRPC_INTERNAL_ERROR = -32603;

type
{$IFDEF FPC}
  TNotificationHandler = procedure(const Method: string; const Params: TJSONValue) of object;
  TRequestHandler = function(const Method: string;
    const Params: TJSONValue): TJSONValue of object;
{$ELSE}
  TNotificationHandler = reference to procedure(const Method: string; const Params: TJSONValue);
  TRequestHandler = reference to function(const Method: string;
    const Params: TJSONValue): TJSONValue;
{$ENDIF}

  // Raised by SendRequest when the server answers with a JSON-RPC error.
  // SDK protocol 4 reports session.abort, session.delete and
  // session.setForeground failures this way.
  EJsonRpcError = class(Exception)
  private
    FCode: Integer;
    FErrorJson: string;
  public
    constructor CreateRpc(const AMethod: string; AError: TJSONValue);
    // JSON-RPC error code (for example -32601 for an unknown method).
    property Code: Integer read FCode;
    // Raw JSON of the error object (code, message, data).
    property ErrorJson: string read FErrorJson;
  end;

  // Raise it from a request handler to answer with a specific JSON-RPC error
  // code (other exceptions answer -32603 with their message).
  EJsonRpcResponseError = class(Exception)
  private
    FCode: Integer;
  public
    constructor CreateCode(ACode: Integer; const AMessage: string);
    property Code: Integer read FCode;
  end;

  TPendingRequest = class
  private
    FEvent: TEvent;
    FResult: TJSONValue;
    FError: TJSONValue;
    FOwnsResult: Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Resolve(AResult: TJSONValue);
    procedure Reject(AError: TJSONValue);
    function WaitFor(TimeoutMs: Cardinal): Boolean;
    // Hands the result to the caller (it is no longer freed with the request).
    function TakeResult: TJSONValue;
    property Result: TJSONValue read FResult;
    property Error: TJSONValue read FError;
  end;

  // Work run on a worker thread tracked by TJsonRpcClient.RunWork.
  TRpcWork = class
  public
    procedure Execute; virtual; abstract;
  end;

  TJsonRpcClient = class
  private
    FInputStream: TStream;
    FOutputStream: TStream;
    FNextId: Integer;
    FIdLock: TCriticalSection;
    FPendingLock: TCriticalSection;
    FWriteLock: TCriticalSection;
    FHandlerLock: TCriticalSection;
    FPending: TDictionary<Integer, TPendingRequest>;
    FNotificationHandlers: TDictionary<string, TNotificationHandler>;
    FRequestHandlers: TDictionary<string, TRequestHandler>;
    FReader: TThread;
    FReaderDone: TEvent;
    FWorkersIdle: TEvent;
    FActiveWorkers: Integer;
    FWorkerLock: TCriticalSection;
    FRunning: Boolean;
    FClosed: Boolean;
    FOutputClosed: Boolean;
    procedure HandleMessage(const Msg: TJSONObject);
    procedure HandleResponse(const Msg: TJSONObject);
    procedure HandleNotification(const Method: string; const Params: TJSONValue);
    procedure HandleRequest(const Id: TJSONValue; const Method: string;
      const Params: TJSONValue);
    function ReadMessage: TJSONObject;
    function GetNextId: Integer;
    procedure RejectAllPending(const Reason: string);
    procedure WorkerStarted;
    procedure WorkerFinished;
  protected
    procedure ReaderLoop;
  public
    constructor Create(AInputStream, AOutputStream: TStream);
    destructor Destroy; override;
    procedure Start;
    // Stops reading: pending requests fail, and the call waits (bounded)
    // for the reader thread and the worker threads to finish. Close the
    // input stream's source (for example stop the CLI) to end the reader.
    procedure Stop;
    // Stops writing: later writes raise EJsonRpcError and never touch the
    // output stream, so it can be closed. A write in progress completes.
    procedure CloseOutput;
    // True when the reader thread and every worker thread have finished
    // (after Stop): the streams and this object may then be freed.
    function Finished: Boolean;
    function SendRequest(const Method: string; const Params: TJSONValue;
      TimeoutMs: Cardinal = 30000): TJSONValue;
    procedure SendNotification(const Method: string; const Params: TJSONValue);
    procedure OnNotification(const Method: string; Handler: TNotificationHandler);
    procedure OnRequest(const Method: string; Handler: TRequestHandler);
    // Runs Work.Execute on a worker thread and frees Work afterwards.
    // Exceptions raised by Execute are ignored.
    procedure RunWork(Work: TRpcWork);
    // Writes one framed message.
    procedure WriteMessage(const Msg: TJSONObject);
    // True after Stop or once the server closed the connection.
    property Closed: Boolean read FClosed;
  end;

implementation

type
  TReaderThread = class(TThread)
  private
    FClient: TJsonRpcClient;
  protected
    procedure Execute; override;
  public
    constructor Create(AClient: TJsonRpcClient);
  end;

  TWorkerThread = class(TThread)
  private
    FClient: TJsonRpcClient;
    FWork: TRpcWork;
  protected
    procedure Execute; override;
  public
    constructor Create(AClient: TJsonRpcClient; AWork: TRpcWork);
  end;

  // Answers one server-to-client request.
  TRequestWork = class(TRpcWork)
  private
    FClient: TJsonRpcClient;
    FId: TJSONValue;
    FMethod: string;
    FParams: TJSONValue;
    FHandler: TRequestHandler;
  public
    constructor Create(AClient: TJsonRpcClient; const AId: TJSONValue;
      const AMethod: string; const AParams: TJSONValue; AHandler: TRequestHandler);
    destructor Destroy; override;
    procedure Execute; override;
  end;

function ErrorObject(Code: Integer; const Message: string): TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('code', TJSONNumber.Create(Code));
  Result.AddPair('message', Message);
end;

{ EJsonRpcError }

constructor EJsonRpcError.CreateRpc(const AMethod: string; AError: TJSONValue);
begin
  FErrorJson := JsonText(AError);
  FCode := JsonInt(AError, 'code', 0);
  inherited CreateFmt('JSON-RPC error for %s: %s', [AMethod, FErrorJson]);
end;

{ EJsonRpcResponseError }

constructor EJsonRpcResponseError.CreateCode(ACode: Integer; const AMessage: string);
begin
  inherited Create(AMessage);
  FCode := ACode;
end;

{ TPendingRequest }

constructor TPendingRequest.Create;
begin
  inherited Create;
  FEvent := TEvent.Create(nil, True, False, '');
  FResult := nil;
  FError := nil;
  FOwnsResult := False;
end;

destructor TPendingRequest.Destroy;
begin
  FEvent.Free;
  if FOwnsResult and Assigned(FResult) then
    FResult.Free;
  if Assigned(FError) then
    FError.Free;
  inherited;
end;

procedure TPendingRequest.Resolve(AResult: TJSONValue);
begin
  FResult := AResult;
  FOwnsResult := True;
  FEvent.SetEvent;
end;

procedure TPendingRequest.Reject(AError: TJSONValue);
begin
  if Assigned(FError) then
    AError.Free
  else
    FError := AError;
  FEvent.SetEvent;
end;

function TPendingRequest.WaitFor(TimeoutMs: Cardinal): Boolean;
begin
  Result := FEvent.WaitFor(TimeoutMs) = wrSignaled;
end;

function TPendingRequest.TakeResult: TJSONValue;
begin
  Result := FResult;
  FOwnsResult := False;
end;

{ TReaderThread }

constructor TReaderThread.Create(AClient: TJsonRpcClient);
begin
  inherited Create(True);
  FClient := AClient;
  FreeOnTerminate := True;
end;

procedure TReaderThread.Execute;
begin
  FClient.ReaderLoop;
end;

{ TWorkerThread }

constructor TWorkerThread.Create(AClient: TJsonRpcClient; AWork: TRpcWork);
begin
  inherited Create(True);
  FClient := AClient;
  FWork := AWork;
  FreeOnTerminate := True;
end;

procedure TWorkerThread.Execute;
begin
  try
    try
      FWork.Execute;
    except
      // Work reports its own errors; nothing reaches the thread.
    end;
  finally
    FWork.Free;
    FClient.WorkerFinished;
  end;
end;

{ TRequestWork }

constructor TRequestWork.Create(AClient: TJsonRpcClient; const AId: TJSONValue;
  const AMethod: string; const AParams: TJSONValue; AHandler: TRequestHandler);
begin
  inherited Create;
  FClient := AClient;
  FId := JsonClone(AId);
  FMethod := AMethod;
  FParams := JsonClone(AParams);
  FHandler := AHandler;
end;

destructor TRequestWork.Destroy;
begin
  FId.Free;
  FParams.Free;
  inherited;
end;

procedure TRequestWork.Execute;
var
  Response: TJSONObject;
  ResultVal: TJSONValue;
begin
  Response := TJSONObject.Create;
  try
    Response.AddPair('jsonrpc', '2.0');
    Response.AddPair('id', FId.Clone as TJSONValue);
    try
      ResultVal := FHandler(FMethod, FParams);
      if Assigned(ResultVal) then
        Response.AddPair('result', ResultVal)
      else
        Response.AddPair('result', TJSONNull.Create);
    except
      on E: EJsonRpcResponseError do
        Response.AddPair('error', ErrorObject(E.Code, E.Message));
      on E: Exception do
      begin
        if E.Message <> '' then
          Response.AddPair('error', ErrorObject(JSONRPC_INTERNAL_ERROR, E.Message))
        else
          Response.AddPair('error', ErrorObject(JSONRPC_INTERNAL_ERROR, E.ClassName));
      end;
    end;
    if not FClient.Closed then
      FClient.WriteMessage(Response);
  finally
    Response.Free;
  end;
end;

{ TJsonRpcClient }

constructor TJsonRpcClient.Create(AInputStream, AOutputStream: TStream);
begin
  inherited Create;
  FInputStream := AInputStream;
  FOutputStream := AOutputStream;
  FNextId := 1;
  FRunning := False;
  FClosed := False;
  FIdLock := TCriticalSection.Create;
  FPendingLock := TCriticalSection.Create;
  FWriteLock := TCriticalSection.Create;
  FHandlerLock := TCriticalSection.Create;
  FWorkerLock := TCriticalSection.Create;
  FPending := TDictionary<Integer, TPendingRequest>.Create;
  FNotificationHandlers := TDictionary<string, TNotificationHandler>.Create;
  FRequestHandlers := TDictionary<string, TRequestHandler>.Create;
  FReaderDone := TEvent.Create(nil, True, True, '');
  FWorkersIdle := TEvent.Create(nil, True, True, '');
end;

destructor TJsonRpcClient.Destroy;
begin
  Stop;
  FWorkersIdle.Free;
  FReaderDone.Free;
  FRequestHandlers.Free;
  FNotificationHandlers.Free;
  FPending.Free;
  FWorkerLock.Free;
  FHandlerLock.Free;
  FWriteLock.Free;
  FPendingLock.Free;
  FIdLock.Free;
  inherited;
end;

function TJsonRpcClient.GetNextId: Integer;
begin
  FIdLock.Enter;
  try
    Result := FNextId;
    Inc(FNextId);
  finally
    FIdLock.Leave;
  end;
end;

procedure TJsonRpcClient.Start;
begin
  if FRunning then
    Exit;
  FRunning := True;
  FClosed := False;
  FReaderDone.ResetEvent;
  FReader := TReaderThread.Create(Self);
  FReader.Start;
end;

procedure TJsonRpcClient.RejectAllPending(const Reason: string);
var
  Pair: TPair<Integer, TPendingRequest>;
begin
  FPendingLock.Enter;
  try
    for Pair in FPending do
      Pair.Value.Reject(ErrorObject(JSONRPC_INTERNAL_ERROR, Reason));
  finally
    FPendingLock.Leave;
  end;
end;

procedure TJsonRpcClient.Stop;
begin
  FClosed := True;
  if not FRunning then
    Exit;
  FRunning := False;
  // Signal all pending requests so they don't block indefinitely.
  RejectAllPending('Client stopped');
  // The reader ends once the input closes; workers end once their handlers
  // return (pending requests fail fast now).
  FReaderDone.WaitFor(5000);
  FWorkersIdle.WaitFor(5000);
end;

procedure TJsonRpcClient.CloseOutput;
begin
  FWriteLock.Enter;
  try
    FOutputClosed := True;
  finally
    FWriteLock.Leave;
  end;
end;

function TJsonRpcClient.Finished: Boolean;
begin
  Result := (FReaderDone.WaitFor(0) = wrSignaled) and
    (FWorkersIdle.WaitFor(0) = wrSignaled);
end;

procedure TJsonRpcClient.WorkerStarted;
begin
  FWorkerLock.Enter;
  try
    Inc(FActiveWorkers);
    FWorkersIdle.ResetEvent;
  finally
    FWorkerLock.Leave;
  end;
end;

procedure TJsonRpcClient.WorkerFinished;
begin
  FWorkerLock.Enter;
  try
    Dec(FActiveWorkers);
    if FActiveWorkers = 0 then
      FWorkersIdle.SetEvent;
  finally
    FWorkerLock.Leave;
  end;
end;

procedure TJsonRpcClient.RunWork(Work: TRpcWork);
var
  Worker: TWorkerThread;
begin
  if FClosed then
  begin
    Work.Free;
    Exit;
  end;
  WorkerStarted;
  try
    Worker := TWorkerThread.Create(Self, Work);
  except
    Work.Free;
    WorkerFinished;
    raise;
  end;
  Worker.Start;
end;

function TJsonRpcClient.ReadMessage: TJSONObject;
var
  Header: TBytes;
  HeaderLen, ContentLength, BytesRead, TotalRead, P: Integer;
  Ch: Byte;
  Line, HeaderText: string;
  Buffer: TBytes;
  Parsed: TJSONValue;
begin
  Result := nil;
  // Read the header block up to the empty line (CR LF CR LF).
  SetLength(Header, 256);
  HeaderLen := 0;
  while True do
  begin
    BytesRead := FInputStream.Read(Ch, 1);
    if BytesRead <= 0 then
      Exit(nil);
    if HeaderLen = Length(Header) then
      SetLength(Header, HeaderLen * 2);
    Header[HeaderLen] := Ch;
    Inc(HeaderLen);
    if (HeaderLen >= 4) and (Header[HeaderLen - 4] = 13) and
      (Header[HeaderLen - 3] = 10) and (Header[HeaderLen - 2] = 13) and
      (Header[HeaderLen - 1] = 10) then
      Break;
    // Tolerate LF-only framing.
    if (HeaderLen >= 2) and (Header[HeaderLen - 2] = 10) and
      (Header[HeaderLen - 1] = 10) then
      Break;
  end;
  HeaderText := TEncoding.ASCII.GetString(Header, 0, HeaderLen);

  ContentLength := -1;
  while HeaderText <> '' do
  begin
    P := Pos(#10, HeaderText);
    if P = 0 then
    begin
      Line := HeaderText;
      HeaderText := '';
    end
    else
    begin
      Line := Copy(HeaderText, 1, P - 1);
      HeaderText := Copy(HeaderText, P + 1, MaxInt);
    end;
    Line := Trim(Line);
    if SameText(Copy(Line, 1, 15), 'Content-Length:') then
      ContentLength := StrToIntDef(Trim(Copy(Line, 16, MaxInt)), -1);
  end;
  if ContentLength <= 0 then
    Exit(TJSONObject.Create);  // nothing to read; ignored by the caller

  SetLength(Buffer, ContentLength);
  TotalRead := 0;
  while TotalRead < ContentLength do
  begin
    BytesRead := FInputStream.Read(Buffer[TotalRead], ContentLength - TotalRead);
    if BytesRead <= 0 then
      Exit(nil);
    Inc(TotalRead, BytesRead);
  end;

  Parsed := JsonParse(TEncoding.UTF8.GetString(Buffer));
  if Parsed is TJSONObject then
    Result := TJSONObject(Parsed)
  else
  begin
    Parsed.Free;
    Result := TJSONObject.Create;  // not an object: ignored
  end;
end;

procedure TJsonRpcClient.WriteMessage(const Msg: TJSONObject);
var
  Body: TBytes;
  HeaderBytes: TBytes;
begin
  Body := TEncoding.UTF8.GetBytes(Msg.ToJSON);
  HeaderBytes := TEncoding.ASCII.GetBytes(
    'Content-Length: ' + IntToStr(Length(Body)) + #13#10#13#10);

  FWriteLock.Enter;
  try
    if FOutputClosed then
      raise EJsonRpcError.Create('Connection closed');
    FOutputStream.WriteBuffer(HeaderBytes[0], Length(HeaderBytes));
    if Length(Body) > 0 then
      FOutputStream.WriteBuffer(Body[0], Length(Body));
  finally
    FWriteLock.Leave;
  end;
end;

procedure TJsonRpcClient.ReaderLoop;
var
  Msg: TJSONObject;
begin
  try
    while FRunning do
    begin
      try
        Msg := ReadMessage;
      except
        Msg := nil;
      end;
      if Msg = nil then
        Break;  // the server closed the connection
      try
        try
          HandleMessage(Msg);
        except
          // A malformed message never stops the reader.
        end;
      finally
        Msg.Free;
      end;
    end;
  finally
    FClosed := True;
    RejectAllPending('Connection closed');
    FReaderDone.SetEvent;
  end;
end;

procedure TJsonRpcClient.HandleMessage(const Msg: TJSONObject);
var
  MethodVal: TJSONValue;
  IdVal: TJSONValue;
begin
  MethodVal := Msg.GetValue('method');
  IdVal := Msg.GetValue('id');

  if Assigned(MethodVal) and Assigned(IdVal) then
    HandleRequest(IdVal, MethodVal.Value, Msg.GetValue('params'))
  else if Assigned(MethodVal) then
    HandleNotification(MethodVal.Value, Msg.GetValue('params'))
  else if Assigned(IdVal) then
    HandleResponse(Msg);
end;

procedure TJsonRpcClient.HandleResponse(const Msg: TJSONObject);
var
  IdVal, ErrorVal, ResultVal: TJSONValue;
  ReqId: Integer;
  Pending: TPendingRequest;
begin
  IdVal := Msg.GetValue('id');
  if not (IdVal is TJSONNumber) then
    Exit;
  ReqId := TJSONNumber(IdVal).AsInt;

  FPendingLock.Enter;
  try
    if not FPending.TryGetValue(ReqId, Pending) then
      Exit;
    FPending.Remove(ReqId);
    ErrorVal := Msg.GetValue('error');
    if Assigned(ErrorVal) and not (ErrorVal is TJSONNull) then
      Pending.Reject(ErrorVal.Clone as TJSONValue)
    else
    begin
      ResultVal := Msg.GetValue('result');
      if Assigned(ResultVal) then
        Pending.Resolve(ResultVal.Clone as TJSONValue)
      else
        Pending.Resolve(TJSONNull.Create);
    end;
  finally
    FPendingLock.Leave;
  end;
end;

procedure TJsonRpcClient.HandleNotification(const Method: string;
  const Params: TJSONValue);
var
  Handler: TNotificationHandler;
  Found: Boolean;
begin
  FHandlerLock.Enter;
  try
    Found := FNotificationHandlers.TryGetValue(Method, Handler);
  finally
    FHandlerLock.Leave;
  end;
  if Found then
    Handler(Method, Params);
end;

procedure TJsonRpcClient.HandleRequest(const Id: TJSONValue; const Method: string;
  const Params: TJSONValue);
var
  Handler: TRequestHandler;
  Found: Boolean;
  Response: TJSONObject;
begin
  FHandlerLock.Enter;
  try
    Found := FRequestHandlers.TryGetValue(Method, Handler);
  finally
    FHandlerLock.Leave;
  end;

  if Found then
  begin
    // Off the reader thread: the handler may send requests itself.
    RunWork(TRequestWork.Create(Self, Id, Method, Params, Handler));
    Exit;
  end;

  Response := TJSONObject.Create;
  try
    Response.AddPair('jsonrpc', '2.0');
    Response.AddPair('id', Id.Clone as TJSONValue);
    Response.AddPair('error',
      ErrorObject(JSONRPC_METHOD_NOT_FOUND, 'Method not found: ' + Method));
    WriteMessage(Response);
  finally
    Response.Free;
  end;
end;

function TJsonRpcClient.SendRequest(const Method: string; const Params: TJSONValue;
  TimeoutMs: Cardinal): TJSONValue;
var
  ReqId: Integer;
  Msg: TJSONObject;
  Pending: TPendingRequest;
  Completed: Boolean;
begin
  if FClosed then
    raise EJsonRpcError.CreateFmt('Connection closed: %s', [Method]);
  ReqId := GetNextId;
  Pending := TPendingRequest.Create;
  try
    FPendingLock.Enter;
    try
      FPending.Add(ReqId, Pending);
    finally
      FPendingLock.Leave;
    end;

    Msg := TJSONObject.Create;
    try
      Msg.AddPair('jsonrpc', '2.0');
      Msg.AddPair('id', TJSONNumber.Create(ReqId));
      Msg.AddPair('method', Method);
      if Assigned(Params) then
        Msg.AddPair('params', Params.Clone as TJSONValue);
      try
        WriteMessage(Msg);
      except
        FPendingLock.Enter;
        try
          FPending.Remove(ReqId);
        finally
          FPendingLock.Leave;
        end;
        raise;
      end;
    finally
      Msg.Free;
    end;

    Completed := Pending.WaitFor(TimeoutMs);
    FPendingLock.Enter;
    try
      FPending.Remove(ReqId);
    finally
      FPendingLock.Leave;
    end;
    if not Completed then
      raise EJsonRpcError.CreateFmt('Request timed out: %s (id=%d)', [Method, ReqId]);

    if Assigned(Pending.Error) then
      raise EJsonRpcError.CreateRpc(Method, Pending.Error);

    Result := Pending.TakeResult;
  finally
    Pending.Free;
  end;
end;

procedure TJsonRpcClient.SendNotification(const Method: string; const Params: TJSONValue);
var
  Msg: TJSONObject;
begin
  Msg := TJSONObject.Create;
  try
    Msg.AddPair('jsonrpc', '2.0');
    Msg.AddPair('method', Method);
    if Assigned(Params) then
      Msg.AddPair('params', Params.Clone as TJSONValue);
    WriteMessage(Msg);
  finally
    Msg.Free;
  end;
end;

procedure TJsonRpcClient.OnNotification(const Method: string;
  Handler: TNotificationHandler);
begin
  FHandlerLock.Enter;
  try
    FNotificationHandlers.AddOrSetValue(Method, Handler);
  finally
    FHandlerLock.Leave;
  end;
end;

procedure TJsonRpcClient.OnRequest(const Method: string;
  Handler: TRequestHandler);
begin
  FHandlerLock.Enter;
  try
    FRequestHandlers.AddOrSetValue(Method, Handler);
  finally
    FHandlerLock.Leave;
  end;
end;

end.
