{---------------------------------------------------------------------------------------------
 Copyright (c) Microsoft Corporation. All rights reserved.
 --------------------------------------------------------------------------------------------}

unit Copilot.Session;

{ A conversation session.

  SDK protocol 4 delivers custom tool calls, permission prompts,
  elicitations, slash commands and MCP OAuth requests as broadcast session
  events (external_tool.requested, permission.requested,
  elicitation.requested, command.execute, mcp.oauth_required). The session
  runs the matching handler on a worker thread and answers with the session
  RPC (session.tools.handlePendingToolCall,
  session.permissions.handlePendingPermissionRequest,
  session.ui.handlePendingElicitation, session.commands.handlePendingCommand,
  session.mcp.oauth.handlePendingRequest). Events of tools or handlers this
  session does not own are left to other clients. }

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
  Copilot.JsonCompat, Copilot.Types, Copilot.JsonRpc;

type
  TCopilotSession = class;

  TSessionHandlerEntry = record
    Id: Integer;
    EventType: string;  // '' = every event
    Handler: TSessionEventHandler;
  end;

  // Removes one event handler; owned by its session (see On_ and OnEvent).
  TSessionSubscription = class
  private
    FSession: TCopilotSession;
    FId: Integer;
  public
    constructor Create(ASession: TCopilotSession; AId: Integer);
    procedure Unsubscribe;
  end;

  TCopilotSession = class
  private
    FSessionId: string;
    FRpc: TJsonRpcClient;
    FHandlers: TList<TSessionHandlerEntry>;
    FSubscriptions: TObjectList<TSessionSubscription>;
    FHandlerLock: TCriticalSection;
    FNextHandlerId: Integer;
    FStreaming: Boolean;
    FModel: string;
    FTools: TArray<TTool>;
    FCommands: TArray<TCommandDefinition>;
    FOnPermissionRequest: TPermissionHandler;
    FOnUserInputRequest: TUserInputHandler;
    FOnElicitationRequest: TElicitationHandler;
    FOnExitPlanMode: TExitPlanModeHandler;
    FOnMcpAuthRequest: TMcpAuthHandler;
    FOnHostPolicyPreCheck: THostPolicyPreCheckHandler;
    FHooks: TSessionHooks;
    FOnShellAuthenticationRequest: TShellAuthenticationHandler;
    FStoreMemory: TMemoryStoreHandler;
    FOnDetach: TProc;
    FDisconnected: Boolean;
    // External tool requests (requestId) whose handler runs and whose answer
    // is not claimed yet; external_tool.completed removes them.
    FPendingTools: TDictionary<string, Boolean>;
    FStateLock: TCriticalSection;
    FActiveWork: Integer;
    FWorkIdle: TEvent;
    procedure DispatchEvent(const Event: TSessionEvent);
    function GetNextHandlerId: Integer;
    function AddHandler(const EventType: string;
      Handler: TSessionEventHandler): TUnsubscribeProc;
    function BuildSendParams(const Options: TMessageOptions): TJSONObject;
    procedure HandleBroadcastEvent(const EventType: string; Data: TJSONObject);
    function FindToolHandler(const ToolName: string; out Tool: TTool): Boolean;
    function ClaimTool(const RequestId: string): Boolean;
    procedure ReleaseTool(const RequestId: string);
    // Session RPC without a useful result; Params gains sessionId and is
    // freed. Raises on JSON-RPC errors.
    procedure Answer(const Method: string; Params: TJSONObject);
    procedure WorkStarted;
    procedure WorkFinished;
    procedure SendProgress(const RequestId, Message: string);
    procedure RunTool(Data: TJSONObject);
    procedure RunPermission(Data: TJSONObject);
    procedure RunElicitation(Data: TJSONObject);
    procedure RunCommand(Data: TJSONObject);
    procedure RunMcpAuth(Data: TJSONObject);
  public
    constructor Create(const ASessionId: string; ARpc: TJsonRpcClient;
      AStreaming: Boolean);
    destructor Destroy; override;

    // Send a message to the session (session.send; returns once admitted)
    procedure Send(const Options: TMessageOptions);

    // Send a message (session.send) and return the raw session.send result.
    // Subscribe to events (On_ / OnEvent) to follow the turn.
    function SendAndWait(const Options: TMessageOptions;
      TimeoutMs: Cardinal = 60000): TJSONValue;

    // Abort current processing (session.abort). Failures are raised.
    procedure Abort;

    // Get message history
    function GetMessages: TJSONArray;

    // Disconnect (detach from the session on the server; errors are raised)
    procedure Disconnect;

    // Detach this connection from the session (session.detach). The session
    // stays on disk and can be resumed later.
    procedure Detach;

    // Request an Auto routing tier for future turns that use the "auto"
    // model (session.model.switchAutoTier): 'fast', 'efficiency', 'balance'
    // or 'intelligence' (see the AutoTier* constants).
    procedure SwitchAutoTier(const Tier: string);

    // Re-run the enterprise Policy Helper
    // (session.managedSettings.recheckPolicyHelper). Caller frees the result.
    function RecheckPolicyHelper: TJSONValue;

    // Change the permission mode (session.permissions.setMode). Reason is
    // 'managed_policy' when enterprise policy refused the change.
    function SetPermissionMode(const Mode: string): TPermissionModeResult;

    // Permission capabilities of this session
    // (session.permissions.getCapabilities).
    function GetPermissionCapabilities: TPermissionsCapabilities;

    // Patch permission policy fields (session.permissions.configure). Params
    // is a PermissionsConfigureParams object without sessionId, for example
    // {"approveAllReadPermissionRequests":true}; the caller keeps ownership.
    // Returns the result's success flag.
    function ConfigurePermissions(Params: TJSONObject): Boolean;

    // Host policy pre-check (experimental): answer hostPolicy.preCheck with
    // Options.OnRequest and, when session.permissions.getCapabilities
    // reports hostPolicyPreCheck = true, declare it with
    // session.permissions.configure. CreateSession and ResumeSession do this
    // for TSessionConfig.HostPolicyPreCheck; call it again to declare a new
    // policy revision. Does nothing when OnRequest is not assigned.
    procedure ConfigureHostPolicyPreCheck(const Options: THostPolicyPreCheckOptions);

    // Ask the runtime to count this client as a consumer of EventType
    // (session.eventLog.registerInterest) and return the registration
    // handle. For 'mcp.oauth_required' the runtime then delegates MCP OAuth
    // to OnMcpAuthRequest; CreateSession and ResumeSession register it when
    // TSessionConfig.OnMcpAuthRequest is assigned.
    function RegisterEventInterest(const EventType: string): string;

    // Decode the data object of a tool.shell_output event.
    class function ParseShellOutput(Data: TJSONObject): TShellOutputEventData; static;

    // Decode the data object of a tool.execution_progress event.
    class function ParseToolProgress(Data: TJSONObject): TToolProgressEventData; static;

    // Subscribe to all events; returns an unsubscribe procedure
    function On_(Handler: TSessionEventHandler): TUnsubscribeProc;

    // Subscribe to a specific event type; returns an unsubscribe procedure
    function OnEvent(const EventType: string;
      Handler: TSessionEventHandler): TUnsubscribeProc;

    // Remove a handler by its id
    procedure Off(HandlerId: Integer);

    // Handle an incoming session event (the event object of a session.event
    // notification) from the RPC layer: answers the broadcast requests this
    // session owns, then calls the event handlers.
    procedure HandleSessionEvent(const ASessionId: string;
      EventObj: TJSONObject); overload;
    procedure HandleSessionEvent(const EventType, ASessionId: string;
      Data: TJSONObject); overload;

    // Run the handler of a tool (outside the event path).
    function HandleToolCall(const ToolName: string; Args: TJSONObject;
      const Invocation: TToolInvocation): TToolResultObject;

    // Ask the permission handler (pdNoResult when none is set).
    function HandlePermission(const Request: TPermissionRequest): TPermissionResult;

    // Handle a user input request from the server
    function HandleUserInput(const Request: TUserInputRequest): TUserInputResponse;

    // Handle an exit plan mode request from the server
    function HandleExitPlanMode(const Request: TExitPlanModeRequest): TExitPlanModeResult;

    // Handle a shell authentication prompt; False when no handler is set
    function HandleShellAuthentication(const Request: TShellAuthenticationRequest;
      out Response: TShellAuthenticationResponse): Boolean;

    // Handle a memory store request; False when no handler is set
    function HandleStoreMemory(const Memory: TStoredMemory): Boolean;

    // Handle a hostPolicy.preCheck request; False when no handler is set.
    function HandleHostPolicyPreCheck(const Request: THostPolicyPreCheckRequest;
      out Reply: THostPolicyPreCheckResult): Boolean;

    // Stop answering broadcast requests and reporting progress (called on
    // detach and when the client stops).
    procedure MarkDisconnected;

    // Keep this session alive while a request handler runs: False once the
    // session is disconnected. Pair every True result with EndWork.
    function BeginWork: Boolean;
    procedure EndWork;
    // Wait until no handler of this session runs; False on timeout.
    function WaitIdle(TimeoutMs: Cardinal): Boolean;

    property SessionId: string read FSessionId;
    property Streaming: Boolean read FStreaming write FStreaming;
    property Model: string read FModel write FModel;
    property Tools: TArray<TTool> read FTools write FTools;
    property Commands: TArray<TCommandDefinition> read FCommands write FCommands;
    property OnPermissionRequest: TPermissionHandler
      read FOnPermissionRequest write FOnPermissionRequest;
    property OnUserInputRequest: TUserInputHandler
      read FOnUserInputRequest write FOnUserInputRequest;
    property OnElicitationRequest: TElicitationHandler
      read FOnElicitationRequest write FOnElicitationRequest;
    property OnExitPlanMode: TExitPlanModeHandler
      read FOnExitPlanMode write FOnExitPlanMode;
    property OnMcpAuthRequest: TMcpAuthHandler
      read FOnMcpAuthRequest write FOnMcpAuthRequest;
    property OnHostPolicyPreCheck: THostPolicyPreCheckHandler
      read FOnHostPolicyPreCheck write FOnHostPolicyPreCheck;
    property Hooks: TSessionHooks read FHooks write FHooks;
    property OnShellAuthenticationRequest: TShellAuthenticationHandler
      read FOnShellAuthenticationRequest write FOnShellAuthenticationRequest;
    property StoreMemory: TMemoryStoreHandler
      read FStoreMemory write FStoreMemory;
    // Called once when the session is detached (releases client registrations)
    property OnDetach: TProc read FOnDetach write FOnDetach;
    property Disconnected: Boolean read FDisconnected;
  end;

implementation

type
  TBroadcastKind = (bkTool, bkPermission, bkElicitation, bkCommand, bkMcpAuth);

  // Runs one broadcast request on a worker thread.
  TBroadcastWork = class(TRpcWork)
  private
    FSession: TCopilotSession;
    FKind: TBroadcastKind;
    FData: TJSONObject;
  public
    constructor Create(ASession: TCopilotSession; AKind: TBroadcastKind;
      AData: TJSONObject);
    destructor Destroy; override;
    procedure Execute; override;
  end;

  // Progress reporter of one tool call; disabled once its handler returns.
  TToolProgressReporter = class(TInterfacedObject, IToolProgressReporter)
  private
    FSession: TCopilotSession;
    FRequestId: string;
    FEnabled: Boolean;
    FLock: TCriticalSection;
  public
    constructor Create(ASession: TCopilotSession; const ARequestId: string);
    destructor Destroy; override;
    procedure Report(const Message: string);
    procedure Disable;
  end;

// Non-empty text of an exception.
function ErrorText(E: Exception): string;
begin
  Result := E.Message;
  if Result = '' then
    Result := E.ClassName;
end;

// JSON object parsed from Text, or nil when Text is empty or not an object.
function ParseObject(const Text: string): TJSONObject;
var
  Parsed: TJSONValue;
begin
  Result := nil;
  if Text = '' then
    Exit;
  Parsed := JsonParse(Text);
  if Parsed is TJSONObject then
    Result := TJSONObject(Parsed)
  else
    Parsed.Free;
end;

{ TSessionSubscription }

constructor TSessionSubscription.Create(ASession: TCopilotSession; AId: Integer);
begin
  inherited Create;
  FSession := ASession;
  FId := AId;
end;

procedure TSessionSubscription.Unsubscribe;
begin
  FSession.Off(FId);
end;

{ TBroadcastWork }

constructor TBroadcastWork.Create(ASession: TCopilotSession; AKind: TBroadcastKind;
  AData: TJSONObject);
begin
  inherited Create;
  FSession := ASession;
  FKind := AKind;
  FData := JsonClone(AData) as TJSONObject;
  if FData = nil then
    FData := TJSONObject.Create;
  FSession.WorkStarted;
end;

destructor TBroadcastWork.Destroy;
begin
  FData.Free;
  FSession.WorkFinished;
  inherited;
end;

procedure TBroadcastWork.Execute;
begin
  case FKind of
    bkTool: FSession.RunTool(FData);
    bkPermission: FSession.RunPermission(FData);
    bkElicitation: FSession.RunElicitation(FData);
    bkCommand: FSession.RunCommand(FData);
    bkMcpAuth: FSession.RunMcpAuth(FData);
  end;
end;

{ TToolProgressReporter }

constructor TToolProgressReporter.Create(ASession: TCopilotSession;
  const ARequestId: string);
begin
  inherited Create;
  FSession := ASession;
  FRequestId := ARequestId;
  FEnabled := True;
  FLock := TCriticalSection.Create;
end;

destructor TToolProgressReporter.Destroy;
begin
  FLock.Free;
  inherited;
end;

procedure TToolProgressReporter.Report(const Message: string);
begin
  FLock.Enter;
  try
    if FEnabled then
      FSession.SendProgress(FRequestId, Message);
  finally
    FLock.Leave;
  end;
end;

procedure TToolProgressReporter.Disable;
begin
  FLock.Enter;
  try
    FEnabled := False;
  finally
    FLock.Leave;
  end;
end;

{ TCopilotSession }

constructor TCopilotSession.Create(const ASessionId: string;
  ARpc: TJsonRpcClient; AStreaming: Boolean);
begin
  inherited Create;
  FSessionId := ASessionId;
  FRpc := ARpc;
  FStreaming := AStreaming;
  FNextHandlerId := 1;
  FHandlers := TList<TSessionHandlerEntry>.Create;
  FSubscriptions := TObjectList<TSessionSubscription>.Create(True);
  FHandlerLock := TCriticalSection.Create;
  FPendingTools := TDictionary<string, Boolean>.Create;
  FStateLock := TCriticalSection.Create;
  FWorkIdle := TEvent.Create(nil, True, True, '');
end;

destructor TCopilotSession.Destroy;
begin
  MarkDisconnected;
  // Broadcast handlers still running reference this session.
  FWorkIdle.WaitFor(5000);
  FWorkIdle.Free;
  FStateLock.Free;
  FPendingTools.Free;
  FHandlerLock.Free;
  FSubscriptions.Free;
  FHandlers.Free;
  inherited;
end;

procedure TCopilotSession.MarkDisconnected;
begin
  FStateLock.Enter;
  try
    FDisconnected := True;
    FPendingTools.Clear;
  finally
    FStateLock.Leave;
  end;
end;

procedure TCopilotSession.WorkStarted;
begin
  FStateLock.Enter;
  try
    Inc(FActiveWork);
    FWorkIdle.ResetEvent;
  finally
    FStateLock.Leave;
  end;
end;

procedure TCopilotSession.WorkFinished;
begin
  FStateLock.Enter;
  try
    Dec(FActiveWork);
    if FActiveWork = 0 then
      FWorkIdle.SetEvent;
  finally
    FStateLock.Leave;
  end;
end;

function TCopilotSession.BeginWork: Boolean;
begin
  FStateLock.Enter;
  try
    Result := not FDisconnected;
    if Result then
    begin
      Inc(FActiveWork);
      FWorkIdle.ResetEvent;
    end;
  finally
    FStateLock.Leave;
  end;
end;

procedure TCopilotSession.EndWork;
begin
  WorkFinished;
end;

function TCopilotSession.WaitIdle(TimeoutMs: Cardinal): Boolean;
begin
  Result := FWorkIdle.WaitFor(TimeoutMs) = wrSignaled;
end;

function TCopilotSession.GetNextHandlerId: Integer;
begin
  FHandlerLock.Enter;
  try
    Result := FNextHandlerId;
    Inc(FNextHandlerId);
  finally
    FHandlerLock.Leave;
  end;
end;

function TCopilotSession.BuildSendParams(const Options: TMessageOptions): TJSONObject;
var
  HeadersObj, JsonSchema, ResponseFormatObj: TJSONObject;
  Header: TPair<string, string>;
begin
  Result := TJSONObject.Create;
  Result.AddPair('sessionId', FSessionId);
  // SDK protocol 4 requires the message text as "prompt".
  Result.AddPair('prompt', Options.Prompt);
  if Options.Model <> '' then
    Result.AddPair('model', Options.Model);
  if Options.AgentMode <> '' then
    Result.AddPair('agentMode', Options.AgentMode);
  if Options.DisplayPrompt <> '' then
    Result.AddPair('displayPrompt', Options.DisplayPrompt);
  if Assigned(Options.RequestHeaders) and (Options.RequestHeaders.Count > 0) then
  begin
    HeadersObj := TJSONObject.Create;
    for Header in Options.RequestHeaders do
      HeadersObj.AddPair(Header.Key, Header.Value);
    Result.AddPair('requestHeaders', HeadersObj);
  end;
  // Message source (MessageSource): 'user', 'system' or 'agent-<id>'.
  if Options.Source <> '' then
    Result.AddPair('source', Options.Source);
  if Options.ClientTurnId <> '' then
    Result.AddPair('clientTurnId', Options.ClientTurnId);
  // Structured output (responseSchema) => responseFormat json_schema.
  if Assigned(Options.ResponseSchema) then
  begin
    JsonSchema := TJSONObject.Create;
    JsonSchema.AddPair('name', 'response');
    JsonSchema.AddPair('strict', TJSONBool.Create(True));
    JsonSchema.AddPair('schema', Options.ResponseSchema.Clone as TJSONValue);
    ResponseFormatObj := TJSONObject.Create;
    ResponseFormatObj.AddPair('type', 'json_schema');
    ResponseFormatObj.AddPair('jsonSchema', JsonSchema);
    Result.AddPair('responseFormat', ResponseFormatObj);
  end;
end;

procedure TCopilotSession.Send(const Options: TMessageOptions);
var
  Params: TJSONObject;
begin
  Params := BuildSendParams(Options);
  try
    FRpc.SendRequest('session.send', Params).Free;
  finally
    Params.Free;
  end;
end;

function TCopilotSession.SendAndWait(const Options: TMessageOptions;
  TimeoutMs: Cardinal): TJSONValue;
var
  Params: TJSONObject;
begin
  Params := BuildSendParams(Options);
  try
    Result := FRpc.SendRequest('session.send', Params, TimeoutMs);
  finally
    Params.Free;
  end;
end;

procedure TCopilotSession.Abort;
var
  Params: TJSONObject;
begin
  Params := TJSONObject.Create;
  try
    Params.AddPair('sessionId', FSessionId);
    // SDK protocol 4 reports failures as JSON-RPC errors (raised here).
    FRpc.SendRequest('session.abort', Params).Free;
  finally
    Params.Free;
  end;
end;

function TCopilotSession.GetMessages: TJSONArray;
var
  Params: TJSONObject;
  ResultVal: TJSONValue;
begin
  Params := TJSONObject.Create;
  try
    Params.AddPair('sessionId', FSessionId);
    ResultVal := FRpc.SendRequest('session.getMessages', Params);
  finally
    Params.Free;
  end;
  if ResultVal is TJSONArray then
    Result := TJSONArray(ResultVal)
  else
  begin
    ResultVal.Free;
    Result := TJSONArray.Create;
  end;
end;

procedure TCopilotSession.Disconnect;
begin
  Detach;
end;

procedure TCopilotSession.Detach;
var
  Params: TJSONObject;
  Callback: TProc;
begin
  Params := TJSONObject.Create;
  try
    Params.AddPair('sessionId', FSessionId);
    try
      FRpc.SendRequest('session.detach', Params).Free;
    finally
      MarkDisconnected;
      // Release the client registrations owned by this session once.
      Callback := FOnDetach;
      FOnDetach := nil;
      if Assigned(Callback) then
        Callback();
    end;
  finally
    Params.Free;
  end;
end;

procedure TCopilotSession.SwitchAutoTier(const Tier: string);
var
  Params: TJSONObject;
begin
  Params := TJSONObject.Create;
  try
    Params.AddPair('sessionId', FSessionId);
    Params.AddPair('autoTier', Tier);
    FRpc.SendRequest('session.model.switchAutoTier', Params).Free;
  finally
    Params.Free;
  end;
end;

function TCopilotSession.RecheckPolicyHelper: TJSONValue;
var
  Params: TJSONObject;
begin
  Params := TJSONObject.Create;
  try
    Params.AddPair('sessionId', FSessionId);
    Result := FRpc.SendRequest('session.managedSettings.recheckPolicyHelper', Params);
  finally
    Params.Free;
  end;
end;

function TCopilotSession.SetPermissionMode(const Mode: string): TPermissionModeResult;
var
  Params: TJSONObject;
  ResultVal: TJSONValue;
begin
  Result := Default(TPermissionModeResult);
  Params := TJSONObject.Create;
  try
    Params.AddPair('sessionId', FSessionId);
    Params.AddPair('mode', Mode);
    ResultVal := FRpc.SendRequest('session.permissions.setMode', Params);
  finally
    Params.Free;
  end;
  try
    Result.Success := JsonBool(ResultVal, 'success', False);
    Result.Mode := JsonStr(ResultVal, 'mode', '');
    Result.Reason := JsonStr(ResultVal, 'reason', '');
  finally
    ResultVal.Free;
  end;
end;

function TCopilotSession.GetPermissionCapabilities: TPermissionsCapabilities;
var
  Params: TJSONObject;
  ResultVal: TJSONValue;
begin
  Result := Default(TPermissionsCapabilities);
  Params := TJSONObject.Create;
  try
    Params.AddPair('sessionId', FSessionId);
    ResultVal := FRpc.SendRequest('session.permissions.getCapabilities', Params);
  finally
    Params.Free;
  end;
  try
    Result.AssistedApproval := JsonBool(ResultVal, 'assistedApproval', False);
    Result.BypassPermissions := JsonBool(ResultVal, 'bypassPermissions', False);
    if JsonIsTrue(ResultVal, 'hostPolicyPreCheck') then
      Result.HostPolicyPreCheck := obTrue
    else if JsonIsFalse(ResultVal, 'hostPolicyPreCheck') then
      Result.HostPolicyPreCheck := obFalse
    else
      Result.HostPolicyPreCheck := obUnset;
  finally
    ResultVal.Free;
  end;
end;

function TCopilotSession.ConfigurePermissions(Params: TJSONObject): Boolean;
var
  Wire: TJSONObject;
  Pair: TJSONPair;
  ResultVal: TJSONValue;
begin
  Wire := TJSONObject.Create;
  try
    Wire.AddPair('sessionId', FSessionId);
    if Assigned(Params) then
      for Pair in Params do
        if Pair.JsonString.Value <> 'sessionId' then
          Wire.AddPair(Pair.JsonString.Value, Pair.JsonValue.Clone as TJSONValue);
    ResultVal := FRpc.SendRequest('session.permissions.configure', Wire);
  finally
    Wire.Free;
  end;
  try
    Result := JsonBool(ResultVal, 'success', False);
  finally
    ResultVal.Free;
  end;
end;

function TCopilotSession.RegisterEventInterest(const EventType: string): string;
var
  Params: TJSONObject;
  ResultVal: TJSONValue;
begin
  Params := TJSONObject.Create;
  try
    Params.AddPair('sessionId', FSessionId);
    Params.AddPair('eventType', EventType);
    ResultVal := FRpc.SendRequest('session.eventLog.registerInterest', Params);
  finally
    Params.Free;
  end;
  try
    Result := JsonStr(ResultVal, 'handle', '');
  finally
    ResultVal.Free;
  end;
end;

procedure TCopilotSession.ConfigureHostPolicyPreCheck(
  const Options: THostPolicyPreCheckOptions);
var
  Params, PreCheck: TJSONObject;
begin
  if not Assigned(Options.OnRequest) then
    Exit;
  FOnHostPolicyPreCheck := Options.OnRequest;
  if GetPermissionCapabilities.HostPolicyPreCheck <> obTrue then
    Exit;
  Params := TJSONObject.Create;
  try
    PreCheck := TJSONObject.Create;
    PreCheck.AddPair('enabled', TJSONBool.Create(True));
    PreCheck.AddPair('policyRevision', TJSONNumber.Create(Options.PolicyRevision));
    Params.AddPair('hostPolicyPreCheck', PreCheck);
    ConfigurePermissions(Params);
  finally
    Params.Free;
  end;
end;

class function TCopilotSession.ParseShellOutput(Data: TJSONObject): TShellOutputEventData;
begin
  Result := Default(TShellOutputEventData);
  if not Assigned(Data) then
    Exit;
  Result.ToolCallId := JsonStr(Data, 'toolCallId', '');
  Result.Text := JsonStr(Data, 'text', '');
  Result.Sequence := JsonInt(Data, 'sequence', 0);
  Result.Stream := JsonStr(Data, 'stream', '');
end;

class function TCopilotSession.ParseToolProgress(Data: TJSONObject): TToolProgressEventData;
begin
  Result := Default(TToolProgressEventData);
  if not Assigned(Data) then
    Exit;
  Result.ToolCallId := JsonStr(Data, 'toolCallId', '');
  Result.ProgressMessage := JsonStr(Data, 'progressMessage', '');
end;

function TCopilotSession.HandleShellAuthentication(
  const Request: TShellAuthenticationRequest;
  out Response: TShellAuthenticationResponse): Boolean;
begin
  Response := Default(TShellAuthenticationResponse);
  Result := Assigned(FOnShellAuthenticationRequest);
  if Result then
    Response := FOnShellAuthenticationRequest(Request);
end;

function TCopilotSession.HandleStoreMemory(const Memory: TStoredMemory): Boolean;
begin
  Result := Assigned(FStoreMemory);
  if Result then
    FStoreMemory(Memory);
end;

function TCopilotSession.HandleHostPolicyPreCheck(
  const Request: THostPolicyPreCheckRequest;
  out Reply: THostPolicyPreCheckResult): Boolean;
begin
  Reply := Default(THostPolicyPreCheckResult);
  Result := Assigned(FOnHostPolicyPreCheck) and not FDisconnected;
  if Result then
    Reply := FOnHostPolicyPreCheck(Request);
end;

function TCopilotSession.AddHandler(const EventType: string;
  Handler: TSessionEventHandler): TUnsubscribeProc;
var
  Entry: TSessionHandlerEntry;
  Subscription: TSessionSubscription;
begin
  Entry.Id := GetNextHandlerId;
  Entry.EventType := EventType;
  Entry.Handler := Handler;
  Subscription := TSessionSubscription.Create(Self, Entry.Id);
  FHandlerLock.Enter;
  try
    FHandlers.Add(Entry);
    FSubscriptions.Add(Subscription);
  finally
    FHandlerLock.Leave;
  end;
  Result := Subscription.Unsubscribe;
end;

function TCopilotSession.On_(Handler: TSessionEventHandler): TUnsubscribeProc;
begin
  Result := AddHandler('', Handler);
end;

function TCopilotSession.OnEvent(const EventType: string;
  Handler: TSessionEventHandler): TUnsubscribeProc;
begin
  Result := AddHandler(EventType, Handler);
end;

procedure TCopilotSession.Off(HandlerId: Integer);
var
  I: Integer;
begin
  FHandlerLock.Enter;
  try
    for I := FHandlers.Count - 1 downto 0 do
      if FHandlers[I].Id = HandlerId then
        FHandlers.Delete(I);
  finally
    FHandlerLock.Leave;
  end;
end;

procedure TCopilotSession.HandleSessionEvent(const EventType, ASessionId: string;
  Data: TJSONObject);
var
  EventObj: TJSONObject;
begin
  EventObj := TJSONObject.Create;
  try
    EventObj.AddPair('type', EventType);
    if Assigned(Data) then
      EventObj.AddPair('data', Data.Clone as TJSONValue);
    HandleSessionEvent(ASessionId, EventObj);
  finally
    EventObj.Free;
  end;
end;

procedure TCopilotSession.HandleSessionEvent(const ASessionId: string;
  EventObj: TJSONObject);
var
  Event: TSessionEvent;
begin
  if (ASessionId <> FSessionId) or not Assigned(EventObj) then
    Exit;

  Event := Default(TSessionEvent);
  Event.EventType := JsonStr(EventObj, 'type', '');
  Event.Id := JsonStr(EventObj, 'id', '');
  Event.Timestamp := JsonStr(EventObj, 'timestamp', '');
  Event.ParentId := JsonStr(EventObj, 'parentId', '');
  Event.AgentId := JsonStr(EventObj, 'agentId', '');
  Event.Ephemeral := JsonBool(EventObj, 'ephemeral', False);
  Event.OccurredAt := JsonStr(EventObj, 'occurredAt', '');
  Event.SessionId := ASessionId;
  Event.Data := JsonObj(EventObj, 'data');

  // Broadcast requests first (their handlers run on worker threads), then
  // the event handlers.
  HandleBroadcastEvent(Event.EventType, Event.Data);
  DispatchEvent(Event);
end;

procedure TCopilotSession.DispatchEvent(const Event: TSessionEvent);
var
  Handlers: TArray<TSessionEventHandler>;
  Entry: TSessionHandlerEntry;
  I: Integer;
begin
  Handlers := nil;
  FHandlerLock.Enter;
  try
    for Entry in FHandlers do
      if (Entry.EventType = '') or (Entry.EventType = Event.EventType) then
      begin
        SetLength(Handlers, Length(Handlers) + 1);
        Handlers[High(Handlers)] := Entry.Handler;
      end;
  finally
    FHandlerLock.Leave;
  end;

  for I := 0 to High(Handlers) do
  begin
    try
      Handlers[I](Event);
    except
      // Swallow handler exceptions to avoid crashing the reader
    end;
  end;
end;

function TCopilotSession.FindToolHandler(const ToolName: string;
  out Tool: TTool): Boolean;
var
  Candidate: TTool;
begin
  Tool := Default(TTool);
  for Candidate in FTools do
    if (Candidate.Name = ToolName) and Assigned(Candidate.Handler) then
    begin
      Tool := Candidate;
      Exit(True);
    end;
  Result := False;
end;

procedure TCopilotSession.HandleBroadcastEvent(const EventType: string;
  Data: TJSONObject);
var
  RequestId: string;
  Tool: TTool;
  Kind: TBroadcastKind;
  Run: Boolean;
begin
  if FDisconnected or not Assigned(Data) then
    Exit;
  RequestId := JsonStr(Data, 'requestId', '');
  Run := False;
  Kind := bkTool;

  if EventType = 'external_tool.requested' then
  begin
    // Another client may own the tool: never answer for it.
    if JsonIsFalse(Data, 'hasHandler') or (RequestId = '') or
      not FindToolHandler(JsonStr(Data, 'toolName', ''), Tool) then
      Exit;
    FStateLock.Enter;
    try
      Run := not FPendingTools.ContainsKey(RequestId);  // ignore duplicates
      if Run then
        FPendingTools.Add(RequestId, True);
    finally
      FStateLock.Leave;
    end;
    Kind := bkTool;
  end
  else if EventType = 'external_tool.completed' then
  begin
    // Completed elsewhere while our handler runs: do not answer it.
    ReleaseTool(RequestId);
    Exit;
  end
  else if EventType = 'permission.requested' then
  begin
    // A permissionRequest hook already resolved it.
    Run := (RequestId <> '') and Assigned(FOnPermissionRequest) and
      not JsonIsTrue(Data, 'resolvedByHook');
    Kind := bkPermission;
  end
  else if EventType = 'elicitation.requested' then
  begin
    Run := (RequestId <> '') and Assigned(FOnElicitationRequest);
    Kind := bkElicitation;
  end
  else if EventType = 'command.execute' then
  begin
    Run := RequestId <> '';
    Kind := bkCommand;
  end
  else if EventType = 'mcp.oauth_required' then
  begin
    Run := (RequestId <> '') and Assigned(FOnMcpAuthRequest);
    Kind := bkMcpAuth;
  end;

  if Run then
    FRpc.RunWork(TBroadcastWork.Create(Self, Kind, Data));
end;

function TCopilotSession.ClaimTool(const RequestId: string): Boolean;
begin
  FStateLock.Enter;
  try
    Result := (not FDisconnected) and FPendingTools.ContainsKey(RequestId);
    if Result then
      FPendingTools.Remove(RequestId);
  finally
    FStateLock.Leave;
  end;
end;

procedure TCopilotSession.ReleaseTool(const RequestId: string);
begin
  FStateLock.Enter;
  try
    FPendingTools.Remove(RequestId);
  finally
    FStateLock.Leave;
  end;
end;

procedure TCopilotSession.Answer(const Method: string; Params: TJSONObject);
begin
  try
    Params.AddPair('sessionId', FSessionId);
    // {"success":false} (another client answered first) is not an error.
    FRpc.SendRequest(Method, Params).Free;
  finally
    Params.Free;
  end;
end;

procedure TCopilotSession.SendProgress(const RequestId, Message: string);
var
  Params: TJSONObject;
begin
  if FDisconnected or FRpc.Closed then
    Exit;
  Params := TJSONObject.Create;
  Params.AddPair('requestId', RequestId);
  Params.AddPair('message', Message);
  try
    Answer('session.tools.reportProgress', Params);
  except
    // Best effort: runtimes without the method answer -32601.
  end;
end;

procedure TCopilotSession.RunTool(Data: TJSONObject);
var
  RequestId, Failure: string;
  Tool: TTool;
  Args: TJSONObject;
  OwnsArgs, Failed, Claimed: Boolean;
  Invocation: TToolInvocation;
  Reporter: TToolProgressReporter;
  ToolResult: TToolResultObject;
  Params, Failure2: TJSONObject;
  Attempt: Integer;
begin
  RequestId := JsonStr(Data, 'requestId', '');
  if not FindToolHandler(JsonStr(Data, 'toolName', ''), Tool) then
  begin
    ReleaseTool(RequestId);
    Exit;
  end;

  Args := JsonObj(Data, 'arguments');
  OwnsArgs := not Assigned(Args);
  if OwnsArgs then
    Args := TJSONObject.Create;
  Reporter := TToolProgressReporter.Create(Self, RequestId);
  Invocation := Default(TToolInvocation);
  Invocation.ToolCallId := JsonStr(Data, 'toolCallId', '');
  Invocation.SessionId := FSessionId;
  Invocation.ToolName := Tool.Name;
  Invocation.RequestId := RequestId;
  Invocation.WorkingDirectory := JsonStr(Data, 'workingDirectory', '');
  Invocation.Traceparent := JsonStr(Data, 'traceparent', '');
  Invocation.Tracestate := JsonStr(Data, 'tracestate', '');
  Invocation.ProgressReporter := Reporter;
  Failed := False;
  Failure := '';
  ToolResult := Default(TToolResultObject);
  try
    try
      ToolResult := Tool.Handler(Args, Invocation);
    except
      on E: Exception do
      begin
        Failed := True;
        Failure := ErrorText(E);
      end;
    end;
  finally
    // The handler may keep its invocation: stop its progress reports.
    Reporter.Disable;
    Invocation.ProgressReporter := nil;
    if OwnsArgs then
      Args.Free;
  end;

  // Claim before answering: external_tool.completed can arrive before the
  // answer's response. A request completed meanwhile is no longer ours.
  Claimed := ClaimTool(RequestId);
  if not Claimed then
    Exit;

  if not Failed then
  begin
    Params := TJSONObject.Create;
    Params.AddPair('requestId', RequestId);
    if ToolResult.IsError then
    begin
      Failure2 := TJSONObject.Create;
      Failure2.AddPair('textResultForLlm', ToolResult.Content);
      Failure2.AddPair('resultType', 'failure');
      Params.AddPair('result', Failure2);
    end
    else
      Params.AddPair('result', ToolResult.Content);
    try
      Answer('session.tools.handlePendingToolCall', Params);
      Exit;
    except
      on E: Exception do
        // The result never reached the runtime: answer with the failure.
        Failure := ErrorText(E);
    end;
    Params := TJSONObject.Create;
    Params.AddPair('requestId', RequestId);
    Params.AddPair('error', Failure);
    try
      Answer('session.tools.handlePendingToolCall', Params);
    except
      // Connection lost or RPC error: nothing more to do.
    end;
    Exit;
  end;

  // Handler errors are initial replies too: retry delivery once.
  for Attempt := 1 to 2 do
  begin
    Params := TJSONObject.Create;
    Params.AddPair('requestId', RequestId);
    Params.AddPair('error', Failure);
    try
      Answer('session.tools.handlePendingToolCall', Params);
      Exit;
    except
      on E: Exception do
      begin
        if FDisconnected or FRpc.Closed then
          Exit;
        Failure := ErrorText(E);
      end;
    end;
  end;
end;

procedure TCopilotSession.RunPermission(Data: TJSONObject);
var
  Request: TPermissionRequest;
  RequestObj: TJSONObject;
  Decision: TPermissionResult;
  Kind, Resource: string;
  Params, ResultObj: TJSONObject;

  procedure SendKind(const AKind, Feedback: string);
  begin
    Params := TJSONObject.Create;
    Params.AddPair('requestId', Request.RequestId);
    ResultObj := TJSONObject.Create;
    ResultObj.AddPair('kind', AKind);
    if Feedback <> '' then
      ResultObj.AddPair('feedback', Feedback);
    Params.AddPair('result', ResultObj);
    Answer('session.permissions.handlePendingPermissionRequest', Params);
  end;

begin
  RequestObj := JsonObj(Data, 'permissionRequest');
  Request := Default(TPermissionRequest);
  Request.SessionId := FSessionId;
  Request.RequestId := JsonStr(Data, 'requestId', '');
  Request.Kind := JsonStr(RequestObj, 'kind', '');
  Request.ToolCallId := JsonStr(RequestObj, 'toolCallId', '');
  Request.ToolName := JsonStr(RequestObj, 'toolName', '');
  Request.RequestJson := JsonText(RequestObj);
  Request.PromptRequestJson := JsonMemberText(Data, 'promptRequest');
  Request.AgentMode := JsonStr(Data, 'agentMode', '');
  Request.PermissionMode := JsonStr(Data, 'permissionMode', '');
  Request.OwnerSessionId := JsonStr(Data, 'ownerSessionId', '');
  Request.ProgramToolCallId := JsonStr(Data, 'programToolCallId', '');
  Resource := JsonStr(RequestObj, 'path', '');
  if Resource = '' then
    Resource := JsonStr(RequestObj, 'fileName', '');
  if Resource = '' then
    Resource := JsonStr(RequestObj, 'fullCommandText', '');
  if Resource = '' then
    Resource := JsonStr(RequestObj, 'url', '');
  if Resource = '' then
    Resource := Request.ToolName;
  Request.Resource := Resource;
  Request.Description := JsonStr(RequestObj, 'intention',
    JsonStr(RequestObj, 'toolDescription', ''));

  try
    Decision := FOnPermissionRequest(Request);
    Kind := PermissionDecisionKind(Decision.Decision);
    if Kind = '' then
      Exit;  // pdNoResult: another client decides
    if FDisconnected then
      Exit;
    if Kind = 'reject' then
      SendKind(Kind, Decision.Feedback)
    else
      SendKind(Kind, '');
  except
    // The handler or the delivery failed: the user is not available.
    if FDisconnected then
      Exit;
    try
      SendKind('user-not-available', '');
    except
      // Connection lost or RPC error: nothing more to do.
    end;
  end;
end;

procedure TCopilotSession.RunElicitation(Data: TJSONObject);
var
  Request: TElicitationRequest;
  Response: TElicitationResponse;
  Action: string;
  Params, ResultObj, Content, Meta: TJSONObject;
begin
  Request := Default(TElicitationRequest);
  Request.SessionId := FSessionId;
  Request.RequestId := JsonStr(Data, 'requestId', '');
  Request.Id := Request.RequestId;
  Request.Message := JsonStr(Data, 'message', '');
  Request.RequestedSchemaJson := JsonMemberText(Data, 'requestedSchema');
  Request.Mode := JsonStr(Data, 'mode', '');
  Request.ElicitationSource := JsonStr(Data, 'elicitationSource', '');
  Request.Url := JsonStr(Data, 'url', '');
  Request.MetaJson := JsonMemberText(Data, '_meta');
  try
    Response := FOnElicitationRequest(Request);
    Action := Response.Action;
    if Action = '' then
      Action := Response.Result;
    if (Action <> ElicitationActionAccept) and
      (Action <> ElicitationActionDecline) then
      Action := ElicitationActionCancel;
    if FDisconnected then
      Exit;
    Params := TJSONObject.Create;
    Params.AddPair('requestId', Request.RequestId);
    ResultObj := TJSONObject.Create;
    Params.AddPair('result', ResultObj);
    ResultObj.AddPair('action', Action);
    Content := ParseObject(Response.ContentJson);
    if Assigned(Content) then
      ResultObj.AddPair('content', Content);
    Meta := ParseObject(Response.MetaJson);
    if Assigned(Meta) then
      ResultObj.AddPair('_meta', Meta);
    Answer('session.ui.handlePendingElicitation', Params);
  except
    // Cancel so the request does not hang.
    if FDisconnected then
      Exit;
    try
      Params := TJSONObject.Create;
      Params.AddPair('requestId', Request.RequestId);
      ResultObj := TJSONObject.Create;
      ResultObj.AddPair('action', ElicitationActionCancel);
      Params.AddPair('result', ResultObj);
      Answer('session.ui.handlePendingElicitation', Params);
    except
      // Connection lost or RPC error: nothing more to do.
    end;
  end;
end;

procedure TCopilotSession.RunCommand(Data: TJSONObject);
var
  Context: TCommandContext;
  Command: TCommandDefinition;
  Handler: TCommandHandler;
  Failure: string;
  Params: TJSONObject;
begin
  Context := Default(TCommandContext);
  Context.SessionId := FSessionId;
  Context.Command := JsonStr(Data, 'command', '');
  Context.CommandName := JsonStr(Data, 'commandName', '');
  Context.Args := JsonStr(Data, 'args', '');
  Handler := nil;
  for Command in FCommands do
    if (Command.Name = Context.CommandName) and Assigned(Command.Handler) then
      Handler := Command.Handler;

  Failure := '';
  if not Assigned(Handler) then
    Failure := 'Unknown command: ' + Context.CommandName
  else
    try
      Handler(Context);
    except
      on E: Exception do
        Failure := ErrorText(E);
    end;
  if FDisconnected then
    Exit;

  Params := TJSONObject.Create;
  Params.AddPair('requestId', JsonStr(Data, 'requestId', ''));
  if Failure <> '' then
    Params.AddPair('error', Failure);
  try
    Answer('session.commands.handlePendingCommand', Params);
  except
    // Connection lost or RPC error: nothing more to do.
  end;
end;

procedure TCopilotSession.RunMcpAuth(Data: TJSONObject);
var
  Request: TMcpAuthRequest;
  Token: string;
  Params, ResultObj: TJSONObject;
begin
  Request := Default(TMcpAuthRequest);
  Request.SessionId := FSessionId;
  Request.ServerUrl := JsonStr(Data, 'serverUrl', '');
  Request.ServerName := JsonStr(Data, 'serverName', '');
  Request.Reason := JsonStr(Data, 'reason', '');
  Request.RequestId := JsonStr(Data, 'requestId', '');
  try
    Token := FOnMcpAuthRequest(Request);
  except
    Token := '';
  end;
  if FDisconnected then
    Exit;
  Params := TJSONObject.Create;
  Params.AddPair('requestId', Request.RequestId);
  ResultObj := TJSONObject.Create;
  if Token <> '' then
  begin
    ResultObj.AddPair('kind', 'token');
    ResultObj.AddPair('accessToken', Token);
  end
  else
    ResultObj.AddPair('kind', 'cancelled');
  Params.AddPair('result', ResultObj);
  try
    Answer('session.mcp.oauth.handlePendingRequest', Params);
  except
    // Connection lost or RPC error: nothing more to do.
  end;
end;

function TCopilotSession.HandleToolCall(const ToolName: string;
  Args: TJSONObject; const Invocation: TToolInvocation): TToolResultObject;
var
  Tool: TTool;
begin
  if FindToolHandler(ToolName, Tool) then
    Exit(Tool.Handler(Args, Invocation));
  Result := ToolFailure('Tool not found: ' + ToolName);
end;

function TCopilotSession.HandlePermission(
  const Request: TPermissionRequest): TPermissionResult;
begin
  if Assigned(FOnPermissionRequest) then
    Result := FOnPermissionRequest(Request)
  else
  begin
    Result := Default(TPermissionResult);
    Result.Decision := pdNoResult;
  end;
end;

function TCopilotSession.HandleUserInput(
  const Request: TUserInputRequest): TUserInputResponse;
begin
  if Assigned(FOnUserInputRequest) then
    Result := FOnUserInputRequest(Request)
  else
    Result := Default(TUserInputResponse);
end;

function TCopilotSession.HandleExitPlanMode(
  const Request: TExitPlanModeRequest): TExitPlanModeResult;
begin
  if Assigned(FOnExitPlanMode) then
    Result := FOnExitPlanMode(Request)
  else
  begin
    Result := Default(TExitPlanModeResult);
    Result.Approved := True;
  end;
end;

end.
