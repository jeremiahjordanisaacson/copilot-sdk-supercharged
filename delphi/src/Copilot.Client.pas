{---------------------------------------------------------------------------------------------
 Copyright (c) Microsoft Corporation. All rights reserved.
 --------------------------------------------------------------------------------------------}

unit Copilot.Client;

{ The client: spawns the Copilot CLI over stdio, performs the SDK protocol 4
  handshake and manages sessions.

  Delphi on Windows spawns the CLI with CreateProcess. Free Pascal spawns it
  with TProcess on every platform (Linux programs must use the cthreads unit
  first in their uses clause). }

{$IFDEF FPC}
  {$MODE DELPHIUNICODE}
  {$H+}
{$ENDIF}

interface

uses
{$IFDEF FPC}
  SysUtils, Classes, SyncObjs, Generics.Collections, Process,
{$ELSE}
  System.SysUtils, System.Classes, System.JSON, System.SyncObjs,
  System.Generics.Collections,
  {$IFDEF MSWINDOWS}
  Winapi.Windows,
  {$ENDIF}
{$ENDIF}
  Copilot.JsonCompat, Copilot.Types, Copilot.JsonRpc, Copilot.Session,
  Copilot.SdkProtocolVersion, Copilot.SessionParams;

type
  TConnectionState = (csDisconnected, csConnecting, csConnected, csError);

  TCopilotClient = class;

  TLifecycleEntry = record
    Id: Integer;
    Handler: TSessionLifecycleHandler;
  end;

  // Removes one lifecycle handler; owned by its client.
  TLifecycleSubscription = class
  private
    FClient: TCopilotClient;
    FId: Integer;
  public
    constructor Create(AClient: TCopilotClient; AId: Integer);
    procedure Unsubscribe;
  end;

  // Releases a GitHub token provider registration when its session detaches.
  TTokenRegistration = class
  private
    FClient: TCopilotClient;
    FRegistrationId: string;
  public
    constructor Create(AClient: TCopilotClient; const ARegistrationId: string);
    procedure Release;
  end;

  TCopilotClient = class
  private
    FOptions: TCopilotClientOptions;
    FRpc: TJsonRpcClient;
    FState: TConnectionState;
    FSessions: TDictionary<string, TCopilotSession>;
    FSessionsLock: TCriticalSection;
    FLifecycleHandlers: TList<TLifecycleEntry>;
    FLifecycleSubscriptions: TObjectList<TLifecycleSubscription>;
    FNextLifecycleId: Integer;
    FLifecycleLock: TCriticalSection;
    FTokenProviders: TDictionary<string, TGitHubTokenProvider>;
    FTokenRegistrations: TObjectList<TTokenRegistration>;
    FTokenLock: TCriticalSection;
    FLastPolicyHelperFailure: TPolicyHelperFailure;
    {$IFDEF FPC}
    FProcess: TProcess;
    FStderrDone: TEvent;
    {$ELSE}
    {$IFDEF MSWINDOWS}
    FProcessInfo: TProcessInformation;
    FChildStdinRead, FChildStdinWrite: THandle;
    FChildStdoutRead, FChildStdoutWrite: THandle;
    {$ENDIF}
    {$ENDIF}
    FStdinStream: TStream;
    FStdoutStream: TStream;
    FProcessStarted: Boolean;
    procedure SpawnProcess;
    procedure StopProcess;
    procedure ReleaseProcess;
    // Forget the process objects without freeing them (a thread still uses
    // them).
    procedure AbandonProcess;
    function ResolveCliPath: string;
    procedure RegisterRpcHandlers;
    procedure HandleSessionEvent(const Method: string; const Params: TJSONValue);
    procedure HandleSessionLifecycle(const Method: string; const Params: TJSONValue);
    function HandleUserInputRequest(const Method: string;
      const Params: TJSONValue): TJSONValue;
    function HandleExitPlanModeRequest(const Method: string;
      const Params: TJSONValue): TJSONValue;
    function HandleHooksInvoke(const Method: string;
      const Params: TJSONValue): TJSONValue;
    function HandleHostPolicyPreCheck(const Method: string;
      const Params: TJSONValue): TJSONValue;
    function HandleGitHubToken(const Method: string;
      const Params: TJSONValue): TJSONValue;
    function HandleShellAuthentication(const Method: string;
      const Params: TJSONValue): TJSONValue;
    function HandleShellAuthenticationCancel(const Method: string;
      const Params: TJSONValue): TJSONValue;
    function HandleMemoryStore(const Method: string;
      const Params: TJSONValue): TJSONValue;
    function HandleNetwork(const Method: string;
      const Params: TJSONValue): TJSONValue;
    // The registered session of ASessionId, kept alive (BeginWork) until
    // the caller calls EndWork; nil when unknown or disconnected.
    function AcquireSession(const ASessionId: string): TCopilotSession;
    // Unregister a session and free it once no handler of it runs.
    procedure RemoveSession(const ASessionId: string);
    function BuildToolsArray(const ATools: TArray<TTool>): TJSONArray;
    function BuildMcpServers(Servers: TDictionary<string, TMCPServerConfig>): TJSONObject;
    function GetCliArgs: TArray<string>;
    // SDK protocol 4 helpers
    function NegotiateProtocolVersion: Integer;
    function BuildClientInfo: TJSONObject;
    function IsEmptyMode: Boolean;
    function BuildFlatParams(const Config: TSessionConfig;
      const RegistrationId: string): TJSONObject;
    function RegisterTokenProvider(const Provider: TGitHubTokenProvider): string;
    procedure UnregisterTokenProvider(const RegistrationId: string);
    function SendSessionRequest(const Method: string; Flat: TJSONObject;
      IsResume: Boolean; const RegistrationId: string): TJSONValue;
    procedure AttachSessionCallbacks(Session: TCopilotSession;
      const Config: TSessionConfig; const RegistrationId: string);
    // Create the session object, wire its callbacks and route its events.
    function AddSession(const SessionId: string;
      const Config: TSessionConfig; const RegistrationId: string): TCopilotSession;
    // Declare the host policy pre-check of a created or resumed session.
    procedure FinishSession(Session: TCopilotSession;
      const Config: TSessionConfig; const RegistrationId: string);
    procedure RemoveLifecycleHandler(Id: Integer);
  public
    constructor Create; overload;
    constructor Create(const AOptions: TCopilotClientOptions); overload;
    destructor Destroy; override;

    // Start the client (spawn CLI process or connect to URL)
    procedure Start;

    // Stop the client and terminate the CLI process
    procedure Stop;

    // Verify connectivity and protocol version
    function Ping: TPingResponse;

    // Create a new session
    function CreateSession: TCopilotSession; overload;
    function CreateSession(const Config: TSessionConfig): TCopilotSession; overload;

    // Resume an existing session
    function ResumeSession(const Config: TResumeSessionConfig): TCopilotSession;

    // Get session metadata
    function GetSessionMetadata(const ASessionId: string): TSessionMetadata;

    // Get the foreground session id (TUI mode)
    function GetForegroundSessionId: string;

    // Set the foreground session id (TUI mode)
    procedure SetForegroundSessionId(const ASessionId: string);

    // List all sessions
    function ListSessions: TJSONArray; overload;
    function ListSessions(const Filter: TSessionListFilter): TJSONArray; overload;

    // Delete a session permanently
    procedure DeleteSession(const ASessionId: string);

    // Get the last-used session ID (may be empty)
    function GetLastSessionId: string;

    // List available models
    function ListModels: TJSONArray;

    // Get CLI status information
    function GetStatus: TJSONObject;

    // Get authentication status
    function GetAuthStatus: TJSONObject;

    // Subscribe to session lifecycle events
    function OnLifecycle(Handler: TSessionLifecycleHandler): TUnsubscribeProc;

    // Clear the runtime's cached enterprise managed settings
    // (managedSettings.clearCache).
    procedure ClearManagedSettingsCache;

    // --- MCP secret store and plugin extension approvals (v3.1.0) ---
    // Server-scoped requests that need Copilot CLI 1.0.116 or newer; older
    // CLIs answer method-not-found, raised as EJsonRpcError (Code -32601)
    // like any other RPC error.

    // Save a legacy MCP configuration credential in the runtime-owned secret
    // store (mcp.secrets.save). Value is a credential and is never logged.
    // ConfigDir = '' uses the runtime's default configuration directory.
    function McpSecretsSave(const SecretId: string; const Value: string;
      const ConfigDir: string = ''): TMcpSecretsSaveResult;

    // Delete a legacy MCP configuration credential (mcp.secrets.delete).
    procedure McpSecretsDelete(const SecretId: string;
      const ConfigDir: string = '');

    // Delete the legacy MCP credentials indexed for a server
    // (mcp.secrets.deleteServer).
    procedure McpSecretsDeleteServer(const ServerName: string;
      const ConfigDir: string = '');

    // Persist a pending plugin extension permission request as a user-scoped
    // approval, before answering that request normally
    // (permissions.extensionApprovals.grant).
    function ExtensionApprovalsGrant(const ASessionId: string;
      const RequestId: string): TPermissionsExtensionApprovalsGrantResult;

    // List the user-scoped plugin extension approvals
    // (permissions.extensionApprovals.list). ASessionId = '' lists the
    // server's configuration profile, otherwise the attached session's.
    function ExtensionApprovalsList(
      const ASessionId: string = ''): TArray<TPermissionsExtensionApproval>;

    // Revoke one user-scoped plugin extension approval
    // (permissions.extensionApprovals.revoke). Pass the approval's
    // ExtensionName and InstallationKey unchanged.
    function ExtensionApprovalsRevoke(const ExtensionName: string;
      const InstallationKey: string;
      const ASessionId: string = ''): TPermissionsExtensionApprovalsRevokeResult;

    // --- v3.2.0 (experimental runtime RPCs) ---

    // Runtime command catalog (commands.list): the runtime's built-in,
    // skill-backed and client-owned slash commands. IncludeUnavailable =
    // obTrue also lists commands that are not available now. Not the
    // session-scoped session.commands.list.
    function ListCommands: TArray<TSlashCommandInfo>; overload;
    function ListCommands(
      const Options: TCommandCatalogOptions): TArray<TSlashCommandInfo>; overload;

    // The runtime-owned instructions for an agent that consolidates a
    // session context board (contextBoard.getConsolidationPrompt).
    function GetContextBoardConsolidationPrompt: string;

    // Get connection state
    property State: TConnectionState read FState;
    property Options: TCopilotClientOptions read FOptions;
    // Policy Helper failure attached to the last failed CreateSession or
    // ResumeSession (error.data.policyHelperFailure); Present = False if none.
    property LastPolicyHelperFailure: TPolicyHelperFailure
      read FLastPolicyHelperFailure;
  end;

implementation

{$IFDEF FPC}
{$IFDEF UNIX}
uses
  BaseUnix;
{$ENDIF}
{$ENDIF}

const
  // SDK protocol 4 only (Copilot CLI 1.0.113 or newer).
  MIN_PROTOCOL_VERSION = 4;
  MAX_PROTOCOL_VERSION = 4;

{$IFDEF FPC}
type
  // Copies the CLI's stderr to ours so that pipe never fills up.
  TStderrPump = class(TThread)
  private
    FSource: TStream;
    FDone: TEvent;
  protected
    procedure Execute; override;
  public
    constructor Create(ASource: TStream; ADone: TEvent);
  end;

constructor TStderrPump.Create(ASource: TStream; ADone: TEvent);
begin
  inherited Create(True);
  FSource := ASource;
  FDone := ADone;
  FreeOnTerminate := True;
end;

procedure TStderrPump.Execute;
var
  Buffer: array[0..4095] of Byte;
  Count: Integer;
  Target: THandleStream;
begin
  Target := THandleStream.Create(StdErrorHandle);
  try
    repeat
      try
        Count := FSource.Read(Buffer, SizeOf(Buffer));
      except
        Count := 0;
      end;
      if Count > 0 then
        try
          Target.WriteBuffer(Buffer, Count);
        except
          // Our stderr may be closed; keep draining.
        end;
    until Count <= 0;
  finally
    Target.Free;
    FDone.SetEvent;
  end;
end;

// Full path of a program found on PATH (Name itself when not found).
function FindProgram(const Name: string): string;
begin
  if (Pos(PathDelim, Name) > 0) or (Pos('/', Name) > 0) then
    Exit(Name);
  Result := string(ExeSearch(RawByteString(Name), ''));
  {$IFDEF WINDOWS}
  if (Result = '') and (ExtractFileExt(Name) = '') then
    Result := string(ExeSearch(RawByteString(Name + '.exe'), ''));
  {$ENDIF}
  if Result = '' then
    Result := Name;
end;

{$IFDEF UNIX}
// A write to a pipe whose reader is gone (the CLI's stdin, or a closed
// stderr) raises SIGPIPE, whose default action ends the program without a
// trace. Ignored, the write fails with an exception the SDK handles. A
// handler the application installed is kept.
procedure IgnoreBrokenPipes;
var
  Previous, Ignore: SigActionRec;
begin
  FillChar(Previous, SizeOf(Previous), 0);
  if fpSigAction(SIGPIPE, nil, @Previous) <> 0 then
    Exit;
  // SIG_DFL is 0: any other disposition stays.
  if Assigned(Previous.sa_handler) then
    Exit;
  FillChar(Ignore, SizeOf(Ignore), 0);
  Ignore.sa_handler := SigActionHandler_t(Pointer(PtrUInt(SIG_IGN)));
  fpSigAction(SIGPIPE, @Ignore, nil);
end;
{$ENDIF}
{$ENDIF}

// Parse JSON text options (objects, arrays, literals); fall back to a string.
function JsonOrString(const Text: string): TJSONValue;
begin
  Result := JsonParse(Text);
  if not Assigned(Result) then
    Result := TJSONString.Create(Text);
end;

function StringArray(const Items: TArray<string>): TJSONArray;
var
  Item: string;
begin
  Result := TJSONArray.Create;
  for Item in Items do
    Result.Add(Item);
end;

procedure AddOptionalBool(Obj: TJSONObject; const Key: string;
  Value: TOptionalBool);
begin
  case Value of
    obFalse: Obj.AddPair(Key, TJSONBool.Create(False));
    obTrue: Obj.AddPair(Key, TJSONBool.Create(True));
  end;
end;

function HasAnyHook(const Hooks: TSessionHooks): Boolean;
begin
  Result := Assigned(Hooks.OnPreToolUse) or Assigned(Hooks.OnPostToolUse) or
    Assigned(Hooks.OnPreMcpToolCall) or Assigned(Hooks.OnUserPromptTransformed) or
    Assigned(Hooks.OnSubagentStart) or Assigned(Hooks.OnSubagentStop);
end;

function ReadSubagentInput(Input: TJSONObject): TSubagentHookInput;
begin
  Result := Default(TSubagentHookInput);
  Result.AgentName := JsonStr(Input, 'agentName', '');
  Result.AgentDisplayName := JsonStr(Input, 'agentDisplayName', '');
  Result.AgentDescription := JsonStr(Input, 'agentDescription', '');
  Result.TranscriptPath := JsonStr(Input, 'transcriptPath', '');
  Result.AgentId := JsonStr(Input, 'agentId', '');
  Result.AgentType := JsonStr(Input, 'agentType', '');
  Result.StopReason := JsonStr(Input, 'stopReason', '');
  Result.Response := JsonStr(Input, 'response', '');
end;

// Decode one PermissionsExtensionApproval object.
function ParseExtensionApproval(Obj: TJSONObject): TPermissionsExtensionApproval;
begin
  Result := Default(TPermissionsExtensionApproval);
  Result.ExtensionName := JsonStr(Obj, 'extensionName', '');
  Result.PluginName := JsonStr(Obj, 'pluginName', '');
  Result.Capabilities := JsonStrings(JsonMember(Obj, 'capabilities'));
  Result.GrantedAt := JsonStr(Obj, 'grantedAt', '');
  Result.InstallationKey := JsonStr(Obj, 'installationKey', '');
  Result.InstallationLabel := JsonStr(Obj, 'installationLabel', '');
end;

// Decode error.data.policyHelperFailure from a JSON-RPC error object.
function ParsePolicyHelperFailure(const ErrorJson: string): TPolicyHelperFailure;
var
  Parsed: TJSONValue;
  F, HelpObj: TJSONObject;
begin
  Result := Default(TPolicyHelperFailure);
  Parsed := JsonParse(ErrorJson);
  try
    F := JsonObj(JsonObj(Parsed, 'data'), 'policyHelperFailure');
    if not Assigned(F) then
      Exit;
    Result.Present := True;
    Result.Category := JsonStr(F, 'category', '');
    Result.FailureMode := JsonStr(F, 'failureMode', '');
    Result.Message := JsonStr(F, 'message', '');
    Result.PreviousPolicyRetained := JsonBool(F, 'previousPolicyRetained', False);
    Result.Reason := JsonStr(F, 'reason', '');
    Result.Severity := JsonStr(F, 'severity', '');
    Result.Authority := JsonStr(F, 'authority', '');
    Result.Code := JsonStr(F, 'code', '');
    Result.DetailsJson := JsonMemberText(F, 'details');
    Result.Diagnostic := JsonStr(F, 'diagnostic', '');
    Result.Remediation := JsonStr(F, 'remediation', '');
    HelpObj := JsonObj(F, 'helpLink');
    if Assigned(HelpObj) then
    begin
      Result.HelpLinkUrl := JsonStr(HelpObj, 'url', '');
      Result.HelpLinkLabel := JsonStr(HelpObj, 'label', '');
    end;
  finally
    Parsed.Free;
  end;
end;

{ TLifecycleSubscription }

constructor TLifecycleSubscription.Create(AClient: TCopilotClient; AId: Integer);
begin
  inherited Create;
  FClient := AClient;
  FId := AId;
end;

procedure TLifecycleSubscription.Unsubscribe;
begin
  FClient.RemoveLifecycleHandler(FId);
end;

{ TTokenRegistration }

constructor TTokenRegistration.Create(AClient: TCopilotClient;
  const ARegistrationId: string);
begin
  inherited Create;
  FClient := AClient;
  FRegistrationId := ARegistrationId;
end;

procedure TTokenRegistration.Release;
begin
  FClient.UnregisterTokenProvider(FRegistrationId);
end;

// Free a session that left the registry once its handlers returned. A
// handler still running after the wait keeps the session allocated (it is
// leaked) so that handler never touches freed memory.
procedure DisposeSession(Session: TCopilotSession);
begin
  Session.MarkDisconnected;
  if Session.WaitIdle(5000) then
    Session.Free;
end;

{ TCopilotClient }

constructor TCopilotClient.Create;
begin
  Create(Default(TCopilotClientOptions));
end;

constructor TCopilotClient.Create(const AOptions: TCopilotClientOptions);
begin
  inherited Create;
  FOptions := AOptions;
  FState := csDisconnected;
  FProcessStarted := False;
  // Sessions are freed explicitly, once no handler of theirs runs.
  FSessions := TDictionary<string, TCopilotSession>.Create;
  FSessionsLock := TCriticalSection.Create;
  FLifecycleHandlers := TList<TLifecycleEntry>.Create;
  FLifecycleSubscriptions := TObjectList<TLifecycleSubscription>.Create(True);
  FNextLifecycleId := 1;
  FLifecycleLock := TCriticalSection.Create;
  FTokenProviders := TDictionary<string, TGitHubTokenProvider>.Create;
  FTokenRegistrations := TObjectList<TTokenRegistration>.Create(True);
  FTokenLock := TCriticalSection.Create;
end;

destructor TCopilotClient.Destroy;
begin
  Stop;
  FTokenLock.Free;
  FTokenRegistrations.Free;
  FTokenProviders.Free;
  FLifecycleLock.Free;
  FLifecycleSubscriptions.Free;
  FLifecycleHandlers.Free;
  FSessionsLock.Free;
  FSessions.Free;
  inherited;
end;

function TCopilotClient.GetCliArgs: TArray<string>;
begin
  Result := nil;
  SetLength(Result, 5);
  Result[0] := '--headless';
  Result[1] := '--no-auto-update';
  Result[2] := '--log-level';
  Result[3] := 'info';
  Result[4] := '--stdio';
  if FOptions.LogLevel <> '' then
    Result[3] := FOptions.LogLevel;
end;

function TCopilotClient.ResolveCliPath: string;
begin
  Result := FOptions.CliPath;
  if Result = '' then
    Result := GetEnvironmentVariable('COPILOT_CLI_PATH');
  if Result = '' then
    Result := 'copilot';
end;

{$IFDEF FPC}
procedure TCopilotClient.SpawnProcess;
var
  CliPath, Arg: string;
begin
  CliPath := ResolveCliPath;
  FProcess := TProcess.Create(nil);
  try
    // A ".js" entry point (npm-loader.js) runs through node; any other path
    // (native binary or launcher) runs directly. The CLI inherits this
    // process's environment.
    if SameText(ExtractFileExt(CliPath), '.js') then
    begin
      FProcess.Executable := FindProgram('node');
      FProcess.Parameters.Add(CliPath);
    end
    else
      FProcess.Executable := FindProgram(CliPath);
    for Arg in GetCliArgs do
      FProcess.Parameters.Add(Arg);
    FProcess.Options := [poUsePipes, poNoConsole];
    {$IFDEF UNIX}
    IgnoreBrokenPipes;
    {$ENDIF}
    FProcess.Execute;
  except
    on E: Exception do
    begin
      FreeAndNil(FProcess);
      raise Exception.CreateFmt('Failed to start CLI process: %s (%s)',
        [CliPath, E.Message]);
    end;
  end;
  FStdinStream := FProcess.Input;
  FStdoutStream := FProcess.Output;
  FStderrDone := TEvent.Create(nil, True, False, '');
  TStderrPump.Create(FProcess.Stderr, FStderrDone).Start;
  FProcessStarted := True;
end;

procedure TCopilotClient.StopProcess;
var
  Waited: Integer;
begin
  if not FProcessStarted then
    Exit;
  // The CLI exits once its stdin closes.
  try
    FProcess.CloseInput;
  except
    // Already closed.
  end;
  Waited := 0;
  while FProcess.Running and (Waited < 3000) do
  begin
    Sleep(50);
    Inc(Waited, 50);
  end;
  if FProcess.Running then
    FProcess.Terminate(0);
end;

procedure TCopilotClient.ReleaseProcess;
begin
  FStdinStream := nil;
  FStdoutStream := nil;
  // The stderr pump reads the process's stderr stream and signals
  // FStderrDone. A child of the CLI may keep that pipe open: the pump then
  // still runs and both stay allocated.
  if Assigned(FStderrDone) and (FStderrDone.WaitFor(3000) <> wrSignaled) then
  begin
    AbandonProcess;
    Exit;
  end;
  FreeAndNil(FStderrDone);
  FreeAndNil(FProcess);
  FProcessStarted := False;
end;

procedure TCopilotClient.AbandonProcess;
begin
  FStderrDone := nil;
  FStdinStream := nil;
  FStdoutStream := nil;
  FProcess := nil;
  FProcessStarted := False;
end;
{$ELSE}
{$IFDEF MSWINDOWS}
procedure TCopilotClient.SpawnProcess;
var
  SA: TSecurityAttributes;
  SI: TStartupInfo;
  CmdLine: string;
  CliPath: string;
  Arg: string;
begin
  CliPath := ResolveCliPath;

  SA.nLength := SizeOf(TSecurityAttributes);
  SA.bInheritHandle := True;
  SA.lpSecurityDescriptor := nil;

  // Create stdin pipe
  if not CreatePipe(FChildStdinRead, FChildStdinWrite, @SA, 0) then
    raise Exception.Create('Failed to create stdin pipe');
  SetHandleInformation(FChildStdinWrite, HANDLE_FLAG_INHERIT, 0);

  // Create stdout pipe
  if not CreatePipe(FChildStdoutRead, FChildStdoutWrite, @SA, 0) then
    raise Exception.Create('Failed to create stdout pipe');
  SetHandleInformation(FChildStdoutRead, HANDLE_FLAG_INHERIT, 0);

  ZeroMemory(@SI, SizeOf(SI));
  SI.cb := SizeOf(SI);
  SI.hStdInput := FChildStdinRead;
  SI.hStdOutput := FChildStdoutWrite;
  SI.hStdError := GetStdHandle(STD_ERROR_HANDLE);
  SI.dwFlags := STARTF_USESTDHANDLES;

  // A ".js" entry point (npm-loader.js) runs through node; any other path
  // (native binary or launcher) runs directly. Quote paths with spaces.
  if SameText(ExtractFileExt(CliPath), '.js') then
    CmdLine := 'node "' + CliPath + '"'
  else
    CmdLine := '"' + CliPath + '"';
  for Arg in GetCliArgs do
    CmdLine := CmdLine + ' ' + Arg;

  ZeroMemory(@FProcessInfo, SizeOf(FProcessInfo));

  // A nil environment block: the CLI inherits this process's environment.
  if not CreateProcess(nil, PChar(CmdLine), nil, nil, True,
    CREATE_NO_WINDOW, nil, nil, SI, FProcessInfo) then
    raise Exception.CreateFmt('Failed to start CLI process: %s (error %d)',
      [CliPath, GetLastError]);

  // Close child-side handles so our streams detect EOF properly
  CloseHandle(FChildStdinRead);
  CloseHandle(FChildStdoutWrite);

  FStdinStream := THandleStream.Create(FChildStdinWrite);
  FStdoutStream := THandleStream.Create(FChildStdoutRead);
  FProcessStarted := True;
end;

procedure TCopilotClient.StopProcess;
begin
  if not FProcessStarted then
    Exit;
  // The CLI exits once its stdin closes.
  CloseHandle(FChildStdinWrite);
  FChildStdinWrite := 0;
  if WaitForSingleObject(FProcessInfo.hProcess, 3000) <> WAIT_OBJECT_0 then
    TerminateProcess(FProcessInfo.hProcess, 0);
end;

procedure TCopilotClient.ReleaseProcess;
begin
  FreeAndNil(FStdinStream);
  FreeAndNil(FStdoutStream);
  if FProcessStarted then
  begin
    CloseHandle(FProcessInfo.hProcess);
    CloseHandle(FProcessInfo.hThread);
    CloseHandle(FChildStdoutRead);
    FProcessStarted := False;
  end;
end;

procedure TCopilotClient.AbandonProcess;
begin
  FStdinStream := nil;
  FStdoutStream := nil;
  FProcessStarted := False;
end;
{$ELSE}
procedure TCopilotClient.SpawnProcess;
begin
  raise Exception.Create('Delphi builds spawn the CLI only on Windows; ' +
    'build with Free Pascal for other platforms.');
end;

procedure TCopilotClient.StopProcess;
begin
end;

procedure TCopilotClient.ReleaseProcess;
begin
end;

procedure TCopilotClient.AbandonProcess;
begin
end;
{$ENDIF}
{$ENDIF}

procedure TCopilotClient.RegisterRpcHandlers;
begin
  // Server -> Client notifications
  FRpc.OnNotification('session.event', HandleSessionEvent);
  FRpc.OnNotification('session.lifecycle', HandleSessionLifecycle);

  // Server -> Client requests (SDK protocol 4). Custom tools, permission
  // prompts, elicitations and commands arrive as session events instead.
  FRpc.OnRequest('userInput.request', HandleUserInputRequest);
  FRpc.OnRequest('exitPlanMode.request', HandleExitPlanModeRequest);
  FRpc.OnRequest('hooks.invoke', HandleHooksInvoke);
  FRpc.OnRequest('hostPolicy.preCheck', HandleHostPolicyPreCheck);
  FRpc.OnRequest('gitHubToken.getToken', HandleGitHubToken);
  FRpc.OnRequest('shellAuthentication.request', HandleShellAuthentication);
  // Prompts are answered synchronously, so there is nothing to cancel.
  FRpc.OnRequest('shellAuthentication.cancel', HandleShellAuthenticationCancel);
  FRpc.OnRequest('memoryStore.store', HandleMemoryStore);
  FRpc.OnRequest('network.resolveProxy', HandleNetwork);
  FRpc.OnRequest('network.authenticateNegotiate', HandleNetwork);
  FRpc.OnRequest('network.authenticateBasic', HandleNetwork);
end;

procedure TCopilotClient.Start;
var
  Mode: string;
  ServerVersion: Integer;
  NetParams, FsParams: TJSONObject;
begin
  if FState = csConnected then
    Exit;

  Mode := FOptions.Mode;
  if (Mode <> '') and (Mode <> ClientModeCodingAgent) and
    (Mode <> ClientModeCopilotCli) and (Mode <> ClientModeEmpty) then
    raise Exception.CreateFmt('Unknown client mode "%s"', [Mode]);

  FState := csConnecting;
  try
    if FOptions.CliUrl <> '' then
      raise Exception.Create('TCP/URL connections are not yet supported. ' +
        'Use CliPath to spawn the CLI process.')
    else
      SpawnProcess;

    FRpc := TJsonRpcClient.Create(FStdoutStream, FStdinStream);
    RegisterRpcHandlers;
    FRpc.Start;

    // SDK protocol 4 handshake: connect (with clientInfo), falling back to
    // ping for runtimes without connect. Exactly version 4 is accepted.
    ServerVersion := NegotiateProtocolVersion;
    if ServerVersion < 0 then
      raise Exception.CreateFmt(
        'SDK protocol version mismatch: SDK supports version %d, but server ' +
        'does not report a protocol version. Please update your SDK or server ' +
        'to ensure compatibility.', [MAX_PROTOCOL_VERSION]);
    if (ServerVersion < MIN_PROTOCOL_VERSION) or
      (ServerVersion > MAX_PROTOCOL_VERSION) then
      raise Exception.CreateFmt(
        'SDK protocol version mismatch: SDK supports version %d, but server ' +
        'reports version %d. Please update your SDK or server to ensure ' +
        'compatibility.', [MAX_PROTOCOL_VERSION, ServerVersion]);

    // Register network callbacks (network.setProvider).
    if Assigned(FOptions.Network.ResolveProxy) or
      Assigned(FOptions.Network.AuthenticateNegotiate) or
      Assigned(FOptions.Network.AuthenticateBasic) then
    begin
      NetParams := TJSONObject.Create;
      try
        if FOptions.Network.Scope <> '' then
          NetParams.AddPair('scope', FOptions.Network.Scope);
        if Assigned(FOptions.Network.ResolveProxy) then
          NetParams.AddPair('resolveProxy', TJSONObject.Create);
        if Assigned(FOptions.Network.AuthenticateNegotiate) then
          NetParams.AddPair('authenticateNegotiate', TJSONObject.Create);
        if Assigned(FOptions.Network.AuthenticateBasic) then
          NetParams.AddPair('authenticateBasic', TJSONObject.Create);
        FRpc.SendRequest('network.setProvider', NetParams).Free;
      finally
        NetParams.Free;
      end;
    end;

    // Set up session filesystem provider if configured
    if FOptions.SessionFs.InitialCwd <> '' then
    begin
      FsParams := TJSONObject.Create;
      try
        FsParams.AddPair('initialCwd', FOptions.SessionFs.InitialCwd);
        FsParams.AddPair('sessionStatePath', FOptions.SessionFs.SessionStatePath);
        FsParams.AddPair('conventions', FOptions.SessionFs.Conventions);
        FRpc.SendRequest('sessionFs.setProvider', FsParams).Free;
      finally
        FsParams.Free;
      end;
    end;

    FState := csConnected;
  except
    on E: Exception do
    begin
      FState := csError;
      raise;
    end;
  end;
end;

procedure TCopilotClient.Stop;
var
  Pair: TPair<string, TCopilotSession>;
  Sessions: TArray<TCopilotSession>;
  Session: TCopilotSession;
  Finished: Boolean;
begin
  if FState = csDisconnected then
    Exit;

  // Sessions stop answering broadcast requests and dispatching events.
  Sessions := nil;
  FSessionsLock.Enter;
  try
    for Pair in FSessions do
    begin
      Pair.Value.MarkDisconnected;
      SetLength(Sessions, Length(Sessions) + 1);
      Sessions[High(Sessions)] := Pair.Value;
    end;
    FSessions.Clear;
  finally
    FSessionsLock.Leave;
  end;

  // Nothing writes to the CLI's stdin once it closes. Closing it ends the
  // CLI, which ends the reader; pending requests then fail fast and the
  // worker threads finish.
  Finished := True;
  if Assigned(FRpc) then
    FRpc.CloseOutput;
  StopProcess;
  if Assigned(FRpc) then
  begin
    FRpc.Stop;
    Finished := FRpc.Finished;
  end;

  if Finished then
  begin
    for Session in Sessions do
      DisposeSession(Session);
    FreeAndNil(FRpc);
    ReleaseProcess;
  end
  else
  begin
    // A handler (or the reader) still runs after the bounded waits: the
    // connection, its streams and the sessions stay allocated (leaked)
    // rather than freeing memory that thread still uses.
    FRpc := nil;
    AbandonProcess;
  end;

  FState := csDisconnected;
end;

function TCopilotClient.Ping: TPingResponse;
var
  Params: TJSONObject;
  ResultVal: TJSONValue;
begin
  Result := Default(TPingResponse);
  Params := TJSONObject.Create;
  try
    Params.AddPair('sdkProtocolVersion', SDK_PROTOCOL_VERSION);
    ResultVal := FRpc.SendRequest('ping', Params);
  finally
    Params.Free;
  end;
  try
    Result.ProtocolVersion := JsonStr(ResultVal, 'protocolVersion', '');
    Result.ServerVersion := JsonStr(ResultVal, 'serverVersion', '');
    Result.Status := JsonStr(ResultVal, 'status', 'ok');
  finally
    ResultVal.Free;
  end;
end;

function TCopilotClient.BuildToolsArray(const ATools: TArray<TTool>): TJSONArray;
var
  Tool: TTool;
  ToolObj: TJSONObject;
begin
  Result := TJSONArray.Create;
  for Tool in ATools do
  begin
    ToolObj := TJSONObject.Create;
    ToolObj.AddPair('name', Tool.Name);
    ToolObj.AddPair('description', Tool.Description);
    if Assigned(Tool.Parameters) then
      ToolObj.AddPair('parameters', Tool.Parameters.Clone as TJSONValue);
    // Tools with a handler are answered from external_tool.requested.
    ToolObj.AddPair('hasHandler', TJSONBool.Create(Assigned(Tool.Handler)));
    if Tool.Defer <> '' then
      ToolObj.AddPair('defer', Tool.Defer);
    if Tool.Idempotent then
      ToolObj.AddPair('idempotent', TJSONBool.Create(True));
    Result.AddElement(ToolObj);
  end;
end;

function TCopilotClient.BuildMcpServers(
  Servers: TDictionary<string, TMCPServerConfig>): TJSONObject;
var
  Pair: TPair<string, TMCPServerConfig>;
  Server: TMCPServerConfig;
  ServerObj: TJSONObject;
begin
  Result := TJSONObject.Create;
  for Pair in Servers do
  begin
    Server := Pair.Value;
    ServerObj := TJSONObject.Create;
    if Server.ServerType <> '' then
      ServerObj.AddPair('type', Server.ServerType);
    if Server.Command <> '' then
      ServerObj.AddPair('command', Server.Command);
    if Length(Server.Args) > 0 then
      ServerObj.AddPair('args', StringArray(Server.Args));
    if Server.EnvJson <> '' then
      ServerObj.AddPair('env', JsonOrString(Server.EnvJson));
    if Server.WorkingDirectory <> '' then
      ServerObj.AddPair('cwd', Server.WorkingDirectory);
    if Server.Url <> '' then
      ServerObj.AddPair('url', Server.Url);
    if Server.HeadersJson <> '' then
      ServerObj.AddPair('headers', JsonOrString(Server.HeadersJson));
    if Length(Server.Tools) > 0 then
      ServerObj.AddPair('tools', StringArray(Server.Tools));
    if Server.Timeout > 0 then
      ServerObj.AddPair('timeout', TJSONNumber.Create(Server.Timeout));
    if Server.DeferTools <> '' then
      ServerObj.AddPair('deferTools', Server.DeferTools);
    Result.AddPair(Pair.Key, ServerObj);
  end;
end;

function TCopilotClient.IsEmptyMode: Boolean;
begin
  Result := FOptions.Mode = ClientModeEmpty;
end;

function TCopilotClient.BuildClientInfo: TJSONObject;
begin
  Result := TJSONObject.Create;
  if FOptions.ClientInfo.EditorName <> '' then
    Result.AddPair('editorName', FOptions.ClientInfo.EditorName);
  if FOptions.ClientInfo.EditorVersion <> '' then
    Result.AddPair('editorVersion', FOptions.ClientInfo.EditorVersion);
  if FOptions.ClientInfo.ExtensionName <> '' then
    Result.AddPair('extensionName', FOptions.ClientInfo.ExtensionName);
  if FOptions.ClientInfo.ExtensionVersion <> '' then
    Result.AddPair('extensionVersion', FOptions.ClientInfo.ExtensionVersion);
  if Result.Count = 0 then
    FreeAndNil(Result);
end;

function TCopilotClient.NegotiateProtocolVersion: Integer;
var
  Params, PingParams, Info: TJSONObject;
  ResultVal: TJSONValue;
begin
  ResultVal := nil;
  Params := TJSONObject.Create;
  try
    Info := BuildClientInfo;
    if Assigned(Info) then
      Params.AddPair('clientInfo', Info);
    try
      // A cold CLI start (first run, empty package cache) can take more than
      // the default 30 seconds; a CLI that exits fails the request at once.
      ResultVal := FRpc.SendRequest('connect', Params, 120000);
    except
      on E: EJsonRpcError do
      begin
        // Runtime without connect: fall back to ping.
        if (E.Code <> JSONRPC_METHOD_NOT_FOUND) and
          (Pos('Unhandled method connect', E.ErrorJson) = 0) then
          raise;
        PingParams := TJSONObject.Create;
        try
          PingParams.AddPair('message', 'ping');
          ResultVal := FRpc.SendRequest('ping', PingParams);
        finally
          PingParams.Free;
        end;
      end;
    end;
  finally
    Params.Free;
  end;

  try
    Result := JsonInt(ResultVal, 'protocolVersion', -1);
  finally
    ResultVal.Free;
  end;
end;

function TCopilotClient.RegisterTokenProvider(
  const Provider: TGitHubTokenProvider): string;
var
  Guid: TGUID;
begin
  Result := '';
  if not Assigned(Provider) then
    Exit;
  CreateGUID(Guid);
  // RFC 4122 form without braces.
  Result := LowerCase(Copy(GUIDToString(Guid), 2, 36));
  FTokenLock.Enter;
  try
    FTokenProviders.AddOrSetValue(Result, Provider);
  finally
    FTokenLock.Leave;
  end;
end;

procedure TCopilotClient.UnregisterTokenProvider(const RegistrationId: string);
begin
  if RegistrationId = '' then
    Exit;
  FTokenLock.Enter;
  try
    FTokenProviders.Remove(RegistrationId);
  finally
    FTokenLock.Leave;
  end;
end;

// Build the flat (v1-style) session payload. SendSessionRequest converts it
// to the SDK protocol 4 grouped payload (GroupSessionParams) before sending.
function TCopilotClient.BuildFlatParams(const Config: TSessionConfig;
  const RegistrationId: string): TJSONObject;
var
  Params, LimitsObj, MemObj, ExpObj, SandboxObj, FlagsObj, LimitsCaps,
    CapsObj, ImageObj, AutopilotObj, ProviderObj, PObj, MObj, CapiObj,
    CommandObj, SourcesObj: TJSONObject;
  ProvidersArr, ModelsArr, CommandsArr: TJSONArray;
  ExpPair: TPair<string, string>;
  Flag: TPair<string, Boolean>;
  P: TNamedProviderConfig;
  M: TProviderModelConfig;
  Command: TCommandDefinition;
begin
  Params := TJSONObject.Create;
  try
    if Config.Model <> '' then
      Params.AddPair('model', Config.Model);
    Params.AddPair('streaming', TJSONBool.Create(Config.Streaming));

    if Length(Config.Tools) > 0 then
      Params.AddPair('tools', BuildToolsArray(Config.Tools));

    if Length(Config.SkillDirectories) > 0 then
      Params.AddPair('skillDirectories', StringArray(Config.SkillDirectories));

    if Length(Config.DisabledSkills) > 0 then
      Params.AddPair('disabledSkills', StringArray(Config.DisabledSkills));

    if Length(Config.ExcludedTools) > 0 then
      Params.AddPair('excludedTools', StringArray(Config.ExcludedTools));

    if Config.IncludeSubAgentStreamingEvents then
      Params.AddPair('includeSubAgentStreamingEvents', TJSONBool.Create(True));

    // Free-form "instructions" has no protocol 4 equivalent; the translator
    // drops it. Use InstructionDirectories instead.
    if Length(Config.Instructions) > 0 then
      Params.AddPair('instructions', StringArray(Config.Instructions));

    if Length(Config.InstructionDirectories) > 0 then
      Params.AddPair('instructionDirectories',
        StringArray(Config.InstructionDirectories));

    if Config.EnableConfigDiscovery then
      Params.AddPair('enableConfigDiscovery', TJSONBool.Create(True));

    if Config.GithubToken <> '' then
      Params.AddPair('gitHubToken', Config.GithubToken);

    if FOptions.SessionIdleTimeoutSeconds > 0 then
      Params.AddPair('sessionIdleTimeoutSeconds',
        TJSONNumber.Create(FOptions.SessionIdleTimeoutSeconds));

    if Assigned(Config.MCPServers) and (Config.MCPServers.Count > 0) then
      Params.AddPair('mcpServers', BuildMcpServers(Config.MCPServers));

    // Slash commands (interaction.commands); handlers answer command.execute.
    if Length(Config.Commands) > 0 then
    begin
      CommandsArr := TJSONArray.Create;
      for Command in Config.Commands do
      begin
        CommandObj := TJSONObject.Create;
        CommandObj.AddPair('name', Command.Name);
        CommandObj.AddPair('description', Command.Description);
        CommandsArr.AddElement(CommandObj);
      end;
      Params.AddPair('commands', CommandsArr);
    end;

    // permissions.request: the runtime sends permission requests (and allows
    // custom tools) only when a handler answers them.
    if Assigned(Config.OnPermissionRequest) then
      Params.AddPair('requestPermission', TJSONBool.Create(True));

    if Assigned(Config.OnElicitationRequest) then
      Params.AddPair('requestElicitation', TJSONBool.Create(True));

    if Assigned(Config.OnExitPlanModeRequest) then
      Params.AddPair('requestExitPlanMode', TJSONBool.Create(True));

    // --- Upstream-sync session config passthroughs (camelCase wire keys) ---
    if Config.EnableCitations then
      Params.AddPair('enableCitations', TJSONBool.Create(True));

    if Length(Config.ExcludedBuiltinAgents) > 0 then
      Params.AddPair('excludedBuiltinAgents',
        StringArray(Config.ExcludedBuiltinAgents));

    if Config.SessionLimits.MaxAiCredits > 0 then
    begin
      LimitsObj := TJSONObject.Create;
      LimitsObj.AddPair('maxAiCredits',
        TJSONNumber.Create(Config.SessionLimits.MaxAiCredits));
      Params.AddPair('sessionLimits', LimitsObj);
    end;

    if Config.Memory.Enabled then
    begin
      MemObj := TJSONObject.Create;
      MemObj.AddPair('enabled', TJSONBool.Create(True));
      Params.AddPair('memory', MemObj);
    end;

    if Config.OtlpProtocol <> '' then
      Params.AddPair('otlpProtocol', Config.OtlpProtocol);

    if Config.EnableWebSocketResponses then
      Params.AddPair('enableWebSocketResponses', TJSONBool.Create(True));

    if Assigned(Config.ExpAssignments) and (Config.ExpAssignments.Count > 0) then
    begin
      ExpObj := TJSONObject.Create;
      for ExpPair in Config.ExpAssignments do
        ExpObj.AddPair(ExpPair.Key, ExpPair.Value);
      Params.AddPair('expAssignments', ExpObj);
    end;

    // --- Newly-synced session config passthroughs (camelCase wire keys) ---
    if Config.RewindEnabled then
      Params.AddPair('rewindEnabled', TJSONBool.Create(True));

    if Length(Config.AdditionalDirectories) > 0 then
      Params.AddPair('additionalDirectories',
        StringArray(Config.AdditionalDirectories));

    if Length(Config.DisabledMcpServers) > 0 then
      Params.AddPair('disabledMcpServers', StringArray(Config.DisabledMcpServers));

    // JSON text options are sent as JSON values (objects stay objects).
    if Config.GithubMcpToolConfig <> '' then
      Params.AddPair('githubMcpToolConfig', JsonOrString(Config.GithubMcpToolConfig));

    if Config.CanvasProvider <> '' then
      Params.AddPair('canvasProvider', JsonOrString(Config.CanvasProvider));

    if Config.CustomAgentsLocalOnly then
      Params.AddPair('customAgentsLocalOnly', TJSONBool.Create(True));

    if Config.DecisionContext <> '' then
      Params.AddPair('decisionContext', JsonOrString(Config.DecisionContext));

    // User-prompt-transformed hook: signal the runtime that a handler is registered.
    if Assigned(Config.Hooks.OnUserPromptTransformed) then
      Params.AddPair('userPromptTransformed', TJSONBool.Create(True));

    if Length(Config.BuiltinPluginDirectories) > 0 then
      Params.AddPair('builtinPluginDirectories',
        StringArray(Config.BuiltinPluginDirectories));

    if Config.ArgsSchema <> '' then
      Params.AddPair('argsSchema', JsonOrString(Config.ArgsSchema));

    if Config.ReasoningEffort <> '' then
      Params.AddPair('reasoningEffort', Config.ReasoningEffort);

    if Config.ToolSearch <> '' then
      Params.AddPair('toolSearch', JsonOrString(Config.ToolSearch));

    if Config.InProcess then
      Params.AddPair('inProcess', TJSONBool.Create(True));

    if Config.ExperimentalMode then
      Params.AddPair('experimentalMode', TJSONBool.Create(True));

    if Config.ContentExclusion then
      Params.AddPair('contentExclusion', TJSONBool.Create(True));

    // --- SDK protocol 4 / v3.0.0 options ---
    if Config.WorkingDirectory <> '' then
      Params.AddPair('workingDirectory', Config.WorkingDirectory);

    if Length(Config.AvailableTools) > 0 then
      Params.AddPair('availableTools', StringArray(Config.AvailableTools));

    if Config.AskUserVariant <> '' then
      Params.AddPair('askUserVariant', Config.AskUserVariant);

    if RegistrationId <> '' then
      Params.AddPair('gitHubTokenProviderRegistrationId', RegistrationId);

    if Config.Sandbox.Enabled then
    begin
      SandboxObj := TJSONObject.Create;
      SandboxObj.AddPair('enabled', TJSONBool.Create(True));
      if Config.Sandbox.AllowBypass then
        SandboxObj.AddPair('allowBypass', TJSONBool.Create(True));
      AddOptionalBool(SandboxObj, 'addCurrentWorkingDirectory',
        Config.Sandbox.AddCurrentWorkingDirectory);
      if Config.Sandbox.UserPolicyJson <> '' then
        SandboxObj.AddPair('userPolicy', JsonOrString(Config.Sandbox.UserPolicyJson));
      Params.AddPair('sandbox', SandboxObj);
    end;

    if Assigned(Config.FeatureFlags) and (Config.FeatureFlags.Count > 0) then
    begin
      FlagsObj := TJSONObject.Create;
      for Flag in Config.FeatureFlags do
        FlagsObj.AddPair(Flag.Key, TJSONBool.Create(Flag.Value));
      Params.AddPair('featureFlags', FlagsObj);
    end;

    if Length(Config.AllowedModels) > 0 then
      Params.AddPair('allowedModels', StringArray(Config.AllowedModels));

    if Config.AuthClientIdMetadataUrl <> '' then
      Params.AddPair('authClientIdMetadataUrl', Config.AuthClientIdMetadataUrl);

    if Config.MaxOutputTokens > 0 then
    begin
      // The capabilities limits object uses snake_case wire keys.
      LimitsCaps := TJSONObject.Create;
      LimitsCaps.AddPair('max_output_tokens',
        TJSONNumber.Create(Config.MaxOutputTokens));
      CapsObj := TJSONObject.Create;
      CapsObj.AddPair('limits', LimitsCaps);
      Params.AddPair('modelCapabilities', CapsObj);
    end;

    if Length(Config.AgentDirectories) > 0 then
      Params.AddPair('agentDirectories', StringArray(Config.AgentDirectories));

    if Length(Config.HookDirectories) > 0 then
      Params.AddPair('hookDirectories', StringArray(Config.HookDirectories));

    if Config.TrustWorkingDirectory <> '' then
      Params.AddPair('trustWorkingDirectory', Config.TrustWorkingDirectory);

    ImageObj := TJSONObject.Create;
    AddOptionalBool(ImageObj, 'enabled', Config.ImageGeneration.Enabled);
    AddOptionalBool(ImageObj, 'watermark', Config.ImageGeneration.Watermark);
    AddOptionalBool(ImageObj, 'saveToDisk', Config.ImageGeneration.SaveToDisk);
    if ImageObj.Count > 0 then
      Params.AddPair('imageGeneration', ImageObj)
    else
      ImageObj.Free;

    AutopilotObj := TJSONObject.Create;
    AddOptionalBool(AutopilotObj, 'continuationEnabled',
      Config.Autopilot.ContinuationEnabled);
    if Config.Autopilot.MaxContinues > 0 then
      AutopilotObj.AddPair('maxContinues',
        TJSONNumber.Create(Config.Autopilot.MaxContinues));
    if AutopilotObj.Count > 0 then
      Params.AddPair('autopilot', AutopilotObj)
    else
      AutopilotObj.Free;

    // Hook handlers run through hooks.invoke (hooks.hasHandlers).
    if HasAnyHook(Config.Hooks) then
      Params.AddPair('hooks', TJSONBool.Create(True));

    // Legacy single BYOK provider, sent as the named provider "default".
    if Config.Provider.BaseUrl <> '' then
    begin
      ProviderObj := TJSONObject.Create;
      if Config.Provider.ProviderType <> '' then
        ProviderObj.AddPair('type', Config.Provider.ProviderType);
      ProviderObj.AddPair('baseUrl', Config.Provider.BaseUrl);
      if Config.Provider.ApiKey <> '' then
        ProviderObj.AddPair('apiKey', Config.Provider.ApiKey);
      if Config.Provider.ApiKeyCommand <> '' then
        ProviderObj.AddPair('apiKeyCommand', Config.Provider.ApiKeyCommand);
      if Config.Provider.BearerToken <> '' then
        ProviderObj.AddPair('bearerToken', Config.Provider.BearerToken);
      if Config.Provider.WireApi <> '' then
        ProviderObj.AddPair('wireApi', Config.Provider.WireApi);
      if Config.Provider.MaxOutputTokens > 0 then
        ProviderObj.AddPair('maxOutputTokens',
          TJSONNumber.Create(Config.Provider.MaxOutputTokens));
      Params.AddPair('provider', ProviderObj);
    end;

    if Length(Config.Providers) > 0 then
    begin
      ProvidersArr := TJSONArray.Create;
      for P in Config.Providers do
      begin
        PObj := TJSONObject.Create;
        PObj.AddPair('name', P.Name);
        if P.ProviderType <> '' then
          PObj.AddPair('type', P.ProviderType);
        PObj.AddPair('baseUrl', P.BaseUrl);
        if P.ApiKey <> '' then
          PObj.AddPair('apiKey', P.ApiKey);
        if P.ApiKeyCommand <> '' then
          PObj.AddPair('apiKeyCommand', P.ApiKeyCommand);
        if P.BearerToken <> '' then
          PObj.AddPair('bearerToken', P.BearerToken);
        if P.WireApi <> '' then
          PObj.AddPair('wireApi', P.WireApi);
        if P.Transport <> '' then
          PObj.AddPair('transport', P.Transport);
        if P.AzureJson <> '' then
          PObj.AddPair('azure', JsonOrString(P.AzureJson));
        if P.HeadersJson <> '' then
          PObj.AddPair('headers', JsonOrString(P.HeadersJson));
        if P.ModelProvider <> '' then
          PObj.AddPair('modelProvider', P.ModelProvider);
        ProvidersArr.AddElement(PObj);
      end;
      Params.AddPair('providers', ProvidersArr);
    end;

    if Length(Config.Models) > 0 then
    begin
      ModelsArr := TJSONArray.Create;
      for M in Config.Models do
      begin
        MObj := TJSONObject.Create;
        MObj.AddPair('provider', M.Provider);
        MObj.AddPair('id', M.Id);
        if M.ModelId <> '' then
          MObj.AddPair('modelId', M.ModelId);
        if M.WireModel <> '' then
          MObj.AddPair('wireModel', M.WireModel);
        if M.Name <> '' then
          MObj.AddPair('name', M.Name);
        if M.MaxPromptTokens > 0 then
          MObj.AddPair('maxPromptTokens', TJSONNumber.Create(M.MaxPromptTokens));
        if M.MaxContextWindowTokens > 0 then
          MObj.AddPair('maxContextWindowTokens',
            TJSONNumber.Create(M.MaxContextWindowTokens));
        if M.MaxOutputTokens > 0 then
          MObj.AddPair('maxOutputTokens', TJSONNumber.Create(M.MaxOutputTokens));
        if M.CapabilitiesJson <> '' then
          MObj.AddPair('capabilities', JsonOrString(M.CapabilitiesJson));
        ModelsArr.AddElement(MObj);
      end;
      Params.AddPair('models', ModelsArr);
    end;

    if Config.DefaultProvider <> '' then
      Params.AddPair('defaultProvider', Config.DefaultProvider);

    if Config.CapiEnabled <> obUnset then
    begin
      CapiObj := TJSONObject.Create;
      CapiObj.AddPair('enabled', TJSONBool.Create(Config.CapiEnabled = obTrue));
      Params.AddPair('capi', CapiObj);
    end;

    if Assigned(Config.OnShellAuthenticationRequest) then
      Params.AddPair('requestShellAuthentication', TJSONBool.Create(True));

    if Assigned(Config.StoreMemory) then
      Params.AddPair('hasMemoryStore', TJSONBool.Create(True));

    // The ask_user tool is answered through userInput.request.
    if Assigned(Config.OnUserInputRequest) then
      Params.AddPair('requestUserInput', TJSONBool.Create(True));

    // --- v3.2.0: root-level extension discovery options ---
    SourcesObj := TJSONObject.Create;
    AddOptionalBool(SourcesObj, 'user', Config.ExtensionSources.User);
    AddOptionalBool(SourcesObj, 'project', Config.ExtensionSources.Project);
    AddOptionalBool(SourcesObj, 'plugins', Config.ExtensionSources.Plugins);
    if SourcesObj.Count > 0 then
      Params.AddPair('extensionSources', SourcesObj)
    else
      SourcesObj.Free;

    // Sent whenever supplied, including an explicitly empty list.
    if Config.ExtensionPathsSet or (Length(Config.ExtensionPaths) > 0) then
      Params.AddPair('extensionPaths', StringArray(Config.ExtensionPaths));
  except
    Params.Free;
    raise;
  end;
  Result := Params;
end;

function TCopilotClient.SendSessionRequest(const Method: string;
  Flat: TJSONObject; IsResume: Boolean; const RegistrationId: string): TJSONValue;
var
  Wire: TJSONObject;
begin
  FLastPolicyHelperFailure := Default(TPolicyHelperFailure);
  // Translate the flat payload to the SDK protocol 4 grouped shape.
  Wire := GroupSessionParams(Flat, IsResume, IsEmptyMode);
  try
    try
      Result := FRpc.SendRequest(Method, Wire);
    except
      on E: Exception do
      begin
        if E is EJsonRpcError then
          FLastPolicyHelperFailure :=
            ParsePolicyHelperFailure(EJsonRpcError(E).ErrorJson);
        UnregisterTokenProvider(RegistrationId);
        raise;
      end;
    end;
  finally
    Wire.Free;
  end;
end;

procedure TCopilotClient.AttachSessionCallbacks(Session: TCopilotSession;
  const Config: TSessionConfig; const RegistrationId: string);
var
  Registration: TTokenRegistration;
begin
  Session.Tools := Config.Tools;
  Session.Commands := Config.Commands;
  Session.OnPermissionRequest := Config.OnPermissionRequest;
  Session.OnUserInputRequest := Config.OnUserInputRequest;
  Session.OnElicitationRequest := Config.OnElicitationRequest;
  Session.OnExitPlanMode := Config.OnExitPlanModeRequest;
  Session.OnMcpAuthRequest := Config.OnMcpAuthRequest;
  Session.Hooks := Config.Hooks;
  Session.OnShellAuthenticationRequest := Config.OnShellAuthenticationRequest;
  Session.StoreMemory := Config.StoreMemory;
  Session.OnHostPolicyPreCheck := Config.HostPolicyPreCheck.OnRequest;
  if RegistrationId <> '' then
  begin
    Registration := TTokenRegistration.Create(Self, RegistrationId);
    FTokenLock.Enter;
    try
      FTokenRegistrations.Add(Registration);
    finally
      FTokenLock.Leave;
    end;
    Session.OnDetach := Registration.Release;
  end;
end;

// Create the session object, wire its callbacks and route its events. A
// session object this client already holds for the id is replaced.
function TCopilotClient.AddSession(const SessionId: string;
  const Config: TSessionConfig; const RegistrationId: string): TCopilotSession;
var
  Previous: TCopilotSession;
begin
  Result := TCopilotSession.Create(SessionId, FRpc, Config.Streaming);
  Result.Model := Config.Model;
  AttachSessionCallbacks(Result, Config, RegistrationId);

  FSessionsLock.Enter;
  try
    if not FSessions.TryGetValue(SessionId, Previous) then
      Previous := nil;
    FSessions.AddOrSetValue(SessionId, Result);
  finally
    FSessionsLock.Leave;
  end;
  if Assigned(Previous) then
    DisposeSession(Previous);
end;

// Declare the host policy pre-check when it was supplied, then register
// interest in mcp.oauth_required when an MCP auth handler is set (the
// runtime delegates MCP OAuth only to a registered consumer). Errors
// propagate like any session-creation error and release the session.
procedure TCopilotClient.FinishSession(Session: TCopilotSession;
  const Config: TSessionConfig; const RegistrationId: string);
begin
  try
    if Assigned(Config.HostPolicyPreCheck.OnRequest) then
      Session.ConfigureHostPolicyPreCheck(Config.HostPolicyPreCheck);
    if Assigned(Config.OnMcpAuthRequest) then
      Session.RegisterEventInterest('mcp.oauth_required');
  except
    UnregisterTokenProvider(RegistrationId);
    RemoveSession(Session.SessionId);
    raise;
  end;
end;

function TCopilotClient.CreateSession: TCopilotSession;
begin
  Result := CreateSession(Default(TSessionConfig));
end;

function TCopilotClient.CreateSession(const Config: TSessionConfig): TCopilotSession;
var
  Flat: TJSONObject;
  ResultVal: TJSONValue;
  SessionId, RegistrationId: string;
begin
  if IsEmptyMode and (Length(Config.AvailableTools) = 0) then
    raise Exception.Create('Client mode "empty" requires AvailableTools on ' +
      'every session create and resume');
  if Assigned(Config.GitHubTokenProvider) and (Config.GithubToken <> '') then
    raise Exception.Create('GithubToken and GitHubTokenProvider are mutually exclusive');

  RegistrationId := RegisterTokenProvider(Config.GitHubTokenProvider);
  Flat := BuildFlatParams(Config, RegistrationId);
  try
    ResultVal := SendSessionRequest('session.create', Flat, False, RegistrationId);
  finally
    Flat.Free;
  end;

  try
    SessionId := JsonStr(ResultVal, 'sessionId', '');
    if SessionId = '' then
    begin
      UnregisterTokenProvider(RegistrationId);
      raise Exception.Create('No sessionId in session.create response');
    end;
  finally
    ResultVal.Free;
  end;

  Result := AddSession(SessionId, Config, RegistrationId);
  FinishSession(Result, Config, RegistrationId);
end;

function TCopilotClient.ResumeSession(
  const Config: TResumeSessionConfig): TCopilotSession;
var
  Shared: TSessionConfig;
  Flat: TJSONObject;
  RegistrationId: string;
begin
  // Resume fields take precedence over the shared create options.
  Shared := Config.Options;
  if Config.Model <> '' then
    Shared.Model := Config.Model;
  Shared.Streaming := Config.Streaming;
  if Length(Config.Tools) > 0 then
    Shared.Tools := Config.Tools;
  if Length(Config.Commands) > 0 then
    Shared.Commands := Config.Commands;
  if Length(Config.ExcludedTools) > 0 then
    Shared.ExcludedTools := Config.ExcludedTools;
  if Config.IncludeSubAgentStreamingEvents then
    Shared.IncludeSubAgentStreamingEvents := True;
  if Length(Config.InstructionDirectories) > 0 then
    Shared.InstructionDirectories := Config.InstructionDirectories;
  if Assigned(Config.OnPermissionRequest) then
    Shared.OnPermissionRequest := Config.OnPermissionRequest;
  if Assigned(Config.OnUserInputRequest) then
    Shared.OnUserInputRequest := Config.OnUserInputRequest;
  if Assigned(Config.OnElicitationRequest) then
    Shared.OnElicitationRequest := Config.OnElicitationRequest;
  if HasAnyHook(Config.Hooks) then
    Shared.Hooks := Config.Hooks;

  if IsEmptyMode and (Length(Shared.AvailableTools) = 0) then
    raise Exception.Create('Client mode "empty" requires AvailableTools on ' +
      'every session create and resume');
  if Assigned(Shared.GitHubTokenProvider) and (Shared.GithubToken <> '') then
    raise Exception.Create('GithubToken and GitHubTokenProvider are mutually exclusive');

  RegistrationId := RegisterTokenProvider(Shared.GitHubTokenProvider);
  // Route the session's events before resuming: the runtime may send
  // requests for pending work as soon as the session is resumed.
  Result := AddSession(Config.SessionId, Shared, RegistrationId);
  try
    Flat := BuildFlatParams(Shared, RegistrationId);
    try
      Flat.AddPair('sessionId', Config.SessionId);
      if Config.DisableResume then
        Flat.AddPair('disableResume', TJSONBool.Create(True));
      if Config.ContinuePendingWork then
        Flat.AddPair('continuePendingWork', TJSONBool.Create(True));
      if Config.AllowTranscriptRecovery then
        Flat.AddPair('allowTranscriptRecovery', TJSONBool.Create(True));
      // Explicit null clears the default provider on resume.
      if Config.ClearDefaultProvider and (Shared.DefaultProvider = '') then
        Flat.AddPair('defaultProvider', TJSONNull.Create);
      SendSessionRequest('session.resume', Flat, True, RegistrationId).Free;
    finally
      Flat.Free;
    end;
  except
    RemoveSession(Config.SessionId);
    raise;
  end;

  FinishSession(Result, Shared, RegistrationId);
end;

procedure TCopilotClient.ClearManagedSettingsCache;
var
  Params: TJSONObject;
begin
  Params := TJSONObject.Create;
  try
    FRpc.SendRequest('managedSettings.clearCache', Params).Free;
  finally
    Params.Free;
  end;
end;

function TCopilotClient.McpSecretsSave(const SecretId: string;
  const Value: string; const ConfigDir: string): TMcpSecretsSaveResult;
var
  Params: TJSONObject;
  ResultVal: TJSONValue;
begin
  Result := Default(TMcpSecretsSaveResult);
  Params := TJSONObject.Create;
  try
    Params.AddPair('secretId', SecretId);
    Params.AddPair('value', Value);
    if ConfigDir <> '' then
      Params.AddPair('configDir', ConfigDir);
    ResultVal := FRpc.SendRequest('mcp.secrets.save', Params);
  finally
    Params.Free;
  end;
  try
    Result.UsedKeychain := JsonBool(ResultVal, 'usedKeychain', False);
  finally
    ResultVal.Free;
  end;
end;

procedure TCopilotClient.McpSecretsDelete(const SecretId: string;
  const ConfigDir: string);
var
  Params: TJSONObject;
begin
  Params := TJSONObject.Create;
  try
    Params.AddPair('secretId', SecretId);
    if ConfigDir <> '' then
      Params.AddPair('configDir', ConfigDir);
    FRpc.SendRequest('mcp.secrets.delete', Params).Free;
  finally
    Params.Free;
  end;
end;

procedure TCopilotClient.McpSecretsDeleteServer(const ServerName: string;
  const ConfigDir: string);
var
  Params: TJSONObject;
begin
  Params := TJSONObject.Create;
  try
    Params.AddPair('serverName', ServerName);
    if ConfigDir <> '' then
      Params.AddPair('configDir', ConfigDir);
    FRpc.SendRequest('mcp.secrets.deleteServer', Params).Free;
  finally
    Params.Free;
  end;
end;

function TCopilotClient.ExtensionApprovalsGrant(const ASessionId: string;
  const RequestId: string): TPermissionsExtensionApprovalsGrantResult;
var
  Params, ApprovalObj: TJSONObject;
  ResultVal: TJSONValue;
begin
  Result := Default(TPermissionsExtensionApprovalsGrantResult);
  Params := TJSONObject.Create;
  try
    Params.AddPair('sessionId', ASessionId);
    Params.AddPair('requestId', RequestId);
    ResultVal := FRpc.SendRequest('permissions.extensionApprovals.grant', Params);
  finally
    Params.Free;
  end;
  try
    Result.Granted := JsonBool(ResultVal, 'granted', False);
    ApprovalObj := JsonObj(ResultVal, 'approval');
    if Assigned(ApprovalObj) then
    begin
      Result.HasApproval := True;
      Result.Approval := ParseExtensionApproval(ApprovalObj);
    end;
  finally
    ResultVal.Free;
  end;
end;

function TCopilotClient.ExtensionApprovalsList(
  const ASessionId: string): TArray<TPermissionsExtensionApproval>;
var
  Params: TJSONObject;
  ResultVal, Item: TJSONValue;
  Approvals: TJSONArray;
begin
  Result := nil;
  Params := TJSONObject.Create;
  try
    if ASessionId <> '' then
      Params.AddPair('sessionId', ASessionId);
    ResultVal := FRpc.SendRequest('permissions.extensionApprovals.list', Params);
  finally
    Params.Free;
  end;
  try
    Approvals := JsonArr(ResultVal, 'approvals');
    if Assigned(Approvals) then
      for Item in Approvals do
        if Item is TJSONObject then
        begin
          SetLength(Result, Length(Result) + 1);
          Result[High(Result)] := ParseExtensionApproval(TJSONObject(Item));
        end;
  finally
    ResultVal.Free;
  end;
end;

function TCopilotClient.ExtensionApprovalsRevoke(const ExtensionName: string;
  const InstallationKey: string;
  const ASessionId: string): TPermissionsExtensionApprovalsRevokeResult;
var
  Params: TJSONObject;
  ResultVal: TJSONValue;
begin
  Result := Default(TPermissionsExtensionApprovalsRevokeResult);
  Params := TJSONObject.Create;
  try
    Params.AddPair('extensionName', ExtensionName);
    Params.AddPair('installationKey', InstallationKey);
    if ASessionId <> '' then
      Params.AddPair('sessionId', ASessionId);
    ResultVal := FRpc.SendRequest('permissions.extensionApprovals.revoke', Params);
  finally
    Params.Free;
  end;
  try
    Result.Revoked := JsonBool(ResultVal, 'revoked', False);
  finally
    ResultVal.Free;
  end;
end;

function TCopilotClient.ListCommands: TArray<TSlashCommandInfo>;
begin
  Result := ListCommands(Default(TCommandCatalogOptions));
end;

function TCopilotClient.ListCommands(
  const Options: TCommandCatalogOptions): TArray<TSlashCommandInfo>;
var
  Params: TJSONObject;
  ResultVal, Item: TJSONValue;
  Commands: TJSONArray;
  Info: TSlashCommandInfo;
begin
  Result := nil;
  Params := TJSONObject.Create;
  try
    AddOptionalBool(Params, 'includeUnavailable', Options.IncludeUnavailable);
    AddOptionalBool(Params, 'forgeAgentEnabled', Options.ForgeAgentEnabled);
    ResultVal := FRpc.SendRequest('commands.list', Params);
  finally
    Params.Free;
  end;
  try
    Commands := JsonArr(ResultVal, 'commands');
    if Assigned(Commands) then
      for Item in Commands do
        if Item is TJSONObject then
        begin
          Info := Default(TSlashCommandInfo);
          Info.Name := JsonStr(Item, 'name', '');
          Info.Description := JsonStr(Item, 'description', '');
          Info.Kind := JsonStr(Item, 'kind', '');
          Info.AllowDuringAgentExecution :=
            JsonBool(Item, 'allowDuringAgentExecution', False);
          Info.DisplayName := JsonStr(Item, 'displayName', '');
          Info.Source := JsonStr(Item, 'source', '');
          Info.Aliases := JsonStrings(JsonMember(Item, 'aliases'));
          Info.InputJson := JsonMemberText(Item, 'input');
          Info.Experimental := JsonBool(Item, 'experimental', False);
          Info.Schedulable := JsonBool(Item, 'schedulable', False);
          Info.RawJson := Item.ToJSON;
          SetLength(Result, Length(Result) + 1);
          Result[High(Result)] := Info;
        end;
  finally
    ResultVal.Free;
  end;
end;

function TCopilotClient.GetContextBoardConsolidationPrompt: string;
var
  Params: TJSONObject;
  ResultVal: TJSONValue;
begin
  Params := TJSONObject.Create;
  try
    ResultVal := FRpc.SendRequest('contextBoard.getConsolidationPrompt', Params);
  finally
    Params.Free;
  end;
  try
    Result := JsonStr(ResultVal, 'prompt', '');
  finally
    ResultVal.Free;
  end;
end;

function TCopilotClient.GetSessionMetadata(
  const ASessionId: string): TSessionMetadata;
var
  Params: TJSONObject;
  ResultVal: TJSONValue;
begin
  Result := Default(TSessionMetadata);
  Params := TJSONObject.Create;
  try
    Params.AddPair('sessionId', ASessionId);
    ResultVal := FRpc.SendRequest('session.getMetadata', Params);
  finally
    Params.Free;
  end;
  try
    Result.SessionId := JsonStr(ResultVal, 'sessionId', '');
    Result.Model := JsonStr(ResultVal, 'model', '');
    Result.Status := JsonStr(ResultVal, 'status', '');
    Result.MessageCount := JsonInt(ResultVal, 'messageCount', 0);
  finally
    ResultVal.Free;
  end;
end;

function TCopilotClient.GetForegroundSessionId: string;
var
  Params: TJSONObject;
  ResultVal: TJSONValue;
begin
  Params := TJSONObject.Create;
  try
    ResultVal := FRpc.SendRequest('session.getForeground', Params);
  finally
    Params.Free;
  end;
  try
    Result := JsonStr(ResultVal, 'sessionId', '');
  finally
    ResultVal.Free;
  end;
end;

procedure TCopilotClient.SetForegroundSessionId(const ASessionId: string);
var
  Params: TJSONObject;
begin
  Params := TJSONObject.Create;
  try
    Params.AddPair('sessionId', ASessionId);
    FRpc.SendRequest('session.setForeground', Params).Free;
  finally
    Params.Free;
  end;
end;

function TCopilotClient.ListSessions: TJSONArray;
begin
  Result := ListSessions(Default(TSessionListFilter));
end;

function TCopilotClient.ListSessions(const Filter: TSessionListFilter): TJSONArray;
var
  Params: TJSONObject;
  ResultVal: TJSONValue;
begin
  Params := TJSONObject.Create;
  try
    if Filter.Status <> '' then
      Params.AddPair('status', Filter.Status);
    ResultVal := FRpc.SendRequest('session.list', Params);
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

procedure TCopilotClient.DeleteSession(const ASessionId: string);
var
  Params: TJSONObject;
begin
  Params := TJSONObject.Create;
  try
    Params.AddPair('sessionId', ASessionId);
    FRpc.SendRequest('session.delete', Params).Free;
  finally
    Params.Free;
  end;

  RemoveSession(ASessionId);
end;

function TCopilotClient.GetLastSessionId: string;
var
  Params: TJSONObject;
  ResultVal: TJSONValue;
begin
  Params := TJSONObject.Create;
  try
    ResultVal := FRpc.SendRequest('session.getLastId', Params);
  finally
    Params.Free;
  end;
  try
    Result := JsonStr(ResultVal, 'sessionId', '');
  finally
    ResultVal.Free;
  end;
end;

function TCopilotClient.ListModels: TJSONArray;
var
  Params: TJSONObject;
  ResultVal: TJSONValue;
begin
  Params := TJSONObject.Create;
  try
    ResultVal := FRpc.SendRequest('models.list', Params);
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

function TCopilotClient.GetStatus: TJSONObject;
var
  Params: TJSONObject;
  ResultVal: TJSONValue;
begin
  Params := TJSONObject.Create;
  try
    ResultVal := FRpc.SendRequest('status.get', Params);
  finally
    Params.Free;
  end;
  if ResultVal is TJSONObject then
    Result := TJSONObject(ResultVal)
  else
  begin
    ResultVal.Free;
    Result := TJSONObject.Create;
  end;
end;

function TCopilotClient.GetAuthStatus: TJSONObject;
var
  Params: TJSONObject;
  ResultVal: TJSONValue;
begin
  Params := TJSONObject.Create;
  try
    ResultVal := FRpc.SendRequest('auth.getStatus', Params);
  finally
    Params.Free;
  end;
  if ResultVal is TJSONObject then
    Result := TJSONObject(ResultVal)
  else
  begin
    ResultVal.Free;
    Result := TJSONObject.Create;
  end;
end;

function TCopilotClient.OnLifecycle(
  Handler: TSessionLifecycleHandler): TUnsubscribeProc;
var
  Entry: TLifecycleEntry;
  Subscription: TLifecycleSubscription;
begin
  FLifecycleLock.Enter;
  try
    Entry.Id := FNextLifecycleId;
    Inc(FNextLifecycleId);
    Entry.Handler := Handler;
    FLifecycleHandlers.Add(Entry);
    Subscription := TLifecycleSubscription.Create(Self, Entry.Id);
    FLifecycleSubscriptions.Add(Subscription);
  finally
    FLifecycleLock.Leave;
  end;
  Result := Subscription.Unsubscribe;
end;

procedure TCopilotClient.RemoveLifecycleHandler(Id: Integer);
var
  I: Integer;
begin
  FLifecycleLock.Enter;
  try
    for I := FLifecycleHandlers.Count - 1 downto 0 do
      if FLifecycleHandlers[I].Id = Id then
        FLifecycleHandlers.Delete(I);
  finally
    FLifecycleLock.Leave;
  end;
end;

function TCopilotClient.AcquireSession(const ASessionId: string): TCopilotSession;
begin
  FSessionsLock.Enter;
  try
    if not (FSessions.TryGetValue(ASessionId, Result) and Result.BeginWork) then
      Result := nil;
  finally
    FSessionsLock.Leave;
  end;
end;

procedure TCopilotClient.RemoveSession(const ASessionId: string);
var
  Session: TCopilotSession;
begin
  FSessionsLock.Enter;
  try
    if FSessions.TryGetValue(ASessionId, Session) then
      FSessions.Remove(ASessionId)
    else
      Session := nil;
  finally
    FSessionsLock.Leave;
  end;
  if Assigned(Session) then
    DisposeSession(Session);
end;

procedure TCopilotClient.HandleSessionEvent(const Method: string;
  const Params: TJSONValue);
var
  SessionId: string;
  EventObj: TJSONObject;
  Session: TCopilotSession;
begin
  if not (Params is TJSONObject) then
    Exit;
  SessionId := JsonStr(Params, 'sessionId', '');

  // SDK protocol 4 sends {sessionId, event: {type, data, ...}}; older
  // runtimes put type and data at the top level.
  EventObj := JsonObj(Params, 'event');
  if not Assigned(EventObj) then
    EventObj := TJSONObject(Params);

  Session := AcquireSession(SessionId);
  if Assigned(Session) then
    try
      Session.HandleSessionEvent(SessionId, EventObj);
    finally
      Session.EndWork;
    end;
end;

procedure TCopilotClient.HandleSessionLifecycle(const Method: string;
  const Params: TJSONValue);
var
  Obj: TJSONObject;
  Event: TSessionLifecycleEvent;
  Handlers: TArray<TSessionLifecycleHandler>;
  Entry: TLifecycleEntry;
  I: Integer;
begin
  if not (Params is TJSONObject) then
    Exit;
  Obj := TJSONObject(Params);

  Event.EventType := JsonStr(Obj, 'type', '');
  Event.SessionId := JsonStr(Obj, 'sessionId', '');
  Event.Data := Obj;

  Handlers := nil;
  FLifecycleLock.Enter;
  try
    for Entry in FLifecycleHandlers do
    begin
      SetLength(Handlers, Length(Handlers) + 1);
      Handlers[High(Handlers)] := Entry.Handler;
    end;
  finally
    FLifecycleLock.Leave;
  end;

  for I := 0 to High(Handlers) do
  begin
    try
      Handlers[I](Event);
    except
      // Swallow handler exceptions
    end;
  end;
end;

function TCopilotClient.HandleUserInputRequest(const Method: string;
  const Params: TJSONValue): TJSONValue;
var
  Request: TUserInputRequest;
  Session: TCopilotSession;
  InputResult: TUserInputResponse;
  ResultObj, AttachmentObj: TJSONObject;
  Constraints: TJSONObject;
  AttachmentsArr: TJSONArray;
  Attachment: TUserInputImageAttachment;
  Choice: string;
  WasFreeform: Boolean;
begin
  Request := Default(TUserInputRequest);
  Request.Question := JsonStr(Params, 'question', '');
  Request.SessionId := JsonStr(Params, 'sessionId', '');
  Request.Choices := JsonStrings(JsonMember(Params, 'choices'));
  Request.AllowFreeform := JsonBool(Params, 'allowFreeform', True);
  Request.RequestId := JsonStr(Params, 'requestId', '');
  if Assigned(JsonObj(Params, '_meta')) then
    Request.MetaJson := JsonMemberText(Params, '_meta');
  // Image support advertised by the runtime (absent when not accepted).
  Constraints := JsonObj(Params, 'imageAttachmentConstraints');
  if Assigned(Constraints) then
  begin
    Request.ImageAttachmentConstraints.Present := True;
    Request.ImageAttachmentConstraints.AllowedMimeTypes :=
      JsonStrings(JsonMember(Constraints, 'allowedMimeTypes'));
    Request.ImageAttachmentConstraints.MaxBytesPerImage :=
      JsonInt64(Constraints, 'maxBytesPerImage', 0);
    Request.ImageAttachmentConstraints.MaxCount :=
      JsonInt(Constraints, 'maxCount', 0);
  end;

  Session := AcquireSession(Request.SessionId);
  if Assigned(Session) then
    try
      InputResult := Session.HandleUserInput(Request);
    finally
      Session.EndWork;
    end
  else
    InputResult := Default(TUserInputResponse);

  // wasFreeform: the answer is not one of the offered choices (so an
  // image-only answer with an empty Answer is freeform).
  WasFreeform := True;
  for Choice in Request.Choices do
    if Choice = InputResult.Answer then
      WasFreeform := False;

  ResultObj := TJSONObject.Create;
  ResultObj.AddPair('answer', InputResult.Answer);
  ResultObj.AddPair('wasFreeform', TJSONBool.Create(WasFreeform));
  // Image attachments are sent only when the handler attached any.
  if Length(InputResult.Attachments) > 0 then
  begin
    AttachmentsArr := TJSONArray.Create;
    for Attachment in InputResult.Attachments do
    begin
      AttachmentObj := TJSONObject.Create;
      AttachmentObj.AddPair('type', 'image');
      AttachmentObj.AddPair('data', Attachment.Data);
      AttachmentObj.AddPair('mimeType', Attachment.MimeType);
      if Attachment.Description <> '' then
        AttachmentObj.AddPair('description', Attachment.Description);
      if Attachment.DisplayName <> '' then
        AttachmentObj.AddPair('displayName', Attachment.DisplayName);
      AttachmentsArr.AddElement(AttachmentObj);
    end;
    ResultObj.AddPair('attachments', AttachmentsArr);
  end;
  Result := ResultObj;
end;

function TCopilotClient.HandleExitPlanModeRequest(const Method: string;
  const Params: TJSONValue): TJSONValue;
var
  Request: TExitPlanModeRequest;
  Reply: TExitPlanModeResult;
  Session: TCopilotSession;
  ResultObj: TJSONObject;
begin
  Request := Default(TExitPlanModeRequest);
  Request.SessionId := JsonStr(Params, 'sessionId', '');
  Request.Summary := JsonStr(Params, 'summary', '');
  Request.PlanContent := JsonStr(Params, 'planContent', '');
  Request.Actions := JsonStrings(JsonMember(Params, 'actions'));
  Request.RecommendedAction := JsonStr(Params, 'recommendedAction', '');
  Request.RequestId := JsonStr(Params, 'requestId', '');

  Session := AcquireSession(Request.SessionId);
  if Assigned(Session) then
    try
      Reply := Session.HandleExitPlanMode(Request);
    finally
      Session.EndWork;
    end
  else
  begin
    Reply := Default(TExitPlanModeResult);
    Reply.Approved := True;
  end;

  ResultObj := TJSONObject.Create;
  ResultObj.AddPair('approved', TJSONBool.Create(Reply.Approved));
  if Reply.SelectedAction <> '' then
    ResultObj.AddPair('selectedAction', Reply.SelectedAction);
  if Reply.Feedback <> '' then
    ResultObj.AddPair('feedback', Reply.Feedback);
  Result := ResultObj;
end;

function TCopilotClient.HandleHooksInvoke(const Method: string;
  const Params: TJSONValue): TJSONValue;
var
  InputObj, Output, ResultObj: TJSONObject;
  HookName, SessionId, Context: string;
  Session: TCopilotSession;
  PreInput: TPreToolUseHookInput;
  PreOutput: TPreToolUseHookOutput;
  PostInput: TPostToolUseHookInput;
  PostOutput: TPostToolUseHookOutput;
  Decision: TSubagentStopDecision;
begin
  // SDK protocol 4 sends {sessionId, hookType, input}; older runtimes sent
  // hookName with the input fields at the top level.
  HookName := JsonStr(Params, 'hookType', JsonStr(Params, 'hookName', ''));
  SessionId := JsonStr(Params, 'sessionId', '');
  InputObj := JsonObj(Params, 'input');
  if not Assigned(InputObj) and (Params is TJSONObject) then
    InputObj := TJSONObject(Params);

  ResultObj := TJSONObject.Create;
  Result := ResultObj;
  Session := AcquireSession(SessionId);
  if not Assigned(Session) then
    Exit;

  Output := nil;
  try
    if (HookName = 'preToolUse') and Assigned(Session.Hooks.OnPreToolUse) then
    begin
      PreInput := Default(TPreToolUseHookInput);
      PreInput.ToolName := JsonStr(InputObj, 'toolName', '');
      PreInput.ToolArgs := JsonObj(InputObj, 'toolArgs');
      PreOutput := Session.Hooks.OnPreToolUse(PreInput, SessionId);
      Output := TJSONObject.Create;
      if PreOutput.PermissionDecision <> '' then
        Output.AddPair('permissionDecision', PreOutput.PermissionDecision);
    end
    else if (HookName = 'postToolUse') and Assigned(Session.Hooks.OnPostToolUse) then
    begin
      PostInput := Default(TPostToolUseHookInput);
      PostInput.ToolName := JsonStr(InputObj, 'toolName', '');
      PostInput.ToolResult := JsonStr(InputObj, 'toolResult', '');
      PostOutput := Session.Hooks.OnPostToolUse(PostInput, SessionId);
      Output := TJSONObject.Create;
      if PostOutput.OverrideResult <> '' then
        Output.AddPair('overrideResult', PostOutput.OverrideResult);
    end
    else if (HookName = 'subagentStart') and Assigned(Session.Hooks.OnSubagentStart) then
    begin
      Context := Session.Hooks.OnSubagentStart(ReadSubagentInput(InputObj), SessionId);
      Output := TJSONObject.Create;
      if Context <> '' then
        Output.AddPair('additionalContext', Context);
    end
    else if (HookName = 'subagentStop') and Assigned(Session.Hooks.OnSubagentStop) then
    begin
      Decision := Session.Hooks.OnSubagentStop(ReadSubagentInput(InputObj), SessionId);
      Output := TJSONObject.Create;
      if Decision.Block and (Decision.Reason <> '') then
      begin
        Output.AddPair('decision', 'block');
        Output.AddPair('reason', Decision.Reason);
      end;
      if Decision.ModifiedResponse <> '' then
        Output.AddPair('modifiedResponse', Decision.ModifiedResponse);
    end;
  except
    ResultObj.Free;
    Session.EndWork;
    raise;
  end;
  Session.EndWork;

  // Hook results travel as {"output": {...}}; no output means no change.
  if Assigned(Output) then
  begin
    if Output.Count > 0 then
      ResultObj.AddPair('output', Output)
    else
      Output.Free;
  end;
end;

function TCopilotClient.HandleHostPolicyPreCheck(const Method: string;
  const Params: TJSONValue): TJSONValue;
var
  Request: THostPolicyPreCheckRequest;
  Reply: THostPolicyPreCheckResult;
  Session: TCopilotSession;
  ResultObj: TJSONObject;
begin
  Request := Default(THostPolicyPreCheckRequest);
  Request.SessionId := JsonStr(Params, 'sessionId', '');
  Request.RequestId := JsonStr(Params, 'requestId', '');
  Request.PermissionRequestJson := JsonMemberText(Params, 'permissionRequest');
  Request.PromptRequestJson := JsonMemberText(Params, 'promptRequest');
  Request.AgentMode := JsonStr(Params, 'agentMode', '');
  Request.PolicyRevision := JsonInt64(Params, 'policyRevision', 0);

  Session := AcquireSession(Request.SessionId);
  try
    if not (Assigned(Session) and Session.HandleHostPolicyPreCheck(Request, Reply)) then
      raise EJsonRpcResponseError.CreateCode(JSONRPC_INVALID_REQUEST,
        'Host policy pre-check owner is unavailable');
  finally
    if Assigned(Session) then
      Session.EndWork;
  end;

  ResultObj := TJSONObject.Create;
  if Reply.Decision = hpApprove then
    ResultObj.AddPair('decision', 'approve')
  else
    ResultObj.AddPair('decision', 'defer');
  ResultObj.AddPair('policyRevision', TJSONNumber.Create(Reply.PolicyRevision));
  Result := ResultObj;
end;

function TCopilotClient.HandleGitHubToken(const Method: string;
  const Params: TJSONValue): TJSONValue;
var
  ResObj: TJSONObject;
  Request: TGitHubTokenRequest;
  Provider: TGitHubTokenProvider;
  Token: TGitHubTokenResult;
begin
  Request := Default(TGitHubTokenRequest);
  Request.RegistrationId := JsonStr(Params, 'registrationId', '');
  Request.Host := JsonStr(Params, 'host', '');
  Request.SessionId := JsonStr(Params, 'sessionId', '');
  Request.Reason := JsonStr(Params, 'reason', '');

  FTokenLock.Enter;
  try
    if not FTokenProviders.TryGetValue(Request.RegistrationId, Provider) then
      Provider := nil;
  finally
    FTokenLock.Leave;
  end;
  if not Assigned(Provider) then
    raise Exception.Create('No GitHub token provider is registered for ' +
      Request.RegistrationId);

  Token := Provider(Request);
  ResObj := TJSONObject.Create;
  if Token.Cancelled or (Token.AccessToken = '') then
    ResObj.AddPair('kind', 'cancelled')
  else
  begin
    ResObj.AddPair('kind', 'token');
    ResObj.AddPair('accessToken', Token.AccessToken);
    if Token.TokenType <> '' then
      ResObj.AddPair('tokenType', Token.TokenType);
    if Token.ExpiresIn > 0 then
      ResObj.AddPair('expiresIn', TJSONNumber.Create(Token.ExpiresIn));
  end;
  Result := ResObj;
end;

function TCopilotClient.HandleShellAuthentication(const Method: string;
  const Params: TJSONValue): TJSONValue;
var
  ResObj: TJSONObject;
  Request: TShellAuthenticationRequest;
  Reply: TShellAuthenticationResponse;
  Session: TCopilotSession;
  Accepted: Boolean;
begin
  Request := Default(TShellAuthenticationRequest);
  Request.SessionId := JsonStr(Params, 'sessionId', '');
  Request.RequestId := JsonStr(Params, 'requestId', '');
  Request.ProgramName := JsonStr(Params, 'program', '');
  Request.Prompt := JsonStr(Params, 'prompt', '');
  Request.InputKind := JsonStr(Params, 'inputKind', '');
  Request.Command := JsonStr(Params, 'command', '');
  Request.Cwd := JsonStr(Params, 'cwd', '');

  ResObj := TJSONObject.Create;
  Accepted := False;
  Session := AcquireSession(Request.SessionId);
  if Assigned(Session) then
    try
      try
        Accepted := Session.HandleShellAuthentication(Request, Reply) and
          Reply.Accepted;
      except
        ResObj.Free;
        raise;
      end;
    finally
      Session.EndWork;
    end;
  if Accepted then
  begin
    ResObj.AddPair('action', 'accept');
    ResObj.AddPair('value', Reply.Value);
  end
  else
    ResObj.AddPair('action', 'cancel');
  Result := ResObj;
end;

function TCopilotClient.HandleShellAuthenticationCancel(const Method: string;
  const Params: TJSONValue): TJSONValue;
begin
  Result := TJSONObject.Create;
end;

function TCopilotClient.HandleMemoryStore(const Method: string;
  const Params: TJSONValue): TJSONValue;
var
  Memory: TStoredMemory;
  Session: TCopilotSession;
begin
  Memory := Default(TStoredMemory);
  Memory.SessionId := JsonStr(Params, 'sessionId', '');
  Memory.Subject := JsonStr(Params, 'subject', '');
  Memory.Fact := JsonStr(Params, 'fact', '');
  Memory.Reason := JsonStr(Params, 'reason', '');
  Memory.CitationsJson := JsonMemberText(Params, 'citations');

  Session := AcquireSession(Memory.SessionId);
  try
    if not (Assigned(Session) and Session.HandleStoreMemory(Memory)) then
      raise Exception.Create('Memory store owner is unavailable');
  finally
    if Assigned(Session) then
      Session.EndWork;
  end;
  Result := TJSONNull.Create;
end;

function TCopilotClient.HandleNetwork(const Method: string;
  const Params: TJSONValue): TJSONValue;
var
  ResObj: TJSONObject;
  Answer: string;
  Resolver: TProxyResolver;
  Negotiator: TNegotiateAuthenticator;
  BasicAuth: TBasicAuthenticator;
  Credentials: TBasicCredentials;
begin
  ResObj := TJSONObject.Create;
  Resolver := FOptions.Network.ResolveProxy;
  Negotiator := FOptions.Network.AuthenticateNegotiate;
  BasicAuth := FOptions.Network.AuthenticateBasic;

  // An empty reply declines; the runtime falls back to its defaults.
  // Tokens and passwords are never logged.
  if (Method = 'network.resolveProxy') and Assigned(Resolver) then
  begin
    Answer := Resolver(JsonStr(Params, 'url', ''));
    if Answer <> '' then
      ResObj.AddPair('proxy', Answer);
  end
  else if (Method = 'network.authenticateNegotiate') and Assigned(Negotiator) then
  begin
    Answer := Negotiator(JsonStr(Params, 'spn', ''));
    if Answer <> '' then
      ResObj.AddPair('token', Answer);
  end
  else if (Method = 'network.authenticateBasic') and Assigned(BasicAuth) then
  begin
    Credentials := BasicAuth(JsonStr(Params, 'proxy', ''),
      JsonStr(Params, 'realm', ''),
      JsonBool(Params, 'previousRejected', False));
    if Credentials.Username <> '' then
    begin
      ResObj.AddPair('username', Credentials.Username);
      ResObj.AddPair('password', Credentials.Password);
    end;
  end;
  Result := ResObj;
end;

end.
