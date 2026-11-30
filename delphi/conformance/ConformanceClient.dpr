{---------------------------------------------------------------------------------------------
 Copyright (c) Microsoft Corporation. All rights reserved.
 --------------------------------------------------------------------------------------------}

program ConformanceClient;

{ Delphi / Free Pascal SDK conformance client. Runs the scenario named by
  CONFORMANCE_SCENARIO against the Copilot CLI at COPILOT_CLI_PATH and prints
  one CONFORMANCE_RESULT line (see test/conformance/README.md and README.md
  here). It uses only the SDK's public API, so it doubles as a usage example
  for custom tools, permission decisions, tool progress, user input and event
  handlers. Build it with build.sh; the runner starts it through client.sh. }

{$IFDEF FPC}
  {$MODE DELPHIUNICODE}
  {$H+}
{$ELSE}
  {$APPTYPE CONSOLE}
{$ENDIF}

uses
{$IFDEF FPC}
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  SysUtils, Classes, SyncObjs,
{$ELSE}
  System.SysUtils, System.Classes, System.SyncObjs, System.JSON,
{$ENDIF}
  Copilot.JsonCompat, Copilot.Types, Copilot.Session, Copilot.Client,
  Copilot.DefineTool;

const
  Model = 'claude-sonnet-4.5';
  ToolPrompt = 'Use encrypt_string to encrypt this string: Hello';
  AskUserPrompt = 'Ask me to choose between ''Option A'' and ''Option B'' ' +
    'using the ask_user tool. Wait for my response before continuing.';
  ToolSchema = '{"type":"object","properties":{"input":{"type":"string",' +
    '"description":"String to encrypt"}},"required":["input"]}';

type
  // What one scenario observed. Tool, permission and user-input handlers
  // run on worker threads and event handlers on the reader thread.
  TScenarioRun = class
  private
    FLock: TCriticalSection;
    FScenario: string;
    FToolCalls: TJSONArray;
    FPermissionRequests: TJSONArray;
    FProgressMessages: TJSONArray;
    FUserInputRequests: TJSONArray;
    FFinalMessage: string;
    FSessionError: string;
    FTurnEnded: TEvent;
    function GetSessionError: string;
  public
    constructor Create(const AScenario: string);
    destructor Destroy; override;
    function Encrypt(const Args: TJSONObject;
      const Invocation: TToolInvocation): TToolResultObject;
    function Permission(const Request: TPermissionRequest): TPermissionResult;
    function UserInput(const Request: TUserInputRequest): TUserInputResponse;
    procedure Observe(const Event: TSessionEvent);
    function ResultJson(const Error: string): string;
    // Set by session.idle, or by the first session.error.
    property TurnEnded: TEvent read FTurnEnded;
    property SessionError: string read GetSessionError;
  end;

constructor TScenarioRun.Create(const AScenario: string);
begin
  inherited Create;
  FScenario := AScenario;
  FLock := TCriticalSection.Create;
  FToolCalls := TJSONArray.Create;
  FPermissionRequests := TJSONArray.Create;
  FProgressMessages := TJSONArray.Create;
  FUserInputRequests := TJSONArray.Create;
  FTurnEnded := TEvent.Create(nil, True, False, '');
end;

destructor TScenarioRun.Destroy;
begin
  FTurnEnded.Free;
  FUserInputRequests.Free;
  FProgressMessages.Free;
  FPermissionRequests.Free;
  FToolCalls.Free;
  FLock.Free;
  inherited;
end;

function TScenarioRun.GetSessionError: string;
begin
  FLock.Enter;
  try
    Result := FSessionError;
  finally
    FLock.Leave;
  end;
end;

function TScenarioRun.Encrypt(const Args: TJSONObject;
  const Invocation: TToolInvocation): TToolResultObject;
var
  Call: TJSONObject;
begin
  Call := TJSONObject.Create;
  Call.AddPair('name', Invocation.ToolName);
  Call.AddPair('arguments', JsonClone(Args));
  FLock.Enter;
  try
    FToolCalls.AddElement(Call);
  finally
    FLock.Leave;
  end;
  // Best effort: never raises, also on runtimes without the method.
  if FScenario = 'tool-progress' then
    Invocation.ReportProgress('encrypting');
  Result := ToolSuccess(UpperCase(JsonStr(Args, 'input', '')));
end;

function TScenarioRun.Permission(const Request: TPermissionRequest): TPermissionResult;
var
  Entry: TJSONObject;
begin
  Entry := TJSONObject.Create;
  Entry.AddPair('kind', Request.Kind);
  FLock.Enter;
  try
    FPermissionRequests.AddElement(Entry);
  finally
    FLock.Leave;
  end;
  Result := Default(TPermissionResult);
  // Reject without feedback (feedback would reach the model).
  if FScenario = 'permission-reject' then
    Result.Decision := pdReject
  else
    Result.Decision := pdApproveOnce;
end;

function TScenarioRun.UserInput(const Request: TUserInputRequest): TUserInputResponse;
var
  Entry: TJSONObject;
begin
  Entry := TJSONObject.Create;
  Entry.AddPair('question', Request.Question);
  FLock.Enter;
  try
    FUserInputRequests.AddElement(Entry);
  finally
    FLock.Leave;
  end;
  // One of the offered choices, so the SDK answers wasFreeform = false.
  Result := Default(TUserInputResponse);
  Result.Answer := 'Option A';
end;

procedure TScenarioRun.Observe(const Event: TSessionEvent);
begin
  // Events of sub-agents are not part of the turn.
  if Event.AgentId <> '' then
    Exit;
  FLock.Enter;
  try
    if Event.EventType = 'assistant.message' then
      FFinalMessage := JsonStr(Event.Data, 'content', '')
    else if Event.EventType = EventToolExecutionProgress then
      FProgressMessages.Add(
        TCopilotSession.ParseToolProgress(Event.Data).ProgressMessage)
    else if (Event.EventType = 'session.error') and (FSessionError = '') then
      FSessionError := JsonStr(Event.Data, 'message', 'unknown error');
  finally
    FLock.Leave;
  end;
  if (Event.EventType = 'session.idle') or (Event.EventType = 'session.error') then
    FTurnEnded.SetEvent;
end;

// JSON text with every non-ASCII character escaped, so the line survives any
// console code page.
function AsciiJson(const Text: string): string;
var
  C: Char;
begin
  Result := '';
  for C in Text do
    if Ord(C) > 127 then
      Result := Result + '\u' + IntToHex(Ord(C), 4)
    else
      Result := Result + C;
end;

function TScenarioRun.ResultJson(const Error: string): string;
var
  Obj: TJSONObject;
begin
  FLock.Enter;
  try
    Obj := TJSONObject.Create;
    try
      Obj.AddPair('scenario', FScenario);
      Obj.AddPair('toolCalls', JsonClone(FToolCalls));
      Obj.AddPair('permissionRequests', JsonClone(FPermissionRequests));
      Obj.AddPair('progressMessages', JsonClone(FProgressMessages));
      Obj.AddPair('userInputRequests', JsonClone(FUserInputRequests));
      Obj.AddPair('finalMessage', FFinalMessage);
      if Error = '' then
        Obj.AddPair('error', TJSONNull.Create)
      else
        Obj.AddPair('error', Error);
      Result := AsciiJson(Obj.ToJSON);
    finally
      Obj.Free;
    end;
  finally
    FLock.Leave;
  end;
end;

// Stop waiting about 20 seconds before the runner's limit, so a hang is
// reported as a timeout rather than a killed client.
function WaitLimitMs: Cardinal;
var
  Seconds: Double;
  Code: Integer;
begin
  Val(GetEnvironmentVariable('CONFORMANCE_TIMEOUT_SECONDS'), Seconds, Code);
  if Code <> 0 then
    Seconds := 180;
  Seconds := Seconds - 20;
  if Seconds < 10 then
    Seconds := 10;
  Result := Round(Seconds * 1000);
end;

function IsKnownScenario(const Scenario: string): Boolean;
begin
  Result := (Scenario = 'tools') or (Scenario = 'permission-reject') or
    (Scenario = 'tool-progress') or (Scenario = 'ask-user');
end;

var
  Scenario, WorkDir, Error: string;
  Run: TScenarioRun;
  Options: TCopilotClientOptions;
  Client: TCopilotClient;
  Config: TSessionConfig;
  Session: TCopilotSession;
  Schema: TJSONObject;
  Message: TMessageOptions;
begin
  Scenario := GetEnvironmentVariable('CONFORMANCE_SCENARIO');
  WorkDir := GetEnvironmentVariable('CONFORMANCE_WORK_DIR');
  Run := TScenarioRun.Create(Scenario);
  Client := nil;
  Schema := nil;
  Error := '';
  try
    if not IsKnownScenario(Scenario) then
      raise Exception.CreateFmt('unknown scenario: %s', [Scenario]);
    // The CLI process starts in the scenario's directory too.
    if (WorkDir <> '') and not SetCurrentDir(WorkDir) then
      raise Exception.CreateFmt('cannot enter %s', [WorkDir]);

    // Spawns the CLI at COPILOT_CLI_PATH over stdio; the CLI inherits this
    // process's environment (proxy settings, fake token, home).
    Options := Default(TCopilotClientOptions);
    Options.CliPath := GetEnvironmentVariable('COPILOT_CLI_PATH');
    Client := TCopilotClient.Create(Options);
    Client.Start;

    Config := Default(TSessionConfig);
    Config.Model := Model;
    Config.WorkingDirectory := WorkDir;
    Config.OnPermissionRequest := Run.Permission;
    if Scenario = 'ask-user' then
      Config.OnUserInputRequest := Run.UserInput
    else
    begin
      Schema := JsonParse(ToolSchema) as TJSONObject;
      SetLength(Config.Tools, 1);
      Config.Tools[0] := DefineTool('encrypt_string', 'Encrypts a string',
        Schema, Run.Encrypt);
    end;
    Session := Client.CreateSession(Config);
    Session.On_(Run.Observe);

    Message := Default(TMessageOptions);
    if Scenario = 'ask-user' then
      Message.Prompt := AskUserPrompt
    else
      Message.Prompt := ToolPrompt;
    Session.Send(Message);

    if Run.TurnEnded.WaitFor(WaitLimitMs) <> wrSignaled then
      Error := 'timed out waiting for session.idle'
    else if Run.SessionError <> '' then
      Error := 'session.error: ' + Run.SessionError;
  except
    on E: Exception do
      Error := E.ClassName + ': ' + E.Message;
  end;

  WriteLn('CONFORMANCE_RESULT ', Run.ResultJson(Error));
  Flush(Output);

  // Stopping the client stops the CLI.
  try
    Client.Free;
  except
    on E: Exception do
      WriteLn(ErrOutput, 'stopping the client failed: ', E.Message);
  end;
  Schema.Free;
  Run.Free;
end.
