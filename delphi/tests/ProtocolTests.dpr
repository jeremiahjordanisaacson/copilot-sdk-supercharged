{---------------------------------------------------------------------------------------------
 Copyright (c) Microsoft Corporation. All rights reserved.
 --------------------------------------------------------------------------------------------}

program ProtocolTests;

{ SDK protocol 4 event dispatch and v3.2.0 feature tests. They drive the real
  client against fake_cli.js (a scripted fake Copilot CLI run with node), so
  run them from this directory with node on PATH:

    mkdir -p obj
    fpc -Sd -Fu../src -FUobj -FEobj ProtocolTests.dpr && ./obj/ProtocolTests

  The program exits with code 1 when a check fails. }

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
  SysUtils, Classes, SyncObjs, Generics.Collections,
{$ELSE}
  System.SysUtils, System.Classes, System.SyncObjs, System.JSON,
  System.Generics.Collections,
{$ENDIF}
  Copilot.JsonCompat, Copilot.Types, Copilot.JsonRpc, Copilot.Session,
  Copilot.Client, Copilot.SessionParams, Copilot.DefineTool,
  Copilot.SdkProtocolVersion;

type
  TTestHandlers = class
  private
    FLock: TCriticalSection;
  public
    Idle: TEvent;
    ToolArgs: string;
    ToolCalls: Integer;
    SavedInvocation: TToolInvocation;
    LegacyResource: string;
    LegacyDescription: string;
    PermissionKinds: string;
    ElicitationMessages: string;
    CommandNames: string;
    HostPolicyRequestId: string;
    HostPolicyRevision: Int64;
    ProgressMessages: string;
    OccurredAt: string;
    EventTypes: string;
    McpServers: string;
    constructor Create;
    destructor Destroy; override;
    function Encrypt(const Args: TJSONObject;
      const Invocation: TToolInvocation): TToolResultObject;
    function Failing(const Args: TJSONObject;
      const Invocation: TToolInvocation): TToolResultObject;
    function Permission(const Request: TPermissionRequest): TPermissionResult;
    function Elicit(const Request: TElicitationRequest): TElicitationResponse;
    procedure Deploy(const Context: TCommandContext);
    procedure FailCommand(const Context: TCommandContext);
    function HostPolicy(
      const Request: THostPolicyPreCheckRequest): THostPolicyPreCheckResult;
    function McpToken(const Request: TMcpAuthRequest): string;
    procedure Observe(const Event: TSessionEvent);
  end;

var
  Passed, Failed: Integer;
  TestDir: string;

procedure Check(Condition: Boolean; const Name: string);
begin
  if Condition then
  begin
    Inc(Passed);
    WriteLn('  PASS: ', Name);
  end
  else
  begin
    Inc(Failed);
    WriteLn('  FAIL: ', Name);
  end;
end;

{ TTestHandlers }

constructor TTestHandlers.Create;
begin
  inherited Create;
  FLock := TCriticalSection.Create;
  Idle := TEvent.Create(nil, True, False, '');
end;

destructor TTestHandlers.Destroy;
begin
  Idle.Free;
  FLock.Free;
  inherited;
end;

function TTestHandlers.Encrypt(const Args: TJSONObject;
  const Invocation: TToolInvocation): TToolResultObject;
begin
  FLock.Enter;
  try
    Inc(ToolCalls);
    ToolArgs := Args.ToJSON;
    SavedInvocation := Invocation;
  finally
    FLock.Leave;
  end;
  Invocation.ReportProgress('encrypting');
  Result := ToolSuccess(UpperCase(JsonStr(Args, 'input', '')));
end;

function TTestHandlers.Failing(const Args: TJSONObject;
  const Invocation: TToolInvocation): TToolResultObject;
begin
  Result := Default(TToolResultObject);
  raise Exception.Create('boom');
end;

function TTestHandlers.Permission(const Request: TPermissionRequest): TPermissionResult;
begin
  Result := Default(TPermissionResult);
  FLock.Enter;
  try
    PermissionKinds := PermissionKinds + Request.Kind + ';';
    if Request.RequestId = 'q-approve' then
    begin
      LegacyResource := Request.Resource;
      LegacyDescription := Request.Description;
    end;
  finally
    FLock.Leave;
  end;
  if Request.RequestId = 'q-approve' then
    Result.Decision := pdApproved
  else if Request.RequestId = 'q-deny' then
    Result.Decision := pdDeniedByUser
  else if Request.RequestId = 'q-policy' then
    Result.Decision := pdDeniedByPolicy
  else if Request.RequestId = 'q-session' then
    Result.Decision := pdApproveForSession
  else if Request.RequestId = 'q-reject' then
  begin
    Result.Decision := pdReject;
    Result.Feedback := 'not on a Friday';
  end
  else if Request.RequestId = 'q-none' then
    Result.Decision := pdNoResult
  else if Request.RequestId = 'q-raise' then
    raise Exception.Create('handler failed')
  else
    Result.Decision := pdApproveOnce;
end;

function TTestHandlers.Elicit(const Request: TElicitationRequest): TElicitationResponse;
begin
  FLock.Enter;
  try
    ElicitationMessages := ElicitationMessages + Request.Message + ';';
  finally
    FLock.Leave;
  end;
  if Request.Message = 'fail' then
    raise Exception.Create('no form');
  Result := Default(TElicitationResponse);
  Result.Action := ElicitationActionAccept;
  Result.ContentJson := '{"name":"Pascal"}';
end;

procedure TTestHandlers.Deploy(const Context: TCommandContext);
begin
  FLock.Enter;
  try
    CommandNames := CommandNames + Context.CommandName + '(' + Context.Args + ');';
  finally
    FLock.Leave;
  end;
end;

procedure TTestHandlers.FailCommand(const Context: TCommandContext);
begin
  raise Exception.Create('deploy failed');
end;

function TTestHandlers.HostPolicy(
  const Request: THostPolicyPreCheckRequest): THostPolicyPreCheckResult;
begin
  HostPolicyRequestId := Request.RequestId;
  HostPolicyRevision := Request.PolicyRevision;
  Result.Decision := hpApprove;
  Result.PolicyRevision := Request.PolicyRevision;
end;

// A token for https://mcp.example.com, nothing (cancel) otherwise.
function TTestHandlers.McpToken(const Request: TMcpAuthRequest): string;
begin
  FLock.Enter;
  try
    McpServers := McpServers + Request.ServerName + '@' + Request.ServerUrl + ';';
  finally
    FLock.Leave;
  end;
  if Request.ServerUrl = 'https://mcp.example.com' then
    Result := 'tok-123'
  else
    Result := '';
end;

procedure TTestHandlers.Observe(const Event: TSessionEvent);
begin
  FLock.Enter;
  try
    EventTypes := EventTypes + Event.EventType + ';';
    if Event.EventType = EventToolExecutionProgress then
      ProgressMessages := ProgressMessages +
        TCopilotSession.ParseToolProgress(Event.Data).ProgressMessage + ';'
    else if Event.EventType = 'assistant.message' then
      OccurredAt := Event.OccurredAt;
  finally
    FLock.Leave;
  end;
  if Event.EventType = 'session.idle' then
    Idle.SetEvent;
end;

{ Fake CLI script and log }

function ScriptPath: string;
begin
  Result := TestDir + 'fake_cli_script.json';
end;

function LogPath: string;
begin
  Result := TestDir + 'fake_cli_log.jsonl';
end;

procedure WriteTextFile(const Path, Text: string);
var
  Bytes: TBytes;
  Stream: TFileStream;
begin
  Bytes := TEncoding.UTF8.GetBytes(Text);
  Stream := TFileStream.Create(Path, fmCreate);
  try
    if Length(Bytes) > 0 then
      Stream.WriteBuffer(Bytes[0], Length(Bytes));
  finally
    Stream.Free;
  end;
end;

function ReadTextFile(const Path: string): string;
var
  Bytes: TBytes;
  Stream: TFileStream;
begin
  Result := '';
  if not FileExists(Path) then
    Exit;
  Stream := TFileStream.Create(Path, fmOpenRead or fmShareDenyNone);
  try
    SetLength(Bytes, Stream.Size);
    if Length(Bytes) > 0 then
      Stream.ReadBuffer(Bytes[0], Length(Bytes));
  finally
    Stream.Free;
  end;
  Result := TEncoding.UTF8.GetString(Bytes);
end;

procedure SetScript(const Rules: string; const Responses: string = '{}');
begin
  if FileExists(LogPath) then
    DeleteFile(LogPath);
  WriteTextFile(ScriptPath, '{"log":' + JsonQuote(LogPath) + ',"rules":' +
    Rules + ',"responses":' + Responses + '}');
end;

// Every message the SDK sent so far.
function Logged: TObjectList<TJSONObject>;
var
  Text, Line: string;
  P: Integer;
  Value: TJSONValue;
begin
  Result := TObjectList<TJSONObject>.Create(True);
  Text := ReadTextFile(LogPath);
  while Text <> '' do
  begin
    P := Pos(#10, Text);
    if P = 0 then
    begin
      Line := Text;
      Text := '';
    end
    else
    begin
      Line := Copy(Text, 1, P - 1);
      Text := Copy(Text, P + 1, MaxInt);
    end;
    Value := JsonParse(Trim(Line));
    if Value is TJSONObject then
      Result.Add(TJSONObject(Value))
    else
      Value.Free;
  end;
end;

// JSON text of the params of the logged requests of Method, '|' separated.
function RequestParams(const Method: string): TArray<string>;
var
  Messages: TObjectList<TJSONObject>;
  Msg: TJSONObject;
begin
  Result := nil;
  Messages := Logged;
  try
    for Msg in Messages do
      if JsonStr(Msg, 'method', '') = Method then
      begin
        SetLength(Result, Length(Result) + 1);
        Result[High(Result)] := JsonMemberText(Msg, 'params');
      end;
  finally
    Messages.Free;
  end;
end;

// The logged response (no method) to the request with the given id.
function ResponseTo(const Id: string): string;
var
  Messages: TObjectList<TJSONObject>;
  Msg: TJSONObject;
begin
  Result := '';
  Messages := Logged;
  try
    for Msg in Messages do
      if (JsonStr(Msg, 'method', '') = '') and (JsonStr(Msg, 'id', '') = Id) then
        Result := Msg.ToJSON;
  finally
    Messages.Free;
  end;
end;

function WaitForRequests(const Method: string; Count: Integer): Boolean;
var
  Waited: Integer;
begin
  Waited := 0;
  while (Length(RequestParams(Method)) < Count) and (Waited < 15000) do
  begin
    Sleep(50);
    Inc(Waited, 50);
  end;
  Result := Length(RequestParams(Method)) >= Count;
end;

// The params (JSON text) of the request of Method whose requestId is Id.
function ParamsFor(const Method, RequestId: string): string;
var
  Params: string;
  Parsed: TJSONValue;
begin
  Result := '';
  for Params in RequestParams(Method) do
  begin
    Parsed := JsonParse(Params);
    try
      if JsonStr(Parsed, 'requestId', '') = RequestId then
        Result := Params;
    finally
      Parsed.Free;
    end;
  end;
end;

// Member Path (a.b.c) of a JSON text, as JSON text ('' when absent).
function At(const Json, Path: string): string;
var
  Parsed, Current: TJSONValue;
  Rest, Key: string;
  P: Integer;
begin
  Result := '';
  Parsed := JsonParse(Json);
  try
    Current := Parsed;
    Rest := Path;
    while (Rest <> '') and Assigned(Current) do
    begin
      P := Pos('.', Rest);
      if P = 0 then
      begin
        Key := Rest;
        Rest := '';
      end
      else
      begin
        Key := Copy(Rest, 1, P - 1);
        Rest := Copy(Rest, P + 1, MaxInt);
      end;
      if (Current is TJSONArray) and (StrToIntDef(Key, -1) >= 0) and
        (StrToIntDef(Key, -1) < TJSONArray(Current).Count) then
        Current := TJSONArray(Current).Items[StrToInt(Key)]
      else
        Current := JsonMember(Current, Key);
    end;
    Result := JsonText(Current);
  finally
    Parsed.Free;
  end;
end;

function EventMsg(const EventJson: string): string;
begin
  Result := '{"jsonrpc":"2.0","method":"session.event","params":' +
    '{"sessionId":"s1","event":' + EventJson + '}}';
end;

function IdleMsg: string;
begin
  Result := EventMsg('{"type":"session.idle","data":{}}');
end;

function ToolRequested(const RequestId, Tool, Extra: string): string;
begin
  Result := EventMsg('{"type":"external_tool.requested","data":{"requestId":"' +
    RequestId + '","sessionId":"s1","toolCallId":"tc-' + RequestId +
    '","toolName":"' + Tool + '","arguments":{"input":"Hello"}' + Extra + '}}');
end;

function PermissionRequested(const RequestId, RequestJson, Extra: string): string;
begin
  Result := EventMsg('{"type":"permission.requested","data":{"requestId":"' +
    RequestId + '","permissionRequest":' + RequestJson +
    ',"agentMode":"interactive","permissionMode":"manual"' + Extra + '}}');
end;

const
  CreateRule = '"session.create":[{"result":{"sessionId":"s1"}}]';
  CustomTool = '{"kind":"custom-tool","toolCallId":"tc0","toolName":"encrypt_string",' +
    '"toolDescription":"Encrypts a string","args":{"input":"Hello"}}';

function NewClient: TCopilotClient;
var
  Options: TCopilotClientOptions;
begin
  Options := Default(TCopilotClientOptions);
  Options.CliPath := TestDir + 'fake_cli.js';
  Result := TCopilotClient.Create(Options);
  Result.Start;
end;

function SendPrompt(Session: TCopilotSession): Boolean;
var
  Options: TMessageOptions;
begin
  Options := Default(TMessageOptions);
  Options.Prompt := 'go';
  Session.Send(Options);
  Result := True;
end;

function ToolSchema: TJSONObject;
begin
  Result := JsonParse('{"type":"object","properties":{"input":{"type":"string",' +
    '"description":"String to encrypt"}},"required":["input"]}') as TJSONObject;
end;

{ Tests }

procedure TestJsonCompat;
var
  Value: TJSONValue;
  Copy: TJSONValue;
begin
  WriteLn('[TestJsonCompat]');
  Value := JsonParse('{"a":"x\u00e9\"y\n","b":[1,2.5,true,null],"c":{},"d":-7}');
  try
    Check(Value is TJSONObject, 'parses an object');
    Check(JsonStr(Value, 'a', '') = 'x' + #$00E9 + '"y'#10, 'decodes escapes');
    Check(JsonInt(Value, 'd', 0) = -7, 'reads integers');
    Check(JsonArr(Value, 'b').Count = 4, 'reads arrays');
    Copy := JsonClone(Value);
    try
      Check(Copy.ToJSON = Value.ToJSON, 'clones deeply');
    finally
      Copy.Free;
    end;
    Copy := JsonParse(Value.ToJSON);
    try
      Check(Copy.ToJSON = Value.ToJSON, 'serializes round trip');
    finally
      Copy.Free;
    end;
  finally
    Value.Free;
  end;
  Check(JsonParse('{"a":') = nil, 'rejects invalid JSON');
  Check(JsonQuote('a"b\'#1) = '"a\"b\\\u0001"', 'quotes strings');
end;

procedure TestGroupSessionParams;
var
  Flat, Grouped: TJSONObject;
begin
  WriteLn('[TestGroupSessionParams]');
  Flat := JsonParse('{"model":"m","requestPermission":true,"tools":[{"name":"t"}],' +
    '"extensionSources":{"plugins":false},"extensionPaths":[],"streaming":true}') as TJSONObject;
  Grouped := GroupSessionParams(Flat, False);
  try
    Check(At(Grouped.ToJSON, 'permissions.request') = 'true',
      'requestPermission moves to permissions.request');
    Check(At(Grouped.ToJSON, 'tools.definitions.0.name') = '"t"',
      'tools move to tools.definitions');
    Check(At(Grouped.ToJSON, 'extensionSources') = '{"plugins":false}',
      'extensionSources stays at the root');
    Check(At(Grouped.ToJSON, 'extensionPaths') = '[]',
      'an empty extensionPaths stays at the root');
  finally
    Grouped.Free;
    Flat.Free;
  end;
end;

procedure TestToolDispatch;
var
  Handlers: TTestHandlers;
  Client: TCopilotClient;
  Config: TSessionConfig;
  Session: TCopilotSession;
  Schema: TJSONObject;
  Create, Answer: string;
begin
  WriteLn('[TestToolDispatch]');
  SetScript('{' + CreateRule + ',' +
    '"session.send":[{"result":{"messageId":"m1"},"then":[' +
      ToolRequested('r1', 'encrypt_string', '') + ']}],' +
    '"session.tools.reportProgress":[{"error":{"code":-32601,' +
      '"message":"Unhandled method session.tools.reportProgress"}}],' +
    '"session.tools.handlePendingToolCall":[{"before":[' +
      EventMsg('{"type":"external_tool.completed","data":{"requestId":"r1"}}') +
      '],"result":{"success":true},"then":[' +
      EventMsg('{"type":"tool.execution_progress","data":{"toolCallId":"tc-r1",' +
        '"progressMessage":"encrypting"}}') + ',' +
      EventMsg('{"type":"assistant.message","id":"e2","timestamp":' +
        '"2026-11-25T22:00:01.000Z","occurredAt":"2026-11-25T22:00:00.000Z",' +
        '"data":{"content":"The encrypted string is: HELLO"}}') + ',' +
      IdleMsg + ']}]}');
  Handlers := TTestHandlers.Create;
  Schema := ToolSchema;
  Client := NewClient;
  try
    Config := Default(TSessionConfig);
    SetLength(Config.Tools, 1);
    Config.Tools[0] := DefineTool('encrypt_string', 'Encrypts a string', Schema,
      Handlers.Encrypt);
    Config.OnPermissionRequest := Handlers.Permission;
    Session := Client.CreateSession(Config);
    Session.On_(Handlers.Observe);
    SendPrompt(Session);
    Check(Handlers.Idle.WaitFor(20000) = wrSignaled,
      'the turn ends after the tool call is answered');
    // The handler returned: its retained invocation reports nothing.
    Handlers.SavedInvocation.ReportProgress('late');
    Check(WaitForRequests('session.tools.handlePendingToolCall', 1),
      'the tool call is answered');
  finally
    Client.Free;
  end;

  Create := RequestParams('session.create')[0];
  Check(At(Create, 'tools.definitions.0.hasHandler') = 'true',
    'tools with a handler are declared with hasHandler');
  Check(At(Create, 'tools.definitions.0.parameters.required') = '["input"]',
    'the tool schema is sent');
  Check(At(Create, 'permissions.request') = 'true',
    'a permission handler sends permissions.request');
  Answer := ParamsFor('session.tools.handlePendingToolCall', 'r1');
  Check((At(Answer, 'sessionId') = '"s1"') and (At(Answer, 'result') = '"HELLO"'),
    'handlePendingToolCall carries sessionId, requestId and the result');
  Check(Length(RequestParams('session.tools.reportProgress')) = 1,
    'progress is reported once (not after the handler returned)');
  Check(At(RequestParams('session.tools.reportProgress')[0], 'message') = '"encrypting"',
    'reportProgress carries the message');
  Check(At(RequestParams('session.tools.reportProgress')[0], 'requestId') = '"r1"',
    'reportProgress carries the external tool request id');
  Check(At(RequestParams('session.tools.reportProgress')[0], 'sessionId') = '"s1"',
    'reportProgress carries the sessionId');
  Check(Handlers.ToolArgs = '{"input":"Hello"}', 'the handler receives the arguments');
  Check((Handlers.SavedInvocation.RequestId = 'r1') and
    (Handlers.SavedInvocation.ToolCallId = 'tc-r1') and
    (Handlers.SavedInvocation.ToolName = 'encrypt_string'),
    'the handler receives its invocation');
  Check(Handlers.ProgressMessages = 'encrypting;',
    'tool.execution_progress exposes progressMessage');
  Check(Handlers.OccurredAt = '2026-11-25T22:00:00.000Z',
    'occurredAt is parsed into the event');
  Handlers.SavedInvocation := Default(TToolInvocation);
  Handlers.Free;
  Schema.Free;
end;

procedure TestToolErrorsAndOwnership;
var
  Handlers: TTestHandlers;
  Client: TCopilotClient;
  Config: TSessionConfig;
  Session: TCopilotSession;
  Answers: TArray<string>;
begin
  WriteLn('[TestToolErrorsAndOwnership]');
  SetScript('{' + CreateRule + ',' +
    '"session.send":[{"result":{"messageId":"m1"},"then":[' +
      ToolRequested('r2', 'fail_tool', '') + ',' +
      ToolRequested('r3', 'unknown_tool', '') + ',' +
      ToolRequested('r4', 'fail_tool', ',"hasHandler":false') + ',' +
      ToolRequested('r5', 'declared_only', '') + ']}],' +
    '"session.tools.handlePendingToolCall":[{"result":{"success":false},' +
      '"then":[' + IdleMsg + ']}]}');
  Handlers := TTestHandlers.Create;
  Client := NewClient;
  try
    Config := Default(TSessionConfig);
    SetLength(Config.Tools, 2);
    Config.Tools[0] := DefineSimpleTool('fail_tool', 'Fails', Handlers.Failing);
    Config.Tools[1] := DefineSimpleTool('declared_only', 'Answered elsewhere', nil);
    Config.OnPermissionRequest := Handlers.Permission;
    Session := Client.CreateSession(Config);
    Session.On_(Handlers.Observe);
    SendPrompt(Session);
    Check(Handlers.Idle.WaitFor(20000) = wrSignaled,
      'a success:false answer does not break the session');
    Sleep(500);
  finally
    Client.Free;
  end;
  Answers := RequestParams('session.tools.handlePendingToolCall');
  Check(Length(Answers) = 1,
    'unknown tools, hasHandler:false and tools without a handler are not answered');
  if Length(Answers) = 1 then
    Check((At(Answers[0], 'requestId') = '"r2"') and (At(Answers[0], 'error') = '"boom"')
      and (At(Answers[0], 'result') = ''),
      'a raising handler is answered with error');
  Check(At(RequestParams('session.create')[0], 'tools.definitions.1.hasHandler') = 'false',
    'tools without a handler are declared with hasHandler false');
  Handlers.Free;
end;

procedure TestPermissionDispatch;
var
  Handlers: TTestHandlers;
  Client: TCopilotClient;
  Config: TSessionConfig;
  Session: TCopilotSession;

  function KindOf(const RequestId: string): string;
  begin
    Result := At(ParamsFor('session.permissions.handlePendingPermissionRequest',
      RequestId), 'result.kind');
  end;

begin
  WriteLn('[TestPermissionDispatch]');
  SetScript('{' + CreateRule + ',' +
    '"session.send":[{"result":{"messageId":"m1"},"then":[' +
      PermissionRequested('q-approve', '{"kind":"read","toolCallId":"tc1",' +
        '"intention":"Read file","path":"/a.txt"}', '') + ',' +
      PermissionRequested('q-deny', CustomTool, '') + ',' +
      PermissionRequested('q-policy', '{"kind":"shell","fullCommandText":"rm -rf /"}', '') + ',' +
      PermissionRequested('q-session', CustomTool, ',"promptRequest":{"kind":"custom-tool"}') + ',' +
      PermissionRequested('q-reject', CustomTool, '') + ',' +
      PermissionRequested('q-none', CustomTool, '') + ',' +
      PermissionRequested('q-raise', CustomTool, '') + ',' +
      PermissionRequested('q-hook', CustomTool, ',"resolvedByHook":true') + ',' +
      IdleMsg + ']}],' +
    '"session.permissions.handlePendingPermissionRequest":[{"result":{"success":true}}]}');
  Handlers := TTestHandlers.Create;
  Client := NewClient;
  try
    Config := Default(TSessionConfig);
    Config.OnPermissionRequest := Handlers.Permission;
    Session := Client.CreateSession(Config);
    Session.On_(Handlers.Observe);
    SendPrompt(Session);
    Check(Handlers.Idle.WaitFor(20000) = wrSignaled, 'the turn ends');
    Check(WaitForRequests('session.permissions.handlePendingPermissionRequest', 6),
      'permission requests are answered');
    Sleep(500);
  finally
    Client.Free;
  end;
  Check(Length(RequestParams('session.permissions.handlePendingPermissionRequest')) = 6,
    'no answer for no-result or resolvedByHook');
  Check(KindOf('q-approve') = '"approve-once"', 'legacy pdApproved is sent as approve-once');
  Check(KindOf('q-deny') = '"reject"', 'legacy pdDeniedByUser is sent as reject');
  Check(KindOf('q-policy') = '"reject"', 'legacy pdDeniedByPolicy is sent as reject');
  Check(KindOf('q-session') = '"approve-for-session"', 'protocol 4 kinds are sent verbatim');
  Check(KindOf('q-reject') = '"reject"', 'pdReject is sent as reject');
  Check(At(ParamsFor('session.permissions.handlePendingPermissionRequest', 'q-reject'),
    'result.feedback') = '"not on a Friday"', 'reject carries its feedback');
  Check(KindOf('q-raise') = '"user-not-available"',
    'a raising handler is answered user-not-available');
  Check(At(ParamsFor('session.permissions.handlePendingPermissionRequest', 'q-approve'),
    'sessionId') = '"s1"', 'the answer carries the sessionId');
  Check((Handlers.LegacyResource = '/a.txt') and (Handlers.LegacyDescription = 'Read file'),
    'the handler receives the resource and description');
  Check(Pos('custom-tool;', Handlers.PermissionKinds) > 0,
    'the handler receives the wire kind');
  Handlers.Free;
end;

procedure TestElicitationAndCommands;
var
  Handlers: TTestHandlers;
  Client: TCopilotClient;
  Config: TSessionConfig;
  Session: TCopilotSession;

  function Elicitation(const RequestId, Message: string): string;
  begin
    Result := EventMsg('{"type":"elicitation.requested","data":{"requestId":"' +
      RequestId + '","message":"' + Message + '","requestedSchema":{"type":"object"},' +
      '"mode":"form"}}');
  end;

  function Command(const RequestId, Name: string): string;
  begin
    Result := EventMsg('{"type":"command.execute","data":{"requestId":"' + RequestId +
      '","command":"/' + Name + ' prod","commandName":"' + Name + '","args":"prod"}}');
  end;

begin
  WriteLn('[TestElicitationAndCommands]');
  SetScript('{' + CreateRule + ',' +
    '"session.send":[{"result":{"messageId":"m1"},"then":[' +
      Elicitation('el1', 'Your name?') + ',' + Elicitation('el2', 'fail') + ',' +
      Command('cmd1', 'deploy') + ',' + Command('cmd2', 'explode') + ',' +
      Command('cmd3', 'nope') + ',' + IdleMsg + ']}]}');
  Handlers := TTestHandlers.Create;
  Client := NewClient;
  try
    Config := Default(TSessionConfig);
    Config.OnElicitationRequest := Handlers.Elicit;
    SetLength(Config.Commands, 2);
    Config.Commands[0].Name := 'deploy';
    Config.Commands[0].Description := 'Deploy the app';
    Config.Commands[0].Handler := Handlers.Deploy;
    Config.Commands[1].Name := 'explode';
    Config.Commands[1].Description := 'Always fails';
    Config.Commands[1].Handler := Handlers.FailCommand;
    Session := Client.CreateSession(Config);
    Session.On_(Handlers.Observe);
    SendPrompt(Session);
    Check(Handlers.Idle.WaitFor(20000) = wrSignaled, 'the turn ends');
    Check(WaitForRequests('session.ui.handlePendingElicitation', 2) and
      WaitForRequests('session.commands.handlePendingCommand', 3),
      'elicitations and commands are answered');
  finally
    Client.Free;
  end;
  Check(At(RequestParams('session.create')[0], 'interaction.requestElicitation') = 'true',
    'an elicitation handler sends requestElicitation');
  Check(At(RequestParams('session.create')[0], 'interaction.commands') =
    '[{"name":"deploy","description":"Deploy the app"},' +
    '{"name":"explode","description":"Always fails"}]',
    'commands are declared as interaction.commands');
  Check((At(ParamsFor('session.ui.handlePendingElicitation', 'el1'), 'result.action') =
    '"accept"') and (At(ParamsFor('session.ui.handlePendingElicitation', 'el1'),
    'result.content') = '{"name":"Pascal"}'),
    'an elicitation is answered with action and content');
  Check(At(ParamsFor('session.ui.handlePendingElicitation', 'el2'), 'result.action') =
    '"cancel"', 'a raising elicitation handler is answered cancel');
  Check((ParamsFor('session.commands.handlePendingCommand', 'cmd1') <> '') and
    (At(ParamsFor('session.commands.handlePendingCommand', 'cmd1'), 'error') = ''),
    'a command handler success is answered without error');
  Check(At(ParamsFor('session.commands.handlePendingCommand', 'cmd2'), 'error') =
    '"deploy failed"', 'a raising command handler is answered with its error');
  Check(At(ParamsFor('session.commands.handlePendingCommand', 'cmd3'), 'error') =
    '"Unknown command: nope"', 'unknown commands are answered Unknown command');
  Check(Handlers.CommandNames = 'deploy(prod);', 'the command handler receives its context');
  Handlers.Free;
end;

procedure TestMcpAuth;
var
  Handlers: TTestHandlers;
  Client: TCopilotClient;
  Config: TSessionConfig;
  Resume: TResumeSessionConfig;
  Session: TCopilotSession;
  Interests: TArray<string>;

  function AuthRequired(const RequestId, Url: string): string;
  begin
    Result := EventMsg('{"type":"mcp.oauth_required","data":{"requestId":"' +
      RequestId + '","serverName":"docs","serverUrl":"' + Url +
      '","reason":"initial"}}');
  end;

begin
  WriteLn('[TestMcpAuth]');
  SetScript('{' + CreateRule + ',' +
    '"session.eventLog.registerInterest":[{"result":{"handle":"interest-1"}}],' +
    '"session.send":[{"result":{"messageId":"m1"},"then":[' +
      AuthRequired('oa1', 'https://mcp.example.com') + ',' +
      AuthRequired('oa2', 'https://other.example.com') + ',' + IdleMsg + ']}],' +
    '"session.mcp.oauth.handlePendingRequest":[{"result":{"success":true}}],' +
    '"session.resume":[{"result":{"sessionId":"s1"}}]}');
  Handlers := TTestHandlers.Create;
  Client := NewClient;
  try
    Config := Default(TSessionConfig);
    Config.OnMcpAuthRequest := Handlers.McpToken;
    Session := Client.CreateSession(Config);
    Session.On_(Handlers.Observe);
    SendPrompt(Session);
    Check(Handlers.Idle.WaitFor(20000) = wrSignaled, 'the turn ends');
    Check(WaitForRequests('session.mcp.oauth.handlePendingRequest', 2),
      'mcp.oauth_required requests are answered');
    Resume := Default(TResumeSessionConfig);
    Resume.SessionId := 's1';
    Client.ResumeSession(Resume);
  finally
    Client.Free;
  end;

  Check(At(RequestParams('session.create')[0], 'mcpAuthHandler') = '',
    'an MCP auth handler adds no session option');
  Interests := RequestParams('session.eventLog.registerInterest');
  Check((Length(Interests) = 1) and (At(Interests[0], 'sessionId') = '"s1"') and
    (At(Interests[0], 'eventType') = '"mcp.oauth_required"'),
    'an MCP auth handler registers interest in mcp.oauth_required (not on a ' +
    'resume without one)');
  Check((At(ParamsFor('session.mcp.oauth.handlePendingRequest', 'oa1'), 'sessionId') =
    '"s1"') and (At(ParamsFor('session.mcp.oauth.handlePendingRequest', 'oa1'),
    'result') = '{"kind":"token","accessToken":"tok-123"}'),
    'a token is answered with kind token');
  Check(At(ParamsFor('session.mcp.oauth.handlePendingRequest', 'oa2'), 'result') =
    '{"kind":"cancelled"}', 'no token is answered cancelled');
  Check((Pos('docs@https://mcp.example.com;', Handlers.McpServers) > 0) and
    (Pos('docs@https://other.example.com;', Handlers.McpServers) > 0),
    'the MCP auth handler receives the server name and URL');
  Handlers.Free;
end;

procedure TestHostPolicy;
var
  Handlers: TTestHandlers;
  Client: TCopilotClient;
  Config: TSessionConfig;
  Waited: Integer;
  PreCheck: string;
begin
  WriteLn('[TestHostPolicy]');
  PreCheck := '{"jsonrpc":"2.0","id":"%s","method":"hostPolicy.preCheck","params":' +
    '{"sessionId":"%s","requestId":"pr1","permissionRequest":' + CustomTool +
    ',"promptRequest":{},"policyRevision":7}}';
  SetScript('{' + CreateRule + ',' +
    '"session.permissions.getCapabilities":[{"result":{"assistedApproval":false,' +
      '"bypassPermissions":true,"hostPolicyPreCheck":true}}],' +
    '"session.permissions.configure":[{"result":{"success":true},"then":[' +
      Format(PreCheck, ['pc-1', 's1']) + ',' + Format(PreCheck, ['pc-2', 'other']) +
      ']}]}');
  Handlers := TTestHandlers.Create;
  Client := NewClient;
  try
    Config := Default(TSessionConfig);
    Config.HostPolicyPreCheck.PolicyRevision := 7;
    Config.HostPolicyPreCheck.OnRequest := Handlers.HostPolicy;
    Client.CreateSession(Config);
    Waited := 0;
    while ((ResponseTo('pc-1') = '') or (ResponseTo('pc-2') = '')) and (Waited < 15000) do
    begin
      Sleep(50);
      Inc(Waited, 50);
    end;
  finally
    Client.Free;
  end;
  Check(Length(RequestParams('session.permissions.getCapabilities')) = 1,
    'the capabilities are read after create');
  Check(At(RequestParams('session.permissions.configure')[0], 'hostPolicyPreCheck') =
    '{"enabled":true,"policyRevision":7}',
    'configure declares the pre-check with its revision');
  Check(At(RequestParams('session.create')[0], 'permissions.hostPolicyPreCheck') = '',
    'the pre-check is never sent in the session payload');
  Check(At(ResponseTo('pc-1'), 'result') = '{"decision":"approve","policyRevision":7}',
    'hostPolicy.preCheck is answered by the session handler');
  Check((At(ResponseTo('pc-2'), 'error.code') = '-32600') and
    (At(ResponseTo('pc-2'), 'error.message') = '"Host policy pre-check owner is unavailable"'),
    'unknown sessions get -32600 owner unavailable');
  Check(Handlers.HostPolicyRequestId = 'pr1', 'the handler receives the request');

  SetScript('{' + CreateRule + ',' +
    '"session.permissions.getCapabilities":[{"result":{"assistedApproval":true,' +
      '"bypassPermissions":true}}]}');
  Client := NewClient;
  try
    Client.CreateSession(Config);
  finally
    Client.Free;
  end;
  Check(Length(RequestParams('session.permissions.configure')) = 0,
    'configure is skipped without the hostPolicyPreCheck capability');
  Handlers.Free;
end;

procedure TestPayloadsAndServerRpcs;
var
  Client: TCopilotClient;
  Config: TSessionConfig;
  Resume: TResumeSessionConfig;
  Remote, Local: TMCPServerConfig;
  Commands: TArray<TSlashCommandInfo>;
  CatalogOptions: TCommandCatalogOptions;
  Create, ResumeParams: string;
  Waited: Integer;
begin
  WriteLn('[TestPayloadsAndServerRpcs]');
  SetScript('{' + CreateRule + ',' +
    '"commands.list":[{"result":{"commands":[{"name":"compact","description":"Compact",' +
      '"kind":"runtime","allowDuringAgentExecution":false,"aliases":["c"]}]},"then":[' +
      '{"jsonrpc":"2.0","id":"pc-3","method":"hostPolicy.preCheck","params":' +
      '{"sessionId":"s1","requestId":"pr3","permissionRequest":' + CustomTool +
      ',"promptRequest":{},"policyRevision":1}}]}],' +
    '"contextBoard.getConsolidationPrompt":[{"result":{"prompt":"Consolidate the board"}}],' +
    '"session.resume":[{"before":[' +
      EventMsg('{"type":"command.execute","data":{"requestId":"cmd-r",' +
        '"command":"/resumed","commandName":"resumed","args":""}}') +
      '],"result":{"sessionId":"s1"}}]}');
  Config := Default(TSessionConfig);
  Config.ExtensionSources.Plugins := obFalse;
  Config.ExtensionPathsSet := True;
  Config.MCPServers := TDictionary<string, TMCPServerConfig>.Create;
  Client := NewClient;
  try
    Remote := Default(TMCPServerConfig);
    Remote.ServerType := 'http';
    Remote.Url := 'https://example.com/mcp';
    Remote.DeferTools := McpDeferToolsNever;
    Config.MCPServers.Add('remote', Remote);
    Local := Default(TMCPServerConfig);
    Local.Command := 'server';
    SetLength(Local.Args, 1);
    Local.Args[0] := '--stdio';
    Local.DeferTools := McpDeferToolsAuto;
    Config.MCPServers.Add('local', Local);
    Client.CreateSession(Config);

    CatalogOptions := Default(TCommandCatalogOptions);
    CatalogOptions.IncludeUnavailable := obTrue;
    Commands := Client.ListCommands(CatalogOptions);
    Check((Length(Commands) = 1) and (Commands[0].Name = 'compact') and
      (Commands[0].Kind = 'runtime') and (Length(Commands[0].Aliases) = 1),
      'ListCommands decodes the command catalog');
    Check(Client.GetContextBoardConsolidationPrompt = 'Consolidate the board',
      'GetContextBoardConsolidationPrompt returns the prompt');

    Resume := Default(TResumeSessionConfig);
    Resume.SessionId := 's1';
    Resume.Options.ExtensionPathsSet := True;
    Resume.Options.ExtensionSources.User := obTrue;
    Client.ResumeSession(Resume);
    Waited := 0;
    while ((ResponseTo('pc-3') = '') or
      (ParamsFor('session.commands.handlePendingCommand', 'cmd-r') = '')) and
      (Waited < 15000) do
    begin
      Sleep(50);
      Inc(Waited, 50);
    end;
  finally
    Client.Free;
    Config.MCPServers.Free;
  end;

  Check(At(ParamsFor('session.commands.handlePendingCommand', 'cmd-r'), 'error') =
    '"Unknown command: resumed"',
    'a resumed session receives events sent before the session.resume answer');

  Check((At(ResponseTo('pc-3'), 'error.code') = '-32600') and
    (At(ResponseTo('pc-3'), 'error.message') = '"Host policy pre-check owner is unavailable"'),
    'a session without a pre-check handler answers -32600 owner unavailable');

  Create := RequestParams('session.create')[0];
  Check(At(Create, 'extensionSources') = '{"plugins":false}',
    'extensionSources is a root key with only the set members');
  Check(At(Create, 'extensionPaths') = '[]', 'an explicitly empty extensionPaths is sent');
  Check(At(Create, 'mcp.servers.remote.deferTools') = '"never"',
    'remote MCP servers carry deferTools');
  Check((At(Create, 'mcp.servers.local.deferTools') = '"auto"') and
    (At(Create, 'mcp.servers.local.command') = '"server"'),
    'local MCP servers carry deferTools');
  Check(At(Create, 'permissions') = '', 'no permission handler: permissions.request is not sent');
  Check(At(RequestParams('commands.list')[0], '') = '{"includeUnavailable":true}',
    'commands.list sends only the set options');
  Check(RequestParams('contextBoard.getConsolidationPrompt')[0] = '{}',
    'contextBoard.getConsolidationPrompt sends {}');
  ResumeParams := RequestParams('session.resume')[0];
  Check((At(ResumeParams, 'extensionPaths') = '[]') and
    (At(ResumeParams, 'extensionSources') = '{"user":true}'),
    'session.resume sends the extension options');
end;

begin
  TestDir := IncludeTrailingPathDelimiter(GetCurrentDir);
  WriteLn('=== Copilot Delphi SDK protocol tests ===');
  try
    TestJsonCompat;
    TestGroupSessionParams;
    TestToolDispatch;
    TestToolErrorsAndOwnership;
    TestPermissionDispatch;
    TestElicitationAndCommands;
    TestMcpAuth;
    TestHostPolicy;
    TestPayloadsAndServerRpcs;
  except
    on E: Exception do
    begin
      Inc(Failed);
      WriteLn('  FAIL: unexpected exception ', E.ClassName, ': ', E.Message);
    end;
  end;
  if FileExists(ScriptPath) then
    DeleteFile(ScriptPath);
  if FileExists(LogPath) then
    DeleteFile(LogPath);
  WriteLn;
  WriteLn('=== Results: ', Passed, ' passed, ', Failed, ' failed ===');
  if Failed > 0 then
    Halt(1);
end.
