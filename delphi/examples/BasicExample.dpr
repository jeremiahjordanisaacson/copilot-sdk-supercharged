{---------------------------------------------------------------------------------------------
 Copyright (c) Microsoft Corporation. All rights reserved.
 --------------------------------------------------------------------------------------------}

program BasicExample;

{$APPTYPE CONSOLE}

uses
  System.SysUtils, System.SyncObjs, System.JSON,
  Copilot.Client, Copilot.Session, Copilot.Types, Copilot.DefineTool;

var
  Client: TCopilotClient;
  Session: TCopilotSession;
  Config: TSessionConfig;
  MsgOpts: TMessageOptions;
  TimeTool: TTool;
  TurnEnded: TEvent;
begin
  TurnEnded := TEvent.Create(nil, True, False, '');
  try
    // Define a simple tool
    TimeTool := DefineTool(
      'get_current_time',
      'Returns the current date and time',
      nil,
      function(const Args: TJSONObject;
        const Inv: TToolInvocation): TToolResultObject
      begin
        Result := ToolSuccess(FormatDateTime('yyyy-mm-dd hh:nn:ss', Now));
      end
    );

    // Create and start client
    Client := TCopilotClient.Create;
    try
      Client.Start;
      WriteLn('Client started, protocol OK.');

      // Configure session
      Config := Default(TSessionConfig);
      Config.Streaming := True;
      Config.Tools := [TimeTool];
      // Custom tools run only when a permission handler approves them.
      Config.OnPermissionRequest :=
        function(const Req: TPermissionRequest): TPermissionResult
        begin
          WriteLn('Permission requested: ', Req.Kind, ' - ', Req.Description);
          Result := Default(TPermissionResult);
          Result.Decision := pdApproveOnce;
        end;

      // Create session
      Session := Client.CreateSession(Config);
      WriteLn('Session created: ', Session.SessionId);

      // Subscribe to events before sending; the turn ends with session.idle
      Session.On_(
        procedure(const Event: TSessionEvent)
        begin
          if Event.EventType = 'assistant.message_delta' then
            Write(Event.Data.GetValue<string>('deltaContent', ''))
          else if Event.EventType = 'assistant.message' then
            WriteLn
          else if Event.EventType = 'session.idle' then
          begin
            WriteLn('[Session idle]');
            TurnEnded.SetEvent;
          end;
        end
      );

      // Send a message; the tool call and its permission prompt are
      // answered while the turn runs
      MsgOpts := Default(TMessageOptions);
      MsgOpts.Prompt := 'What is the current time? Use the get_current_time tool.';
      Session.Send(MsgOpts);
      if TurnEnded.WaitFor(120000) <> wrSignaled then
        WriteLn('Timed out waiting for the response.');

      // Clean up session
      Session.Disconnect;
      WriteLn('Session disconnected.');

    finally
      Client.Stop;
      Client.Free;
    end;

    WriteLn('Done.');
  except
    on E: Exception do
      WriteLn('Error: ', E.Message);
  end;
  TurnEnded.Free;
end.
