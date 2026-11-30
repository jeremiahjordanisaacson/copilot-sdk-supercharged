--  ---------------------------------------------------------------------------
--  Copyright (c) Microsoft Corporation. All rights reserved.
--  ---------------------------------------------------------------------------

with Ada.Strings.Unbounded;  use Ada.Strings.Unbounded;
with Ada.Strings.Fixed;
with Ada.Strings.Hash;
with Ada.Calendar;           use Ada.Calendar;
with Ada.Containers.Indefinite_Hashed_Sets;
with Ada.Containers.Vectors;
with Ada.Exceptions;
with Copilot.Types;          use Copilot.Types;
with Copilot.JSON_RPC;       use Copilot.JSON_RPC;
with Copilot.Wire;           use Copilot.Wire;
with Copilot.Callbacks;

package body Copilot.Session is

   type Connection_Access is access all RPC_Connection;

   --  External tool requests (requestId) whose handler is running and whose
   --  answer is not yet claimed.  external_tool.completed for such a
   --  request removes it, so its result is never sent.
   package String_Sets is new Ada.Containers.Indefinite_Hashed_Sets
     (Element_Type        => String,
      Hash                => Ada.Strings.Hash,
      Equivalent_Elements => "=");

   Pending_Tools : String_Sets.Set;

   --  Tool handlers running now, innermost last.  Report_Progress only
   --  sends progress for these calls.
   type Active_Call is record
      Conn       : Connection_Access;
      Invocation : Tool_Invocation;
   end record;

   package Active_Call_Vectors is new Ada.Containers.Vectors
     (Index_Type   => Positive,
      Element_Type => Active_Call);

   Active_Calls : Active_Call_Vectors.Vector;

   --  The connection a session reads from, for the event dispatcher.
   function Connection_Of (Self : Copilot_Session) return Connection_Access is
     (Self.Conn.all'Unrestricted_Access);

   --  Non-empty description of an exception (its message, else its name).
   function Error_Text (E : Ada.Exceptions.Exception_Occurrence) return String
   is
      Message : constant String := Ada.Exceptions.Exception_Message (E);
   begin
      if Message'Length > 0 then
         return Message;
      end if;
      return Ada.Exceptions.Exception_Name (E);
   end Error_Text;

   --  -------------------------------------------------------------------
   --  Internal JSON helpers
   --  -------------------------------------------------------------------

   --  session.send parameters for Options.
   function Send_Params
     (Self    : Copilot_Session;
      Options : Message_Options) return String
   is
      Params : Unbounded_String :=
        To_Unbounded_String
          ("{""sessionId"":" & Quote (To_String (Self.Sid))
           & ",""prompt"":" & Quote (To_String (Options.Prompt)));
   begin
      if Length (Options.Agent_Mode) > 0 then
         Append (Params, ",""agentMode"":"
                       & Quote (To_String (Options.Agent_Mode)));
      end if;
      if Length (Options.Display_Prompt) > 0 then
         Append (Params, ",""displayPrompt"":"
                       & Quote (To_String (Options.Display_Prompt)));
      end if;
      if Length (Options.Request_Headers_Json) > 0 then
         Append (Params, ",""requestHeaders"":"
                       & To_String (Options.Request_Headers_Json));
      end if;
      --  Message source (MessageSource): "user", "system" or "agent-<id>".
      if Length (Options.Source) > 0 then
         Append (Params, ",""source"":" & Quote (To_String (Options.Source)));
      end if;
      if Length (Options.Client_Turn_Id) > 0 then
         Append (Params, ",""clientTurnId"":"
                       & Quote (To_String (Options.Client_Turn_Id)));
      end if;
      --  Structured output (responseSchema) => responseFormat json_schema.
      if Length (Options.Response_Schema_Json) > 0 then
         Append (Params, ",""responseFormat"":{""type"":""json_schema"","
                       & """jsonSchema"":{""name"":""response"","
                       & """strict"":true,""schema"":"
                       & To_String (Options.Response_Schema_Json) & "}}");
      end if;
      Append (Params, "}");
      return To_String (Params);
   end Send_Params;

   function Session_Params (Self : Copilot_Session) return String is
   begin
      return "{""sessionId"":" & Quote (To_String (Self.Sid)) & "}";
   end Session_Params;

   --  Params_Json (a JSON object) with sessionId added as its first member.
   function With_Session_Id (Session_Id : String; Params_Json : String)
     return String
   is
      Head  : constant String := "{""sessionId"":" & Quote (Session_Id);
      First : constant Natural := Ada.Strings.Fixed.Index (Params_Json, "{");
   begin
      if First = 0 then
         return Head & "}";
      end if;
      declare
         Rest : constant String :=
           Ada.Strings.Fixed.Trim
             (Params_Json (First + 1 .. Params_Json'Last), Ada.Strings.Left);
      begin
         if Rest'Length = 0 or else Rest (Rest'First) = '}' then
            return Head & "}";
         end if;
         return Head & "," & Rest;
      end;
   end With_Session_Id;

   function U (S : String) return UString renames To_Unbounded_String;

   --  Typed envelope of a session event object.
   function To_Event (Session_Id : String; Event_Json : String)
     return Session_Event
   is
      Data : constant String := Member (Event_Json, "data");
   begin
      return (Id          => U (String_Member (Event_Json, "id")),
              Timestamp   => U (String_Member (Event_Json, "timestamp")),
              Parent_Id   => U (String_Member (Event_Json, "parentId")),
              Agent_Id    => U (String_Member (Event_Json, "agentId")),
              Ephemeral   => Bool_Member (Event_Json, "ephemeral"),
              Event_Type  => U (String_Member (Event_Json, "type")),
              Session_Id  => U (Session_Id),
              Content     => U (String_Member (Data, "content")),
              Raw_Json    => U (Event_Json),
              Occurred_At => U (String_Member (Event_Json, "occurredAt")));
   end To_Event;

   --  Send a session RPC that answers a broadcast request; the result
   --  (including {"success":false} when another client answered first) is
   --  not inspected.
   procedure Answer
     (Conn   : Connection_Access;
      Method : String;
      Params : String)
   is
      Ignore : constant String := Send_Request (Conn.all, Method, Params);
   begin
      null;
   end Answer;

   function Still_Attached (Conn : Connection_Access; Session_Id : String)
     return Boolean is
     (not Is_Closed (Conn.all)
      and then Copilot.Callbacks.Is_Registered (Session_Id));

   --  -------------------------------------------------------------------
   --  SDK protocol 4 broadcast requests (session events answered with
   --  session RPCs)
   --  -------------------------------------------------------------------

   procedure Remove_Active_Call (Session_Id : String; Request_Id : String) is
   begin
      for I in reverse Active_Calls.First_Index .. Active_Calls.Last_Index loop
         if To_String (Active_Calls.Element (I).Invocation.Request_Id)
              = Request_Id
           and then To_String (Active_Calls.Element (I).Invocation.Session_Id)
                      = Session_Id
         then
            Active_Calls.Delete (I);
            return;
         end if;
      end loop;
   end Remove_Active_Call;

   --  external_tool.requested: run the session's handler for the tool and
   --  answer with session.tools.handlePendingToolCall.
   procedure Run_Tool
     (Conn       : Connection_Access;
      Session_Id : String;
      Data       : String;
      Handlers   : Copilot.Callbacks.Event_Handlers)
   is
      Request_Id : constant String := String_Member (Data, "requestId");
      Tool_Name  : constant String := String_Member (Data, "toolName");
      Args_Raw   : constant String := Member (Data, "arguments");
      Args       : constant String :=
        (if Args_Raw'Length > 0 then Args_Raw else "{}");
      Binding    : Tool_Handler_Binding;
      Found      : Boolean := False;
   begin
      --  Another connection may own the tool: never answer for it.
      if Member (Data, "hasHandler") = "false" or else Request_Id'Length = 0
      then
         return;
      end if;
      for Candidate of Handlers.Tools loop
         if To_String (Candidate.Name) = Tool_Name
           and then (Candidate.Handler /= null
                     or else Candidate.Invocation_Handler /= null)
         then
            Binding := Candidate;
            Found := True;
         end if;
      end loop;
      if not Found or else Pending_Tools.Contains (Request_Id) then
         return;
      end if;
      Pending_Tools.Insert (Request_Id);

      declare
         Invocation : constant Tool_Invocation :=
           (Session_Id        => U (Session_Id),
            Tool_Call_Id      => U (String_Member (Data, "toolCallId")),
            Tool_Name         => U (Tool_Name),
            Arguments_Json    => U (Args),
            Request_Id        => U (Request_Id),
            Working_Directory => U (String_Member (Data, "workingDirectory")),
            Traceparent       => U (String_Member (Data, "traceparent")),
            Tracestate        => U (String_Member (Data, "tracestate")));
         Result     : Unbounded_String;
         Failure    : Unbounded_String;
         Failed     : Boolean := False;
         Params     : constant String :=
           "{""sessionId"":" & Quote (Session_Id)
           & ",""requestId"":" & Quote (Request_Id);
      begin
         Active_Calls.Append
           (Active_Call'(Conn => Conn, Invocation => Invocation));
         begin
            if Binding.Invocation_Handler /= null then
               Result := U (Binding.Invocation_Handler.all (Args, Invocation));
            else
               Result := U (Binding.Handler.all (Args));
            end if;
         exception
            when E : others =>
               Failed := True;
               Failure := U (Error_Text (E));
         end;
         --  The handler may keep its invocation: stop its progress reports.
         Remove_Active_Call (Session_Id, Request_Id);

         --  Claim the request before answering: external_tool.completed can
         --  arrive before the answer's response.  A request completed while
         --  the handler ran is no longer ours to answer.
         if not Pending_Tools.Contains (Request_Id) then
            return;
         end if;
         Pending_Tools.Delete (Request_Id);
         if not Still_Attached (Conn, Session_Id) then
            return;
         end if;

         if not Failed then
            begin
               Answer (Conn, "session.tools.handlePendingToolCall",
                       Params & ",""result"":" & Quote (To_String (Result))
                       & "}");
               return;
            exception
               when E : Protocol_Error =>
                  --  The result never reached the runtime, which still waits
                  --  for the call: answer it with the delivery failure.
                  Failure := U (Error_Text (E));
            end;
            begin
               Answer (Conn, "session.tools.handlePendingToolCall",
                       Params & ",""error"":" & Quote (To_String (Failure))
                       & "}");
            exception
               when Protocol_Error =>
                  null;
            end;
            return;
         end if;

         --  Handler errors are initial replies too: retry delivery once.
         for Attempt in 1 .. 2 loop
            begin
               Answer (Conn, "session.tools.handlePendingToolCall",
                       Params & ",""error"":" & Quote (To_String (Failure))
                       & "}");
               return;
            exception
               when E : Protocol_Error =>
                  exit when Attempt = 2 or else Is_Closed (Conn.all);
                  Failure := U (Error_Text (E));
            end;
         end loop;
      end;
   end Run_Tool;

   --  Coarse legacy kind of a protocol 4 permission request kind.
   function Legacy_Kind (Kind : String) return Permission_Kind is
     (if Kind = "read" then Read
      elsif Kind = "write" or else Kind = "memory" then Write
      elsif Kind = "shell" or else Kind = "custom-tool" or else Kind = "mcp"
        or else Kind = "hook"
      then Execute
      elsif Kind = "url" then Network
      else Admin);

   function Permission_Kind_Text (Kind : Permission_Decision_Kind)
     return String is
     (case Kind is
         when Approve_Once         => "approve-once",
         when Approve_For_Session  => "approve-for-session",
         when Approve_For_Location => "approve-for-location",
         when Reject               => "reject",
         when User_Not_Available   => "user-not-available",
         when No_Result            => "no-result");

   --  permission.requested: ask the session's permission handler and answer
   --  with session.permissions.handlePendingPermissionRequest.
   procedure Run_Permission
     (Conn       : Connection_Access;
      Session_Id : String;
      Data       : String;
      Handlers   : Copilot.Callbacks.Event_Handlers)
   is
      Request_Id : constant String := String_Member (Data, "requestId");
      Request    : constant String := Member (Data, "permissionRequest");
      Kind       : constant String := String_Member (Request, "kind");
      Decision   : Permission_Decision;

      --  The resource the legacy Permission_Request names.
      function Resource return String is
         Path : constant String := String_Member (Request, "path");
         File : constant String := String_Member (Request, "fileName");
         Cmd  : constant String := String_Member (Request, "fullCommandText");
         Url  : constant String := String_Member (Request, "url");
      begin
         if Path'Length > 0 then
            return Path;
         elsif File'Length > 0 then
            return File;
         elsif Cmd'Length > 0 then
            return Cmd;
         elsif Url'Length > 0 then
            return Url;
         end if;
         return String_Member (Request, "toolName");
      end Resource;

      procedure Send_Decision (D : Permission_Decision) is
         Result : Unbounded_String :=
           U ("{""kind"":" & Quote (Permission_Kind_Text (D.Kind)));
      begin
         if D.Kind = Reject and then Length (D.Feedback) > 0 then
            Append (Result, ",""feedback"":" & Quote (To_String (D.Feedback)));
         end if;
         Append (Result, "}");
         Answer (Conn, "session.permissions.handlePendingPermissionRequest",
                 "{""sessionId"":" & Quote (Session_Id)
                 & ",""requestId"":" & Quote (Request_Id)
                 & ",""result"":" & To_String (Result) & "}");
      end Send_Decision;
   begin
      --  Already resolved by a permissionRequest hook: no client action.
      if Bool_Member (Data, "resolvedByHook")
        or else Request_Id'Length = 0
        or else (Handlers.Permission = null
                 and then Handlers.Permission_Decision = null)
      then
         return;
      end if;

      begin
         if Handlers.Permission_Decision /= null then
            Decision := Handlers.Permission_Decision.all
              ((Session_Id                        => U (Session_Id),
                Request_Id                        => U (Request_Id),
                Kind                              => U (Kind),
                Tool_Call_Id                      =>
                  U (String_Member (Request, "toolCallId")),
                Tool_Name                         =>
                  U (String_Member (Request, "toolName")),
                Request_Json                      => U (Request),
                Prompt_Request_Json               =>
                  U (Member (Data, "promptRequest")),
                Agent_Mode                        =>
                  U (String_Member (Data, "agentMode")),
                Permission_Mode                   =>
                  U (String_Member (Data, "permissionMode")),
                Owner_Session_Id                  =>
                  U (String_Member (Data, "ownerSessionId")),
                Assisted_Approval_Assessment_Json =>
                  U (Member (Data, "assistedApprovalAssessment")),
                Program_Tool_Call_Id              =>
                  U (String_Member (Data, "programToolCallId"))));
         else
            declare
               Legacy : constant Permission_Result :=
                 Handlers.Permission.all
                   ((Kind       => Legacy_Kind (Kind),
                     Resource   => U (Resource),
                     Session_Id => U (Session_Id)));
            begin
               --  Legacy denial kinds fail the tool on protocol 4 runtimes,
               --  so every denial is sent as "reject".
               Decision :=
                 (Kind     => (if Legacy.Kind = Approved then Approve_Once
                               else Reject),
                  Feedback => Null_UString);
            end;
         end if;
      exception
         when others =>
            Decision := (Kind => User_Not_Available, Feedback => Null_UString);
      end;

      if Decision.Kind = No_Result or else not Still_Attached (Conn, Session_Id)
      then
         return;
      end if;
      begin
         Send_Decision (Decision);
      exception
         when Protocol_Error =>
            if Decision.Kind /= User_Not_Available then
               begin
                  Send_Decision
                    ((Kind => User_Not_Available, Feedback => Null_UString));
               exception
                  when Protocol_Error =>
                     null;
               end;
            end if;
      end;
   end Run_Permission;

   --  elicitation.requested: ask the session's elicitation handler and
   --  answer with session.ui.handlePendingElicitation ("cancel" when the
   --  handler fails).
   procedure Run_Elicitation
     (Conn       : Connection_Access;
      Session_Id : String;
      Data       : String;
      Handlers   : Copilot.Callbacks.Event_Handlers)
   is
      Request_Id : constant String := String_Member (Data, "requestId");
      Params     : constant String :=
        "{""sessionId"":" & Quote (Session_Id)
        & ",""requestId"":" & Quote (Request_Id) & ",""result"":";
   begin
      if Handlers.Elicitation = null or else Request_Id'Length = 0 then
         return;
      end if;
      declare
         Reply  : constant Elicitation_Result :=
           Handlers.Elicitation.all
             ((Session_Id            => U (Session_Id),
               Request_Id            => U (Request_Id),
               Message               => U (String_Member (Data, "message")),
               Requested_Schema_Json => U (Member (Data, "requestedSchema")),
               Mode                  => U (String_Member (Data, "mode")),
               Elicitation_Source    =>
                 U (String_Member (Data, "elicitationSource")),
               Url                   => U (String_Member (Data, "url")),
               Meta_Json             => U (Member (Data, "_meta"))));
         Result : Unbounded_String :=
           U ("{""action"":"
              & (case Reply.Action is
                    when Elicitation_Accept  => """accept""",
                    when Elicitation_Decline => """decline""",
                    when Elicitation_Cancel  => """cancel"""));
      begin
         if Length (Reply.Content_Json) > 0 then
            Append (Result, ",""content"":" & To_String (Reply.Content_Json));
         end if;
         if Length (Reply.Meta_Json) > 0 then
            Append (Result, ",""_meta"":" & To_String (Reply.Meta_Json));
         end if;
         Append (Result, "}");
         if Still_Attached (Conn, Session_Id) then
            Answer (Conn, "session.ui.handlePendingElicitation",
                    Params & To_String (Result) & "}");
         end if;
      end;
   exception
      when others =>
         --  Cancel so the request does not hang.
         begin
            if Still_Attached (Conn, Session_Id) then
               Answer (Conn, "session.ui.handlePendingElicitation",
                       Params & "{""action"":""cancel""}}");
            end if;
         exception
            when Protocol_Error =>
               null;
         end;
   end Run_Elicitation;

   --  command.execute: run the session's command handler and answer with
   --  session.commands.handlePendingCommand.
   procedure Run_Command
     (Conn       : Connection_Access;
      Session_Id : String;
      Data       : String;
      Handlers   : Copilot.Callbacks.Event_Handlers)
   is
      Request_Id   : constant String := String_Member (Data, "requestId");
      Command_Name : constant String := String_Member (Data, "commandName");
      Params       : constant String :=
        "{""sessionId"":" & Quote (Session_Id)
        & ",""requestId"":" & Quote (Request_Id);
      Handler      : Command_Handler := null;
      Failure      : Unbounded_String;
   begin
      if Request_Id'Length = 0 then
         return;
      end if;
      for Binding of Handlers.Commands loop
         if To_String (Binding.Name) = Command_Name then
            Handler := Binding.Handler;
         end if;
      end loop;

      if Handler = null then
         Failure := U ("Unknown command: " & Command_Name);
      else
         begin
            Handler.all
              ((Session_Id   => U (Session_Id),
                Command      => U (String_Member (Data, "command")),
                Command_Name => U (Command_Name),
                Args         => U (String_Member (Data, "args"))));
         exception
            when E : others =>
               Failure := U (Error_Text (E));
         end;
      end if;

      if not Still_Attached (Conn, Session_Id) then
         return;
      end if;
      if Length (Failure) = 0 then
         Answer (Conn, "session.commands.handlePendingCommand", Params & "}");
      else
         Answer (Conn, "session.commands.handlePendingCommand",
                 Params & ",""error"":" & Quote (To_String (Failure)) & "}");
      end if;
   exception
      when Protocol_Error =>
         null;
   end Run_Command;

   --  mcp.oauth_required: ask the session's MCP auth handler for a token and
   --  answer with session.mcp.oauth.handlePendingRequest.
   procedure Run_Mcp_Auth
     (Conn       : Connection_Access;
      Session_Id : String;
      Data       : String;
      Handlers   : Copilot.Callbacks.Event_Handlers)
   is
      Request_Id : constant String := String_Member (Data, "requestId");
      Params     : constant String :=
        "{""sessionId"":" & Quote (Session_Id)
        & ",""requestId"":" & Quote (Request_Id) & ",""result"":";
      Result     : Unbounded_String := U ("{""kind"":""cancelled""}");
   begin
      if Handlers.Mcp_Auth = null or else Request_Id'Length = 0 then
         return;
      end if;
      begin
         declare
            Token : constant String :=
              Handlers.Mcp_Auth.all
                (Session_Id, String_Member (Data, "serverUrl"));
         begin
            if Token'Length > 0 then
               Result := U ("{""kind"":""token"",""accessToken"":"
                            & Quote (Token) & "}");
            end if;
         end;
      exception
         when others =>
            null;
      end;
      if Still_Attached (Conn, Session_Id) then
         Answer (Conn, "session.mcp.oauth.handlePendingRequest",
                 Params & To_String (Result) & "}");
      end if;
   exception
      when Protocol_Error =>
         null;
   end Run_Mcp_Auth;

   --  Handle one session event read from Conn: notify the session's
   --  observer, then answer the broadcast requests this client owns.
   procedure Dispatch_Event
     (Conn       : Connection_Access;
      Session_Id : String;
      Event_Json : String)
   is
      Kind : constant String := String_Member (Event_Json, "type");
      Data : constant String := Member (Event_Json, "data");
   begin
      if not Copilot.Callbacks.Is_Registered (Session_Id) then
         return;
      end if;
      declare
         Handlers : constant Copilot.Callbacks.Event_Handlers :=
           Copilot.Callbacks.Handlers_Of (Session_Id);
      begin
         if Handlers.Observer /= null then
            begin
               Handlers.Observer.all (To_Event (Session_Id, Event_Json));
            exception
               when others =>
                  null;
            end;
            if not Copilot.Callbacks.Is_Registered (Session_Id) then
               return;
            end if;
         end if;

         if Kind = "external_tool.requested" then
            Run_Tool (Conn, Session_Id, Data, Handlers);
         elsif Kind = "external_tool.completed" then
            declare
               Request_Id : constant String :=
                 String_Member (Data, "requestId");
            begin
               --  Completed elsewhere while still running: do not answer.
               if Pending_Tools.Contains (Request_Id) then
                  Pending_Tools.Delete (Request_Id);
               end if;
            end;
         elsif Kind = "permission.requested" then
            Run_Permission (Conn, Session_Id, Data, Handlers);
         elsif Kind = "elicitation.requested" then
            Run_Elicitation (Conn, Session_Id, Data, Handlers);
         elsif Kind = "command.execute" then
            Run_Command (Conn, Session_Id, Data, Handlers);
         elsif Kind = "mcp.oauth_required" then
            Run_Mcp_Auth (Conn, Session_Id, Data, Handlers);
         end if;
      end;
   end Dispatch_Event;

   --  -------------------------------------------------------------------
   --  Public API
   --  -------------------------------------------------------------------

   function Create_Internal
     (Conn         : access RPC_Connection;
      Sid          : String;
      Ws_Path      : String;
      Trace_Prov   : Trace_Context_Provider := null;
      Token_Reg_Id : String := "") return Copilot_Session
   is
   begin
      return (Conn              => Conn,
              Sid               => To_Unbounded_String (Sid),
              Ws_Path           => To_Unbounded_String (Ws_Path),
              Active            => True,
              Perm_Handler      => null,
              Input_Handler     => null,
              Exit_Plan_Handler => null,
              Trace_Provider    => Trace_Prov,
              Token_Reg_Id      => To_Unbounded_String (Token_Reg_Id));
   end Create_Internal;

   procedure Send
     (Self    : in out Copilot_Session;
      Options : Message_Options)
   is
      Ignore : constant String :=
        Send_Request (Self.Conn.all, "session.send", Send_Params (Self, Options));
   begin
      null;
   end Send;

   function Send_And_Wait
     (Self    : in out Copilot_Session;
      Options : Message_Options;
      Timeout : Duration := 60.0) return Session_Event
   is
      Deadline : constant Time := Clock + Timeout;
      Evt      : Session_Event;
   begin
      Send (Self, Options);
      Evt.Session_Id := Self.Sid;
      Evt.Event_Type := +"assistant.message";

      --  Collect events until the session becomes idle.  Server-to-client
      --  requests (hooks, token providers, ...) are answered meanwhile, and
      --  every session event is dispatched (observers, custom tools,
      --  permissions, elicitation, commands) for the session it belongs to.
      loop
         declare
            Note   : constant String := Read_Notification (Self.Conn.all);
            Params : constant String := Member (Note, "params");
            Event  : constant String := Member (Params, "event");
            Sid    : constant String := String_Member (Params, "sessionId");
            Kind   : constant String := String_Member (Event, "type");
         begin
            if String_Member (Note, "method") = "session.event" then
               Dispatch_Event (Connection_Of (Self), Sid, Event);
            end if;
            if String_Member (Note, "method") = "session.event"
              and then Sid = To_String (Self.Sid)
            then
               if Kind = "assistant.message" then
                  Evt := To_Event (Sid, Event);
               elsif Kind = "session.idle" then
                  return Evt;
               elsif Kind = "session.error" then
                  raise Session_Error
                    with String_Member (Member (Event, "data"), "message");
               end if;
            end if;
         end;
         if Clock > Deadline then
            raise Timeout_Error with "Send_And_Wait timed out";
         end if;
      end loop;
   end Send_And_Wait;

   function Get_Messages
     (Self : Copilot_Session) return Event_List
   is
      Dummy : Event_List;
   begin
      --  Placeholder: would issue session/getMessages RPC.
      return Dummy;
   end Get_Messages;

   procedure Abort_Turn (Self : in out Copilot_Session) is
      Ignore : constant String :=
        Send_Request (Self.Conn.all, "session.abort", Session_Params (Self));
   begin
      null;
   end Abort_Turn;

   procedure Destroy (Self : in out Copilot_Session) is
   begin
      if Self.Active then
         Detach (Self);
      end if;
   end Destroy;

   procedure Switch_Auto_Tier
     (Self : in out Copilot_Session;
      Tier : String)
   is
      Ignore : constant String :=
        Send_Request
          (Self.Conn.all, "session.model.switchAutoTier",
           "{""sessionId"":" & Quote (To_String (Self.Sid))
           & ",""autoTier"":" & Quote (Tier) & "}");
   begin
      null;
   end Switch_Auto_Tier;

   procedure Detach (Self : in out Copilot_Session) is
      Ignore : constant String :=
        Send_Request (Self.Conn.all, "session.detach", Session_Params (Self));
   begin
      Self.Active := False;
      Copilot.Callbacks.Unregister_Session (To_String (Self.Sid));
      if Length (Self.Token_Reg_Id) > 0 then
         Copilot.Callbacks.Unregister_Token_Provider
           (To_String (Self.Token_Reg_Id));
      end if;
   end Detach;

   function Recheck_Policy_Helper
     (Self : in out Copilot_Session) return String
   is
      Resp : constant String :=
        Send_Request
          (Self.Conn.all, "session.managedSettings.recheckPolicyHelper",
           Session_Params (Self));
   begin
      return Member (Resp, "result");
   end Recheck_Policy_Helper;

   function Set_Permission_Mode
     (Self : in out Copilot_Session;
      Mode : String) return Permission_Mode_Result
   is
      Resp   : constant String :=
        Send_Request
          (Self.Conn.all, "session.permissions.setMode",
           "{""sessionId"":" & Quote (To_String (Self.Sid))
           & ",""mode"":" & Quote (Mode) & "}");
      Result : constant String := Member (Resp, "result");
   begin
      return (Success => Bool_Member (Result, "success"),
              Mode    => To_Unbounded_String (String_Member (Result, "mode")),
              Reason  => To_Unbounded_String (String_Member (Result, "reason")));
   end Set_Permission_Mode;

   function Shell_Output (Event : Session_Event) return Shell_Output_Event_Data
   is
      Data : constant String := Member (To_String (Event.Raw_Json), "data");
   begin
      return (Tool_Call_Id => To_Unbounded_String
                                (String_Member (Data, "toolCallId")),
              Text         => To_Unbounded_String (String_Member (Data, "text")),
              Sequence     => Natural_Member (Data, "sequence"),
              Stream       => To_Unbounded_String
                                (String_Member (Data, "stream")));
   end Shell_Output;

   function Tool_Progress (Event : Session_Event) return Tool_Progress_Event_Data
   is
      Data : constant String := Member (To_String (Event.Raw_Json), "data");
   begin
      return (Tool_Call_Id     => U (String_Member (Data, "toolCallId")),
              Progress_Message => U (String_Member (Data, "progressMessage")));
   end Tool_Progress;

   procedure Report_Progress (Invocation : Tool_Invocation; Message : String)
   is
      Session_Id : constant String := To_String (Invocation.Session_Id);
      Request_Id : constant String := To_String (Invocation.Request_Id);
      Conn       : Connection_Access := null;
   begin
      for Call of Active_Calls loop
         if To_String (Call.Invocation.Request_Id) = Request_Id
           and then To_String (Call.Invocation.Session_Id) = Session_Id
         then
            Conn := Call.Conn;
         end if;
      end loop;
      if Request_Id'Length = 0
        or else Conn = null
        or else not Still_Attached (Conn, Session_Id)
      then
         return;
      end if;
      Answer (Conn, "session.tools.reportProgress",
              "{""sessionId"":" & Quote (Session_Id)
              & ",""requestId"":" & Quote (Request_Id)
              & ",""message"":" & Quote (Message) & "}");
   exception
      when others =>
         --  Progress is best effort and never fails the tool call.
         null;
   end Report_Progress;

   procedure Report_Progress (Message : String) is
   begin
      if not Active_Calls.Is_Empty then
         Report_Progress (Active_Calls.Last_Element.Invocation, Message);
      end if;
   end Report_Progress;

   function Current_Tool_Invocation return Tool_Invocation is
   begin
      if Active_Calls.Is_Empty then
         return (others => <>);
      end if;
      return Active_Calls.Last_Element.Invocation;
   end Current_Tool_Invocation;

   function Get_Permission_Capabilities
     (Self : in out Copilot_Session) return Permissions_Capabilities
   is
      Resp   : constant String :=
        Send_Request
          (Self.Conn.all, "session.permissions.getCapabilities",
           Session_Params (Self));
      Result : constant String := Member (Resp, "result");
      Check  : constant String := Member (Result, "hostPolicyPreCheck");
   begin
      return (Assisted_Approval     => Bool_Member (Result, "assistedApproval"),
              Bypass_Permissions    => Bool_Member (Result, "bypassPermissions"),
              Host_Policy_Pre_Check =>
                (if Check = "true" then Yes
                 elsif Check = "false" then No
                 else Unset));
   end Get_Permission_Capabilities;

   function Configure_Permissions
     (Self        : in out Copilot_Session;
      Params_Json : String) return Boolean
   is
      Resp : constant String :=
        Send_Request
          (Self.Conn.all, "session.permissions.configure",
           With_Session_Id (To_String (Self.Sid), Params_Json));
   begin
      return Bool_Member (Member (Resp, "result"), "success");
   end Configure_Permissions;

   procedure Configure_Host_Policy_Pre_Check
     (Self    : in out Copilot_Session;
      Options : Host_Policy_Pre_Check_Options)
   is
      Revision : constant String :=
        Long_Long_Integer'Image (Options.Policy_Revision);
   begin
      if Options.On_Request = null then
         return;
      end if;
      Copilot.Callbacks.Set_Host_Policy_Handler
        (To_String (Self.Sid), Options.On_Request);
      if Get_Permission_Capabilities (Self).Host_Policy_Pre_Check = Yes then
         declare
            Ignore : constant Boolean :=
              Configure_Permissions
                (Self,
                 "{""hostPolicyPreCheck"":{""enabled"":true,"
                 & """policyRevision"":"
                 & Revision (Revision'First + 1 .. Revision'Last) & "}}");
         begin
            null;
         end;
      end if;
   end Configure_Host_Policy_Pre_Check;

   function Register_Event_Interest
     (Self       : in out Copilot_Session;
      Event_Type : String) return String
   is
      Resp : constant String :=
        Send_Request
          (Self.Conn.all, "session.eventLog.registerInterest",
           With_Session_Id
             (To_String (Self.Sid),
              "{""eventType"":" & Quote (Event_Type) & "}"));
   begin
      return String_Member (Member (Resp, "result"), "handle");
   end Register_Event_Interest;

   procedure Register_Tool
     (Self    : in out Copilot_Session;
      Name    : String;
      Handler : Tool_Handler) is
   begin
      Copilot.Callbacks.Set_Tool_Handler
        (To_String (Self.Sid), Name, Handler, null);
   end Register_Tool;

   procedure Register_Tool_With_Invocation
     (Self    : in out Copilot_Session;
      Name    : String;
      Handler : Tool_Invocation_Handler) is
   begin
      Copilot.Callbacks.Set_Tool_Handler
        (To_String (Self.Sid), Name, null, Handler);
   end Register_Tool_With_Invocation;

   procedure Register_Permission_Handler
     (Self    : in out Copilot_Session;
      Handler : Permission_Handler)
   is
   begin
      Self.Perm_Handler := Handler;
      Copilot.Callbacks.Set_Permission_Handler (To_String (Self.Sid), Handler);
   end Register_Permission_Handler;

   procedure Register_Permission_Decision_Handler
     (Self    : in out Copilot_Session;
      Handler : Permission_Decision_Handler) is
   begin
      Self.Perm_Handler := null;
      Copilot.Callbacks.Set_Permission_Decision_Handler
        (To_String (Self.Sid), Handler);
   end Register_Permission_Decision_Handler;

   procedure Register_Elicitation_Handler
     (Self    : in out Copilot_Session;
      Handler : Elicitation_Handler) is
   begin
      Copilot.Callbacks.Set_Elicitation_Handler (To_String (Self.Sid), Handler);
   end Register_Elicitation_Handler;

   procedure Register_Command
     (Self    : in out Copilot_Session;
      Name    : String;
      Handler : Command_Handler) is
   begin
      Copilot.Callbacks.Set_Command_Handler
        (To_String (Self.Sid), Name, Handler);
   end Register_Command;

   procedure Register_Event_Handler
     (Self    : in out Copilot_Session;
      Handler : Session_Event_Handler) is
   begin
      Copilot.Callbacks.Set_Event_Observer (To_String (Self.Sid), Handler);
   end Register_Event_Handler;

   procedure Register_User_Input_Handler
     (Self    : in out Copilot_Session;
      Handler : User_Input_Handler)
   is
   begin
      Self.Input_Handler := Handler;
      Copilot.Callbacks.Set_User_Input_Handler (To_String (Self.Sid), Handler);
   end Register_User_Input_Handler;

   procedure Register_Exit_Plan_Mode_Handler
     (Self    : in out Copilot_Session;
      Handler : Exit_Plan_Mode_Handler)
   is
   begin
      Self.Exit_Plan_Handler := Handler;
      Copilot.Callbacks.Set_Exit_Plan_Mode_Handler
        (To_String (Self.Sid), Handler);
   end Register_Exit_Plan_Mode_Handler;

   function Session_Id (Self : Copilot_Session) return String is
   begin
      return To_String (Self.Sid);
   end Session_Id;

   function Workspace_Path (Self : Copilot_Session) return String is
   begin
      return To_String (Self.Ws_Path);
   end Workspace_Path;

   function Is_Active (Self : Copilot_Session) return Boolean is
   begin
      return Self.Active;
   end Is_Active;

end Copilot.Session;
