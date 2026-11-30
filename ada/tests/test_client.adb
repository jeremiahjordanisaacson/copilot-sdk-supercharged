--  ---------------------------------------------------------------------------
--  test_client.adb -- Unit tests for the Copilot Ada SDK.
--
--  Run:
--    gnatmake test_client.adb -I../src -aI../src
--    ./test_client
--
--  The tests exercise the public API without a running CLI.  Event-path
--  dispatch is tested over a scripted transport: the frames the "CLI" sends
--  are read from a file and the frames the SDK writes go to another file.
--  Client-level payload tests spawn replay_cli.js (a fake CLI) with node;
--  they are skipped when node is not on PATH.
--  ---------------------------------------------------------------------------

with Ada.Text_IO;            use Ada.Text_IO;
with Ada.Strings.Unbounded;  use Ada.Strings.Unbounded;
with Ada.Strings.Fixed;
with Ada.Command_Line;
with Ada.Containers.Indefinite_Vectors;
with Ada.Directories;
with Ada.Environment_Variables;
with GNAT.OS_Lib;

with Copilot.Types;          use Copilot.Types;
with Copilot.Client;         use Copilot.Client;
with Copilot.Session;        use Copilot.Session;
with Copilot.Tools;          use Copilot.Tools;
with Copilot.Version;
with Copilot.JSON_RPC;       use Copilot.JSON_RPC;
with Copilot.Wire;
with Copilot.Callbacks;
with Test_Handlers;

procedure Test_Client is

   Pass_Count : Natural := 0;
   Fail_Count : Natural := 0;

   procedure Assert (Cond : Boolean; Label : String) is
   begin
      if Cond then
         Pass_Count := Pass_Count + 1;
         Put_Line ("  PASS: " & Label);
      else
         Fail_Count := Fail_Count + 1;
         Put_Line ("  FAIL: " & Label);
      end if;
   end Assert;

   --  ---------------------------------------------------------------
   --  Test: default client options
   --  ---------------------------------------------------------------
   procedure Test_Default_Options is
      Opts : constant Client_Options := Default_Options;
   begin
      Put_Line ("[Test_Default_Options]");
      Assert (Opts.Use_Stdio, "Use_Stdio defaults to True");
      Assert (Opts.Auto_Start, "Auto_Start defaults to True");
      Assert (Opts.Auto_Restart, "Auto_Restart defaults to True");
      Assert (Opts.Port = 0, "Port defaults to 0");
      Assert (Opts.Log = Info, "Log defaults to Info");
      Assert (Opts.Session_Idle_Timeout_Seconds = 0,
              "Session idle timeout defaults to 0");
      Assert (Length (Opts.CLI_Path) = 0, "CLI_Path defaults to empty");
      Assert (Length (Opts.Github_Token) = 0,
              "Github_Token defaults to empty");
   end Test_Default_Options;

   --  ---------------------------------------------------------------
   --  Test: client creation and initial state
   --  ---------------------------------------------------------------
   procedure Test_Client_Create is
      C : constant Copilot_Client := Create;
   begin
      Put_Line ("[Test_Client_Create]");
      Assert (Get_State (C) = Disconnected,
              "New client is Disconnected");
      Assert (not Is_Connected (C),
              "New client Is_Connected returns False");
   end Test_Client_Create;

   --  ---------------------------------------------------------------
   --  Test: default session config
   --  ---------------------------------------------------------------
   procedure Test_Default_Session_Config is
      Cfg : constant Session_Config := Default_Session_Config;
   begin
      Put_Line ("[Test_Default_Session_Config]");
      Assert (Cfg.Streaming, "Streaming defaults to True");
      Assert (Length (Cfg.System_Prompt) = 0,
              "System_Prompt defaults to empty");
      Assert (Length (Cfg.Model) = 0, "Model defaults to empty");
      Assert (Cfg.Session_Idle_Timeout = 0,
              "Session_Idle_Timeout defaults to 0");
   end Test_Default_Session_Config;

   --  ---------------------------------------------------------------
   --  Test: version constants
   --  ---------------------------------------------------------------
   procedure Test_Version is
   begin
      Put_Line ("[Test_Version]");
      Assert (Copilot.Version.SDK_Version = "3.1.1",
              "SDK_Version is 3.1.1");
      Assert (Copilot.Version.Protocol_Version = 4,
              "Protocol_Version is 4");
      Assert (Copilot.Version.Min_Protocol = 4
                and then Copilot.Version.Max_Protocol = 4,
              "Handshake accepts exactly protocol 4");
   end Test_Version;

   --  ---------------------------------------------------------------
   --  Test: flat session payloads become SDK protocol 4 groups
   --  ---------------------------------------------------------------
   procedure Test_Group_Session_Params is
      use Copilot.Wire;
      Grouped : constant String :=
        Group_Session_Params
          ("{""model"":""m"",""streaming"":true,""requestPermission"":true,"
           & """tools"":[{""name"":""t""}],""hooks"":true,"
           & """disableResume"":true,""custom"":1}",
           Is_Resume => True);
      Legacy  : constant String :=
        Group_Session_Params
          ("{""model"":""m"",""provider"":{""type"":""openai"","
           & """baseUrl"":""http://x"",""maxOutputTokens"":100}}",
           Is_Resume => False);
   begin
      Put_Line ("[Test_Group_Session_Params]");
      Assert (String_Member (Grouped, "model") = "m", "model stays at the root");
      Assert (Bool_Member (Grouped, "suppressResumeEvent"),
              "disableResume becomes suppressResumeEvent");
      Assert (Bool_Member (Member (Grouped, "events"), "streaming"),
              "streaming moves to events.streaming");
      Assert (Bool_Member (Member (Grouped, "permissions"), "request"),
              "requestPermission moves to permissions.request");
      Assert (Member (Member (Grouped, "tools"), "definitions")
                = "[{""name"":""t""}]",
              "tools moves to tools.definitions");
      Assert (Bool_Member (Member (Grouped, "hooks"), "hasHandlers"),
              "hooks becomes hooks.hasHandlers");
      Assert (Member (Grouped, "custom") = "1", "unknown keys stay at the root");
      Assert (Member (Grouped, "streaming") = "", "flat keys are removed");
      Assert (String_Member (Member (Legacy, "inference"), "defaultProvider")
                = "default",
              "legacy provider becomes the default named provider");
      Assert (Member (Member (Legacy, "github"), "capi")
                = "{""enabled"":false}",
              "legacy provider disables CAPI models");
      Assert (Member (Member (Legacy, "inference"), "models")
                = "[{""provider"":""default"",""id"":""m"","
                  & """maxOutputTokens"":100}]",
              "legacy model limits move to inference.models");
   end Test_Group_Session_Params;

   --  ---------------------------------------------------------------
   --  Test: tool definition helpers
   --  ---------------------------------------------------------------
   procedure Test_Tool_Helpers is
      P  : Tool_Parameter;
      TD : Tool_Definition;
   begin
      Put_Line ("[Test_Tool_Helpers]");

      P := String_Param ("city", "City name");
      Assert (To_String (P.Name) = "city",
              "String_Param name is 'city'");
      Assert (P.Required, "String_Param is required");
      Assert (To_String (P.Param_Type) = "string",
              "String_Param type is 'string'");

      P := Integer_Param ("count", "Number of items");
      Assert (To_String (P.Param_Type) = "integer",
              "Integer_Param type is 'integer'");

      P := Boolean_Param ("verbose", "Enable verbose output");
      Assert (To_String (P.Param_Type) = "boolean",
              "Boolean_Param type is 'boolean'");

      P := Optional_String_Param ("units", "Temperature units");
      Assert (not P.Required,
              "Optional_String_Param is not required");

      TD := Define_Tool ("get_weather", "Get weather info");
      Assert (To_String (TD.Name) = "get_weather",
              "Define_Tool name is 'get_weather'");
      Assert (To_String (TD.Description) = "Get weather info",
              "Define_Tool description matches");
   end Test_Tool_Helpers;

   --  ---------------------------------------------------------------
   --  Test: tool JSON serialization
   --  ---------------------------------------------------------------
   procedure Test_Tools_To_Json is
      Defs : Tool_List;
      Params : Param_List;
      Json : Unbounded_String;
   begin
      Put_Line ("[Test_Tools_To_Json]");

      Params.Append (String_Param ("city", "City name"));
      Defs.Append (Define_Tool ("get_weather", "Get weather", Params));

      declare
         S : constant String := Tools_To_Json (Defs);
      begin
         Assert (S'Length > 0, "Tools_To_Json produces non-empty output");
         Assert (S (S'First) = '[', "JSON starts with '['");
         Assert (S (S'Last) = ']', "JSON ends with ']'");
      end;
   end Test_Tools_To_Json;

   --  ---------------------------------------------------------------
   --  Test: type conversions
   --  ---------------------------------------------------------------
   procedure Test_Type_Conversions is
   begin
      Put_Line ("[Test_Type_Conversions]");
      Assert ((-( +"hello")) = "hello",
              "UString round-trip works");
      Assert (To_String (Null_UString) = "",
              "Null_UString is empty string");
   end Test_Type_Conversions;

   --  ---------------------------------------------------------------
   --  Test: connection state enumeration
   --  ---------------------------------------------------------------
   procedure Test_Connection_States is
   begin
      Put_Line ("[Test_Connection_States]");
      Assert (Connection_State'First = Disconnected,
              "First state is Disconnected");
      Assert (Connection_State'Last = Stopped,
              "Last state is Stopped");
   end Test_Connection_States;

   --  ---------------------------------------------------------------
   --  Test: RPC connection initial state
   --  ---------------------------------------------------------------
   procedure Test_RPC_Initial is
      C : RPC_Connection;
   begin
      Put_Line ("[Test_RPC_Initial]");
      Assert (Is_Closed (C), "Default RPC_Connection is closed");
   end Test_RPC_Initial;

   --  ---------------------------------------------------------------
   --  Test: exception types exist
   --  ---------------------------------------------------------------
   procedure Test_Exceptions is
   begin
      Put_Line ("[Test_Exceptions]");
      --  Simply verify that the exceptions can be named.
      begin
         raise Session_Error;
      exception
         when Copilot_Error | Connection_Error | Protocol_Error
            | Timeout_Error | Tool_Error | Authentication_Error =>
            Assert (False, "All exception types are accessible");
         when Session_Error =>
            Assert (True, "All exception types are accessible");
      end;
   end Test_Exceptions;

   --  ---------------------------------------------------------------
   --  Scripted transport helpers
   --  ---------------------------------------------------------------

   CRLF        : constant String := ASCII.CR & ASCII.LF;
   Script_File : constant String := "ada_test_script.bin";
   Output_File : constant String := "ada_test_output.bin";
   Replay_File : constant String := "ada_test_replay.bin";
   Log_File    : constant String := "ada_test_log.bin";

   package Frame_Vectors is new Ada.Containers.Indefinite_Vectors
     (Index_Type => Positive, Element_Type => String);
   use type Ada.Containers.Count_Type;

   function Img (N : Integer) return String is
      S : constant String := Integer'Image (N);
   begin
      return (if S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);
   end Img;

   function Frame (Json : String) return String is
     ("Content-Length:" & Natural'Image (Json'Length) & CRLF & CRLF & Json);

   function Response (Id : Positive; Result_Json : String) return String is
     (Frame ("{""jsonrpc"":""2.0"",""id"":" & Img (Id)
             & ",""result"":" & Result_Json & "}"));

   function Error_Response
     (Id : Positive; Code : Integer; Message : String) return String is
     (Frame ("{""jsonrpc"":""2.0"",""id"":" & Img (Id)
             & ",""error"":{""code"":" & Img (Code) & ",""message"":"""
             & Message & """}}"));

   function Event_Note (Sid : String; Event_Json : String) return String is
     (Frame ("{""jsonrpc"":""2.0"",""method"":""session.event"","
             & """params"":{""sessionId"":""" & Sid & """,""event"":"
             & Event_Json & "}}"));

   function Idle (Sid : String) return String is
     (Event_Note (Sid, "{""type"":""session.idle"",""data"":{}}"));

   procedure Write_File (Name : String; Content : String) is
      use GNAT.OS_Lib;
      FD     : constant File_Descriptor := Create_File (Name, Binary);
      Ignore : Integer;
   begin
      if Content'Length > 0 then
         Ignore := Write (FD, Content'Address, Content'Length);
      end if;
      Close (FD);
   end Write_File;

   function Read_File (Name : String) return String is
      use GNAT.OS_Lib;
      FD : constant File_Descriptor := Open_Read (Name, Binary);
   begin
      if FD = Invalid_FD then
         return "";
      end if;
      declare
         Len : constant Natural := Natural (File_Length (FD));
         Buf : String (1 .. Len);
         N   : Integer := 0;
      begin
         if Len > 0 then
            N := Read (FD, Buf'Address, Len);
         end if;
         Close (FD);
         return Buf (1 .. Natural'Max (N, 0));
      end;
   end Read_File;

   --  The JSON bodies of the Content-Length framed messages in Data.
   function Frames_Of (Data : String) return Frame_Vectors.Vector is
      use Ada.Strings.Fixed;
      Result : Frame_Vectors.Vector;
      From   : Positive := Data'First;
   begin
      while From <= Data'Last loop
         declare
            Pos : constant Natural := Index (Data, "Content-Length:", From);
         begin
            exit when Pos = 0;
            declare
               Stop  : constant Natural := Index (Data, CRLF & CRLF, Pos);
               Len   : constant Natural :=
                 Natural'Value (Data (Pos + 15 .. Stop - 1));
               Start : constant Positive := Stop + 4;
            begin
               exit when Start + Len - 1 > Data'Last;
               Result.Append (Data (Start .. Start + Len - 1));
               From := Start + Len;
            end;
         end;
      end loop;
      return Result;
   end Frames_Of;

   function Method_Of (Msg : String) return String is
     (Copilot.Wire.String_Member (Msg, "method"));

   function Params_Of (Msg : String) return String is
     (Copilot.Wire.Member (Msg, "params"));

   function Param (Msg : String; Key : String) return String is
     (Copilot.Wire.String_Member (Params_Of (Msg), Key));

   --  Send_And_Wait on session Sid over a transport that replays Script.
   --  Frames receives what the SDK wrote (session.send first).
   procedure Run_Script
     (Sid    : String;
      Script : String;
      Frames : out Frame_Vectors.Vector;
      Event  : out Session_Event;
      Failed : out Boolean) is
   begin
      Write_File (Script_File, Script);
      Failed := False;
      declare
         Conn : aliased RPC_Connection :=
           Copilot.JSON_RPC.Create
             (GNAT.OS_Lib.Open_Read (Script_File, GNAT.OS_Lib.Binary),
              GNAT.OS_Lib.Create_File (Output_File, GNAT.OS_Lib.Binary));
         Sess : Copilot_Session := Create_Internal (Conn'Access, Sid, "");
         Opts : Message_Options;
      begin
         Set_Server_Request_Handler (Conn, Copilot.Callbacks.Dispatch'Access);
         Opts.Prompt := To_Unbounded_String ("go");
         begin
            Event := Send_And_Wait (Sess, Opts, 30.0);
         exception
            when others =>
               Failed := True;
         end;
         Close (Conn);
      end;
      Frames := Frames_Of (Read_File (Output_File));
   end Run_Script;

   function Tool_Requested
     (Sid, Request_Id, Tool : String; Extra : String := "") return String is
     (Event_Note
        (Sid,
         "{""type"":""external_tool.requested"",""data"":{""requestId"":"""
         & Request_Id & """,""sessionId"":""" & Sid
         & """,""toolCallId"":""tc-" & Request_Id & """,""toolName"":"""
         & Tool & """,""arguments"":{""input"":""Hello""}" & Extra & "}}"));

   --  ---------------------------------------------------------------
   --  Test: external_tool.requested -> handler -> handlePendingToolCall
   --  ---------------------------------------------------------------
   procedure Test_Tool_Dispatch is
      Sid    : constant String := "s-tool";
      Cfg    : Session_Config := Default_Session_Config;
      Frames : Frame_Vectors.Vector;
      Evt    : Session_Event;
      Failed : Boolean;
   begin
      Put_Line ("[Test_Tool_Dispatch]");
      Test_Handlers.Reset;
      Cfg.Tool_Handlers.Append
        (Tool_Handler_Binding'
           (Name               => To_Unbounded_String ("encrypt_string"),
            Handler            => null,
            Invocation_Handler => Test_Handlers.Encrypt'Access));
      Copilot.Callbacks.Register_Session_Config (Sid, Cfg);
      Copilot.Callbacks.Set_Event_Observer
        (Sid, Test_Handlers.Observe'Access);

      Run_Script
        (Sid,
         Response (1, "{""messageId"":""m1""}")
         & Tool_Requested (Sid, "r1", "encrypt_string")
         --  CLI 1.0.113 has no session.tools.reportProgress.
         & Error_Response
             (2, -32601, "Unhandled method session.tools.reportProgress")
         --  external_tool.completed arrives before the answer's response.
         & Event_Note (Sid, "{""type"":""external_tool.completed"","
                       & """data"":{""requestId"":""r1""}}")
         & Response (3, "{""success"":true}")
         & Event_Note (Sid, "{""type"":""assistant.message"","
                       & """data"":{""content"":""The encrypted string is: "
                       & "HELLO""}}")
         & Idle (Sid),
         Frames, Evt, Failed);

      Assert (not Failed, "Send_And_Wait completes after the tool call");
      Assert (Frames.Length = 3,
              "send, progress and answer are written; progress reported "
              & "after the handler returned sends nothing");
      if Frames.Length = 3 then
         Assert (Method_Of (Frames (2)) = "session.tools.reportProgress"
                   and then Param (Frames (2), "sessionId") = Sid
                   and then Param (Frames (2), "requestId") = "r1"
                   and then Param (Frames (2), "message") = "encrypting",
                 "Report_Progress sends sessionId, requestId and message");
         Assert (Method_Of (Frames (3))
                   = "session.tools.handlePendingToolCall"
                   and then Param (Frames (3), "sessionId") = Sid
                   and then Param (Frames (3), "requestId") = "r1"
                   and then Param (Frames (3), "result") = "HELLO",
                 "result answered with handlePendingToolCall");
      end if;
      Assert (To_String (Test_Handlers.Tool_Args) = "{""input"":""Hello""}",
              "handler receives the arguments");
      Assert (To_String (Test_Handlers.Saved_Invocation.Tool_Call_Id)
                = "tc-r1"
                and then To_String (Test_Handlers.Saved_Invocation.Request_Id)
                         = "r1"
                and then To_String (Test_Handlers.Saved_Invocation.Tool_Name)
                         = "encrypt_string",
              "handler receives its invocation");
      Assert (To_String (Evt.Content) = "The encrypted string is: HELLO",
              "Send_And_Wait returns the final assistant message");
      Copilot.Callbacks.Unregister_Session (Sid);
   end Test_Tool_Dispatch;

   --  ---------------------------------------------------------------
   --  Test: failing handlers, tools owned elsewhere, legacy handlers
   --  ---------------------------------------------------------------
   procedure Test_Tool_Errors_And_Ownership is
      Sid    : constant String := "s-tool2";
      Frames : Frame_Vectors.Vector;
      Evt    : Session_Event;
      Failed : Boolean;
   begin
      Put_Line ("[Test_Tool_Errors_And_Ownership]");
      Test_Handlers.Reset;
      Copilot.Callbacks.Register_Session_Config (Sid, Default_Session_Config);
      Copilot.Callbacks.Set_Tool_Handler
        (Sid, "fail_tool", Test_Handlers.Failing_Tool'Access, null);
      Copilot.Callbacks.Set_Tool_Handler
        (Sid, "plain_tool", Test_Handlers.Plain_Tool'Access, null);

      Run_Script
        (Sid,
         Response (1, "{""messageId"":""m1""}")
         & Tool_Requested (Sid, "r2", "fail_tool")
         & Tool_Requested (Sid, "r3", "unknown_tool")
         & Tool_Requested (Sid, "r4", "fail_tool", ",""hasHandler"":false")
         --  Another client answered first: not an error.
         & Response (2, "{""success"":false}")
         & Tool_Requested (Sid, "r5", "plain_tool")
         & Response (3, "{}")
         & Response (4, "{""success"":true}")
         & Idle (Sid),
         Frames, Evt, Failed);

      Assert (not Failed, "success:false answers are not raised");
      Assert (Frames.Length = 4,
              "unknown tools and hasHandler:false are not answered");
      if Frames.Length = 4 then
         Assert (Method_Of (Frames (2)) = "session.tools.handlePendingToolCall"
                   and then Param (Frames (2), "requestId") = "r2"
                   and then Param (Frames (2), "error") = "boom"
                   and then Copilot.Wire.Member
                              (Params_Of (Frames (2)), "result") = "",
                 "a raising handler is answered with error");
         Assert (Method_Of (Frames (3)) = "session.tools.reportProgress"
                   and then Param (Frames (3), "requestId") = "r5"
                   and then Param (Frames (3), "message") = "working",
                 "Report_Progress (Message) reports for the current call");
         Assert (Param (Frames (4), "requestId") = "r5"
                   and then Param (Frames (4), "result") = "plain",
                 "legacy Tool_Handler result is answered");
      end if;
      Assert (To_String (Test_Handlers.Saved_Invocation.Request_Id) = "r5",
              "Current_Tool_Invocation names the running call");
      Assert (To_String (Current_Tool_Invocation.Request_Id) = "",
              "no current invocation outside handlers");
      Copilot.Callbacks.Unregister_Session (Sid);
   end Test_Tool_Errors_And_Ownership;

   function Permission_Requested
     (Sid, Request_Id, Request_Json : String; Extra : String := "")
      return String is
     (Event_Note
        (Sid,
         "{""type"":""permission.requested"",""data"":{""requestId"":"""
         & Request_Id & """,""permissionRequest"":" & Request_Json
         & ",""agentMode"":""interactive"",""permissionMode"":""manual"""
         & Extra & "}}"));

   Custom_Tool_Request : constant String :=
     "{""kind"":""custom-tool"",""toolCallId"":""tc0"","
     & """toolName"":""encrypt_string"",""toolDescription"":""Encrypts"","
     & """args"":{""input"":""Hello""}}";

   --  ---------------------------------------------------------------
   --  Test: permission.requested -> handlePendingPermissionRequest
   --  ---------------------------------------------------------------
   procedure Test_Permission_Dispatch is
      Main   : constant String := "p-approve";
      Frames : Frame_Vectors.Vector;
      Evt    : Session_Event;
      Failed : Boolean;

      procedure Register (Sid : String; Legacy : Permission_Handler;
                          Decide : Permission_Decision_Handler) is
         Cfg : Session_Config := Default_Session_Config;
      begin
         Cfg.On_Permission_Request := Legacy;
         Cfg.On_Permission_Decision := Decide;
         Copilot.Callbacks.Register_Session_Config (Sid, Cfg);
      end Register;

      function Kind_Of (Msg : String) return String is
        (Copilot.Wire.String_Member
           (Copilot.Wire.Member (Params_Of (Msg), "result"), "kind"));
   begin
      Put_Line ("[Test_Permission_Dispatch]");
      Test_Handlers.Reset;
      Register (Main, Test_Handlers.Legacy_Approve'Access, null);
      Register ("p-deny", Test_Handlers.Legacy_Deny'Access, null);
      Register ("p-policy", Test_Handlers.Legacy_Policy_Deny'Access, null);
      Register ("p-session", null, Test_Handlers.Decide_For_Session'Access);
      Register ("p-reject", null, Test_Handlers.Decide_Reject'Access);
      Register ("p-none", null, Test_Handlers.Decide_No_Result'Access);
      Register ("p-raise", null, Test_Handlers.Decide_Raise'Access);
      Register ("p-hook", Test_Handlers.Legacy_Approve'Access, null);
      Register ("p-nohandler", null, null);

      Run_Script
        (Main,
         Response (1, "{""messageId"":""m1""}")
         & Permission_Requested
             (Main, "q1",
              "{""kind"":""read"",""toolCallId"":""tc1"",""path"":""/a.txt""}")
         & Response (2, "{""success"":true}")
         & Permission_Requested ("p-deny", "q2", Custom_Tool_Request)
         & Response (3, "{""success"":true}")
         & Permission_Requested
             ("p-policy", "q3",
              "{""kind"":""shell"",""fullCommandText"":""rm -rf /""}")
         & Response (4, "{""success"":false}")
         & Permission_Requested
             ("p-session", "q4", Custom_Tool_Request,
              ",""promptRequest"":{""kind"":""custom-tool""},"
              & """ownerSessionId"":""p-session""")
         & Response (5, "{""success"":true}")
         & Permission_Requested ("p-reject", "q5", Custom_Tool_Request)
         & Response (6, "{""success"":true}")
         & Permission_Requested ("p-none", "q6", Custom_Tool_Request)
         & Permission_Requested ("p-raise", "q7", Custom_Tool_Request)
         & Response (7, "{""success"":true}")
         & Permission_Requested
             ("p-hook", "q8", Custom_Tool_Request, ",""resolvedByHook"":true")
         & Permission_Requested ("p-nohandler", "q9", Custom_Tool_Request)
         & Permission_Requested ("p-unowned", "q10", Custom_Tool_Request)
         & Idle (Main),
         Frames, Evt, Failed);

      Assert (not Failed, "permission requests do not fail Send_And_Wait");
      Assert (Frames.Length = 7,
              "no answer for no-result, resolvedByHook, no handler or "
              & "sessions of other clients");
      if Frames.Length = 7 then
         Assert (Method_Of (Frames (2))
                   = "session.permissions.handlePendingPermissionRequest"
                   and then Param (Frames (2), "sessionId") = Main
                   and then Param (Frames (2), "requestId") = "q1"
                   and then Kind_Of (Frames (2)) = "approve-once",
                 "legacy Approved is sent as approve-once");
         Assert (Param (Frames (3), "sessionId") = "p-deny"
                   and then Kind_Of (Frames (3)) = "reject",
                 "legacy Denied_By_User is sent as reject");
         Assert (Kind_Of (Frames (4)) = "reject",
                 "legacy Denied_By_Policy is sent as reject");
         Assert (Kind_Of (Frames (5)) = "approve-for-session",
                 "decision handler kinds are sent verbatim");
         Assert (Kind_Of (Frames (6)) = "reject"
                   and then Copilot.Wire.String_Member
                              (Copilot.Wire.Member
                                 (Params_Of (Frames (6)), "result"),
                               "feedback") = "not on a Friday",
                 "reject carries its feedback");
         Assert (Param (Frames (7), "requestId") = "q7"
                   and then Kind_Of (Frames (7)) = "user-not-available",
                 "a raising handler is answered user-not-available");
      end if;
      Assert (Test_Handlers.Legacy_Kind_Seen = Execute,
              "shell requests map to the legacy Execute kind");
      Assert (To_String (Test_Handlers.Details_Seen.Kind) = "custom-tool"
                and then To_String (Test_Handlers.Details_Seen.Tool_Name)
                         = "encrypt_string",
              "decision handlers see the wire kind and tool name");
      Copilot.Callbacks.Unregister_Session (Main);
      Copilot.Callbacks.Unregister_Session ("p-deny");
      Copilot.Callbacks.Unregister_Session ("p-policy");
      Copilot.Callbacks.Unregister_Session ("p-session");
      Copilot.Callbacks.Unregister_Session ("p-reject");
      Copilot.Callbacks.Unregister_Session ("p-none");
      Copilot.Callbacks.Unregister_Session ("p-raise");
      Copilot.Callbacks.Unregister_Session ("p-hook");
      Copilot.Callbacks.Unregister_Session ("p-nohandler");
   end Test_Permission_Dispatch;

   --  ---------------------------------------------------------------
   --  Test: elicitation.requested and command.execute
   --  ---------------------------------------------------------------
   procedure Test_Elicitation_And_Commands is
      Main   : constant String := "e-accept";
      Cfg    : Session_Config := Default_Session_Config;
      Frames : Frame_Vectors.Vector;
      Evt    : Session_Event;
      Failed : Boolean;

      function Elicitation (Sid, Request_Id : String) return String is
        (Event_Note
           (Sid,
            "{""type"":""elicitation.requested"",""data"":{""requestId"":"""
            & Request_Id & """,""message"":""Your name?"","
            & """requestedSchema"":{""type"":""object""},""mode"":""form""}}"));

      function Command (Sid, Request_Id, Name : String) return String is
        (Event_Note
           (Sid,
            "{""type"":""command.execute"",""data"":{""requestId"":"""
            & Request_Id & """,""command"":""/" & Name & " prod"","
            & """commandName"":""" & Name & """,""args"":""prod""}}"));

      function Result_Of (Msg : String) return String is
        (Copilot.Wire.Member (Params_Of (Msg), "result"));
   begin
      Put_Line ("[Test_Elicitation_And_Commands]");
      Test_Handlers.Reset;
      Cfg.On_Elicitation_Request := Test_Handlers.Elicit_Accept'Access;
      Copilot.Callbacks.Register_Session_Config (Main, Cfg);
      Cfg.On_Elicitation_Request := Test_Handlers.Elicit_Raise'Access;
      Copilot.Callbacks.Register_Session_Config ("e-raise", Cfg);
      Copilot.Callbacks.Register_Session_Config
        ("c-cmd", Default_Session_Config);
      Copilot.Callbacks.Set_Command_Handler
        ("c-cmd", "deploy", Test_Handlers.Deploy'Access);
      Copilot.Callbacks.Set_Command_Handler
        ("c-cmd", "explode", Test_Handlers.Failing_Command'Access);

      Run_Script
        (Main,
         Response (1, "{""messageId"":""m1""}")
         & Elicitation (Main, "el1")
         & Response (2, "{""success"":true}")
         & Elicitation ("e-raise", "el2")
         & Response (3, "{""success"":true}")
         & Command ("c-cmd", "cmd1", "deploy")
         & Response (4, "{""success"":true}")
         & Command ("c-cmd", "cmd2", "explode")
         & Response (5, "{""success"":true}")
         & Command ("c-cmd", "cmd3", "nope")
         & Response (6, "{""success"":true}")
         & Idle (Main),
         Frames, Evt, Failed);

      Assert (not Failed, "elicitations and commands complete");
      Assert (Frames.Length = 6, "every request is answered once");
      if Frames.Length = 6 then
         Assert (Method_Of (Frames (2)) = "session.ui.handlePendingElicitation"
                   and then Param (Frames (2), "requestId") = "el1"
                   and then Copilot.Wire.String_Member
                              (Result_Of (Frames (2)), "action") = "accept"
                   and then Copilot.Wire.Member
                              (Result_Of (Frames (2)), "content")
                            = "{""name"":""Ada""}",
                 "elicitation answered with action and content");
         Assert (Copilot.Wire.String_Member (Result_Of (Frames (3)), "action")
                   = "cancel",
                 "a raising elicitation handler is answered cancel");
         Assert (Method_Of (Frames (4)) = "session.commands.handlePendingCommand"
                   and then Param (Frames (4), "sessionId") = "c-cmd"
                   and then Param (Frames (4), "requestId") = "cmd1"
                   and then Copilot.Wire.Member
                              (Params_Of (Frames (4)), "error") = "",
                 "a command handler success is answered without error");
         Assert (Param (Frames (5), "error") = "deploy failed",
                 "a raising command handler is answered with its error");
         Assert (Param (Frames (6), "error") = "Unknown command: nope",
                 "unknown commands are answered Unknown command");
      end if;
      Assert (To_String (Test_Handlers.Elicitation_Seen.Message)
                = "Your name?"
                and then To_String (Test_Handlers.Elicitation_Seen.Mode)
                         = "form",
              "elicitation handler receives the request");
      Assert (To_String (Test_Handlers.Command_Seen.Args) = "prod"
                and then To_String (Test_Handlers.Command_Seen.Command_Name)
                         = "explode",
              "command handler receives the command context");
      Copilot.Callbacks.Unregister_Session (Main);
      Copilot.Callbacks.Unregister_Session ("e-raise");
      Copilot.Callbacks.Unregister_Session ("c-cmd");
   end Test_Elicitation_And_Commands;

   --  ---------------------------------------------------------------
   --  Test: event observers, tool progress events and occurredAt
   --  ---------------------------------------------------------------
   procedure Test_Event_Observer is
      Sid    : constant String := "o-main";
      Frames : Frame_Vectors.Vector;
      Evt    : Session_Event;
      Failed : Boolean;
   begin
      Put_Line ("[Test_Event_Observer]");
      Test_Handlers.Reset;
      Copilot.Callbacks.Register_Session_Config (Sid, Default_Session_Config);
      Copilot.Callbacks.Set_Event_Observer
        (Sid, Test_Handlers.Observe'Access);
      Run_Script
        (Sid,
         Response (1, "{""messageId"":""m1""}")
         & Event_Note (Sid, "{""type"":""tool.execution_progress"","
                       & """data"":{""toolCallId"":""tc1"","
                       & """progressMessage"":""encrypting""}}")
         & Event_Note (Sid, "{""type"":""assistant.message"",""id"":""e2"","
                       & """timestamp"":""2026-11-25T22:00:01.000Z"","
                       & """occurredAt"":""2026-11-25T22:00:00.000Z"","
                       & """parentId"":""e1"",""data"":{""content"":""done""}}")
         & Idle (Sid),
         Frames, Evt, Failed);
      Assert (not Failed, "observed session completes");
      Assert (To_String (Test_Handlers.Progress_Messages) = "encrypting;",
              "tool.execution_progress exposes progressMessage");
      Assert (To_String (Evt.Occurred_At) = "2026-11-25T22:00:00.000Z"
                and then To_String (Evt.Timestamp)
                         = "2026-11-25T22:00:01.000Z"
                and then To_String (Evt.Parent_Id) = "e1",
              "occurredAt is parsed into the event envelope");
      Assert (To_String (Test_Handlers.Occurred_At_Seen)
                = "2026-11-25T22:00:00.000Z",
              "observers see occurredAt");
      Assert (Ada.Strings.Fixed.Index
                (To_String (Test_Handlers.Event_Types), "session.idle") > 0,
              "observers see every event");
      Copilot.Callbacks.Unregister_Session (Sid);
   end Test_Event_Observer;

   --  ---------------------------------------------------------------
   --  Test: hostPolicy.preCheck requests and the declaration flow
   --  ---------------------------------------------------------------
   procedure Test_Host_Policy is
      Sid    : constant String := "h-main";
      Cfg    : Session_Config := Default_Session_Config;
      Frames : Frame_Vectors.Vector;
      Evt    : Session_Event;
      Failed : Boolean;

      function Pre_Check (Id, Owner : String) return String is
        (Frame ("{""jsonrpc"":""2.0"",""id"":""" & Id & """,""method"":"
                & """hostPolicy.preCheck"",""params"":{""sessionId"":"""
                & Owner & """,""requestId"":""pc1"",""permissionRequest"":"
                & Custom_Tool_Request & ",""promptRequest"":{},"
                & """policyRevision"":7}}"));

      --  Configure_Host_Policy_Pre_Check over a scripted transport.
      procedure Declare_With (Capabilities : String) is
      begin
         Write_File
           (Script_File,
            Response (1, Capabilities) & Response (2, "{""success"":true}"));
         declare
            Conn : aliased RPC_Connection :=
              Copilot.JSON_RPC.Create
                (GNAT.OS_Lib.Open_Read (Script_File, GNAT.OS_Lib.Binary),
                 GNAT.OS_Lib.Create_File (Output_File, GNAT.OS_Lib.Binary));
            Sess : Copilot_Session := Create_Internal (Conn'Access, Sid, "");
         begin
            Configure_Host_Policy_Pre_Check
              (Sess, (Policy_Revision => 7,
                      On_Request      => Test_Handlers.Host_Approve'Access));
            Close (Conn);
         end;
         Frames := Frames_Of (Read_File (Output_File));
      end Declare_With;
   begin
      Put_Line ("[Test_Host_Policy]");
      Test_Handlers.Reset;
      Cfg.Host_Policy_Pre_Check :=
        (Policy_Revision => 7,
         On_Request      => Test_Handlers.Host_Approve'Access);
      Copilot.Callbacks.Register_Session_Config (Sid, Cfg);
      Run_Script
        (Sid,
         Response (1, "{""messageId"":""m1""}")
         & Pre_Check ("h1", Sid)
         & Pre_Check ("h2", "h-unknown")
         & Idle (Sid),
         Frames, Evt, Failed);
      Assert (not Failed and then Frames.Length = 3,
              "hostPolicy.preCheck requests are answered");
      if Frames.Length = 3 then
         Assert (Copilot.Wire.String_Member (Frames (2), "id") = "h1"
                   and then Copilot.Wire.Member (Frames (2), "result")
                     = "{""decision"":""approve"",""policyRevision"":7}",
                 "the session's handler decides");
         Assert (Copilot.Wire.Member
                   (Copilot.Wire.Member (Frames (3), "error"), "code")
                   = "-32600"
                 and then Copilot.Wire.String_Member
                            (Copilot.Wire.Member (Frames (3), "error"),
                             "message")
                          = "Host policy pre-check owner is unavailable",
                 "unknown sessions get -32600 owner unavailable");
      end if;
      Assert (To_String (Test_Handlers.Host_Policy_Seen.Request_Id) = "pc1"
                and then Test_Handlers.Host_Policy_Seen.Policy_Revision = 7,
              "the handler receives the request");

      Declare_With ("{""assistedApproval"":false,""bypassPermissions"":true,"
                    & """hostPolicyPreCheck"":true}");
      Assert (Frames.Length = 2
                and then Method_Of (Frames (1))
                         = "session.permissions.getCapabilities"
                and then Param (Frames (1), "sessionId") = Sid,
              "the declaration asks for the capabilities first");
      if Frames.Length = 2 then
         Assert (Method_Of (Frames (2)) = "session.permissions.configure"
                   and then Param (Frames (2), "sessionId") = Sid
                   and then Copilot.Wire.Member
                              (Params_Of (Frames (2)), "hostPolicyPreCheck")
                            = "{""enabled"":true,""policyRevision"":7}",
                 "configure declares the policy revision");
      end if;
      Declare_With ("{""assistedApproval"":true,""bypassPermissions"":true}");
      Assert (Frames.Length = 1,
              "configure is skipped without the hostPolicyPreCheck capability");
      Copilot.Callbacks.Unregister_Session (Sid);
   end Test_Host_Policy;

   --  ---------------------------------------------------------------
   --  Test: mcp.oauth_required -> session.mcp.oauth.handlePendingRequest
   --  ---------------------------------------------------------------
   procedure Test_Mcp_Auth is
      Sid    : constant String := "m-main";
      Cfg    : Session_Config := Default_Session_Config;
      Frames : Frame_Vectors.Vector;
      Evt    : Session_Event;
      Failed : Boolean;

      function Auth_Required (Request_Id, Url : String) return String is
        (Event_Note
           (Sid,
            "{""type"":""mcp.oauth_required"",""data"":{""requestId"":"""
            & Request_Id & """,""serverName"":""docs"",""serverUrl"":"""
            & Url & """}}"));

      function Result_Of (Msg : String) return String is
        (Copilot.Wire.Member (Params_Of (Msg), "result"));
   begin
      Put_Line ("[Test_Mcp_Auth]");
      Test_Handlers.Reset;
      Cfg.On_Mcp_Auth_Request := Test_Handlers.Mcp_Token'Access;
      Copilot.Callbacks.Register_Session_Config (Sid, Cfg);
      Run_Script
        (Sid,
         Response (1, "{""messageId"":""m1""}")
         & Auth_Required ("oa1", "https://mcp.example.com")
         & Response (2, "{""success"":true}")
         & Auth_Required ("oa2", "https://other.example.com")
         & Response (3, "{""success"":true}")
         & Idle (Sid),
         Frames, Evt, Failed);
      Assert (not Failed and then Frames.Length = 3,
              "mcp.oauth_required requests are answered");
      if Frames.Length = 3 then
         Assert (Method_Of (Frames (2))
                   = "session.mcp.oauth.handlePendingRequest"
                   and then Param (Frames (2), "sessionId") = Sid
                   and then Param (Frames (2), "requestId") = "oa1"
                   and then Result_Of (Frames (2))
                            = "{""kind"":""token"",""accessToken"":""tok-123""}",
                 "a token is answered with kind token");
         Assert (Param (Frames (3), "requestId") = "oa2"
                   and then Result_Of (Frames (3)) = "{""kind"":""cancelled""}",
                 "no token is answered cancelled");
      end if;
      Assert (To_String (Test_Handlers.Mcp_Server_Seen)
                = "https://mcp.example.com;https://other.example.com;",
              "the MCP auth handler receives the server URL");
      Copilot.Callbacks.Unregister_Session (Sid);
   end Test_Mcp_Auth;

   --  ---------------------------------------------------------------
   --  Test: create/resume payloads and server-scoped RPCs (fake CLI)
   --  ---------------------------------------------------------------
   procedure Test_Client_Payloads is
      use GNAT.OS_Lib;
      Node   : GNAT.OS_Lib.String_Access := Locate_Exec_On_Path ("node");
      Opts   : Client_Options := Default_Options;
      Client : Copilot_Client;
      Cfg    : Session_Config := Default_Session_Config;
      RCfg   : Resume_Session_Config;
      Sess   : Copilot_Session;
      Defs   : Tool_List;
      Params : Param_List;
      Frames : Frame_Vectors.Vector;
      Ready  : Boolean := False;
   begin
      Put_Line ("[Test_Client_Payloads]");
      if Node = null then
         Put_Line ("  SKIP: node is not on PATH");
         return;
      end if;
      Free (Node);

      Write_File
        (Replay_File,
         Response (1, "{""ok"":true,""protocolVersion"":4}")
         & Response (2, "{""sessionId"":""c1"",""workspacePath"":""/w""}")
         & Response (3, "{""assistedApproval"":false,"
                     & """bypassPermissions"":true,""hostPolicyPreCheck"":true}")
         & Response (4, "{""success"":true}")
         & Response (5, "{""handle"":""interest-1""}")
         & Response (6, "{""commands"":[{""name"":""compact"",""description"":"
                     & """Compact"",""kind"":""runtime"","
                     & """allowDuringAgentExecution"":false,"
                     & """aliases"":[""c""]}]}")
         & Response (7, "{""prompt"":""Consolidate the board""}")
         & Response (8, "{""sessionId"":""c1""}"));
      Ada.Environment_Variables.Set
        ("ADA_TEST_REPLAY",
         Ada.Directories.Full_Name (Replay_File));
      Ada.Environment_Variables.Set
        ("ADA_TEST_LOG", Ada.Directories.Full_Name (Log_File));
      Opts.CLI_Path :=
        To_Unbounded_String (Ada.Directories.Full_Name ("replay_cli.js"));
      Client := Create (Opts);
      Start (Client);

      Params.Append (String_Param ("input", "String to encrypt"));
      Defs.Append (Define_Tool ("encrypt_string", "Encrypts a string", Params));
      Defs.Append (Define_Tool ("declared_only", "Answered elsewhere"));
      Cfg.Tools_Json := To_Unbounded_String (Tools_To_Json (Defs));
      Cfg.Tool_Handlers.Append
        (Tool_Handler_Binding'
           (Name               => To_Unbounded_String ("encrypt_string"),
            Handler            => null,
            Invocation_Handler => Test_Handlers.Encrypt'Access));
      Cfg.On_Permission_Request := Test_Handlers.Legacy_Approve'Access;
      Cfg.Extension_Sources := (Plugins => No, others => Unset);
      Cfg.Extension_Paths_Json := To_Unbounded_String ("[]");
      Cfg.Command_Handlers.Append
        (Command_Binding'
           (Name        => To_Unbounded_String ("deploy"),
            Description => To_Unbounded_String ("Deploy the app"),
            Handler     => Test_Handlers.Deploy'Access));
      Cfg.On_Elicitation_Request := Test_Handlers.Elicit_Accept'Access;
      Cfg.Mcp_Servers_Json := To_Unbounded_String
        ("{""gh"":" & With_Defer_Tools
           ("{""type"":""http"",""url"":""https://x"",""tools"":[""*""]}",
            Mcp_Defer_Tools_Never) & "}");
      Cfg.Host_Policy_Pre_Check :=
        (Policy_Revision => 7,
         On_Request      => Test_Handlers.Host_Approve'Access);
      Cfg.On_Mcp_Auth_Request := Test_Handlers.Mcp_Token'Access;
      Sess := Create_Session (Client, Cfg);

      declare
         Catalog : constant Slash_Command_List :=
           List_Commands (Client, (Include_Unavailable => Yes,
                                   Forge_Agent_Enabled => Unset));
      begin
         Assert (Catalog.Length = 1
                   and then To_String (Catalog (1).Name) = "compact"
                   and then To_String (Catalog (1).Kind) = "runtime"
                   and then To_String (Catalog (1).Aliases_Json) = "[""c""]",
                 "List_Commands decodes the command catalog");
      end;
      Assert (Get_Context_Board_Consolidation_Prompt (Client)
                = "Consolidate the board",
              "Get_Context_Board_Consolidation_Prompt returns the prompt");

      RCfg.Session_Id := To_Unbounded_String ("c1");
      RCfg.Options.Extension_Paths_Json := To_Unbounded_String ("[]");
      RCfg.Options.Extension_Sources := (User => Yes, others => Unset);
      Sess := Resume_Session (Client, RCfg);
      Stop (Client);

      --  The fake CLI logs asynchronously: wait for every frame.
      for Attempt in 1 .. 100 loop
         Frames := Frames_Of (Read_File (Log_File));
         Ready := Frames.Length >= 8;
         exit when Ready;
         delay 0.1;
      end loop;
      Assert (Ready, "the fake CLI received every request");
      if not Ready then
         return;
      end if;

      declare
         Create_Params : constant String := Params_Of (Frames (2));
         Tools         : constant String :=
           Copilot.Wire.Member
             (Copilot.Wire.Member (Create_Params, "tools"), "definitions");
         First_Tool    : Unbounded_String;
         Second_Tool   : Unbounded_String;
         Index         : Natural := 0;

         procedure Take (Value : String) is
         begin
            Index := Index + 1;
            if Index = 1 then
               First_Tool := To_Unbounded_String (Value);
            else
               Second_Tool := To_Unbounded_String (Value);
            end if;
         end Take;
      begin
         Copilot.Wire.For_Each_Element (Tools, Take'Access);
         Assert (Method_Of (Frames (2)) = "session.create",
                 "session.create follows connect");
         Assert (Copilot.Wire.Member (To_String (First_Tool), "hasHandler")
                   = "true"
                   and then Copilot.Wire.Member
                              (Copilot.Wire.Member
                                 (To_String (First_Tool), "parameters"),
                               "required") = "[""input""]",
                 "tools with handlers are declared with hasHandler");
         Assert (Copilot.Wire.Member (To_String (Second_Tool), "hasHandler")
                   = "",
                 "tools without handlers keep their definition");
         Assert (Copilot.Wire.Member
                   (Copilot.Wire.Member (Create_Params, "permissions"),
                    "request") = "true",
                 "a permission handler sends permissions.request");
         Assert (Copilot.Wire.Member (Create_Params, "extensionSources")
                   = "{""plugins"":false}",
                 "extensionSources is a root key with only the set members");
         Assert (Copilot.Wire.Member (Create_Params, "extensionPaths") = "[]",
                 "an explicitly empty extensionPaths is sent");
         Assert (Copilot.Wire.Member
                   (Copilot.Wire.Member (Create_Params, "interaction"),
                    "commands")
                   = "[{""name"":""deploy"",""description"":""Deploy the app""}]",
                 "command handlers are declared as interaction.commands");
         Assert (Copilot.Wire.Member
                   (Copilot.Wire.Member (Create_Params, "interaction"),
                    "requestElicitation") = "true",
                 "an elicitation handler sends requestElicitation");
         Assert (Copilot.Wire.String_Member
                   (Copilot.Wire.Member
                      (Copilot.Wire.Member
                         (Copilot.Wire.Member (Create_Params, "mcp"),
                          "servers"), "gh"), "deferTools") = "never",
                 "MCP servers carry deferTools");
         Assert (Copilot.Wire.Member (Create_Params, "hostPolicyPreCheck")
                   = ""
                   and then Copilot.Wire.Member
                              (Copilot.Wire.Member
                                 (Create_Params, "permissions"),
                               "hostPolicyPreCheck") = "",
                 "the host policy pre-check is not sent in the payload");
         Assert (Copilot.Wire.Member (Create_Params, "mcpAuthHandler") = "",
                 "an MCP auth handler adds no session option");
      end;
      Assert (Method_Of (Frames (3)) = "session.permissions.getCapabilities"
                and then Method_Of (Frames (4))
                         = "session.permissions.configure",
              "Create_Session declares the host policy pre-check");
      Assert (Method_Of (Frames (5)) = "session.eventLog.registerInterest"
                and then Param (Frames (5), "sessionId") = "c1"
                and then Param (Frames (5), "eventType")
                         = "mcp.oauth_required",
              "an MCP auth handler registers interest in mcp.oauth_required");
      Assert (Method_Of (Frames (6)) = "commands.list"
                and then Params_Of (Frames (6))
                         = "{""includeUnavailable"":true}",
              "commands.list sends only the set options");
      Assert (Method_Of (Frames (7)) = "contextBoard.getConsolidationPrompt"
                and then Params_Of (Frames (7)) = "{}",
              "contextBoard.getConsolidationPrompt sends {}");
      Assert (Method_Of (Frames (8)) = "session.resume"
                and then Copilot.Wire.Member
                           (Params_Of (Frames (8)), "extensionPaths") = "[]"
                and then Copilot.Wire.Member
                           (Params_Of (Frames (8)), "extensionSources")
                         = "{""user"":true}",
              "session.resume sends the extension options");
      declare
         Interests : Natural := 0;
      begin
         for F of Frames loop
            if Method_Of (F) = "session.eventLog.registerInterest" then
               Interests := Interests + 1;
            end if;
         end loop;
         Assert (Interests = 1,
                 "a resume without an MCP auth handler registers no interest");
      end;
      Copilot.Callbacks.Unregister_Session ("c1");
   end Test_Client_Payloads;

   procedure Remove_Test_Files is
      Ignore : Boolean;
   begin
      GNAT.OS_Lib.Delete_File (Script_File, Ignore);
      GNAT.OS_Lib.Delete_File (Output_File, Ignore);
      GNAT.OS_Lib.Delete_File (Replay_File, Ignore);
      GNAT.OS_Lib.Delete_File (Log_File, Ignore);
   end Remove_Test_Files;

begin
   Put_Line ("=== Copilot Ada SDK Unit Tests ===");
   New_Line;

   Test_Default_Options;
   Test_Client_Create;
   Test_Default_Session_Config;
   Test_Version;
   Test_Group_Session_Params;
   Test_Tool_Helpers;
   Test_Tools_To_Json;
   Test_Type_Conversions;
   Test_Connection_States;
   Test_RPC_Initial;
   Test_Exceptions;
   Test_Tool_Dispatch;
   Test_Tool_Errors_And_Ownership;
   Test_Permission_Dispatch;
   Test_Elicitation_And_Commands;
   Test_Event_Observer;
   Test_Host_Policy;
   Test_Mcp_Auth;
   Test_Client_Payloads;
   Remove_Test_Files;

   New_Line;
   Put_Line ("=== Results: "
           & Natural'Image (Pass_Count) & " passed,"
           & Natural'Image (Fail_Count) & " failed ===");

   if Fail_Count > 0 then
      Put_Line ("SOME TESTS FAILED");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   else
      Put_Line ("ALL TESTS PASSED");
   end if;
end Test_Client;
