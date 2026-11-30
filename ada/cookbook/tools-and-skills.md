# Tools and Skills

Define custom tools, register skills, and orchestrate sub-agents using the GitHub Copilot SDK in Ada.

## Defining a Simple Tool

```ada
with Ada.Text_IO;            use Ada.Text_IO;
with Ada.Strings.Unbounded;  use Ada.Strings.Unbounded;
with Copilot.Client;         use Copilot.Client;
with Copilot.Session;        use Copilot.Session;
with Copilot.Types;          use Copilot.Types;
with Copilot.Tools;          use Copilot.Tools;

procedure Tool_Example is
   Client : Copilot_Client := Create;
   Sess   : Copilot_Session;
begin
   Start (Client);

   --  Declare the tool and bind its handler (Weather_Handler and
   --  My_Permission_Handler are library-level functions, see below).
   declare
      Params : Param_List;
      Defs   : Tool_List;
      Cfg    : Session_Config := Default_Session_Config;
   begin
      Params.Append (String_Param ("city", "City name"));
      Defs.Append (Define_Tool ("get_weather", "Get weather for a city", Params));
      Cfg.Tools_Json := To_Unbounded_String (Tools_To_Json (Defs));
      Cfg.Tool_Handlers.Append
        (Tool_Handler_Binding'(Name               => To_Unbounded_String ("get_weather"),
                               Handler            => Weather_Handler'Access,
                               Invocation_Handler => null));
      --  The runtime asks for permission before running a custom tool.
      Cfg.On_Permission_Request := My_Permission_Handler'Access;
      Sess := Create_Session (Client, Cfg);
   end;

   --  Ask the assistant to use the tool.  Send_And_Wait runs the handler when
   --  the external_tool.requested event arrives.
   declare
      Opts : Message_Options;
   begin
      Opts.Prompt := To_Unbounded_String ("What is the weather in Seattle?");
      declare
         Resp : constant Session_Event := Send_And_Wait (Sess, Opts);
      begin
         Put_Line (To_String (Resp.Content));
      end;
   end;

   Destroy (Sess);
   Stop (Client);
end Tool_Example;
```

The handlers:

```ada
--  Tool handler: receives the JSON arguments, returns the result text.
function Weather_Handler (Args_Json : String) return String is
begin
   return "Seattle: 72F, sunny";
end Weather_Handler;
```

A `Tool_Invocation_Handler` also receives the call's `Tool_Invocation` and can
report progress (experimental, best effort):

```ada
function Slow_Handler
  (Args_Json : String; Invocation : Tool_Invocation) return String is
begin
   Report_Progress (Invocation, "working");
   return "done";
end Slow_Handler;
```

## Tool with Multiple Parameters

```ada
declare
   Params : Param_List;
begin
   Params.Append (String_Param ("city", "City name"));
   Params.Append (Optional_String_Param ("units", "celsius or fahrenheit"));
   Params.Append (Boolean_Param ("detailed", "Include forecast"));

   declare
      Def : constant Tool_Definition :=
        Define_Tool ("get_forecast", "Get weather forecast", Params);
   begin
      --  Use Def in session config...
      null;
   end;
end;
```

## Multiple Tools

```ada
declare
   Defs : Tool_List;
   P1   : Param_List;
   P2   : Param_List;
begin
   P1.Append (String_Param ("query", "Search query"));
   Defs.Append (Define_Tool ("web_search", "Search the web", P1));

   P2.Append (String_Param ("path", "File path"));
   Defs.Append (Define_Tool ("read_file", "Read a file", P2));

   --  Serialize for protocol use.
   declare
      Json : constant String := Tools_To_Json (Defs);
   begin
      Put_Line ("Tools JSON: " & Json);
   end;
end;
```

## Permission Handler

Approve or deny permission requests from the agent. Set the handler in the
session configuration: the runtime only sends permission requests (as
`permission.requested` events) to sessions created with one. `Approved` is
answered `approve-once`; `Denied_By_User` and `Denied_By_Policy` are answered
`reject`.

```ada
function My_Permission_Handler
  (Req : Permission_Request) return Permission_Result
is
begin
   if Req.Kind = Read then
      return (Kind => Approved);
   else
      return (Kind => Denied_By_User);
   end if;
end My_Permission_Handler;

Cfg.On_Permission_Request := My_Permission_Handler'Access;
Sess := Create_Session (Client, Cfg);
--  Register_Permission_Handler (Sess, ...) replaces it later.
```

For every protocol 4 decision (`Approve_For_Session`, `Reject` with feedback,
`No_Result`, ...) set `Cfg.On_Permission_Decision` to a
`Permission_Decision_Handler` instead (see the README).

## User Input Handler

Enable the ask_user tool so the agent can prompt the user: set
`Session_Config.On_User_Input_Request` before creating (or resuming) the
session. `Register_User_Input_Handler` replaces the handler of a live session.
To answer with images, set `On_User_Input_Image_Request` instead (see the
README).

```ada
function My_Input_Handler
  (Req : User_Input_Request) return User_Input_Response
is
begin
   Put_Line ("Agent asks: " & To_String (Req.Question));
   return (Answer       => To_Unbounded_String ("Yes, proceed."),
           Was_Freeform => True);
end My_Input_Handler;

Cfg.On_User_Input_Request := My_Input_Handler'Access;
Sess := Create_Session (Client, Cfg);
```
