--  ---------------------------------------------------------------------------
--  Copyright (c) Microsoft Corporation. All rights reserved.
--  ---------------------------------------------------------------------------
--
--  Conformance_Client -- Ada SDK conformance client.  Runs the scenario
--  named by CONFORMANCE_SCENARIO against the Copilot CLI at
--  COPILOT_CLI_PATH and prints one CONFORMANCE_RESULT line (see
--  test/conformance/README.md and ../conformance/README.md).  It uses only
--  the SDK's public API, so it doubles as a usage example for custom tools,
--  permission decisions, tool progress, user input and event observers.
--

with Ada.Directories;
with Ada.Environment_Variables;
with Ada.Exceptions;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with GNAT.OS_Lib;
with Copilot.Types;         use Copilot.Types;
with Copilot.Client;        use Copilot.Client;
with Copilot.Session;       use Copilot.Session;
with Copilot.Tools;         use Copilot.Tools;
with Conformance;

procedure Conformance_Client is

   Model           : constant String := "claude-sonnet-4.5";
   Tool_Prompt     : constant String :=
     "Use encrypt_string to encrypt this string: Hello";
   Ask_User_Prompt : constant String :=
     "Ask me to choose between 'Option A' and 'Option B' using the ask_user "
     & "tool. Wait for my response before continuing.";

   function Env (Name : String; Default : String := "") return String is
     (if Ada.Environment_Variables.Exists (Name)
      then Ada.Environment_Variables.Value (Name) else Default);

   Scenario : constant String := Env ("CONFORMANCE_SCENARIO");
   Work_Dir : constant String := Env ("CONFORMANCE_WORK_DIR");

   --  Report our own timeout about 20 seconds before the runner's limit.
   function Wait_Limit return Duration is
   begin
      return Duration'Max
        (10.0, Duration'Value (Env ("CONFORMANCE_TIMEOUT_SECONDS", "180"))
               - 20.0);
   exception
      when Constraint_Error =>
         return 160.0;
   end Wait_Limit;

   Limit : constant Duration := Wait_Limit;

   --  Send_And_Wait blocks while reading from the CLI, so a watchdog task
   --  prints the timeout result and exits if the turn never ends.
   task Watchdog is
      entry Arm;
      entry Disarm;
   end Watchdog;

   task body Watchdog is
   begin
      select
         accept Arm;
      or
         terminate;
      end select;
      select
         accept Disarm;
      or
         delay Limit;
         Conformance.Set_Error ("timed out waiting for session.idle");
         Conformance.Print_Result;
         GNAT.OS_Lib.OS_Exit (0);
      end select;
   end Watchdog;

   procedure Run is
      --  Spawns the CLI at COPILOT_CLI_PATH over stdio; the CLI inherits
      --  this process's environment (proxy settings, fake token, home).
      Client : Copilot_Client := Create;
      Cfg    : Session_Config := Default_Session_Config;
      Sess   : Copilot_Session;
      Opts   : Message_Options;
   begin
      --  An empty directory outside any repository: also the CLI's cwd.
      if Work_Dir'Length > 0 then
         Ada.Directories.Set_Directory (Work_Dir);
      end if;
      Start (Client);
      begin
         Cfg.Model := To_Unbounded_String (Model);
         Cfg.Working_Directory := To_Unbounded_String (Work_Dir);
         Cfg.Streaming := False;
         --  Registered in every scenario: sends permissions.request.
         Cfg.On_Permission_Decision := Conformance.Decide_Permission'Access;

         if Scenario = "ask-user" then
            Cfg.On_User_Input_Request := Conformance.Answer_User'Access;
            Opts.Prompt := To_Unbounded_String (Ask_User_Prompt);
         else
            declare
               Params : Param_List;
               Defs   : Tool_List;
            begin
               Params.Append (String_Param ("input", "String to encrypt"));
               Defs.Append
                 (Define_Tool ("encrypt_string", "Encrypts a string", Params));
               Cfg.Tools_Json := To_Unbounded_String (Tools_To_Json (Defs));
            end;
            Cfg.Tool_Handlers.Append
              (Tool_Handler_Binding'
                 (Name               => To_Unbounded_String ("encrypt_string"),
                  Handler            => null,
                  Invocation_Handler => Conformance.Encrypt_String'Access));
            Opts.Prompt := To_Unbounded_String (Tool_Prompt);
         end if;

         Sess := Create_Session (Client, Cfg);
         --  Subscribe before sending the prompt.
         Register_Event_Handler (Sess, Conformance.Observe'Access);
         begin
            declare
               Ignore : constant Session_Event :=
                 Send_And_Wait (Sess, Opts, Limit);
            begin
               null;
            end;
         exception
            when E : Session_Error =>
               Conformance.Set_Error
                 ("session.error: " & Ada.Exceptions.Exception_Message (E));
            when Timeout_Error =>
               Conformance.Set_Error ("timed out waiting for session.idle");
         end;
         Destroy (Sess);
      exception
         when others =>
            Stop (Client);
            raise;
      end;
      Stop (Client);
   end Run;

begin
   Conformance.Scenario := To_Unbounded_String (Scenario);
   if Scenario /= "tools" and then Scenario /= "permission-reject"
     and then Scenario /= "tool-progress" and then Scenario /= "ask-user"
   then
      Conformance.Set_Error
        ("unknown scenario """ & Scenario & """; expected one of tools, "
         & "permission-reject, tool-progress, ask-user");
      Conformance.Print_Result;
      return;
   end if;

   Watchdog.Arm;
   begin
      Run;
   exception
      when E : others =>
         Conformance.Set_Error
           (Ada.Exceptions.Exception_Name (E) & ": "
            & Ada.Exceptions.Exception_Message (E));
   end;
   Watchdog.Disarm;
   Conformance.Print_Result;
end Conformance_Client;
