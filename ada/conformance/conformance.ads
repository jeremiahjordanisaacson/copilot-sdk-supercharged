--  ---------------------------------------------------------------------------
--  Copyright (c) Microsoft Corporation. All rights reserved.
--  ---------------------------------------------------------------------------
--
--  Conformance -- state and handlers of the Ada SDK conformance client
--  (conformance_client.adb).  The scenarios are specified in
--  test/conformance/README.md.  Handlers are library-level subprograms
--  because the SDK's handler types are library-level access types.
--

with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Copilot.Types;         use Copilot.Types;

package Conformance is

   Scenario : Unbounded_String;

   --  Result fields, as JSON array bodies (without the brackets).
   Tool_Calls          : Unbounded_String;
   Permission_Requests : Unbounded_String;
   Progress_Messages   : Unbounded_String;
   User_Input_Requests : Unbounded_String;
   Final_Message       : Unbounded_String;
   Error_Text          : Unbounded_String;

   --  The custom tool: records the call, reports progress in the
   --  tool-progress scenario and returns HELLO (the input upper-cased).
   function Encrypt_String
     (Args_Json : String; Invocation : Tool_Invocation) return String;

   --  Records the request kind; rejects in permission-reject, otherwise
   --  approves once.
   function Decide_Permission
     (Request : Permission_Request_Details) return Permission_Decision;

   --  Records the question and answers "Option A" (not freeform).
   function Answer_User (Request : User_Input_Request)
     return User_Input_Response;

   --  Records assistant.message content, tool.execution_progress messages
   --  and the first session.error; ignores sub-agent events.
   procedure Observe (Event : Session_Event);

   --  Record an error unless one was already recorded.
   procedure Set_Error (Message : String);

   --  Print the CONFORMANCE_RESULT line, once (later calls do nothing).
   procedure Print_Result;

end Conformance;
