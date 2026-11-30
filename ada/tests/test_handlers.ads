--  ---------------------------------------------------------------------------
--  test_handlers.ads -- Library-level handlers used by test_client.adb.
--
--  Access-to-subprogram values must not designate nested subprograms, so
--  the handlers the tests register live here and record what they saw.
--  ---------------------------------------------------------------------------

with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Copilot.Types;         use Copilot.Types;

package Test_Handlers is

   --  What the handlers saw.
   Tool_Args         : Unbounded_String;
   Tool_Calls        : Natural := 0;
   Saved_Invocation  : Tool_Invocation;
   Legacy_Kind_Seen  : Permission_Kind := Admin;
   Legacy_Resource   : Unbounded_String;
   Details_Seen      : Permission_Request_Details;
   Elicitation_Seen  : Elicitation_Request;
   Command_Seen      : Command_Context;
   Host_Policy_Seen  : Host_Policy_Pre_Check_Request;
   Event_Types       : Unbounded_String;
   Progress_Messages : Unbounded_String;
   Occurred_At_Seen  : Unbounded_String;
   Mcp_Server_Seen   : Unbounded_String;

   procedure Reset;

   --  Uppercases the "input" argument and reports progress "encrypting".
   function Encrypt
     (Args_Json : String; Invocation : Tool_Invocation) return String;

   --  A legacy Tool_Handler that reports progress through the current
   --  invocation and returns "plain".
   function Plain_Tool (Args_Json : String) return String;

   --  Raises Program_Error with message "boom".
   function Failing_Tool (Args_Json : String) return String;

   function Legacy_Approve (Req : Permission_Request) return Permission_Result;
   function Legacy_Deny (Req : Permission_Request) return Permission_Result;
   function Legacy_Policy_Deny
     (Req : Permission_Request) return Permission_Result;

   function Decide_For_Session
     (Request : Permission_Request_Details) return Permission_Decision;
   function Decide_Reject
     (Request : Permission_Request_Details) return Permission_Decision;
   function Decide_No_Result
     (Request : Permission_Request_Details) return Permission_Decision;
   function Decide_Raise
     (Request : Permission_Request_Details) return Permission_Decision;

   function Elicit_Accept
     (Request : Elicitation_Request) return Elicitation_Result;
   function Elicit_Raise
     (Request : Elicitation_Request) return Elicitation_Result;

   procedure Deploy (Context : Command_Context);
   procedure Failing_Command (Context : Command_Context);

   --  Approves with the request's policy revision.
   function Host_Approve
     (Request : Host_Policy_Pre_Check_Request)
      return Host_Policy_Pre_Check_Result;

   --  Records event types (space separated), tool.execution_progress
   --  messages and the occurredAt of assistant.message events.
   procedure Observe (Event : Session_Event);
   --  A token for https://mcp.example.com, nothing (cancel) otherwise.
   function Mcp_Token (Session_Id : String; Server_Url : String) return String;

end Test_Handlers;
