--  ---------------------------------------------------------------------------
--  test_handlers.adb -- Library-level handlers used by test_client.adb.
--  ---------------------------------------------------------------------------

with Ada.Characters.Handling;
with Copilot.Session;
with Copilot.Wire;

package body Test_Handlers is

   procedure Reset is
   begin
      Tool_Args         := Null_Unbounded_String;
      Tool_Calls        := 0;
      Saved_Invocation  := (others => <>);
      Legacy_Kind_Seen  := Admin;
      Legacy_Resource   := Null_Unbounded_String;
      Details_Seen      := (others => <>);
      Elicitation_Seen  := (others => <>);
      Command_Seen      := (others => <>);
      Host_Policy_Seen  := (others => <>);
      Event_Types       := Null_Unbounded_String;
      Progress_Messages := Null_Unbounded_String;
      Occurred_At_Seen  := Null_Unbounded_String;
      Mcp_Server_Seen   := Null_Unbounded_String;
   end Reset;

   function Encrypt
     (Args_Json : String; Invocation : Tool_Invocation) return String is
   begin
      Tool_Calls := Tool_Calls + 1;
      Tool_Args := To_Unbounded_String (Args_Json);
      Saved_Invocation := Invocation;
      Copilot.Session.Report_Progress (Invocation, "encrypting");
      return Ada.Characters.Handling.To_Upper
        (Copilot.Wire.String_Member (Args_Json, "input"));
   end Encrypt;

   function Plain_Tool (Args_Json : String) return String is
   begin
      Tool_Calls := Tool_Calls + 1;
      Tool_Args := To_Unbounded_String (Args_Json);
      Saved_Invocation := Copilot.Session.Current_Tool_Invocation;
      Copilot.Session.Report_Progress ("working");
      return "plain";
   end Plain_Tool;

   function Failing_Tool (Args_Json : String) return String is
   begin
      Tool_Calls := Tool_Calls + 1;
      Tool_Args := To_Unbounded_String (Args_Json);
      raise Program_Error with "boom";
      return "";
   end Failing_Tool;

   function Legacy_Approve (Req : Permission_Request) return Permission_Result
   is
   begin
      Legacy_Kind_Seen := Req.Kind;
      Legacy_Resource := Req.Resource;
      return (Kind => Approved);
   end Legacy_Approve;

   function Legacy_Deny (Req : Permission_Request) return Permission_Result is
   begin
      Legacy_Kind_Seen := Req.Kind;
      Legacy_Resource := Req.Resource;
      return (Kind => Denied_By_User);
   end Legacy_Deny;

   function Legacy_Policy_Deny
     (Req : Permission_Request) return Permission_Result is
   begin
      Legacy_Kind_Seen := Req.Kind;
      return (Kind => Denied_By_Policy);
   end Legacy_Policy_Deny;

   function Decide_For_Session
     (Request : Permission_Request_Details) return Permission_Decision is
   begin
      Details_Seen := Request;
      return (Kind => Approve_For_Session, Feedback => Null_Unbounded_String);
   end Decide_For_Session;

   function Decide_Reject
     (Request : Permission_Request_Details) return Permission_Decision is
   begin
      Details_Seen := Request;
      return (Kind     => Reject,
              Feedback => To_Unbounded_String ("not on a Friday"));
   end Decide_Reject;

   function Decide_No_Result
     (Request : Permission_Request_Details) return Permission_Decision is
   begin
      Details_Seen := Request;
      return (Kind => No_Result, Feedback => Null_Unbounded_String);
   end Decide_No_Result;

   function Decide_Raise
     (Request : Permission_Request_Details) return Permission_Decision is
   begin
      Details_Seen := Request;
      raise Constraint_Error with "handler failed";
      return (others => <>);
   end Decide_Raise;

   function Elicit_Accept
     (Request : Elicitation_Request) return Elicitation_Result is
   begin
      Elicitation_Seen := Request;
      return (Action       => Elicitation_Accept,
              Content_Json => To_Unbounded_String ("{""name"":""Ada""}"),
              Meta_Json    => Null_Unbounded_String);
   end Elicit_Accept;

   function Elicit_Raise
     (Request : Elicitation_Request) return Elicitation_Result is
   begin
      Elicitation_Seen := Request;
      raise Constraint_Error with "no form";
      return (others => <>);
   end Elicit_Raise;

   procedure Deploy (Context : Command_Context) is
   begin
      Command_Seen := Context;
   end Deploy;

   procedure Failing_Command (Context : Command_Context) is
   begin
      Command_Seen := Context;
      raise Constraint_Error with "deploy failed";
   end Failing_Command;

   function Host_Approve
     (Request : Host_Policy_Pre_Check_Request)
      return Host_Policy_Pre_Check_Result is
   begin
      Host_Policy_Seen := Request;
      return (Decision        => Host_Policy_Approve,
              Policy_Revision => Request.Policy_Revision);
   end Host_Approve;

   procedure Observe (Event : Session_Event) is
   begin
      Append (Event_Types, To_String (Event.Event_Type) & " ");
      if To_String (Event.Event_Type) = Event_Tool_Execution_Progress then
         Append (Progress_Messages,
                 To_String (Copilot.Session.Tool_Progress (Event)
                              .Progress_Message) & ";");
      elsif To_String (Event.Event_Type) = "assistant.message" then
         Occurred_At_Seen := Event.Occurred_At;
         --  The tool handler has returned: its retained invocation must not
         --  report anything any more.
         if Length (Saved_Invocation.Request_Id) > 0 then
            Copilot.Session.Report_Progress (Saved_Invocation, "late");
         end if;
      end if;
   end Observe;

   function Mcp_Token (Session_Id : String; Server_Url : String) return String
   is
      pragma Unreferenced (Session_Id);
   begin
      Append (Mcp_Server_Seen, Server_Url & ";");
      return (if Server_Url = "https://mcp.example.com" then "tok-123" else "");
   end Mcp_Token;

end Test_Handlers;
