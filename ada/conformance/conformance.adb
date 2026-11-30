--  ---------------------------------------------------------------------------
--  Copyright (c) Microsoft Corporation. All rights reserved.
--  ---------------------------------------------------------------------------

with Ada.Characters.Handling;
with Ada.Text_IO;
with Copilot.Session;
with Copilot.Wire;

package body Conformance is

   use Copilot.Wire;

   --  The result line is printed once, by the main program or by its
   --  watchdog task.
   protected Printer is
      procedure Claim (First : out Boolean);
   private
      Printed : Boolean := False;
   end Printer;

   protected body Printer is
      procedure Claim (First : out Boolean) is
      begin
         First := not Printed;
         Printed := True;
      end Claim;
   end Printer;

   procedure Append_Item (List : in out Unbounded_String; Item : String) is
   begin
      if Length (List) > 0 then
         Append (List, ",");
      end if;
      Append (List, Item);
   end Append_Item;

   function Encrypt_String
     (Args_Json : String; Invocation : Tool_Invocation) return String is
   begin
      Append_Item
        (Tool_Calls,
         "{""name"":" & Quote (To_String (Invocation.Tool_Name))
         & ",""arguments"":" & Args_Json & "}");
      if To_String (Scenario) = "tool-progress" then
         --  Best effort: never raises, also on runtimes without the method.
         Copilot.Session.Report_Progress (Invocation, "encrypting");
      end if;
      return Ada.Characters.Handling.To_Upper
        (String_Member (Args_Json, "input"));
   end Encrypt_String;

   function Decide_Permission
     (Request : Permission_Request_Details) return Permission_Decision is
   begin
      Append_Item
        (Permission_Requests,
         "{""kind"":" & Quote (To_String (Request.Kind)) & "}");
      if To_String (Scenario) = "permission-reject" then
         return (Kind => Reject, Feedback => Null_Unbounded_String);
      end if;
      return (Kind => Approve_Once, Feedback => Null_Unbounded_String);
   end Decide_Permission;

   function Answer_User (Request : User_Input_Request)
     return User_Input_Response is
   begin
      Append_Item
        (User_Input_Requests,
         "{""question"":" & Quote (To_String (Request.Question)) & "}");
      return (Answer       => To_Unbounded_String ("Option A"),
              Was_Freeform => False);
   end Answer_User;

   procedure Observe (Event : Session_Event) is
      Kind : constant String := To_String (Event.Event_Type);
   begin
      if Length (Event.Agent_Id) > 0 then
         return;  --  sub-agent events never end the main turn
      end if;
      if Kind = "assistant.message" then
         Final_Message := Event.Content;
      elsif Kind = Event_Tool_Execution_Progress then
         Append_Item
           (Progress_Messages,
            Quote (To_String
                     (Copilot.Session.Tool_Progress (Event).Progress_Message)));
      elsif Kind = "session.error" then
         Set_Error
           ("session.error: "
            & String_Member
                (Member (To_String (Event.Raw_Json), "data"), "message"));
      end if;
   end Observe;

   procedure Set_Error (Message : String) is
   begin
      if Length (Error_Text) = 0 then
         Error_Text := To_Unbounded_String (Message);
      end if;
   end Set_Error;

   procedure Print_Result is
      First : Boolean;
   begin
      Printer.Claim (First);
      if not First then
         return;
      end if;
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Output,
         "CONFORMANCE_RESULT {""scenario"":" & Quote (To_String (Scenario))
         & ",""toolCalls"":[" & To_String (Tool_Calls) & "]"
         & ",""permissionRequests"":[" & To_String (Permission_Requests) & "]"
         & ",""progressMessages"":[" & To_String (Progress_Messages) & "]"
         & ",""userInputRequests"":[" & To_String (User_Input_Requests) & "]"
         & ",""finalMessage"":" & Quote (To_String (Final_Message))
         & ",""error"":"
         & (if Length (Error_Text) = 0 then "null"
            else Quote (To_String (Error_Text)))
         & "}");
      Ada.Text_IO.Flush (Ada.Text_IO.Standard_Output);
   end Print_Result;

end Conformance;
