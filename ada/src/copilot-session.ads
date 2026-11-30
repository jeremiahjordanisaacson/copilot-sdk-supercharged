--  ---------------------------------------------------------------------------
--  Copyright (c) Microsoft Corporation. All rights reserved.
--  ---------------------------------------------------------------------------
--
--  Copilot.Session -- A single conversational session with the Copilot agent.
--

with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Copilot.Types;         use Copilot.Types;
with Copilot.JSON_RPC;      use Copilot.JSON_RPC;

package Copilot.Session is

   --  Forward declaration: the client will allocate sessions via Create.
   type Copilot_Session is tagged private;

   --  Send a user message (non-blocking; events arrive asynchronously).
   procedure Send
     (Self    : in out Copilot_Session;
      Options : Message_Options);

   --  Send a message and block until the session becomes idle or the
   --  timeout (in seconds) expires.  Returns the final assistant event.
   function Send_And_Wait
     (Self    : in out Copilot_Session;
      Options : Message_Options;
      Timeout : Duration := 60.0) return Session_Event;

   --  Retrieve the full conversation history.
   function Get_Messages
     (Self : Copilot_Session) return Event_List;

   --  Abort any in-progress assistant turn (session.abort).
   procedure Abort_Turn (Self : in out Copilot_Session);

   --  Detach from this session on the server (session.detach) and release
   --  its callbacks.  The session can be resumed later.
   procedure Destroy (Self : in out Copilot_Session);

   --  Register a tool handler by name.  The handler answers the
   --  external_tool.requested events of this session for that tool.  To
   --  declare the tool with hasHandler, set Session_Config.Tool_Handlers
   --  before creating the session.
   procedure Register_Tool
     (Self    : in out Copilot_Session;
      Name    : String;
      Handler : Tool_Handler);

   --  Register a tool handler that also receives its Tool_Invocation (for
   --  example to call Report_Progress).
   procedure Register_Tool_With_Invocation
     (Self    : in out Copilot_Session;
      Name    : String;
      Handler : Tool_Invocation_Handler);

   --  Register (or replace) the permission handler.  Approved is answered
   --  as "approve-once"; Denied_By_User and Denied_By_Policy as "reject".
   --  The runtime sends permission requests only to sessions created or
   --  resumed with Session_Config.On_Permission_Request or
   --  On_Permission_Decision set.
   procedure Register_Permission_Handler
     (Self    : in out Copilot_Session;
      Handler : Permission_Handler);

   --  Register (or replace) a permission handler that returns protocol 4
   --  decisions; it replaces a Permission_Handler and vice versa.
   procedure Register_Permission_Decision_Handler
     (Self    : in out Copilot_Session;
      Handler : Permission_Decision_Handler);

   --  Register (or replace) the elicitation handler
   --  (elicitation.requested).  Set Session_Config.On_Elicitation_Request
   --  before creating the session so the runtime sends elicitations.
   procedure Register_Elicitation_Handler
     (Self    : in out Copilot_Session;
      Handler : Elicitation_Handler);

   --  Register (or replace, or with null remove) the handler of a slash
   --  command declared with Session_Config.Commands_Json or
   --  Command_Handlers.
   procedure Register_Command
     (Self    : in out Copilot_Session;
      Name    : String;
      Handler : Command_Handler);

   --  Observe every event of this session as the SDK reads it (inside
   --  Send_And_Wait).  Exceptions raised by the handler are ignored.
   procedure Register_Event_Handler
     (Self    : in out Copilot_Session;
      Handler : Session_Event_Handler);

   --  Register (or replace) the handler that answers this session's
   --  userInput.request (ask_user) requests; it also replaces an
   --  On_User_Input_Image_Request handler.  The runtime offers the ask_user
   --  tool only when the session was created or resumed with
   --  Session_Config.On_User_Input_Request or On_User_Input_Image_Request
   --  set.
   procedure Register_User_Input_Handler
     (Self    : in out Copilot_Session;
      Handler : User_Input_Handler);

   --  Register an exit-plan-mode handler.
   procedure Register_Exit_Plan_Mode_Handler
     (Self    : in out Copilot_Session;
      Handler : Exit_Plan_Mode_Handler);

   --  Request an Auto routing tier for future turns that use the "auto"
   --  model (session.model.switchAutoTier).  Tier is one of the Auto_Tier_*
   --  constants: "fast", "efficiency", "balance" or "intelligence".
   procedure Switch_Auto_Tier
     (Self : in out Copilot_Session;
      Tier : String);

   --  Detach this connection from the session (session.detach).  The
   --  session stays on disk and can be resumed later.
   procedure Detach (Self : in out Copilot_Session);

   --  Re-run the enterprise Policy Helper for this session
   --  (session.managedSettings.recheckPolicyHelper).  Returns the raw
   --  managed-settings snapshot JSON.
   function Recheck_Policy_Helper
     (Self : in out Copilot_Session) return String;

   --  Change the permission mode (session.permissions.setMode).  When the
   --  change is refused, Result.Reason explains why ("managed_policy").
   function Set_Permission_Mode
     (Self : in out Copilot_Session;
      Mode : String) return Permission_Mode_Result;

   --  Decode the data of a tool.shell_output event (Raw_Json holds the
   --  event object).
   function Shell_Output (Event : Session_Event) return Shell_Output_Event_Data;

   --  Decode the data of a tool.execution_progress event.
   function Tool_Progress (Event : Session_Event) return Tool_Progress_Event_Data;

   --  Tool progress (experimental): send Message for the running tool call
   --  (session.tools.reportProgress); the runtime turns it into a
   --  tool.execution_progress event.  Best effort: failures (including
   --  runtimes without the method) are ignored and never fail the call.
   --  Calls made after the tool handler returned, or after the session was
   --  detached, do nothing.
   procedure Report_Progress (Invocation : Tool_Invocation; Message : String);

   --  Report progress for the tool call whose handler is running now; does
   --  nothing outside a tool handler.  Lets Tool_Handler functions, which
   --  receive no invocation, report progress.
   procedure Report_Progress (Message : String);

   --  The invocation of the tool handler running now (all fields empty
   --  outside a tool handler).
   function Current_Tool_Invocation return Tool_Invocation;

   --  Permission capabilities of this session
   --  (session.permissions.getCapabilities).
   function Get_Permission_Capabilities
     (Self : in out Copilot_Session) return Permissions_Capabilities;

   --  Patch permission policy fields (session.permissions.configure).
   --  Params_Json is a PermissionsConfigureParams object without sessionId,
   --  for example {"approveAllReadPermissionRequests":true}.  Returns the
   --  result's success flag.
   function Configure_Permissions
     (Self        : in out Copilot_Session;
      Params_Json : String) return Boolean;

   --  Host policy pre-check (experimental): register Options.On_Request for
   --  hostPolicy.preCheck and, when session.permissions.getCapabilities
   --  reports hostPolicyPreCheck = true, declare it with
   --  session.permissions.configure.  Create_Session and Resume_Session do
   --  this for Session_Config.Host_Policy_Pre_Check; call it again to
   --  declare a new policy revision.  Does nothing when On_Request is null.
   procedure Configure_Host_Policy_Pre_Check
     (Self    : in out Copilot_Session;
      Options : Host_Policy_Pre_Check_Options);

   --  Ask the runtime to count this client as a consumer of Event_Type
   --  (session.eventLog.registerInterest) and return the registration
   --  handle.  For "mcp.oauth_required" the runtime then delegates MCP OAuth
   --  to the session's On_Mcp_Auth_Request; Create_Session and
   --  Resume_Session register it when On_Mcp_Auth_Request is set.
   function Register_Event_Interest
     (Self       : in out Copilot_Session;
      Event_Type : String) return String;

   --  Property accessors.
   function Session_Id      (Self : Copilot_Session) return String;
   function Workspace_Path  (Self : Copilot_Session) return String;
   function Is_Active       (Self : Copilot_Session) return Boolean;

   --  Internal: create a session object from an existing RPC connection.
   --  Not intended for direct use by application code.
   function Create_Internal
     (Conn         : access RPC_Connection;
      Sid          : String;
      Ws_Path      : String;
      Trace_Prov   : Trace_Context_Provider := null;
      Token_Reg_Id : String := "") return Copilot_Session;

private

   type Copilot_Session is tagged record
      Conn            : access RPC_Connection;
      Sid             : UString  := Null_UString;
      Ws_Path         : UString  := Null_UString;
      Active          : Boolean  := True;
      Perm_Handler    : Permission_Handler   := null;
      Input_Handler   : User_Input_Handler   := null;
      Exit_Plan_Handler : Exit_Plan_Mode_Handler := null;
      Trace_Provider  : Trace_Context_Provider := null;
      --  GitHub token provider registration owned by this session.
      Token_Reg_Id    : UString  := Null_UString;
   end record;

end Copilot.Session;
