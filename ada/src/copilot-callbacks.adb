--  ---------------------------------------------------------------------------
--  Copyright (c) Microsoft Corporation. All rights reserved.
--  ---------------------------------------------------------------------------

with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Strings.Hash;
with Copilot.Wire;           use Copilot.Wire;
with Copilot.JSON_RPC;

package body Copilot.Callbacks is

   type Session_Callbacks is record
      Shell_Auth        : Shell_Authentication_Handler_Access := null;
      Store_Memory      : Memory_Store_Handler_Access := null;
      On_Subagent_Start : Subagent_Start_Hook_Access := null;
      On_Subagent_Stop  : Subagent_Stop_Hook_Access := null;
      User_Input        : User_Input_Handler := null;
      User_Input_Image  : User_Input_Image_Handler := null;
      Exit_Plan         : Exit_Plan_Mode_Handler := null;
      Host_Policy       : Host_Policy_Pre_Check_Handler := null;
      Events            : Event_Handlers;
   end record;

   package Session_Maps is new Ada.Containers.Indefinite_Hashed_Maps
     (Key_Type        => String,
      Element_Type    => Session_Callbacks,
      Hash            => Ada.Strings.Hash,
      Equivalent_Keys => "=");

   package Token_Maps is new Ada.Containers.Indefinite_Hashed_Maps
     (Key_Type        => String,
      Element_Type    => GitHub_Token_Provider_Access,
      Hash            => Ada.Strings.Hash,
      Equivalent_Keys => "=");

   Sessions          : Session_Maps.Map;
   Token_Providers   : Token_Maps.Map;
   Network_Callbacks : Network_Options := Null_Network_Options;

   function Image (N : Natural) return String is
      Img : constant String := Natural'Image (N);
   begin
      return Img (Img'First + 1 .. Img'Last);
   end Image;

   function U (S : String) return Unbounded_String
     renames To_Unbounded_String;

   --  -------------------------------------------------------------------
   --  Registration
   --  -------------------------------------------------------------------

   procedure Register_Session
     (Session_Id        : String;
      Shell_Auth        : Shell_Authentication_Handler_Access;
      Store_Memory      : Memory_Store_Handler_Access;
      On_Subagent_Start : Subagent_Start_Hook_Access;
      On_Subagent_Stop  : Subagent_Stop_Hook_Access;
      User_Input        : User_Input_Handler := null;
      User_Input_Image  : User_Input_Image_Handler := null) is
   begin
      if Session_Id'Length = 0 then
         return;
      end if;
      Sessions.Include
        (Session_Id,
         (Shell_Auth        => Shell_Auth,
          Store_Memory      => Store_Memory,
          On_Subagent_Start => On_Subagent_Start,
          On_Subagent_Stop  => On_Subagent_Stop,
          User_Input        => User_Input,
          User_Input_Image  => User_Input_Image,
          others            => <>));
   end Register_Session;

   procedure Register_Session_Config
     (Session_Id : String;
      Config     : Session_Config)
   is
      Callbacks : Session_Callbacks;
   begin
      if Session_Id'Length = 0 then
         return;
      end if;
      Callbacks :=
        (Shell_Auth        => Config.On_Shell_Authentication,
         Store_Memory      => Config.On_Store_Memory,
         On_Subagent_Start => Config.On_Subagent_Start,
         On_Subagent_Stop  => Config.On_Subagent_Stop,
         User_Input        => Config.On_User_Input_Request,
         User_Input_Image  => Config.On_User_Input_Image_Request,
         Exit_Plan         => Config.On_Exit_Plan_Mode_Request,
         Host_Policy       => Config.Host_Policy_Pre_Check.On_Request,
         Events            =>
           (Tools               => Config.Tool_Handlers,
            Permission          => Config.On_Permission_Request,
            Permission_Decision => Config.On_Permission_Decision,
            Elicitation         => Config.On_Elicitation_Request,
            Commands            => Config.Command_Handlers,
            Mcp_Auth            => Config.On_Mcp_Auth_Request,
            Observer            => null));
      Sessions.Include (Session_Id, Callbacks);
   end Register_Session_Config;

   procedure Unregister_Session (Session_Id : String) is
   begin
      if Sessions.Contains (Session_Id) then
         Sessions.Delete (Session_Id);
      end if;
   end Unregister_Session;

   function Is_Registered (Session_Id : String) return Boolean is
     (Sessions.Contains (Session_Id));

   function Handlers_Of (Session_Id : String) return Event_Handlers is
   begin
      if Sessions.Contains (Session_Id) then
         return Sessions.Element (Session_Id).Events;
      end if;
      return (others => <>);
   end Handlers_Of;

   --  Apply Change to the registration of a session (creating it).
   procedure Update
     (Session_Id : String;
      Change     : not null access procedure
                     (Callbacks : in out Session_Callbacks))
   is
      Callbacks : Session_Callbacks;
   begin
      if Session_Id'Length = 0 then
         return;
      end if;
      if Sessions.Contains (Session_Id) then
         Callbacks := Sessions.Element (Session_Id);
      end if;
      Change (Callbacks);
      Sessions.Include (Session_Id, Callbacks);
   end Update;

   procedure Set_Tool_Handler
     (Session_Id         : String;
      Name               : String;
      Handler            : Tool_Handler;
      Invocation_Handler : Tool_Invocation_Handler)
   is
      procedure Change (Callbacks : in out Session_Callbacks) is
         Tools : Tool_Handler_List renames Callbacks.Events.Tools;
      begin
         for I in reverse Tools.First_Index .. Tools.Last_Index loop
            if To_String (Tools.Element (I).Name) = Name then
               Tools.Delete (I);
            end if;
         end loop;
         if Handler /= null or else Invocation_Handler /= null then
            Tools.Append
              (Tool_Handler_Binding'
                 (Name               => To_Unbounded_String (Name),
                  Handler            => Handler,
                  Invocation_Handler => Invocation_Handler));
         end if;
      end Change;
   begin
      Update (Session_Id, Change'Access);
   end Set_Tool_Handler;

   procedure Set_Permission_Handler
     (Session_Id : String;
      Handler    : Permission_Handler)
   is
      procedure Change (Callbacks : in out Session_Callbacks) is
      begin
         Callbacks.Events.Permission := Handler;
         Callbacks.Events.Permission_Decision := null;
      end Change;
   begin
      Update (Session_Id, Change'Access);
   end Set_Permission_Handler;

   procedure Set_Permission_Decision_Handler
     (Session_Id : String;
      Handler    : Permission_Decision_Handler)
   is
      procedure Change (Callbacks : in out Session_Callbacks) is
      begin
         Callbacks.Events.Permission_Decision := Handler;
         Callbacks.Events.Permission := null;
      end Change;
   begin
      Update (Session_Id, Change'Access);
   end Set_Permission_Decision_Handler;

   procedure Set_Elicitation_Handler
     (Session_Id : String;
      Handler    : Elicitation_Handler)
   is
      procedure Change (Callbacks : in out Session_Callbacks) is
      begin
         Callbacks.Events.Elicitation := Handler;
      end Change;
   begin
      Update (Session_Id, Change'Access);
   end Set_Elicitation_Handler;

   procedure Set_Command_Handler
     (Session_Id : String;
      Name       : String;
      Handler    : Command_Handler)
   is
      procedure Change (Callbacks : in out Session_Callbacks) is
         Commands : Command_Binding_List renames Callbacks.Events.Commands;
         Found    : Boolean := False;
      begin
         for I in reverse Commands.First_Index .. Commands.Last_Index loop
            if To_String (Commands.Element (I).Name) = Name then
               if Handler = null then
                  Commands.Delete (I);
               else
                  declare
                     Binding : Command_Binding := Commands.Element (I);
                  begin
                     Binding.Handler := Handler;
                     Commands.Replace_Element (I, Binding);
                     Found := True;
                  end;
               end if;
            end if;
         end loop;
         if not Found and then Handler /= null then
            Commands.Append
              (Command_Binding'
                 (Name        => To_Unbounded_String (Name),
                  Description => Null_Unbounded_String,
                  Handler     => Handler));
         end if;
      end Change;
   begin
      Update (Session_Id, Change'Access);
   end Set_Command_Handler;

   procedure Set_Exit_Plan_Mode_Handler
     (Session_Id : String;
      Handler    : Exit_Plan_Mode_Handler)
   is
      procedure Change (Callbacks : in out Session_Callbacks) is
      begin
         Callbacks.Exit_Plan := Handler;
      end Change;
   begin
      Update (Session_Id, Change'Access);
   end Set_Exit_Plan_Mode_Handler;

   procedure Set_Event_Observer
     (Session_Id : String;
      Handler    : Session_Event_Handler)
   is
      procedure Change (Callbacks : in out Session_Callbacks) is
      begin
         Callbacks.Events.Observer := Handler;
      end Change;
   begin
      Update (Session_Id, Change'Access);
   end Set_Event_Observer;

   procedure Set_Host_Policy_Handler
     (Session_Id : String;
      Handler    : Host_Policy_Pre_Check_Handler)
   is
      procedure Change (Callbacks : in out Session_Callbacks) is
      begin
         Callbacks.Host_Policy := Handler;
      end Change;
   begin
      Update (Session_Id, Change'Access);
   end Set_Host_Policy_Handler;

   procedure Set_User_Input_Handler
     (Session_Id : String;
      Handler    : User_Input_Handler)
   is
      Callbacks : Session_Callbacks;
   begin
      if Session_Id'Length = 0 then
         return;
      end if;
      if Sessions.Contains (Session_Id) then
         Callbacks := Sessions.Element (Session_Id);
      end if;
      Callbacks.User_Input       := Handler;
      Callbacks.User_Input_Image := null;
      Sessions.Include (Session_Id, Callbacks);
   end Set_User_Input_Handler;

   procedure Register_Token_Provider
     (Registration_Id : String;
      Provider        : GitHub_Token_Provider_Access) is
   begin
      if Provider /= null then
         Token_Providers.Include (Registration_Id, Provider);
      end if;
   end Register_Token_Provider;

   procedure Unregister_Token_Provider (Registration_Id : String) is
   begin
      if Token_Providers.Contains (Registration_Id) then
         Token_Providers.Delete (Registration_Id);
      end if;
   end Unregister_Token_Provider;

   procedure Set_Network (Options : Network_Options) is
   begin
      Network_Callbacks := Options;
   end Set_Network;

   function Has_Network_Callbacks (Options : Network_Options) return Boolean is
     (Options.Resolve_Proxy /= null
      or else Options.Authenticate_Negotiate /= null
      or else Options.Authenticate_Basic /= null);

   --  -------------------------------------------------------------------
   --  Request handlers
   --  -------------------------------------------------------------------

   function Get_GitHub_Token
     (Params : String;
      Error  : in out Unbounded_String) return String
   is
      Reg_Id : constant String := String_Member (Params, "registrationId");
   begin
      if not Token_Providers.Contains (Reg_Id) then
         Error := U ("No GitHub token provider is registered for " & Reg_Id);
         return "";
      end if;

      declare
         Request : constant GitHub_Token_Request :=
           (Registration_Id => U (Reg_Id),
            Host            => U (String_Member (Params, "host")),
            Session_Id      => U (String_Member (Params, "sessionId")),
            Reason          => U (String_Member (Params, "reason")));
         Token   : constant GitHub_Token_Result :=
           Token_Providers.Element (Reg_Id).all (Request);
         Reply   : Unbounded_String;
      begin
         if Token.Cancelled or else Length (Token.Access_Token) = 0 then
            return "{""kind"":""cancelled""}";
         end if;
         Reply := U ("{""kind"":""token"",""accessToken"":"
                     & Quote (To_String (Token.Access_Token)));
         if Length (Token.Token_Type) > 0 then
            Append (Reply, ",""tokenType"":"
                           & Quote (To_String (Token.Token_Type)));
         end if;
         if Token.Expires_In > 0 then
            Append (Reply, ",""expiresIn"":" & Image (Token.Expires_In));
         end if;
         Append (Reply, "}");
         return To_String (Reply);
      end;
   end Get_GitHub_Token;

   function Authenticate_Shell
     (Params    : String;
      Callbacks : Session_Callbacks) return String is
   begin
      if Callbacks.Shell_Auth = null then
         return "{""action"":""cancel""}";
      end if;

      declare
         Request : constant Shell_Authentication_Request :=
           (Session_Id => U (String_Member (Params, "sessionId")),
            Request_Id => U (String_Member (Params, "requestId")),
            Program    => U (String_Member (Params, "program")),
            Prompt     => U (String_Member (Params, "prompt")),
            Input_Kind => U (String_Member (Params, "inputKind")),
            Command    => U (String_Member (Params, "command")),
            Cwd        => U (String_Member (Params, "cwd")));
         Reply   : constant Shell_Authentication_Response :=
           Callbacks.Shell_Auth.all (Request);
      begin
         if Reply.Accepted then
            return "{""action"":""accept"",""value"":"
              & Quote (To_String (Reply.Value)) & "}";
         end if;
         return "{""action"":""cancel""}";
      end;
   end Authenticate_Shell;

   function Invoke_Hook
     (Params    : String;
      Callbacks : Session_Callbacks) return String
   is
      Hook_Type  : constant String := String_Member (Params, "hookType");
      Input_Json : constant String := Member (Params, "input");
      Input      : constant Subagent_Hook_Input :=
        (Session_Id         => U (String_Member (Params, "sessionId")),
         Agent_Name         => U (String_Member (Input_Json, "agentName")),
         Agent_Display_Name =>
           U (String_Member (Input_Json, "agentDisplayName")),
         Agent_Description  =>
           U (String_Member (Input_Json, "agentDescription")),
         Transcript_Path    =>
           U (String_Member (Input_Json, "transcriptPath")),
         Agent_Id           => U (String_Member (Input_Json, "agentId")),
         Agent_Type         => U (String_Member (Input_Json, "agentType")),
         Stop_Reason        => U (String_Member (Input_Json, "stopReason")),
         Response           => U (String_Member (Input_Json, "response")));
   begin
      if Hook_Type = "subagentStart"
        and then Callbacks.On_Subagent_Start /= null
      then
         declare
            Context : constant String := Callbacks.On_Subagent_Start.all (Input);
         begin
            if Context'Length > 0 then
               return "{""output"":{""additionalContext"":"
                 & Quote (Context) & "}}";
            end if;
         end;

      elsif Hook_Type = "subagentStop"
        and then Callbacks.On_Subagent_Stop /= null
      then
         declare
            Decision : constant Subagent_Stop_Decision :=
              Callbacks.On_Subagent_Stop.all (Input);
            Output   : Unbounded_String;
         begin
            if Decision.Block and then Length (Decision.Reason) > 0 then
               Output := U ("""decision"":""block"",""reason"":"
                            & Quote (To_String (Decision.Reason)));
            end if;
            if Length (Decision.Modified_Response) > 0 then
               if Length (Output) > 0 then
                  Append (Output, ",");
               end if;
               Append (Output, """modifiedResponse"":"
                               & Quote (To_String (Decision.Modified_Response)));
            end if;
            if Length (Output) > 0 then
               return "{""output"":{" & To_String (Output) & "}}";
            end if;
         end;
      end if;

      --  No handler for this hook type: no output.
      return "{}";
   end Invoke_Hook;

   --  Wire form of an ask_user answer: answer, wasFreeform and, only when
   --  images were attached, attachments (each {"type":"image",...}).
   function User_Input_Reply
     (Reply : User_Input_Image_Response) return String
   is
      Json           : Unbounded_String :=
        U ("{""answer"":" & Quote (To_String (Reply.Answer))
           & ",""wasFreeform"":"
           & (if Reply.Was_Freeform then "true" else "false"));
      Is_First_Image : Boolean := True;
   begin
      if not Reply.Attachments.Is_Empty then
         Append (Json, ",""attachments"":[");
         for Image_Attachment of Reply.Attachments loop
            if not Is_First_Image then
               Append (Json, ",");
            end if;
            Is_First_Image := False;
            Append (Json, "{""type"":""image"",""data"":"
                          & Quote (To_String (Image_Attachment.Data))
                          & ",""mimeType"":"
                          & Quote (To_String (Image_Attachment.Mime_Type)));
            if Length (Image_Attachment.Description) > 0 then
               Append (Json, ",""description"":"
                             & Quote (To_String (Image_Attachment.Description)));
            end if;
            if Length (Image_Attachment.Display_Name) > 0 then
               Append (Json, ",""displayName"":"
                             & Quote (To_String (Image_Attachment.Display_Name)));
            end if;
            Append (Json, "}");
         end loop;
         Append (Json, "]");
      end if;
      Append (Json, "}");
      return To_String (Json);
   end User_Input_Reply;

   --  Answer a userInput.request (ask_user) with the session's handler: the
   --  image handler when one is registered, otherwise the text handler.  The
   --  request's imageAttachmentConstraints, requestId and _meta are passed
   --  through.
   function Ask_User
     (Params    : String;
      Callbacks : Session_Callbacks;
      Error     : in out Unbounded_String) return String
   is
      Constraints : constant String :=
        Member (Params, "imageAttachmentConstraints");
      Request     : User_Input_Request;
   begin
      if Callbacks.User_Input = null
        and then Callbacks.User_Input_Image = null
      then
         Error := U ("User input requested but no handler registered");
         return "";
      end if;

      Request.Question       := U (String_Member (Params, "question"));
      Request.Session_Id     := U (String_Member (Params, "sessionId"));
      Request.Choices_Json   := U (Member (Params, "choices"));
      Request.Allow_Freeform := Member (Params, "allowFreeform") /= "false";
      Request.Request_Id     := U (String_Member (Params, "requestId"));
      Request.Meta_Json      := U (Member (Params, "_meta"));
      if Constraints'Length > 0 and then Constraints (Constraints'First) = '{'
      then
         Request.Image_Attachment_Constraints :=
           (Present                 => True,
            Allowed_Mime_Types_Json =>
              U (Member (Constraints, "allowedMimeTypes")),
            Max_Bytes_Per_Image     =>
              Natural_Member (Constraints, "maxBytesPerImage"),
            Max_Count               =>
              Natural_Member (Constraints, "maxCount"));
      end if;

      if Callbacks.User_Input_Image /= null then
         return User_Input_Reply (Callbacks.User_Input_Image.all (Request));
      end if;

      declare
         Text_Reply : constant User_Input_Response :=
           Callbacks.User_Input.all (Request);
      begin
         return User_Input_Reply
           ((Answer       => Text_Reply.Answer,
             Was_Freeform => Text_Reply.Was_Freeform,
             Attachments  => <>));
      end;
   end Ask_User;

   --  Answer an exitPlanMode.request: approved unless the handler declines
   --  (no handler approves, like the reference SDK).
   function Exit_Plan_Reply
     (Params    : String;
      Callbacks : Session_Callbacks) return String is
   begin
      if Callbacks.Exit_Plan = null
        or else Callbacks.Exit_Plan.all (Params)
      then
         return "{""approved"":true}";
      end if;
      return "{""approved"":false}";
   end Exit_Plan_Reply;

   function Long_Image (V : Long_Long_Integer) return String is
      Img : constant String := Long_Long_Integer'Image (V);
   begin
      return (if Img (Img'First) = ' ' then Img (Img'First + 1 .. Img'Last)
              else Img);
   end Long_Image;

   --  Answer a hostPolicy.preCheck request with the session's handler.
   function Host_Policy_Reply
     (Params    : String;
      Callbacks : Session_Callbacks) return String
   is
      Revision_Raw : constant String := Member (Params, "policyRevision");
      Request      : Host_Policy_Pre_Check_Request;
   begin
      Request.Session_Id := U (String_Member (Params, "sessionId"));
      Request.Request_Id := U (String_Member (Params, "requestId"));
      Request.Permission_Request_Json := U (Member (Params, "permissionRequest"));
      Request.Prompt_Request_Json := U (Member (Params, "promptRequest"));
      Request.Agent_Mode := U (String_Member (Params, "agentMode"));
      if Revision_Raw'Length > 0 then
         begin
            Request.Policy_Revision := Long_Long_Integer'Value (Revision_Raw);
         exception
            when Constraint_Error =>
               Request.Policy_Revision := 0;
         end;
      end if;

      declare
         Reply : constant Host_Policy_Pre_Check_Result :=
           Callbacks.Host_Policy.all (Request);
      begin
         return "{""decision"":"
           & (case Reply.Decision is
                 when Host_Policy_Approve => """approve""",
                 when Host_Policy_Defer   => """defer""")
           & ",""policyRevision"":" & Long_Image (Reply.Policy_Revision) & "}";
      end;
   end Host_Policy_Reply;

   function Network_Reply (Method : String; Params : String) return String is
   begin
      if Method = "network.resolveProxy"
        and then Network_Callbacks.Resolve_Proxy /= null
      then
         declare
            Proxy : constant String :=
              Network_Callbacks.Resolve_Proxy.all (String_Member (Params, "url"));
         begin
            if Proxy'Length > 0 then
               return "{""proxy"":" & Quote (Proxy) & "}";
            end if;
         end;

      elsif Method = "network.authenticateNegotiate"
        and then Network_Callbacks.Authenticate_Negotiate /= null
      then
         declare
            Token : constant String :=
              Network_Callbacks.Authenticate_Negotiate.all
                (String_Member (Params, "spn"));
         begin
            if Token'Length > 0 then
               return "{""token"":" & Quote (Token) & "}";
            end if;
         end;

      elsif Method = "network.authenticateBasic"
        and then Network_Callbacks.Authenticate_Basic /= null
      then
         declare
            Credentials : constant Basic_Credentials :=
              Network_Callbacks.Authenticate_Basic.all
                (String_Member (Params, "proxy"),
                 String_Member (Params, "realm"),
                 Bool_Member (Params, "previousRejected"));
         begin
            if Length (Credentials.Username) > 0 then
               return "{""username"":"
                 & Quote (To_String (Credentials.Username))
                 & ",""password"":"
                 & Quote (To_String (Credentials.Password)) & "}";
            end if;
         end;
      end if;

      --  Declined: let the runtime fall back to its default behavior.
      return "{}";
   end Network_Reply;

   --  -------------------------------------------------------------------
   --  Dispatch
   --  -------------------------------------------------------------------

   procedure Dispatch
     (Method  : String;
      Params  : String;
      Result  : out Unbounded_String;
      Error   : out Unbounded_String;
      Handled : out Boolean)
   is
      Session_Id : constant String := String_Member (Params, "sessionId");
      Callbacks  : Session_Callbacks;
   begin
      Result  := Null_Unbounded_String;
      Error   := Null_Unbounded_String;
      Handled := True;

      if Sessions.Contains (Session_Id) then
         Callbacks := Sessions.Element (Session_Id);
      end if;

      if Method = "gitHubToken.getToken" then
         Result := U (Get_GitHub_Token (Params, Error));

      elsif Method = "shellAuthentication.request" then
         Result := U (Authenticate_Shell (Params, Callbacks));

      elsif Method = "shellAuthentication.cancel" then
         --  Prompts are answered synchronously, so nothing is pending.
         Result := U ("{}");

      elsif Method = "memoryStore.store" then
         if Callbacks.Store_Memory = null then
            Error := U ("Memory store owner is unavailable");
         else
            Callbacks.Store_Memory.all
              ((Session_Id     => U (Session_Id),
                Subject        => U (String_Member (Params, "subject")),
                Fact           => U (String_Member (Params, "fact")),
                Citations_Json => U (Member (Params, "citations")),
                Reason         => U (String_Member (Params, "reason"))));
            Result := U ("null");
         end if;

      elsif Method = "hooks.invoke" then
         Result := U (Invoke_Hook (Params, Callbacks));

      elsif Method = "userInput.request" then
         Result := U (Ask_User (Params, Callbacks, Error));

      elsif Method = "exitPlanMode.request" then
         Result := U (Exit_Plan_Reply (Params, Callbacks));

      elsif Method = "hostPolicy.preCheck" then
         --  Unknown sessions have no handler either.
         if Callbacks.Host_Policy = null then
            Error := Copilot.JSON_RPC.Coded_Error
              (Copilot.JSON_RPC.Error_Code_Invalid_Request,
               "Host policy pre-check owner is unavailable");
         else
            Result := U (Host_Policy_Reply (Params, Callbacks));
         end if;

      elsif Method = "network.resolveProxy"
        or else Method = "network.authenticateNegotiate"
        or else Method = "network.authenticateBasic"
      then
         Result := U (Network_Reply (Method, Params));

      else
         Handled := False;
      end if;
   end Dispatch;

end Copilot.Callbacks;
