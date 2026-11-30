! -------------------------------------------------------------------------------------
!  Copyright (c) Microsoft Corporation. All rights reserved.
! -------------------------------------------------------------------------------------

!> Session management for the Copilot SDK.
!! Wraps a single conversation session with send, receive, and event handling.
!! Protocol 4 requests reach the session as broadcast session events, answered with session
!! RPCs: external_tool.requested (session.tools.handlePendingToolCall), permission.requested
!! (session.permissions.handlePendingPermissionRequest), elicitation.requested
!! (session.ui.handlePendingElicitation), command.execute (session.commands.handlePendingCommand)
!! and mcp.oauth_required (session.mcp.oauth.handlePendingRequest). Callbacks run in the
!! calling program while send_and_wait (or another call) waits for messages.
module copilot_session_module
  use iso_fortran_env, only: int64
  use copilot_types
  use copilot_jsonrpc
  use copilot_json, only: json_get_raw, json_get_path, json_get_string, json_get_logical, json_get_integer, &
                          json_quote, json_is_object, json_is_string, json_unescape
  implicit none
  private

  public :: copilot_session_type, copilot_session_create
  public :: session_event_handler
  public :: network_request_result
  public :: parse_session_event

  integer, parameter :: MAX_HANDLERS = 64

  !> Procedure pointer interface for event handlers.
  abstract interface
    subroutine session_event_handler(event, user_data)
      import :: session_event
      type(session_event), intent(in) :: event
      class(*), intent(inout), optional :: user_data
    end subroutine session_event_handler
  end interface

  !> Procedure pointer interface for exit-plan-mode handlers.
  abstract interface
    subroutine exit_plan_mode_callback_interface(request, response, user_data)
      import :: exit_plan_mode_request_t, exit_plan_mode_response_t
      type(exit_plan_mode_request_t), intent(in) :: request
      type(exit_plan_mode_response_t), intent(out) :: response
      class(*), intent(inout), optional :: user_data
    end subroutine exit_plan_mode_callback_interface
  end interface

  !> Internal event handler entry.
  type :: handler_entry
    integer :: id = 0
    character(len=:), allocatable :: event_filter
    procedure(session_event_handler), pointer, nopass :: callback => null()
    logical :: active = .false.
  end type handler_entry

  !> A tool callback (see copilot_session_type%tool_callbacks).
  type :: tool_slot
    procedure(tool_callback_interface), pointer, nopass :: callback => null()
  end type tool_slot

  !> A command handler (see copilot_session_type%command_handlers).
  type :: command_slot
    procedure(command_handler_interface), pointer, nopass :: handler => null()
  end type command_slot

  !> MCP auth handlers (session_config%on_mcp_auth_request) by session id. They live at
  !! module level and are never copied or deallocated: their interface returns an allocatable
  !! string, and some gfortran versions free such procedure pointer components when the
  !! object holding them is copied or deallocated.
  type :: mcp_auth_route
    character(len=256) :: session_id = ''
    procedure(mcp_auth_handler_interface), pointer, nopass :: handler => null()
  end type mcp_auth_route

  integer, parameter :: MAX_MCP_AUTH_ROUTES = 64
  type(mcp_auth_route), save :: mcp_auth_routes(MAX_MCP_AUTH_ROUTES)

  !> Represents a single Copilot session.
  type :: copilot_session_type
    character(len=:), allocatable :: session_id
    character(len=:), allocatable :: workspace_path
    type(jsonrpc_client), pointer :: rpc => null()
    logical :: is_active = .false.
    integer :: handler_count = 0
    integer :: next_handler_id = 1
    type(handler_entry) :: handlers(MAX_HANDLERS)
    procedure(exit_plan_mode_callback_interface), pointer, nopass :: exit_plan_mode_handler => null()
    !> Message of the last JSON-RPC error returned for this session.
    character(len=:), allocatable :: last_error
    !> GitHub token provider registered for this session (answers gitHubToken.getToken).
    character(len=:), allocatable :: github_token_registration_id
    procedure(github_token_provider_interface), pointer, nopass :: github_token_provider => null()
    !> Sub-agent lifecycle hooks (hooks.invoke).
    procedure(subagent_start_hook_interface), pointer, nopass :: on_subagent_start => null()
    procedure(subagent_stop_hook_interface), pointer, nopass :: on_subagent_stop => null()
    !> Shell authentication prompt handler (shellAuthentication.request).
    procedure(shell_authentication_handler_interface), pointer, nopass :: on_shell_authentication_request => null()
    !> Memory store callback (memoryStore.store).
    procedure(store_memory_handler_interface), pointer, nopass :: on_store_memory => null()
    !> Ask-user handler (userInput.request).
    procedure(user_input_handler_interface), pointer, nopass :: on_user_input_request => null()
    !> The client's network callbacks, so network.* requests are answered while waiting.
    type(network_options) :: network
    !> Shell authentication request ids cancelled by the runtime (newline separated).
    character(len=:), allocatable :: cancelled_shell_auth_ids
    !> Protocol 4 event handlers from the session configuration. Tool and command callbacks
    !! are kept as names plus procedure-pointer-only slots: some gfortran versions corrupt
    !! the heap when copying arrays of types that mix procedure pointers and allocatable
    !! components, and sessions are copied (the client tracks a copy for request routing).
    character(len=256), allocatable, private :: tool_names(:)
    type(tool_slot), allocatable, private :: tool_callbacks(:)
    character(len=256), allocatable, private :: command_names(:)
    type(command_slot), allocatable, private :: command_handlers(:)
    procedure(permission_handler_interface), pointer, nopass :: on_permission_request => null()
    procedure(elicitation_handler_interface), pointer, nopass :: on_elicitation_request => null()
    !> Host policy pre-check callback (hostPolicy.preCheck).
    procedure(host_policy_pre_check_handler_interface), pointer, nopass :: on_host_policy_pre_check => null()
    !> External tool requests whose callback is running, and the ones the runtime completed
    !! meanwhile (newline separated request ids).
    character(len=:), allocatable :: running_tool_requests
    character(len=:), allocatable :: cancelled_tool_requests
  contains
    procedure :: send           => session_send
    procedure :: send_and_wait  => session_send_and_wait
    procedure :: abort           => session_abort
    procedure :: disconnect      => session_disconnect
    procedure :: detach          => session_detach
    procedure :: destroy         => session_destroy
    procedure :: on              => session_on
    procedure :: off             => session_off
    procedure :: dispatch_event  => session_dispatch_event
    procedure :: get_metadata    => session_get_metadata
    procedure :: register_exit_plan_mode => session_register_exit_plan_mode
    procedure :: configure       => session_configure
    procedure :: switch_auto_tier => session_switch_auto_tier
    procedure :: recheck_policy_helper => session_recheck_policy_helper
    procedure :: set_permission_mode => session_set_permission_mode
    procedure :: get_permission_capabilities => session_get_permission_capabilities
    procedure :: configure_permissions => session_configure_permissions
    procedure :: owns_github_token_registration => session_owns_github_token_registration
    procedure :: answer_request  => session_answer_request
    procedure :: handle_server_request => session_handle_server_request
    procedure :: process_event_message => session_process_event_message
  end type copilot_session_type

contains

  ! --------------------------------------------------------------------------
  ! Constructor
  ! --------------------------------------------------------------------------

  !> Create a new session object (does not make the RPC call).
  subroutine copilot_session_create(session, sid, rpc)
    type(copilot_session_type), intent(out) :: session
    character(len=*), intent(in) :: sid
    type(jsonrpc_client), target, intent(in) :: rpc

    session%session_id = sid
    session%rpc => rpc
    session%is_active = .true.
    session%handler_count = 0
    session%next_handler_id = 1
  end subroutine copilot_session_create

  ! --------------------------------------------------------------------------
  ! Event subscription
  ! --------------------------------------------------------------------------

  !> Subscribe to session events. Returns a handler ID for later removal.
  function session_on(self, event_type, callback) result(handler_id)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: event_type
    procedure(session_event_handler) :: callback
    integer :: handler_id

    handler_id = -1
    if (self%handler_count >= MAX_HANDLERS) return

    self%handler_count = self%handler_count + 1
    handler_id = self%next_handler_id
    self%next_handler_id = self%next_handler_id + 1

    self%handlers(self%handler_count)%id = handler_id
    self%handlers(self%handler_count)%event_filter = event_type
    self%handlers(self%handler_count)%callback => callback
    self%handlers(self%handler_count)%active = .true.
  end function session_on

  !> Unsubscribe from session events by handler ID.
  subroutine session_off(self, handler_id)
    class(copilot_session_type), intent(inout) :: self
    integer, intent(in) :: handler_id
    integer :: i

    do i = 1, self%handler_count
      if (self%handlers(i)%id == handler_id) then
        self%handlers(i)%active = .false.
        self%handlers(i)%callback => null()
        exit
      end if
    end do
  end subroutine session_off

  !> Dispatch an event to all matching handlers.
  subroutine session_dispatch_event(self, event)
    class(copilot_session_type), intent(inout) :: self
    type(session_event), intent(in) :: event
    integer :: i

    do i = 1, self%handler_count
      if (.not. self%handlers(i)%active) cycle
      if (.not. associated(self%handlers(i)%callback)) cycle

      ! Match wildcard (empty filter) or exact event type
      if (.not. allocated(self%handlers(i)%event_filter)) then
        call self%handlers(i)%callback(event)
      else if (len_trim(self%handlers(i)%event_filter) == 0) then
        call self%handlers(i)%callback(event)
      else if (self%handlers(i)%event_filter == event%event_type) then
        call self%handlers(i)%callback(event)
      end if
    end do
  end subroutine session_dispatch_event

  ! --------------------------------------------------------------------------
  ! Messaging
  ! --------------------------------------------------------------------------

  !> Send a message to the session (fire-and-forget).
  subroutine session_send(self, opts, iostat)
    class(copilot_session_type), intent(inout) :: self
    type(send_options), intent(in) :: opts
    integer, intent(out) :: iostat
    integer :: req_id
    character(len=:), allocatable :: params

    params = build_send_params(self%session_id, opts)
    call self%rpc%send_request('session.send', params, req_id, iostat)
  end subroutine session_send

  !> Send a message and block until the session is idle (session.idle from the main agent).
  !! While waiting, session events are dispatched: protocol 4 requests (tools, permissions,
  !! elicitation, commands, MCP OAuth) are answered with the session's handlers, then the
  !! handlers registered with on() run. Server-to-client requests (hooks, shell authentication,
  !! memory store, ask-user, host policy pre-check, GitHub token, network) are answered with
  !! the session's callbacks. result_out%message is the main agent's last assistant message.
  !! timeout_ms limits the wait (wall clock); without it the call waits until the session is
  !! idle, reports an error, or the connection ends.
  subroutine session_send_and_wait(self, opts, result_out, timeout_ms)
    class(copilot_session_type), intent(inout) :: self
    type(send_options), intent(in) :: opts
    type(send_and_wait_result), intent(out) :: result_out
    integer, intent(in), optional :: timeout_ms
    integer :: send_id, ios, wait_ms, kind
    integer(int64) :: start, now, rate
    character(len=:), allocatable :: msg, error_json, data_json
    type(session_event) :: evt
    logical :: from_queue, is_error, found

    result_out%message = ''
    result_out%is_error = .false.
    if (.not. associated(self%rpc)) then
      result_out%is_error = .true.
      result_out%error_message = 'Session is not connected'
      return
    end if

    call self%rpc%send_request('session.send', build_send_params(self%session_id, opts), send_id, ios)
    if (ios /= 0) then
      result_out%is_error = .true.
      result_out%error_message = 'Failed to send message'
      return
    end if

    call system_clock(start, rate)
    do
      wait_ms = -1
      if (present(timeout_ms)) then
        call system_clock(now)
        wait_ms = timeout_ms - int((now - start) * 1000_int64 / max(rate, 1_int64))
        if (wait_ms <= 0) then
          result_out%is_error = .true.
          result_out%error_message = 'Timeout waiting for session.idle'
          return
        end if
      end if
      call self%rpc%take_event(self%session_id, msg, from_queue)
      if (.not. from_queue) then
        call self%rpc%read_message(msg, ios, wait_ms)
        if (ios == JSONRPC_READ_TIMEOUT) then
          result_out%is_error = .true.
          result_out%error_message = 'Timeout waiting for session.idle'
          return
        else if (ios /= 0) then
          result_out%is_error = .true.
          result_out%error_message = 'Connection to the Copilot CLI closed while waiting for session.idle'
          return
        end if
        kind = jsonrpc_message_kind(msg)
        if (kind == JSONRPC_KIND_RESPONSE) then
          if (jsonrpc_response_id(msg) == send_id) then
            call jsonrpc_response_error(msg, error_json, is_error)
            if (is_error) then
              result_out%is_error = .true.
              result_out%error_message = jsonrpc_error_message(error_json)
              self%last_error = result_out%error_message
              return
            end if
          end if
          cycle
        else if (kind == JSONRPC_KIND_REQUEST) then
          call answer_or_reject(self, msg)
          cycle
        else if (kind /= JSONRPC_KIND_NOTIFICATION) then
          cycle
        end if
        if (json_get_string(msg, 'method') /= 'session.event') cycle
        if (event_session_id(msg) /= self%session_id) then
          call self%rpc%queue_event(msg)
          cycle
        end if
      end if

      call self%process_event_message(msg, evt)
      ! Sub-agent events never end the main turn.
      if (allocated(evt%agent_id)) then
        if (len(evt%agent_id) > 0) cycle
      end if
      select case (evt%event_type)
      case ('assistant.message')
        call json_get_path(msg, 'params.event.data', data_json, found)
        if (found) result_out%message = json_get_string(data_json, 'content')
      case ('session.idle')
        return
      case ('session.error')
        result_out%is_error = .true.
        result_out%error_message = 'session.error'
        call json_get_path(msg, 'params.event.data', data_json, found)
        if (found) result_out%error_message = json_get_string(data_json, 'message')
        return
      end select
    end do
  end subroutine session_send_and_wait

  ! --------------------------------------------------------------------------
  ! Session lifecycle
  ! --------------------------------------------------------------------------

  !> Abort the current processing in this session.
  !! A failure arrives as a JSON-RPC error and is reported through iostat.
  subroutine session_abort(self, iostat)
    class(copilot_session_type), intent(inout) :: self
    integer, intent(out) :: iostat
    character(len=:), allocatable :: response

    call session_request(self, 'session.abort', session_id_params(self), response, iostat)
  end subroutine session_abort

  !> Disconnect this session: detach it from this connection (session.detach) and release
  !! its callbacks. Its state stays on disk, so it can be resumed later.
  subroutine session_disconnect(self, iostat)
    class(copilot_session_type), intent(inout) :: self
    integer, intent(out) :: iostat
    call self%detach(iostat)
  end subroutine session_disconnect

  !> Detach from the session (session.detach) and release its callbacks, including the
  !! GitHub token provider registration.
  subroutine session_detach(self, iostat)
    class(copilot_session_type), intent(inout) :: self
    integer, intent(out) :: iostat
    character(len=:), allocatable :: response, result_json
    logical :: found

    call session_request(self, 'session.detach', session_id_params(self), response, iostat)
    if (iostat /= 0) return
    call json_get_raw(response, 'result', result_json, found)
    if (found) then
      if (.not. json_get_logical(result_json, 'success', .true.)) then
        self%last_error = 'Failed to detach session ' // self%session_id // ': ' // &
                          json_get_string(result_json, 'error')
        iostat = COPILOT_IOSTAT_RPC_ERROR
        return
      end if
    end if
    call release_session(self)
  end subroutine session_detach

  !> Destroy the session on the server.
  subroutine session_destroy(self, iostat)
    class(copilot_session_type), intent(inout) :: self
    integer, intent(out) :: iostat
    integer :: req_id
    character(len=:), allocatable :: params

    params = '{"sessionId":"' // self%session_id // '"}'
    call self%rpc%send_request('session.destroy', params, req_id, iostat)
    call release_session(self)
  end subroutine session_destroy

  !> Request an Auto routing tier for the 'auto' model (session.model.switchAutoTier).
  !! Pass an AUTO_TIER_* constant, or '' to return to provider-default routing.
  subroutine session_switch_auto_tier(self, tier, iostat)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: tier
    integer, intent(out) :: iostat
    character(len=:), allocatable :: params, response

    params = '{"sessionId":' // json_quote(self%session_id) // ',"autoTier":'
    if (len_trim(tier) == 0) then
      params = params // 'null}'
    else
      params = params // json_quote(trim(tier)) // '}'
    end if
    call session_request(self, 'session.model.switchAutoTier', params, response, iostat)
  end subroutine session_switch_auto_tier

  !> Re-run the managed-settings Policy Helper for this session
  !! (session.managedSettings.recheckPolicyHelper). Returns the resolved settings snapshot as
  !! JSON and, when present, the Policy Helper failure it reports.
  subroutine session_recheck_policy_helper(self, snapshot_json, iostat, failure, has_failure)
    class(copilot_session_type), intent(inout) :: self
    character(len=:), allocatable, intent(out) :: snapshot_json
    integer, intent(out) :: iostat
    type(policy_helper_failure), intent(out), optional :: failure
    logical, intent(out), optional :: has_failure
    type(policy_helper_failure) :: parsed
    character(len=:), allocatable :: response
    logical :: found

    snapshot_json = ''
    if (present(has_failure)) has_failure = .false.
    call session_request(self, 'session.managedSettings.recheckPolicyHelper', &
                         session_id_params(self), response, iostat)
    if (iostat /= 0) return
    call json_get_raw(response, 'result', snapshot_json, found)
    if (.not. found) snapshot_json = ''
    call parse_policy_helper_failure(snapshot_json, parsed, found)
    if (present(failure)) failure = parsed
    if (present(has_failure)) has_failure = found
  end subroutine session_recheck_policy_helper

  !> Set the session permission mode (session.permissions.setMode). outcome%reason explains a
  !! refusal when known (PERMISSION_MODE_REFUSAL_MANAGED_POLICY).
  subroutine session_set_permission_mode(self, mode, outcome, iostat)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: mode
    type(permission_mode_set_result), intent(out) :: outcome
    integer, intent(out) :: iostat
    character(len=:), allocatable :: params, response, result_json, text
    logical :: found

    params = '{"sessionId":' // json_quote(self%session_id) // ',"mode":' // json_quote(trim(mode)) // '}'
    call session_request(self, 'session.permissions.setMode', params, response, iostat)
    if (iostat /= 0) return
    call json_get_raw(response, 'result', result_json, found)
    if (.not. found) return
    outcome%success = json_get_logical(result_json, 'success', .false.)
    outcome%mode = json_get_string(result_json, 'mode')
    text = json_get_string(result_json, 'reason', found)
    if (found) outcome%reason = text
  end subroutine session_set_permission_mode

  !> Fetch metadata for this session from the server.
  subroutine session_get_metadata(self, meta, iostat)
    class(copilot_session_type), intent(inout) :: self
    type(session_metadata), intent(out) :: meta
    integer, intent(out) :: iostat
    integer :: req_id
    character(len=:), allocatable :: params

    params = '{"sessionId":"' // self%session_id // '"}'
    call self%rpc%send_request('session.getMessages', params, req_id, iostat)
    meta%session_id = self%session_id
    meta%status = 'active'
  end subroutine session_get_metadata

  ! --------------------------------------------------------------------------
  ! Internal helpers
  ! --------------------------------------------------------------------------

  !> Build the JSON params for session.send.
  function build_send_params(session_id, opts) result(params)
    character(len=*), intent(in) :: session_id
    type(send_options), intent(in) :: opts
    character(len=:), allocatable :: params

    params = '{"sessionId":' // json_quote(session_id)
    if (allocated(opts%message)) then
      params = params // ',"prompt":' // json_quote(opts%message)
    end if
    if (allocated(opts%command)) then
      params = params // ',"command":"' // opts%command // '"'
    end if
    if (allocated(opts%agent_mode)) then
      params = params // ',"agentMode":"' // opts%agent_mode // '"'
    end if
    if (allocated(opts%display_prompt)) then
      params = params // ',"displayPrompt":"' // opts%display_prompt // '"'
    end if
    if (allocated(opts%request_headers_json)) then
      params = params // ',"requestHeaders":' // opts%request_headers_json
    end if
    if (allocated(opts%source)) then
      params = params // ',"source":' // json_quote(opts%source)
    end if
    if (allocated(opts%response_schema_json)) then
      params = params // ',"responseFormat":{"type":"json_schema","jsonSchema":' // &
               '{"name":"response","strict":true,"schema":' // opts%response_schema_json // '}}'
    end if
    if (allocated(opts%client_turn_id)) then
      params = params // ',"clientTurnId":' // json_quote(opts%client_turn_id)
    end if
    params = params // '}'
  end function build_send_params

  !> Register a handler for exit-plan-mode requests.
  subroutine session_register_exit_plan_mode(self, handler)
    class(copilot_session_type), intent(inout) :: self
    procedure(exit_plan_mode_callback_interface) :: handler
    self%exit_plan_mode_handler => handler
  end subroutine session_register_exit_plan_mode

  ! --------------------------------------------------------------------------
  ! Session callbacks and server-to-client requests
  ! --------------------------------------------------------------------------

  !> Attach the session-scoped callbacks of a session configuration, the client's network
  !! callbacks, and the GitHub token provider registration id generated for this session.
  subroutine session_configure(self, config, network, github_token_registration_id)
    class(copilot_session_type), intent(inout) :: self
    type(session_config), intent(in), optional :: config
    type(network_options), intent(in), optional :: network
    character(len=*), intent(in), optional :: github_token_registration_id
    integer :: i

    if (present(config)) then
      self%github_token_provider => config%github_token_provider
      self%on_subagent_start => config%on_subagent_start
      self%on_subagent_stop => config%on_subagent_stop
      self%on_shell_authentication_request => config%on_shell_authentication_request
      self%on_store_memory => config%on_store_memory
      self%on_user_input_request => config%on_user_input_request
      if (allocated(config%tools)) call keep_tools(self, config%tools)
      if (allocated(config%commands)) call keep_commands(self, config%commands)
      self%on_permission_request => config%on_permission_request
      self%on_elicitation_request => config%on_elicitation_request
      if (associated(config%on_mcp_auth_request) .and. allocated(self%session_id)) then
        i = mcp_auth_slot(self%session_id)
        if (i > 0) mcp_auth_routes(i)%handler => config%on_mcp_auth_request
      end if
      if (allocated(config%host_policy_pre_check)) then
        self%on_host_policy_pre_check => config%host_policy_pre_check%on_request
      end if
    end if
    if (present(network)) self%network = network
    if (present(github_token_registration_id)) then
      if (len(github_token_registration_id) > 0) then
        self%github_token_registration_id = github_token_registration_id
      end if
    end if
  end subroutine session_configure

  !> True when this active session registered the given GitHub token provider id.
  function session_owns_github_token_registration(self, registration_id) result(owns)
    class(copilot_session_type), intent(in) :: self
    character(len=*), intent(in) :: registration_id
    logical :: owns

    owns = .false.
    if (.not. self%is_active) return
    if (.not. associated(self%github_token_provider)) return
    if (.not. allocated(self%github_token_registration_id)) return
    owns = self%github_token_registration_id == registration_id .and. &
           len(self%github_token_registration_id) == len(registration_id)
  end function session_owns_github_token_registration

  !> Compute the reply to a server-to-client request addressed to this session:
  !! gitHubToken.getToken, hooks.invoke, shellAuthentication.request,
  !! shellAuthentication.cancel, memoryStore.store, userInput.request, exitPlanMode.request,
  !! hostPolicy.preCheck, and network.* callbacks.
  !! handled is .false. for other methods or requests for another session.
  !! On a callback failure error_text is set instead of result_json, and error_code (when
  !! present) is the JSON-RPC error code to answer with.
  subroutine session_answer_request(self, method, params, handled, result_json, error_text, error_code)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: method, params
    logical, intent(out) :: handled
    character(len=:), allocatable, intent(out) :: result_json, error_text
    integer, intent(out), optional :: error_code
    character(len=:), allocatable :: target_session
    logical :: found

    handled = .true.
    result_json = 'null'
    error_text = ''
    if (present(error_code)) error_code = JSONRPC_INTERNAL_ERROR

    select case (method)
    case ('hooks.invoke', 'shellAuthentication.request', 'shellAuthentication.cancel', &
          'memoryStore.store', 'userInput.request', 'exitPlanMode.request', 'hostPolicy.preCheck')
      target_session = json_get_string(params, 'sessionId', found)
      if (found .and. allocated(self%session_id)) then
        if (target_session /= self%session_id) then
          handled = .false.
          return
        end if
      end if
    end select

    select case (method)
    case ('gitHubToken.getToken')
      call answer_github_token(self, params, result_json, error_text)
    case ('hooks.invoke')
      call answer_hooks_invoke(self, params, result_json)
    case ('shellAuthentication.request')
      call answer_shell_authentication(self, params, result_json)
    case ('shellAuthentication.cancel')
      ! Requests are answered synchronously, so only a request that has not been read yet
      ! can still be pending: remember the id and decline it when it arrives.
      call remember_cancelled_shell_auth(self, json_get_string(params, 'requestId'))
      result_json = '{}'
    case ('memoryStore.store')
      call answer_memory_store(self, params, result_json, error_text)
    case ('userInput.request')
      call answer_user_input(self, params, result_json, error_text)
    case ('exitPlanMode.request')
      call answer_exit_plan_mode(self, params, result_json)
    case ('hostPolicy.preCheck')
      if (.not. self%is_active .or. .not. associated(self%on_host_policy_pre_check)) then
        error_text = 'Host policy pre-check owner is unavailable'
        if (present(error_code)) error_code = JSONRPC_INVALID_REQUEST
      else
        call answer_host_policy_pre_check(self, params, result_json)
      end if
    case default
      call network_request_result(self%network, method, params, handled, result_json, error_text)
    end select
  end subroutine session_answer_request

  !> Answer a server-to-client JSON-RPC request with this session's callbacks and write the
  !! response. handled is .false. when the message is not a request this session answers.
  subroutine session_handle_server_request(self, message, handled, iostat)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: message
    logical, intent(out) :: handled
    integer, intent(out) :: iostat
    character(len=:), allocatable :: params, result_json, error_text, id_json
    integer :: error_code
    logical :: found

    iostat = 0
    handled = .false.
    if (.not. is_server_request(message)) return
    call json_get_raw(message, 'params', params, found)
    if (.not. found) params = '{}'
    call self%answer_request(json_get_string(message, 'method'), params, handled, result_json, error_text, &
                             error_code)
    if (.not. handled) return
    if (.not. associated(self%rpc)) return
    id_json = jsonrpc_extract_raw_id(message)
    if (len(error_text) > 0) then
      call self%rpc%send_error_response(id_json, error_code, error_text, iostat)
    else
      call self%rpc%send_response(id_json, result_json, iostat)
    end if
  end subroutine session_handle_server_request

  !> Compute the reply to a network.* callback request using the given network callbacks.
  subroutine network_request_result(network, method, params, handled, result_json, error_text)
    type(network_options), intent(in) :: network
    character(len=*), intent(in) :: method, params
    logical, intent(out) :: handled
    character(len=:), allocatable, intent(out) :: result_json, error_text
    type(network_basic_auth_request) :: basic_request
    type(network_basic_credentials) :: credentials
    character(len=:), allocatable :: text
    logical :: found

    handled = .true.
    result_json = '{}'
    error_text = ''
    select case (method)
    case ('network.resolveProxy')
      if (.not. associated(network%resolve_proxy)) then
        error_text = 'No network resolveProxy callback is registered'
        return
      end if
      text = network%resolve_proxy(json_get_string(params, 'url'))
      if (len(text) > 0) result_json = '{"proxy":' // json_quote(text) // '}'
    case ('network.authenticateNegotiate')
      if (.not. associated(network%authenticate_negotiate)) then
        error_text = 'No network authenticateNegotiate callback is registered'
        return
      end if
      text = network%authenticate_negotiate(json_get_string(params, 'spn'))
      if (len(text) > 0) result_json = '{"token":' // json_quote(text) // '}'
    case ('network.authenticateBasic')
      if (.not. associated(network%authenticate_basic)) then
        error_text = 'No network authenticateBasic callback is registered'
        return
      end if
      basic_request%proxy = json_get_string(params, 'proxy')
      text = json_get_string(params, 'realm', found)
      if (found) basic_request%realm = text
      basic_request%previous_rejected = json_get_logical(params, 'previousRejected', .false.)
      credentials = network%authenticate_basic(basic_request)
      text = ''
      if (allocated(credentials%username)) text = text // ',"username":' // json_quote(credentials%username)
      if (allocated(credentials%password)) text = text // ',"password":' // json_quote(credentials%password)
      if (len(text) > 0) result_json = '{' // text(2:) // '}'
    case default
      handled = .false.
    end select
  end subroutine network_request_result

  !> Answer gitHubToken.getToken with this session's provider.
  subroutine answer_github_token(self, params, result_json, error_text)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: params
    character(len=:), allocatable, intent(inout) :: result_json, error_text
    type(github_token_provider_args) :: args
    type(github_token_result) :: token
    character(len=:), allocatable :: registration_id, text
    character(len=20) :: buf
    logical :: found

    registration_id = json_get_string(params, 'registrationId')
    if (.not. self%owns_github_token_registration(registration_id)) then
      error_text = 'No GitHub token provider registered for registration ID "' // registration_id // '"'
      return
    end if
    args%host = json_get_string(params, 'host')
    text = json_get_string(params, 'sessionId', found)
    if (found) then
      args%session_id = text
    else
      args%session_id = self%session_id
    end if
    args%reason = json_get_string(params, 'reason')
    token = self%github_token_provider(args)
    if (token%cancelled .or. .not. allocated(token%access_token)) then
      result_json = '{"kind":"cancelled"}'
      return
    end if
    write(buf, '(I0)') token%expires_in
    result_json = '{"kind":"token","accessToken":' // json_quote(token%access_token)
    if (allocated(token%token_type)) then
      result_json = result_json // ',"tokenType":' // json_quote(token%token_type)
    end if
    result_json = result_json // ',"expiresIn":' // trim(buf) // '}'
  end subroutine answer_github_token

  !> Answer hooks.invoke for the sub-agent lifecycle hooks; other hook types reply {}.
  subroutine answer_hooks_invoke(self, params, result_json)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: params
    character(len=:), allocatable, intent(inout) :: result_json
    type(subagent_start_input) :: start_input
    type(subagent_stop_input) :: stop_input
    type(subagent_start_output) :: start_output
    type(subagent_stop_output) :: stop_output
    character(len=:), allocatable :: hook_type, input_json, members
    logical :: found

    result_json = '{}'
    hook_type = json_get_string(params, 'hookType')
    call json_get_raw(params, 'input', input_json, found)
    if (.not. found) input_json = '{}'

    select case (hook_type)
    case ('subagentStart')
      if (.not. associated(self%on_subagent_start)) return
      call read_subagent_input(input_json, self%session_id, start_input)
      start_output = self%on_subagent_start(start_input)
      if (allocated(start_output%additional_context)) then
        result_json = '{"output":{"additionalContext":' // &
                      json_quote(start_output%additional_context) // '}}'
      end if
    case ('subagentStop')
      if (.not. associated(self%on_subagent_stop)) return
      call read_subagent_input(input_json, self%session_id, stop_input)
      stop_input%stop_reason = json_get_string(input_json, 'stopReason')
      stop_input%response = json_get_string(input_json, 'response')
      stop_output = self%on_subagent_stop(stop_input)
      members = ''
      if (allocated(stop_output%decision)) then
        members = members // ',"decision":' // json_quote(stop_output%decision)
      end if
      if (allocated(stop_output%reason)) then
        members = members // ',"reason":' // json_quote(stop_output%reason)
      end if
      if (allocated(stop_output%modified_response)) then
        members = members // ',"modifiedResponse":' // json_quote(stop_output%modified_response)
      end if
      if (len(members) > 0) result_json = '{"output":{' // members(2:) // '}}'
    end select
  end subroutine answer_hooks_invoke

  !> Fill the shared sub-agent hook input fields from the wire input object.
  subroutine read_subagent_input(input_json, default_session_id, input)
    character(len=*), intent(in) :: input_json, default_session_id
    class(subagent_start_input), intent(inout) :: input
    character(len=:), allocatable :: text
    logical :: found

    input%input_json = input_json
    text = json_get_string(input_json, 'sessionId', found)
    if (found) then
      input%session_id = text
    else
      input%session_id = default_session_id
    end if
    input%working_directory = json_get_string(input_json, 'cwd')
    input%transcript_path = json_get_string(input_json, 'transcriptPath')
    input%agent_name = json_get_string(input_json, 'agentName')
    text = json_get_string(input_json, 'agentDisplayName', found)
    if (found) input%agent_display_name = text
    text = json_get_string(input_json, 'agentDescription', found)
    if (found) input%agent_description = text
    text = json_get_string(input_json, 'agentId', found)
    if (found) input%agent_id = text
    text = json_get_string(input_json, 'agentType', found)
    if (found) input%agent_type = text
    text = json_get_string(input_json, 'parentAgentId', found)
    if (found) input%parent_agent_id = text
  end subroutine read_subagent_input

  !> Answer shellAuthentication.request: {action:"accept", value} or {action:"cancel"}.
  subroutine answer_shell_authentication(self, params, result_json)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: params
    character(len=:), allocatable, intent(inout) :: result_json
    type(shell_authentication_request) :: request
    type(shell_authentication_result) :: answer

    result_json = '{"action":"cancel"}'
    request%request_id = json_get_string(params, 'requestId')
    if (shell_auth_was_cancelled(self, request%request_id)) return
    if (.not. associated(self%on_shell_authentication_request)) return
    request%session_id = json_get_string(params, 'sessionId')
    request%program = json_get_string(params, 'program')
    request%prompt = json_get_string(params, 'prompt')
    request%input_kind = json_get_string(params, 'inputKind')
    request%command = json_get_string(params, 'command')
    request%cwd = json_get_string(params, 'cwd')
    answer = self%on_shell_authentication_request(request)
    if (.not. answer%accepted) return
    if (allocated(answer%value)) then
      result_json = '{"action":"accept","value":' // json_quote(answer%value) // '}'
    else
      result_json = '{"action":"accept","value":""}'
    end if
  end subroutine answer_shell_authentication

  !> Remember a cancelled shell authentication request id.
  subroutine remember_cancelled_shell_auth(self, request_id)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: request_id

    if (len(request_id) == 0) return
    if (.not. allocated(self%cancelled_shell_auth_ids)) self%cancelled_shell_auth_ids = ''
    self%cancelled_shell_auth_ids = self%cancelled_shell_auth_ids // request_id // achar(10)
  end subroutine remember_cancelled_shell_auth

  !> True when the runtime already cancelled this shell authentication request.
  function shell_auth_was_cancelled(self, request_id) result(cancelled)
    class(copilot_session_type), intent(in) :: self
    character(len=*), intent(in) :: request_id
    logical :: cancelled

    cancelled = .false.
    if (len(request_id) == 0) return
    if (.not. allocated(self%cancelled_shell_auth_ids)) return
    cancelled = index(achar(10) // self%cancelled_shell_auth_ids, &
                      achar(10) // request_id // achar(10)) > 0
  end function shell_auth_was_cancelled

  !> Answer memoryStore.store by invoking the memory store callback (replies null).
  subroutine answer_memory_store(self, params, result_json, error_text)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: params
    character(len=:), allocatable, intent(inout) :: result_json, error_text
    type(stored_memory) :: memory

    if (.not. associated(self%on_store_memory)) then
      error_text = 'No memory store callback is registered for session ' // self%session_id
      return
    end if
    memory%session_id = json_get_string(params, 'sessionId')
    memory%subject = json_get_string(params, 'subject')
    memory%fact = json_get_string(params, 'fact')
    memory%citations = json_get_string(params, 'citations')
    memory%reason = json_get_string(params, 'reason')
    call self%on_store_memory(memory)
    result_json = 'null'
  end subroutine answer_memory_store

  !> Answer userInput.request (ask_user) with the session's handler. The request carries
  !! image_attachment_constraints (when the runtime accepts images), request_id, and meta_json.
  subroutine answer_user_input(self, params, result_json, error_text)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: params
    character(len=:), allocatable, intent(inout) :: result_json, error_text
    type(user_input_request) :: request
    type(user_input_response) :: response

    if (.not. associated(self%on_user_input_request)) then
      error_text = 'No user input handler is registered for session ' // self%session_id
      return
    end if
    call parse_user_input_request(params, request)
    response = self%on_user_input_request(request)
    result_json = user_input_response_json(response)
  end subroutine answer_user_input

  !> Send a request for this session and wait for its response; a JSON-RPC error is reported
  !! as iostat = COPILOT_IOSTAT_RPC_ERROR with the message in self%last_error.
  !! Server requests that arrive meanwhile are answered and session events are queued for
  !! the event loop (send_and_wait).
  subroutine session_request(self, method, params, response, iostat)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: method, params
    character(len=:), allocatable, intent(out) :: response
    integer, intent(out) :: iostat
    character(len=:), allocatable :: error_json
    integer :: req_id
    logical :: is_error

    response = ''
    if (.not. associated(self%rpc)) then
      self%last_error = 'Session is not connected'
      iostat = COPILOT_IOSTAT_RPC_ERROR
      return
    end if
    call self%rpc%send_request(method, params, req_id, iostat)
    if (iostat /= 0) return
    call session_await_response(self, req_id, response, iostat)
    if (iostat /= 0) then
      self%last_error = 'Connection to the Copilot CLI closed while waiting for ' // method
      return
    end if
    call jsonrpc_response_error(response, error_json, is_error)
    if (is_error) then
      self%last_error = jsonrpc_error_message(error_json)
      iostat = COPILOT_IOSTAT_RPC_ERROR
    end if
  end subroutine session_request

  !> Read messages until the response with id awaited_id arrives. Server requests are
  !! answered with this session's callbacks, session.event notifications are queued in
  !! arrival order, and other responses (to requests nobody waits for) are skipped.
  subroutine session_await_response(self, awaited_id, response, iostat)
    class(copilot_session_type), intent(inout) :: self
    integer, intent(in) :: awaited_id
    character(len=:), allocatable, intent(out) :: response
    integer, intent(out) :: iostat
    character(len=:), allocatable :: msg

    response = ''
    do
      call self%rpc%read_message(msg, iostat)
      if (iostat /= 0) return
      select case (jsonrpc_message_kind(msg))
      case (JSONRPC_KIND_RESPONSE)
        if (jsonrpc_response_id(msg) == awaited_id) then
          response = msg
          return
        end if
      case (JSONRPC_KIND_REQUEST)
        call answer_or_reject(self, msg)
      case (JSONRPC_KIND_NOTIFICATION)
        if (json_get_string(msg, 'method') == 'session.event') call self%rpc%queue_event(msg)
      end select
    end do
  end subroutine session_await_response

  !> Answer a server request with this session's callbacks, or with method-not-found.
  subroutine answer_or_reject(self, message)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: message
    logical :: handled
    integer :: ios

    call self%handle_server_request(message, handled, ios)
    if (.not. handled .and. associated(self%rpc)) then
      call self%rpc%send_error_response(jsonrpc_extract_raw_id(message), JSONRPC_METHOD_NOT_FOUND, &
           'Method not found: ' // json_get_string(message, 'method'), ios)
    end if
  end subroutine answer_or_reject

  ! --------------------------------------------------------------------------
  ! Protocol 4 session events
  ! --------------------------------------------------------------------------

  !> Handle one session.event notification of this session: run the handlers registered
  !! with on(), then answer a protocol 4 request event (external_tool.requested,
  !! permission.requested, elicitation.requested, command.execute, mcp.oauth_required) with
  !! the session's handlers. event returns the parsed envelope. send_and_wait calls this for
  !! every event; hosts that read messages themselves can call it too.
  subroutine session_process_event_message(self, message, event)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: message
    type(session_event), intent(out) :: event
    character(len=:), allocatable :: data_json
    logical :: found

    call parse_session_event(message, event)
    if (.not. allocated(event%session_id) .and. allocated(self%session_id)) event%session_id = self%session_id
    call self%dispatch_event(event)
    if (.not. self%is_active .or. .not. associated(self%rpc)) return
    call json_get_path(message, 'params.event.data', data_json, found)
    if (.not. found) data_json = '{}'
    select case (event%event_type)
    case ('external_tool.requested')
      call handle_external_tool_requested(self, data_json)
    case ('external_tool.completed')
      call mark_tool_request_completed(self, json_get_string(data_json, 'requestId'))
    case ('permission.requested')
      call handle_permission_requested(self, data_json)
    case ('elicitation.requested')
      call handle_elicitation_requested(self, data_json)
    case ('command.execute')
      call handle_command_execute(self, data_json)
    case ('mcp.oauth_required')
      call handle_mcp_oauth_required(self, data_json)
    end select
  end subroutine session_process_event_message

  !> Parse a session.event notification (or a bare event object) into a session_event:
  !! type, id, timestamp, occurredAt, parentId, agentId, ephemeral, and the session id.
  !! data_json keeps the whole message.
  subroutine parse_session_event(message, event)
    character(len=*), intent(in) :: message
    type(session_event), intent(out) :: event
    character(len=:), allocatable :: envelope, text
    logical :: found

    event%data_json = message
    call json_get_path(message, 'params.event', envelope, found)
    if (found) then
      text = event_session_id(message)
      if (len(text) > 0) event%session_id = text
    else
      envelope = message
    end if
    event%event_type = json_get_string(envelope, 'type')
    text = json_get_string(envelope, 'id', found)
    if (found) event%id = text
    text = json_get_string(envelope, 'timestamp', found)
    if (found) event%timestamp = text
    text = json_get_string(envelope, 'occurredAt', found)
    if (found) event%occurred_at = text
    text = json_get_string(envelope, 'parentId', found)
    if (found) event%parent_id = text
    text = json_get_string(envelope, 'agentId', found)
    if (found) event%agent_id = text
    event%ephemeral = json_get_logical(envelope, 'ephemeral', .false.)
  end subroutine parse_session_event

  !> params.sessionId of a notification ('' when absent).
  function event_session_id(message) result(session_id)
    character(len=*), intent(in) :: message
    character(len=:), allocatable :: session_id
    character(len=:), allocatable :: params
    logical :: found

    session_id = ''
    call json_get_raw(message, 'params', params, found)
    if (found) session_id = json_get_string(params, 'sessionId')
  end function event_session_id

  !> external_tool.requested: run the session's tool callback and answer with
  !! session.tools.handlePendingToolCall. Requests for tools this session does not own
  !! (another connection may own them), with hasHandler false, or already running are ignored.
  subroutine handle_external_tool_requested(self, data_json)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: data_json
    type(tool_invocation) :: invocation
    type(tool_result) :: outcome
    character(len=:), allocatable :: request_id, tool_name, arguments, params, message
    integer :: i, tool
    logical :: found

    if (.not. json_get_logical(data_json, 'hasHandler', .true.)) return
    request_id = json_get_string(data_json, 'requestId')
    tool_name = json_get_string(data_json, 'toolName')
    if (len(request_id) == 0) return
    tool = 0
    if (allocated(self%tool_names)) then
      do i = 1, size(self%tool_names)
        if (.not. associated(self%tool_callbacks(i)%callback)) cycle
        if (trim(self%tool_names(i)) == tool_name .and. len_trim(self%tool_names(i)) == len(tool_name)) then
          tool = i
          exit
        end if
      end do
    end if
    if (tool == 0) return
    if (id_listed(self%running_tool_requests, request_id)) return

    call json_get_raw(data_json, 'arguments', arguments, found)
    if (.not. found) arguments = '{}'
    call add_listed(self%running_tool_requests, request_id)
    invocation%session_id = self%session_id
    invocation%tool_call_id = json_get_string(data_json, 'toolCallId')
    invocation%invocation_id = invocation%tool_call_id
    invocation%tool_name = tool_name
    invocation%request_id = request_id
    invocation%arguments_json = arguments
    call open_progress_route(invocation, self%rpc, self%session_id, request_id)
    outcome = self%tool_callbacks(tool)%callback(arguments, invocation)
    call close_progress_route(invocation)
    call remove_listed(self%running_tool_requests, request_id)
    ! external_tool.completed while the callback ran: the runtime no longer waits for it.
    if (id_listed(self%cancelled_tool_requests, request_id)) then
      call remove_listed(self%cancelled_tool_requests, request_id)
      return
    end if

    params = '{"sessionId":' // json_quote(self%session_id) // ',"requestId":' // json_quote(request_id)
    if (outcome%is_error) then
      message = 'Tool failed'
      if (allocated(outcome%error_text)) then
        if (len_trim(outcome%error_text) > 0) message = trim(outcome%error_text)
      end if
      call answer_pending_request(self, 'session.tools.handlePendingToolCall', &
                                  params // ',"error":' // json_quote(message) // '}')
    else
      message = ''
      if (allocated(outcome%content)) message = outcome%content
      call answer_pending_request(self, 'session.tools.handlePendingToolCall', &
                                  params // ',"result":' // json_quote(message) // '}', &
                                  params // ',"error":')
    end if
  end subroutine handle_external_tool_requested

  !> external_tool.completed: a request whose callback is still running is no longer awaited
  !! by the runtime, so it is not answered. Requests already answered are ignored.
  subroutine mark_tool_request_completed(self, request_id)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: request_id

    if (len(request_id) == 0) return
    if (id_listed(self%running_tool_requests, request_id)) then
      call add_listed(self%cancelled_tool_requests, request_id)
    end if
  end subroutine mark_tool_request_completed

  !> permission.requested: ask the permission handler and answer with
  !! session.permissions.handlePendingPermissionRequest. Requests resolved by a hook, or
  !! without a handler registered, are ignored; PERMISSION_KIND_NO_RESULT is not answered.
  subroutine handle_permission_requested(self, data_json)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: data_json
    type(permission_request) :: request
    type(permission_result) :: answer
    character(len=:), allocatable :: raw, text, params, decision
    logical :: found

    if (json_get_logical(data_json, 'resolvedByHook', .false.)) return
    if (.not. associated(self%on_permission_request)) return
    request%request_id = json_get_string(data_json, 'requestId')
    if (len(request%request_id) == 0) return
    request%session_id = self%session_id
    call json_get_raw(data_json, 'permissionRequest', raw, found)
    if (.not. found) raw = '{}'
    request%request_json = raw
    request%kind = json_get_string(raw, 'kind')
    text = json_get_string(raw, 'toolCallId', found)
    if (found) request%tool_call_id = text
    text = json_get_string(raw, 'toolName', found)
    if (found) request%tool_name = text
    text = json_get_string(raw, 'intention', found)
    if (found) request%description = text
    text = json_get_string(raw, 'path', found)
    if (.not. found) text = json_get_string(raw, 'url', found)
    if (found) request%resource = text
    call json_get_raw(data_json, 'promptRequest', text, found)
    if (found) request%prompt_request_json = text
    call json_get_raw(data_json, 'assistedApprovalAssessment', text, found)
    if (found) request%assisted_approval_assessment_json = text
    text = json_get_string(data_json, 'agentMode', found)
    if (found) request%agent_mode = text
    text = json_get_string(data_json, 'permissionMode', found)
    if (found) request%permission_mode = text
    text = json_get_string(data_json, 'ownerSessionId', found)
    if (found) request%owner_session_id = text
    text = json_get_string(data_json, 'programToolCallId', found)
    if (found) request%program_tool_call_id = text

    answer = self%on_permission_request(request)
    decision = permission_decision_json(answer)
    if (len(decision) == 0) return
    if (.not. self%is_active .or. .not. associated(self%rpc)) return
    params = '{"sessionId":' // json_quote(self%session_id) // ',"requestId":' // json_quote(request%request_id)
    call answer_pending_request(self, 'session.permissions.handlePendingPermissionRequest', &
                                params // ',"result":' // decision // '}', &
                                fallback=params // ',"result":{"kind":"user-not-available"}}')
  end subroutine handle_permission_requested

  !> elicitation.requested: ask the elicitation handler and answer with
  !! session.ui.handlePendingElicitation (ignored without a handler).
  subroutine handle_elicitation_requested(self, data_json)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: data_json
    type(elicitation_request) :: request
    type(elicitation_result) :: answer
    character(len=:), allocatable :: text, params
    logical :: found

    if (.not. associated(self%on_elicitation_request)) return
    request%request_id = json_get_string(data_json, 'requestId')
    if (len(request%request_id) == 0) return
    request%session_id = self%session_id
    request%message = json_get_string(data_json, 'message')
    request%mode = json_get_string(data_json, 'mode', found)
    if (.not. found) request%mode = 'form'
    call json_get_raw(data_json, 'requestedSchema', text, found)
    if (found) request%schema_json = text
    text = json_get_string(data_json, 'elicitationSource', found)
    if (found) request%elicitation_source = text
    text = json_get_string(data_json, 'url', found)
    if (found) request%url = text
    call json_get_raw(data_json, '_meta', text, found)
    if (found) request%meta_json = text

    answer = self%on_elicitation_request(request)
    params = '{"sessionId":' // json_quote(self%session_id) // ',"requestId":' // json_quote(request%request_id)
    call answer_pending_request(self, 'session.ui.handlePendingElicitation', &
                                params // ',"result":' // elicitation_answer_json(answer) // '}', &
                                fallback=params // ',"result":{"action":"cancel"}}')
  end subroutine handle_elicitation_requested

  !> command.execute: run the command's handler and answer with
  !! session.commands.handlePendingCommand ({error} on failure or for an unknown command).
  subroutine handle_command_execute(self, data_json)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: data_json
    type(command_context) :: context
    type(command_result) :: outcome
    character(len=:), allocatable :: request_id, params
    integer :: i, found_at

    request_id = json_get_string(data_json, 'requestId')
    if (len(request_id) == 0) return
    context%session_id = self%session_id
    context%command = json_get_string(data_json, 'command')
    context%command_name = json_get_string(data_json, 'commandName')
    context%args = json_get_string(data_json, 'args')
    params = '{"sessionId":' // json_quote(self%session_id) // ',"requestId":' // json_quote(request_id)

    found_at = 0
    if (allocated(self%command_names)) then
      do i = 1, size(self%command_names)
        if (.not. associated(self%command_handlers(i)%handler)) cycle
        if (trim(self%command_names(i)) == context%command_name .and. &
            len_trim(self%command_names(i)) == len(context%command_name)) then
          found_at = i
          exit
        end if
      end do
    end if
    if (found_at == 0) then
      call answer_pending_request(self, 'session.commands.handlePendingCommand', &
           params // ',"error":' // json_quote('Unknown command: ' // context%command_name) // '}')
      return
    end if
    outcome = self%command_handlers(found_at)%handler(context)
    if (.not. self%is_active .or. .not. associated(self%rpc)) return
    if (allocated(outcome%error)) then
      if (len_trim(outcome%error) > 0) then
        call answer_pending_request(self, 'session.commands.handlePendingCommand', &
             params // ',"error":' // json_quote(trim(outcome%error)) // '}')
        return
      end if
    end if
    call answer_pending_request(self, 'session.commands.handlePendingCommand', params // '}')
  end subroutine handle_command_execute

  !> mcp.oauth_required: ask the MCP auth handler (session_config%on_mcp_auth_request) for a
  !! token and answer with session.mcp.oauth.handlePendingRequest; '' answers cancelled.
  subroutine handle_mcp_oauth_required(self, data_json)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: data_json
    character(len=:), allocatable :: request_id, params, token
    integer :: route

    route = find_mcp_auth_route(self%session_id)
    if (route == 0) return
    request_id = json_get_string(data_json, 'requestId')
    if (len(request_id) == 0) return
    params = '{"sessionId":' // json_quote(self%session_id) // ',"requestId":' // json_quote(request_id)
    token = mcp_auth_routes(route)%handler(self%session_id, json_get_string(data_json, 'serverUrl'))
    if (len_trim(token) > 0) then
      params = params // ',"result":{"kind":"token","accessToken":' // json_quote(trim(token)) // '}}'
    else
      params = params // ',"result":{"kind":"cancelled"}}'
    end if
    call answer_pending_request(self, 'session.mcp.oauth.handlePendingRequest', params, &
         fallback='{"sessionId":' // json_quote(self%session_id) // ',"requestId":' // &
                  json_quote(request_id) // ',"result":{"kind":"cancelled"}}')
  end subroutine handle_mcp_oauth_required

  !> Send the answer to a pending runtime request and wait for its response. A result of
  !! {"success": false} (another client answered first, or the request is gone) is not an
  !! error. When the answer fails with a JSON-RPC error, error_prefix (the params up to
  !! "error":) answers once more with the error message, or fallback is sent once.
  subroutine answer_pending_request(self, method, params, error_prefix, fallback)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: method, params
    character(len=*), intent(in), optional :: error_prefix, fallback
    character(len=:), allocatable :: response, error_json
    integer :: req_id, ios
    logical :: is_error

    if (.not. associated(self%rpc)) return
    call self%rpc%send_request(method, params, req_id, ios)
    if (ios /= 0) return
    call session_await_response(self, req_id, response, ios)
    if (ios /= 0) return
    call jsonrpc_response_error(response, error_json, is_error)
    if (.not. is_error) return
    if (present(error_prefix)) then
      call self%rpc%send_request(method, error_prefix // json_quote(non_empty(jsonrpc_error_message(error_json))) &
                                 // '}', req_id, ios)
    else if (present(fallback)) then
      call self%rpc%send_request(method, fallback, req_id, ios)
    else
      return
    end if
    if (ios == 0) call session_await_response(self, req_id, response, ios)
  end subroutine answer_pending_request

  !> text, or 'Error' when it is empty.
  function non_empty(text) result(value)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: value

    value = trim(text)
    if (len(value) == 0) value = 'Error'
  end function non_empty

  !> exitPlanMode.request: the handler registered with register_exit_plan_mode, or approval.
  subroutine answer_exit_plan_mode(self, params, result_json)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: params
    character(len=:), allocatable, intent(inout) :: result_json
    type(exit_plan_mode_request_t) :: request
    type(exit_plan_mode_response_t) :: response

    result_json = '{"approved":true}'
    if (.not. associated(self%exit_plan_mode_handler)) return
    request%session_id = json_get_string(params, 'sessionId')
    request%summary = json_get_string(params, 'summary')
    request%plan_content = json_get_string(params, 'planContent')
    request%recommended_action = json_get_string(params, 'recommendedAction')
    call self%exit_plan_mode_handler(request, response)
    if (response%approved) then
      result_json = '{"approved":true'
    else
      result_json = '{"approved":false'
    end if
    if (allocated(response%selected_action)) then
      result_json = result_json // ',"selectedAction":' // json_quote(response%selected_action)
    end if
    if (allocated(response%feedback)) result_json = result_json // ',"feedback":' // json_quote(response%feedback)
    result_json = result_json // '}'
  end subroutine answer_exit_plan_mode

  !> hostPolicy.preCheck: {decision, policyRevision} from the session's pre-check callback.
  subroutine answer_host_policy_pre_check(self, params, result_json)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: params
    character(len=:), allocatable, intent(inout) :: result_json
    type(host_policy_pre_check_request) :: request
    type(host_policy_pre_check_result) :: answer
    character(len=:), allocatable :: text, decision
    character(len=24) :: buf
    integer(int64) :: revision
    integer :: ios
    logical :: found

    request%session_id = json_get_string(params, 'sessionId')
    request%request_id = json_get_string(params, 'requestId')
    call json_get_raw(params, 'permissionRequest', text, found)
    if (found) request%permission_request_json = text
    call json_get_raw(params, 'promptRequest', text, found)
    if (found) request%prompt_request_json = text
    text = json_get_string(params, 'agentMode', found)
    if (found) request%agent_mode = text
    call json_get_raw(params, 'policyRevision', text, found)
    if (found) then
      read(text, *, iostat=ios) revision
      if (ios == 0) request%policy_revision = revision
    end if

    answer = self%on_host_policy_pre_check(request)
    decision = HOST_POLICY_DECISION_DEFER
    if (allocated(answer%decision)) then
      if (trim(answer%decision) == HOST_POLICY_DECISION_APPROVE) decision = HOST_POLICY_DECISION_APPROVE
    end if
    revision = answer%policy_revision
    if (revision < 0) revision = request%policy_revision
    write(buf, '(I0)') revision
    result_json = '{"decision":' // json_quote(decision) // ',"policyRevision":' // trim(buf) // '}'
  end subroutine answer_host_policy_pre_check

  !> Read the session's permission capabilities (session.permissions.getCapabilities).
  subroutine session_get_permission_capabilities(self, capabilities, iostat)
    class(copilot_session_type), intent(inout) :: self
    type(permissions_capabilities), intent(out) :: capabilities
    integer, intent(out) :: iostat
    character(len=:), allocatable :: response, result_json, raw
    logical :: found

    call session_request(self, 'session.permissions.getCapabilities', session_id_params(self), response, iostat)
    if (iostat /= 0) return
    call json_get_raw(response, 'result', result_json, found)
    if (.not. found) return
    capabilities%assisted_approval = json_get_logical(result_json, 'assistedApproval', .false.)
    capabilities%bypass_permissions = json_get_logical(result_json, 'bypassPermissions', .false.)
    call json_get_raw(result_json, 'hostPolicyPreCheck', raw, found)
    if (found) then
      if (raw == 'true' .or. raw == 'false') capabilities%host_policy_pre_check = raw == 'true'
    end if
  end subroutine session_get_permission_capabilities

  !> Patch the session's permission policy (session.permissions.configure). params_json is
  !! a PermissionsConfigureParams JSON object without sessionId (every field optional, for
  !! example '{"hostPolicyPreCheck":{"enabled":true,"policyRevision":3}}' or
  !! '{"approveAllReadPermissionRequests":true}'). success is the result's success flag.
  subroutine session_configure_permissions(self, params_json, iostat, success)
    class(copilot_session_type), intent(inout) :: self
    character(len=*), intent(in) :: params_json
    integer, intent(out) :: iostat
    logical, intent(out), optional :: success
    character(len=:), allocatable :: params, members, response, result_json
    logical :: found

    if (present(success)) success = .false.
    params = '{"sessionId":' // json_quote(self%session_id)
    if (json_is_object(params_json)) then
      members = trim(adjustl(params_json))
      members = trim(members(2:len(members) - 1))
      if (len_trim(members) > 0) params = params // ',' // members
    end if
    params = params // '}'
    call session_request(self, 'session.permissions.configure', params, response, iostat)
    if (iostat /= 0) return
    call json_get_raw(response, 'result', result_json, found)
    if (found .and. present(success)) success = json_get_logical(result_json, 'success', .false.)
  end subroutine session_configure_permissions

  !> True when id is one of the newline separated ids in list.
  function id_listed(list, id) result(listed)
    character(len=:), allocatable, intent(in) :: list
    character(len=*), intent(in) :: id
    logical :: listed

    listed = .false.
    if (.not. allocated(list) .or. len(id) == 0) return
    listed = index(achar(10) // list, achar(10) // id // achar(10)) > 0
  end function id_listed

  !> Add id to a newline separated id list.
  subroutine add_listed(list, id)
    character(len=:), allocatable, intent(inout) :: list
    character(len=*), intent(in) :: id

    if (.not. allocated(list)) list = ''
    if (id_listed(list, id)) return
    list = list // id // achar(10)
  end subroutine add_listed

  !> Remove id from a newline separated id list.
  subroutine remove_listed(list, id)
    character(len=:), allocatable, intent(inout) :: list
    character(len=*), intent(in) :: id
    character(len=:), allocatable :: padded
    integer :: pos

    if (.not. id_listed(list, id)) return
    padded = achar(10) // list
    pos = index(padded, achar(10) // id // achar(10))
    padded = padded(1:pos) // padded(pos + len(id) + 2:)
    list = padded(2:)
  end subroutine remove_listed

  !> {"sessionId":"..."} for this session.
  function session_id_params(self) result(params)
    class(copilot_session_type), intent(in) :: self
    character(len=:), allocatable :: params

    params = '{"sessionId":' // json_quote(self%session_id) // '}'
  end function session_id_params

  !> Mark the session inactive and drop its callbacks and token provider registration.
  subroutine release_session(self)
    class(copilot_session_type), intent(inout) :: self

    self%is_active = .false.
    self%github_token_provider => null()
    if (allocated(self%github_token_registration_id)) deallocate(self%github_token_registration_id)
    self%on_subagent_start => null()
    self%on_subagent_stop => null()
    self%on_shell_authentication_request => null()
    self%on_store_memory => null()
    self%on_user_input_request => null()
    self%on_permission_request => null()
    self%on_elicitation_request => null()
    self%on_host_policy_pre_check => null()
    if (allocated(self%session_id)) call clear_mcp_auth_route(self%session_id)
    if (allocated(self%tool_names)) deallocate(self%tool_names)
    if (allocated(self%tool_callbacks)) deallocate(self%tool_callbacks)
    if (allocated(self%command_names)) deallocate(self%command_names)
    if (allocated(self%command_handlers)) deallocate(self%command_handlers)
  end subroutine release_session

  !> Keep the tool names and callbacks of a session configuration.
  subroutine keep_tools(self, tools)
    class(copilot_session_type), intent(inout) :: self
    type(copilot_tool), intent(in) :: tools(:)
    integer :: i

    if (allocated(self%tool_names)) deallocate(self%tool_names)
    if (allocated(self%tool_callbacks)) deallocate(self%tool_callbacks)
    allocate(self%tool_names(size(tools)), self%tool_callbacks(size(tools)))
    do i = 1, size(tools)
      self%tool_names(i) = ''
      if (allocated(tools(i)%name)) self%tool_names(i) = tools(i)%name
      self%tool_callbacks(i)%callback => tools(i)%callback
    end do
  end subroutine keep_tools

  !> Keep the command names and handlers of a session configuration.
  subroutine keep_commands(self, commands)
    class(copilot_session_type), intent(inout) :: self
    type(command_definition), intent(in) :: commands(:)
    integer :: i

    if (allocated(self%command_names)) deallocate(self%command_names)
    if (allocated(self%command_handlers)) deallocate(self%command_handlers)
    allocate(self%command_names(size(commands)), self%command_handlers(size(commands)))
    do i = 1, size(commands)
      self%command_names(i) = ''
      if (allocated(commands(i)%name)) self%command_names(i) = trim(commands(i)%name)
      self%command_handlers(i)%handler => commands(i)%handler
    end do
  end subroutine keep_commands

  !> Index of the MCP auth route slot of a session, taking a free slot when it has none
  !! (0 when every slot is in use).
  function mcp_auth_slot(session_id) result(slot)
    character(len=*), intent(in) :: session_id
    integer :: slot
    integer :: i

    slot = 0
    do i = 1, MAX_MCP_AUTH_ROUTES
      if (trim(mcp_auth_routes(i)%session_id) == session_id) then
        slot = i
        return
      end if
      if (slot == 0 .and. len_trim(mcp_auth_routes(i)%session_id) == 0) slot = i
    end do
    if (slot > 0) mcp_auth_routes(slot)%session_id = session_id
  end function mcp_auth_slot

  !> Index of the MCP auth route of a session (0 when it has none).
  function find_mcp_auth_route(session_id) result(route)
    character(len=*), intent(in) :: session_id
    integer :: route
    integer :: i

    route = 0
    if (len(session_id) == 0) return
    do i = 1, MAX_MCP_AUTH_ROUTES
      if (trim(mcp_auth_routes(i)%session_id) /= session_id) cycle
      if (.not. associated(mcp_auth_routes(i)%handler)) return
      route = i
      return
    end do
  end function find_mcp_auth_route

  !> Drop the MCP auth handler of a session.
  subroutine clear_mcp_auth_route(session_id)
    character(len=*), intent(in) :: session_id
    integer :: route

    route = find_mcp_auth_route(session_id)
    if (route == 0) return
    mcp_auth_routes(route)%session_id = ''
    mcp_auth_routes(route)%handler => null()
  end subroutine clear_mcp_auth_route

  !> True for a JSON-RPC request (top-level method and id members).
  function is_server_request(message) result(is_request)
    character(len=*), intent(in) :: message
    logical :: is_request
    character(len=:), allocatable :: raw
    logical :: has_method, has_id

    call json_get_raw(message, 'method', raw, has_method)
    call json_get_raw(message, 'id', raw, has_id)
    is_request = has_method .and. has_id
  end function is_server_request

end module copilot_session_module
