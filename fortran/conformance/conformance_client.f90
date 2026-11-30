! -------------------------------------------------------------------------------------
!  Copyright (c) Microsoft Corporation. All rights reserved.
! -------------------------------------------------------------------------------------

!> Scenario state and callbacks of the conformance client.
module conformance_scenario
  use copilot_types
  use copilot_tools
  use copilot_json, only: json_quote, json_get_path, json_get_string
  implicit none
  private

  public :: scenario, tool_calls, permission_requests, progress_messages, user_input_requests
  public :: final_message, error_text
  public :: encrypt_string, on_permission, on_user_input, on_event, append_item

  character(len=:), allocatable :: scenario
  !> Collected result arrays as comma-separated JSON members.
  character(len=:), allocatable :: tool_calls, permission_requests, progress_messages, user_input_requests
  character(len=:), allocatable :: final_message
  !> First error ('' while there is none).
  character(len=:), allocatable :: error_text

contains

  subroutine append_item(list, item)
    character(len=:), allocatable, intent(inout) :: list
    character(len=*), intent(in) :: item

    if (len(list) > 0) list = list // ','
    list = list // item
  end subroutine append_item

  !> The encrypt_string tool: records the call and returns HELLO.
  function encrypt_string(args, invocation) result(res)
    character(len=*), intent(in) :: args
    type(tool_invocation), intent(in) :: invocation
    type(tool_result) :: res

    call append_item(tool_calls, '{"name":' // json_quote(invocation%tool_name) // ',"arguments":' // args // '}')
    if (scenario == 'tool-progress') call invocation%report_progress('encrypting')
    res = tool_success('HELLO')
  end function encrypt_string

  !> Records the permission request, then approves once (rejects in permission-reject).
  function on_permission(request) result(answer)
    type(permission_request), intent(in) :: request
    type(permission_result) :: answer

    call append_item(permission_requests, '{"kind":' // json_quote(request%kind) // '}')
    if (scenario == 'permission-reject') then
      answer%kind = PERMISSION_KIND_REJECT
    else
      answer%kind = PERMISSION_KIND_APPROVE_ONCE
    end if
  end function on_permission

  !> Records the ask_user question and selects Option A.
  function on_user_input(request) result(response)
    type(user_input_request), intent(in) :: request
    type(user_input_response) :: response

    call append_item(user_input_requests, '{"question":' // json_quote(request%question) // '}')
    response%answer = 'Option A'
    response%was_freeform = .false.
  end function on_user_input

  !> Records assistant messages, tool progress, and the first session error of the main agent.
  subroutine on_event(event, user_data)
    type(session_event), intent(in) :: event
    class(*), intent(inout), optional :: user_data
    character(len=:), allocatable :: data_json
    logical :: found

    if (allocated(event%agent_id)) then
      if (len(event%agent_id) > 0) return
    end if
    call json_get_path(event%data_json, 'params.event.data', data_json, found)
    if (.not. found) data_json = '{}'
    select case (event%event_type)
    case ('assistant.message')
      final_message = json_get_string(data_json, 'content')
    case (EVENT_TOOL_EXECUTION_PROGRESS)
      call append_item(progress_messages, json_quote(json_get_string(data_json, 'progressMessage')))
    case ('session.error')
      if (len(error_text) == 0) error_text = 'session.error: ' // json_get_string(data_json, 'message')
    end select
  end subroutine on_event

end module conformance_scenario

!> Conformance client for the Fortran SDK (see test/conformance/README.md). Runs the scenario
!! named by CONFORMANCE_SCENARIO against the Copilot CLI at COPILOT_CLI_PATH, in
!! CONFORMANCE_WORK_DIR, using only the SDK's public API, and prints one CONFORMANCE_RESULT line.
program conformance_client
  use copilot_types
  use copilot_tools
  use copilot_json, only: json_quote
  use copilot_client_module
  use copilot_session_module
  use conformance_scenario
  implicit none

  character(len=*), parameter :: MODEL = 'claude-sonnet-4.5'
  character(len=*), parameter :: TOOL_PROMPT = 'Use encrypt_string to encrypt this string: Hello'
  character(len=*), parameter :: ASK_USER_PROMPT = "Ask me to choose between 'Option A' and 'Option B' " // &
    'using the ask_user tool. Wait for my response before continuing.'
  character(len=*), parameter :: TOOL_SCHEMA = '{"type":"object","properties":{"input":{"type":"string",' // &
    '"description":"String to encrypt"}},"required":["input"]}'

  type(copilot_client) :: client
  type(copilot_client_options) :: opts
  type(session_config) :: config
  type(copilot_session_type) :: session
  type(send_options) :: sopts
  type(send_and_wait_result) :: outcome
  character(len=:), allocatable :: cli_path, work_dir, timeout_text
  integer :: ios, handler_id, wait_seconds

  scenario = env('CONFORMANCE_SCENARIO')
  tool_calls = ''
  permission_requests = ''
  progress_messages = ''
  user_input_requests = ''
  final_message = ''
  error_text = ''

  select case (scenario)
  case ('tools', 'permission-reject', 'tool-progress', 'ask-user')
    call run_scenario()
  case default
    error_text = 'unknown scenario "' // scenario // '"; expected tools, permission-reject, tool-progress or ask-user'
  end select
  call print_result()

contains

  subroutine run_scenario()
    cli_path = env('COPILOT_CLI_PATH')
    work_dir = env('CONFORMANCE_WORK_DIR')
    ! Report a timeout before the runner's own limit kills the process.
    wait_seconds = 180
    timeout_text = env('CONFORMANCE_TIMEOUT_SECONDS')
    if (len(timeout_text) > 0) read(timeout_text, *, iostat=ios) wait_seconds
    wait_seconds = max(10, wait_seconds - 20)

    ! Spawn the CLI over stdio in the work directory; it inherits this process's environment.
    opts%cli_path = cli_path
    opts%cwd = work_dir
    opts%mode = CLIENT_MODE_CODING_AGENT
    opts%auto_start = .false.
    call copilot_client_create(client, opts)
    call client%start()
    if (client%state%value /= COPILOT_STATE_CONNECTED) then
      error_text = 'could not start the client: ' // last_client_error()
      call client%stop()
      return
    end if

    config%model = MODEL
    config%working_directory = work_dir
    config%streaming = .false.
    config%on_permission_request => on_permission
    if (scenario == 'ask-user') then
      config%on_user_input_request => on_user_input
      sopts%message = ASK_USER_PROMPT
    else
      config%tools = [define_tool('encrypt_string', 'Encrypts a string', TOOL_SCHEMA, encrypt_string)]
      sopts%message = TOOL_PROMPT
    end if
    call client%create_session(config, session, ios)
    if (ios /= 0) then
      error_text = 'session.create failed: ' // last_client_error()
      call client%stop()
      return
    end if

    handler_id = session%on('', on_event)
    call session%send_and_wait(sopts, outcome, wait_seconds * 1000)
    if (outcome%is_error .and. len(error_text) == 0) then
      error_text = 'send_and_wait failed'
      if (allocated(outcome%error_message)) then
        error_text = outcome%error_message
        if (error_text == 'Timeout waiting for session.idle') error_text = 'timed out waiting for session.idle'
      end if
    end if
    call session%disconnect(ios)
    call client%stop()
  end subroutine run_scenario

  function last_client_error() result(text)
    character(len=:), allocatable :: text

    text = 'unknown error'
    if (allocated(client%last_error)) text = client%last_error
  end function last_client_error

  subroutine print_result()
    character(len=:), allocatable :: line

    line = '{"scenario":' // json_quote(scenario) // &
           ',"toolCalls":[' // tool_calls // ']' // &
           ',"permissionRequests":[' // permission_requests // ']' // &
           ',"progressMessages":[' // progress_messages // ']' // &
           ',"userInputRequests":[' // user_input_requests // ']' // &
           ',"finalMessage":' // json_quote(final_message) // ',"error":'
    if (len(error_text) == 0) then
      line = line // 'null}'
    else
      line = line // json_quote(error_text) // '}'
    end if
    write(*, '(A)') 'CONFORMANCE_RESULT ' // line
    flush(6)
  end subroutine print_result

  function env(name) result(value)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: value
    integer :: length, status

    call get_environment_variable(name, length=length, status=status)
    if (status /= 0 .or. length == 0) then
      value = ''
      return
    end if
    allocate(character(len=length) :: value)
    call get_environment_variable(name, value)
  end function env

end program conformance_client
