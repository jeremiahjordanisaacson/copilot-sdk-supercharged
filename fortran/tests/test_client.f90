! -------------------------------------------------------------------------------------
!  Copyright (c) Microsoft Corporation. All rights reserved.
! -------------------------------------------------------------------------------------

!> Callbacks used by the unit tests.
module test_callbacks
  use copilot_types
  use copilot_tools
  implicit none
  private

  public :: accept_shell_auth, remember_fact, add_subagent_context, provide_token
  public :: lookup_tool, last_stored_fact, answer_with_image, last_user_input
  public :: encrypt_tool, failing_tool, tool_calls, last_tool_args, saved_invocation
  public :: approve_legacy, deny_legacy, deny_interactively, bogus_kind, leave_unanswered
  public :: last_permission
  public :: accept_form, last_elicitation, deploy_command, broken_command, last_command_args
  public :: approve_policy, last_policy_request

  !> Fact recorded by remember_fact.
  character(len=:), allocatable :: last_stored_fact

  !> Request seen by answer_with_image.
  type(user_input_request) :: last_user_input

  !> Tool calls seen by encrypt_tool and the invocation it was given.
  integer :: tool_calls = 0
  character(len=:), allocatable :: last_tool_args
  type(tool_invocation) :: saved_invocation

  !> Requests seen by the permission, elicitation, command, and host policy callbacks.
  type(permission_request) :: last_permission
  type(elicitation_request) :: last_elicitation
  character(len=:), allocatable :: last_command_args
  type(host_policy_pre_check_request) :: last_policy_request

contains

  function encrypt_tool(args, invocation) result(res)
    character(len=*), intent(in) :: args
    type(tool_invocation), intent(in) :: invocation
    type(tool_result) :: res

    tool_calls = tool_calls + 1
    last_tool_args = args
    saved_invocation = invocation
    call invocation%report_progress('encrypting')
    res = tool_success('HELLO')
  end function encrypt_tool

  function failing_tool(args, invocation) result(res)
    character(len=*), intent(in) :: args
    type(tool_invocation), intent(in) :: invocation
    type(tool_result) :: res

    res = tool_failure('boom: ' // args // ' ' // invocation%tool_name)
  end function failing_tool

  function approve_legacy(request) result(answer)
    type(permission_request), intent(in) :: request
    type(permission_result) :: answer

    last_permission = request
    answer%granted = .true.
  end function approve_legacy

  function deny_legacy(request) result(answer)
    type(permission_request), intent(in) :: request
    type(permission_result) :: answer

    last_permission = request
    answer%granted = .false.
    answer%reason = 'not allowed'
  end function deny_legacy

  function deny_interactively(request) result(answer)
    type(permission_request), intent(in) :: request
    type(permission_result) :: answer

    last_permission = request
    answer%kind = 'denied-interactively-by-user'
  end function deny_interactively

  function bogus_kind(request) result(answer)
    type(permission_request), intent(in) :: request
    type(permission_result) :: answer

    last_permission = request
    answer%kind = 'maybe-later'
  end function bogus_kind

  function leave_unanswered(request) result(answer)
    type(permission_request), intent(in) :: request
    type(permission_result) :: answer

    last_permission = request
    answer%kind = PERMISSION_KIND_NO_RESULT
  end function leave_unanswered

  function accept_form(request) result(answer)
    type(elicitation_request), intent(in) :: request
    type(elicitation_result) :: answer

    last_elicitation = request
    answer%action = ELICITATION_ACTION_ACCEPT
    answer%content_json = '{"name":"Ada"}'
  end function accept_form

  function deploy_command(context) result(outcome)
    type(command_context), intent(in) :: context
    type(command_result) :: outcome

    last_command_args = context%args
  end function deploy_command

  function broken_command(context) result(outcome)
    type(command_context), intent(in) :: context
    type(command_result) :: outcome

    outcome%error = 'deploy failed for ' // context%args
  end function broken_command

  function approve_policy(request) result(answer)
    type(host_policy_pre_check_request), intent(in) :: request
    type(host_policy_pre_check_result) :: answer

    last_policy_request = request
    answer%decision = HOST_POLICY_DECISION_APPROVE
  end function approve_policy

  function answer_with_image(request) result(response)
    type(user_input_request), intent(in) :: request
    type(user_input_response) :: response

    last_user_input = request
    response%was_freeform = .true.
    if (allocated(request%image_attachment_constraints)) then
      response%answer = ''
      allocate(response%attachments(1))
      response%attachments(1)%data = 'aGk='
      response%attachments(1)%mime_type = 'image/png'
      response%attachments(1)%display_name = 'shot.png'
    else
      response%answer = 'yes'
    end if
  end function answer_with_image

  function accept_shell_auth(request) result(response)
    type(shell_authentication_request), intent(in) :: request
    type(shell_authentication_result) :: response

    response%accepted = request%input_kind == SHELL_AUTH_INPUT_SECRET
    response%value = 's3cret'
  end function accept_shell_auth

  subroutine remember_fact(memory)
    type(stored_memory), intent(in) :: memory

    last_stored_fact = memory%fact
  end subroutine remember_fact

  function add_subagent_context(input) result(output)
    type(subagent_start_input), intent(in) :: input
    type(subagent_start_output) :: output

    output%additional_context = 'agent ' // input%agent_name // ' in ' // input%working_directory
  end function add_subagent_context

  function provide_token(args) result(token)
    type(github_token_provider_args), intent(in) :: args
    type(github_token_result) :: token

    if (args%host == 'github.com') token%access_token = 'gho_test'
  end function provide_token

  function lookup_tool(args, invocation) result(res)
    character(len=*), intent(in) :: args
    type(tool_invocation), intent(in) :: invocation
    type(tool_result) :: res

    res = tool_success(args // invocation%session_id)
  end function lookup_tool

end module test_callbacks

!> Unit tests for the Copilot SDK Fortran modules.
program test_client
  use copilot_types
  use copilot_version
  use copilot_jsonrpc
  use copilot_tools
  use copilot_session_module
  use copilot_client_module
  use copilot_session_wire
  use test_callbacks
  implicit none

  integer :: failures

  failures = 0

  call test_protocol_version(failures)
  call test_client_options_defaults(failures)
  call test_connection_state(failures)
  call test_jsonrpc_build_request(failures)
  call test_jsonrpc_build_notification(failures)
  call test_jsonrpc_classification(failures)
  call test_jsonrpc_extract_method(failures)
  call test_tool_success(failures)
  call test_tool_failure(failures)
  call test_send_options(failures)
  call test_protocol_version_check(failures)
  call test_group_session_params(failures)
  call test_build_session_params(failures)
  call test_session_server_requests(failures)
  call test_v3_parsers(failures)
  call test_user_input_request(failures)
  call test_external_tool_event(failures)
  call test_tool_answers(failures)
  call test_permission_event(failures)
  call test_elicitation_and_command_events(failures)
  call test_v32_session_options(failures)
  call test_host_policy_pre_check(failures)
  call test_v32_server_rpcs(failures)

  if (failures > 0) then
    print '(A,I0,A)', 'FAILED: ', failures, ' test(s) failed'
    stop 1
  else
    print *, 'All tests passed'
  end if

contains

  ! Helper: assert equality of two strings
  subroutine assert_eq_str(label, expected, actual, failures)
    character(len=*), intent(in) :: label, expected, actual
    integer, intent(inout) :: failures

    if (trim(expected) /= trim(actual)) then
      print '(A,A,A,A,A,A)', 'FAIL: ', label, &
            ' expected="', trim(expected), '" got="', trim(actual) // '"'
      failures = failures + 1
    end if
  end subroutine assert_eq_str

  ! Helper: assert a logical condition
  subroutine assert_true(label, cond, failures)
    character(len=*), intent(in) :: label
    logical, intent(in) :: cond
    integer, intent(inout) :: failures

    if (.not. cond) then
      print '(A,A)', 'FAIL: ', label
      failures = failures + 1
    end if
  end subroutine assert_true

  ! ------------------------------------------------------------------
  subroutine test_protocol_version(failures)
    integer, intent(inout) :: failures
    call assert_true('protocol version is 4', SDK_PROTOCOL_VERSION == 4, failures)
    call assert_eq_str('protocol version text', '4', SDK_PROTOCOL_VERSION_TEXT, failures)
  end subroutine

  ! ------------------------------------------------------------------
  subroutine test_client_options_defaults(failures)
    integer, intent(inout) :: failures
    type(copilot_client_options) :: opts

    call opts%set_defaults()
    call assert_eq_str('default log_level', 'info', opts%log_level, failures)
    call assert_true('auto_start defaults to true', opts%auto_start, failures)
    call assert_true('use_stdio defaults to true', opts%use_stdio, failures)
  end subroutine

  ! ------------------------------------------------------------------
  subroutine test_connection_state(failures)
    integer, intent(inout) :: failures
    type(copilot_connection_state) :: st

    call assert_true('default state is disconnected', &
                     st%value == COPILOT_STATE_DISCONNECTED, failures)
  end subroutine

  ! ------------------------------------------------------------------
  subroutine test_jsonrpc_build_request(failures)
    integer, intent(inout) :: failures
    character(len=:), allocatable :: msg

    msg = jsonrpc_build_request(1, 'ping', '{"message":"hi"}')
    call assert_true('request contains jsonrpc', index(msg, '"jsonrpc":"2.0"') > 0, failures)
    call assert_true('request contains method', index(msg, '"method":"ping"') > 0, failures)
    call assert_true('request contains id', index(msg, '"id":1') > 0, failures)
    call assert_true('request contains params', &
                     index(msg, '"params":{"message":"hi"}') > 0, failures)
  end subroutine

  ! ------------------------------------------------------------------
  subroutine test_jsonrpc_build_notification(failures)
    integer, intent(inout) :: failures
    character(len=:), allocatable :: msg

    msg = jsonrpc_build_notification('session.event', '{"type":"idle"}')
    call assert_true('notification has no id', index(msg, '"id":') == 0, failures)
    call assert_true('notification has method', &
                     index(msg, '"method":"session.event"') > 0, failures)
  end subroutine

  ! ------------------------------------------------------------------
  subroutine test_jsonrpc_classification(failures)
    integer, intent(inout) :: failures
    character(len=:), allocatable :: resp, notif, req

    resp  = '{"jsonrpc":"2.0","id":1,"result":{"ok":true}}'
    notif = '{"jsonrpc":"2.0","method":"session.event","params":{}}'
    req   = '{"jsonrpc":"2.0","id":2,"method":"hooks.invoke","params":{}}'

    call assert_true('is_response for response', jsonrpc_is_response(resp), failures)
    call assert_true('not notification for response', &
                     .not. jsonrpc_is_notification(resp), failures)
    call assert_true('is_notification for notification', &
                     jsonrpc_is_notification(notif), failures)
    call assert_true('is_request for request', jsonrpc_is_request(req), failures)
    call assert_true('message kind response', jsonrpc_message_kind(resp) == JSONRPC_KIND_RESPONSE, failures)
    call assert_true('message kind notification', &
                     jsonrpc_message_kind(notif) == JSONRPC_KIND_NOTIFICATION, failures)
    call assert_true('message kind request', jsonrpc_message_kind(req) == JSONRPC_KIND_REQUEST, failures)
    call assert_true('response id', jsonrpc_response_id(resp) == 1, failures)
  end subroutine

  ! ------------------------------------------------------------------
  subroutine test_jsonrpc_extract_method(failures)
    integer, intent(inout) :: failures
    character(len=:), allocatable :: m

    m = jsonrpc_extract_method('{"jsonrpc":"2.0","method":"ping","id":1}')
    call assert_eq_str('extract method', 'ping', m, failures)
  end subroutine

  ! ------------------------------------------------------------------
  subroutine test_tool_success(failures)
    integer, intent(inout) :: failures
    type(tool_result) :: r

    r = tool_success('42')
    call assert_true('tool_success is not error', .not. r%is_error, failures)
    call assert_eq_str('tool_success content', '42', r%content, failures)
  end subroutine

  ! ------------------------------------------------------------------
  subroutine test_tool_failure(failures)
    integer, intent(inout) :: failures
    type(tool_result) :: r

    r = tool_failure('oops')
    call assert_true('tool_failure is error', r%is_error, failures)
    call assert_eq_str('tool_failure text', 'oops', r%error_text, failures)
  end subroutine

  ! ------------------------------------------------------------------
  subroutine test_send_options(failures)
    integer, intent(inout) :: failures
    type(send_options) :: opts

    opts%message = 'hello'
    call assert_eq_str('send_options message', 'hello', opts%message, failures)
  end subroutine

  ! ------------------------------------------------------------------
  subroutine test_protocol_version_check(failures)
    integer, intent(inout) :: failures
    character(len=:), allocatable :: message

    call assert_true('server version 4 accepted', copilot_verify_protocol_version( &
                     '{"jsonrpc":"2.0","id":1,"result":{"protocolVersion":4}}', message), failures)
    call assert_true('server version 3 rejected', .not. copilot_verify_protocol_version( &
                     '{"jsonrpc":"2.0","id":1,"result":{"protocolVersion":3}}', message), failures)
    call assert_eq_str('version mismatch message', 'SDK protocol version mismatch: SDK supports ' // &
                       'version 4, but server reports version 3. Please update your SDK or server ' // &
                       'to ensure compatibility.', message, failures)
    call assert_true('missing version rejected', .not. copilot_verify_protocol_version( &
                     '{"jsonrpc":"2.0","id":1,"result":{}}', message), failures)
    call assert_true('missing version message', &
                     index(message, 'server does not report a protocol version') > 0, failures)
  end subroutine

  ! ------------------------------------------------------------------
  ! group_session_params: flat payload -> grouped SDK protocol 4 payload
  subroutine test_group_session_params(failures)
    integer, intent(inout) :: failures
    character(len=:), allocatable :: grouped

    ! Resume: root keys, disableResume rename, unknown root key, null skipped, unknown group
    ! member dropped, create-only member dropped, mcp servers set envValueMode.
    grouped = group_session_params('{"model":"m","streaming":true,"requestPermission":true,' // &
      '"tools":[{"name":"t"}],"hooks":true,"disableResume":true,"customKey":1,"nullKey":null,' // &
      '"mcpServers":{"s":{"command":"x"}},"trustWorkingDirectory":"session",' // &
      '"events":{"bogusMember":true}}', .true.)
    call assert_eq_str('grouped resume payload', '{"model":"m","suppressResumeEvent":true,' // &
      '"customKey":1,"tools":{"definitions":[{"name":"t"}]},"permissions":{"request":true},' // &
      '"events":{"streaming":true},"mcp":{"servers":{"s":{"command":"x"}},"envValueMode":"direct"},' // &
      '"hooks":{"hasHandlers":true}}', grouped, failures)

    ! Create: legacy provider translation, resume-only member dropped, explicit member wins.
    grouped = group_session_params('{"model":"gpt-x","provider":{"type":"openai",' // &
      '"baseUrl":"https://h","apiKey":"k","maxOutputTokens":100},"openCanvases":["c"],' // &
      '"trustWorkingDirectory":"user","reasoningEffort":"low",' // &
      '"inference":{"reasoningEffort":"high"}}', .false.)
    call assert_eq_str('grouped create payload', '{"model":"gpt-x","inference":' // &
      '{"reasoningEffort":"high","providers":[{"name":"default","type":"openai",' // &
      '"baseUrl":"https://h","apiKey":"k"}],"defaultProvider":"default","models":' // &
      '[{"provider":"default","id":"gpt-x","maxOutputTokens":100}]},' // &
      '"github":{"capi":{"enabled":false}},"filesystem":{"trustWorkingDirectory":"user"}}', &
      grouped, failures)

    call assert_true('member table accepts events.streaming', &
                     session_member_allowed('events', 'streaming', .false.), failures)
    call assert_true('member table rejects unknown members', &
                     .not. session_member_allowed('events', 'bogusMember', .false.), failures)
  end subroutine

  ! ------------------------------------------------------------------
  subroutine test_build_session_params(failures)
    integer, intent(inout) :: failures
    type(session_config) :: config, empty_config
    character(len=:), allocatable :: params

    config%model = 'gpt-5'
    config%streaming = .false.
    config%auto_tier = AUTO_TIER_FAST
    config%capi_enabled = .true.
    config%allowed_models = [character(len=6) :: 'gpt-5', 'claude']
    config%model_limits%max_output_tokens = 2048
    config%trust_working_directory = WORKING_DIRECTORY_TRUST_SESSION
    allocate(config%sandbox)
    config%sandbox%allow_bypass = .true.
    allocate(config%providers(1))
    config%providers(1)%name = 'azure'
    config%providers(1)%base_url = 'https://example'
    config%providers(1)%api_key_command = 'get-key'
    config%default_provider = 'azure'
    config%tools = [define_tool('lookup', 'Look up', '{}', lookup_tool, idempotent=.true.)]
    config%on_shell_authentication_request => accept_shell_auth
    config%on_store_memory => remember_fact

    params = copilot_build_session_params(config, .false., '', CLIENT_MODE_CODING_AGENT, 'reg-9')
    call assert_true('model stays at the root', index(params, '{"model":"gpt-5"') == 1, failures)
    call assert_true('streaming false is omitted', index(params, 'streaming') == 0, failures)
    call assert_true('capi carries enabled and autoTier', &
                     index(params, '"capi":{"enabled":true,"autoTier":"fast"}') > 0, failures)
    call assert_true('token provider registration id', &
                     index(params, '"tokenProviderRegistrationId":"reg-9"') > 0, failures)
    call assert_true('allowed models in policy', &
                     index(params, '"policy":{"allowedModels":["gpt-5","claude"]}') > 0, failures)
    call assert_true('max output tokens in capabilities', &
                     index(params, '"capabilities":{"limits":{"max_output_tokens":2048}}') > 0, failures)
    call assert_true('named provider', index(params, '"providers":[{"name":"azure",' // &
                     '"baseUrl":"https://example","apiKeyCommand":"get-key"}]') > 0, failures)
    call assert_true('default provider', index(params, '"defaultProvider":"azure"') > 0, failures)
    call assert_true('trust working directory on create', &
                     index(params, '"filesystem":{"trustWorkingDirectory":"session"}') > 0, failures)
    call assert_true('sandbox bypass', &
                     index(params, '"permissions":{"sandbox":{"enabled":true,"allowBypass":true}}') > 0, failures)
    call assert_true('idempotent tool definition', index(params, '"tools":{"definitions":' // &
                     '[{"name":"lookup","description":"Look up","parameters":{},"hasHandler":true,' // &
                     '"idempotent":true}]}') > 0, failures)
    call assert_true('shell authentication requested', &
                     index(params, '"interaction":{"requestShellAuthentication":true}') > 0, failures)
    call assert_true('memory store registered', &
                     index(params, '"hasMemoryStore":true') > 0, failures)

    config%clear_default_provider = .true.
    config%suppress_resume_event = .true.
    config%allow_transcript_recovery = .false.
    params = copilot_build_session_params(config, .true., 'sess-1')
    call assert_true('resume keeps the session id', index(params, '{"sessionId":"sess-1"') == 1, failures)
    call assert_true('resume clears the default provider', &
                     index(params, '"defaultProvider":null') > 0, failures)
    call assert_true('resume suppresses the resume event', &
                     index(params, '"suppressResumeEvent":true') > 0, failures)
    call assert_true('resume sends transcript recovery', &
                     index(params, '"allowTranscriptRecovery":false') > 0, failures)
    call assert_true('trust is create only', index(params, 'trustWorkingDirectory') == 0, failures)

    empty_config%available_tools = [character(len=4) :: 'view']
    params = copilot_build_session_params(empty_config, .false., '', CLIENT_MODE_EMPTY)
    call assert_true('empty mode available tools', &
                     index(params, '"availableTools":["view"]') > 0, failures)
    call assert_true('empty mode telemetry default', index(params, '"telemetryEnabled":false') > 0, failures)
    call assert_true('empty mode memory default', &
                     index(params, '"memory":{"enabled":false}') > 0, failures)
    call assert_true('empty mode repository hooks default', &
                     index(params, '"hooks":{"enableRepositoryHooks":false}') > 0, failures)
    call assert_eq_str('client mode alias', CLIENT_MODE_CODING_AGENT, &
                       normalize_client_mode(CLIENT_MODE_COPILOT_CLI), failures)
  end subroutine

  ! ------------------------------------------------------------------
  subroutine test_session_server_requests(failures)
    integer, intent(inout) :: failures
    type(copilot_session_type) :: session
    type(session_config) :: config
    type(network_options) :: network
    character(len=:), allocatable :: result_json, error_text
    logical :: handled

    session%session_id = 'sess-1'
    session%is_active = .true.
    config%on_shell_authentication_request => accept_shell_auth
    config%on_store_memory => remember_fact
    config%on_subagent_start => add_subagent_context
    config%github_token_provider => provide_token
    call session%configure(config, network, 'reg-1')

    call session%answer_request('shellAuthentication.request', '{"sessionId":"sess-1",' // &
      '"requestId":"r1","program":"ssh","prompt":"Password:","inputKind":"secret"}', &
      handled, result_json, error_text)
    call assert_eq_str('shell auth accepted', '{"action":"accept","value":"s3cret"}', result_json, failures)

    call session%answer_request('shellAuthentication.cancel', '{"sessionId":"sess-1","requestId":"r2"}', &
      handled, result_json, error_text)
    call assert_eq_str('shell auth cancel reply', '{}', result_json, failures)
    call session%answer_request('shellAuthentication.request', '{"sessionId":"sess-1","requestId":"r2",' // &
      '"inputKind":"secret"}', handled, result_json, error_text)
    call assert_eq_str('cancelled shell auth declined', '{"action":"cancel"}', result_json, failures)

    call session%answer_request('memoryStore.store', '{"sessionId":"sess-1","subject":"build",' // &
      '"fact":"use fpm","citations":"README","reason":"setup"}', handled, result_json, error_text)
    call assert_eq_str('memory store reply', 'null', result_json, failures)
    call assert_eq_str('memory stored', 'use fpm', last_stored_fact, failures)

    call session%answer_request('hooks.invoke', '{"sessionId":"sess-1","hookType":"subagentStart",' // &
      '"input":{"agentName":"explore","cwd":"/w"}}', handled, result_json, error_text)
    call assert_eq_str('subagent start output', '{"output":{"additionalContext":"agent explore in /w"}}', &
                       result_json, failures)

    call session%answer_request('gitHubToken.getToken', '{"registrationId":"reg-1",' // &
      '"host":"github.com","reason":"sessionStart"}', handled, result_json, error_text)
    call assert_eq_str('github token', '{"kind":"token","accessToken":"gho_test","expiresIn":28800}', &
                       result_json, failures)
    call session%answer_request('gitHubToken.getToken', '{"registrationId":"other","host":"github.com"}', &
      handled, result_json, error_text)
    call assert_true('unknown token registration fails', len(error_text) > 0, failures)

    call session%answer_request('hooks.invoke', '{"sessionId":"other","hookType":"subagentStart"}', &
      handled, result_json, error_text)
    call assert_true('request for another session not handled', .not. handled, failures)
    call session%answer_request('network.resolveProxy', '{"url":"https://x"}', &
      handled, result_json, error_text)
    call assert_true('network callback missing is an error', handled .and. len(error_text) > 0, failures)
    call assert_eq_str('no network provider params', '', copilot_network_provider_params(network), failures)
  end subroutine

  ! ------------------------------------------------------------------
  subroutine test_v3_parsers(failures)
    integer, intent(inout) :: failures
    type(tool_shell_output_data) :: output
    type(policy_helper_failure) :: failure
    logical :: found

    call parse_tool_shell_output('{"jsonrpc":"2.0","method":"session.event","params":{"sessionId":"s",' // &
      '"event":{"type":"tool.shell_output","data":{"toolCallId":"c1","text":"hi\n","sequence":2,' // &
      '"stream":"stdout"}}}}', output, found)
    call assert_true('shell output parsed', found, failures)
    call assert_eq_str('shell output text', 'hi' // achar(10), output%text, failures)
    call assert_true('shell output sequence', output%sequence == 2, failures)
    call assert_eq_str('shell output stream', 'stdout', output%stream, failures)

    call parse_policy_helper_failure('{"code":-32000,"message":"blocked","data":{"policyHelperFailure":' // &
      '{"category":"timeout","failureMode":"failClosed","message":"helper timed out",' // &
      '"previousPolicyRetained":true,"reason":"sessionStart","severity":"error"}}}', failure, found)
    call assert_true('policy helper failure parsed', found, failures)
    call assert_eq_str('policy helper category', 'timeout', failure%category, failures)
    call assert_true('policy retained', failure%previous_policy_retained, failures)
    call assert_eq_str('message source agent', 'agent-42', message_source_agent('42'), failures)
  end subroutine

  ! ------------------------------------------------------------------
  subroutine test_user_input_request(failures)
    integer, intent(inout) :: failures
    type(copilot_session_type) :: session
    type(session_config) :: config
    character(len=:), allocatable :: result_json, error_text, params
    logical :: handled

    session%session_id = 'sess-1'
    session%is_active = .true.
    config%on_user_input_request => answer_with_image
    call session%configure(config)

    call session%answer_request('userInput.request', '{"sessionId":"sess-1","question":"Screenshot?",' // &
      '"requestId":"r9","imageAttachmentConstraints":{"allowedMimeTypes":["image/png","image/jpeg"],' // &
      '"maxBytesPerImage":1024,"maxCount":2},"_meta":{"k":1}}', handled, result_json, error_text)
    call assert_eq_str('image answer', '{"answer":"","wasFreeform":true,"attachments":[{"type":"image",' // &
      '"data":"aGk=","mimeType":"image/png","displayName":"shot.png"}]}', result_json, failures)
    call assert_eq_str('request id passed through', 'r9', last_user_input%request_id, failures)
    call assert_true('constraints passed through', allocated(last_user_input%image_attachment_constraints), &
                     failures)
    if (allocated(last_user_input%image_attachment_constraints)) then
      call assert_eq_str('allowed mime type', 'image/jpeg', &
                         last_user_input%image_attachment_constraints%allowed_mime_types(2), failures)
      call assert_true('max count', last_user_input%image_attachment_constraints%max_count == 2, failures)
    end if
    call assert_eq_str('meta passed through', '{"k":1}', last_user_input%meta_json, failures)

    call session%answer_request('userInput.request', '{"sessionId":"sess-1","question":"Proceed?"}', &
      handled, result_json, error_text)
    call assert_eq_str('attachments omitted when unset', '{"answer":"yes","wasFreeform":true}', &
                       result_json, failures)

    params = copilot_build_session_params(config, .false., '')
    call assert_true('user input requested', index(params, '"requestUserInput":true') > 0, failures)
  end subroutine

  ! ------------------------------------------------------------------
  ! A session.event notification for session sess-1.
  function event_message(event_type, data_json) result(msg)
    character(len=*), intent(in) :: event_type, data_json
    character(len=:), allocatable :: msg

    msg = '{"jsonrpc":"2.0","method":"session.event","params":{"sessionId":"sess-1","event":{"type":"' // &
          event_type // '","data":' // data_json // ',"id":"ev-1","timestamp":"2026-11-25T00:00:01Z"}}}'
  end function event_message

  ! A JSON-RPC success response.
  function ok_response(id, result_json) result(msg)
    integer, intent(in) :: id
    character(len=*), intent(in) :: result_json
    character(len=:), allocatable :: msg
    character(len=20) :: buf

    write(buf, '(I0)') id
    msg = '{"jsonrpc":"2.0","id":' // trim(buf) // ',"result":' // result_json // '}'
  end function ok_response

  ! The message an in-memory client wrote as request id, with the given method and params.
  function request_text(id, method, params) result(msg)
    integer, intent(in) :: id
    character(len=*), intent(in) :: method, params
    character(len=:), allocatable :: msg
    character(len=20) :: buf

    write(buf, '(I0)') id
    msg = '{"jsonrpc":"2.0","id":' // trim(buf) // ',"method":"' // method // '","params":' // params // '}'
  end function request_text

  ! ------------------------------------------------------------------
  ! external_tool.requested -> tool callback -> session.tools.handlePendingToolCall; progress;
  ! external_tool.completed before the answer's response; tools the session does not own.
  subroutine test_external_tool_event(failures)
    integer, intent(inout) :: failures
    type(jsonrpc_client), target :: rpc
    type(copilot_session_type) :: session
    type(session_config) :: config
    type(send_options) :: sopts
    type(send_and_wait_result) :: result

    call jsonrpc_create_memory(rpc)
    call copilot_session_create(session, 'sess-1', rpc)
    config%tools = [define_tool('encrypt_string', 'Encrypts a string', '{"type":"object"}', encrypt_tool)]
    call session%configure(config)

    call jsonrpc_memory_feed(rpc, event_message('external_tool.requested', '{"requestId":"r1",' // &
      '"sessionId":"sess-1","toolCallId":"tc1","toolName":"encrypt_string","arguments":{"input":"Hello"}}'))
    ! session.send is request 1, the progress report 2 (CLI 1.0.113 rejects it), the answer 3.
    call jsonrpc_memory_feed(rpc, '{"jsonrpc":"2.0","id":2,"error":{"code":-32601,' // &
      '"message":"Unhandled method session.tools.reportProgress"}}')
    call jsonrpc_memory_feed(rpc, event_message('external_tool.completed', '{"requestId":"r1"}'))
    call jsonrpc_memory_feed(rpc, ok_response(3, '{"success":true}'))
    call jsonrpc_memory_feed(rpc, event_message('external_tool.requested', '{"requestId":"r2",' // &
      '"toolCallId":"tc2","toolName":"other_tool","arguments":{}}'))
    call jsonrpc_memory_feed(rpc, event_message('external_tool.requested', '{"requestId":"r3",' // &
      '"toolCallId":"tc3","toolName":"encrypt_string","arguments":{},"hasHandler":false}'))
    call jsonrpc_memory_feed(rpc, event_message('assistant.message', '{"content":"The encrypted string is: **HELLO**"}'))
    call jsonrpc_memory_feed(rpc, event_message('session.idle', '{}'))

    tool_calls = 0
    sopts%message = 'Use encrypt_string to encrypt this string: Hello'
    call session%send_and_wait(sopts, result)
    call assert_true('tool turn has no error', .not. result%is_error, failures)
    call assert_eq_str('tool turn final message', 'The encrypted string is: **HELLO**', result%message, failures)
    call assert_true('tool callback ran once', tool_calls == 1, failures)
    call assert_eq_str('tool arguments', '{"input":"Hello"}', last_tool_args, failures)
    call assert_eq_str('invocation request id', 'r1', saved_invocation%request_id, failures)
    call assert_eq_str('invocation tool call id', 'tc1', saved_invocation%tool_call_id, failures)
    call assert_true('send, progress, and one answer written', jsonrpc_memory_written_count(rpc) == 3, failures)
    call assert_eq_str('progress report', request_text(2, 'session.tools.reportProgress', &
      '{"sessionId":"sess-1","requestId":"r1","message":"encrypting"}'), jsonrpc_memory_written(rpc, 2), failures)
    call assert_eq_str('tool answer', request_text(3, 'session.tools.handlePendingToolCall', &
      '{"sessionId":"sess-1","requestId":"r1","result":"HELLO"}'), jsonrpc_memory_written(rpc, 3), failures)

    ! A retained invocation reports nothing after its callback returned.
    call saved_invocation%report_progress('late')
    call assert_true('progress after return sends nothing', jsonrpc_memory_written_count(rpc) == 3, failures)
  end subroutine

  ! ------------------------------------------------------------------
  ! A failing tool answers with error; success false is not an error; a rejected result is
  ! answered once more with the error.
  subroutine test_tool_answers(failures)
    integer, intent(inout) :: failures
    type(jsonrpc_client), target :: rpc
    type(copilot_session_type) :: session
    type(session_config) :: config
    type(session_event) :: evt
    integer :: first

    call jsonrpc_create_memory(rpc)
    call copilot_session_create(session, 'sess-1', rpc)
    config%tools = [define_tool('fail', 'Fails', '{}', failing_tool), &
                    define_tool('encrypt_string', 'Encrypts a string', '{}', encrypt_tool)]
    call session%configure(config)

    first = rpc%next_id
    call jsonrpc_memory_feed(rpc, ok_response(first, '{"success":false}'))
    call session%process_event_message(event_message('external_tool.requested', '{"requestId":"r9",' // &
      '"toolCallId":"tc9","toolName":"fail","arguments":{"x":1}}'), evt)
    call assert_eq_str('failing tool answers with error', request_text(first, &
      'session.tools.handlePendingToolCall', '{"sessionId":"sess-1","requestId":"r9",' // &
      '"error":"boom: {\"x\":1} fail"}'), jsonrpc_memory_written(rpc, 1), failures)
    call assert_true('success false is not retried', jsonrpc_memory_written_count(rpc) == 1, failures)

    ! encrypt_tool reports progress (first + 1), then answers (first + 2).
    call jsonrpc_memory_feed(rpc, '{"jsonrpc":"2.0","id":' // int_str(first + 2) // &
      ',"error":{"code":-32602,"message":"bad result"}}')
    call jsonrpc_memory_feed(rpc, ok_response(first + 3, '{"success":true}'))
    call session%process_event_message(event_message('external_tool.requested', '{"requestId":"r10",' // &
      '"toolCallId":"tc10","toolName":"encrypt_string","arguments":{}}'), evt)
    call assert_eq_str('rejected result answered with the error', request_text(first + 3, &
      'session.tools.handlePendingToolCall', '{"sessionId":"sess-1","requestId":"r10","error":"bad result"}'), &
      jsonrpc_memory_written(rpc, 4), failures)
  end subroutine

  ! ------------------------------------------------------------------
  ! permission.requested -> handler -> session.permissions.handlePendingPermissionRequest
  subroutine test_permission_event(failures)
    integer, intent(inout) :: failures
    type(jsonrpc_client), target :: rpc
    type(copilot_session_type) :: session
    type(session_config) :: config
    type(session_event) :: evt
    character(len=:), allocatable :: event, params
    integer :: id, count

    call jsonrpc_create_memory(rpc)
    call copilot_session_create(session, 'sess-1', rpc)
    config%on_permission_request => approve_legacy
    call session%configure(config)
    event = event_message('permission.requested', '{"requestId":"p1","permissionRequest":' // &
      '{"kind":"custom-tool","toolCallId":"tc1","toolName":"encrypt_string","args":{"input":"Hello"}},' // &
      '"promptRequest":{"kind":"custom-tool"},"agentMode":"interactive","ownerSessionId":"sess-1"}')

    id = rpc%next_id
    call jsonrpc_memory_feed(rpc, ok_response(id, '{"success":true}'))
    call session%process_event_message(event, evt)
    call assert_eq_str('legacy approval sent as approve-once', request_text(id, &
      'session.permissions.handlePendingPermissionRequest', '{"sessionId":"sess-1","requestId":"p1",' // &
      '"result":{"kind":"approve-once"}}'), jsonrpc_memory_written(rpc, 1), failures)
    call assert_eq_str('permission kind passed through', 'custom-tool', last_permission%kind, failures)
    call assert_eq_str('permission tool name', 'encrypt_string', last_permission%tool_name, failures)
    call assert_eq_str('permission request id', 'p1', last_permission%request_id, failures)
    call assert_eq_str('permission agent mode', 'interactive', last_permission%agent_mode, failures)

    session%on_permission_request => deny_interactively
    id = rpc%next_id
    call jsonrpc_memory_feed(rpc, ok_response(id, '{"success":false}'))
    call session%process_event_message(event, evt)
    call assert_true('legacy denial sent as reject', index(jsonrpc_memory_written(rpc, 2), &
      '"result":{"kind":"reject"}') > 0, failures)

    session%on_permission_request => deny_legacy
    id = rpc%next_id
    call jsonrpc_memory_feed(rpc, ok_response(id, '{"success":true}'))
    call session%process_event_message(event, evt)
    call assert_true('denied with reason sent as reject feedback', index(jsonrpc_memory_written(rpc, 3), &
      '"result":{"kind":"reject","feedback":"not allowed"}') > 0, failures)

    session%on_permission_request => bogus_kind
    id = rpc%next_id
    call jsonrpc_memory_feed(rpc, ok_response(id, '{"success":true}'))
    call session%process_event_message(event, evt)
    call assert_true('unknown kind sent as user-not-available', index(jsonrpc_memory_written(rpc, 4), &
      '"result":{"kind":"user-not-available"}') > 0, failures)

    ! A delivery failure falls back to user-not-available.
    session%on_permission_request => approve_legacy
    id = rpc%next_id
    call jsonrpc_memory_feed(rpc, '{"jsonrpc":"2.0","id":' // int_str(id) // &
      ',"error":{"code":-32603,"message":"boom"}}')
    call jsonrpc_memory_feed(rpc, ok_response(id + 1, '{"success":true}'))
    call session%process_event_message(event, evt)
    call assert_true('failed answer falls back to user-not-available', index(jsonrpc_memory_written(rpc, 6), &
      '"result":{"kind":"user-not-available"}') > 0, failures)

    count = jsonrpc_memory_written_count(rpc)
    session%on_permission_request => leave_unanswered
    call session%process_event_message(event, evt)
    session%on_permission_request => approve_legacy
    call session%process_event_message(event_message('permission.requested', '{"requestId":"p2",' // &
      '"permissionRequest":{"kind":"read"},"resolvedByHook":true}'), evt)
    call assert_true('no-result and resolvedByHook are not answered', &
                     jsonrpc_memory_written_count(rpc) == count, failures)

    params = copilot_build_session_params(config, .false., '')
    call assert_true('permission handler requests permissions', &
                     index(params, '"permissions":{"request":true}') > 0, failures)
  end subroutine

  ! ------------------------------------------------------------------
  ! elicitation.requested and command.execute dispatch
  subroutine test_elicitation_and_command_events(failures)
    integer, intent(inout) :: failures
    type(jsonrpc_client), target :: rpc
    type(copilot_session_type) :: session
    type(session_config) :: config
    type(session_event) :: evt
    character(len=:), allocatable :: params
    integer :: id

    call jsonrpc_create_memory(rpc)
    call copilot_session_create(session, 'sess-1', rpc)
    config%on_elicitation_request => accept_form
    allocate(config%commands(2))
    config%commands(1)%name = 'deploy'
    config%commands(1)%description = 'Deploy the app'
    config%commands(1)%handler => deploy_command
    config%commands(2)%name = 'broken'
    config%commands(2)%handler => broken_command
    call session%configure(config)

    id = rpc%next_id
    call jsonrpc_memory_feed(rpc, ok_response(id, '{"success":true}'))
    call session%process_event_message(event_message('elicitation.requested', '{"requestId":"e1",' // &
      '"message":"Your name?","mode":"form","requestedSchema":{"type":"object","properties":' // &
      '{"name":{"type":"string"}}},"elicitationSource":"crm"}'), evt)
    call assert_eq_str('elicitation answer', request_text(id, 'session.ui.handlePendingElicitation', &
      '{"sessionId":"sess-1","requestId":"e1","result":{"action":"accept","content":{"name":"Ada"}}}'), &
      jsonrpc_memory_written(rpc, 1), failures)
    call assert_eq_str('elicitation message', 'Your name?', last_elicitation%message, failures)
    call assert_eq_str('elicitation source', 'crm', last_elicitation%elicitation_source, failures)

    id = rpc%next_id
    call jsonrpc_memory_feed(rpc, ok_response(id, '{"success":true}'))
    call session%process_event_message(event_message('command.execute', '{"requestId":"c1",' // &
      '"command":"/deploy staging","commandName":"deploy","args":"staging"}'), evt)
    call assert_eq_str('command answer', request_text(id, 'session.commands.handlePendingCommand', &
      '{"sessionId":"sess-1","requestId":"c1"}'), jsonrpc_memory_written(rpc, 2), failures)
    call assert_eq_str('command args', 'staging', last_command_args, failures)

    id = rpc%next_id
    call jsonrpc_memory_feed(rpc, ok_response(id, '{"success":true}'))
    call session%process_event_message(event_message('command.execute', '{"requestId":"c2",' // &
      '"command":"/broken now","commandName":"broken","args":"now"}'), evt)
    call assert_eq_str('failing command answer', request_text(id, 'session.commands.handlePendingCommand', &
      '{"sessionId":"sess-1","requestId":"c2","error":"deploy failed for now"}'), &
      jsonrpc_memory_written(rpc, 3), failures)

    id = rpc%next_id
    call jsonrpc_memory_feed(rpc, ok_response(id, '{"success":true}'))
    call session%process_event_message(event_message('command.execute', '{"requestId":"c3",' // &
      '"command":"/nope","commandName":"nope","args":""}'), evt)
    call assert_eq_str('unknown command answer', request_text(id, 'session.commands.handlePendingCommand', &
      '{"sessionId":"sess-1","requestId":"c3","error":"Unknown command: nope"}'), &
      jsonrpc_memory_written(rpc, 4), failures)

    params = copilot_build_session_params(config, .false., '')
    call assert_true('elicitation requested', index(params, '"requestElicitation":true') > 0, failures)
    call assert_true('commands with handlers declared', index(params, '"commands":[{"name":"deploy",' // &
      '"description":"Deploy the app"},{"name":"broken","description":""}]') > 0, failures)
  end subroutine

  ! ------------------------------------------------------------------
  ! extensionSources, extensionPaths, workingDirectory, MCP deferTools, occurredAt
  subroutine test_v32_session_options(failures)
    integer, intent(inout) :: failures
    type(session_config) :: config
    type(mcp_server_config) :: servers(2)
    type(session_event) :: evt
    character(len=:), allocatable :: params

    params = copilot_build_session_params(config, .false., '')
    call assert_true('extension keys omitted when unset', index(params, 'extension') == 0, failures)

    allocate(config%extension_sources)
    config%extension_sources%plugins = .false.
    config%extension_paths = [character(len=20) :: 'ext/a.mjs', 'ext/b.cjs']
    config%working_directory = '/work'
    params = copilot_build_session_params(config, .false., '')
    call assert_true('only set extension sources', index(params, '"extensionSources":{"plugins":false}') > 0, &
                     failures)
    call assert_true('extension paths at the root', &
                     index(params, '"extensionPaths":["ext/a.mjs","ext/b.cjs"]') > 0, failures)
    call assert_true('working directory at the root', index(params, '"workingDirectory":"/work"') > 0, failures)

    config%extension_sources%user = .true.
    config%extension_paths = [character(len=1) :: ]
    params = copilot_build_session_params(config, .true., 'sess-1')
    call assert_true('resume extension sources', &
                     index(params, '"extensionSources":{"user":true,"plugins":false}') > 0, failures)
    call assert_true('empty extension paths sent on resume', index(params, '"extensionPaths":[]') > 0, failures)

    servers(1)%name = 'local'
    servers(1)%command = 'mcp-server'
    servers(1)%args = [character(len=8) :: '--stdio']
    servers(1)%defer_tools = TOOL_DEFER_NEVER
    servers(2)%name = 'remote'
    servers(2)%server_type = 'http'
    servers(2)%url = 'https://mcp.example'
    servers(2)%defer_tools = TOOL_DEFER_AUTO
    call assert_eq_str('mcp servers with deferTools', '{"local":{"command":"mcp-server","args":["--stdio"],' // &
      '"deferTools":"never"},"remote":{"type":"http","url":"https://mcp.example","deferTools":"auto"}}', &
      mcp_servers_json(servers), failures)

    call parse_session_event('{"jsonrpc":"2.0","method":"session.event","params":{"sessionId":"s",' // &
      '"event":{"type":"tool.execution_progress","data":{"toolCallId":"tc","progressMessage":"half"},' // &
      '"id":"e9","timestamp":"2026-11-25T10:00:05Z","occurredAt":"2026-11-25T10:00:01Z","agentId":"sub"}}}', evt)
    call assert_eq_str('event type', EVENT_TOOL_EXECUTION_PROGRESS, evt%event_type, failures)
    call assert_eq_str('event occurredAt', '2026-11-25T10:00:01Z', evt%occurred_at, failures)
    call assert_eq_str('event timestamp', '2026-11-25T10:00:05Z', evt%timestamp, failures)
    call assert_eq_str('event agent id', 'sub', evt%agent_id, failures)
    call parse_session_event('{"type":"session.idle","data":{},"id":"e1","timestamp":"t"}', evt)
    call assert_true('occurredAt unallocated when absent', .not. allocated(evt%occurred_at), failures)
  end subroutine

  ! ------------------------------------------------------------------
  ! Host policy pre-check: capabilities, configure, the callback, and the missing owner error
  subroutine test_host_policy_pre_check(failures)
    integer, intent(inout) :: failures
    type(copilot_client), target :: client
    type(copilot_client_options) :: opts
    type(session_config) :: config
    type(copilot_session_type) :: session
    character(len=:), allocatable :: sid
    integer :: ios, first, count
    logical :: handled

    opts%auto_start = .false.
    call copilot_client_create(client, opts)
    call jsonrpc_create_memory(client%rpc)
    allocate(config%host_policy_pre_check)
    config%host_policy_pre_check%policy_revision = 7
    config%host_policy_pre_check%on_request => approve_policy

    call jsonrpc_memory_feed(client%rpc, ok_response(1, '{}'))
    call jsonrpc_memory_feed(client%rpc, ok_response(2, '{"assistedApproval":false,' // &
      '"bypassPermissions":false,"hostPolicyPreCheck":true}'))
    call jsonrpc_memory_feed(client%rpc, ok_response(3, '{"success":true}'))
    call client%create_session(config, session, ios)
    call assert_true('create with pre-check succeeds', ios == 0, failures)
    sid = session%session_id
    call assert_true('pre-check option not sent on create', &
                     index(jsonrpc_memory_written(client%rpc, 1), 'hostPolicy') == 0, failures)
    call assert_eq_str('capabilities requested', request_text(2, 'session.permissions.getCapabilities', &
      '{"sessionId":"' // sid // '"}'), jsonrpc_memory_written(client%rpc, 2), failures)
    call assert_eq_str('pre-check configured', request_text(3, 'session.permissions.configure', &
      '{"sessionId":"' // sid // '","hostPolicyPreCheck":{"enabled":true,"policyRevision":7}}'), &
      jsonrpc_memory_written(client%rpc, 3), failures)

    count = jsonrpc_memory_written_count(client%rpc)
    call client%handle_server_request('{"jsonrpc":"2.0","id":"hp1","method":"hostPolicy.preCheck",' // &
      '"params":{"sessionId":"' // sid // '","requestId":"q1","permissionRequest":{"kind":"read"},' // &
      '"promptRequest":{"kind":"read"},"agentMode":"autopilot","policyRevision":7}}', handled, ios)
    call assert_eq_str('pre-check answered by the callback', &
      '{"jsonrpc":"2.0","id":"hp1","result":{"decision":"approve","policyRevision":7}}', &
      jsonrpc_memory_written(client%rpc, count + 1), failures)
    call assert_eq_str('pre-check request passed through', '{"kind":"read"}', &
                       last_policy_request%permission_request_json, failures)
    call assert_eq_str('pre-check agent mode', 'autopilot', last_policy_request%agent_mode, failures)

    call client%handle_server_request('{"jsonrpc":"2.0","id":"hp2","method":"hostPolicy.preCheck",' // &
      '"params":{"sessionId":"unknown","requestId":"q2","permissionRequest":{},"promptRequest":{},' // &
      '"policyRevision":7}}', handled, ios)
    call assert_eq_str('pre-check without an owner', '{"jsonrpc":"2.0","id":"hp2","error":{"code":-32600,' // &
      '"message":"Host policy pre-check owner is unavailable"}}', &
      jsonrpc_memory_written(client%rpc, count + 2), failures)

    ! No configure when the runtime does not support the pre-check.
    first = client%rpc%next_id
    call jsonrpc_memory_feed(client%rpc, ok_response(first, '{}'))
    call jsonrpc_memory_feed(client%rpc, ok_response(first + 1, '{"assistedApproval":true,' // &
      '"bypassPermissions":false}'))
    count = jsonrpc_memory_written_count(client%rpc)
    call client%create_session(config, session, ios)
    call assert_true('create without pre-check support succeeds', ios == 0, failures)
    call assert_true('no configure without the capability', &
                     jsonrpc_memory_written_count(client%rpc) == count + 2, failures)
  end subroutine

  ! ------------------------------------------------------------------
  ! commands.list and contextBoard.getConsolidationPrompt
  subroutine test_v32_server_rpcs(failures)
    integer, intent(inout) :: failures
    type(copilot_client), target :: client
    type(copilot_client_options) :: opts
    character(len=:), allocatable :: json, prompt
    integer :: ios

    opts%auto_start = .false.
    call copilot_client_create(client, opts)
    call jsonrpc_create_memory(client%rpc)
    call jsonrpc_memory_feed(client%rpc, ok_response(1, '{"commands":[{"name":"help",' // &
      '"description":"Show help","kind":"runtime","allowDuringAgentExecution":true}]}'))
    call jsonrpc_memory_feed(client%rpc, ok_response(2, '{"commands":[]}'))
    call jsonrpc_memory_feed(client%rpc, ok_response(3, '{"prompt":"Consolidate the board.\nKeep it short."}'))

    call client%list_commands(json, ios, include_unavailable=.true.)
    call assert_true('commands.list succeeds', ios == 0, failures)
    call assert_eq_str('commands.list with includeUnavailable', request_text(1, 'commands.list', &
      '{"includeUnavailable":true}'), jsonrpc_memory_written(client%rpc, 1), failures)
    call assert_true('commands.list result', index(json, '"name":"help"') > 0, failures)
    call client%list_commands(json, ios)
    call assert_eq_str('commands.list without parameters', request_text(2, 'commands.list', '{}'), &
                       jsonrpc_memory_written(client%rpc, 2), failures)

    call client%get_context_board_consolidation_prompt(prompt, ios)
    call assert_eq_str('context board request', request_text(3, 'contextBoard.getConsolidationPrompt', '{}'), &
                       jsonrpc_memory_written(client%rpc, 3), failures)
    call assert_eq_str('context board prompt', 'Consolidate the board.' // achar(10) // 'Keep it short.', &
                       prompt, failures)
  end subroutine

  function int_str(value) result(text)
    integer, intent(in) :: value
    character(len=:), allocatable :: text
    character(len=20) :: buf

    write(buf, '(I0)') value
    text = trim(buf)
  end function int_str

end program test_client
