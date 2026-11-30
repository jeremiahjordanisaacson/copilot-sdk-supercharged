! -------------------------------------------------------------------------------------
!  Copyright (c) Microsoft Corporation. All rights reserved.
! -------------------------------------------------------------------------------------

!> JSON-RPC 2.0 transport layer.
!! Reads and writes Content-Length-framed JSON-RPC messages over the pipes of the spawned
!! Copilot CLI (jsonrpc_create_process), over Fortran units (jsonrpc_create), or in memory
!! for tests (jsonrpc_create_memory). Session event notifications read while a caller waits
!! for a response are kept in a FIFO queue (queue_event / take_event).
module copilot_jsonrpc
  use iso_fortran_env, only: int32, int64, error_unit
  use iso_c_binding, only: c_intptr_t
  use copilot_json, only: json_get_raw, json_get_string, json_get_integer, json_quote, &
                          json_object, json_parse_object, json_object_find
  use copilot_process, only: process_write, process_read, process_close
  implicit none
  private

  public :: jsonrpc_client, jsonrpc_create, jsonrpc_destroy
  public :: jsonrpc_create_process, jsonrpc_create_memory
  public :: jsonrpc_memory_feed, jsonrpc_memory_written_count, jsonrpc_memory_written
  public :: jsonrpc_send_request, jsonrpc_send_notification
  public :: jsonrpc_read_message, jsonrpc_build_request
  public :: jsonrpc_build_notification, jsonrpc_extract_id
  public :: jsonrpc_extract_method, jsonrpc_extract_result
  public :: jsonrpc_extract_error, jsonrpc_is_response
  public :: jsonrpc_is_notification, jsonrpc_is_request
  public :: jsonrpc_extract_raw_id, jsonrpc_build_response, jsonrpc_build_error_response
  public :: jsonrpc_response_error, jsonrpc_error_code, jsonrpc_error_message
  public :: jsonrpc_message_kind, jsonrpc_response_id
  public :: JSONRPC_METHOD_NOT_FOUND, JSONRPC_INTERNAL_ERROR, JSONRPC_INVALID_REQUEST
  public :: JSONRPC_KIND_INVALID, JSONRPC_KIND_RESPONSE, JSONRPC_KIND_REQUEST, JSONRPC_KIND_NOTIFICATION
  public :: JSONRPC_READ_TIMEOUT, JSONRPC_END_OF_STREAM

  integer, parameter :: MAX_MSG_LEN = 1048576  ! 1 MB (Fortran unit transport)
  integer, parameter :: MAX_PROCESS_MSG_LEN = 67108864  ! 64 MB (process transport)
  integer, parameter :: HEADER_BUF  = 256
  integer, parameter :: READ_CHUNK  = 65536
  !> Session event notifications kept while nobody processes them; the oldest are dropped.
  integer, parameter :: MAX_QUEUED_EVENTS = 10000

  !> Standard JSON-RPC error codes used when answering server requests.
  integer, parameter :: JSONRPC_INVALID_REQUEST  = -32600
  integer, parameter :: JSONRPC_METHOD_NOT_FOUND = -32601
  integer, parameter :: JSONRPC_INTERNAL_ERROR   = -32603

  !> Message kinds reported by jsonrpc_message_kind.
  integer, parameter :: JSONRPC_KIND_INVALID      = 0
  integer, parameter :: JSONRPC_KIND_RESPONSE     = 1
  integer, parameter :: JSONRPC_KIND_REQUEST      = 2
  integer, parameter :: JSONRPC_KIND_NOTIFICATION = 3

  !> read_message iostat values: no complete message within timeout_ms (same value as
  !! COPILOT_IOSTAT_TIMEOUT), and the connection's input ended (the CLI exited).
  integer, parameter :: JSONRPC_READ_TIMEOUT  = -104
  integer, parameter :: JSONRPC_END_OF_STREAM = -1

  !> One JSON-RPC message (and, for queued session events, the session it belongs to).
  type :: jsonrpc_message
    character(len=:), allocatable :: text
    character(len=:), allocatable :: session_id
  end type jsonrpc_message

  !> JSON-RPC client state
  type :: jsonrpc_client
    integer :: stdin_unit  = -1
    integer :: stdout_unit = -1
    integer :: next_id     = 1
    logical :: connected   = .false.
    !> Handle of the spawned CLI process (0 when the connection uses units or memory).
    integer(c_intptr_t) :: process = 0
    !> Bytes read from the CLI that do not form a complete message yet.
    character(len=:), allocatable :: read_buffer
    !> In-memory transport (tests): scripted inbound messages and the messages written.
    logical :: in_memory = .false.
    type(jsonrpc_message), allocatable :: inbound(:)
    integer :: inbound_next = 1
    integer :: inbound_count = 0
    type(jsonrpc_message), allocatable :: written(:)
    integer :: written_count = 0
    !> session.event notifications read while waiting for a response, oldest first.
    type(jsonrpc_message), allocatable :: events(:)
    integer :: event_count = 0
  contains
    procedure :: send_request    => jrpc_send_request
    procedure :: send_notification => jrpc_send_notification
    procedure :: send_response   => jrpc_send_response
    procedure :: send_error_response => jrpc_send_error_response
    procedure :: read_message    => jrpc_read_message
    procedure :: get_next_id     => jrpc_get_next_id
    procedure :: queue_event     => jrpc_queue_event
    procedure :: take_event      => jrpc_take_event
  end type jsonrpc_client

contains

  ! --------------------------------------------------------------------------
  ! Constructor / destructor
  ! --------------------------------------------------------------------------

  !> Create a JSON-RPC client with the given I/O units.
  subroutine jsonrpc_create(client, in_unit, out_unit)
    type(jsonrpc_client), intent(out) :: client
    integer, intent(in) :: in_unit, out_unit

    client%stdin_unit  = in_unit
    client%stdout_unit = out_unit
    client%next_id     = 1
    client%connected   = .true.
  end subroutine jsonrpc_create

  !> Create a JSON-RPC client over the pipes of a process started with process_spawn.
  !! The client owns the handle: jsonrpc_destroy stops the process.
  subroutine jsonrpc_create_process(client, handle)
    type(jsonrpc_client), intent(out) :: client
    integer(c_intptr_t), intent(in) :: handle

    client%process = handle
    client%read_buffer = ''
    client%next_id = 1
    client%connected = .true.
  end subroutine jsonrpc_create_process

  !> Create an in-memory JSON-RPC client for tests: read_message returns the messages given
  !! to jsonrpc_memory_feed in order (then iostat = JSONRPC_END_OF_STREAM), and every message
  !! written is recorded (jsonrpc_memory_written).
  subroutine jsonrpc_create_memory(client)
    type(jsonrpc_client), intent(out) :: client

    client%in_memory = .true.
    client%next_id = 1
    client%connected = .true.
  end subroutine jsonrpc_create_memory

  !> Script the next inbound message of an in-memory client.
  subroutine jsonrpc_memory_feed(client, message)
    type(jsonrpc_client), intent(inout) :: client
    character(len=*), intent(in) :: message

    call append_message(client%inbound, client%inbound_count, message, '')
  end subroutine jsonrpc_memory_feed

  !> Number of messages an in-memory client has written.
  function jsonrpc_memory_written_count(client) result(n)
    type(jsonrpc_client), intent(in) :: client
    integer :: n

    n = client%written_count
  end function jsonrpc_memory_written_count

  !> Message number i (1-based) written by an in-memory client ('' when out of range).
  function jsonrpc_memory_written(client, i) result(message)
    type(jsonrpc_client), intent(in) :: client
    integer, intent(in) :: i
    character(len=:), allocatable :: message

    message = ''
    if (i < 1 .or. i > client%written_count) return
    message = client%written(i)%text
  end function jsonrpc_memory_written

  !> Destroy a JSON-RPC client. A spawned CLI gets end of input and, if it does not exit
  !! within five seconds, is terminated.
  subroutine jsonrpc_destroy(client)
    type(jsonrpc_client), intent(inout) :: client
    client%connected = .false.
    client%stdin_unit  = -1
    client%stdout_unit = -1
    if (client%process /= 0) call process_close(client%process, 5000)
    client%event_count = 0
  end subroutine jsonrpc_destroy

  ! --------------------------------------------------------------------------
  ! ID management
  ! --------------------------------------------------------------------------

  !> Return the next request ID and increment counter.
  function jrpc_get_next_id(self) result(id)
    class(jsonrpc_client), intent(inout) :: self
    integer :: id
    id = self%next_id
    self%next_id = self%next_id + 1
  end function jrpc_get_next_id

  ! --------------------------------------------------------------------------
  ! Message builders
  ! --------------------------------------------------------------------------

  !> Build a JSON-RPC 2.0 request string.
  function jsonrpc_build_request(id, method, params_json) result(msg)
    integer, intent(in) :: id
    character(len=*), intent(in) :: method
    character(len=*), intent(in) :: params_json
    character(len=:), allocatable :: msg
    character(len=20) :: id_str

    write(id_str, '(I0)') id

    if (len_trim(params_json) > 0) then
      msg = '{"jsonrpc":"2.0","id":' // trim(id_str) // &
            ',"method":"' // trim(method) // &
            '","params":' // trim(params_json) // '}'
    else
      msg = '{"jsonrpc":"2.0","id":' // trim(id_str) // &
            ',"method":"' // trim(method) // '"}'
    end if
  end function jsonrpc_build_request

  !> Build a JSON-RPC 2.0 notification string (no id).
  function jsonrpc_build_notification(method, params_json) result(msg)
    character(len=*), intent(in) :: method
    character(len=*), intent(in) :: params_json
    character(len=:), allocatable :: msg

    if (len_trim(params_json) > 0) then
      msg = '{"jsonrpc":"2.0","method":"' // trim(method) // &
            '","params":' // trim(params_json) // '}'
    else
      msg = '{"jsonrpc":"2.0","method":"' // trim(method) // '"}'
    end if
  end function jsonrpc_build_notification

  ! --------------------------------------------------------------------------
  ! Send helpers
  ! --------------------------------------------------------------------------

  !> Frame and write a JSON-RPC request to the output unit.
  subroutine jrpc_send_request(self, method, params_json, id, iostat)
    class(jsonrpc_client), intent(inout) :: self
    character(len=*), intent(in) :: method
    character(len=*), intent(in) :: params_json
    integer, intent(out) :: id
    integer, intent(out) :: iostat
    character(len=:), allocatable :: body

    id = self%get_next_id()
    body = jsonrpc_build_request(id, method, params_json)
    call jrpc_write(self, body, iostat)
  end subroutine jrpc_send_request

  !> Convenience wrapper matching the module-level public name.
  subroutine jsonrpc_send_request(client, method, params_json, id, iostat)
    type(jsonrpc_client), intent(inout) :: client
    character(len=*), intent(in) :: method
    character(len=*), intent(in) :: params_json
    integer, intent(out) :: id
    integer, intent(out) :: iostat
    call client%send_request(method, params_json, id, iostat)
  end subroutine jsonrpc_send_request

  !> Frame and write a JSON-RPC notification to the output unit.
  subroutine jrpc_send_notification(self, method, params_json, iostat)
    class(jsonrpc_client), intent(inout) :: self
    character(len=*), intent(in) :: method
    character(len=*), intent(in) :: params_json
    integer, intent(out) :: iostat
    character(len=:), allocatable :: body

    body = jsonrpc_build_notification(method, params_json)
    call jrpc_write(self, body, iostat)
  end subroutine jrpc_send_notification

  !> Convenience wrapper matching the module-level public name.
  subroutine jsonrpc_send_notification(client, method, params_json, iostat)
    type(jsonrpc_client), intent(inout) :: client
    character(len=*), intent(in) :: method
    character(len=*), intent(in) :: params_json
    integer, intent(out) :: iostat
    call client%send_notification(method, params_json, iostat)
  end subroutine jsonrpc_send_notification

  !> Build a JSON-RPC 2.0 success response. id_json is the raw request id ('7' or '"abc"').
  function jsonrpc_build_response(id_json, result_json) result(msg)
    character(len=*), intent(in) :: id_json
    character(len=*), intent(in) :: result_json
    character(len=:), allocatable :: msg

    if (len_trim(result_json) > 0) then
      msg = '{"jsonrpc":"2.0","id":' // trim(id_json) // ',"result":' // trim(result_json) // '}'
    else
      msg = '{"jsonrpc":"2.0","id":' // trim(id_json) // ',"result":null}'
    end if
  end function jsonrpc_build_response

  !> Build a JSON-RPC 2.0 error response.
  function jsonrpc_build_error_response(id_json, code, message) result(msg)
    character(len=*), intent(in) :: id_json
    integer, intent(in) :: code
    character(len=*), intent(in) :: message
    character(len=:), allocatable :: msg
    character(len=20) :: code_str

    write(code_str, '(I0)') code
    msg = '{"jsonrpc":"2.0","id":' // trim(id_json) // ',"error":{"code":' // trim(code_str) // &
          ',"message":' // json_quote(message) // '}}'
  end function jsonrpc_build_error_response

  !> Answer a server-to-client request with a result.
  subroutine jrpc_send_response(self, id_json, result_json, iostat)
    class(jsonrpc_client), intent(inout) :: self
    character(len=*), intent(in) :: id_json
    character(len=*), intent(in) :: result_json
    integer, intent(out) :: iostat

    call jrpc_write(self, jsonrpc_build_response(id_json, result_json), iostat)
  end subroutine jrpc_send_response

  !> Answer a server-to-client request with an error.
  subroutine jrpc_send_error_response(self, id_json, code, message, iostat)
    class(jsonrpc_client), intent(inout) :: self
    character(len=*), intent(in) :: id_json
    integer, intent(in) :: code
    character(len=*), intent(in) :: message
    integer, intent(out) :: iostat

    call jrpc_write(self, jsonrpc_build_error_response(id_json, code, message), iostat)
  end subroutine jrpc_send_error_response

  ! --------------------------------------------------------------------------
  ! Read
  ! --------------------------------------------------------------------------

  !> Read the next Content-Length-framed message. timeout_ms (process transport only; a
  !! negative value or none waits without limit) bounds the wait: iostat is then
  !! JSONRPC_READ_TIMEOUT and any partial message stays buffered for the next call. At end of
  !! input (the CLI exited) iostat is JSONRPC_END_OF_STREAM and the client is disconnected.
  subroutine jrpc_read_message(self, message, iostat, timeout_ms)
    class(jsonrpc_client), intent(inout) :: self
    character(len=:), allocatable, intent(out) :: message
    integer, intent(out) :: iostat
    integer, intent(in), optional :: timeout_ms
    integer :: wait_ms

    wait_ms = -1
    if (present(timeout_ms)) wait_ms = timeout_ms
    if (self%in_memory) then
      if (self%inbound_next > self%inbound_count) then
        message = ''
        iostat = JSONRPC_END_OF_STREAM
        return
      end if
      message = self%inbound(self%inbound_next)%text
      self%inbound_next = self%inbound_next + 1
      iostat = 0
    else if (self%process /= 0) then
      call read_process_message(self, message, iostat, wait_ms)
      if (iostat /= 0 .and. iostat /= JSONRPC_READ_TIMEOUT) self%connected = .false.
    else
      call read_framed_message(self%stdin_unit, message, iostat)
    end if
  end subroutine jrpc_read_message

  !> Convenience wrapper matching the module-level public name.
  subroutine jsonrpc_read_message(client, message, iostat, timeout_ms)
    type(jsonrpc_client), intent(inout) :: client
    character(len=:), allocatable, intent(out) :: message
    integer, intent(out) :: iostat
    integer, intent(in), optional :: timeout_ms
    call client%read_message(message, iostat, timeout_ms)
  end subroutine jsonrpc_read_message

  ! --------------------------------------------------------------------------
  ! Session event queue
  ! --------------------------------------------------------------------------

  !> Keep a session.event notification read while waiting for something else, so the
  !! session's event loop processes it later in arrival order. When MAX_QUEUED_EVENTS are
  !! already waiting, the oldest one is dropped.
  subroutine jrpc_queue_event(self, message)
    class(jsonrpc_client), intent(inout) :: self
    character(len=*), intent(in) :: message
    character(len=:), allocatable :: params, session_id
    logical :: found

    session_id = ''
    call json_get_raw(message, 'params', params, found)
    if (found) session_id = json_get_string(params, 'sessionId')
    if (self%event_count >= MAX_QUEUED_EVENTS) call remove_message(self%events, self%event_count, 1)
    call append_message(self%events, self%event_count, message, session_id)
  end subroutine jrpc_queue_event

  !> Take the oldest queued session.event notification of session_id (found = .false. when
  !! none is waiting).
  subroutine jrpc_take_event(self, session_id, message, found)
    class(jsonrpc_client), intent(inout) :: self
    character(len=*), intent(in) :: session_id
    character(len=:), allocatable, intent(out) :: message
    logical, intent(out) :: found
    integer :: i

    found = .false.
    message = ''
    do i = 1, self%event_count
      if (self%events(i)%session_id == session_id .and. &
          len(self%events(i)%session_id) == len(session_id)) then
        message = self%events(i)%text
        call remove_message(self%events, self%event_count, i)
        found = .true.
        return
      end if
    end do
  end subroutine jrpc_take_event

  ! --------------------------------------------------------------------------
  ! Message classification helpers
  ! --------------------------------------------------------------------------

  !> Kind of a JSON-RPC message from its top-level members: JSONRPC_KIND_REQUEST (method and
  !! id), JSONRPC_KIND_NOTIFICATION (method only), JSONRPC_KIND_RESPONSE (id with result or
  !! error), or JSONRPC_KIND_INVALID.
  function jsonrpc_message_kind(json) result(kind)
    character(len=*), intent(in) :: json
    integer :: kind
    type(json_object) :: obj
    logical :: ok, has_method, has_id

    kind = JSONRPC_KIND_INVALID
    call json_parse_object(json, obj, ok)
    if (.not. ok) return
    has_method = json_object_find(obj, 'method') > 0
    has_id = json_object_find(obj, 'id') > 0
    if (has_method .and. has_id) then
      kind = JSONRPC_KIND_REQUEST
    else if (has_method) then
      kind = JSONRPC_KIND_NOTIFICATION
    else if (has_id .and. (json_object_find(obj, 'result') > 0 .or. json_object_find(obj, 'error') > 0)) then
      kind = JSONRPC_KIND_RESPONSE
    end if
  end function jsonrpc_message_kind

  !> Integer id of a response (-1 when it has no integer id).
  function jsonrpc_response_id(json) result(id)
    character(len=*), intent(in) :: json
    integer :: id
    logical :: found

    call json_get_integer(json, 'id', id, found)
    if (.not. found) id = -1
  end function jsonrpc_response_id

  !> Extract the "id" integer from a JSON-RPC message (returns -1 if absent).
  function jsonrpc_extract_id(json) result(id)
    character(len=*), intent(in) :: json
    integer :: id
    integer :: pos, end_pos
    character(len=20) :: num_str

    id = -1
    pos = index(json, '"id":')
    if (pos == 0) return
    pos = pos + 5
    end_pos = pos
    do while (end_pos <= len(json))
      if (json(end_pos:end_pos) == ',' .or. json(end_pos:end_pos) == '}') exit
      end_pos = end_pos + 1
    end do
    num_str = json(pos:end_pos-1)
    read(num_str, *, iostat=pos) id
  end function jsonrpc_extract_id

  !> Extract the "method" string from a JSON-RPC message.
  function jsonrpc_extract_method(json) result(method)
    character(len=*), intent(in) :: json
    character(len=:), allocatable :: method
    method = extract_string_field(json, '"method":"')
  end function jsonrpc_extract_method

  !> Extract the "result" substring from a JSON-RPC response.
  function jsonrpc_extract_result(json) result(res)
    character(len=*), intent(in) :: json
    character(len=:), allocatable :: res
    integer :: pos

    pos = index(json, '"result":')
    if (pos == 0) then
      res = ''
      return
    end if
    pos = pos + 9
    res = json(pos:len_trim(json)-1)
  end function jsonrpc_extract_result

  !> Extract the "error" substring from a JSON-RPC response.
  function jsonrpc_extract_error(json) result(err)
    character(len=*), intent(in) :: json
    character(len=:), allocatable :: err
    integer :: pos

    pos = index(json, '"error":')
    if (pos == 0) then
      err = ''
      return
    end if
    pos = pos + 8
    err = json(pos:len_trim(json)-1)
  end function jsonrpc_extract_error

  !> Check if the message is a response (has "id" and "result" or "error").
  function jsonrpc_is_response(json) result(is_resp)
    character(len=*), intent(in) :: json
    logical :: is_resp
    is_resp = (index(json, '"id":') > 0) .and. &
              (index(json, '"result":') > 0 .or. index(json, '"error":') > 0)
  end function jsonrpc_is_response

  !> Check if the message is a notification (has "method" but no "id").
  function jsonrpc_is_notification(json) result(is_notif)
    character(len=*), intent(in) :: json
    logical :: is_notif
    is_notif = (index(json, '"method":') > 0) .and. (index(json, '"id":') == 0)
  end function jsonrpc_is_notification

  !> Check if the message is a request (has both "method" and "id").
  function jsonrpc_is_request(json) result(is_req)
    character(len=*), intent(in) :: json
    logical :: is_req
    is_req = (index(json, '"method":') > 0) .and. (index(json, '"id":') > 0) &
             .and. (index(json, '"result":') == 0)
  end function jsonrpc_is_request

  !> Raw JSON text of the top-level "id" member ('' when absent).
  function jsonrpc_extract_raw_id(json) result(id_json)
    character(len=*), intent(in) :: json
    character(len=:), allocatable :: id_json
    logical :: found

    call json_get_raw(json, 'id', id_json, found)
    if (.not. found) id_json = ''
  end function jsonrpc_extract_raw_id

  !> The top-level "error" object of a response, if any.
  subroutine jsonrpc_response_error(json, error_json, is_error)
    character(len=*), intent(in) :: json
    character(len=:), allocatable, intent(out) :: error_json
    logical, intent(out) :: is_error

    call json_get_raw(json, 'error', error_json, is_error)
    if (is_error) is_error = error_json /= 'null'
  end subroutine jsonrpc_response_error

  !> The "code" of a JSON-RPC error object (0 when absent).
  function jsonrpc_error_code(error_json) result(code)
    character(len=*), intent(in) :: error_json
    integer :: code
    logical :: found

    call json_get_integer(error_json, 'code', code, found)
  end function jsonrpc_error_code

  !> The "message" of a JSON-RPC error object.
  function jsonrpc_error_message(error_json) result(message)
    character(len=*), intent(in) :: error_json
    character(len=:), allocatable :: message

    message = json_get_string(error_json, 'message')
  end function jsonrpc_error_message

  ! --------------------------------------------------------------------------
  ! Internal framing helpers
  ! --------------------------------------------------------------------------

  !> Write one message body through the client's transport.
  subroutine jrpc_write(self, body, iostat)
    class(jsonrpc_client), intent(inout) :: self
    character(len=*), intent(in) :: body
    integer, intent(out) :: iostat
    character(len=20) :: n_str

    iostat = 0
    if (self%in_memory) then
      call append_message(self%written, self%written_count, trim(body), '')
    else if (self%process /= 0) then
      if (.not. self%connected) then
        iostat = JSONRPC_END_OF_STREAM
        return
      end if
      write(n_str, '(I0)') len_trim(body)
      iostat = process_write(self%process, 'Content-Length: ' // trim(n_str) // achar(13) // achar(10) // &
                                           achar(13) // achar(10) // trim(body))
      if (iostat /= 0) self%connected = .false.
    else
      call write_framed_message(self%stdout_unit, body, iostat)
    end if
  end subroutine jrpc_write

  !> Read one framed message from the spawned CLI, buffering partial input.
  subroutine read_process_message(self, message, iostat, timeout_ms)
    class(jsonrpc_client), intent(inout) :: self
    character(len=:), allocatable, intent(out) :: message
    integer, intent(out) :: iostat
    integer, intent(in) :: timeout_ms
    character(len=READ_CHUNK) :: chunk
    character(len=4), parameter :: BLANK_LINE = achar(13) // achar(10) // achar(13) // achar(10)
    integer(int64) :: start, now, rate
    integer :: header_end, content_length, n, wait_ms

    message = ''
    iostat = 0
    if (.not. allocated(self%read_buffer)) self%read_buffer = ''
    call system_clock(start, rate)
    do
      header_end = index(self%read_buffer, BLANK_LINE)
      if (header_end > 0) then
        content_length = header_content_length(self%read_buffer(1:header_end - 1))
        if (content_length < 0 .or. content_length > MAX_PROCESS_MSG_LEN) then
          write(error_unit, '(A)') 'copilot_jsonrpc: invalid Content-Length header from the CLI'
          iostat = -2
          return
        end if
        if (len(self%read_buffer) >= header_end + 3 + content_length) then
          message = self%read_buffer(header_end + 4:header_end + 3 + content_length)
          self%read_buffer = self%read_buffer(header_end + 4 + content_length:)
          return
        end if
      end if
      wait_ms = -1
      if (timeout_ms >= 0) then
        call system_clock(now)
        wait_ms = timeout_ms - int((now - start) * 1000_int64 / max(rate, 1_int64))
        if (wait_ms <= 0) then
          iostat = JSONRPC_READ_TIMEOUT
          return
        end if
      end if
      n = process_read(self%process, chunk, wait_ms)
      if (n < 0) then
        iostat = JSONRPC_END_OF_STREAM
        return
      end if
      if (n > 0) self%read_buffer = self%read_buffer // chunk(1:n)
    end do
  end subroutine read_process_message

  !> Content-Length value of a header block (-1 when absent or invalid).
  function header_content_length(headers) result(length)
    character(len=*), intent(in) :: headers
    integer :: length
    character(len=:), allocatable :: lower
    integer :: pos, finish, ios, i

    length = -1
    lower = headers
    do i = 1, len(lower)
      if (lower(i:i) >= 'A' .and. lower(i:i) <= 'Z') lower(i:i) = achar(iachar(lower(i:i)) + 32)
    end do
    pos = index(lower, 'content-length:')
    if (pos == 0) return
    pos = pos + 15
    finish = pos
    do while (finish <= len(lower))
      if (lower(finish:finish) == achar(13) .or. lower(finish:finish) == achar(10)) exit
      finish = finish + 1
    end do
    read(lower(pos:finish - 1), *, iostat=ios) length
    if (ios /= 0) length = -1
  end function header_content_length

  !> Append a message to a list, growing it as needed.
  subroutine append_message(list, count, text, session_id)
    type(jsonrpc_message), allocatable, intent(inout) :: list(:)
    integer, intent(inout) :: count
    character(len=*), intent(in) :: text, session_id
    type(jsonrpc_message), allocatable :: grown(:)
    integer :: i

    if (.not. allocated(list)) then
      allocate(list(16))
    else if (count >= size(list)) then
      allocate(grown(2 * size(list)))
      do i = 1, count
        call move_alloc(list(i)%text, grown(i)%text)
        call move_alloc(list(i)%session_id, grown(i)%session_id)
      end do
      call move_alloc(grown, list)
    end if
    count = count + 1
    list(count)%text = text
    list(count)%session_id = session_id
  end subroutine append_message

  !> Remove element pos from a list, keeping the order of the others.
  subroutine remove_message(list, count, pos)
    type(jsonrpc_message), intent(inout) :: list(:)
    integer, intent(inout) :: count
    integer, intent(in) :: pos
    integer :: i

    do i = pos, count - 1
      call move_alloc(list(i + 1)%text, list(i)%text)
      call move_alloc(list(i + 1)%session_id, list(i)%session_id)
    end do
    if (allocated(list(count)%text)) deallocate(list(count)%text)
    if (allocated(list(count)%session_id)) deallocate(list(count)%session_id)
    count = count - 1
  end subroutine remove_message

  !> Write a Content-Length-framed message.
  subroutine write_framed_message(unit_num, body, iostat)
    integer, intent(in) :: unit_num
    character(len=*), intent(in) :: body
    integer, intent(out) :: iostat
    character(len=HEADER_BUF) :: header
    integer :: body_len

    body_len = len_trim(body)
    write(header, '(A,I0,A,A)') 'Content-Length: ', body_len, &
          char(13) // char(10), char(13) // char(10)
    write(unit_num, '(A)', iostat=iostat, advance='no') trim(header)
    if (iostat /= 0) return
    write(unit_num, '(A)', iostat=iostat, advance='no') trim(body)
    flush(unit_num)
  end subroutine write_framed_message

  !> Read a Content-Length-framed message.
  subroutine read_framed_message(unit_num, message, iostat)
    integer, intent(in) :: unit_num
    character(len=:), allocatable, intent(out) :: message
    integer, intent(out) :: iostat
    character(len=HEADER_BUF) :: line
    integer :: content_length, pos

    content_length = -1
    iostat = 0

    ! Read headers until blank line
    do
      read(unit_num, '(A)', iostat=iostat) line
      if (iostat /= 0) return

      ! Strip trailing CR if present
      pos = len_trim(line)
      if (pos > 0 .and. ichar(line(pos:pos)) == 13) then
        line(pos:pos) = ' '
      end if

      ! Empty line signals end of headers
      if (len_trim(line) == 0) exit

      ! Parse Content-Length header
      pos = index(line, 'Content-Length:')
      if (pos > 0) then
        read(line(pos+15:), *, iostat=iostat) content_length
        if (iostat /= 0) return
      end if
    end do

    if (content_length <= 0 .or. content_length > MAX_MSG_LEN) then
      iostat = -1
      message = ''
      return
    end if

    ! Read the body
    allocate(character(len=content_length) :: message)
    read(unit_num, '(A)', iostat=iostat, advance='no', size=pos) message
  end subroutine read_framed_message

  !> Extract a simple quoted string value following a given key pattern.
  function extract_string_field(json, key) result(val)
    character(len=*), intent(in) :: json, key
    character(len=:), allocatable :: val
    integer :: pos, end_pos

    val = ''
    pos = index(json, key)
    if (pos == 0) return
    pos = pos + len(key)
    end_pos = index(json(pos:), '"')
    if (end_pos == 0) return
    val = json(pos:pos+end_pos-2)
  end function extract_string_field

end module copilot_jsonrpc
