! -------------------------------------------------------------------------------------
!  Copyright (c) Microsoft Corporation. All rights reserved.
! -------------------------------------------------------------------------------------

!> Child process with stdin and stdout pipes (the spawned Copilot CLI).
!! Thin ISO_C_BINDING layer over copilot_spawn.c: POSIX fork/exec or Windows CreateProcessW.
!! The child inherits the environment and stderr of the host program.
module copilot_process
  use iso_c_binding, only: c_char, c_int, c_intptr_t, c_null_char
  implicit none
  private

  public :: process_spawn, process_write, process_read, process_close

  interface
    function c_process_spawn(args, args_len, cwd, cwd_len, errbuf, errlen) &
        bind(C, name='copilot_process_spawn') result(handle)
      import :: c_char, c_int, c_intptr_t
      character(kind=c_char), intent(in) :: args(*)
      integer(c_int), value :: args_len
      character(kind=c_char), intent(in) :: cwd(*)
      integer(c_int), value :: cwd_len
      character(kind=c_char), intent(inout) :: errbuf(*)
      integer(c_int), value :: errlen
      integer(c_intptr_t) :: handle
    end function c_process_spawn

    function c_process_write(handle, buf, length) bind(C, name='copilot_process_write') result(rc)
      import :: c_char, c_int, c_intptr_t
      integer(c_intptr_t), value :: handle
      character(kind=c_char), intent(in) :: buf(*)
      integer(c_int), value :: length
      integer(c_int) :: rc
    end function c_process_write

    function c_process_read(handle, buf, capacity, timeout_ms) bind(C, name='copilot_process_read') result(n)
      import :: c_char, c_int, c_intptr_t
      integer(c_intptr_t), value :: handle
      character(kind=c_char), intent(inout) :: buf(*)
      integer(c_int), value :: capacity
      integer(c_int), value :: timeout_ms
      integer(c_int) :: n
    end function c_process_read

    subroutine c_process_close(handle, timeout_ms) bind(C, name='copilot_process_close')
      import :: c_int, c_intptr_t
      integer(c_intptr_t), value :: handle
      integer(c_int), value :: timeout_ms
    end subroutine c_process_close
  end interface

contains

  !> Start argv(1) with the remaining arguments (each trimmed) in directory cwd ('' keeps
  !! the current directory). Returns a nonzero handle, or 0 with the reason in error_message.
  function process_spawn(argv, cwd, error_message) result(handle)
    character(len=*), intent(in) :: argv(:)
    character(len=*), intent(in) :: cwd
    character(len=:), allocatable, intent(out) :: error_message
    integer(c_intptr_t) :: handle
    character(len=:), allocatable :: args
    character(len=512) :: errbuf
    integer :: i

    args = ''
    do i = 1, size(argv)
      args = args // trim(argv(i)) // c_null_char
    end do
    errbuf = ''
    handle = c_process_spawn(args, int(len(args), c_int), cwd // c_null_char, int(len(cwd), c_int), &
                             errbuf, int(len(errbuf), c_int))
    error_message = trim(errbuf)
  end function process_spawn

  !> Write every byte of text to the child's stdin. Returns 0, or -1 when the pipe is closed.
  function process_write(handle, text) result(rc)
    integer(c_intptr_t), intent(in) :: handle
    character(len=*), intent(in) :: text
    integer :: rc

    rc = 0
    if (len(text) == 0) return
    rc = c_process_write(handle, text, int(len(text), c_int))
  end function process_write

  !> Read up to len(buffer) bytes from the child's stdout, waiting at most timeout_ms
  !! (negative waits without limit). Returns the byte count, 0 on timeout, or -1 at end of
  !! stream (the CLI exited) or on error.
  function process_read(handle, buffer, timeout_ms) result(n)
    integer(c_intptr_t), intent(in) :: handle
    character(len=*), intent(inout) :: buffer
    integer, intent(in) :: timeout_ms
    integer :: n

    n = c_process_read(handle, buffer, int(len(buffer), c_int), int(timeout_ms, c_int))
  end function process_read

  !> Close the child's stdin (the CLI exits at end of input), wait up to timeout_ms for it
  !! to exit, terminate it otherwise, and release the handle.
  subroutine process_close(handle, timeout_ms)
    integer(c_intptr_t), intent(inout) :: handle
    integer, intent(in) :: timeout_ms

    if (handle == 0) return
    call c_process_close(handle, int(timeout_ms, c_int))
    handle = 0
  end subroutine process_close

end module copilot_process
