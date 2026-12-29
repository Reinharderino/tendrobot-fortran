! Child processes via posix_spawnp (safe in a multithreaded program):
! one-shot commands with captured output (yt-dlp metadata) and the
! yt-dlp | ffmpeg streaming pipeline that feeds the audio thread.
module procs
  use iso_c_binding
  use iso_fortran_env, only: int64
  use sys
  use strs
  use timeutil
  use state, only: child_register, child_check, child_kill, child_release
  implicit none
  private

  type, public :: argv_t
    character(:), allocatable :: s
  end type

  public :: spawn, run_capture, start_pipeline, wait_status_text, exit_code_of, set_nonblock

contains

  subroutine set_nonblock(fd)
    integer, intent(in) :: fd
    integer(c_int) :: fl, r
    fl = c_fcntl(int(fd, c_int), F_GETFL, 0_c_int)
    r = c_fcntl(int(fd, c_int), F_SETFL, ior(fl, O_NONBLOCK))
  end subroutine

  integer function exit_code_of(st)
    integer, intent(in) :: st
    if (iand(st, 127) == 0) then
      exit_code_of = iand(ishft(st, -8), 255)
    else
      exit_code_of = -1
    end if
  end function

  ! Like Node's "code=X signal=Y" exit text.
  function wait_status_text(st) result(t)
    integer, intent(in) :: st
    character(:), allocatable :: t
    if (iand(st, 127) == 0) then
      t = 'code=' // itoa(iand(ishft(st, -8), 255)) // ' signal=none'
    else
      t = 'code=null signal=' // signame(iand(st, 127))
    end if
  contains
    function signame(s) result(n)
      integer, intent(in) :: s
      character(:), allocatable :: n
      select case (s)
      case (9); n = 'SIGKILL'
      case (15); n = 'SIGTERM'
      case (13); n = 'SIGPIPE'
      case (2); n = 'SIGINT'
      case (6); n = 'SIGABRT'
      case (11); n = 'SIGSEGV'
      case default; n = 'SIG' // itoa(s)
      end select
    end function
  end function

  ! Spawn argv(1) with the given fds as stdin/stdout/stderr (-1 = inherit).
  ! Every other descriptor is O_CLOEXEC, so the child gets only these three.
  logical function spawn(argv, fd_in, fd_out, fd_err, cwd, pid, label)
    type(argv_t), intent(in) :: argv(:)
    integer, intent(in) :: fd_in, fd_out, fd_err
    character(*), intent(in) :: cwd, label
    integer, intent(out) :: pid
    character(kind=c_char), allocatable, target :: pool(:)
    type(c_ptr), allocatable :: ptrs(:)
    type(spawn_fa_t) :: fa
    type(spawn_attr_t) :: attr
    type(sigset_t) :: empty, defs
    integer :: total, i, j, off
    integer(c_int) :: r, cpid

    spawn = .false.
    pid = 0
    total = 0
    do i = 1, size(argv)
      total = total + len(argv(i)%s) + 1
    end do
    allocate(pool(total), ptrs(size(argv) + 1))
    off = 1
    do i = 1, size(argv)
      ptrs(i) = c_loc(pool(off))
      do j = 1, len(argv(i)%s)
        pool(off) = argv(i)%s(j:j)
        off = off + 1
      end do
      pool(off) = c_null_char
      off = off + 1
    end do
    ptrs(size(argv) + 1) = c_null_ptr

    r = c_fa_init(fa)
    if (fd_in >= 0) r = c_fa_adddup2(fa, int(fd_in, c_int), 0_c_int)
    if (fd_out >= 0) r = c_fa_adddup2(fa, int(fd_out, c_int), 1_c_int)
    if (fd_err >= 0) r = c_fa_adddup2(fa, int(fd_err, c_int), 2_c_int)
    if (len(cwd) > 0) r = c_fa_addchdir(fa, cstr(cwd))
    r = c_attr_init(attr)
    r = c_sigemptyset(empty)
    r = c_sigemptyset(defs)
    r = c_sigaddset(defs, SIGPIPE)
    r = c_sigaddset(defs, SIGTERM)
    r = c_sigaddset(defs, SIGINT)
    r = c_attr_setsigmask(attr, empty)
    r = c_attr_setsigdefault(attr, defs)
    r = c_attr_setflags(attr, ior(POSIX_SPAWN_SETSIGMASK, POSIX_SPAWN_SETSIGDEF))
    r = c_posix_spawnp(cpid, cstr(argv(1)%s), fa, attr, ptrs, c_environ)
    i = c_fa_destroy(fa)
    i = c_attr_destroy(attr)
    if (r /= 0) return
    pid = cpid
    call child_register(pid, label)
    spawn = .true.
  end function

  integer function open_devnull()
    open_devnull = c_open(cstr('/dev/null'), ior(O_RDONLY, O_CLOEXEC), 0_c_int)
  end function

  ! Drain whatever is readable on fd into b. Returns .true. at EOF/error.
  logical function drain(fd, b)
    integer, intent(in) :: fd
    type(sbuf), intent(inout) :: b
    integer(c_int8_t), target :: chunk(65536)
    integer(c_intptr_t) :: n
    drain = .false.
    do
      n = c_read(int(fd, c_int), c_loc(chunk), int(size(chunk), c_size_t))
      if (n > 0) then
        call b%add_bytes(chunk, int(n))
      else if (n == 0) then
        drain = .true.
        return
      else
        if (c_errno() == EAGAIN .or. c_errno() == EINTR) return
        drain = .true.
        return
      end if
    end do
  end function

  ! Run a command to completion, capturing stdout and stderr.
  ! code: exit code (-1 if signalled, -2 on spawn failure, -3 on timeout).
  subroutine run_capture(argv, cwd, timeout_ms, out, err, code)
    type(argv_t), intent(in) :: argv(:)
    character(*), intent(in) :: cwd
    integer, intent(in) :: timeout_ms
    character(:), allocatable, intent(out) :: out, err
    integer, intent(out) :: code
    integer(c_int) :: po(2), pe(2), r
    integer :: devnull, pid, st, nfd
    type(sbuf) :: bo, be
    type(pollfd_t) :: pfd(2)
    logical :: eo, ee, exited
    integer(int64) :: deadline

    out = ''
    err = ''
    code = -2
    if (c_pipe2(po, O_CLOEXEC) /= 0) return
    if (c_pipe2(pe, O_CLOEXEC) /= 0) then
      r = c_close(po(1)); r = c_close(po(2))
      return
    end if
    devnull = open_devnull()
    if (.not. spawn(argv, devnull, int(po(2)), int(pe(2)), cwd, pid, 'yt-dlp-info')) then
      err = 'spawn failed: ' // argv(1)%s
      r = c_close(po(1)); r = c_close(po(2)); r = c_close(pe(1)); r = c_close(pe(2))
      r = c_close(int(devnull, c_int))
      return
    end if
    r = c_close(po(2)); r = c_close(pe(2)); r = c_close(int(devnull, c_int))
    call set_nonblock(int(po(1)))
    call set_nonblock(int(pe(1)))
    eo = .false.
    ee = .false.
    deadline = mono_ms() + timeout_ms
    do while (.not. (eo .and. ee))
      nfd = 0
      if (.not. eo) then
        nfd = nfd + 1
        pfd(nfd)%fd = po(1)
        pfd(nfd)%events = POLLIN
      end if
      if (.not. ee) then
        nfd = nfd + 1
        pfd(nfd)%fd = pe(1)
        pfd(nfd)%events = POLLIN
      end if
      r = c_poll(pfd, int(nfd, c_long), 200_c_int)
      if (.not. eo) eo = drain(int(po(1)), bo)
      if (.not. ee) ee = drain(int(pe(1)), be)
      if (mono_ms() > deadline) then
        call child_kill(pid)
        code = -3
        exit
      end if
    end do
    r = c_close(po(1)); r = c_close(pe(1))
    out = bo%get()
    err = be%get()
    ! wait (briefly) for the exit status
    deadline = mono_ms() + 5000
    do
      call child_check(pid, exited, st)
      if (exited) exit
      if (mono_ms() > deadline) then
        call child_kill(pid)
        deadline = mono_ms() + 5000
      end if
      call sleep_ms(10)
    end do
    if (code /= -3) code = exit_code_of(st)
    call child_release(pid)
  end subroutine

  ! yt-dlp -> (pipe) -> ffmpeg -> pcm_fd. All read ends are non-blocking.
  logical function start_pipeline(yargs, fargs, pcm_fd, err_fd, pids)
    type(argv_t), intent(in) :: yargs(:), fargs(:)
    integer, intent(out) :: pcm_fd, err_fd(2), pids(2)
    integer(c_int) :: pa(2), pb(2), e1(2), e2(2), r
    integer :: devnull
    start_pipeline = .false.
    pcm_fd = -1
    err_fd = -1
    pids = 0
    if (c_pipe2(pa, O_CLOEXEC) /= 0) return
    if (c_pipe2(pb, O_CLOEXEC) /= 0) goto 91
    if (c_pipe2(e1, O_CLOEXEC) /= 0) goto 92
    if (c_pipe2(e2, O_CLOEXEC) /= 0) goto 93
    r = c_fcntl(pa(2), F_SETPIPE_SZ, 1048576_c_int)
    r = c_fcntl(pb(2), F_SETPIPE_SZ, 1048576_c_int)
    devnull = open_devnull()
    if (.not. spawn(fargs, int(pa(1)), int(pb(2)), int(e2(2)), '', pids(2), 'ffmpeg')) goto 94
    if (.not. spawn(yargs, devnull, int(pa(2)), int(e1(2)), '', pids(1), 'yt-dlp')) then
      call child_kill(pids(2))
      call child_release(pids(2))
      goto 94
    end if
    r = c_close(int(devnull, c_int))
    r = c_close(pa(1)); r = c_close(pa(2)); r = c_close(pb(2))
    r = c_close(e1(2)); r = c_close(e2(2))
    pcm_fd = pb(1)
    err_fd(1) = e1(1)
    err_fd(2) = e2(1)
    call set_nonblock(pcm_fd)
    call set_nonblock(err_fd(1))
    call set_nonblock(err_fd(2))
    start_pipeline = .true.
    return
94  r = c_close(int(devnull, c_int))
    r = c_close(e2(1)); r = c_close(e2(2))
93  r = c_close(e1(1)); r = c_close(e1(2))
92  r = c_close(pb(1)); r = c_close(pb(2))
91  r = c_close(pa(1)); r = c_close(pa(2))
  end function

end module procs
