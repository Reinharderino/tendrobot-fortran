! Thin bindings to the libc calls the bot needs (time, poll, pipes, sockets,
! process spawning, signals). Variadic libc functions (open, fcntl) are bound
! with their fixed integer arguments, which is ABI-compatible on Linux
! x86_64/aarch64 for int/pointer arguments.
module sys
  use iso_c_binding
  implicit none
  private

  integer(c_int), parameter, public :: CLOCK_REALTIME = 0, CLOCK_MONOTONIC = 1
  integer(c_short), parameter, public :: POLLIN = 1, POLLOUT = 4, POLLERR = 8, POLLHUP = 16
  integer(c_int), parameter, public :: AF_INET = 2, SOCK_DGRAM = 2
  integer(c_int), parameter, public :: SOCK_CLOEXEC = 524288, SOCK_NONBLOCK = 2048
  integer(c_int), parameter, public :: O_RDONLY = 0, O_WRONLY = 1, O_CREAT = 64, O_APPEND = 1024
  integer(c_int), parameter, public :: O_CLOEXEC = 524288, O_NONBLOCK = 2048
  integer(c_int), parameter, public :: F_GETFL = 3, F_SETFL = 4, F_SETPIPE_SZ = 1031
  integer(c_int), parameter, public :: EAGAIN = 11, EINTR = 4
  integer(c_int), parameter, public :: WNOHANG = 1
  integer(c_int), parameter, public :: SIGINT = 2, SIGKILL = 9, SIGPIPE = 13, SIGTERM = 15
  integer(c_short), parameter, public :: POSIX_SPAWN_SETSIGDEF = 4, POSIX_SPAWN_SETSIGMASK = 8
  integer, parameter, public :: SPAWN_FA_BYTES = 80, SPAWN_ATTR_BYTES = 336, SIGSET_BYTES = 128

  type, bind(C), public :: timespec_t
    integer(c_long) :: tv_sec = 0
    integer(c_long) :: tv_nsec = 0
  end type

  type, bind(C), public :: pollfd_t
    integer(c_int) :: fd = -1
    integer(c_short) :: events = 0
    integer(c_short) :: revents = 0
  end type

  type, bind(C), public :: sockaddr_in_t
    integer(c_short) :: sin_family = 0
    integer(c_int8_t) :: sin_port(2) = 0      ! network byte order
    integer(c_int8_t) :: sin_addr(4) = 0      ! network byte order
    integer(c_int8_t) :: sin_zero(8) = 0
  end type

  ! Opaque glibc structs, sized from <spawn.h>/<signal.h> on the build image.
  type, bind(C), public :: spawn_fa_t
    integer(c_int8_t) :: raw(SPAWN_FA_BYTES) = 0
  end type
  type, bind(C), public :: spawn_attr_t
    integer(c_int8_t) :: raw(SPAWN_ATTR_BYTES) = 0
  end type
  type, bind(C), public :: sigset_t
    integer(c_int8_t) :: raw(SIGSET_BYTES) = 0
  end type

  public :: c_clock_gettime, c_nanosleep, c_poll, c_pipe2, c_close, c_read, c_write
  public :: c_open, c_fcntl, c_socket, c_sendto, c_recvfrom, c_inet_pton, c_mkdir
  public :: c_posix_spawnp, c_fa_init, c_fa_destroy, c_fa_adddup2, c_fa_addclose, c_fa_addchdir
  public :: c_attr_init, c_attr_destroy, c_attr_setflags, c_attr_setsigmask, c_attr_setsigdefault
  public :: c_sigemptyset, c_sigaddset, c_waitpid, c_kill, c_signal, c_setenv, c_errno
  public :: c_environ, c_strlen
  public :: sig_ignore

  interface
    function c_clock_gettime(clk, ts) bind(C, name="clock_gettime") result(r)
      import :: c_int, timespec_t
      integer(c_int), value :: clk
      type(timespec_t), intent(out) :: ts
      integer(c_int) :: r
    end function
    function c_nanosleep(req, rem) bind(C, name="nanosleep") result(r)
      import :: c_int, timespec_t, c_ptr
      type(timespec_t), intent(in) :: req
      type(c_ptr), value :: rem
      integer(c_int) :: r
    end function
    function c_poll(fds, nfds, timeout) bind(C, name="poll") result(r)
      import :: c_int, c_long, pollfd_t
      type(pollfd_t), intent(inout) :: fds(*)
      integer(c_long), value :: nfds
      integer(c_int), value :: timeout
      integer(c_int) :: r
    end function
    function c_pipe2(fds, flags) bind(C, name="pipe2") result(r)
      import :: c_int
      integer(c_int), intent(out) :: fds(2)
      integer(c_int), value :: flags
      integer(c_int) :: r
    end function
    function c_close(fd) bind(C, name="close") result(r)
      import :: c_int
      integer(c_int), value :: fd
      integer(c_int) :: r
    end function
    function c_read(fd, buf, n) bind(C, name="read") result(r)
      import :: c_int, c_size_t, c_intptr_t, c_ptr
      integer(c_int), value :: fd
      type(c_ptr), value :: buf
      integer(c_size_t), value :: n
      integer(c_intptr_t) :: r
    end function
    function c_write(fd, buf, n) bind(C, name="write") result(r)
      import :: c_int, c_size_t, c_intptr_t, c_ptr
      integer(c_int), value :: fd
      type(c_ptr), value :: buf
      integer(c_size_t), value :: n
      integer(c_intptr_t) :: r
    end function
    function c_open(path, flags, mode) bind(C, name="open") result(r)
      import :: c_int, c_char
      character(kind=c_char), intent(in) :: path(*)
      integer(c_int), value :: flags, mode
      integer(c_int) :: r
    end function
    function c_fcntl(fd, cmd, arg) bind(C, name="fcntl") result(r)
      import :: c_int
      integer(c_int), value :: fd, cmd, arg
      integer(c_int) :: r
    end function
    function c_socket(domain, stype, proto) bind(C, name="socket") result(r)
      import :: c_int
      integer(c_int), value :: domain, stype, proto
      integer(c_int) :: r
    end function
    function c_sendto(fd, buf, n, flags, addr, alen) bind(C, name="sendto") result(r)
      import :: c_int, c_size_t, c_intptr_t, c_ptr, sockaddr_in_t
      integer(c_int), value :: fd
      type(c_ptr), value :: buf
      integer(c_size_t), value :: n
      integer(c_int), value :: flags
      type(sockaddr_in_t), intent(in) :: addr
      integer(c_int), value :: alen
      integer(c_intptr_t) :: r
    end function
    function c_recvfrom(fd, buf, n, flags, addr, alen) bind(C, name="recvfrom") result(r)
      import :: c_int, c_size_t, c_intptr_t, c_ptr
      integer(c_int), value :: fd
      type(c_ptr), value :: buf
      integer(c_size_t), value :: n
      integer(c_int), value :: flags
      type(c_ptr), value :: addr, alen
      integer(c_intptr_t) :: r
    end function
    function c_inet_pton(af, src, dst) bind(C, name="inet_pton") result(r)
      import :: c_int, c_char, c_int8_t
      integer(c_int), value :: af
      character(kind=c_char), intent(in) :: src(*)
      integer(c_int8_t), intent(out) :: dst(4)
      integer(c_int) :: r
    end function
    function c_mkdir(path, mode) bind(C, name="mkdir") result(r)
      import :: c_int, c_char
      character(kind=c_char), intent(in) :: path(*)
      integer(c_int), value :: mode
      integer(c_int) :: r
    end function
    function c_posix_spawnp(pid, file, fa, attr, argv, envp) bind(C, name="posix_spawnp") result(r)
      import :: c_int, c_char, c_ptr, spawn_fa_t, spawn_attr_t
      integer(c_int), intent(out) :: pid
      character(kind=c_char), intent(in) :: file(*)
      type(spawn_fa_t), intent(in) :: fa
      type(spawn_attr_t), intent(in) :: attr
      type(c_ptr), intent(in) :: argv(*)
      type(c_ptr), value :: envp
      integer(c_int) :: r
    end function
    function c_fa_init(fa) bind(C, name="posix_spawn_file_actions_init") result(r)
      import :: c_int, spawn_fa_t
      type(spawn_fa_t), intent(inout) :: fa
      integer(c_int) :: r
    end function
    function c_fa_destroy(fa) bind(C, name="posix_spawn_file_actions_destroy") result(r)
      import :: c_int, spawn_fa_t
      type(spawn_fa_t), intent(inout) :: fa
      integer(c_int) :: r
    end function
    function c_fa_adddup2(fa, fd, newfd) bind(C, name="posix_spawn_file_actions_adddup2") result(r)
      import :: c_int, spawn_fa_t
      type(spawn_fa_t), intent(inout) :: fa
      integer(c_int), value :: fd, newfd
      integer(c_int) :: r
    end function
    function c_fa_addclose(fa, fd) bind(C, name="posix_spawn_file_actions_addclose") result(r)
      import :: c_int, spawn_fa_t
      type(spawn_fa_t), intent(inout) :: fa
      integer(c_int), value :: fd
      integer(c_int) :: r
    end function
    function c_fa_addchdir(fa, path) bind(C, name="posix_spawn_file_actions_addchdir_np") result(r)
      import :: c_int, c_char, spawn_fa_t
      type(spawn_fa_t), intent(inout) :: fa
      character(kind=c_char), intent(in) :: path(*)
      integer(c_int) :: r
    end function
    function c_attr_init(a) bind(C, name="posix_spawnattr_init") result(r)
      import :: c_int, spawn_attr_t
      type(spawn_attr_t), intent(inout) :: a
      integer(c_int) :: r
    end function
    function c_attr_destroy(a) bind(C, name="posix_spawnattr_destroy") result(r)
      import :: c_int, spawn_attr_t
      type(spawn_attr_t), intent(inout) :: a
      integer(c_int) :: r
    end function
    function c_attr_setflags(a, flags) bind(C, name="posix_spawnattr_setflags") result(r)
      import :: c_int, c_short, spawn_attr_t
      type(spawn_attr_t), intent(inout) :: a
      integer(c_short), value :: flags
      integer(c_int) :: r
    end function
    function c_attr_setsigmask(a, s) bind(C, name="posix_spawnattr_setsigmask") result(r)
      import :: c_int, spawn_attr_t, sigset_t
      type(spawn_attr_t), intent(inout) :: a
      type(sigset_t), intent(in) :: s
      integer(c_int) :: r
    end function
    function c_attr_setsigdefault(a, s) bind(C, name="posix_spawnattr_setsigdefault") result(r)
      import :: c_int, spawn_attr_t, sigset_t
      type(spawn_attr_t), intent(inout) :: a
      type(sigset_t), intent(in) :: s
      integer(c_int) :: r
    end function
    function c_sigemptyset(s) bind(C, name="sigemptyset") result(r)
      import :: c_int, sigset_t
      type(sigset_t), intent(inout) :: s
      integer(c_int) :: r
    end function
    function c_sigaddset(s, sig) bind(C, name="sigaddset") result(r)
      import :: c_int, sigset_t
      type(sigset_t), intent(inout) :: s
      integer(c_int), value :: sig
      integer(c_int) :: r
    end function
    function c_waitpid(pid, status, options) bind(C, name="waitpid") result(r)
      import :: c_int
      integer(c_int), value :: pid
      integer(c_int), intent(out) :: status
      integer(c_int), value :: options
      integer(c_int) :: r
    end function
    function c_kill(pid, sig) bind(C, name="kill") result(r)
      import :: c_int
      integer(c_int), value :: pid, sig
      integer(c_int) :: r
    end function
    function c_signal(sig, handler) bind(C, name="signal") result(r)
      import :: c_int, c_funptr
      integer(c_int), value :: sig
      type(c_funptr), value :: handler
      type(c_funptr) :: r
    end function
    function c_setenv(name, value, overwrite) bind(C, name="setenv") result(r)
      import :: c_int, c_char
      character(kind=c_char), intent(in) :: name(*), value(*)
      integer(c_int), value :: overwrite
      integer(c_int) :: r
    end function
    function errno_loc() bind(C, name="__errno_location") result(p)
      import :: c_ptr
      type(c_ptr) :: p
    end function
    function c_strlen(s) bind(C, name="strlen") result(n)
      import :: c_ptr, c_size_t
      type(c_ptr), value :: s
      integer(c_size_t) :: n
    end function
  end interface

  type(c_ptr), bind(C, name="environ") :: c_environ

contains

  integer function c_errno()
    integer(c_int), pointer :: e
    call c_f_pointer(errno_loc(), e)
    c_errno = e
  end function

  ! SIG_IGN is the constant handler value 1.
  type(c_funptr) function sig_ignore()
    sig_ignore = transfer(1_c_intptr_t, c_null_funptr)
  end function

end module sys
