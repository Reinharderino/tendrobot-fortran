! Leveled logging (text or JSON lines) with token redaction. Thread-safe.
module logx
  use iso_fortran_env, only: output_unit, error_unit, int64
  use timeutil
  use strs
  use json, only: jq
  use config, only: getenv_str, cfg_token
  implicit none
  private

  integer, parameter, public :: L_DEBUG = 0, L_INFO = 1, L_WARN = 2, L_ERROR = 3
  integer :: min_level = L_INFO
  logical :: json_fmt = .false.

  public :: log_init, log_debug, log_info, log_warn, log_error, log_append_file, redact

contains

  subroutine log_init()
    character(:), allocatable :: lvl
    lvl = lower(getenv_str('LOG_LEVEL'))
    if (len(lvl) == 0) then
      if (getenv_str('NODE_ENV', getenv_str('BOT_ENV')) == 'production') then
        lvl = 'info'
      else
        lvl = 'debug'
      end if
    end if
    select case (lvl)
    case ('debug'); min_level = L_DEBUG
    case ('warn');  min_level = L_WARN
    case ('error'); min_level = L_ERROR
    case default;   min_level = L_INFO
    end select
    json_fmt = lower(getenv_str('LOG_FORMAT')) == 'json'
  end subroutine

  function redact(t) result(r)
    character(*), intent(in) :: t
    character(:), allocatable :: r
    r = t
    if (allocated(cfg_token)) then
      if (len(cfg_token) >= 20) r = replace_all(r, cfg_token, '[REDACTED]')
    end if
  end function

  subroutine emit(level, msg)
    integer, intent(in) :: level
    character(*), intent(in) :: msg
    character(:), allocatable :: ts, name, line
    integer :: u
    if (level < min_level) return
    ts = iso8601(now_ms())
    select case (level)
    case (L_DEBUG); name = 'debug'
    case (L_INFO);  name = 'info'
    case (L_WARN);  name = 'warn'
    case default;   name = 'error'
    end select
    if (json_fmt) then
      line = '{"ts":' // jq(ts) // ',"level":' // jq(name) // ',"msg":' // jq(redact(msg)) // '}'
      u = output_unit
    else
      line = '[' // ts // '] ' // trim(upper(name)) // ': ' // redact(msg)
      u = output_unit
      if (level >= L_WARN) u = error_unit
    end if
    !$omp critical (log_out)
    write(u, '(A)') line
    flush(u)
    !$omp end critical (log_out)
  contains
    function upper(s) result(o)
      character(*), intent(in) :: s
      character(len(s)) :: o
      integer :: i, c
      o = s
      do i = 1, len(s)
        c = iachar(s(i:i))
        if (c >= 97 .and. c <= 122) o(i:i) = achar(c - 32)
      end do
    end function
  end subroutine

  subroutine log_debug(msg)
    character(*), intent(in) :: msg
    call emit(L_DEBUG, msg)
  end subroutine
  subroutine log_info(msg)
    character(*), intent(in) :: msg
    call emit(L_INFO, msg)
  end subroutine
  subroutine log_warn(msg)
    character(*), intent(in) :: msg
    call emit(L_WARN, msg)
  end subroutine
  subroutine log_error(msg)
    character(*), intent(in) :: msg
    call emit(L_ERROR, msg)
  end subroutine

  ! Append one line to a file (audio log, song log). Failures are ignored.
  subroutine log_append_file(path, line)
    character(*), intent(in) :: path, line
    integer :: u, ios
    !$omp critical (log_file)
    open(newunit=u, file=path, status='unknown', position='append', action='write', iostat=ios)
    if (ios == 0) then
      write(u, '(A)', iostat=ios) redact(line)
      close(u)
    end if
    !$omp end critical (log_file)
  end subroutine

end module logx
