module timeutil
  use iso_c_binding
  use iso_fortran_env, only: int64
  use sys
  use strs
  implicit none
  private
  public :: now_ms, mono_ms, sleep_ms, iso8601

contains

  integer(int64) function now_ms()
    type(timespec_t) :: ts
    integer(c_int) :: r
    r = c_clock_gettime(CLOCK_REALTIME, ts)
    now_ms = int(ts%tv_sec, int64) * 1000_int64 + int(ts%tv_nsec, int64) / 1000000_int64
  end function

  integer(int64) function mono_ms()
    type(timespec_t) :: ts
    integer(c_int) :: r
    r = c_clock_gettime(CLOCK_MONOTONIC, ts)
    mono_ms = int(ts%tv_sec, int64) * 1000_int64 + int(ts%tv_nsec, int64) / 1000000_int64
  end function

  subroutine sleep_ms(ms)
    integer, intent(in) :: ms
    type(timespec_t) :: ts
    integer(c_int) :: r
    if (ms <= 0) return
    ts%tv_sec = ms / 1000
    ts%tv_nsec = int(mod(ms, 1000), c_long) * 1000000_c_long
    r = c_nanosleep(ts, c_null_ptr)
  end subroutine

  ! Epoch milliseconds to "YYYY-MM-DDTHH:MM:SS.mmmZ" (same as JS toISOString).
  function iso8601(ms) result(t)
    integer(int64), intent(in) :: ms
    character(:), allocatable :: t
    integer(int64) :: secs, days, rem, z, era, doe, yoe, doy, mp, y
    integer :: d, m, hh, mi, ss, milli
    character(4) :: ybuf
    secs = ms / 1000
    milli = int(mod(ms, 1000_int64))
    days = secs / 86400
    rem = mod(secs, 86400_int64)
    hh = int(rem / 3600)
    mi = int(mod(rem, 3600_int64) / 60)
    ss = int(mod(rem, 60_int64))
    ! civil_from_days (H. Hinnant)
    z = days + 719468
    era = z / 146097
    doe = z - era * 146097
    yoe = (doe - doe/1460 + doe/36524 - doe/146096) / 365
    y = yoe + era * 400
    doy = doe - (365*yoe + yoe/4 - yoe/100)
    mp = (5*doy + 2) / 153
    d = int(doy - (153*mp + 2)/5 + 1)
    if (mp < 10) then
      m = int(mp + 3)
    else
      m = int(mp - 9)
    end if
    if (m <= 2) y = y + 1
    write(ybuf, '(I4.4)') y
    t = ybuf // '-' // pad2(m) // '-' // pad2(d) // 'T' // pad2(hh) // ':' // pad2(mi) // ':' // &
        pad2(ss) // '.' // pad3(milli) // 'Z'
  contains
    function pad3(v) result(r)
      integer, intent(in) :: v
      character(3) :: r
      write(r, '(I3.3)') v
    end function
  end function

end module timeutil
