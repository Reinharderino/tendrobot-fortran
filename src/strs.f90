! String helpers: growable buffer, integer formatting, UTF-8/UTF-16 length
! handling (Discord limits are counted in UTF-16 units, like JavaScript),
! URL encoding and C string conversion.
module strs
  use iso_c_binding
  use iso_fortran_env, only: int64
  implicit none
  private

  type, public :: sbuf
    character(:), allocatable :: s
    integer :: n = 0
  contains
    procedure :: add => sbuf_add
    procedure :: add_bytes => sbuf_add_bytes
    procedure :: get => sbuf_get
    procedure :: clear => sbuf_clear
    procedure :: drop => sbuf_drop
  end type

  public :: itoa, i64toa, cstr, fstr_from_ptr, starts_with, ends_with, contains_str
  public :: replace_all, lower, trim_ws, utf16_len, utf16_truncate, url_encode
  public :: parse_int, parse_int_strict, pad2, repeat_str, split_once, is_digits
  public :: bytes_to_str, str_to_bytes, url_host, url_has_param

contains

  subroutine sbuf_add(b, t)
    class(sbuf), intent(inout) :: b
    character(*), intent(in) :: t
    integer :: k
    k = len(t)
    if (k == 0) return
    call reserve(b, b%n + k)
    b%s(b%n+1:b%n+k) = t
    b%n = b%n + k
  end subroutine

  subroutine sbuf_add_bytes(b, a, k)
    class(sbuf), intent(inout) :: b
    integer(c_int8_t), intent(in) :: a(*)
    integer, intent(in) :: k
    integer :: i
    if (k <= 0) return
    call reserve(b, b%n + k)
    do i = 1, k
      b%s(b%n+i:b%n+i) = achar(iand(int(a(i)), 255))
    end do
    b%n = b%n + k
  end subroutine

  subroutine reserve(b, need)
    type(sbuf), intent(inout) :: b
    integer, intent(in) :: need
    character(:), allocatable :: tmp
    integer :: cap
    if (.not. allocated(b%s)) then
      allocate(character(max(256, need)) :: b%s)
      return
    end if
    if (len(b%s) >= need) return
    cap = max(need, 2 * len(b%s))
    allocate(character(cap) :: tmp)
    tmp(1:b%n) = b%s(1:b%n)
    call move_alloc(tmp, b%s)
  end subroutine

  function sbuf_get(b) result(t)
    class(sbuf), intent(in) :: b
    character(:), allocatable :: t
    if (b%n == 0 .or. .not. allocated(b%s)) then
      t = ''
    else
      t = b%s(1:b%n)
    end if
  end function

  subroutine sbuf_clear(b)
    class(sbuf), intent(inout) :: b
    b%n = 0
  end subroutine

  ! Remove the first k bytes.
  subroutine sbuf_drop(b, k)
    class(sbuf), intent(inout) :: b
    integer, intent(in) :: k
    if (k >= b%n) then
      b%n = 0
    else if (k > 0) then
      b%s(1:b%n-k) = b%s(k+1:b%n)
      b%n = b%n - k
    end if
  end subroutine

  function itoa(i) result(t)
    integer, intent(in) :: i
    character(:), allocatable :: t
    t = i64toa(int(i, int64))
  end function

  function i64toa(i) result(t)
    integer(int64), intent(in) :: i
    character(:), allocatable :: t
    character(24) :: buf
    write(buf, '(I0)') i
    t = trim(buf)
  end function

  function pad2(i) result(t)
    integer, intent(in) :: i
    character(:), allocatable :: t
    if (i < 10) then
      t = '0' // itoa(i)
    else
      t = itoa(i)
    end if
  end function

  function repeat_str(t, k) result(r)
    character(*), intent(in) :: t
    integer, intent(in) :: k
    character(:), allocatable :: r
    if (k <= 0) then
      r = ''
    else
      r = repeat(t, k)
    end if
  end function

  function cstr(t) result(c)
    character(*), intent(in) :: t
    character(kind=c_char, len=:), allocatable :: c
    c = t // c_null_char
  end function

  function fstr_from_ptr(p) result(t)
    use sys, only: c_strlen
    type(c_ptr), intent(in) :: p
    character(:), allocatable :: t
    character(kind=c_char), pointer :: a(:)
    integer :: n, i
    if (.not. c_associated(p)) then
      t = ''
      return
    end if
    n = int(c_strlen(p))
    call c_f_pointer(p, a, [n])
    allocate(character(n) :: t)
    do i = 1, n
      t(i:i) = a(i)
    end do
  end function

  function bytes_to_str(a, k) result(t)
    integer(c_int8_t), intent(in) :: a(*)
    integer, intent(in) :: k
    character(:), allocatable :: t
    integer :: i
    allocate(character(max(k, 0)) :: t)
    do i = 1, k
      t(i:i) = achar(iand(int(a(i)), 255))
    end do
  end function

  subroutine str_to_bytes(t, a)
    character(*), intent(in) :: t
    integer(c_int8_t), intent(out) :: a(:)
    integer :: i, v
    do i = 1, min(len(t), size(a))
      v = iachar(t(i:i))
      if (v > 127) v = v - 256
      a(i) = int(v, c_int8_t)
    end do
  end subroutine

  logical function starts_with(t, p)
    character(*), intent(in) :: t, p
    starts_with = .false.
    if (len(p) > len(t)) return
    starts_with = t(1:len(p)) == p
  end function

  logical function ends_with(t, p)
    character(*), intent(in) :: t, p
    ends_with = .false.
    if (len(p) > len(t)) return
    ends_with = t(len(t)-len(p)+1:) == p
  end function

  logical function contains_str(t, p)
    character(*), intent(in) :: t, p
    contains_str = index(t, p) > 0
  end function

  logical function is_digits(t)
    character(*), intent(in) :: t
    integer :: i
    is_digits = len(t) > 0
    do i = 1, len(t)
      if (t(i:i) < '0' .or. t(i:i) > '9') then
        is_digits = .false.
        return
      end if
    end do
  end function

  function replace_all(t, a, b) result(r)
    character(*), intent(in) :: t, a, b
    character(:), allocatable :: r
    type(sbuf) :: o
    integer :: i, k
    if (len(a) == 0) then
      r = t
      return
    end if
    i = 1
    do
      k = index(t(i:), a)
      if (k == 0) exit
      call o%add(t(i:i+k-2))
      call o%add(b)
      i = i + k - 1 + len(a)
      if (i > len(t)) exit
    end do
    if (i <= len(t)) call o%add(t(i:))
    r = o%get()
  end function

  function lower(t) result(r)
    character(*), intent(in) :: t
    character(len(t)) :: r
    integer :: i, c
    r = t
    do i = 1, len(t)
      c = iachar(t(i:i))
      if (c >= 65 .and. c <= 90) r(i:i) = achar(c + 32)
    end do
  end function

  function trim_ws(t) result(r)
    character(*), intent(in) :: t
    character(:), allocatable :: r
    integer :: a, b
    a = 1
    b = len(t)
    do while (a <= b)
      if (.not. is_space(t(a:a))) exit
      a = a + 1
    end do
    do while (b >= a)
      if (.not. is_space(t(b:b))) exit
      b = b - 1
    end do
    r = t(a:b)
  end function

  logical function is_space(ch)
    character, intent(in) :: ch
    is_space = ch == ' ' .or. ch == achar(9) .or. ch == achar(10) .or. ch == achar(13)
  end function

  ! Length of a UTF-8 sequence starting with byte c.
  integer function u8len(c)
    integer, intent(in) :: c
    if (c < 128) then
      u8len = 1
    else if (c >= 240) then
      u8len = 4
    else if (c >= 224) then
      u8len = 3
    else if (c >= 192) then
      u8len = 2
    else
      u8len = 1   ! stray continuation byte
    end if
  end function

  ! Number of UTF-16 code units of a UTF-8 string (what JS .length reports).
  integer function utf16_len(t)
    character(*), intent(in) :: t
    integer :: i, k
    utf16_len = 0
    i = 1
    do while (i <= len(t))
      k = u8len(iachar(t(i:i)))
      if (k == 4) then
        utf16_len = utf16_len + 2
      else
        utf16_len = utf16_len + 1
      end if
      i = i + k
    end do
  end function

  ! Keep at most n UTF-16 units without splitting a code point.
  function utf16_truncate(t, n) result(r)
    character(*), intent(in) :: t
    integer, intent(in) :: n
    character(:), allocatable :: r
    integer :: i, k, units, w
    i = 1
    units = 0
    do while (i <= len(t))
      k = u8len(iachar(t(i:i)))
      w = merge(2, 1, k == 4)
      if (units + w > n) exit
      units = units + w
      i = i + k
    end do
    r = t(1:min(i-1, len(t)))
  end function

  function url_encode(t) result(r)
    character(*), intent(in) :: t
    character(:), allocatable :: r
    character(*), parameter :: hex = '0123456789ABCDEF'
    type(sbuf) :: o
    integer :: i, c
    do i = 1, len(t)
      c = iachar(t(i:i))
      if ((c >= 48 .and. c <= 57) .or. (c >= 65 .and. c <= 90) .or. (c >= 97 .and. c <= 122) &
          .or. index("-_.!~*'()", t(i:i)) > 0) then
        call o%add(t(i:i))
      else
        call o%add('%' // hex(c/16+1:c/16+1) // hex(mod(c,16)+1:mod(c,16)+1))
      end if
    end do
    r = o%get()
  end function

  ! Like JS parseInt(s, 10): optional sign, leading digits, ignore the rest.
  ! ok=.false. when there are no digits (NaN).
  subroutine parse_int(t, v, ok)
    character(*), intent(in) :: t
    integer(int64), intent(out) :: v
    logical, intent(out) :: ok
    character(:), allocatable :: s
    integer :: i, sgn
    s = trim_ws(t)
    v = 0
    ok = .false.
    sgn = 1
    i = 1
    if (len(s) == 0) return
    if (s(1:1) == '-' .or. s(1:1) == '+') then
      if (s(1:1) == '-') sgn = -1
      i = 2
    end if
    do while (i <= len(s))
      if (s(i:i) < '0' .or. s(i:i) > '9') exit
      if (v < 100000000000000000_int64) v = v * 10 + (iachar(s(i:i)) - 48)
      ok = .true.
      i = i + 1
    end do
    v = v * sgn
  end subroutine

  integer(int64) function parse_int_strict(t, default)
    character(*), intent(in) :: t
    integer(int64), intent(in) :: default
    logical :: ok
    call parse_int(t, parse_int_strict, ok)
    if (.not. ok) parse_int_strict = default
  end function

  subroutine split_once(t, sep, a, b, found)
    character(*), intent(in) :: t, sep
    character(:), allocatable, intent(out) :: a, b
    logical, intent(out) :: found
    integer :: k
    k = index(t, sep)
    found = k > 0
    if (found) then
      a = t(1:k-1)
      b = t(k+len(sep):)
    else
      a = t
      b = ''
    end if
  end subroutine

  ! Hostname of an absolute URL ("scheme://host[:port]/..."), lowercased.
  ! Empty when the text is not an absolute URL with an authority.
  function url_host(u) result(h)
    character(*), intent(in) :: u
    character(:), allocatable :: h
    integer :: k, e, i, at
    h = ''
    k = index(u, '://')
    if (k < 2) return
    do i = 1, k - 1
      if (index('abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789+.-', u(i:i)) == 0) return
    end do
    e = len(u)
    do i = k + 3, len(u)
      if (index('/?#', u(i:i)) > 0) then
        e = i - 1
        exit
      end if
    end do
    h = u(k+3:e)
    at = index(h, '@', back=.true.)
    if (at > 0) h = h(at+1:)
    i = index(h, ':')
    if (i > 0) h = h(1:i-1)
    if (index(h, ' ') > 0) then
      h = ''
      return
    end if
    h = lower(h)
  end function

  ! True when the query string of URL u has a parameter called name.
  logical function url_has_param(u, name)
    character(*), intent(in) :: u, name
    integer :: q, e, i, j
    character(:), allocatable :: qs, part
    url_has_param = .false.
    q = index(u, '?')
    if (q == 0) return
    e = index(u, '#')
    if (e == 0 .or. e < q) e = len(u) + 1
    qs = u(q+1:e-1)
    i = 1
    do while (i <= len(qs))
      j = index(qs(i:), '&')
      if (j == 0) then
        part = qs(i:)
        i = len(qs) + 1
      else
        part = qs(i:i+j-2)
        i = i + j
      end if
      j = index(part, '=')
      if (j > 0) part = part(1:j-1)
      if (part == name) then
        url_has_param = .true.
        return
      end if
    end do
  end function

end module strs
