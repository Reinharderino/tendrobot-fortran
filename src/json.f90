! Minimal JSON reader (flat DOM over the source text) and writer helpers.
! Nodes keep byte spans into the source; strings are decoded on demand.
module json
  use iso_fortran_env, only: int64, real64
  use strs
  implicit none
  private

  integer, parameter, public :: J_NULL = 0, J_FALSE = 1, J_TRUE = 2, J_NUM = 3, &
                                J_STR = 4, J_ARR = 5, J_OBJ = 6
  integer, parameter :: MAX_DEPTH = 96

  type :: jnode
    integer :: kind = J_NULL
    integer :: s = 0, e = 0          ! value span (strings: inside the quotes)
    integer :: ks = 0, ke = -1       ! key span for object members (inside quotes)
    integer :: first = 0, last = 0, next = 0, nchild = 0
  end type

  type, public :: jdoc
    character(:), allocatable :: src
    type(jnode), allocatable :: n(:)
    integer :: count = 0
    logical :: ok = .false.
  end type

  public :: jparse, jget, jpath, jkind, jstr, jint, jreal, jbool, jlen, jat, jfirst, jnext
  public :: jraw, jkey, jq, jhas

contains

  logical function jparse(d, text)
    type(jdoc), intent(inout) :: d
    character(*), intent(in) :: text
    integer :: pos, root
    d%src = text
    d%count = 0
    if (allocated(d%n)) deallocate(d%n)
    allocate(d%n(max(64, len(text) / 8)))
    pos = 1
    call skip_ws(d%src, pos)
    root = parse_value(d, pos, 0)
    d%ok = root > 0
    if (d%ok) then
      call skip_ws(d%src, pos)
      if (pos <= len(d%src)) d%ok = .false.
    end if
    jparse = d%ok
  end function

  integer function new_node(d, kind)
    type(jdoc), intent(inout) :: d
    integer, intent(in) :: kind
    type(jnode), allocatable :: tmp(:)
    if (d%count >= size(d%n)) then
      allocate(tmp(2 * size(d%n)))
      tmp(1:d%count) = d%n(1:d%count)
      call move_alloc(tmp, d%n)
    end if
    d%count = d%count + 1
    d%n(d%count) = jnode()
    d%n(d%count)%kind = kind
    new_node = d%count
  end function

  subroutine skip_ws(t, pos)
    character(*), intent(in) :: t
    integer, intent(inout) :: pos
    do while (pos <= len(t))
      select case (iachar(t(pos:pos)))
      case (32, 9, 10, 13)
        pos = pos + 1
      case default
        exit
      end select
    end do
  end subroutine

  ! Scan a string starting at the opening quote; returns the index of the
  ! closing quote or 0 on error.
  integer function scan_string(t, pos)
    character(*), intent(in) :: t
    integer, intent(in) :: pos
    integer :: i
    scan_string = 0
    i = pos + 1
    do while (i <= len(t))
      if (t(i:i) == '\') then
        i = i + 2
      else if (t(i:i) == '"') then
        scan_string = i
        return
      else if (iachar(t(i:i)) < 32) then
        return
      else
        i = i + 1
      end if
    end do
  end function

  recursive integer function parse_value(d, pos, depth) result(id)
    type(jdoc), intent(inout) :: d
    integer, intent(inout) :: pos
    integer, intent(in) :: depth
    integer :: q, child, start, ks, ke
    character :: c

    id = 0
    if (depth > MAX_DEPTH .or. pos > len(d%src)) return
    c = d%src(pos:pos)
    select case (c)
    case ('{')
      id = new_node(d, J_OBJ)
      d%n(id)%s = pos
      pos = pos + 1
      call skip_ws(d%src, pos)
      if (pos <= len(d%src)) then
        if (d%src(pos:pos) == '}') then
          d%n(id)%e = pos
          pos = pos + 1
          return
        end if
      end if
      do
        call skip_ws(d%src, pos)
        if (pos > len(d%src)) then; id = 0; return; end if
        if (d%src(pos:pos) /= '"') then; id = 0; return; end if
        q = scan_string(d%src, pos)
        if (q == 0) then; id = 0; return; end if
        ks = pos + 1
        ke = q - 1
        pos = q + 1
        call skip_ws(d%src, pos)
        if (pos > len(d%src)) then; id = 0; return; end if
        if (d%src(pos:pos) /= ':') then; id = 0; return; end if
        pos = pos + 1
        call skip_ws(d%src, pos)
        child = parse_value(d, pos, depth + 1)
        if (child == 0) then; id = 0; return; end if
        d%n(child)%ks = ks
        d%n(child)%ke = ke
        call jlink(d, id, child)
        call skip_ws(d%src, pos)
        if (pos > len(d%src)) then; id = 0; return; end if
        if (d%src(pos:pos) == ',') then
          pos = pos + 1
        else if (d%src(pos:pos) == '}') then
          d%n(id)%e = pos
          pos = pos + 1
          return
        else
          id = 0
          return
        end if
      end do
    case ('[')
      id = new_node(d, J_ARR)
      d%n(id)%s = pos
      pos = pos + 1
      call skip_ws(d%src, pos)
      if (pos <= len(d%src)) then
        if (d%src(pos:pos) == ']') then
          d%n(id)%e = pos
          pos = pos + 1
          return
        end if
      end if
      do
        call skip_ws(d%src, pos)
        child = parse_value(d, pos, depth + 1)
        if (child == 0) then; id = 0; return; end if
        call jlink(d, id, child)
        call skip_ws(d%src, pos)
        if (pos > len(d%src)) then; id = 0; return; end if
        if (d%src(pos:pos) == ',') then
          pos = pos + 1
        else if (d%src(pos:pos) == ']') then
          d%n(id)%e = pos
          pos = pos + 1
          return
        else
          id = 0
          return
        end if
      end do
    case ('"')
      q = scan_string(d%src, pos)
      if (q == 0) return
      id = new_node(d, J_STR)
      d%n(id)%s = pos + 1
      d%n(id)%e = q - 1
      pos = q + 1
    case ('t')
      if (pos + 3 <= len(d%src)) then
        if (d%src(pos:pos+3) == 'true') then
          id = new_node(d, J_TRUE)
          d%n(id)%s = pos; d%n(id)%e = pos + 3
          pos = pos + 4
        end if
      end if
    case ('f')
      if (pos + 4 <= len(d%src)) then
        if (d%src(pos:pos+4) == 'false') then
          id = new_node(d, J_FALSE)
          d%n(id)%s = pos; d%n(id)%e = pos + 4
          pos = pos + 5
        end if
      end if
    case ('n')
      if (pos + 3 <= len(d%src)) then
        if (d%src(pos:pos+3) == 'null') then
          id = new_node(d, J_NULL)
          d%n(id)%s = pos; d%n(id)%e = pos + 3
          pos = pos + 4
        end if
      end if
    case ('-', '0':'9')
      start = pos
      pos = pos + 1
      do while (pos <= len(d%src))
        if (index('0123456789.eE+-', d%src(pos:pos)) == 0) exit
        pos = pos + 1
      end do
      id = new_node(d, J_NUM)
      d%n(id)%s = start
      d%n(id)%e = pos - 1
    end select
  end function

  subroutine jlink(d, parent, child)
    type(jdoc), intent(inout) :: d
    integer, intent(in) :: parent, child
    if (d%n(parent)%first == 0) then
      d%n(parent)%first = child
    else
      d%n(d%n(parent)%last)%next = child
    end if
    d%n(parent)%last = child
    d%n(parent)%nchild = d%n(parent)%nchild + 1
  end subroutine

  ! Member of object node `obj` called `key`, or 0.
  integer function jget(d, obj, key)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: obj
    character(*), intent(in) :: key
    integer :: c
    jget = 0
    if (obj <= 0 .or. obj > d%count) return
    if (d%n(obj)%kind /= J_OBJ) return
    c = d%n(obj)%first
    do while (c > 0)
      if (d%n(c)%ke - d%n(c)%ks + 1 == len(key)) then
        if (len(key) == 0) then
          jget = c
          return
        end if
        if (d%src(d%n(c)%ks:d%n(c)%ke) == key) then
          jget = c
          return
        end if
      end if
      c = d%n(c)%next
    end do
  end function

  logical function jhas(d, obj, key)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: obj
    character(*), intent(in) :: key
    integer :: c
    c = jget(d, obj, key)
    jhas = c > 0
    if (jhas) jhas = d%n(c)%kind /= J_NULL
  end function

  ! Dotted path lookup from node `from` ("d.user.id", "entries.0.title").
  integer function jpath(d, from, path)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: from
    character(*), intent(in) :: path
    integer :: cur, i, j, k
    character(:), allocatable :: seg
    cur = from
    i = 1
    do while (i <= len(path) .and. cur > 0)
      j = index(path(i:), '.')
      if (j == 0) then
        seg = path(i:)
        i = len(path) + 1
      else
        seg = path(i:i+j-2)
        i = i + j
      end if
      if (d%n(cur)%kind == J_ARR .and. is_digits(seg)) then
        read(seg, *) k
        cur = jat(d, cur, k)
      else
        cur = jget(d, cur, seg)
      end if
    end do
    jpath = cur
  end function

  integer function jkind(d, id)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: id
    if (id <= 0 .or. id > d%count) then
      jkind = -1
    else
      jkind = d%n(id)%kind
    end if
  end function

  integer function jlen(d, id)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: id
    jlen = 0
    if (id > 0 .and. id <= d%count) jlen = d%n(id)%nchild
  end function

  ! Zero-based element access, like JS.
  integer function jat(d, arr, k)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: arr, k
    integer :: c, i
    jat = 0
    if (arr <= 0 .or. arr > d%count) return
    c = d%n(arr)%first
    do i = 1, k
      if (c == 0) return
      c = d%n(c)%next
    end do
    jat = c
  end function

  integer function jfirst(d, id)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: id
    jfirst = 0
    if (id > 0 .and. id <= d%count) jfirst = d%n(id)%first
  end function

  integer function jnext(d, id)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: id
    jnext = 0
    if (id > 0 .and. id <= d%count) jnext = d%n(id)%next
  end function

  ! Raw source text of a node (objects/arrays included verbatim).
  function jraw(d, id) result(t)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: id
    character(:), allocatable :: t
    if (id <= 0 .or. id > d%count) then
      t = ''
    else if (d%n(id)%kind == J_STR) then
      t = d%src(d%n(id)%s-1:d%n(id)%e+1)
    else
      t = d%src(d%n(id)%s:d%n(id)%e)
    end if
  end function

  function jkey(d, id) result(t)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: id
    character(:), allocatable :: t
    if (id <= 0 .or. id > d%count) then
      t = ''
    else
      t = unescape(d%src(d%n(id)%ks:d%n(id)%ke))
    end if
  end function

  ! String value (decoded). Numbers/booleans come back as their literal text,
  ! null/missing as `default` (or '').
  function jstr(d, id, default) result(t)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: id
    character(*), intent(in), optional :: default
    character(:), allocatable :: t
    t = ''
    if (present(default)) t = default
    if (id <= 0 .or. id > d%count) return
    select case (d%n(id)%kind)
    case (J_STR)
      t = unescape(d%src(d%n(id)%s:d%n(id)%e))
    case (J_NUM, J_TRUE, J_FALSE)
      t = d%src(d%n(id)%s:d%n(id)%e)
    end select
  end function

  ! Integer value; accepts numbers (truncated) and digit strings (snowflakes).
  integer(int64) function jint(d, id, default)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: id
    integer(int64), intent(in), optional :: default
    real(real64) :: r
    integer :: ios
    logical :: ok
    jint = 0
    if (present(default)) jint = default
    if (id <= 0 .or. id > d%count) return
    select case (d%n(id)%kind)
    case (J_NUM)
      if (verify(d%src(d%n(id)%s:d%n(id)%e), '-0123456789') == 0) then
        call parse_int(d%src(d%n(id)%s:d%n(id)%e), jint, ok)
      else
        read(d%src(d%n(id)%s:d%n(id)%e), *, iostat=ios) r
        if (ios == 0) jint = int(r, int64)
      end if
    case (J_STR)
      call parse_int(d%src(d%n(id)%s:d%n(id)%e), jint, ok)
      if (.not. ok .and. present(default)) jint = default
    case (J_TRUE)
      jint = 1
    case (J_FALSE)
      jint = 0
    end select
  end function

  real(real64) function jreal(d, id, default)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: id
    real(real64), intent(in), optional :: default
    integer :: ios
    jreal = 0
    if (present(default)) jreal = default
    if (id <= 0 .or. id > d%count) return
    if (d%n(id)%kind == J_NUM .or. d%n(id)%kind == J_STR) then
      read(d%src(d%n(id)%s:d%n(id)%e), *, iostat=ios) jreal
      if (ios /= 0) then
        jreal = 0
        if (present(default)) jreal = default
      end if
    end if
  end function

  logical function jbool(d, id, default)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: id
    logical, intent(in), optional :: default
    jbool = .false.
    if (present(default)) jbool = default
    if (id <= 0 .or. id > d%count) return
    if (d%n(id)%kind == J_TRUE) jbool = .true.
    if (d%n(id)%kind == J_FALSE) jbool = .false.
  end function

  integer function hexval(t)
    character(*), intent(in) :: t
    integer :: i, c, v
    hexval = 0
    do i = 1, len(t)
      c = iachar(t(i:i))
      select case (c)
      case (48:57)
        v = c - 48
      case (65:70)
        v = c - 55
      case (97:102)
        v = c - 87
      case default
        hexval = -1
        return
      end select
      hexval = hexval * 16 + v
    end do
  end function

  subroutine put_utf8(o, cp)
    type(sbuf), intent(inout) :: o
    integer, intent(in) :: cp
    if (cp < 128) then
      call o%add(achar(cp))
    else if (cp < 2048) then
      call o%add(achar(192 + cp / 64) // achar(128 + iand(cp, 63)))
    else if (cp < 65536) then
      call o%add(achar(224 + cp / 4096) // achar(128 + iand(cp / 64, 63)) // achar(128 + iand(cp, 63)))
    else
      call o%add(achar(240 + cp / 262144) // achar(128 + iand(cp / 4096, 63)) // &
                 achar(128 + iand(cp / 64, 63)) // achar(128 + iand(cp, 63)))
    end if
  end subroutine

  function unescape(t) result(r)
    character(*), intent(in) :: t
    character(:), allocatable :: r
    type(sbuf) :: o
    integer :: i, cp, lo
    if (index(t, '\') == 0) then
      r = t
      return
    end if
    i = 1
    do while (i <= len(t))
      if (t(i:i) /= '\' .or. i == len(t)) then
        call o%add(t(i:i))
        i = i + 1
        cycle
      end if
      select case (t(i+1:i+1))
      case ('n'); call o%add(achar(10))
      case ('t'); call o%add(achar(9))
      case ('r'); call o%add(achar(13))
      case ('b'); call o%add(achar(8))
      case ('f'); call o%add(achar(12))
      case ('u')
        cp = -1
        if (i + 5 <= len(t)) cp = hexval(t(i+2:i+5))
        if (cp < 0) then
          call o%add('?')
          i = i + 2
          cycle
        end if
        i = i + 4
        if (cp >= 55296 .and. cp <= 56319 .and. i + 7 <= len(t)) then
          if (t(i+2:i+3) == '\u') then
            lo = hexval(t(i+4:i+7))
            if (lo >= 56320 .and. lo <= 57343) then
              cp = 65536 + (cp - 55296) * 1024 + (lo - 56320)
              i = i + 6
            end if
          end if
        end if
        if (cp >= 55296 .and. cp <= 57343) cp = 65533
        call put_utf8(o, cp)
      case default
        call o%add(t(i+1:i+1))
      end select
      i = i + 2
    end do
    r = o%get()
  end function

  ! Quote and escape a string as a JSON literal.
  function jq(t) result(r)
    character(*), intent(in) :: t
    character(:), allocatable :: r
    character(*), parameter :: hex = '0123456789abcdef'
    type(sbuf) :: o
    integer :: i, c
    call o%add('"')
    do i = 1, len(t)
      c = iachar(t(i:i))
      select case (c)
      case (34); call o%add('\"')
      case (92); call o%add('\\')
      case (10); call o%add('\n')
      case (13); call o%add('\r')
      case (9);  call o%add('\t')
      case (0:8, 11, 12, 14:31, 127)
        call o%add('\u00' // hex(c/16+1:c/16+1) // hex(mod(c,16)+1:mod(c,16)+1))
      case default
        call o%add(t(i:i))
      end select
    end do
    call o%add('"')
    r = o%get()
  end function

end module json
