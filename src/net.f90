! HTTPS requests and WebSocket connections on top of libcurl.
! Each OpenMP thread keeps its own easy handle for REST calls (connection
! reuse, no sharing between threads).
module net
  use iso_c_binding
  use iso_fortran_env, only: int64, real64
  use libs
  use sys
  use strs
  use timeutil
  implicit none
  private

  character(*), parameter, public :: USER_AGENT = 'DiscordBot (https://tendrolapio.cl, 2.0) tendrobot-fortran'

  type, public :: http_resp
    integer :: status = 0
    integer :: curl_code = 0
    character(:), allocatable :: body
    character(:), allocatable :: error
  end type

  type, public :: wsconn
    type(c_ptr) :: h = c_null_ptr
    integer :: sock = -1
    logical :: open = .false.
    integer :: close_code = 0
    type(sbuf) :: frag
    integer :: frag_flags = 0
  end type

  type(c_ptr), save :: easy = c_null_ptr
  !$omp threadprivate(easy)

  integer, parameter, public :: WS_NONE = 0, WS_TEXT = 1, WS_BINARY = 2, WS_CLOSED = -1

  public :: net_init, http_request, ws_connect, ws_close, ws_send_text, ws_send_binary, ws_recv
  public :: to_carr

contains

  subroutine net_init()
    integer(c_int) :: r
    r = curl_global_init(CURL_GLOBAL_DEFAULT)
  end subroutine

  subroutine to_carr(t, a)
    character(*), intent(in) :: t
    character(kind=c_char), allocatable, intent(out) :: a(:)
    integer :: i
    allocate(a(len(t) + 1))
    do i = 1, len(t)
      a(i) = t(i:i)
    end do
    a(len(t) + 1) = c_null_char
  end subroutine

  function write_cb(ptr, sz, nm, ud) bind(C) result(n)
    type(c_ptr), value :: ptr, ud
    integer(c_size_t), value :: sz, nm
    integer(c_size_t) :: n
    type(sbuf), pointer :: b
    integer(c_int8_t), pointer :: a(:)
    integer :: k
    k = int(sz * nm)
    n = sz * nm
    if (k <= 0) return
    call c_f_pointer(ud, b)
    call c_f_pointer(ptr, a, [k])
    call b%add_bytes(a, k)
  end function

  ! Perform one HTTP request. headers is a newline-separated list.
  function http_request(method, url, body, headers, timeout_ms) result(res)
    character(*), intent(in) :: method, url
    character(*), intent(in), optional :: body, headers
    integer, intent(in), optional :: timeout_ms
    type(http_resp) :: res
    type(sbuf), target :: out
    character(kind=c_char), allocatable, target :: curl_url(:), curl_method(:), curl_body(:), curl_ua(:)
    character(kind=c_char), allocatable, target :: curl_proto(:), curl_enc(:)
    type(c_ptr) :: hlist
    integer(c_int) :: rc, r
    integer(c_long) :: code
    integer :: tmo, i, j
    character(:), allocatable :: hs, line

    res%status = 0
    res%body = ''
    res%error = ''
    if (.not. c_associated(easy)) easy = curl_easy_init()
    if (.not. c_associated(easy)) then
      res%error = 'curl_easy_init failed'
      return
    end if
    call curl_easy_reset(easy)
    tmo = 15000
    if (present(timeout_ms)) tmo = timeout_ms

    call to_carr(url, curl_url)
    call to_carr(method, curl_method)
    call to_carr(USER_AGENT, curl_ua)
    call to_carr('https', curl_proto)
    call to_carr('', curl_enc)
    r = curl_setopt_ptr(easy, CURLOPT_URL, c_loc(curl_url))
    r = curl_setopt_ptr(easy, CURLOPT_PROTOCOLS_STR, c_loc(curl_proto))
    r = curl_setopt_ptr(easy, CURLOPT_CUSTOMREQUEST, c_loc(curl_method))
    r = curl_setopt_ptr(easy, CURLOPT_USERAGENT, c_loc(curl_ua))
    r = curl_setopt_ptr(easy, CURLOPT_ACCEPT_ENCODING, c_loc(curl_enc))
    r = curl_setopt_long(easy, CURLOPT_NOSIGNAL, 1_c_long)
    r = curl_setopt_long(easy, CURLOPT_TIMEOUT_MS, int(tmo, c_long))
    r = curl_setopt_long(easy, CURLOPT_CONNECTTIMEOUT_MS, int(min(tmo, 10000), c_long))
    r = curl_setopt_off(easy, CURLOPT_MAXFILESIZE_LARGE, 16777216_c_int64_t)
    r = curl_setopt_fun(easy, CURLOPT_WRITEFUNCTION, c_funloc(write_cb))
    r = curl_setopt_ptr(easy, CURLOPT_WRITEDATA, c_loc(out))

    hlist = c_null_ptr
    if (present(headers)) then
      hs = headers
      i = 1
      do while (i <= len(hs))
        j = index(hs(i:), achar(10))
        if (j == 0) then
          line = hs(i:)
          i = len(hs) + 1
        else
          line = hs(i:i+j-2)
          i = i + j
        end if
        if (len(line) > 0) hlist = curl_slist_append(hlist, cstr(line))
      end do
    end if
    if (present(body)) then
      call to_carr(body, curl_body)
      r = curl_setopt_ptr(easy, CURLOPT_POSTFIELDS, c_loc(curl_body))
      r = curl_setopt_off(easy, CURLOPT_POSTFIELDSIZE_LARGE, int(len(body), c_int64_t))
    end if
    if (c_associated(hlist)) r = curl_setopt_ptr(easy, CURLOPT_HTTPHEADER, hlist)

    rc = curl_easy_perform(easy)
    res%curl_code = rc
    if (rc == CURLE_OK) then
      r = curl_getinfo_long(easy, CURLINFO_RESPONSE_CODE, code)
      res%status = int(code)
    else
      res%error = fstr_from_ptr(curl_easy_strerror(rc))
    end if
    res%body = out%get()
    ! headers/body memory must outlive perform; drop them from the handle now
    r = curl_setopt_ptr(easy, CURLOPT_HTTPHEADER, c_null_ptr)
    if (c_associated(hlist)) call curl_slist_free_all(hlist)
  end function

  ! ---------------------------------------------------------------- WebSocket

  logical function ws_connect(c, url, timeout_ms)
    type(wsconn), intent(inout) :: c
    character(*), intent(in) :: url
    integer, intent(in), optional :: timeout_ms
    character(kind=c_char), allocatable, target :: curl_url(:), curl_ua(:), curl_proto(:)
    integer(c_int) :: r, rc, sock
    integer :: tmo

    ws_connect = .false.
    call ws_close(c)
    c%h = curl_easy_init()
    if (.not. c_associated(c%h)) return
    tmo = 15000
    if (present(timeout_ms)) tmo = timeout_ms
    call to_carr(url, curl_url)
    call to_carr(USER_AGENT, curl_ua)
    call to_carr('wss', curl_proto)
    r = curl_setopt_ptr(c%h, CURLOPT_URL, c_loc(curl_url))
    r = curl_setopt_ptr(c%h, CURLOPT_PROTOCOLS_STR, c_loc(curl_proto))
    r = curl_setopt_ptr(c%h, CURLOPT_USERAGENT, c_loc(curl_ua))
    r = curl_setopt_long(c%h, CURLOPT_CONNECT_ONLY, 2_c_long)
    r = curl_setopt_long(c%h, CURLOPT_NOSIGNAL, 1_c_long)
    r = curl_setopt_long(c%h, CURLOPT_CONNECTTIMEOUT_MS, int(tmo, c_long))
    rc = curl_easy_perform(c%h)
    if (rc /= CURLE_OK) then
      call curl_easy_cleanup(c%h)
      c%h = c_null_ptr
      return
    end if
    r = curl_getinfo_sock(c%h, CURLINFO_ACTIVESOCKET, sock)
    c%sock = sock
    c%open = .true.
    c%close_code = 0
    call c%frag%clear()
    ws_connect = .true.
  end function

  subroutine ws_close(c, code)
    type(wsconn), intent(inout) :: c
    integer, intent(in), optional :: code
    integer(c_int8_t), target :: payload(2)
    integer(c_size_t) :: sent
    integer(c_int) :: r
    integer :: cc
    if (c_associated(c%h)) then
      if (c%open .and. present(code)) then
        cc = code
        payload(1) = int(ishft(cc, -8) - merge(256, 0, ishft(cc, -8) > 127), c_int8_t)
        payload(2) = int(iand(cc, 255) - merge(256, 0, iand(cc, 255) > 127), c_int8_t)
        r = curl_ws_send(c%h, c_loc(payload), 2_c_size_t, sent, 0_c_int64_t, CURLWS_CLOSE)
      end if
      call curl_easy_cleanup(c%h)
    end if
    c%h = c_null_ptr
    c%sock = -1
    c%open = .false.
    call c%frag%clear()
  end subroutine

  logical function ws_send_raw(c, data, n, flags)
    type(wsconn), intent(inout) :: c
    integer(c_int8_t), intent(in), target :: data(*)
    integer, intent(in) :: n
    integer(c_int), intent(in) :: flags
    integer(c_size_t) :: sent
    integer(c_int) :: rc, pr
    type(pollfd_t) :: pfd(1)
    integer :: tries
    ws_send_raw = .false.
    if (.not. c%open) return
    do tries = 1, 200
      rc = curl_ws_send(c%h, c_loc(data), int(n, c_size_t), sent, 0_c_int64_t, flags)
      if (rc == CURLE_OK) then
        ws_send_raw = .true.
        return
      end if
      if (rc /= CURLE_AGAIN) exit
      pfd(1)%fd = c%sock
      pfd(1)%events = POLLOUT
      pr = c_poll(pfd, 1_c_long, 25_c_int)
    end do
    c%open = .false.
  end function

  logical function ws_send_text(c, t)
    type(wsconn), intent(inout) :: c
    character(*), intent(in) :: t
    integer(c_int8_t), allocatable :: b(:)
    allocate(b(max(1, len(t))))
    call str_to_bytes(t, b)
    ws_send_text = ws_send_raw(c, b, len(t), CURLWS_TEXT)
  end function

  logical function ws_send_binary(c, b, n)
    type(wsconn), intent(inout) :: c
    integer(c_int8_t), intent(in) :: b(*)
    integer, intent(in) :: n
    ws_send_binary = ws_send_raw(c, b, n, CURLWS_BINARY)
  end function

  ! Non-blocking receive of one complete message.
  ! Returns WS_TEXT/WS_BINARY with msg set, WS_NONE if nothing is pending,
  ! WS_CLOSED when the connection closed or failed (close_code set if known).
  integer function ws_recv(c, msg)
    type(wsconn), intent(inout) :: c
    character(:), allocatable, intent(out) :: msg
    integer(c_int8_t), allocatable, target, save :: buf(:)
    !$omp threadprivate(buf)
    integer(c_size_t) :: got
    type(c_ptr) :: metap
    type(curl_ws_frame_t), pointer :: meta
    integer(c_int) :: rc
    integer :: guard

    ws_recv = WS_NONE
    msg = ''
    if (.not. c%open) then
      ws_recv = WS_CLOSED
      return
    end if
    if (.not. allocated(buf)) allocate(buf(65536))
    do guard = 1, 100000
      rc = curl_ws_recv(c%h, c_loc(buf), int(size(buf), c_size_t), got, metap)
      if (rc == CURLE_AGAIN) return
      if (rc /= CURLE_OK) then
        c%open = .false.
        ws_recv = WS_CLOSED
        return
      end if
      call c_f_pointer(metap, meta)
      if (iand(meta%flags, CURLWS_CLOSE) /= 0) then
        if (got >= 2) c%close_code = iand(int(buf(1)), 255) * 256 + iand(int(buf(2)), 255)
        c%open = .false.
        ws_recv = WS_CLOSED
        return
      end if
      if (iand(meta%flags, ior(CURLWS_PING, CURLWS_PONG)) /= 0) cycle
      if (c%frag%n == 0) c%frag_flags = meta%flags
      call c%frag%add_bytes(buf, int(got))
      if (meta%bytesleft == 0 .and. iand(meta%flags, CURLWS_CONT) == 0) then
        msg = c%frag%get()
        call c%frag%clear()
        if (iand(c%frag_flags, CURLWS_BINARY) /= 0) then
          ws_recv = WS_BINARY
        else
          ws_recv = WS_TEXT
        end if
        return
      end if
    end do
  end function

end module net
