! Discord REST API helpers (v10): generic call with 429 handling and the
! interaction/webhook/channel endpoints the bot uses.
module discord
  use iso_fortran_env, only: int64, real64
  use strs
  use json
  use net
  use logx
  use timeutil
  use config, only: cfg_token, cfg_client_id
  implicit none
  private

  character(*), parameter :: API = 'https://discord.com/api/v10'
  integer, parameter, public :: FLAG_EPHEMERAL = 64

  ! Interaction callback types
  integer, parameter, public :: CB_MESSAGE = 4, CB_DEFER = 5, CB_DEFER_UPDATE = 6, &
                                CB_UPDATE = 7, CB_AUTOCOMPLETE = 8

  public :: api_call, ok_status
  public :: ix_callback, ix_edit_original, ix_delete_original, ix_followup, ix_edit_followup
  public :: channel_send, channel_edit, msg_id_of

contains

  logical function ok_status(s)
    integer, intent(in) :: s
    ok_status = s >= 200 .and. s < 300
  end function

  ! Authenticated call; retries on 429 (up to 3 times) honouring retry_after.
  function api_call(method, path, body, auth, quiet) result(r)
    character(*), intent(in) :: method, path
    character(*), intent(in), optional :: body
    logical, intent(in), optional :: auth, quiet
    type(http_resp) :: r
    character(:), allocatable :: hdr
    type(jdoc) :: d
    real(real64) :: wait_s
    integer :: attempt
    logical :: use_auth, be_quiet

    use_auth = .true.
    if (present(auth)) use_auth = auth
    be_quiet = .false.
    if (present(quiet)) be_quiet = quiet
    hdr = ''
    if (use_auth) hdr = 'Authorization: Bot ' // cfg_token // achar(10)
    if (present(body)) hdr = hdr // 'Content-Type: application/json' // achar(10)

    do attempt = 1, 4
      if (present(body)) then
        r = http_request(method, API // path, body=body, headers=hdr)
      else
        r = http_request(method, API // path, headers=hdr)
      end if
      if (r%status /= 429 .or. attempt == 4) exit
      wait_s = 1
      if (jparse(d, r%body)) wait_s = jreal(d, jget(d, 1, 'retry_after'), 1d0)
      if (wait_s > 10) exit
      call log_warn('Rate limited on ' // method // ' ' // route_of(path) // ', retrying in ' // &
                    itoa(int(wait_s * 1000)) // 'ms')
      call sleep_ms(int(wait_s * 1000) + 50)
    end do
    if (.not. ok_status(r%status) .and. .not. be_quiet) then
      if (r%status == 0) then
        call log_error('Discord API ' // method // ' ' // route_of(path) // ' failed: ' // r%error)
      else
        call log_error('Discord API ' // method // ' ' // route_of(path) // ' -> ' // itoa(r%status) // &
                       ' ' // r%body(1:min(len(r%body), 300)))
      end if
    end if
  end function

  ! Path without interaction/webhook tokens, for logs.
  function route_of(path) result(p)
    character(*), intent(in) :: path
    character(:), allocatable :: p
    integer :: k
    p = path
    if (starts_with(p, '/interactions/') .or. starts_with(p, '/webhooks/')) then
      k = index(p(2:), '/')
      k = index(p(k+2:), '/') + k + 1
      p = p(1:k) // '<token>'
    end if
  end function

  ! POST /interactions/{id}/{token}/callback
  logical function ix_callback(ix_id, ix_token, cb_type, data_json)
    character(*), intent(in) :: ix_id, ix_token
    integer, intent(in) :: cb_type
    character(*), intent(in), optional :: data_json
    type(http_resp) :: r
    character(:), allocatable :: body
    if (present(data_json)) then
      body = '{"type":' // itoa(cb_type) // ',"data":' // data_json // '}'
    else
      body = '{"type":' // itoa(cb_type) // '}'
    end if
    r = api_call('POST', '/interactions/' // ix_id // '/' // ix_token // '/callback', body, auth=.false.)
    ix_callback = ok_status(r%status)
  end function

  logical function ix_edit_original(ix_token, data_json)
    character(*), intent(in) :: ix_token, data_json
    type(http_resp) :: r
    r = api_call('PATCH', '/webhooks/' // cfg_client_id // '/' // ix_token // '/messages/@original', &
                 data_json, auth=.false.)
    ix_edit_original = ok_status(r%status)
  end function

  logical function ix_delete_original(ix_token)
    character(*), intent(in) :: ix_token
    type(http_resp) :: r
    r = api_call('DELETE', '/webhooks/' // cfg_client_id // '/' // ix_token // '/messages/@original', &
                 auth=.false., quiet=.true.)
    ix_delete_original = ok_status(r%status)
  end function

  ! Follow-up message; returns the new message id ('' on failure).
  function ix_followup(ix_token, data_json) result(mid)
    character(*), intent(in) :: ix_token, data_json
    character(:), allocatable :: mid
    type(http_resp) :: r
    r = api_call('POST', '/webhooks/' // cfg_client_id // '/' // ix_token // '?wait=true', data_json, auth=.false.)
    mid = msg_id_of(r)
  end function

  logical function ix_edit_followup(ix_token, message_id, data_json)
    character(*), intent(in) :: ix_token, message_id, data_json
    type(http_resp) :: r
    r = api_call('PATCH', '/webhooks/' // cfg_client_id // '/' // ix_token // '/messages/' // message_id, &
                 data_json, auth=.false., quiet=.true.)
    ix_edit_followup = ok_status(r%status)
  end function

  function channel_send(channel_id, data_json) result(mid)
    character(*), intent(in) :: channel_id, data_json
    character(:), allocatable :: mid
    type(http_resp) :: r
    r = api_call('POST', '/channels/' // channel_id // '/messages', data_json)
    mid = msg_id_of(r)
  end function

  logical function channel_edit(channel_id, message_id, data_json)
    character(*), intent(in) :: channel_id, message_id, data_json
    type(http_resp) :: r
    r = api_call('PATCH', '/channels/' // channel_id // '/messages/' // message_id, data_json, quiet=.true.)
    channel_edit = ok_status(r%status)
  end function

  function msg_id_of(r) result(mid)
    type(http_resp), intent(in) :: r
    character(:), allocatable :: mid
    type(jdoc) :: d
    mid = ''
    if (.not. ok_status(r%status)) return
    if (jparse(d, r%body)) mid = jstr(d, jget(d, 1, 'id'))
  end function

end module discord
