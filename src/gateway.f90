! Main gateway (v10, JSON) and the I/O thread loop: heartbeats, resume,
! dispatch to the cache/voice code, timers (progress, idle, requeue, search
! expiry), health file, child reaping and graceful shutdown.
module gateway
  use iso_c_binding
  use iso_fortran_env, only: int64
  use omp_lib
  use sys
  use strs
  use json
  use net
  use logx
  use timeutil
  use config
  use cache
  use state
  use voice
  implicit none
  private

  integer, parameter :: INTENTS = 641        ! Guilds | GuildVoiceStates | GuildMessages
  character(*), parameter :: GATEWAY_URL = 'wss://gateway.discord.gg'
  character(*), parameter :: HEALTH_FILE = '/tmp/bot-healthy'
  integer(int64), parameter :: PREFETCH_LEAD_MS = 40000   ! start the next song this early

  type(wsconn) :: gw
  integer(int64) :: seq = -1, next_hb = 0, next_connect = 0, next_health = 0
  integer :: hb_interval = 0
  logical :: acked = .true., ready = .false., want_resume = .false., hello_seen = .false.
  character(:), allocatable :: session_id, resume_url
  character(SF), allocatable :: ready_guilds(:)
  integer :: nready = 0, fails = 0
  integer(int64) :: startup_ms = 0, shutdown_deadline = 0

  public :: io_loop

contains

  subroutine touch_health()
    integer :: u, ios
    open(newunit=u, file=HEALTH_FILE, status='replace', action='write', iostat=ios)
    if (ios == 0) then
      write(u, '(A)') i64toa(now_ms())
      close(u)
    end if
  end subroutine

  subroutine gsend(msg)
    character(*), intent(in) :: msg
    logical :: ok
    ok = ws_send_text(gw, msg)
  end subroutine

  subroutine send_heartbeat()
    if (seq >= 0) then
      call gsend('{"op":1,"d":' // i64toa(seq) // '}')
    else
      call gsend('{"op":1,"d":null}')
    end if
    acked = .false.
  end subroutine

  subroutine identify()
    call gsend('{"op":2,"d":{"token":' // jq(cfg_token) // ',"intents":' // itoa(INTENTS) // &
      ',"properties":{"os":"linux","browser":"tendrobot-fortran","device":"tendrobot-fortran"},' // &
      '"presence":{"activities":[{"name":' // jq(cmd_text('/pslim-play to start listening')) // ',"type":2}],' // &
      '"status":"online","since":null,"afk":false}}}')
  end subroutine

  subroutine resume()
    call gsend('{"op":6,"d":{"token":' // jq(cfg_token) // ',"session_id":' // jq(session_id) // &
               ',"seq":' // i64toa(seq) // '}}')
  end subroutine

  subroutine connect()
    character(:), allocatable :: base
    base = GATEWAY_URL
    if (want_resume .and. allocated(resume_url)) then
      if (len(resume_url) > 0) base = resume_url
    end if
    hello_seen = .false.
    hb_interval = 0
    if (ws_connect(gw, base // '/?v=10&encoding=json', 15000)) then
      fails = 0
    else
      fails = fails + 1
      call log_error('Gateway connection failed (attempt ' // itoa(fails) // ')')
      next_connect = mono_ms() + min(60000, 1000 * 2**min(fails, 6))
    end if
  end subroutine

  subroutine reconnect(resumable)
    logical, intent(in) :: resumable
    call ws_close(gw, 4000)
    want_resume = resumable .and. allocated(session_id) .and. seq >= 0
    if (.not. want_resume) then
      seq = -1
      ready = .false.
    end if
    next_connect = mono_ms() + 1000
  end subroutine

  logical function is_ready_guild(gid)
    character(*), intent(in) :: gid
    integer :: i
    is_ready_guild = .false.
    do i = 1, nready
      if (ready_guilds(i) == gid) then
        is_ready_guild = .true.
        return
      end if
    end do
  end function

  subroutine on_dispatch(d, t, dn)
    type(jdoc), intent(in) :: d
    character(*), intent(in) :: t
    integer, intent(in) :: dn
    integer :: c
    logical :: ok
    character(:), allocatable :: gid, uid
    select case (t)
    case ('READY')
      session_id = jstr(d, jget(d, dn, 'session_id'))
      resume_url = jstr(d, jget(d, dn, 'resume_gateway_url'))
      bot_user_id = jstr(d, jpath(d, dn, 'user.id'))
      bot_username = jstr(d, jpath(d, dn, 'user.username'))
      nready = jlen(d, jget(d, dn, 'guilds'))
      if (allocated(ready_guilds)) deallocate(ready_guilds)
      allocate(ready_guilds(max(1, nready)))
      c = jfirst(d, jget(d, dn, 'guilds'))
      nready = 0
      do while (c > 0)
        nready = nready + 1
        ready_guilds(nready) = jstr(d, jget(d, c, 'id'))
        c = jnext(d, c)
      end do
      ready = .true.
      call log_info('Logged in as ' // bot_username)
      call log_info('Serving ' // itoa(nready) // ' servers')
      call log_info('Startup complete in ' // i64toa(mono_ms() - startup_ms) // 'ms')
      call touch_health()
      next_health = mono_ms() + 15000
      if (.not. cfg_production) ok = ev_push(EV_REGISTER, 0, 0, '')
    case ('RESUMED')
      ready = .true.
      call log_info('Gateway session resumed')
    case ('GUILD_CREATE')
      call cache_guild_create(d, dn)
      gid = jstr(d, jget(d, dn, 'id'))
      if (.not. is_ready_guild(gid)) then
        call log_info('Joined guild: ' // jstr(d, jget(d, dn, 'name')) // ' (' // gid // ') ' // &
                      '— total now: ' // itoa(cache_guild_count()))
      end if
    case ('GUILD_UPDATE')
      call cache_guild_update(d, dn)
    case ('GUILD_DELETE')
      if (.not. jbool(d, jget(d, dn, 'unavailable'))) then
        gid = jstr(d, jget(d, dn, 'id'))
        call cache_guild_remove(gid)
        ok = ev_push(EV_GUILD_DELETE, 0, 0, gid)
      end if
    case ('CHANNEL_CREATE', 'CHANNEL_UPDATE')
      call cache_channel_upsert(d, dn)
    case ('CHANNEL_DELETE')
      call cache_channel_delete(jstr(d, jget(d, dn, 'guild_id')), jstr(d, jget(d, dn, 'id')))
    case ('GUILD_ROLE_CREATE', 'GUILD_ROLE_UPDATE')
      call cache_role_upsert(jstr(d, jget(d, dn, 'guild_id')), d, jget(d, dn, 'role'))
    case ('GUILD_ROLE_DELETE')
      call cache_role_delete(jstr(d, jget(d, dn, 'guild_id')), jstr(d, jget(d, dn, 'role_id')))
    case ('VOICE_STATE_UPDATE')
      gid = jstr(d, jget(d, dn, 'guild_id'))
      uid = jstr(d, jget(d, dn, 'user_id'))
      call cache_voice_state(gid, uid, jstr(d, jget(d, dn, 'channel_id')))
      if (uid == trim(bot_user_id)) &
        call voice_on_state(gid, jstr(d, jget(d, dn, 'channel_id')), jstr(d, jget(d, dn, 'session_id')))
    case ('VOICE_SERVER_UPDATE')
      call voice_on_server(jstr(d, jget(d, dn, 'guild_id')), jstr(d, jget(d, dn, 'token')), &
                           jstr(d, jget(d, dn, 'endpoint')))
    case ('INTERACTION_CREATE')
      if (.not. ev_push(EV_INTERACTION, 0, 0, jstr(d, jget(d, dn, 'guild_id')), jraw(d, dn))) &
        call log_warn('Event queue full, dropping interaction')
    end select
  end subroutine

  subroutine on_message(msg)
    character(*), intent(in) :: msg
    type(jdoc) :: d
    integer :: op, sn
    real :: r
    if (.not. jparse(d, msg)) then
      call log_warn('Gateway: unparseable message')
      return
    end if
    op = int(jint(d, jget(d, 1, 'op'), -1_int64))
    sn = jget(d, 1, 's')
    if (jkind(d, sn) == J_NUM) seq = jint(d, sn)
    select case (op)
    case (0)
      call on_dispatch(d, jstr(d, jget(d, 1, 't')), jget(d, 1, 'd'))
    case (1)
      call send_heartbeat()
    case (7)
      call log_info('Gateway requested reconnect')
      call reconnect(.true.)
    case (9)
      call log_warn('Gateway invalid session (resumable=' // jstr(d, jget(d, 1, 'd')) // ')')
      if (jbool(d, jget(d, 1, 'd'))) then
        call reconnect(.true.)
      else
        call random_number(r)
        call reconnect(.false.)
        next_connect = mono_ms() + 1000 + int(r * 4000)
      end if
    case (10)
      hello_seen = .true.
      hb_interval = int(jint(d, jpath(d, 1, 'd.heartbeat_interval'), 41250_int64))
      call random_number(r)
      next_hb = mono_ms() + int(r * hb_interval)
      acked = .true.
      if (want_resume) then
        call resume()
      else
        call identify()
      end if
      want_resume = .false.
    case (11)
      acked = .true.
    end select
  end subroutine

  subroutine on_closed()
    integer :: code
    code = gw%close_code
    call log_warn('Gateway closed (code ' // itoa(code) // ')')
    select case (code)
    case (4004, 4010, 4011, 4012, 4013, 4014)
      call log_error('Fatal gateway close code ' // itoa(code) // '; check token/intents. Exiting.')
      fatal_exit = .true.
      running = .false.
    case (4007, 4009)
      call reconnect(.false.)
    case default
      call reconnect(.true.)
    end select
  end subroutine

  subroutine gateway_service()
    character(:), allocatable :: msg
    integer :: kind, guard
    integer(int64) :: now
    now = mono_ms()
    if (.not. gw%open) then
      if (now >= next_connect .and. running .and. .not. shutting_down) call connect()
      return
    end if
    do guard = 1, 200
      kind = ws_recv(gw, msg)
      if (kind == WS_NONE) exit
      if (kind == WS_CLOSED) then
        call on_closed()
        return
      end if
      if (kind == WS_TEXT) call on_message(msg)
    end do
    if (hb_interval > 0 .and. now >= next_hb) then
      if (.not. acked) then
        call log_warn('Gateway heartbeat not acknowledged, reconnecting')
        call reconnect(.true.)
        return
      end if
      call send_heartbeat()
      next_hb = now + hb_interval
    end if
    if (ready) then
      do guard = 1, 10
        if (.not. gw_pop(msg)) exit
        call gsend(msg)
      end do
    end if
  end subroutine

  subroutine timers_service()
    integer(int64) :: now
    integer :: s, n, i
    logical :: ok
    character(:), allocatable :: payload
    character(16) :: labels(64)
    integer :: statuses(64)
    logical :: killed(64)

    now = mono_ms()
    call omp_set_lock(q_lock)
    do s = 1, MAXSLOTS
      associate (q => queues(s))
        if (.not. q%used) cycle
        if (q%idle_deadline > 0 .and. now >= q%idle_deadline) then
          q%idle_deadline = 0
          ok = ev_push(EV_IDLE_TIMEOUT, s, 0, q%guild_id)
        end if
        if (q%requeue_deadline > 0 .and. now >= q%requeue_deadline) then
          q%requeue_deadline = 0
          ok = ev_push(EV_REQUEUE_EXPIRE, s, 0, q%guild_id)
        end if
        ! the next song gets started PREFETCH_LEAD_MS before this one ends
        if (q%playing .and. .not. q%paused .and. q%gen > 0 .and. q%prefetch_gen /= q%gen .and. &
            q%nsongs > 1 .and. trim(q%loop) /= 'song' .and. q%song_duration > 0) then
          if (now_ms() - q%song_start - q%paused_total >= q%song_duration * 1000_int64 - PREFETCH_LEAD_MS) then
            q%prefetch_gen = q%gen
            ok = ev_push(EV_PREFETCH, s, q%gen, q%guild_id)
          end if
        end if
        if (q%next_progress > 0 .and. now >= q%next_progress) then
          q%next_progress = now + 5000
          if (q%playing) ok = ev_push(EV_PROGRESS, s, q%gen, q%guild_id)
        end if
      end associate
    end do
    call omp_unset_lock(q_lock)

    do i = 1, 8
      if (.not. search_due(now, payload)) exit
      ok = ev_push(EV_SEARCH_EXPIRE, 0, 0, '', payload)
    end do

    if (ready .and. now >= next_health) then
      call touch_health()
      next_health = now + 15000
    end if

    call child_reap_all(labels, statuses, killed, n)
    do i = 1, n
      if (trim(labels(i)) == 'yt-dlp' .or. trim(labels(i)) == 'ffmpeg') &
        call log_append_file(cfg_ytdlp_log, '[' // iso8601(now_ms()) // '] ' // trim(labels(i)) // ' exit | ' // &
                             exit_text(statuses(i)))
    end do
  contains
    function exit_text(st) result(t)
      integer, intent(in) :: st
      character(:), allocatable :: t
      if (iand(st, 127) == 0) then
        t = 'code=' // itoa(iand(ishft(st, -8), 255)) // ' signal=none'
      else if (iand(st, 127) == 9) then
        t = 'code=null signal=SIGKILL'
      else
        t = 'code=null signal=SIG' // itoa(iand(st, 127))
      end if
    end function
  end subroutine

  ! SIGINT/SIGTERM: delete every queue (workers edit the Now Playing cards
  ! and leave voice), give it a few seconds, then close the gateway.
  subroutine shutdown_service()
    integer :: s
    logical :: ok, busy
    character(:), allocatable :: payload_tmp
    if (signal_flag /= 0 .and. .not. shutting_down) then
      call log_info('Shutting down gracefully (' // merge('SIGTERM', 'SIGINT ', signal_flag == SIGTERM) // ')...')
      shutting_down = .true.
      shutdown_deadline = mono_ms() + 8000
      call omp_set_lock(q_lock)
      do s = 1, MAXSLOTS
        if (queues(s)%used) ok = ev_push(EV_DELETE_QUEUE, s, 0, queues(s)%guild_id)
      end do
      call omp_unset_lock(q_lock)
    end if
    if (.not. shutting_down) return
    busy = .false.
    do s = 1, MAXSLOTS
      if (queues(s)%used .or. voices(s)%state /= VS_IDLE) busy = .true.
    end do
    if (.not. busy .or. mono_ms() > shutdown_deadline) then
      do s = 1, MAXSLOTS
        if (voices(s)%state /= VS_IDLE) voices(s)%want_close = .true.
      end do
      call voice_service_all()
      do s = 1, 5                          ! let the voice-leave op 4s go out
        if (.not. gw_pop(payload_tmp)) exit
        call gsend(payload_tmp)
      end do
      call ws_close(gw, 1000)
      running = .false.
    end if
  end subroutine

  subroutine io_loop()
    type(pollfd_t) :: pfd(2 * MAXSLOTS + 2)
    integer :: n
    integer(c_int) :: r
    startup_ms = mono_ms()
    next_connect = 0
    do while (running)
      n = 0
      if (gw%open .and. gw%sock >= 0) then
        n = 1
        pfd(1)%fd = gw%sock
        pfd(1)%events = POLLIN
        pfd(1)%revents = 0
      end if
      call voice_poll_fds(pfd, n)
      if (n > 0) then
        r = c_poll(pfd, int(n, c_long), 20_c_int)
      else
        call sleep_ms(20)
      end if
      call gateway_service()
      call voice_service_all()
      call timers_service()
      call shutdown_service()
    end do
  end subroutine

end module gateway
