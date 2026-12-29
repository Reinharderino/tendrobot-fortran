! Shared runtime state and the thread model.
!
!   thread 0  (I/O)     main gateway, voice gateways (incl. DAVE/MLS), timers
!   thread 1  (audio)   every 20 ms: PCM -> Opus -> DAVE -> AEAD -> UDP
!   thread 2+ (workers) interactions, REST, yt-dlp; the slow, blocking work
!
! Each playing guild owns one fixed slot (queue + voice + audio). Fixed arrays
! keep OpenMP lock storage at stable addresses.
!
! Locks and their order (never take an earlier one while holding a later):
!   oplock(bucket)  serialises worker operations per guild (may be long)
!   q_lock          queue data (songs, flags, message ids, deadlines)
!   slot_lock(i)    voice/audio fields shared between I/O and audio threads
!   ev_lock, gw_lock, child_lock, search_lock   leaf locks
module state
  use iso_c_binding
  use iso_fortran_env, only: int64
  use omp_lib
  use strs
  use sys, only: sockaddr_in_t, c_waitpid, c_kill, WNOHANG, SIGKILL
  use net, only: wsconn
  use cache, only: SF
  use equalizer, only: eq_t, EQ_CLEAN
  use effects, only: fx_t
  implicit none
  private

  integer, parameter, public :: MAXSLOTS = 64, NOPLOCKS = 64

  ! ------------------------------------------------------------ queue data
  type, public :: song_t
    character(:), allocatable :: title, url, duration, thumbnail, channel, source
    character(:), allocatable :: req_id, req_username, req_tag, req_avatar
    integer(int64) :: requested_at = 0
    logical :: alt = .false.             ! already a stand-in for an upload that would not play
  end type

  type, public :: queue_t
    logical :: used = .false.
    character(SF) :: guild_id = '', text_channel = '', voice_channel = ''
    type(song_t), allocatable :: songs(:)
    integer :: nsongs = 0
    integer :: volume = 50
    integer :: eq = EQ_CLEAN             ! equalizer preset index (True Clean by default)
    integer :: fx = 0                    ! effects bitmask (effects module)
    logical :: playing = .false., paused = .false.
    character(5) :: loop = 'off'
    character(SF) :: np_msg = ''
    integer(int64) :: song_start = 0, paused_total = 0, last_pause = 0
    integer :: song_duration = 0
    logical :: has_last = .false.
    type(song_t) :: last_played
    integer(int64) :: idle_deadline = 0, requeue_deadline = 0, next_progress = 0
    character(SF) :: requeue_msg = ''
    character(:), allocatable :: render_sig
    integer :: gen = 0
    integer :: prefetch_gen = 0          ! playback whose next song was already prefetched
    character(:), allocatable :: card_token  ! interaction (on the card) that gets the next card edit
  end type

  ! ------------------------------------------------------------ voice
  integer, parameter, public :: VS_IDLE = 0, VS_WAIT = 1, VS_CONNECT = 2, VS_IDENTIFY = 3, &
    VS_DISCOVERY = 4, VS_SELECT = 5, VS_READY = 6, VS_RESUME = 7, VS_LOST = 8

  type, public :: voice_t
    integer :: state = VS_IDLE
    character(SF) :: guild_id = '', channel_id = ''
    character(:), allocatable :: session_id, token, endpoint
    logical :: have_state = .false., have_server = .false.
    logical :: want_close = .false., want_rejoin = .false.
    type(wsconn) :: ws
    integer :: hb_interval = 0
    integer(int64) :: next_hb = 0, last_ack = 0, deadline = 0, lost_since = 0
    integer :: seq_ack = -1, resume_tries = 0, missed_acks = 0
    ! UDP / transport
    integer :: udp_fd = -1
    type(sockaddr_in_t) :: addr
    integer(int64) :: ssrc = 0
    character(:), allocatable :: server_ip, modes
    integer :: server_port = 0, discovery_tries = 0
    integer(int64) :: discovery_next = 0
    integer(c_int8_t) :: secret(32) = 0
    integer :: mode = 0
    ! DAVE
    type(c_ptr) :: dave = c_null_ptr, encryptor = c_null_ptr, ratchet = c_null_ptr
    integer :: dave_version = 0, latest_prepared = 0
    integer :: tr_id(8) = -1, tr_ver(8) = 0
    ! RTP counters and speaking state (audio thread)
    integer :: rtp_seq = 0
    integer(int64) :: rtp_ts = 0, nonce = 0, next_keepalive = 0, keepalive_n = 0
    logical :: speaking_wanted = .false., speaking_sent = .false.
  end type

  ! ------------------------------------------------------------ audio
  integer, parameter, public :: AS_IDLE = 0, AS_PLAYING = 1, AS_ENDING = 2
  integer, parameter, public :: PRE_NONE = 0, PRE_BUSY = 1, PRE_READY = 2

  type, public :: audio_t
    integer :: state = AS_IDLE
    logical :: paused = .false., passthrough = .false., eof = .false.
    integer :: pcm_fd = -1, err_fd(2) = -1, pid(2) = 0
    integer :: volume = 100
    type(eq_t) :: eq
    type(fx_t) :: fx
    integer(c_int8_t), allocatable :: buf(:)
    integer :: nbuf = 0
    integer(int64) :: last_activity = 0
    integer :: silence_left = 0, padding_left = 0
    type(c_ptr) :: opus = c_null_ptr
    integer :: gen = 0
    integer :: ogg_packets = 0          ! packets seen (first two are headers)
    type(sbuf) :: ogg_partial           ! packet continued across pages
    ! next song started ahead of time (yt-dlp + ffmpeg up, first bytes read)
    integer :: pre_state = PRE_NONE
    logical :: pre_cancel = .false.
    character(:), allocatable :: pre_url
    integer :: pre_fd = -1, pre_err(2) = -1, pre_pid(2) = 0, pre_n = 0
    integer(c_int8_t), allocatable :: pre_first(:)
    integer(int64) :: pre_since = 0
  end type

  type(queue_t), public, target :: queues(MAXSLOTS)
  type(voice_t), public, target :: voices(MAXSLOTS)
  type(audio_t), public, target :: audios(MAXSLOTS)

  integer(omp_lock_kind), public :: q_lock, slot_lock(MAXSLOTS), oplock(NOPLOCKS)

  ! ------------------------------------------------------------ events
  integer, parameter, public :: EV_INTERACTION = 1, EV_REGISTER = 2, EV_IDLE = 3, EV_PROGRESS = 4, &
    EV_IDLE_TIMEOUT = 5, EV_REQUEUE_EXPIRE = 6, EV_SEARCH_EXPIRE = 7, EV_GUILD_DELETE = 8, &
    EV_VOICE_LOST = 9, EV_DELETE_QUEUE = 10, EV_PREFETCH = 11

  type, public :: event_t
    integer :: kind = 0, slot = 0, gen = 0
    character(SF) :: guild_id = ''
    character(:), allocatable :: payload
  end type

  type(event_t), allocatable :: evq(:)
  integer :: ev_head = 1, ev_count = 0
  integer(omp_lock_kind) :: ev_lock

  ! ------------------------------------------------------------ gateway out
  type :: strbox
    character(:), allocatable :: s
  end type
  type(strbox) :: gwq(256)
  integer :: gw_count = 0
  integer(omp_lock_kind) :: gw_lock

  ! ------------------------------------------------------------ children
  type :: child_t
    integer :: pid = 0
    logical :: exited = .false.
    integer :: status = 0
    character(16) :: label = ''
    logical :: killed = .false.
    logical :: owned = .true.          ! reaper leaves owned children alone
  end type
  type(child_t) :: children(4 * MAXSLOTS)
  integer(omp_lock_kind) :: child_lock

  ! ------------------------------------------------------------ search menus
  type :: search_t
    character(SF) :: user_id = ''
    character(:), allocatable :: token
    character(SF) :: msg_id = ''
    integer(int64) :: deadline = 0
  end type
  type(search_t) :: searches(128)
  integer(omp_lock_kind) :: search_lock

  ! ------------------------------------------------------------ globals
  character(SF), public :: bot_user_id = ''
  character(:), allocatable, public :: bot_username
  logical, public :: running = .true., shutting_down = .false., fatal_exit = .false.
  integer, public, volatile :: signal_flag = 0

  public :: state_init, oplock_for, ev_push, ev_pop, gw_push, gw_pop
  public :: child_register, child_check, child_kill, child_reap_all, child_label, child_release
  public :: search_set, search_clear, search_due
  public :: slot_of_guild, slot_alloc, song_copy

contains

  subroutine state_init()
    integer :: i
    call omp_init_lock(q_lock)
    call omp_init_lock(ev_lock)
    call omp_init_lock(gw_lock)
    call omp_init_lock(child_lock)
    call omp_init_lock(search_lock)
    do i = 1, MAXSLOTS
      call omp_init_lock(slot_lock(i))
    end do
    do i = 1, NOPLOCKS
      call omp_init_lock(oplock(i))
    end do
    allocate(evq(1024))
  end subroutine

  integer function oplock_for(gid)
    character(*), intent(in) :: gid
    integer :: i
    integer(int64) :: h
    h = 5381
    do i = 1, len_trim(gid)
      h = mod(h * 33 + iachar(gid(i:i)), 1000003_int64)
    end do
    oplock_for = int(mod(h, int(NOPLOCKS, int64))) + 1
  end function

  ! ---- events (bounded ring; drops with a false return when full)
  logical function ev_push(kind, slot, gen, guild_id, payload)
    integer, intent(in) :: kind, slot, gen
    character(*), intent(in) :: guild_id
    character(*), intent(in), optional :: payload
    integer :: k
    call omp_set_lock(ev_lock)
    ev_push = ev_count < size(evq)
    if (ev_push) then
      k = mod(ev_head - 1 + ev_count, size(evq)) + 1
      evq(k)%kind = kind
      evq(k)%slot = slot
      evq(k)%gen = gen
      evq(k)%guild_id = guild_id
      if (present(payload)) then
        evq(k)%payload = payload
      else
        evq(k)%payload = ''
      end if
      ev_count = ev_count + 1
    end if
    call omp_unset_lock(ev_lock)
  end function

  logical function ev_pop(e)
    type(event_t), intent(out) :: e
    call omp_set_lock(ev_lock)
    ev_pop = ev_count > 0
    if (ev_pop) then
      e = evq(ev_head)
      evq(ev_head)%payload = ''
      ev_head = mod(ev_head, size(evq)) + 1
      ev_count = ev_count - 1
    end if
    call omp_unset_lock(ev_lock)
  end function

  ! ---- gateway outbound messages (sent by the I/O thread)
  subroutine gw_push(msg)
    character(*), intent(in) :: msg
    call omp_set_lock(gw_lock)
    if (gw_count < size(gwq)) then
      gw_count = gw_count + 1
      gwq(gw_count)%s = msg
    end if
    call omp_unset_lock(gw_lock)
  end subroutine

  logical function gw_pop(msg)
    character(:), allocatable, intent(out) :: msg
    integer :: i
    call omp_set_lock(gw_lock)
    gw_pop = gw_count > 0
    if (gw_pop) then
      msg = gwq(1)%s
      do i = 1, gw_count - 1
        call move_alloc(gwq(i+1)%s, gwq(i)%s)
      end do
      gw_count = gw_count - 1
    else
      msg = ''
    end if
    call omp_unset_lock(gw_lock)
  end function

  ! ---- child process registry: the only place that calls waitpid
  subroutine child_register(pid, label)
    integer, intent(in) :: pid
    character(*), intent(in) :: label
    integer :: i
    call omp_set_lock(child_lock)
    do i = 1, size(children)
      if (children(i)%pid == 0) then
        children(i) = child_t(pid=pid, label=label)
        exit
      end if
    end do
    call omp_unset_lock(child_lock)
  end subroutine

  function child_label(pid) result(l)
    integer, intent(in) :: pid
    character(:), allocatable :: l
    integer :: i
    l = 'process'
    call omp_set_lock(child_lock)
    do i = 1, size(children)
      if (children(i)%pid == pid) l = trim(children(i)%label)
    end do
    call omp_unset_lock(child_lock)
  end function

  ! exited=.true. once the child has terminated (status = raw wait status).
  ! Unknown pids report as exited.
  subroutine child_check(pid, exited, status)
    integer, intent(in) :: pid
    logical, intent(out) :: exited
    integer, intent(out) :: status
    integer :: i
    integer(c_int) :: st, r
    exited = .true.
    status = 0
    if (pid <= 0) return
    call omp_set_lock(child_lock)
    do i = 1, size(children)
      if (children(i)%pid /= pid) cycle
      if (.not. children(i)%exited) then
        r = c_waitpid(int(pid, c_int), st, WNOHANG)
        if (r == pid .or. r < 0) then
          children(i)%exited = .true.
          children(i)%status = st
        end if
      end if
      exited = children(i)%exited
      status = children(i)%status
      exit
    end do
    call omp_unset_lock(child_lock)
  end subroutine

  subroutine child_kill(pid)
    integer, intent(in) :: pid
    integer :: i
    integer(c_int) :: r
    if (pid <= 0) return
    call omp_set_lock(child_lock)
    do i = 1, size(children)
      if (children(i)%pid == pid .and. .not. children(i)%exited) then
        r = c_kill(int(pid, c_int), SIGKILL)
        children(i)%killed = .true.
      end if
    end do
    call omp_unset_lock(child_lock)
  end subroutine

  ! The owner no longer needs the exit status; the reaper may collect it.
  subroutine child_release(pid)
    integer, intent(in) :: pid
    integer :: i
    if (pid <= 0) return
    call omp_set_lock(child_lock)
    do i = 1, size(children)
      if (children(i)%pid == pid) children(i)%owned = .false.
    end do
    call omp_unset_lock(child_lock)
  end subroutine

  ! Reap released children that have finished, returning (label, status)
  ! so the caller can log them.
  subroutine child_reap_all(labels, statuses, killed, n)
    character(16), intent(out) :: labels(:)
    integer, intent(out) :: statuses(:)
    logical, intent(out) :: killed(:)
    integer, intent(out) :: n
    integer :: i
    integer(c_int) :: st, r
    n = 0
    call omp_set_lock(child_lock)
    do i = 1, size(children)
      if (children(i)%pid == 0 .or. children(i)%owned) cycle
      if (.not. children(i)%exited) then
        r = c_waitpid(int(children(i)%pid, c_int), st, WNOHANG)
        if (r == children(i)%pid .or. r < 0) then
          children(i)%exited = .true.
          children(i)%status = st
        end if
      end if
      if (children(i)%exited) then
        if (n < size(labels)) then
          n = n + 1
          labels(n) = children(i)%label
          statuses(n) = children(i)%status
          killed(n) = children(i)%killed
        end if
        children(i) = child_t()
      end if
    end do
    call omp_unset_lock(child_lock)
  end subroutine

  ! ---- ephemeral search pickers (60 s expiry)
  subroutine search_set(user_id, token, msg_id, deadline)
    character(*), intent(in) :: user_id, token, msg_id
    integer(int64), intent(in) :: deadline
    integer :: i, k
    call omp_set_lock(search_lock)
    k = 0
    do i = 1, size(searches)
      if (searches(i)%user_id == user_id) k = i
    end do
    if (k == 0) then
      do i = 1, size(searches)
        if (searches(i)%deadline == 0) then
          k = i
          exit
        end if
      end do
    end if
    if (k > 0) then
      searches(k)%user_id = user_id
      searches(k)%token = token
      searches(k)%msg_id = msg_id
      searches(k)%deadline = deadline
    end if
    call omp_unset_lock(search_lock)
  end subroutine

  subroutine search_clear(user_id)
    character(*), intent(in) :: user_id
    integer :: i
    call omp_set_lock(search_lock)
    do i = 1, size(searches)
      if (searches(i)%user_id == user_id) searches(i) = search_t()
    end do
    call omp_unset_lock(search_lock)
  end subroutine

  ! Pop one expired picker: payload "token|message_id".
  logical function search_due(now, payload)
    integer(int64), intent(in) :: now
    character(:), allocatable, intent(out) :: payload
    integer :: i
    search_due = .false.
    payload = ''
    call omp_set_lock(search_lock)
    do i = 1, size(searches)
      if (searches(i)%deadline > 0 .and. searches(i)%deadline <= now) then
        payload = searches(i)%token // '|' // trim(searches(i)%msg_id)
        searches(i) = search_t()
        search_due = .true.
        exit
      end if
    end do
    call omp_unset_lock(search_lock)
  end function

  ! ---- slots (call with q_lock held)
  integer function slot_of_guild(gid)
    character(*), intent(in) :: gid
    integer :: i
    slot_of_guild = 0
    do i = 1, MAXSLOTS
      if (queues(i)%used .and. queues(i)%guild_id == gid) then
        slot_of_guild = i
        return
      end if
    end do
  end function

  ! A slot is free when its queue is unused and the I/O thread has finished
  ! tearing down the previous voice connection.
  integer function slot_alloc()
    integer :: i
    slot_alloc = 0
    do i = 1, MAXSLOTS
      if (.not. queues(i)%used .and. voices(i)%state == VS_IDLE .and. .not. voices(i)%want_close) then
        slot_alloc = i
        return
      end if
    end do
  end function

  subroutine song_copy(a, b)
    type(song_t), intent(in) :: a
    type(song_t), intent(out) :: b
    b = a
  end subroutine

end module state
