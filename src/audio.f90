! Audio: the 20 ms sender loop (thread 1) and the playback controls used by
! workers (start/stop/pause/resume/volume/eq). Raw mode reads s16le stereo PCM
! from ffmpeg, equalizes it and encodes Opus; passthrough mode demuxes Ogg Opus packets
! (ffmpeg -c:a copy) and sends them as they are.
module audio
  use iso_c_binding
  use iso_fortran_env, only: int64, real64
  use omp_lib
  use sys
  use strs
  use libs
  use logx
  use timeutil
  use config
  use voicecrypto, only: transport_encrypt
  use state
  use procs
  use equalizer, only: eq_set, eq_process, eq_softclip
  use effects, only: fx_set, fx_process
  implicit none
  private

  integer, parameter :: FRAME_BYTES = 3840            ! 960 samples * 2 ch * 2 bytes
  integer, parameter :: BUF_BYTES = 262144
  integer(c_int8_t), parameter :: SILENCE(3) = [-8_c_int8_t, -1_c_int8_t, -2_c_int8_t]   ! F8 FF FE

  ! Ogg packet FIFO per slot, touched only by the audio thread.
  type :: pkt_fifo
    type(sbuf) :: p(64)
    integer :: head = 1, n = 0, gen = -1
  end type
  type(pkt_fifo), save :: fifo(MAXSLOTS)

  public :: audio_loop, audio_start, audio_stop, audio_pause, audio_resume, audio_set_volume
  public :: audio_set_eq, audio_set_fx, audio_is_playing, audio_prefetch, audio_drop_prefetch, stream_gone

contains

  ! ================================================================ workers

  logical function audio_is_playing(s)
    integer, intent(in) :: s
    call omp_set_lock(slot_lock(s))
    audio_is_playing = audios(s)%state == AS_PLAYING
    call omp_unset_lock(slot_lock(s))
  end function

  subroutine ytdlp_args(url, fmt, a)
    character(*), intent(in) :: url, fmt
    type(argv_t), allocatable, intent(out) :: a(:)
    integer :: n
    allocate(a(16))
    a(1)%s = cfg_ytdlp_path; a(2)%s = url
    a(3)%s = '-f'; a(4)%s = fmt
    a(5)%s = '-o'; a(6)%s = '-'
    a(7)%s = '--buffer-size'; a(8)%s = cfg_buffer_size
    a(9)%s = '--no-warnings'; a(10)%s = '--no-playlist'
    n = 10
    if (len(cfg_user_agent) > 0) then
      a(n+1)%s = '--user-agent'; a(n+2)%s = cfg_user_agent
      n = n + 2
    end if
    if (len(cfg_cookies) > 0) then
      a(n+1)%s = '--cookies'; a(n+2)%s = cfg_cookies
      n = n + 2
    end if
    a = a(1:n)
  end subroutine

  subroutine ffmpeg_args(duration_s, passthrough, a)
    integer, intent(in) :: duration_s
    logical, intent(in) :: passthrough
    type(argv_t), allocatable, intent(out) :: a(:)
    integer :: n
    allocate(a(32))
    a(1)%s = 'ffmpeg'
    a(2)%s = '-i'; a(3)%s = 'pipe:0'
    a(4)%s = '-analyzeduration'; a(5)%s = '200000'
    a(6)%s = '-probesize'; a(7)%s = '64k'
    a(8)%s = '-fflags'; a(9)%s = '+discardcorrupt'
    a(10)%s = '-loglevel'; a(11)%s = '0'
    n = 11
    if (passthrough) then
      a(n+1)%s = '-vn'; a(n+2)%s = '-c:a'; a(n+3)%s = 'copy'
      a(n+4)%s = '-f'; a(n+5)%s = 'ogg'; a(n+6)%s = 'pipe:1'
      n = n + 6
    else
      if (cfg_trim_to_duration .and. duration_s > 0) then
        a(n+1)%s = '-t'; a(n+2)%s = itoa(duration_s)
        n = n + 2
      end if
      if (cfg_trim_silence) then
        a(n+1)%s = '-af'; a(n+2)%s = cfg_silence_filter
        n = n + 2
      end if
      a(n+1)%s = '-thread_queue_size'; a(n+2)%s = '4096'
      a(n+3)%s = '-f'; a(n+4)%s = 's16le'
      a(n+5)%s = '-ar'; a(n+6)%s = '48000'
      a(n+7)%s = '-ac'; a(n+8)%s = '2'
      a(n+9)%s = 'pipe:1'
      n = n + 9
    end if
    a = a(1:n)
  end subroutine

  subroutine audio_log(prefix, line)
    character(*), intent(in) :: prefix, line
    call log_append_file(cfg_ytdlp_log, '[' // iso8601(now_ms()) // '] ' // prefix // ' ' // line)
  end subroutine

  subroutine close_fd(fd)
    integer, intent(inout) :: fd
    integer(c_int) :: r
    if (fd >= 0) r = c_close(int(fd, c_int))
    fd = -1
  end subroutine

  subroutine kill_pipeline(pids, pcm_fd, err_fd)
    integer, intent(inout) :: pids(2), pcm_fd, err_fd(2)
    integer :: i
    do i = 1, 2
      if (pids(i) > 0) then
        call child_kill(pids(i))
        call child_release(pids(i))
      end if
      pids(i) = 0
    end do
    call close_fd(pcm_fd)
    call close_fd(err_fd(1))
    call close_fd(err_fd(2))
  end subroutine

  ! StreamManager.startStream: spawn, wait until the first bytes arrive (or a
  ! process dies / timeout), retry with exponential backoff + jitter. The
  ! startup timeout counts time without progress: every line yt-dlp or ffmpeg
  ! prints renews it, up to three timeouts in total per attempt.
  logical function open_stream(url, duration_s, pcm_fd, err_fd, pids, first, n, errmsg)
    character(*), intent(in) :: url
    integer, intent(in) :: duration_s
    integer, intent(out) :: pcm_fd, err_fd(2), pids(2), n
    integer(c_int8_t), allocatable, target, intent(out) :: first(:)
    character(:), allocatable, intent(out) :: errmsg
    type(argv_t), allocatable :: ya(:), fa(:)
    integer :: attempt, delay, st, i
    integer(c_intptr_t) :: nr
    type(pollfd_t) :: pfd(1)
    integer(int64) :: deadline, hard
    logical :: ready, exited, got
    integer(c_int) :: pr
    character(:), allocatable :: fmt, ytdlp_err
    real :: rnd

    open_stream = .false.
    n = 0
    errmsg = ''
    if (cfg_opus_passthrough) then
      fmt = 'bestaudio[acodec=opus]/bestaudio[ext=webm]/bestaudio'
    else
      fmt = 'bestaudio[ext=m4a]/bestaudio/best'
    end if
    call ytdlp_args(url, fmt, ya)
    call ffmpeg_args(duration_s, cfg_opus_passthrough, fa)
    call audio_log('yt-dlp spawn |', 'path=' // cfg_ytdlp_path // ' url=' // url)
    if (len(cfg_cookies) > 0) call audio_log('yt-dlp cookies |', 'path=' // cfg_cookies)
    if (len(cfg_user_agent) > 0) call audio_log('yt-dlp user-agent |', cfg_user_agent)
    allocate(first(BUF_BYTES))

    attempt = 0
    do
      ready = .false.
      nr = 0
      ytdlp_err = ''
      if (.not. start_pipeline(ya, fa, pcm_fd, err_fd, pids)) then
        errmsg = 'failed to spawn yt-dlp/ffmpeg'
      else
        deadline = mono_ms() + cfg_startup_timeout_ms
        hard = mono_ms() + 3_int64 * cfg_startup_timeout_ms
        errmsg = 'Stream startup timeout: no progress for ' // itoa(cfg_startup_timeout_ms) // 'ms'
        do while (mono_ms() < deadline)
          pfd(1)%fd = pcm_fd
          pfd(1)%events = POLLIN
          pfd(1)%revents = 0
          pr = c_poll(pfd, 1_c_long, 100_c_int)
          call drain_stderr(err_fd, got, ytdlp_err)
          if (got) deadline = min(hard, max(deadline, mono_ms() + cfg_startup_timeout_ms))
          if (deadline == hard) errmsg = 'Stream startup timeout after ' // itoa(3 * cfg_startup_timeout_ms) // 'ms'
          if (pr > 0) then
            nr = c_read(int(pcm_fd, c_int), c_loc(first), int(BUF_BYTES, c_size_t))
            if (nr > 0) then
              ready = .true.
              exit
            end if
            if (nr == 0) then       ! EOF before any data: someone died
              call sleep_ms(50)
              errmsg = died_text(pids)
              exit
            end if
          end if
          do i = 1, 2
            call child_check(pids(i), exited, st)
            if (exited .and. .not. ready) then
              errmsg = merge('yt-dlp', 'ffmpeg', i == 1) // ' exited before stream ready (' // &
                       wait_status_text(st) // ')'
              deadline = 0
            end if
          end do
        end do
      end if
      if (ready) exit
      call drain_stderr(err_fd, errline=ytdlp_err)
      if (len(ytdlp_err) > 0) errmsg = ytdlp_err          ! the reason beats "exited (code=1)"
      call audio_log('stream retry |', 'attempt=' // itoa(attempt + 1) // ' error=' // errmsg)
      call kill_pipeline(pids, pcm_fd, err_fd)
      if (attempt >= cfg_max_retries .or. stream_gone(errmsg)) return
      call random_number(rnd)
      delay = cfg_retry_base_ms * 2**attempt + int(rnd * 250)
      call sleep_ms(delay)
      attempt = attempt + 1
    end do
    n = int(nr)
    open_stream = .true.
  contains
    function died_text(p) result(t)
      integer, intent(in) :: p(2)
      character(:), allocatable :: t
      integer :: k, stt
      logical :: ex
      t = 'ffmpeg exited before stream ready (code=null signal=none)'
      do k = 1, 2
        call child_check(p(k), ex, stt)
        if (ex) then
          t = merge('yt-dlp', 'ffmpeg', k == 1) // ' exited before stream ready (' // wait_status_text(stt) // ')'
          return
        end if
      end do
    end function
  end function

  ! yt-dlp errors that no retry fixes: the video itself is not playable here.
  logical function stream_gone(err)
    character(*), intent(in) :: err
    character(:), allocatable :: e
    e = lower(err)
    stream_gone = index(e, 'video unavailable') > 0 .or. index(e, 'is not available') > 0 .or. &
      index(e, 'private video') > 0 .or. index(e, 'has been removed') > 0 .or. &
      index(e, 'copyright') > 0 .or. index(e, 'in your country') > 0 .or. &
      index(e, 'members-only') > 0 .or. index(e, 'confirm your age') > 0
  end function

  ! Start the next song ahead of time so it begins without a gap. Runs on a
  ! worker outside the guild lock; the pipeline then waits, blocked on its
  ! full pipe, until audio_start takes it.
  subroutine audio_prefetch(s, url, duration_s, err)
    integer, intent(in) :: s, duration_s
    character(*), intent(in) :: url
    character(:), allocatable, intent(out) :: err
    integer :: pcm_fd, err_fd(2), pids(2), n
    integer(c_int8_t), allocatable :: first(:)
    logical :: busy, ok
    err = ''
    call omp_set_lock(slot_lock(s))
    associate (a => audios(s))
      busy = a%pre_state == PRE_BUSY
      if (a%pre_state == PRE_READY) busy = a%pre_url == url
      if (.not. busy) then
        if (a%pre_state == PRE_READY) call kill_pipeline(a%pre_pid, a%pre_fd, a%pre_err)
        a%pre_state = PRE_BUSY
        a%pre_url = url
        a%pre_cancel = .false.
      end if
    end associate
    call omp_unset_lock(slot_lock(s))
    if (busy) return
    call audio_log('prefetch |', 'url=' // url)
    ok = open_stream(url, duration_s, pcm_fd, err_fd, pids, first, n, err)
    call omp_set_lock(slot_lock(s))
    associate (a => audios(s))
      if (ok .and. .not. a%pre_cancel) then
        a%pre_fd = pcm_fd; a%pre_err = err_fd; a%pre_pid = pids; a%pre_n = n
        call move_alloc(first, a%pre_first)
        a%pre_since = mono_ms()
        a%pre_state = PRE_READY
      else
        if (ok) call kill_pipeline(pids, pcm_fd, err_fd)
        a%pre_state = PRE_NONE
      end if
    end associate
    call omp_unset_lock(slot_lock(s))
    if (.not. ok) call audio_log('prefetch failed |', err)
  end subroutine

  ! Throw away a prefetched pipeline (queue gone or stopped).
  subroutine audio_drop_prefetch(s)
    integer, intent(in) :: s
    call omp_set_lock(slot_lock(s))
    associate (a => audios(s))
      if (a%pre_state == PRE_READY) then
        call kill_pipeline(a%pre_pid, a%pre_fd, a%pre_err)
        a%pre_state = PRE_NONE
      else if (a%pre_state == PRE_BUSY) then
        a%pre_cancel = .true.
      end if
    end associate
    call omp_unset_lock(slot_lock(s))
  end subroutine

  ! Hand over the prefetched pipeline when it is for this url and still alive.
  ! A prefetch of this url still starting is waited for instead of racing it.
  logical function take_prefetch(s, url, pcm_fd, err_fd, pids, first, n) result(got)
    integer, intent(in) :: s
    character(*), intent(in) :: url
    integer, intent(out) :: pcm_fd, err_fd(2), pids(2), n
    integer(c_int8_t), allocatable, intent(out) :: first(:)
    integer(int64), parameter :: MAX_AGE = 120000
    integer(int64) :: until
    logical :: wait, ex1, ex2
    integer :: st
    got = .false.
    until = mono_ms() + 3_int64 * cfg_startup_timeout_ms + 5000
    do
      call omp_set_lock(slot_lock(s))
      associate (a => audios(s))
        wait = .false.
        if (a%pre_state == PRE_BUSY) then
          wait = a%pre_url == url .and. .not. a%pre_cancel .and. mono_ms() < until
          if (.not. wait) a%pre_cancel = .true.
        else if (a%pre_state == PRE_READY) then
          call child_check(a%pre_pid(1), ex1, st)
          call child_check(a%pre_pid(2), ex2, st)
          if (a%pre_url == url .and. mono_ms() - a%pre_since < MAX_AGE .and. .not. (ex1 .or. ex2)) then
            pcm_fd = a%pre_fd; err_fd = a%pre_err; pids = a%pre_pid; n = a%pre_n
            call move_alloc(a%pre_first, first)
            a%pre_fd = -1; a%pre_err = -1; a%pre_pid = 0
            got = .true.
          else
            call kill_pipeline(a%pre_pid, a%pre_fd, a%pre_err)
          end if
          a%pre_state = PRE_NONE
        end if
      end associate
      call omp_unset_lock(slot_lock(s))
      if (.not. wait) exit
      call sleep_ms(100)
    end do
    if (got) call audio_log('prefetch hit |', 'url=' // url)
  end function

  ! Start playing url on slot s, from the prefetched pipeline when there is one.
  ! On success the slot starts playing and the new generation is returned.
  logical function audio_start(s, url, duration_s, volume, eq, fx, gen, errmsg)
    integer, intent(in) :: s, duration_s, volume, eq, fx
    character(*), intent(in) :: url
    integer, intent(out) :: gen
    character(:), allocatable, intent(out) :: errmsg
    integer :: pcm_fd, err_fd(2), pids(2), n
    integer(c_int8_t), allocatable :: first(:)

    audio_start = .false.
    gen = 0
    errmsg = ''
    if (.not. take_prefetch(s, url, pcm_fd, err_fd, pids, first, n)) then
      if (.not. open_stream(url, duration_s, pcm_fd, err_fd, pids, first, n, errmsg)) return
    end if

    call omp_set_lock(slot_lock(s))
    associate (a => audios(s))
      call kill_pipeline(a%pid, a%pcm_fd, a%err_fd)
      if (.not. allocated(a%buf)) allocate(a%buf(BUF_BYTES * 2))
      a%buf(1:n) = first(1:n)
      a%nbuf = int(n)
      a%pcm_fd = pcm_fd
      a%err_fd = err_fd
      a%pid = pids
      a%eof = .false.
      a%paused = .false.
      a%passthrough = cfg_opus_passthrough
      a%volume = volume
      call eq_set(a%eq, eq)
      call fx_set(a%fx, fx)
      a%last_activity = mono_ms()
      a%padding_left = cfg_silence_padding
      a%silence_left = 0
      a%ogg_packets = 0
      call a%ogg_partial%clear()
      a%gen = a%gen + 1
      a%state = AS_PLAYING
      gen = a%gen
    end associate
    call omp_unset_lock(slot_lock(s))
    audio_start = .true.
  end function

  ! cleanupProcesses (+ optional player.stop(): emits Idle once if playing).
  subroutine audio_stop(s, emit_idle)
    integer, intent(in) :: s
    logical, intent(in) :: emit_idle
    logical :: ok, was_playing
    integer :: g
    call omp_set_lock(slot_lock(s))
    associate (a => audios(s))
      was_playing = a%state == AS_PLAYING
      call drain_stderr(a%err_fd)
      call kill_pipeline(a%pid, a%pcm_fd, a%err_fd)
      a%nbuf = 0
      if (a%state /= AS_IDLE) a%silence_left = 5
      a%state = AS_IDLE
      a%paused = .false.
      g = a%gen
    end associate
    call omp_unset_lock(slot_lock(s))
    if (emit_idle .and. was_playing) ok = ev_push(EV_IDLE, s, g, queues(s)%guild_id)
  end subroutine

  logical function audio_pause(s)
    integer, intent(in) :: s
    call omp_set_lock(slot_lock(s))
    associate (a => audios(s))
      audio_pause = a%state == AS_PLAYING .and. .not. a%paused
      if (audio_pause) then
        a%paused = .true.
        a%silence_left = 5
      end if
    end associate
    call omp_unset_lock(slot_lock(s))
  end function

  logical function audio_resume(s)
    integer, intent(in) :: s
    call omp_set_lock(slot_lock(s))
    associate (a => audios(s))
      audio_resume = a%state == AS_PLAYING .and. a%paused
      if (audio_resume) then
        a%paused = .false.
        a%last_activity = mono_ms()
      end if
    end associate
    call omp_unset_lock(slot_lock(s))
  end function

  subroutine audio_set_volume(s, vol)
    integer, intent(in) :: s, vol
    call omp_set_lock(slot_lock(s))
    audios(s)%volume = vol
    call omp_unset_lock(slot_lock(s))
  end subroutine

  subroutine audio_set_eq(s, preset)
    integer, intent(in) :: s, preset
    call omp_set_lock(slot_lock(s))
    call eq_set(audios(s)%eq, preset)
    call omp_unset_lock(slot_lock(s))
  end subroutine

  subroutine audio_set_fx(s, mask)
    integer, intent(in) :: s, mask
    call omp_set_lock(slot_lock(s))
    call fx_set(audios(s)%fx, mask)
    call omp_unset_lock(slot_lock(s))
  end subroutine

  ! ================================================================ thread 1

  ! Log whatever yt-dlp / ffmpeg printed; got tells whether there was any and
  ! errline keeps the last "ERROR: ..." line yt-dlp printed.
  subroutine drain_stderr(err_fd, got, errline)
    integer, intent(inout) :: err_fd(2)
    logical, intent(out), optional :: got
    character(:), allocatable, intent(inout), optional :: errline
    integer(c_int8_t), target :: chunk(8192)
    integer(c_intptr_t) :: n
    integer :: i, guard
    character(:), allocatable :: t
    if (present(got)) got = .false.
    do i = 1, 2
      do guard = 1, 16
        if (err_fd(i) < 0) exit
        n = c_read(int(err_fd(i), c_int), c_loc(chunk), int(size(chunk), c_size_t))
        if (n > 0) then
          if (present(got)) got = .true.
          t = bytes_to_str(chunk, int(n))
          call audio_log(merge('yt-dlp stderr |', 'ffmpeg stderr |', i == 1), trim_right_ws(t))
          if (present(errline) .and. i == 1 .and. index(t, 'ERROR:') > 0) then
            errline = t(index(t, 'ERROR:', back=.true.):)
            if (index(errline, achar(10)) > 0) errline = errline(1:index(errline, achar(10)) - 1)
            errline = trim_right_ws(errline)
          end if
        else if (n == 0) then
          call close_fd(err_fd(i))
        else
          exit
        end if
      end do
    end do
  contains
    function trim_right_ws(x) result(y)
      character(*), intent(in) :: x
      character(:), allocatable :: y
      integer :: k
      k = len(x)
      do while (k > 0)
        if (index(' ' // achar(9) // achar(10) // achar(13), x(k:k)) == 0) exit
        k = k - 1
      end do
      y = x(1:k)
    end function
  end subroutine

  subroutine fill_buffer(a)
    type(audio_t), intent(inout), target :: a
    integer(c_intptr_t) :: n
    integer :: guard
    if (a%pcm_fd < 0 .or. a%eof) return
    do guard = 1, 8
      if (a%nbuf >= size(a%buf) - 65536) exit
      n = c_read(int(a%pcm_fd, c_int), c_loc(a%buf(a%nbuf + 1)), int(size(a%buf) - a%nbuf, c_size_t))
      if (n > 0) then
        a%nbuf = a%nbuf + int(n)
        a%last_activity = mono_ms()
      else if (n == 0) then
        a%eof = .true.
        exit
      else
        exit
      end if
    end do
  end subroutine

  subroutine drop_front(a, k)
    type(audio_t), intent(inout) :: a
    integer, intent(in) :: k
    if (k >= a%nbuf) then
      a%nbuf = 0
    else
      a%buf(1:a%nbuf - k) = a%buf(k + 1:a%nbuf)
      a%nbuf = a%nbuf - k
    end if
  end subroutine

  ! Parse complete Ogg pages from the buffer into the slot's packet FIFO.
  subroutine ogg_parse(s, a)
    integer, intent(in) :: s
    type(audio_t), intent(inout) :: a
    integer :: nseg, body, i, off, lace, k, p
    do
      if (fifo(s)%n >= 48) return
      if (a%nbuf < 27) return
      if (bytes_to_str(a%buf(1:4), 4) /= 'OggS') then
        ! resync to the next capture pattern
        p = index(bytes_to_str(a%buf(2:a%nbuf), a%nbuf - 1), 'OggS')
        if (p == 0) then
          call drop_front(a, max(0, a%nbuf - 3))
          return
        end if
        call drop_front(a, p)
        cycle
      end if
      nseg = iand(int(a%buf(27)), 255)
      if (a%nbuf < 27 + nseg) return
      body = 0
      do i = 1, nseg
        body = body + iand(int(a%buf(27 + i)), 255)
      end do
      if (a%nbuf < 27 + nseg + body) return
      off = 27 + nseg
      do i = 1, nseg
        lace = iand(int(a%buf(27 + i)), 255)
        call a%ogg_partial%add_bytes(a%buf(off + 1:off + lace), lace)
        off = off + lace
        if (lace < 255) then
          a%ogg_packets = a%ogg_packets + 1
          if (a%ogg_packets > 2 .and. a%ogg_partial%n > 0) then   ! skip OpusHead/OpusTags
            k = mod(fifo(s)%head - 1 + fifo(s)%n, size(fifo(s)%p)) + 1
            fifo(s)%p(k) = a%ogg_partial
            fifo(s)%n = fifo(s)%n + 1
          end if
          call a%ogg_partial%clear()
        end if
      end do
      call drop_front(a, 27 + nseg + body)
    end do
  end subroutine

  ! Build RTP packet, DAVE-encrypt the Opus frame, AEAD-encrypt, send.
  ! Called with slot_lock held and the voice connection ready.
  subroutine send_frame(v, opus, n)
    type(voice_t), intent(inout) :: v
    integer(c_int8_t), intent(in), target :: opus(*)
    integer, intent(in) :: n
    integer(c_int8_t), target :: hdr(12), enc(4096), pkt(4200)
    integer(c_size_t) :: written
    integer(c_int) :: rc
    integer(c_intptr_t) :: r
    integer :: plen
    logical :: ok
    hdr(1) = int(-128, c_int8_t)          ! 0x80: RTP v2
    hdr(2) = 120_c_int8_t                 ! 0x78: payload type 120
    call put_be(hdr, 3, int(v%rtp_seq, int64), 2)
    call put_be(hdr, 5, v%rtp_ts, 4)
    call put_be(hdr, 9, v%ssrc, 4)
    rc = daveEncryptorEncrypt(v%encryptor, DAVE_MEDIA_TYPE_AUDIO, int(v%ssrc, c_int32_t), c_loc(opus), &
                              int(n, c_size_t), c_loc(enc), int(size(enc), c_size_t), written)
    if (rc /= DAVE_ENCRYPTOR_RESULT_CODE_SUCCESS) return
    ok = transport_encrypt(v%mode, v%secret, v%nonce, hdr, 12, enc, int(written), pkt, plen)
    if (.not. ok) return
    r = c_sendto(int(v%udp_fd, c_int), c_loc(pkt), int(plen, c_size_t), 0_c_int, v%addr, 16_c_int)
    v%rtp_seq = mod(v%rtp_seq + 1, 65536)
    v%rtp_ts = iand(v%rtp_ts + 960, 4294967295_int64)
    v%nonce = iand(v%nonce + 1, 4294967295_int64)
  end subroutine

  subroutine put_be(b, off, val, nbytes)
    integer(c_int8_t), intent(inout) :: b(:)
    integer, intent(in) :: off, nbytes
    integer(int64), intent(in) :: val
    integer :: i, x
    do i = 0, nbytes - 1
      x = int(iand(ishft(val, -8 * (nbytes - 1 - i)), 255_int64))
      b(off + i) = int(x - merge(256, 0, x > 127), c_int8_t)
    end do
  end subroutine

  subroutine keepalive(v, now)
    type(voice_t), intent(inout) :: v
    integer(int64), intent(in) :: now
    integer(c_int8_t), target :: k(8)
    integer(c_intptr_t) :: r
    integer :: i, x
    if (now < v%next_keepalive) return
    v%next_keepalive = now + 5000
    k = 0
    do i = 1, 4
      x = int(iand(ishft(v%keepalive_n, -8 * (i - 1)), 255_int64))
      k(i) = int(x - merge(256, 0, x > 127), c_int8_t)
    end do
    v%keepalive_n = iand(v%keepalive_n + 1, 4294967295_int64)
    r = c_sendto(int(v%udp_fd, c_int), c_loc(k), 8_c_size_t, 0_c_int, v%addr, 16_c_int)
  end subroutine

  ! Encode one 20 ms PCM frame from the front of the buffer.
  subroutine encode_pcm(a, out, nout)
    type(audio_t), intent(inout) :: a
    integer(c_int8_t), intent(out) :: out(:)
    integer, intent(out) :: nout
    integer(c_int16_t) :: pcm(1920)
    real(real64) :: x(1920)
    integer :: i, lo, hi, err
    real(real64) :: vol
    if (.not. c_associated(a%opus)) then
      a%opus = opus_encoder_create(48000_c_int32_t, 2_c_int, OPUS_APPLICATION_AUDIO, err)
    end if
    vol = a%volume / 100.0d0
    do i = 1, 1920
      lo = iand(int(a%buf(2 * i - 1)), 255)
      hi = int(a%buf(2 * i))
      x(i) = real(hi * 256 + lo, real64)
    end do
    call eq_process(a%eq, x)
    call fx_process(a%fx, x)
    if (a%volume /= 100) x = vol * x
    if (a%eq%nb > 0 .or. a%fx%mask /= 0) call eq_softclip(x)
    do i = 1, 1920
      pcm(i) = int(max(-32768, min(32767, floor(x(i)))), c_int16_t)
    end do
    call drop_front(a, FRAME_BYTES)
    nout = int(opus_encode(a%opus, pcm, 960_c_int, out, int(size(out), c_int32_t)))
  end subroutine

  subroutine tick_slot(s, now)
    integer, intent(in) :: s
    integer(int64), intent(in) :: now
    integer(c_int8_t) :: frame(4000)
    integer :: nf, k
    logical :: ready, have, ok
    integer :: g

    call omp_set_lock(slot_lock(s))
    associate (a => audios(s), v => voices(s))
      ready = v%state == VS_READY .and. v%mode > 0 .and. c_associated(v%encryptor) .and. v%udp_fd >= 0
      if (a%state == AS_IDLE .and. a%silence_left == 0 .and. .not. v%speaking_wanted) goto 90
      call drain_stderr(a%err_fd)
      if (ready) call keepalive(v, now)

      if (a%state == AS_PLAYING .and. .not. a%paused .and. ready) then
        if (fifo(s)%gen /= a%gen) then
          fifo(s)%gen = a%gen
          fifo(s)%n = 0
          fifo(s)%head = 1
        end if
        call fill_buffer(a)
        have = .false.
        if (a%passthrough) then
          call ogg_parse(s, a)
          if (fifo(s)%n > 0) then
            k = fifo(s)%head
            nf = fifo(s)%p(k)%n
            call str_to_bytes(fifo(s)%p(k)%s(1:nf), frame)
            fifo(s)%head = mod(k, size(fifo(s)%p)) + 1
            fifo(s)%n = fifo(s)%n - 1
            have = nf > 0
          end if
        else if (a%nbuf >= FRAME_BYTES) then
          call encode_pcm(a, frame, nf)
          have = nf > 0
        end if
        if (have) then
          v%speaking_wanted = .true.
          call send_frame(v, frame, nf)
        else if (a%eof) then
          if (a%padding_left > 0) then
            a%padding_left = a%padding_left - 1
            call send_frame(v, SILENCE, 3)
          else
            call kill_pipeline(a%pid, a%pcm_fd, a%err_fd)
            a%state = AS_IDLE
            a%silence_left = 5
            g = a%gen
            ok = ev_push(EV_IDLE, s, g, queues(s)%guild_id)
          end if
        else if (now - a%last_activity >= cfg_stall_timeout_ms) then
          call audio_log('stream watchdog |', 'stall=' // i64toa(now - a%last_activity) // 'ms action=stop')
          call kill_pipeline(a%pid, a%pcm_fd, a%err_fd)
          a%state = AS_IDLE
          a%silence_left = 5
          g = a%gen
          ok = ev_push(EV_IDLE, s, g, queues(s)%guild_id)
        end if
      else
        ! paused / not connected: no stall accounting, flush trailing silence
        if (a%state == AS_PLAYING) a%last_activity = now
        if (a%silence_left > 0 .and. ready) then
          a%silence_left = a%silence_left - 1
          call send_frame(v, SILENCE, 3)
        else if (a%silence_left == 0 .or. .not. ready) then
          v%speaking_wanted = .false.
          if (.not. ready) a%silence_left = 0
        end if
      end if
    end associate
90  call omp_unset_lock(slot_lock(s))
  end subroutine

  subroutine audio_loop()
    integer(int64) :: next, now
    integer :: s
    next = mono_ms()
    do while (running)
      now = mono_ms()
      do s = 1, MAXSLOTS
        call tick_slot(s, now)
      end do
      next = next + 20
      now = mono_ms()
      if (next < now - 100) next = now       ! fell behind: do not burst
      if (next > now) call sleep_ms(int(next - now))
    end do
  end subroutine

end module audio
