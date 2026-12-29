! Queue manager (QueueManager.js). Runs on worker threads; callers hold the
! guild's oplock, so operations on one guild never interleave. q_lock is held
! only for short reads/writes of queue data, never across REST calls.
module player
  use iso_fortran_env, only: int64
  use omp_lib
  use strs
  use json, only: jq, jdoc, jparse, jget, jfirst, jnext, jstr, jreal
  use procs, only: argv_t, run_capture
  use logx
  use timeutil
  use config
  use discord
  use state
  use cache, only: SF
  use ui
  use audio
  use voice, only: voice_request_join, voice_request_leave
  implicit none
  private

  integer, parameter :: PROGRESS_MS = 5000, REQUEUE_TTL_MS = 60000

  public :: q_create, q_slot, q_delete, q_add_song, q_add_batch, q_play_song, q_on_idle
  public :: q_update_progress, q_skip, q_pause, q_resume, q_stop, q_set_volume, q_set_loop, q_set_eq, q_set_fx
  public :: q_shuffle, q_remove, q_clear, q_requeue_last, q_idle_timeout, q_requeue_expire
  public :: q_start_idle_timeout, q_prefetch

contains

  integer function q_slot(gid)
    character(*), intent(in) :: gid
    call omp_set_lock(q_lock)
    q_slot = slot_of_guild(gid)
    call omp_unset_lock(q_lock)
  end function

  ! createQueue + joinVoiceChannel. Returns 0 when all slots are busy.
  integer function q_create(gid, voice_ch, text_ch)
    character(*), intent(in) :: gid, voice_ch, text_ch
    integer :: s
    call omp_set_lock(q_lock)
    s = slot_of_guild(gid)
    if (s == 0) then
      s = slot_alloc()
      if (s > 0) then
        queues(s) = queue_t()
        queues(s)%used = .true.
        queues(s)%guild_id = gid
        queues(s)%voice_channel = voice_ch
        queues(s)%text_channel = text_ch
        queues(s)%volume = cfg_default_volume
        allocate(queues(s)%songs(16))
        queues(s)%render_sig = ''
      end if
    end if
    call omp_unset_lock(q_lock)
    if (s > 0) call voice_request_join(s, gid, voice_ch)
    q_create = s
  end function

  subroutine q_delete(s)
    integer, intent(in) :: s
    character(SF) :: np, ch
    logical :: was_used, ok
    call omp_set_lock(q_lock)
    was_used = queues(s)%used
    np = queues(s)%np_msg
    ch = queues(s)%text_channel
    if (was_used) then
      queues(s)%used = .false.
      queues(s)%nsongs = 0
      queues(s)%playing = .false.
      queues(s)%idle_deadline = 0
      queues(s)%requeue_deadline = 0
      queues(s)%next_progress = 0
      queues(s)%np_msg = ''
    end if
    call omp_unset_lock(q_lock)
    if (.not. was_used) return
    call audio_drop_prefetch(s)
    call audio_stop(s, .false.)
    call voice_request_leave(s)
    if (len_trim(np) > 0) ok = channel_edit(trim(ch), trim(np), '{"components":[]}')
  end subroutine

  subroutine q_start_idle_timeout(s)
    integer, intent(in) :: s
    queues(s)%idle_deadline = mono_ms() + cfg_idle_ms
    call log_debug('Starting idle timeout for guild ' // trim(queues(s)%guild_id) // ': ' // &
                   itoa(cfg_idle_ms / 60000) // ' minutes')
  end subroutine

  subroutine push_song(q, song)
    type(queue_t), intent(inout) :: q
    type(song_t), intent(in) :: song
    type(song_t), allocatable :: tmp(:)
    if (q%nsongs >= size(q%songs)) then
      allocate(tmp(2 * size(q%songs)))
      tmp(1:q%nsongs) = q%songs(1:q%nsongs)
      call move_alloc(tmp, q%songs)
    end if
    q%nsongs = q%nsongs + 1
    q%songs(q%nsongs) = song
  end subroutine

  subroutine shift_song(q)
    type(queue_t), intent(inout) :: q
    integer :: i
    if (q%nsongs == 0) return
    do i = 1, q%nsongs - 1
      q%songs(i) = q%songs(i + 1)
    end do
    q%nsongs = q%nsongs - 1
  end subroutine

  ! addSong: false when the queue is full or gone.
  logical function q_add_song(s, song)
    integer, intent(in) :: s
    type(song_t), intent(in) :: song
    logical :: need_play
    call omp_set_lock(q_lock)
    q_add_song = .false.
    need_play = .false.
    if (queues(s)%used .and. queues(s)%nsongs < cfg_max_queue) then
      call push_song(queues(s), song)
      queues(s)%idle_deadline = 0
      need_play = .not. queues(s)%playing
      q_add_song = .true.
    end if
    call omp_unset_lock(q_lock)
    if (need_play) call q_play_song(s)
  end function

  integer function q_add_batch(s, songs, n)
    integer, intent(in) :: s, n
    type(song_t), intent(in) :: songs(:)
    logical :: need_play
    integer :: i
    q_add_batch = 0
    need_play = .false.
    call omp_set_lock(q_lock)
    if (queues(s)%used) then
      do i = 1, n
        if (queues(s)%nsongs >= cfg_max_queue) exit
        call push_song(queues(s), songs(i))
        q_add_batch = q_add_batch + 1
      end do
      if (q_add_batch > 0) then
        queues(s)%idle_deadline = 0
        need_play = .not. queues(s)%playing
      end if
    end if
    call omp_unset_lock(q_lock)
    if (need_play) call q_play_song(s)
  end function

  ! playSong(queue.songs[0]); on failure reports and moves on to the next song.
  recursive subroutine q_play_song(s)
    integer, intent(in) :: s
    type(song_t) :: song, alt
    character(SF) :: ch, np
    character(:), allocatable :: err, hint, embed, buttons, mid
    integer :: dur, vol, eq, fx, gen
    logical :: ok, more, swapped

    call omp_set_lock(q_lock)
    if (.not. queues(s)%used .or. queues(s)%nsongs == 0) then
      call omp_unset_lock(q_lock)
      return
    end if
    song = queues(s)%songs(1)
    vol = queues(s)%volume
    eq = queues(s)%eq
    fx = queues(s)%fx
    ch = queues(s)%text_channel
    call omp_unset_lock(q_lock)

    call log_debug('Attempting to play ' // song%url // ' in guild ' // trim(queues(s)%guild_id))
    dur = parse_duration(song%duration)
    call audio_stop(s, .false.)
    ok = audio_start(s, song%url, dur, vol, eq, fx, gen, err)

    if (ok) then
      if (cfg_opus_passthrough) call log_debug('Opus passthrough enabled: inline volume and EQ are unavailable.')
      call omp_set_lock(q_lock)
      if (.not. queues(s)%used) then
        call omp_unset_lock(q_lock)
        call audio_stop(s, .false.)
        return
      end if
      queues(s)%gen = gen
      queues(s)%playing = .true.
      queues(s)%paused = .false.
      queues(s)%song_start = now_ms()
      queues(s)%song_duration = dur
      queues(s)%paused_total = 0
      queues(s)%last_pause = 0
      queues(s)%next_progress = 0
      queues(s)%render_sig = ''
      embed = now_playing_embed(queues(s)%songs(1), queues(s), 0.0)
      buttons = control_buttons(queues(s))
      call omp_unset_lock(q_lock)
      mid = channel_send(trim(ch), '{"embeds":[' // embed // '],"components":[' // buttons // ']}')
      call omp_set_lock(q_lock)
      if (queues(s)%used .and. queues(s)%gen == gen .and. len(mid) > 0) then
        queues(s)%np_msg = mid
        queues(s)%next_progress = mono_ms() + PROGRESS_MS
      end if
      call omp_unset_lock(q_lock)
      return
    end if

    call log_error('Error playing song "' // song%title // '" (' // song%url // '): ' // err)
    call audio_stop(s, .false.)
    ! not playable here (region, removed, private...): try another upload of it
    if (stream_gone(err) .and. .not. song%alt) then
      if (find_alternative(song, alt)) then
        call log_info('Using alternative upload for "' // song%title // '": ' // alt%url)
        call omp_set_lock(q_lock)
        swapped = queues(s)%used .and. queues(s)%nsongs > 0
        if (swapped) swapped = queues(s)%songs(1)%url == song%url
        if (swapped) queues(s)%songs(1) = alt
        call omp_unset_lock(q_lock)
        if (swapped) then
          mid = channel_send(trim(ch), content_msg(m_alternative(song%title, alt%title, alt%channel)))
          call q_play_song(s)
          return
        end if
      end if
    end if
    call omp_set_lock(q_lock)
    queues(s)%next_progress = 0
    call omp_unset_lock(q_lock)
    ! the card on screen is the previous song's: only its buttons go
    call sleep_ms(300)
    call omp_set_lock(q_lock)
    np = queues(s)%np_msg
    queues(s)%np_msg = ''
    call omp_unset_lock(q_lock)
    if (len_trim(np) > 0) ok = channel_edit(trim(ch), trim(np), '{"components":[]}')
    hint = ''
    if (index(lower(err), '403') > 0 .or. index(lower(err), 'not a bot') > 0) &
      hint = ' Tip: update your YouTube cookies (YTDLP_COOKIES) and try again.'
    if (stream_gone(err)) hint = ' No hay otra subida del tema con la misma duración; sigo con la siguiente.'
    mid = channel_send(trim(ch), content_msg(m_error_playing(song%title, err, hint)))

    call omp_set_lock(q_lock)
    call shift_song(queues(s))
    more = queues(s)%used .and. queues(s)%nsongs > 0
    if (queues(s)%used .and. .not. more) then
      queues(s)%playing = .false.
      call q_start_idle_timeout(s)
    end if
    call omp_unset_lock(q_lock)
    if (more) call q_play_song(s)
  end subroutine

  ! AudioPlayerStatus.Idle handler.
  subroutine q_on_idle(s, gen)
    integer, intent(in) :: s, gen
    character(SF) :: np, ch
    logical :: ok, play_next, have_last
    character(:), allocatable :: rq

    call omp_set_lock(q_lock)
    if (.not. queues(s)%used .or. queues(s)%gen /= gen) then
      call omp_unset_lock(q_lock)
      return
    end if
    queues(s)%gen = 0                       ! consume: one Idle per playback
    queues(s)%next_progress = 0
    if (queues(s)%nsongs > 0) then
      queues(s)%last_played = queues(s)%songs(1)
      queues(s)%has_last = .true.
    end if
    call omp_unset_lock(q_lock)

    if (queues(s)%nsongs > 0) then
      call q_update_progress(s, .true.)
      call sleep_ms(500)
    end if

    call omp_set_lock(q_lock)
    np = queues(s)%np_msg
    ch = queues(s)%text_channel
    have_last = queues(s)%has_last
    call omp_unset_lock(q_lock)
    if (len_trim(np) > 0 .and. have_last) then
      rq = requeue_button(queues(s)%guild_id)
      if (channel_edit(trim(ch), trim(np), '{"components":[' // rq // ']}')) then
        call omp_set_lock(q_lock)
        queues(s)%requeue_msg = np
        queues(s)%requeue_deadline = mono_ms() + REQUEUE_TTL_MS
        call omp_unset_lock(q_lock)
      end if
    end if

    call omp_set_lock(q_lock)
    play_next = .false.
    if (queues(s)%used) then
      if (trim(queues(s)%loop) == 'song' .and. queues(s)%nsongs > 0) then
        play_next = .true.
      else
        if (trim(queues(s)%loop) == 'queue' .and. queues(s)%nsongs > 0) then
          call push_song(queues(s), queues(s)%songs(1))
          call shift_song(queues(s))
        else if (queues(s)%nsongs > 0) then
          call shift_song(queues(s))
        end if
        if (queues(s)%nsongs > 0) then
          play_next = .true.
        else
          queues(s)%playing = .false.
          call q_start_idle_timeout(s)
        end if
      end if
    end if
    call omp_unset_lock(q_lock)
    if (play_next) call q_play_song(s)
    ok = .true.
  end subroutine

  ! updateProgressBar: re-render the Now Playing card when something visible
  ! changed (or forceComplete at the end of a song).
  subroutine q_update_progress(s, force)
    integer, intent(in) :: s
    logical, intent(in) :: force
    character(:), allocatable :: bar, sig, embed, buttons, body, tok
    character(SF) :: np, ch
    integer(int64) :: now
    real :: elapsed
    logical :: ok

    call omp_set_lock(q_lock)
    associate (q => queues(s))
      if (.not. q%used .or. len_trim(q%np_msg) == 0 .or. q%nsongs == 0) then
        call omp_unset_lock(q_lock)
        return
      end if
      now = now_ms()
      elapsed = real(now - q%song_start) / 1000.0
      if (q%paused .and. q%last_pause > 0) elapsed = elapsed - real(now - q%last_pause) / 1000.0
      elapsed = elapsed - real(q%paused_total) / 1000.0
      if (force) then
        elapsed = real(q%song_duration)
      else if (q%song_duration > 0) then          ! live streams keep counting
        elapsed = min(elapsed, real(q%song_duration))
      end if
      bar = progress_bar(elapsed, q%song_duration, q%paused)
      sig = i64toa(q%song_start) // '|' // bar // '|' // itoa(q%nsongs) // '|' // trim(q%loop) // '|' // &
            itoa(q%volume) // '|' // itoa(q%eq) // '|' // itoa(q%fx) // '|' // merge('P', 'p', q%paused) // '|' // merge('Y', 'n', q%playing)
      if (q%nsongs > 1) sig = sig // '|' // q%songs(2)%url // q%songs(2)%title
      if (.not. force .and. q%render_sig == sig) then
        call omp_unset_lock(q_lock)
        return
      end if
      q%render_sig = sig
      embed = now_playing_embed(q%songs(1), q, elapsed)
      buttons = control_buttons(q)
      np = q%np_msg
      ch = q%text_channel
    end associate
    call omp_unset_lock(q_lock)
    body = '{"embeds":[' // embed // '],"components":[' // buttons // ']}'
    ! a button press on the card edits it through its own interaction webhook:
    ! no channel edit rate limit, so quick clicks never wait behind a 429
    if (allocated(queues(s)%card_token)) then
      if (len(queues(s)%card_token) > 0) then
        tok = queues(s)%card_token
        queues(s)%card_token = ''
        if (ix_edit_original(tok, body)) return
      end if
    end if
    ok = channel_edit(trim(ch), trim(np), body)
  end subroutine

  logical function q_skip(s)
    integer, intent(in) :: s
    call omp_set_lock(q_lock)
    q_skip = queues(s)%used
    if (q_skip .and. queues(s)%nsongs > 0) then
      queues(s)%last_played = queues(s)%songs(1)
      queues(s)%has_last = .true.
    end if
    call omp_unset_lock(q_lock)
    if (q_skip) call audio_stop(s, .true.)
  end function

  logical function q_pause(s)
    integer, intent(in) :: s
    q_pause = audio_pause(s)
    if (q_pause) then
      call omp_set_lock(q_lock)
      queues(s)%paused = .true.
      queues(s)%last_pause = now_ms()
      call omp_unset_lock(q_lock)
      call q_update_progress(s, .false.)
    end if
  end function

  logical function q_resume(s)
    integer, intent(in) :: s
    q_resume = audio_resume(s)
    if (q_resume) then
      call omp_set_lock(q_lock)
      queues(s)%paused = .false.
      if (queues(s)%last_pause > 0) then
        queues(s)%paused_total = queues(s)%paused_total + (now_ms() - queues(s)%last_pause)
        queues(s)%last_pause = 0
      end if
      call omp_unset_lock(q_lock)
      call q_update_progress(s, .false.)
    end if
  end function

  subroutine q_stop(s)
    integer, intent(in) :: s
    call omp_set_lock(q_lock)
    if (queues(s)%nsongs > 0) then
      queues(s)%last_played = queues(s)%songs(1)
      queues(s)%has_last = .true.
    end if
    queues(s)%nsongs = 0
    queues(s)%playing = .false.
    call omp_unset_lock(q_lock)
    call audio_drop_prefetch(s)
    call audio_stop(s, .true.)
  end subroutine

  ! Start the song after the current one ahead of time (EV_PREFETCH, sent by
  ! the gateway timer near the end of a song). Runs outside the guild lock.
  ! A next song that is not playable here is swapped for another upload now,
  ! so the switch has no gap and no error message.
  subroutine q_prefetch(s, guild_id)
    integer, intent(in) :: s
    character(*), intent(in) :: guild_id
    type(song_t) :: song, alt
    character(:), allocatable :: err
    logical :: go
    call omp_set_lock(q_lock)
    go = queues(s)%used .and. queues(s)%guild_id == guild_id .and. queues(s)%nsongs > 1 .and. &
         trim(queues(s)%loop) /= 'song'
    if (go) song = queues(s)%songs(2)
    call omp_unset_lock(q_lock)
    if (.not. go) return
    call audio_prefetch(s, song%url, parse_duration(song%duration), err)
    if (.not. stream_gone(err) .or. song%alt) return
    if (.not. find_alternative(song, alt)) return
    call omp_set_lock(q_lock)
    go = queues(s)%used .and. queues(s)%nsongs > 1
    if (go) go = queues(s)%songs(2)%url == song%url
    if (go) queues(s)%songs(2) = alt
    call omp_unset_lock(q_lock)
    if (.not. go) return
    call log_info('Using alternative upload for "' // song%title // '": ' // alt%url)
    call audio_prefetch(s, alt%url, parse_duration(alt%duration), err)
  end subroutine

  ! Search YouTube for another upload of a song (same title and artist, about
  ! the same length) when the original cannot be played here.
  logical function find_alternative(song, alt) result(found)
    type(song_t), intent(in) :: song
    type(song_t), intent(out) :: alt
    type(argv_t) :: a(5)
    type(jdoc) :: d
    character(:), allocatable :: artist, out, serr, id, vurl
    integer :: code, e, dur, d2
    found = .false.
    artist = song%channel
    if (ends_with(artist, ' - Topic')) artist = artist(1:len(artist) - 8)
    a(1)%s = cfg_ytdlp_path; a(2)%s = 'ytsearch5:' // song%title // ' ' // artist
    a(3)%s = '--dump-single-json'; a(4)%s = '--flat-playlist'; a(5)%s = '--no-warnings'
    call run_capture(a, cfg_home, 60000, out, serr, code)
    if (code /= 0 .or. .not. jparse(d, out)) return
    dur = parse_duration(song%duration)
    e = jfirst(d, jget(d, 1, 'entries'))
    do while (e > 0)
      id = jstr(d, jget(d, e, 'id'))
      d2 = int(jreal(d, jget(d, e, 'duration'), 0d0))
      vurl = 'https://www.youtube.com/watch?v=' // id
      ! same length (±10 %, at least ±10 s) so it is the same track, not a live or a remix
      if (len(id) > 0 .and. vurl /= song%url .and. index(song%url, id) == 0 .and. &
          (dur == 0 .or. abs(d2 - dur) <= max(10, dur / 10))) then
        alt = song
        alt%url = vurl
        alt%title = jstr(d, jget(d, e, 'title'))
        if (len(alt%title) == 0) alt%title = song%title
        alt%channel = jstr(d, jget(d, e, 'channel'))
        if (len(alt%channel) == 0) alt%channel = jstr(d, jget(d, e, 'uploader'))
        if (d2 > 0) alt%duration = format_duration(d2)
        alt%alt = .true.
        found = .true.
        return
      end if
      e = jnext(d, e)
    end do
  end function

  subroutine q_set_volume(s, v)
    integer, intent(in) :: s, v
    call omp_set_lock(q_lock)
    queues(s)%volume = v
    call omp_unset_lock(q_lock)
    call audio_set_volume(s, v)
    call q_update_progress(s, .false.)
  end subroutine

  subroutine q_set_eq(s, preset)
    integer, intent(in) :: s, preset
    call omp_set_lock(q_lock)
    queues(s)%eq = preset
    call omp_unset_lock(q_lock)
    call audio_set_eq(s, preset)
    call q_update_progress(s, .false.)
  end subroutine

  subroutine q_set_fx(s, mask)
    integer, intent(in) :: s, mask
    call omp_set_lock(q_lock)
    queues(s)%fx = mask
    call omp_unset_lock(q_lock)
    call audio_set_fx(s, mask)
    call q_update_progress(s, .false.)
  end subroutine

  subroutine q_set_loop(s, mode)
    integer, intent(in) :: s
    character(*), intent(in) :: mode
    call omp_set_lock(q_lock)
    queues(s)%loop = mode
    call omp_unset_lock(q_lock)
    call q_update_progress(s, .false.)
  end subroutine

  ! Fisher-Yates over everything after the current song.
  logical function q_shuffle(s)
    integer, intent(in) :: s
    type(song_t) :: t
    integer :: i, j
    real :: r
    call omp_set_lock(q_lock)
    q_shuffle = queues(s)%nsongs > 1
    if (q_shuffle) then
      do i = queues(s)%nsongs, 3, -1
        call random_number(r)
        j = 2 + int(r * real(i - 1))
        if (j > i) j = i
        t = queues(s)%songs(i)
        queues(s)%songs(i) = queues(s)%songs(j)
        queues(s)%songs(j) = t
      end do
    end if
    call omp_unset_lock(q_lock)
    if (q_shuffle) call q_update_progress(s, .false.)
  end function

  ! removeSong(index) with a zero-based index (1..n-1); returns the title.
  function q_remove(s, index0, ok) result(title)
    integer, intent(in) :: s, index0
    logical, intent(out) :: ok
    character(:), allocatable :: title
    integer :: i
    title = ''
    call omp_set_lock(q_lock)
    ok = index0 >= 1 .and. index0 < queues(s)%nsongs
    if (ok) then
      title = queues(s)%songs(index0 + 1)%title
      do i = index0 + 1, queues(s)%nsongs - 1
        queues(s)%songs(i) = queues(s)%songs(i + 1)
      end do
      queues(s)%nsongs = queues(s)%nsongs - 1
    end if
    call omp_unset_lock(q_lock)
    if (ok) call q_update_progress(s, .false.)
  end function

  subroutine q_clear(s)
    integer, intent(in) :: s
    call omp_set_lock(q_lock)
    queues(s)%nsongs = min(queues(s)%nsongs, 1)
    call omp_unset_lock(q_lock)
    call q_update_progress(s, .false.)
  end subroutine

  logical function q_requeue_last(s)
    integer, intent(in) :: s
    type(song_t) :: song
    call omp_set_lock(q_lock)
    q_requeue_last = queues(s)%used .and. queues(s)%has_last
    if (q_requeue_last) song = queues(s)%last_played
    call omp_unset_lock(q_lock)
    if (.not. q_requeue_last) return
    q_requeue_last = q_add_song(s, song)
    if (q_requeue_last) then
      call omp_set_lock(q_lock)
      queues(s)%has_last = .false.
      call omp_unset_lock(q_lock)
    end if
  end function

  subroutine q_idle_timeout(s)
    integer, intent(in) :: s
    character(:), allocatable :: mid
    character(SF) :: ch
    call omp_set_lock(q_lock)
    ch = queues(s)%text_channel
    call omp_unset_lock(q_lock)
    mid = channel_send(trim(ch), content_msg(m_disconnect_idle(cfg_idle_ms / 60000)))
    call q_delete(s)
  end subroutine

  subroutine q_requeue_expire(s)
    integer, intent(in) :: s
    character(SF) :: msg, ch
    logical :: ok
    call omp_set_lock(q_lock)
    msg = queues(s)%requeue_msg
    ch = queues(s)%text_channel
    queues(s)%requeue_msg = ''
    call omp_unset_lock(q_lock)
    if (len_trim(msg) > 0) ok = channel_edit(trim(ch), trim(msg), '{"components":[]}')
  end subroutine

end module player
