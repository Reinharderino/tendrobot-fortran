! Interaction handling: slash commands, buttons, the select menus (search, EQ) and
! autocomplete (commands/*.js, handlers/*.js). Runs on worker threads.
module commands
  use iso_fortran_env, only: int64, real64
  use omp_lib
  use strs
  use json
  use net
  use logx
  use timeutil
  use config
  use discord
  use cache
  use state
  use ui
  use procs
  use player
  use equalizer, only: eq_find, EQ_FLAT, EQ_NPRESETS, EQ_NAMES, EQ_KEYS
  use effects, only: fx_mask_from_key, FX_N, FX_NAMES, FX_KEYS
  implicit none
  private

  integer, parameter :: SONGS_PER_PAGE = 10, SEARCH_EXPIRE_MS = 60000

  type :: ix_t
    type(jdoc) :: d
    integer :: itype = 0, data = 0
    character(:), allocatable :: id, token, guild_id, channel_id, name, custom_id
    character(:), allocatable :: user_id, username, tag, avatar_url
    logical :: replied = .false., deferred = .false.
  end type

  type :: info_t
    logical :: ok = .false.
    character(:), allocatable :: error
    type(song_t) :: song
  end type

  public :: handle_interaction, commands_json, register_commands, user_tag

contains

  ! ================================================================ helpers

  function user_tag(username, discr) result(t)
    character(*), intent(in) :: username, discr
    character(:), allocatable :: t
    if (len(discr) == 0 .or. discr == '0') then
      t = username
    else
      t = username // '#' // discr
    end if
  end function

  subroutine parse_ix(ix, payload, ok)
    type(ix_t), intent(inout) :: ix
    character(*), intent(in) :: payload
    logical, intent(out) :: ok
    integer :: u, av
    character(:), allocatable :: hash, discr
    integer(int64) :: idn
    logical :: dummy
    ok = jparse(ix%d, payload)
    if (.not. ok) return
    associate (d => ix%d)
      ix%itype = int(jint(d, jget(d, 1, 'type')))
      ix%id = jstr(d, jget(d, 1, 'id'))
      ix%token = jstr(d, jget(d, 1, 'token'))
      ix%guild_id = jstr(d, jget(d, 1, 'guild_id'))
      ix%channel_id = jstr(d, jget(d, 1, 'channel_id'))
      ix%data = jget(d, 1, 'data')
      ix%name = jstr(d, jget(d, ix%data, 'name'))
      ix%custom_id = jstr(d, jget(d, ix%data, 'custom_id'))
      u = jpath(d, 1, 'member.user')
      if (u == 0) u = jget(d, 1, 'user')
      ix%user_id = jstr(d, jget(d, u, 'id'))
      ix%username = jstr(d, jget(d, u, 'username'))
      discr = jstr(d, jget(d, u, 'discriminator'))
      ix%tag = user_tag(ix%username, discr)
      av = jget(d, u, 'avatar')
      hash = jstr(d, av)
      if (len(hash) > 0) then
        if (starts_with(hash, 'a_')) then
          ix%avatar_url = 'https://cdn.discordapp.com/avatars/' // ix%user_id // '/' // hash // '.gif?size=64'
        else
          ix%avatar_url = 'https://cdn.discordapp.com/avatars/' // ix%user_id // '/' // hash // '.webp?size=64'
        end if
      else
        call parse_int(ix%user_id, idn, dummy)
        if (len(discr) == 0 .or. discr == '0') then
          ix%avatar_url = 'https://cdn.discordapp.com/embed/avatars/' // &
            itoa(int(mod(ishft(idn, -22), 6_int64))) // '.png'
        else
          call parse_int(discr, idn, dummy)
          ix%avatar_url = 'https://cdn.discordapp.com/embed/avatars/' // itoa(int(mod(idn, 5_int64))) // '.png'
        end if
      end if
    end associate
  end subroutine

  integer function opt_node(ix, name)
    type(ix_t), intent(in) :: ix
    character(*), intent(in) :: name
    integer :: o
    opt_node = 0
    o = jfirst(ix%d, jget(ix%d, ix%data, 'options'))
    do while (o > 0)
      if (jstr(ix%d, jget(ix%d, o, 'name')) == name) then
        opt_node = o
        return
      end if
      o = jnext(ix%d, o)
    end do
  end function

  function opt_str(ix, name) result(v)
    type(ix_t), intent(in) :: ix
    character(*), intent(in) :: name
    character(:), allocatable :: v
    v = jstr(ix%d, jget(ix%d, opt_node(ix, name), 'value'))
  end function

  integer function opt_int(ix, name)
    type(ix_t), intent(in) :: ix
    character(*), intent(in) :: name
    opt_int = int(jint(ix%d, jget(ix%d, opt_node(ix, name), 'value')))
  end function

  ! ---- responses
  ! Already acknowledged (deferred) interactions answer with a follow-up.
  subroutine reply(ix, data_json)
    type(ix_t), intent(inout) :: ix
    character(*), intent(in) :: data_json
    character(:), allocatable :: mid
    if (ix%deferred) then
      mid = ix_followup(ix%token, data_json)
      ix%replied = len(mid) > 0
    else if (ix_callback(ix%id, ix%token, CB_MESSAGE, data_json)) then
      ix%replied = .true.
    end if
  end subroutine

  subroutine reply_text(ix, text, ephemeral)
    type(ix_t), intent(inout) :: ix
    character(*), intent(in) :: text
    logical, intent(in) :: ephemeral
    if (ephemeral) then
      call reply(ix, ephemeral_msg(cmd_text(text)))
    else
      call reply(ix, content_msg(cmd_text(text)))
    end if
  end subroutine

  subroutine defer(ix)
    type(ix_t), intent(inout) :: ix
    if (ix_callback(ix%id, ix%token, CB_DEFER)) ix%deferred = .true.
  end subroutine

  subroutine defer_update(ix)
    type(ix_t), intent(inout) :: ix
    if (ix_callback(ix%id, ix%token, CB_DEFER_UPDATE)) ix%deferred = .true.
  end subroutine

  subroutine edit_reply(ix, data_json)
    type(ix_t), intent(inout) :: ix
    character(*), intent(in) :: data_json
    logical :: ok
    ok = ix_edit_original(ix%token, data_json)
  end subroutine

  subroutine delete_reply(ix)
    type(ix_t), intent(inout) :: ix
    logical :: ok
    ok = ix_delete_original(ix%token)
  end subroutine

  function followup(ix, data_json) result(mid)
    type(ix_t), intent(inout) :: ix
    character(*), intent(in) :: data_json
    character(:), allocatable :: mid
    mid = ix_followup(ix%token, data_json)
  end function

  ! ---- voice / permission checks
  function user_voice_channel(ix) result(cid)
    type(ix_t), intent(in) :: ix
    character(:), allocatable :: cid
    type(http_resp) :: r
    type(jdoc) :: d
    cid = ''
    if (len(ix%guild_id) == 0 .or. len(ix%user_id) == 0) return
    cid = cache_user_channel(ix%guild_id, ix%user_id)
    if (len(cid) > 0) return
    r = api_call('GET', '/guilds/' // ix%guild_id // '/voice-states/' // ix%user_id, quiet=.true.)
    if (ok_status(r%status)) then
      if (jparse(d, r%body)) cid = jstr(d, jget(d, 1, 'channel_id'))
    end if
    if (len(cid) == 0) call log_debug('getUserVoiceChannel: user ' // ix%user_id // ' not in voice')
  end function

  logical function bot_can_join(gid, vc)
    character(*), intent(in) :: gid, vc
    type(http_resp) :: r
    type(jdoc) :: d
    character(SF), allocatable :: roles(:)
    integer :: n, c
    integer(int64) :: perms
    logical :: known
    bot_can_join = .true.
    r = api_call('GET', '/guilds/' // gid // '/members/' // trim(bot_user_id), quiet=.true.)
    if (.not. ok_status(r%status)) return
    if (.not. jparse(d, r%body)) return
    n = jlen(d, jget(d, 1, 'roles'))
    allocate(roles(max(1, n)))
    c = jfirst(d, jget(d, 1, 'roles'))
    n = 0
    do while (c > 0)
      n = n + 1
      roles(n) = jstr(d, c)
      c = jnext(d, c)
    end do
    call cache_permissions(gid, vc, trim(bot_user_id), roles, n, perms, known)
    if (known) bot_can_join = iand(perms, P_CONNECT) /= 0 .and. iand(perms, P_SPEAK) /= 0
  end function

  ! validateVoiceState: '' when fine, otherwise the ephemeral error text.
  function voice_error(ix, s) result(err)
    type(ix_t), intent(in) :: ix
    integer, intent(in) :: s
    character(:), allocatable :: err, vc
    vc = user_voice_channel(ix)
    if (len(vc) == 0) then
      err = E_NEED_VOICE
    else if (s == 0) then
      err = E_NOTHING_PLAYING
    else if (vc /= trim(queues(s)%voice_channel)) then
      err = E_NOT_SAME_VOICE
    else
      err = ''
    end if
  end function

  ! ---- yt-dlp metadata
  subroutine ytdlp_json(args, d, err)
    type(argv_t), intent(in) :: args(:)
    type(jdoc), intent(inout) :: d
    character(:), allocatable, intent(out) :: err
    character(:), allocatable :: out, serr
    integer :: code, k
    call run_capture(args, cfg_home, 180000, out, serr, code)
    err = ''
    if (code == 0 .and. jparse(d, out)) return
    k = index(serr, 'ERROR:', back=.true.)
    if (k > 0) then
      err = serr(k:)
      if (index(err, achar(10)) > 0) err = err(1:index(err, achar(10)) - 1)
    else if (code == -3) then
      err = 'yt-dlp timed out'
    else if (code == 0) then
      err = 'yt-dlp returned invalid JSON'
    else
      err = 'yt-dlp exited with code ' // itoa(code)
    end if
    err = trim_ws(err)
  end subroutine

  function new_song(title, url, duration, thumbnail, channel, source, ix) result(s)
    character(*), intent(in) :: title, url, duration, thumbnail, channel, source
    type(ix_t), intent(in) :: ix
    type(song_t) :: s
    s%title = utf16_truncate(title, 256)
    if (len(s%title) == 0) s%title = 'Unknown title'
    s%url = url
    s%duration = duration
    s%thumbnail = thumbnail
    s%channel = channel
    if (len(s%channel) == 0) s%channel = 'Unknown'
    s%source = source
    s%req_id = ix%user_id
    s%req_username = ix%username
    s%req_tag = ix%tag
    s%req_avatar = ix%avatar_url
    s%requested_at = now_ms()
  end function

  ! getSongInfo(url)
  function song_info(url, ix) result(info)
    character(*), intent(in) :: url
    type(ix_t), intent(in) :: ix
    type(info_t) :: info
    type(argv_t), allocatable :: a(:)
    type(jdoc) :: d
    character(:), allocatable :: err, chan, src, page
    integer :: n
    allocate(a(16))
    a(1)%s = cfg_ytdlp_path; a(2)%s = url
    a(3)%s = '--dump-single-json'; a(4)%s = '--no-warnings'; a(5)%s = '--no-check-certificates'
    a(6)%s = '--prefer-free-formats'; a(7)%s = '--no-playlist'; a(8)%s = '--skip-download'
    a(9)%s = '--format'; a(10)%s = 'bestaudio[ext=m4a]/bestaudio/best'
    n = 10
    if (len(cfg_user_agent) > 0) then
      a(n+1)%s = '--user-agent'; a(n+2)%s = cfg_user_agent; n = n + 2
    end if
    if (len(cfg_cookies) > 0) then
      a(n+1)%s = '--cookies'; a(n+2)%s = cfg_cookies; n = n + 2
    end if
    call log_debug('Getting song info for ' // url)
    call ytdlp_json(a(1:n), d, err)
    if (len(err) > 0) then
      call log_error('Error getting song info for ' // url // ': ' // err)
      info%ok = .false.
      info%error = m_failed_info(err)
      return
    end if
    chan = jstr(d, jget(d, 1, 'uploader'))
    if (len(chan) == 0) chan = jstr(d, jget(d, 1, 'channel'))
    src = 'YouTube'
    if (jstr(d, jget(d, 1, 'extractor_key')) == 'YoutubeMusic') src = 'YouTube Music'
    page = jstr(d, jget(d, 1, 'webpage_url'))
    if (len(page) == 0) page = url
    info%song = new_song(jstr(d, jget(d, 1, 'title')), page, &
                         format_duration(int(jreal(d, jget(d, 1, 'duration'), 0d0))), &
                         jstr(d, jget(d, 1, 'thumbnail')), chan, src, ix)
    info%ok = .true.
  end function

  subroutine log_song_request(ix, song, rtype, pos, playlist)
    type(ix_t), intent(in) :: ix
    type(song_t), intent(in) :: song
    character(*), intent(in) :: rtype
    integer, intent(in) :: pos
    character(*), intent(in), optional :: playlist
    character(:), allocatable :: j, thumb
    thumb = 'null'
    if (len(song%thumbnail) > 0) thumb = jq(song%thumbnail)
    j = '{"timestamp":' // jq(iso8601(now_ms())) // ',"guildId":' // jq(ix%guild_id) // &
        ',"guildName":' // jq(cache_guild_name(ix%guild_id)) // ',"user":{"id":' // jq(ix%user_id) // &
        ',"username":' // jq(ix%username) // ',"tag":' // jq(ix%tag) // '},"song":{"title":' // &
        jq(song%title) // ',"url":' // jq(song%url) // ',"duration":' // jq(song%duration) // &
        ',"channel":' // jq(song%channel) // ',"thumbnail":' // thumb // '},"requestType":' // jq(rtype) // &
        ',"queuePosition":' // itoa(pos) // ',"playingImmediately":' // trim(merge('true ', 'false', pos == 1))
    if (present(playlist)) then
      if (len(playlist) > 0) j = j // ',"playlistName":' // jq(playlist)
    end if
    call log_append_file(cfg_log_dir // '/song-requests.jsonl', j // '}')
  end subroutine

  function added_embed(song, pos, footer_text) result(j)
    type(song_t), intent(in) :: song
    integer, intent(in) :: pos
    character(*), intent(in) :: footer_text
    character(:), allocatable :: j
    j = '{"color":' // itoa(EMBED_COLOR) // ',"title":' // jq(T_ADDED) // ',"description":' // &
        jq('[' // song%title // '](' // song%url // ')') // ',"fields":[' // &
        embed_field('Duration', song%duration, .true.) // ',' // embed_field('Position', '#' // itoa(pos), .true.) // ']'
    if (len(song%thumbnail) > 0) j = j // ',"thumbnail":{"url":' // jq(song%thumbnail) // '}'
    j = j // ',"footer":{"text":' // jq(footer_text) // '}}'
  end function

  ! Get or create the guild queue; 0 if no slot is free.
  integer function ensure_queue(ix, vc)
    type(ix_t), intent(in) :: ix
    character(*), intent(in) :: vc
    ensure_queue = q_slot(ix%guild_id)
    if (ensure_queue == 0) ensure_queue = q_create(ix%guild_id, vc, ix%channel_id)
    if (ensure_queue == 0) call log_error('No free voice slot for guild ' // ix%guild_id)
  end function

  ! ================================================================ /play

  function classify_url(q) result(kind)
    character(*), intent(in) :: q
    character(:), allocatable :: kind, host
    integer :: k
    host = url_host(q)
    if (len(host) == 0) then
      kind = 'search'
      return
    end if
    k = index(host, 'www.')
    if (k > 0) host = host(1:k-1) // host(k+4:)
    if (index(host, 'youtube.com') == 0 .and. index(host, 'youtu.be') == 0) then
      kind = 'invalid'
    else if (url_has_param(q, 'list')) then
      kind = 'playlist'
    else if (url_has_param(q, 'v') .or. host == 'youtu.be') then
      kind = 'video'
    else
      kind = 'invalid'
    end if
  end function

  subroutine cmd_play(ix)
    type(ix_t), intent(inout) :: ix
    character(:), allocatable :: query, vc, kind
    query = opt_str(ix, 'query')
    vc = user_voice_channel(ix)
    if (len(vc) == 0) then
      call reply_text(ix, E_NEED_VOICE_PLAY, .true.)
      return
    end if
    if (.not. bot_can_join(ix%guild_id, vc)) then
      call reply_text(ix, E_PERMISSION, .true.)
      return
    end if
    call defer(ix)
    kind = classify_url(query)
    if (kind == 'playlist') then
      call play_playlist(ix, query, vc)
    else if (kind == 'video') then
      call play_video(ix, query, vc)
    else
      call play_search(ix, query, vc)
    end if
  end subroutine

  subroutine play_video(ix, url, vc)
    type(ix_t), intent(inout) :: ix
    character(*), intent(in) :: url, vc
    type(info_t) :: info
    integer :: s, pos
    character(32) :: parts(2)
    info = song_info(url, ix)
    if (.not. info%ok) then
      call edit_reply(ix, content_msg(m_error_generic(info%error)))
      return
    end if
    s = ensure_queue(ix, vc)
    if (s == 0) then
      call edit_reply(ix, content_msg(E_QUEUE_FULL))
      return
    end if
    if (.not. q_add_song(s, info%song)) then
      call edit_reply(ix, content_msg(E_QUEUE_FULL))
      return
    end if
    pos = queues(s)%nsongs
    call log_song_request(ix, info%song, 'video', pos)
    if (pos > 1) then
      parts(1) = 'Requested by ' // ix%tag
      parts(2) = 'Queue: ' // itoa(queues(s)%nsongs)
      call edit_reply(ix, '{"embeds":[' // added_embed(info%song, pos, footer(parts)) // ']}')
    else
      call delete_reply(ix)
    end if
  end subroutine

  subroutine play_playlist(ix, url, vc)
    type(ix_t), intent(inout) :: ix
    character(*), intent(in) :: url, vc
    type(argv_t) :: a(5)
    type(jdoc) :: d
    character(:), allocatable :: err, title, vurl, chan, desc, emb
    type(song_t), allocatable :: songs(:)
    integer :: e, n, s, added, i
    call edit_reply(ix, content_msg(I_LOADING_PLAYLIST))
    a(1)%s = cfg_ytdlp_path; a(2)%s = url; a(3)%s = '--dump-single-json'
    a(4)%s = '--flat-playlist'; a(5)%s = '--no-warnings'
    call ytdlp_json(a, d, err)
    if (len(err) > 0) then
      call log_error('Play command error: ' // err)
      call edit_reply(ix, content_msg(m_error_generic(err)))
      return
    end if
    title = jstr(d, jget(d, 1, 'title'))
    call log_debug('Playlist "' // title // '": ' // itoa(jlen(d, jget(d, 1, 'entries'))) // ' videos')
    if (jlen(d, jget(d, 1, 'entries')) == 0) then
      call edit_reply(ix, content_msg(E_NO_VIDEOS_PLAYLIST))
      return
    end if
    s = ensure_queue(ix, vc)
    if (s == 0) then
      call edit_reply(ix, content_msg(E_QUEUE_FULL))
      return
    end if
    allocate(songs(jlen(d, jget(d, 1, 'entries'))))
    n = 0
    e = jfirst(d, jget(d, 1, 'entries'))
    do while (e > 0)
      vurl = jstr(d, jget(d, e, 'url'))
      if (len(vurl) == 0 .and. len(jstr(d, jget(d, e, 'id'))) > 0) &
        vurl = 'https://www.youtube.com/watch?v=' // jstr(d, jget(d, e, 'id'))
      if (len(vurl) > 0) then
        chan = jstr(d, jget(d, e, 'uploader'))
        if (len(chan) == 0) chan = jstr(d, jget(d, e, 'channel'))
        n = n + 1
        songs(n) = new_song(jstr(d, jget(d, e, 'title')), vurl, &
                            format_duration(int(jreal(d, jget(d, e, 'duration'), 0d0))), &
                            jstr(d, jget(d, e, 'thumbnail')), chan, 'YouTube', ix)
      end if
      e = jnext(d, e)
    end do
    added = q_add_batch(s, songs, n)
    do i = 1, added
      call log_song_request(ix, songs(i), 'playlist', i, title)
    end do
    if (added == 0) then
      call edit_reply(ix, content_msg(E_QUEUE_FULL))
      return
    end if
    desc = 'Added **' // itoa(added) // '** song(s) from [' // title // '](' // url // ')'
    if (added < n) desc = desc // achar(10) // I_QUEUE_LIMIT
    emb = '{"color":' // itoa(EMBED_COLOR) // ',"title":' // jq(T_PLAYLIST_ADDED) // ',"description":' // &
          jq(desc) // ',"footer":{"text":' // jq('Requested by ' // ix%tag) // '}'
    if (len(jstr(d, jget(d, 1, 'thumbnail'))) > 0) &
      emb = emb // ',"thumbnail":{"url":' // jq(jstr(d, jget(d, 1, 'thumbnail'))) // '}'
    call edit_reply(ix, '{"embeds":[' // emb // '}]}')
  end subroutine

  subroutine play_search(ix, query, vc)
    type(ix_t), intent(inout) :: ix
    character(*), intent(in) :: query, vc
    character(*), parameter :: nums(5) = ['1️⃣', '2️⃣', '3️⃣', '4️⃣', '5️⃣']
    type(argv_t) :: a(5)
    type(jdoc) :: d
    character(:), allocatable :: err, opts, label, vurl, chan, desc, emb, menu, mid
    integer :: e, k, nres
    call edit_reply(ix, content_msg(I_SEARCHING))
    a(1)%s = cfg_ytdlp_path; a(2)%s = 'ytsearch5:' // query; a(3)%s = '--dump-single-json'
    a(4)%s = '--flat-playlist'; a(5)%s = '--no-warnings'
    call ytdlp_json(a, d, err)
    if (len(err) > 0) then
      call log_error('Play command error: ' // err)
      call edit_reply(ix, content_msg(m_error_generic(err)))
      return
    end if
    nres = jlen(d, jget(d, 1, 'entries'))
    if (nres == 0) then
      call edit_reply(ix, content_msg(E_NO_RESULTS))
      return
    end if
    if (nres == 1) then
      e = jfirst(d, jget(d, 1, 'entries'))
      vurl = jstr(d, jget(d, e, 'url'))
      if (len(vurl) == 0) vurl = 'https://www.youtube.com/watch?v=' // jstr(d, jget(d, e, 'id'))
      call play_video(ix, vurl, vc)
      return
    end if
    opts = ''
    k = 0
    e = jfirst(d, jget(d, 1, 'entries'))
    do while (e > 0 .and. k < 5)
      k = k + 1
      label = jstr(d, jget(d, e, 'title'))
      if (utf16_len(label) > 100) label = utf16_truncate(label, 97) // '...'
      if (len(label) == 0) label = 'Unknown title'
      vurl = jstr(d, jget(d, e, 'url'))
      if (len(vurl) == 0) vurl = 'https://www.youtube.com/watch?v=' // jstr(d, jget(d, e, 'id'))
      chan = jstr(d, jget(d, e, 'uploader'))
      if (len(chan) == 0) chan = jstr(d, jget(d, e, 'channel'))
      if (len(chan) == 0) chan = 'Unknown'
      desc = utf16_truncate(format_duration(int(jreal(d, jget(d, e, 'duration'), 0d0))) // ' - ' // chan, 100)
      if (k > 1) opts = opts // ','
      opts = opts // '{"label":' // jq(label) // ',"description":' // jq(desc) // ',"value":' // &
             jq(utf16_truncate(vurl, 100)) // ',"emoji":{"name":' // jq(trim(nums(k))) // '}}'
      e = jnext(d, e)
    end do
    menu = row('{"type":3,"custom_id":' // jq('song_select_' // ix%user_id) // &
               ',"placeholder":"Choose a song","options":[' // opts // ']}')
    emb = '{"color":' // itoa(EMBED_COLOR) // ',"title":' // jq(T_SEARCH_RESULTS) // ',"description":' // &
          jq('Found ' // itoa(nres) // ' results for: **' // query // '**' // achar(10) // &
             'Select a song from the menu below:') // ',"footer":{"text":' // jq(F_SELECTION_EXPIRES) // '}}'
    call delete_reply(ix)
    mid = followup(ix, '{"embeds":[' // emb // '],"components":[' // menu // '],"flags":64}')
    if (len(mid) > 0) call search_set(ix%user_id, ix%token, mid, mono_ms() + SEARCH_EXPIRE_MS)
  end subroutine

  ! handleSelect (song_select_<userId>)
  subroutine select_song(ix)
    type(ix_t), intent(inout) :: ix
    character(:), allocatable :: vc, url, mid
    type(info_t) :: info
    integer :: s, pos
    if (.not. ends_with(ix%custom_id, ix%user_id)) then
      call reply_text(ix, E_SELECTION_NOT_YOURS, .true.)
      return
    end if
    call search_clear(ix%user_id)
    vc = user_voice_channel(ix)
    if (len(vc) == 0) then
      call reply_text(ix, E_NEED_VOICE, .true.)
      return
    end if
    call defer_update(ix)
    url = jstr(ix%d, jat(ix%d, jget(ix%d, ix%data, 'values'), 0))
    info = song_info(url, ix)
    if (.not. info%ok) then
      call log_error('Error handling song selection: ' // info%error)
      mid = followup(ix, ephemeral_msg(m_error_adding(info%error)))
      return
    end if
    s = ensure_queue(ix, vc)
    if (s == 0) then
      call edit_reply(ix, '{"content":' // jq(E_QUEUE_FULL) // ',"components":[]}')
      return
    end if
    if (.not. q_add_song(s, info%song)) then
      call edit_reply(ix, '{"content":' // jq(E_QUEUE_FULL) // ',"components":[]}')
      return
    end if
    pos = queues(s)%nsongs
    call log_song_request(ix, info%song, 'search', pos)
    call delete_reply(ix)
    if (pos > 1) mid = channel_send(ix%channel_id, &
      '{"embeds":[' // added_embed(info%song, pos, 'Requested by ' // ix%tag) // ']}')
  end subroutine

  subroutine autocomplete(ix)
    type(ix_t), intent(inout) :: ix
    character(*), parameter :: SUGGEST = 'https://suggestqueries.google.com/complete/search?client=firefox&ds=yt&oe=utf-8'
    type(http_resp) :: r
    type(jdoc) :: d
    character(:), allocatable :: q, choices, term, name
    integer :: o, c, k
    logical :: ok
    o = jfirst(ix%d, jget(ix%d, ix%data, 'options'))
    q = ''
    do while (o > 0)
      if (jbool(ix%d, jget(ix%d, o, 'focused'))) then
        if (jstr(ix%d, jget(ix%d, o, 'name')) /= 'query') return
        q = trim_ws(jstr(ix%d, jget(ix%d, o, 'value')))
      end if
      o = jnext(ix%d, o)
    end do
    choices = ''
    if (utf16_len(q) >= 2) then
      r = http_request('GET', SUGGEST // '&q=' // url_encode(q), timeout_ms=2000)
      if (r%status == 200 .and. jparse(d, r%body)) then
        c = jfirst(d, jat(d, 1, 1))
        k = 0
        do while (c > 0 .and. k < 7)
          term = jstr(d, c)
          if (len(term) > 0) then
            name = term
            if (utf16_len(term) > 100) then
              name = utf16_truncate(term, 97) // '...'
              term = utf16_truncate(term, 100)
            end if
            if (k > 0) choices = choices // ','
            choices = choices // '{"name":' // jq(name) // ',"value":' // jq(term) // '}'
            k = k + 1
          end if
          c = jnext(d, c)
        end do
      else
        call log_error('Autocomplete suggest failed: HTTP ' // itoa(r%status) // ' ' // r%error)
      end if
    end if
    ok = ix_callback(ix%id, ix%token, CB_AUTOCOMPLETE, '{"choices":[' // choices // ']}')
  end subroutine

  ! ================================================================ queue

  subroutine send_queue_page(ix, s, page_in, update)
    type(ix_t), intent(inout) :: ix
    integer, intent(in) :: s, page_in
    logical, intent(in) :: update
    character(:), allocatable :: desc, comps, emb
    character(32) :: parts(4)
    integer :: total, start, i, page
    call omp_set_lock(q_lock)
    associate (q => queues(s))
      total = (q%nsongs + SONGS_PER_PAGE - 1) / SONGS_PER_PAGE
      page = max(0, min(page_in, total - 1))
      start = page * SONGS_PER_PAGE
      desc = L_NOW_PLAYING // achar(10) // '[' // q%songs(1)%title // '](' // q%songs(1)%url // ') - `' // &
             q%songs(1)%duration // '`' // achar(10) // L_REQUESTED_BY // ': ' // q%songs(1)%req_tag // &
             achar(10) // achar(10)
      if (q%nsongs > 1) then
        desc = desc // L_UP_NEXT // achar(10)
        do i = start + 1, min(start + SONGS_PER_PAGE, q%nsongs)
          if (i == 1) cycle
          desc = desc // '**' // itoa(i) // '.** [' // q%songs(i)%title // '](' // q%songs(i)%url // ') - `' // &
                 q%songs(i)%duration // '`' // achar(10) // L_REQUESTED_BY // ': ' // q%songs(i)%req_tag // &
                 achar(10) // achar(10)
        end do
      else
        desc = desc // I_NO_MORE_SONGS
      end if
      parts(1) = 'Page ' // itoa(page + 1) // '/' // itoa(total)
      parts(2) = itoa(q%nsongs) // ' song(s)'
      parts(3) = 'Loop: ' // trim(q%loop)
      parts(4) = 'Volume: ' // itoa(q%volume) // '%'
    end associate
    call omp_unset_lock(q_lock)
    emb = '{"color":' // itoa(EMBED_COLOR) // ',"title":' // jq(T_QUEUE) // ',"description":' // &
          jq(utf16_truncate(desc, 4096)) // ',"footer":{"text":' // jq(footer(parts)) // '}}'
    comps = ''
    if (total > 1) comps = row( &
      '{"type":2,"style":1,"custom_id":"queue_prev_' // itoa(page) // '","label":"Previous","disabled":' // &
      trim(merge('true ', 'false', page == 0)) // '},' // &
      '{"type":2,"style":1,"custom_id":"queue_next_' // itoa(page) // '","label":"Next","disabled":' // &
      trim(merge('true ', 'false', page == total - 1)) // '}')
    if (update .or. ix%replied .or. ix%deferred) then
      call edit_reply(ix, '{"embeds":[' // emb // '],"components":[' // comps // ']}')
    else
      call reply(ix, '{"embeds":[' // emb // '],"components":[' // comps // ']}')
    end if
  end subroutine

  subroutine cmd_queue(ix)
    type(ix_t), intent(inout) :: ix
    integer :: s
    s = q_slot(ix%guild_id)
    if (s == 0) then
      call reply_text(ix, E_QUEUE_EMPTY, .true.)
    else if (queues(s)%nsongs == 0) then
      call reply_text(ix, E_QUEUE_EMPTY, .true.)
    else
      call send_queue_page(ix, s, 0, .false.)
    end if
  end subroutine

  subroutine queue_pagination(ix)
    type(ix_t), intent(inout) :: ix
    integer :: s, page, k
    logical :: ok
    character(:), allocatable :: rest
    s = q_slot(ix%guild_id)
    if (s == 0) then
      ok = ix_callback(ix%id, ix%token, CB_UPDATE, '{"content":' // jq(E_QUEUE_EMPTY) // ',"embeds":[],"components":[]}')
      return
    end if
    if (queues(s)%nsongs == 0) then
      ok = ix_callback(ix%id, ix%token, CB_UPDATE, '{"content":' // jq(E_QUEUE_EMPTY) // ',"embeds":[],"components":[]}')
      return
    end if
    rest = ix%custom_id(len('queue_') + 1:)          ! "next_3" / "prev_3"
    k = index(rest, '_')
    page = int(parse_int_strict(rest(k+1:), 0_int64))
    if (starts_with(rest, 'next')) page = page + 1
    if (starts_with(rest, 'prev')) page = page - 1
    call defer_update(ix)
    call send_queue_page(ix, s, page, .true.)
  end subroutine

  ! ================================================================ simple cmds

  subroutine cmd_nowplaying(ix)
    type(ix_t), intent(inout) :: ix
    integer :: s
    character(:), allocatable :: emb
    character(32) :: parts(3)
    s = q_slot(ix%guild_id)
    if (s == 0) then
      call reply_text(ix, E_NOTHING_PLAYING, .true.)
      return
    end if
    call omp_set_lock(q_lock)
    if (queues(s)%nsongs == 0) then
      call omp_unset_lock(q_lock)
      call reply_text(ix, E_NOTHING_PLAYING, .true.)
      return
    end if
    associate (q => queues(s), song => queues(s)%songs(1))
      parts(1) = 'Queue: ' // itoa(q%nsongs)
      parts(2) = 'Loop: ' // trim(q%loop)
      parts(3) = 'Volume: ' // itoa(q%volume) // '%'
      emb = '{"color":' // itoa(EMBED_COLOR) // ',"title":' // jq(T_NOW_PLAYING) // ',"description":' // &
            jq('[' // song%title // '](' // song%url // ')') // ',"fields":[' // &
            embed_field('Duration', song%duration, .true.) // ',' // embed_field('Channel', song%channel, .true.) // &
            ',' // embed_field('Requested by', song%req_tag, .true.) // ',' // &
            embed_field('Volume', itoa(q%volume) // '%', .true.) // ',' // &
            embed_field('Loop', trim(q%loop), .true.) // ',' // &
            embed_field('Status', status_text(q%paused), .true.) // ',' // &
            embed_field('Source', song%source, .true.) // '],"footer":{"text":' // jq(footer(parts)) // &
            '},"timestamp":' // jq(iso8601(now_ms()))
      if (len(song%thumbnail) > 0) emb = emb // ',"thumbnail":{"url":' // jq(song%thumbnail) // '}'
    end associate
    call omp_unset_lock(q_lock)
    call reply(ix, '{"embeds":[' // emb // '}]}')
  end subroutine

  function status_text(paused) result(t)
    logical, intent(in) :: paused
    character(:), allocatable :: t
    if (paused) then
      t = ST_PAUSED
    else
      t = ST_PLAYING
    end if
  end function

  subroutine cmd_help(ix)
    type(ix_t), intent(inout) :: ix
    character(*), parameter :: NL = achar(10)
    character(:), allocatable :: emb
    emb = '{"color":39423,"title":"🎵 Music Bot Commands","description":"Here are all the available commands:",' // &
      '"fields":[' // &
      embed_field('🎵 Playback', '`/pslim-play <query>` - Play a song from YouTube or search' // NL // &
        '`/pslim-pause` - Pause the current song' // NL // '`/pslim-resume` - Resume the paused song' // NL // &
        '`/pslim-skip` - Skip the current song' // NL // '`/pslim-stop` - Stop playing and clear the queue' // NL // &
        '`/pslim-leave` - Leave the voice channel', .false.) // ',' // &
      embed_field('📜 Queue Management', '`/pslim-queue` - Show the current queue' // NL // &
        '`/pslim-nowplaying` - Show the currently playing song' // NL // &
        '`/pslim-clear` - Clear all songs from the queue' // NL // &
        '`/pslim-remove <position>` - Remove a song at a specific position' // NL // &
        '`/pslim-shuffle` - Shuffle the queue', .false.) // ',' // &
      embed_field('⚙️ Settings', '`/pslim-volume <0-100>` - Set the playback volume' // NL // &
        '`/pslim-eq <preset>` - Equalizer preset (True Clean by default, flat turns it off)' // NL // &
        '`/pslim-fx <effect>` - Toggle an effect (3D, 8D, reverb...; the compressor comes with any)' // NL // &
        '`/pslim-loop <mode>` - Set loop mode (off/song/queue)', .false.) // ',' // &
      embed_field('ℹ️ Information', '`/pslim-help` - Show this help message', .false.) // &
      '],"footer":{"text":"Use slash commands (/) to interact with the bot"},"timestamp":' // jq(iso8601(now_ms())) // '}'
    call reply(ix, cmd_text('{"embeds":[' // emb // '],"flags":64}'))
  end subroutine

  subroutine cmd_control(ix)
    type(ix_t), intent(inout) :: ix
    integer :: s, pos, n
    character(:), allocatable :: err, title, mode
    logical :: ok
    s = q_slot(ix%guild_id)
    if (ix%name == 'pslim-leave' .and. s == 0) then
      call reply_text(ix, E_BOT_NOT_IN_VOICE, .true.)
      return
    end if
    err = voice_error(ix, s)
    if (len(err) > 0) then
      call reply_text(ix, err, .true.)
      return
    end if
    n = queues(s)%nsongs
    select case (ix%name)
    case ('pslim-skip')
      if (n == 0) then
        call reply_text(ix, E_NOTHING_PLAYING, .true.)
        return
      end if
      title = queues(s)%songs(1)%title
      ok = q_skip(s)
      if (n == 1) then
        call reply_text(ix, m_skipped_last_title(title), .false.)
      else
        call reply_text(ix, m_skipped_title(title), .false.)
      end if
    case ('pslim-stop')
      call q_stop(s)
      call reply_text(ix, S_STOPPED, .false.)
    case ('pslim-pause')
      if (queues(s)%paused) then
        call reply_text(ix, E_ALREADY_PAUSED, .true.)
      else if (.not. queues(s)%playing) then
        call reply_text(ix, E_NOTHING_PLAYING, .true.)
      else if (.not. q_pause(s)) then
        call reply_text(ix, E_ALREADY_PAUSED, .true.)
      else
        call reply_text(ix, S_PAUSED, .false.)
      end if
    case ('pslim-resume')
      if (.not. queues(s)%paused) then
        call reply_text(ix, E_ALREADY_PLAYING, .true.)
      else if (.not. q_resume(s)) then
        call reply_text(ix, E_ALREADY_PLAYING, .true.)
      else
        call reply_text(ix, S_RESUMED, .false.)
      end if
    case ('pslim-loop')
      mode = opt_str(ix, 'mode')
      if (mode /= 'song' .and. mode /= 'queue') mode = 'off'
      call q_set_loop(s, mode)
      call reply_text(ix, m_loop_status(mode), .false.)
    case ('pslim-volume')
      pos = max(0, min(100, opt_int(ix, 'level')))
      call q_set_volume(s, pos)
      call reply_text(ix, m_volume_set(pos), .false.)
    case ('pslim-eq')
      pos = max(EQ_FLAT, eq_find(opt_str(ix, 'preset')))
      if (cfg_opus_passthrough) then
        call reply_text(ix, E_EQ_PASSTHROUGH, .true.)
      else
        call q_set_eq(s, pos)
        call reply_text(ix, m_eq_set(pos), .false.)
      end if
    case ('pslim-fx')                         ! toggles one effect; 'off' clears all
      mode = opt_str(ix, 'effect')
      if (cfg_opus_passthrough) then
        call reply_text(ix, E_FX_PASSTHROUGH, .true.)
      else
        pos = 0
        if (mode /= 'off') pos = ieor(queues(s)%fx, fx_mask_from_key(mode))
        call q_set_fx(s, pos)
        call reply_text(ix, m_fx_set(pos), .false.)
      end if
    case ('pslim-shuffle')
      if (n <= 2) then
        call reply_text(ix, E_NOT_ENOUGH_SHUFFLE, .true.)
      else
        ok = q_shuffle(s)
        call reply_text(ix, S_SHUFFLED, .false.)
      end if
    case ('pslim-remove')
      pos = opt_int(ix, 'position')
      if (pos == 1) then
        call reply_text(ix, E_CANNOT_REMOVE_CURRENT, .true.)
      else if (pos > n .or. pos < 1) then
        call reply_text(ix, m_invalid_position(n), .true.)
      else
        title = q_remove(s, pos - 1, ok)
        if (ok) then
          call reply_text(ix, m_removed(title, pos), .false.)
        else
          call reply_text(ix, E_FAILED_REMOVE, .true.)
        end if
      end if
    case ('pslim-clear')
      if (n <= 1) then
        call reply_text(ix, E_NO_SONGS_TO_CLEAR, .true.)
      else
        call q_clear(s)
        call reply_text(ix, m_cleared(n - 1), .false.)
      end if
    case ('pslim-leave')
      call q_delete(s)
      call reply_text(ix, S_LEFT_VOICE, .false.)
    end select
  end subroutine

  ! ================================================================ buttons

  subroutine button_requeue(ix)
    type(ix_t), intent(inout) :: ix
    character(:), allocatable :: vc
    integer :: s
    logical :: ok
    vc = user_voice_channel(ix)
    if (len(vc) == 0) then
      call reply_text(ix, E_NEED_VOICE_REQUEUE, .true.)
      return
    end if
    s = q_slot(ix%guild_id)
    if (s == 0) then
      call reply_text(ix, E_NO_SONG_TO_REQUEUE, .true.)
      return
    end if
    if (queues(s)%nsongs >= cfg_max_queue) then
      call reply_text(ix, E_QUEUE_FULL_REQUEUE, .true.)
      return
    end if
    if (q_requeue_last(s)) then
      call reply_text(ix, m_requeued(queues(s)%nsongs), .true.)
      ok = channel_edit(ix%channel_id, jstr(ix%d, jpath(ix%d, 1, 'message.id')), '{"components":[]}')
    else
      call reply_text(ix, E_NO_SONG_TO_REQUEUE, .true.)
    end if
  end subroutine

  subroutine button_control(ix)
    type(ix_t), intent(inout) :: ix
    character(:), allocatable :: vc
    integer :: s, n
    logical :: ok
    vc = user_voice_channel(ix)
    if (len(vc) == 0) then
      call reply_text(ix, E_NEED_VOICE_CONTROLS, .true.)
      return
    end if
    s = q_slot(ix%guild_id)
    if (s == 0) then
      call reply_text(ix, E_NOTHING_PLAYING, .true.)
      return
    end if
    if (trim(queues(s)%voice_channel) /= vc) then
      call reply_text(ix, E_NOT_SAME_VOICE_CONTROLS, .true.)
      return
    end if
    n = queues(s)%nsongs
    if (starts_with(ix%custom_id, 'pause_')) then
      if (queues(s)%paused) then
        if (q_resume(s)) then
          call reply_text(ix, S_RESUMED, .true.)
        else
          call reply_text(ix, E_ALREADY_PLAYING, .true.)
        end if
      else
        if (q_pause(s)) then
          call reply_text(ix, S_PAUSED, .true.)
        else
          call reply_text(ix, E_ALREADY_PAUSED, .true.)
        end if
      end if
    else if (starts_with(ix%custom_id, 'skip_')) then
      if (n > 1) then
        ok = q_skip(s)
        call reply_text(ix, S_SKIPPED, .true.)
      else if (n == 1) then
        ok = q_skip(s)
        call reply_text(ix, S_SKIPPED_LAST, .true.)
      else
        call reply_text(ix, E_NO_MORE_SONGS, .true.)
      end if
    else if (starts_with(ix%custom_id, 'stop_')) then
      call q_stop(s)
      call reply_text(ix, S_STOPPED, .true.)
    else if (starts_with(ix%custom_id, 'queue_')) then
      call cmd_queue(ix)
    else
      ! settings buttons: the refreshed Now Playing card is the feedback
      if (.not. ix%deferred) call defer_update(ix)
      if (jstr(ix%d, jpath(ix%d, 1, 'message.id')) == trim(queues(s)%np_msg)) queues(s)%card_token = ix%token
      if (starts_with(ix%custom_id, 'voldown_')) then
        call q_set_volume(s, max(0, queues(s)%volume - VOLUME_STEP))
      else if (starts_with(ix%custom_id, 'volup_')) then
        call q_set_volume(s, min(100, queues(s)%volume + VOLUME_STEP))
      else if (starts_with(ix%custom_id, 'loop_')) then
        select case (trim(queues(s)%loop))      ! off -> song -> queue -> off
        case ('off');  call q_set_loop(s, 'song')
        case ('song'); call q_set_loop(s, 'queue')
        case default;  call q_set_loop(s, 'off')
        end select
      else if (starts_with(ix%custom_id, 'shuffle_')) then
        if (n > 2) ok = q_shuffle(s)
      else if (starts_with(ix%custom_id, 'clear_')) then
        if (n > 1) call q_clear(s)
      else if (starts_with(ix%custom_id, 'eq_')) then
        call q_set_eq(s, max(EQ_FLAT, eq_find(jstr(ix%d, jat(ix%d, jget(ix%d, ix%data, 'values'), 0)))))
      else if (starts_with(ix%custom_id, 'fx_')) then
        call q_set_fx(s, selected_fx(ix))
      end if
      queues(s)%card_token = ''                ! unused when nothing visible changed
    end if
  end subroutine

  ! ================================================================ dispatch

  subroutine handle_interaction(payload)
    character(*), intent(in) :: payload
    type(ix_t) :: ix
    logical :: ok
    integer :: lk
    integer(int64) :: t0
    character(:), allocatable :: label, cid
    real :: r

    call parse_ix(ix, payload, ok)
    if (.not. ok) then
      call log_warn('Could not parse interaction payload')
      return
    end if
    ! handlers use the canonical pslim-* names whatever the configured prefix
    if (starts_with(ix%name, cfg_cmd_prefix // '-')) ix%name = 'pslim-' // ix%name(len(cfg_cmd_prefix) + 2:)
    if (ix%itype == 4) then           ! autocomplete: no queue access, no lock
      if (ix%name == 'pslim-play') call autocomplete(ix)
      return
    end if
    if (ix%itype /= 2 .and. ix%itype /= 3) return
    label = ix%name
    if (len(label) == 0) label = ix%custom_id
    if (len(label) == 0) label = 'unknown'
    call random_number(r)
    cid = i64toa(now_ms()) // '-' // itoa(int(r * 1000000))
    call log_info('Interaction start (' // label // ') {"correlationId":"' // cid // '","guildId":"' // &
                  ix%guild_id // '"}')
    t0 = mono_ms()

    ! settings on the card are acknowledged before waiting for the guild lock:
    ! Discord drops interactions not answered within 3 s
    if (ix%itype == 3 .and. is_setting(ix%custom_id)) call defer_update(ix)
    lk = oplock_for(ix%guild_id)
    call omp_set_lock(oplock(lk))
    if (ix%itype == 3) then
      if (int(jint(ix%d, jget(ix%d, ix%data, 'component_type'))) == 3) then
        if (starts_with(ix%custom_id, 'song_select_')) call select_song(ix)
        if (starts_with(ix%custom_id, 'eq_') .or. starts_with(ix%custom_id, 'fx_')) call button_control(ix)
      else if (starts_with(ix%custom_id, 'requeue_')) then
        call button_requeue(ix)
      else if (starts_with(ix%custom_id, 'queue_prev_') .or. starts_with(ix%custom_id, 'queue_next_')) then
        call queue_pagination(ix)
      else if (starts_with(ix%custom_id, 'pause_') .or. starts_with(ix%custom_id, 'skip_') .or. &
               starts_with(ix%custom_id, 'stop_') .or. starts_with(ix%custom_id, 'queue_') .or. &
               starts_with(ix%custom_id, 'voldown_') .or. starts_with(ix%custom_id, 'volup_') .or. &
               starts_with(ix%custom_id, 'loop_') .or. starts_with(ix%custom_id, 'shuffle_') .or. &
               starts_with(ix%custom_id, 'clear_')) then
        call button_control(ix)
      end if
    else
      select case (ix%name)
      case ('pslim-play');       call cmd_play(ix)
      case ('pslim-queue');      call cmd_queue(ix)
      case ('pslim-nowplaying'); call cmd_nowplaying(ix)
      case ('pslim-help');       call cmd_help(ix)
      case ('pslim-skip', 'pslim-stop', 'pslim-pause', 'pslim-resume', 'pslim-loop', 'pslim-volume', &
            'pslim-eq', 'pslim-shuffle', 'pslim-remove', 'pslim-clear', 'pslim-leave')
        call cmd_control(ix)
      case default
        call log_warn('Command not found: ' // ix%name)
      end select
    end if
    if (.not. ix%replied .and. .not. ix%deferred .and. ix%itype == 2 .and. &
        ix%name /= 'pslim-play') then
      ! a handler bailed out without answering: same fallback as the JS catch
      call reply_text(ix, E_EXECUTING, .true.)
    end if
    call omp_unset_lock(oplock(lk))
    call log_info('Interaction complete (' // label // ') in ' // i64toa(mono_ms() - t0) // 'ms {"correlationId":"' // &
                  cid // '"}')
  end subroutine

  ! ================================================================ registration

  function commands_json() result(j)
    character(:), allocatable :: j
    j = '[' // &
      '{"name":"pslim-clear","description":"Clear all songs from the queue except the current one","type":1},' // &
      '{"name":"pslim-eq","description":"Set the equalizer preset","type":1,"options":[{"type":3,' // &
        '"name":"preset","description":"Equalizer preset","required":true,"choices":[' // eq_choices() // ']}]},' // &
      '{"name":"pslim-fx","description":"Toggle an audio effect (they stack)","type":1,"options":[{"type":3,' // &
        '"name":"effect","description":"Effect to toggle","required":true,"choices":[' // fx_choices() // ']}]},' // &
      '{"name":"pslim-help","description":"Show all available commands","type":1},' // &
      '{"name":"pslim-leave","description":"Leave the voice channel","type":1},' // &
      '{"name":"pslim-loop","description":"Set loop mode","type":1,"options":[{"type":3,"name":"mode",' // &
        '"description":"Loop mode","required":true,"choices":[{"name":"Off","value":"off"},' // &
        '{"name":"Song","value":"song"},{"name":"Queue","value":"queue"}]}]},' // &
      '{"name":"pslim-nowplaying","description":"Show the currently playing song","type":1},' // &
      '{"name":"pslim-pause","description":"Pause the current song","type":1},' // &
      '{"name":"pslim-play","description":"Play music from YouTube or YouTube Music","type":1,"options":[' // &
        '{"type":3,"name":"query","description":"YouTube URL or search query","required":true,"autocomplete":true}]},' // &
      '{"name":"pslim-queue","description":"Show the current music queue","type":1},' // &
      '{"name":"pslim-remove","description":"Remove a song from the queue","type":1,"options":[' // &
        '{"type":4,"name":"position","description":"Position of the song in the queue (use /pslim-queue to see ' // &
        'positions)","required":true,"min_value":1}]},' // &
      '{"name":"pslim-resume","description":"Resume the paused song","type":1},' // &
      '{"name":"pslim-shuffle","description":"Shuffle the queue","type":1},' // &
      '{"name":"pslim-skip","description":"Skip the current song","type":1},' // &
      '{"name":"pslim-stop","description":"Stop playing music and clear the queue","type":1},' // &
      '{"name":"pslim-volume","description":"Adjust the playback volume","type":1,"options":[' // &
        '{"type":4,"name":"level","description":"Volume level (0-100)","required":true,"min_value":0,' // &
        '"max_value":100}]}' // &
      ']'
  end function

  function eq_choices() result(j)
    character(:), allocatable :: j
    integer :: p
    j = ''
    do p = 1, EQ_NPRESETS
      if (p > 1) j = j // ','
      j = j // '{"name":' // jq(trim(EQ_NAMES(p))) // ',"value":' // jq(trim(EQ_KEYS(p))) // '}'
    end do
  end function

  function fx_choices() result(j)
    character(:), allocatable :: j
    integer :: k
    j = ''
    do k = 1, FX_N
      j = j // '{"name":' // jq(trim(FX_NAMES(k))) // ',"value":' // jq(trim(FX_KEYS(k))) // '},'
    end do
    j = j // '{"name":"Quitar todos","value":"off"}'
  end function

  logical function is_setting(cid)
    character(*), intent(in) :: cid
    is_setting = starts_with(cid, 'voldown_') .or. starts_with(cid, 'volup_') .or. starts_with(cid, 'loop_') .or. &
                 starts_with(cid, 'shuffle_') .or. starts_with(cid, 'clear_') .or. starts_with(cid, 'eq_') .or. &
                 starts_with(cid, 'fx_')
  end function

  ! Bitmask of every value ticked in the effects menu (none = all off).
  integer function selected_fx(ix) result(m)
    type(ix_t), intent(inout) :: ix
    integer :: vals, k
    m = 0
    vals = jget(ix%d, ix%data, 'values')
    if (vals <= 0) return
    do k = 0, jlen(ix%d, vals) - 1
      m = ior(m, fx_mask_from_key(jstr(ix%d, jat(ix%d, vals, k))))
    end do
  end function

  ! Global registration, or guild-only when COMMAND_GUILD_ID is set (shows up
  ! instantly; the global set is cleared so commands are not listed twice).
  logical function register_commands()
    type(http_resp) :: r
    character(:), allocatable :: gid
    gid = trim_ws(getenv_str('COMMAND_GUILD_ID'))
    if (len(gid) > 0) then
      r = api_call('PUT', '/applications/' // cfg_client_id // '/guilds/' // gid // '/commands', &
                   cmd_text(commands_json()))
      register_commands = ok_status(r%status)
      if (register_commands) r = api_call('PUT', '/applications/' // cfg_client_id // '/commands', '[]')
      call log_info('Slash commands registered in guild ' // gid)
    else
      r = api_call('PUT', '/applications/' // cfg_client_id // '/commands', cmd_text(commands_json()))
      register_commands = ok_status(r%status)
    end if
  end function

end module commands
