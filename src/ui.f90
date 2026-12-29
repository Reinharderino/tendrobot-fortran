! User-facing text (same Spanish strings as messages.js) and the JSON
! builders for embeds, buttons and the Now Playing card.
module ui
  use iso_fortran_env, only: int64
  use strs
  use json, only: jq
  use timeutil, only: iso8601, now_ms
  use state, only: song_t, queue_t
  use config, only: cfg_opus_passthrough
  use equalizer, only: EQ_NPRESETS, EQ_CLEAN, EQ_KEYS, EQ_NAMES, EQ_EMOJI, EQ_DESC
  use effects, only: FX_N, FX_KEYS, FX_NAMES, FX_EMOJI, FX_DESC, fx_has
  implicit none
  private

  integer, parameter, public :: EMBED_COLOR = 11620095      ! 0xb14eff

  ! ---- errors
  character(*), parameter, public :: &
    E_NEED_VOICE = '❌ Debes estar en un canal de voz para usar este comando.', &
    E_NEED_VOICE_PLAY = '❌ Debes estar en un canal de voz para reproducir música.', &
    E_NEED_VOICE_REQUEUE = '❌ Debes estar en un canal de voz para volver a agregar la canción.', &
    E_NEED_VOICE_CONTROLS = '❌ Debes estar en un canal de voz para usar los controles.', &
    E_NOT_SAME_VOICE = '❌ Debes estar en el mismo canal de voz que el bot.', &
    E_NOT_SAME_VOICE_CONTROLS = '❌ Solo los usuarios en el mismo canal de voz pueden usar los controles.', &
    E_NOTHING_PLAYING = '❌ No hay nada en reproducción.', &
    E_QUEUE_EMPTY = '❌ La cola está vacía.', &
    E_QUEUE_FULL = '❌ La cola está llena. Espera a que se reproduzcan algunas canciones.', &
    E_QUEUE_FULL_REQUEUE = '❌ La cola está llena. No se pueden agregar más canciones.', &
    E_NO_MORE_SONGS = '❌ No quedan más canciones en la cola.', &
    E_NO_SONG_TO_REQUEUE = '❌ No hay ninguna canción reciente para volver a agregar.', &
    E_INVALID_URL = '❌ El enlace de YouTube no es válido.', &
    E_NO_VIDEOS_PLAYLIST = '❌ La playlist no contiene videos.', &
    E_NO_RESULTS = '❌ No se encontraron resultados.', &
    E_SELECTION_NOT_YOURS = '❌ Solo el usuario que ejecutó el comando puede usar este menú.', &
    E_SELECTION_EXPIRED = '⌛ La selección expiró. Usa /pslim-play nuevamente.', &
    E_CANNOT_REMOVE_CURRENT = '❌ No puedes eliminar la canción en reproducción. Usa /pslim-skip.', &
    E_FAILED_REMOVE = '❌ No se pudo eliminar la canción.', &
    E_NOT_ENOUGH_SHUFFLE = '❌ No hay suficientes canciones para mezclar.', &
    E_NO_SONGS_TO_CLEAR = '❌ No hay canciones para limpiar.', &
    E_ALREADY_PAUSED = '⏸️ La reproducción ya está en pausa.', &
    E_ALREADY_PLAYING = '▶️ La reproducción ya está activa.', &
    E_BOT_NOT_IN_VOICE = '❌ No estoy conectado a ningún canal de voz.', &
    E_PERMISSION = '❌ No tengo permisos para conectarme o hablar en el canal de voz.', &
    E_PROCESSING_SELECTION = '❌ Error al procesar la selección.', &
    E_PROCESSING_ACTION = '❌ Error al procesar la acción.', &
    E_PROCESSING_ACTION_GENERIC = '❌ Ocurrió un error al procesar la acción.', &
    E_EXECUTING = '❌ Error al ejecutar el comando.', &
    E_REQUEUE = '❌ No se pudo volver a agregar la canción.', &
    E_EQ_PASSTHROUGH = '❌ El ecualizador no está disponible con OPUS_PASSTHROUGH activado.', &
    E_FX_PASSTHROUGH = '❌ Los efectos no están disponibles con OPUS_PASSTHROUGH activado.'

  ! ---- info / success
  character(*), parameter, public :: &
    I_LOADING_PLAYLIST = '📝 Cargando playlist...', &
    I_SEARCHING = '🔍 Buscando...', &
    I_NO_MORE_SONGS = '*No quedan más canciones en la cola.*', &
    I_QUEUE_LIMIT = '⚠️ Se alcanzó el límite de la cola. Las canciones restantes no se agregaron.', &
    S_PAUSED = '⏸️ Reproducción pausada.', &
    S_RESUMED = '▶️ Reproducción reanudada.', &
    S_SKIPPED = '⏭️ Canción saltada.', &
    S_SKIPPED_LAST = '⏭️ Última canción saltada.', &
    S_STOPPED = '⏹️ Reproducción detenida y cola limpiada.', &
    S_SHUFFLED = '🔀 Cola mezclada.', &
    S_LEFT_VOICE = '👋 Desconectado del canal de voz.'

  character(*), parameter, public :: &
    T_NOW_PLAYING = '🎵 Reproduciendo ahora', &
    T_QUEUE = '📜 Cola de reproducción', &
    T_ADDED = '✅ Agregada a la cola', &
    T_PLAYLIST_ADDED = '✅ Playlist agregada', &
    T_SEARCH_RESULTS = '🔍 Resultados de búsqueda', &
    ST_PLAYING = '▶️ Reproduciendo', &
    ST_PAUSED = '⏸️ En pausa', &
    F_SELECTION_EXPIRES = 'La selección expira en 60 segundos.', &
    L_NOW_PLAYING = '**Reproduciendo ahora:**', &
    L_UP_NEXT = '**A continuación:**', &
    L_REQUESTED_BY = 'Solicitada por'

  character(*), parameter :: B_PAUSE = '⏸️ Pausar', B_RESUME = '▶️ Reanudar', B_SKIP = '⏭️ Saltar', &
    B_STOP = '⏹️ Detener', B_QUEUE = '📜 Cola', B_REQUEUE = '🔁 Volver a agregar', &
    B_VOL_DOWN = '🔉 -10', B_VOL_UP = '🔊 +10', B_SHUFFLE = '🔀 Mezclar', B_CLEAR = '🧹 Limpiar'
  integer, parameter, public :: VOLUME_STEP = 10

  integer, parameter, public :: BS_PRIMARY = 1, BS_SECONDARY = 2, BS_SUCCESS = 3, BS_DANGER = 4

  public :: m_invalid_position, m_error_adding, m_error_playing, m_alternative, m_error_generic, m_failed_info
  public :: m_disconnect_idle, m_requeued, m_cleared, m_skipped_title, m_skipped_last_title
  public :: m_removed, m_loop_status, m_volume_set, m_eq_set, eq_label, m_fx_set
  public :: format_duration, parse_duration, footer, button, row, embed_field
  public :: now_playing_embed, control_buttons, requeue_button, progress_bar, loop_emoji, loop_label
  public :: content_msg, ephemeral_msg

contains

  function m_invalid_position(count) result(t)
    integer, intent(in) :: count
    character(:), allocatable :: t
    t = '❌ Posición inválida. La cola tiene ' // itoa(count) // ' canción(es).'
  end function
  function m_error_adding(msg) result(t)
    character(*), intent(in) :: msg
    character(:), allocatable :: t
    t = '❌ Error al agregar la canción: ' // msg
  end function
  function m_error_playing(title, msg, hint) result(t)
    character(*), intent(in) :: title, msg, hint
    character(:), allocatable :: t
    t = '❌ Error al reproducir **' // title // '**: ' // msg // hint
  end function
  function m_alternative(title, alt_title, alt_channel) result(t)
    character(*), intent(in) :: title, alt_title, alt_channel
    character(:), allocatable :: t
    t = '🔁 **' // title // '** no está disponible desde aquí; suena otra subida: **' // alt_title // '**'
    if (len(alt_channel) > 0) t = t // ' (' // alt_channel // ')'
  end function
  function m_error_generic(msg) result(t)
    character(*), intent(in) :: msg
    character(:), allocatable :: t
    t = '❌ Error: ' // msg
  end function
  function m_failed_info(msg) result(t)
    character(*), intent(in) :: msg
    character(:), allocatable :: t
    t = 'No se pudo obtener la información del video: ' // msg
  end function
  function m_disconnect_idle(minutes) result(t)
    integer, intent(in) :: minutes
    character(:), allocatable :: t
    t = '⏸️ Desconectado por inactividad (' // itoa(minutes) // ' minuto' // &
        merge('s', ' ', minutes /= 1) // ' sin reproducción).'
    t = replace_all(t, 'minuto  sin', 'minuto sin')
  end function
  function m_requeued(pos) result(t)
    integer, intent(in) :: pos
    character(:), allocatable :: t
    t = '🔁 Canción agregada a la cola (posición #' // itoa(pos) // ').'
  end function
  function m_cleared(count) result(t)
    integer, intent(in) :: count
    character(:), allocatable :: t
    t = '🗑️ Se eliminaron ' // itoa(count) // ' canción(es) de la cola.'
  end function
  function m_skipped_title(title) result(t)
    character(*), intent(in) :: title
    character(:), allocatable :: t
    t = '⏭️ Saltada: **' // title // '**'
  end function
  function m_skipped_last_title(title) result(t)
    character(*), intent(in) :: title
    character(:), allocatable :: t
    t = '⏭️ Saltada: **' // title // '** (última de la cola).'
  end function
  function m_removed(title, pos) result(t)
    character(*), intent(in) :: title
    integer, intent(in) :: pos
    character(:), allocatable :: t
    t = '🗑️ **' // title // '** eliminada de la posición ' // itoa(pos) // '.'
  end function
  function m_loop_status(mode) result(t)
    character(*), intent(in) :: mode
    character(:), allocatable :: t
    select case (mode)
    case ('song');  t = '🔂 Loop activado: canción actual'
    case ('queue'); t = '🔁 Loop activado: cola completa'
    case default;   t = '➡️ Loop desactivado'
    end select
  end function
  function m_volume_set(v) result(t)
    integer, intent(in) :: v
    character(:), allocatable :: t
    t = '🔊 Volumen ajustado a ' // itoa(v) // '%.'
  end function

  function m_eq_set(p) result(t)
    integer, intent(in) :: p
    character(:), allocatable :: t
    t = '🎚️ Ecualizador: ' // eq_label(p) // '.'
  end function

  function m_fx_set(mask) result(t)
    integer, intent(in) :: mask
    character(:), allocatable :: t
    integer :: k
    t = ''
    do k = 1, FX_N
      if (.not. fx_has(mask, k)) cycle
      if (len(t) > 0) t = t // ' + '
      t = t // trim(FX_EMOJI(k)) // ' ' // trim(FX_NAMES(k))
    end do
    if (len(t) == 0) t = 'ninguno'
    t = '✨ Efectos: ' // t // '.'
  end function

  function eq_label(p) result(t)
    integer, intent(in) :: p
    character(:), allocatable :: t
    t = trim(EQ_EMOJI(p)) // ' ' // trim(EQ_NAMES(p))
  end function

  function loop_emoji(mode) result(t)
    character(*), intent(in) :: mode
    character(:), allocatable :: t
    select case (mode)
    case ('song');  t = '🔂'
    case ('queue'); t = '🔁'
    case default;   t = '➡️'
    end select
  end function

  function loop_label(mode) result(t)
    character(*), intent(in) :: mode
    character(:), allocatable :: t
    select case (mode)
    case ('song');  t = 'canción'
    case ('queue'); t = 'cola'
    case default;   t = 'sin loop'
    end select
  end function

  ! ---------------------------------------------------------------- helpers
  function content_msg(text) result(j)
    character(*), intent(in) :: text
    character(:), allocatable :: j
    j = '{"content":' // jq(text) // '}'
  end function

  function ephemeral_msg(text) result(j)
    character(*), intent(in) :: text
    character(:), allocatable :: j
    j = '{"content":' // jq(text) // ',"flags":64}'
  end function

  ! M:SS or H:MM:SS
  function format_duration(seconds) result(t)
    integer, intent(in) :: seconds
    character(:), allocatable :: t
    integer :: h, m, s
    h = seconds / 3600
    m = mod(seconds, 3600) / 60
    s = mod(seconds, 60)
    if (h > 0) then
      t = itoa(h) // ':' // pad2(m) // ':' // pad2(s)
    else
      t = itoa(m) // ':' // pad2(s)
    end if
  end function

  integer function parse_duration(d)
    character(*), intent(in) :: d
    integer(int64) :: p(3)
    integer :: n, i, j
    logical :: ok
    n = 0
    i = 1
    parse_duration = 0
    do while (i <= len(d) .and. n < 3)
      j = index(d(i:), ':')
      n = n + 1
      if (j == 0) then
        call parse_int(d(i:), p(n), ok)
        i = len(d) + 1
      else
        call parse_int(d(i:i+j-2), p(n), ok)
        i = i + j
      end if
    end do
    if (n == 3) then
      parse_duration = int(p(1) * 3600 + p(2) * 60 + p(3))
    else if (n == 2) then
      parse_duration = int(p(1) * 60 + p(2))
    end if
  end function

  function footer(parts) result(t)
    character(*), intent(in) :: parts(:)
    character(:), allocatable :: t
    integer :: i
    t = ''
    do i = 1, size(parts)
      if (len_trim(parts(i)) == 0) cycle
      if (len(t) > 0) t = t // ' • '
      t = t // trim(parts(i))
    end do
  end function

  function embed_field(name, value, inline) result(j)
    character(*), intent(in) :: name, value
    logical, intent(in) :: inline
    character(:), allocatable :: j
    j = '{"name":' // jq(name) // ',"value":' // jq(value) // ',"inline":' // merge('true ', 'false', inline)
    j = trim(j) // '}'
  end function

  ! "⏸️ Pausar" -> emoji + label, like splitEmojiAndLabel()
  function button(custom_id, text, style, disabled) result(j)
    character(*), intent(in) :: custom_id, text
    integer, intent(in) :: style
    logical, intent(in) :: disabled
    character(:), allocatable :: j, emoji, label
    integer :: k
    k = index(text, ' ')
    if (k > 1 .and. k < len(text)) then
      emoji = text(1:k-1)
      label = trim_ws(text(k+1:))
    else
      emoji = ''
      label = text
    end if
    j = '{"type":2,"style":' // itoa(style) // ',"custom_id":' // jq(custom_id)
    if (len(emoji) > 0) j = j // ',"emoji":{"name":' // jq(emoji) // '}'
    if (len(label) > 0) j = j // ',"label":' // jq(label)
    if (disabled) then
      j = j // ',"disabled":true}'
    else
      j = j // ',"disabled":false}'
    end if
  end function

  function row(components) result(j)
    character(*), intent(in) :: components
    character(:), allocatable :: j
    j = '{"type":1,"components":[' // components // ']}'
  end function

  ! ▶️ `1:23` ━━━━━━●─────────── `3:45`; 18 cells so it stays on one line on phones.
  function progress_bar(current, total, paused) result(t)
    real, intent(in) :: current
    integer, intent(in) :: total
    logical, intent(in) :: paused
    character(:), allocatable :: t, icon, pos
    integer, parameter :: L = 18
    integer :: knob
    if (paused) then
      icon = '⏸️'
    else
      icon = '▶️'
    end if
    pos = '`' // format_duration(int(max(0.0, current))) // '`'
    if (total <= 0) then
      t = icon // ' ' // pos // '  🔴 **EN VIVO**'
      return
    end if
    if (current >= real(total)) then
      t = icon // ' ' // pos // ' ' // repeat_str('━', L) // ' `' // format_duration(total) // '`'
      return
    end if
    knob = min(L, 1 + floor(max(0.0, current / real(total)) * L))
    t = icon // ' ' // pos // ' ' // repeat_str('━', knob - 1) // '●' // repeat_str('─', L - knob) // &
        ' `' // format_duration(total) // '`'
  end function

  ! Row 1: playback (pause, skip, stop, queue). Row 2: volume, loop, shuffle, clear.
  ! Rows 3-4: equalizer preset and effects menus (raw PCM mode only).
  function control_buttons(q) result(j)
    type(queue_t), intent(in) :: q
    character(:), allocatable :: j, g, pause, loop
    logical :: novol
    g = trim(q%guild_id)
    if (q%paused) then
      pause = button('pause_' // g, B_RESUME, BS_SUCCESS, .not. q%playing)
    else
      pause = button('pause_' // g, B_PAUSE, BS_PRIMARY, .not. q%playing)
    end if
    if (trim(q%loop) == 'off') then
      loop = button('loop_' // g, loop_emoji('off') // ' Loop', BS_SECONDARY, .false.)
    else
      loop = button('loop_' // g, loop_emoji(trim(q%loop)) // ' Loop: ' // loop_label(trim(q%loop)), &
                    BS_SUCCESS, .false.)
    end if
    novol = cfg_opus_passthrough            ! passthrough has no inline volume
    j = row(pause // ',' // button('skip_' // g, B_SKIP, BS_PRIMARY, q%nsongs <= 1) // ',' // &
            button('stop_' // g, B_STOP, BS_DANGER, .false.) // ',' // &
            button('queue_' // g, B_QUEUE, BS_SECONDARY, .false.)) // ',' // &
        row(button('voldown_' // g, B_VOL_DOWN, BS_SECONDARY, novol .or. q%volume <= 0) // ',' // &
            button('volup_' // g, B_VOL_UP, BS_SECONDARY, novol .or. q%volume >= 100) // ',' // &
            loop // ',' // &
            button('shuffle_' // g, B_SHUFFLE, BS_SECONDARY, q%nsongs <= 2) // ',' // &
            button('clear_' // g, B_CLEAR, BS_SECONDARY, q%nsongs <= 1))
    if (.not. novol) j = j // ',' // row(eq_menu(q)) // ',' // row(fx_menu(q))
  end function

  function eq_menu(q) result(j)
    type(queue_t), intent(in) :: q
    character(:), allocatable :: j
    integer :: p
    j = '{"type":3,"custom_id":' // jq('eq_' // trim(q%guild_id)) // ',"placeholder":"🎚️ Ecualizador","options":['
    do p = 1, EQ_NPRESETS
      if (p > 1) j = j // ','
      j = j // '{"label":' // jq(trim(EQ_NAMES(p))) // ',"value":' // jq(trim(EQ_KEYS(p))) // &
          ',"description":' // jq(trim(EQ_DESC(p))) // ',"emoji":{"name":' // jq(trim(EQ_EMOJI(p))) // '}'
      if (p == q%eq) j = j // ',"default":true'
      j = j // '}'
    end do
    j = j // ']}'
  end function
  ! Multi-select: whatever is ticked when the menu closes is the new set.
  function fx_menu(q) result(j)
    type(queue_t), intent(in) :: q
    character(:), allocatable :: j
    integer :: k
    j = '{"type":3,"custom_id":' // jq('fx_' // trim(q%guild_id)) // ',"placeholder":"✨ Efectos (puedes combinar)",' // &
        '"min_values":0,"max_values":' // itoa(FX_N) // ',"options":['
    do k = 1, FX_N
      if (k > 1) j = j // ','
      j = j // '{"label":' // jq(trim(FX_NAMES(k))) // ',"value":' // jq(trim(FX_KEYS(k))) // &
          ',"description":' // jq(trim(FX_DESC(k))) // ',"emoji":{"name":' // jq(trim(FX_EMOJI(k))) // '}'
      if (fx_has(q%fx, k)) j = j // ',"default":true'
      j = j // '}'
    end do
    j = j // ']}'
  end function

  function requeue_button(guild_id) result(j)
    character(*), intent(in) :: guild_id
    character(:), allocatable :: j
    j = row(button('requeue_' // trim(guild_id), B_REQUEUE, BS_SECONDARY, .false.))
  end function

  function now_playing_embed(song, q, elapsed) result(j)
    type(song_t), intent(in) :: song
    type(queue_t), intent(in) :: q
    real, intent(in) :: elapsed
    character(:), allocatable :: j, meta, desc, tag
    character(128) :: parts(4)
    integer :: k
    tag = song%req_tag
    if (len(tag) == 0) tag = 'desconocido'
    if (len(song%channel) > 0) then
      meta = '**' // song%channel // '**  •  `' // song%duration // '`'
    else
      meta = '`' // song%duration // '`'
    end if
    desc = meta // achar(10) // achar(10) // progress_bar(elapsed, q%song_duration, q%paused)
    if (q%nsongs > 1) then
      associate (nx => q%songs(2))
        if (len(nx%url) > 0) then
          desc = desc // achar(10) // achar(10) // L_UP_NEXT // ' [' // nx%title // '](' // nx%url // ')'
        else
          desc = desc // achar(10) // achar(10) // L_UP_NEXT // ' ' // nx%title
        end if
      end associate
    end if
    j = '{"color":' // itoa(EMBED_COLOR) // ',"author":{"name":' // jq('Reproduciendo ahora  •  ' // tag)
    if (len(song%req_avatar) > 0) j = j // ',"icon_url":' // jq(song%req_avatar)
    j = j // '},"title":' // jq(song%title)
    if (len(song%url) > 0) j = j // ',"url":' // jq(song%url)
    parts(1) = itoa(q%nsongs) // ' en cola'
    parts(2) = loop_emoji(trim(q%loop)) // ' ' // loop_label(trim(q%loop))
    parts(3) = '🔊 ' // itoa(q%volume) // '%'
    if (q%eq /= EQ_CLEAN) parts(3) = trim(parts(3)) // '  🎚️ ' // trim(EQ_NAMES(q%eq))
    if (q%fx /= 0) then
      parts(3) = trim(parts(3)) // '  ✨'
      do k = 1, FX_N
        if (fx_has(q%fx, k)) parts(3) = trim(parts(3)) // trim(FX_EMOJI(k))
      end do
    end if
    parts(4) = song%source
    if (len_trim(parts(4)) == 0) parts(4) = 'YouTube'
    j = j // ',"description":' // jq(desc) // ',"footer":{"text":' // jq(footer(parts)) // '}' // &
        ',"timestamp":' // jq(iso8601(q%song_start))
    if (len(song%thumbnail) > 0) j = j // ',"image":{"url":' // jq(song%thumbnail) // '}'
    j = j // '}'
  end function

end module ui
