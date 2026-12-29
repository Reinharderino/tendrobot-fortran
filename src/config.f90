! Environment configuration. Same variable names and defaults as the
! JavaScript bot, so the existing .env keeps working.
module config
  use iso_c_binding
  use iso_fortran_env, only: int64
  use strs
  use sys, only: c_setenv
  implicit none
  private

  character(:), allocatable, public :: cfg_token, cfg_client_id, cfg_env
  character(:), allocatable, public :: cfg_ytdlp_path, cfg_cookies, cfg_user_agent, cfg_buffer_size
  character(:), allocatable, public :: cfg_log_dir, cfg_ytdlp_log, cfg_silence_filter, cfg_home, cfg_cmd_prefix
  integer, public :: cfg_max_queue = 100, cfg_idle_ms = 300000, cfg_default_volume = 50
  integer, public :: cfg_silence_padding = 0, cfg_max_retries = 1, cfg_retry_base_ms = 1500
  integer, public :: cfg_startup_timeout_ms = 20000, cfg_stall_timeout_ms = 20000
  integer, public :: cfg_workers = 3
  logical, public :: cfg_opus_passthrough = .false., cfg_trim_to_duration = .false.
  logical, public :: cfg_trim_silence = .false., cfg_production = .false.

  public :: cmd_text, getenv_str, load_dotenv, config_load, resolve_env_path, file_exists, config_warnings

contains

  function getenv_str(name, default) result(v)
    character(*), intent(in) :: name
    character(*), intent(in), optional :: default
    character(:), allocatable :: v
    integer :: n, st
    call get_environment_variable(name, length=n, status=st)
    if (st /= 0 .or. n == 0) then
      v = ''
      if (present(default)) v = default
      return
    end if
    allocate(character(n) :: v)
    call get_environment_variable(name, value=v)
  end function

  ! Rewrite "/pslim-..." mentions in user-facing text to the configured prefix.
  function cmd_text(t) result(r)
    character(*), intent(in) :: t
    character(:), allocatable :: r
    if (cfg_cmd_prefix == 'pslim') then
      r = t
    else
      r = replace_all(replace_all(t, '/pslim-', '/' // cfg_cmd_prefix // '-'), &
                      '"pslim-', '"' // cfg_cmd_prefix // '-')
    end if
  end function

  logical function file_exists(path)
    character(*), intent(in) :: path
    inquire(file=path, exist=file_exists)
  end function

  ! dotenv semantics: KEY=VALUE lines, optional quotes, never overrides
  ! variables that are already set.
  subroutine load_dotenv(path)
    character(*), intent(in) :: path
    integer :: u, ios, r
    character(4096) :: line
    character(:), allocatable :: l, k, v
    logical :: found
    if (.not. file_exists(path)) return
    open(newunit=u, file=path, status='old', action='read', iostat=ios)
    if (ios /= 0) return
    do
      read(u, '(A)', iostat=ios) line
      if (ios /= 0) exit
      l = trim_ws(line)
      if (len(l) == 0) cycle
      if (l(1:1) == '#') cycle
      if (starts_with(l, 'export ')) l = trim_ws(l(8:))
      call split_once(l, '=', k, v, found)
      if (.not. found) cycle
      k = trim_ws(k)
      v = trim_ws(v)
      if (len(v) >= 2) then
        if ((v(1:1) == '"' .and. v(len(v):) == '"') .or. (v(1:1) == "'" .and. v(len(v):) == "'")) &
          v = v(2:len(v)-1)
      end if
      if (len(getenv_str(k)) == 0) r = c_setenv(cstr(k), cstr(v), 0_c_int)
    end do
    close(u)
  end subroutine

  function resolve_env_path(v) result(p)
    character(*), intent(in) :: v
    character(:), allocatable :: p
    if (len(v) == 0) then
      p = ''
    else if (v(1:1) == '~') then
      p = cfg_home // v(2:)
    else
      p = v
    end if
  end function

  integer function env_int(name, default, minv)
    character(*), intent(in) :: name
    integer, intent(in) :: default, minv
    integer(int64) :: v
    logical :: ok
    character(:), allocatable :: s
    s = getenv_str(name)
    call parse_int(s, v, ok)
    if (ok .and. v >= minv) then
      env_int = int(v)
    else
      env_int = default
    end if
  end function

  logical function env_true(name)
    character(*), intent(in) :: name
    env_true = lower(getenv_str(name)) == 'true'
  end function

  subroutine config_load()
    integer(int64) :: v
    logical :: ok
    cfg_home = getenv_str('HOME', '/root')
    ! trimmed: a stray space in .env (podman --env-file keeps it) breaks auth
    cfg_token = trim_ws(getenv_str('DISCORD_TOKEN'))
    cfg_client_id = trim_ws(getenv_str('CLIENT_ID'))
    ! command names are <prefix>-play, <prefix>-queue, ... (canonical pslim-* inside)
    cfg_cmd_prefix = lower(trim_ws(getenv_str('COMMAND_PREFIX', 'forti')))
    cfg_env = getenv_str('NODE_ENV', getenv_str('BOT_ENV'))
    cfg_production = cfg_env == 'production'
    cfg_max_queue = env_int('MAX_QUEUE_SIZE', 100, 1)
    cfg_idle_ms = env_int('IDLE_TIMEOUT_MINUTES', 5, 0) * 60000
    call parse_int(getenv_str('DEFAULT_VOLUME'), v, ok)
    cfg_default_volume = 50
    if (ok) cfg_default_volume = int(v)
    cfg_ytdlp_path = resolve_env_path(getenv_str('YTDLP_PATH'))
    if (len(cfg_ytdlp_path) == 0) then
      cfg_ytdlp_path = 'yt-dlp'
    else if (.not. file_exists(cfg_ytdlp_path)) then
      cfg_ytdlp_path = 'yt-dlp'
    end if
    cfg_cookies = resolve_env_path(getenv_str('YTDLP_COOKIES'))
    if (len(cfg_cookies) > 0) then
      if (.not. file_exists(cfg_cookies)) cfg_cookies = ''
    end if
    cfg_user_agent = getenv_str('YTDLP_USER_AGENT')
    cfg_buffer_size = getenv_str('YTDLP_BUFFER_SIZE', '2M')
    cfg_log_dir = getenv_str('LOG_DIR', 'logs')
    cfg_ytdlp_log = getenv_str('YTDLP_LOG_FILE', 'logs/audio-errors.log')
    cfg_opus_passthrough = env_true('OPUS_PASSTHROUGH')
    cfg_silence_padding = env_int('AUDIO_SILENCE_PADDING_FRAMES', 0, 0)
    cfg_trim_to_duration = env_true('FFMPEG_TRIM_TO_DURATION')
    cfg_trim_silence = env_true('FFMPEG_TRIM_TRAILING_SILENCE')
    cfg_silence_filter = getenv_str('FFMPEG_TRAILING_SILENCE_FILTER', &
      'silenceremove=stop_periods=1:stop_duration=0.15:stop_threshold=-45dB')
    cfg_max_retries = env_int('YTDLP_MAX_RETRIES', 1, 0)
    cfg_retry_base_ms = env_int('YTDLP_RETRY_BASE_MS', 1500, 0)
    cfg_startup_timeout_ms = env_int('YTDLP_STARTUP_TIMEOUT_MS', 20000, 1)
    cfg_stall_timeout_ms = env_int('YTDLP_STALL_TIMEOUT_MS', 20000, 1)
    cfg_workers = min(8, env_int('WORKER_THREADS', 3, 1))
  end subroutine

  ! Mirrors validateEnv() warnings; returns the text to log (one per line).
  function config_warnings() result(w)
    character(:), allocatable :: w
    integer(int64) :: v
    logical :: ok
    character(:), allocatable :: s
    w = ''
    s = getenv_str('MAX_QUEUE_SIZE')
    if (len(s) > 0) then
      call parse_int(s, v, ok)
      if (.not. ok .or. v <= 0) w = w // 'MAX_QUEUE_SIZE is invalid; default will be used.' // achar(10)
    end if
    s = getenv_str('IDLE_TIMEOUT_MINUTES')
    if (len(s) > 0) then
      call parse_int(s, v, ok)
      if (.not. ok .or. v < 0) w = w // 'IDLE_TIMEOUT_MINUTES is invalid; default will be used.' // achar(10)
    end if
    s = resolve_env_path(getenv_str('YTDLP_PATH'))
    if (len(s) > 0) then
      if (.not. file_exists(s)) w = w // 'YTDLP_PATH not found: ' // s // " (will fall back to 'yt-dlp')" // achar(10)
    end if
    s = resolve_env_path(getenv_str('YTDLP_COOKIES'))
    if (len(s) > 0) then
      if (.not. file_exists(s)) w = w // 'YTDLP_COOKIES not found: ' // s // achar(10)
    end if
  end function

end module config
