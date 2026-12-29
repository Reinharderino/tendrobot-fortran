! TendroBot (Fortran): Discord music bot. See state.f90 for the thread model.
!   tendrobot                    run the bot
!   tendrobot --deploy-commands  register the slash commands globally and exit
module workers
  use iso_c_binding, only: c_int
  use iso_fortran_env, only: int64
  use omp_lib
  use strs
  use logx
  use timeutil
  use discord
  use state
  use ui, only: E_SELECTION_EXPIRED
  use config, only: cmd_text
  use json, only: jq
  use player
  use commands
  implicit none
  private
  public :: worker_loop, on_signal

contains

  subroutine on_signal(sig) bind(C)
    integer(c_int), value :: sig
    signal_flag = sig
  end subroutine

  subroutine handle_event(e)
    type(event_t), intent(in) :: e
    integer :: lk, s
    logical :: ok
    character(:), allocatable :: tok, mid

    select case (e%kind)
    case (EV_INTERACTION)
      call handle_interaction(e%payload)
      return
    case (EV_REGISTER)
      call log_info('(dev) Registering slash commands...')
      if (register_commands()) then
        call log_info('(dev) Slash commands registered')
      else
        call log_error('Error registering commands')
      end if
      return
    case (EV_PREFETCH)                       ! slow (yt-dlp): never under the guild lock
      call q_prefetch(e%slot, e%guild_id)
      return
    case (EV_SEARCH_EXPIRE)
      call split_once(e%payload, '|', tok, mid, ok)
      if (ok) ok = ix_edit_followup(tok, mid, '{"content":' // jq(cmd_text(E_SELECTION_EXPIRED)) // &
                                    ',"embeds":[],"components":[]}')
      return
    end select

    lk = oplock_for(e%guild_id)
    call omp_set_lock(oplock(lk))
    s = e%slot
    if (e%kind == EV_GUILD_DELETE) then
      s = q_slot(e%guild_id)
      if (s > 0) then
        call log_info('Removed from guild ' // trim(e%guild_id) // ' — cleaning up queue state')
        call q_delete(s)
      end if
    else if (s > 0) then
      if (queues(s)%used .and. queues(s)%guild_id == e%guild_id) then
        select case (e%kind)
        case (EV_IDLE)
          call q_on_idle(s, e%gen)
        case (EV_PROGRESS)
          if (queues(s)%gen == e%gen) call q_update_progress(s, .false.)
        case (EV_IDLE_TIMEOUT)
          call q_idle_timeout(s)
        case (EV_REQUEUE_EXPIRE)
          call q_requeue_expire(s)
        case (EV_VOICE_LOST, EV_DELETE_QUEUE)
          call q_delete(s)
        end select
      end if
    end if
    call omp_unset_lock(oplock(lk))
  end subroutine

  subroutine worker_loop()
    type(event_t) :: e
    do while (running)
      if (ev_pop(e)) then
        call handle_event(e)
      else
        call sleep_ms(10)
      end if
    end do
  end subroutine

end module workers


program tendrobot
  use iso_c_binding
  use omp_lib
  use sys
  use strs
  use config
  use logx
  use net
  use cache
  use state
  use voice, only: voice_init_lib
  use audio, only: audio_loop
  use gateway, only: io_loop
  use commands, only: register_commands
  use workers
  implicit none
  type(c_funptr) :: old
  integer(c_int) :: r
  integer :: nthreads, i, tid
  character(256) :: arg
  character(:), allocatable :: warns, line
  logical :: deploy = .false.

  do i = 1, command_argument_count()
    call get_command_argument(i, arg)
    if (trim(arg) == '--deploy-commands') deploy = .true.
  end do

  call load_dotenv('.env')
  call config_load()
  call log_init()
  if (len(cfg_token) == 0 .or. len(cfg_client_id) == 0) then
    call log_error('Missing required environment variables: ' // &
                   trim(merge('DISCORD_TOKEN ', '              ', len(cfg_token) == 0)) // &
                   trim(merge(' CLIENT_ID', '          ', len(cfg_client_id) == 0)))
    stop 1
  end if
  warns = config_warnings()
  do while (len(warns) > 0)
    i = index(warns, achar(10))
    line = warns(1:i-1)
    warns = warns(i+1:)
    call log_warn(line)
  end do
  r = c_mkdir(cstr(cfg_log_dir), int(o'755', c_int))
  r = c_mkdir(cstr('CookieGoesHere'), int(o'755', c_int))

  call net_init()
  call cache_init()
  call state_init()
  call random_seed()

  if (deploy) then
    call log_info('Registering slash commands...')
    if (register_commands()) then
      call log_info('Successfully registered slash commands globally')
      stop
    end if
    call log_error('Error registering commands')
    stop 1
  end if

  old = c_signal(SIGPIPE, sig_ignore())
  old = c_signal(SIGTERM, c_funloc(on_signal))
  old = c_signal(SIGINT, c_funloc(on_signal))
  call voice_init_lib()

  nthreads = 2 + cfg_workers
  call log_info('TendroBot (Fortran) starting: 1 I/O thread, 1 audio thread, ' // itoa(cfg_workers) // ' workers')

  !$omp parallel num_threads(nthreads) default(shared) private(tid)
  tid = omp_get_thread_num()
  if (tid == 0) then
    call io_loop()
  else if (tid == 1) then
    call audio_loop()
  else
    call worker_loop()
  end if
  !$omp end parallel

  if (fatal_exit) stop 1
  call log_info('Bye')

end program tendrobot
