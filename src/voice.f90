! Voice connections (runs on the I/O thread): voice gateway v8, UDP IP
! discovery, transport mode selection and the DAVE/MLS handshake.
! The DAVE flow follows libdave's samples/typescript/DaveSessionManager.ts.
! Only the bot's own key ratchet matters: the bot sends audio, it never
! decodes what others say.
module voice
  use iso_c_binding
  use iso_fortran_env, only: int64
  use omp_lib
  use sys
  use strs
  use json
  use net
  use libs
  use logx
  use timeutil
  use voicecrypto, only: MODE_AES_GCM, MODE_XCHACHA
  use state
  implicit none
  private

  integer, parameter :: VOICE_READY_TIMEOUT_MS = 30000, LOST_GRACE_MS = 5000

  public :: voice_request_join, voice_request_leave, voice_on_state, voice_on_server
  public :: voice_service_all, voice_poll_fds, voice_init_lib

contains

  subroutine voice_init_lib()
    call daveSetLogSinkCallback(c_funloc(dave_log_cb))
  end subroutine

  subroutine dave_log_cb(severity, file, line, message) bind(C)
    integer(c_int), value :: severity
    type(c_ptr), value :: file, message
    integer(c_int), value :: line
    if (severity >= 3) then
      call log_error('libdave: ' // fstr_from_ptr(message))
    else if (severity == 2) then
      call log_warn('libdave: ' // fstr_from_ptr(message))
    else if (severity == 1) then
      call log_debug('libdave: ' // fstr_from_ptr(message))
    end if
  end subroutine

  subroutine mls_failure_cb(source, reason, user) bind(C)
    type(c_ptr), value :: source, reason, user
    call log_error('MLS failure: ' // fstr_from_ptr(source) // ' ' // fstr_from_ptr(reason))
  end subroutine

  ! ------------------------------------------------------------ requests
  ! Worker side: start joining (call without other locks held).
  subroutine voice_request_join(slot, guild_id, channel_id)
    integer, intent(in) :: slot
    character(*), intent(in) :: guild_id, channel_id
    call omp_set_lock(slot_lock(slot))
    associate (v => voices(slot))
      v%guild_id = guild_id
      v%channel_id = channel_id
      v%have_state = .false.
      v%have_server = .false.
      v%want_close = .false.
      v%state = VS_WAIT
      v%deadline = mono_ms() + VOICE_READY_TIMEOUT_MS
      v%lost_since = 0
      v%resume_tries = 0
      v%next_hb = 0
    end associate
    call omp_unset_lock(slot_lock(slot))
    call gw_push('{"op":4,"d":{"guild_id":' // jq(trim(guild_id)) // ',"channel_id":' // &
                 jq(trim(channel_id)) // ',"self_mute":false,"self_deaf":true}}')
  end subroutine

  subroutine voice_request_leave(slot)
    integer, intent(in) :: slot
    call omp_set_lock(slot_lock(slot))
    if (voices(slot)%state /= VS_IDLE) voices(slot)%want_close = .true.
    call omp_unset_lock(slot_lock(slot))
  end subroutine

  integer function slot_for_voice(gid)
    character(*), intent(in) :: gid
    integer :: i
    slot_for_voice = 0
    do i = 1, MAXSLOTS
      if (voices(i)%state /= VS_IDLE .and. voices(i)%guild_id == gid) then
        slot_for_voice = i
        return
      end if
    end do
  end function

  ! VOICE_STATE_UPDATE for the bot user.
  subroutine voice_on_state(gid, cid, session_id)
    character(*), intent(in) :: gid, cid, session_id
    integer :: s
    s = slot_for_voice(gid)
    if (s == 0) return
    associate (v => voices(s))
      if (v%want_close) return
      v%session_id = session_id
      if (len(cid) == 0) then
        if (v%state /= VS_WAIT .or. v%have_state) then
          call log_info('Voice: bot disconnected from channel in guild ' // trim(gid))
          call teardown_transport(s)
          v%state = VS_LOST
          if (v%lost_since == 0) v%lost_since = mono_ms()
        end if
        return
      end if
      if (trim(v%channel_id) /= cid) then
        call log_info('Voice: moved to channel ' // cid // ' in guild ' // trim(gid))
        v%channel_id = cid
        call omp_set_lock(q_lock)
        if (queues(s)%used) queues(s)%voice_channel = cid
        call omp_unset_lock(q_lock)
      end if
      v%have_state = .true.
      v%lost_since = 0
      if (v%state == VS_LOST) v%state = VS_WAIT
    end associate
  end subroutine

  ! VOICE_SERVER_UPDATE
  subroutine voice_on_server(gid, token, endpoint)
    character(*), intent(in) :: gid, token, endpoint
    integer :: s
    s = slot_for_voice(gid)
    if (s == 0) return
    associate (v => voices(s))
      if (v%want_close) return
      v%token = token
      v%endpoint = endpoint
      v%have_server = len(endpoint) > 0
      if (.not. v%have_server) return
      ! a server update while connected means the voice server moved
      if (v%state /= VS_WAIT .and. v%state /= VS_LOST) then
        call log_info('Voice: server changed for guild ' // trim(gid) // ', reconnecting')
        call teardown_transport(s)
      end if
      v%state = VS_WAIT
      v%lost_since = 0
      v%deadline = mono_ms() + VOICE_READY_TIMEOUT_MS
    end associate
  end subroutine

  ! ------------------------------------------------------------ teardown
  ! Close ws/udp and drop all crypto state (audio thread excluded by lock).
  subroutine teardown_transport(s)
    integer, intent(in) :: s
    integer(c_int) :: r
    call omp_set_lock(slot_lock(s))
    associate (v => voices(s))
      call ws_close(v%ws, 1000)
      if (v%udp_fd >= 0) r = c_close(int(v%udp_fd, c_int))
      v%udp_fd = -1
      v%mode = 0
      v%hb_interval = 0
      v%speaking_sent = .false.
      if (c_associated(v%encryptor)) call daveEncryptorDestroy(v%encryptor)
      v%encryptor = c_null_ptr
      if (c_associated(v%ratchet)) call daveKeyRatchetDestroy(v%ratchet)
      v%ratchet = c_null_ptr
      if (c_associated(v%dave)) call daveSessionDestroy(v%dave)
      v%dave = c_null_ptr
      v%dave_version = 0
      v%tr_id = -1
    end associate
    call omp_unset_lock(slot_lock(s))
  end subroutine

  subroutine finish_close(s)
    integer, intent(in) :: s
    call teardown_transport(s)
    call gw_push('{"op":4,"d":{"guild_id":' // jq(trim(voices(s)%guild_id)) // &
                 ',"channel_id":null,"self_mute":false,"self_deaf":false}}')
    call omp_set_lock(slot_lock(s))
    voices(s)%state = VS_IDLE
    voices(s)%want_close = .false.
    voices(s)%guild_id = ''
    voices(s)%seq_ack = -1
    call omp_unset_lock(slot_lock(s))
  end subroutine

  ! ------------------------------------------------------------ sending
  subroutine vsend(s, msg)
    integer, intent(in) :: s
    character(*), intent(in) :: msg
    logical :: ok
    ok = ws_send_text(voices(s)%ws, msg)
  end subroutine

  subroutine vsend_bin(s, op, p, n)
    integer, intent(in) :: s, op, n
    type(c_ptr), intent(in) :: p
    integer(c_int8_t), pointer :: src(:)
    integer(c_int8_t), allocatable :: b(:)
    logical :: ok
    allocate(b(n + 1))
    b(1) = int(op, c_int8_t)
    if (n > 0) then
      call c_f_pointer(p, src, [n])
      b(2:n+1) = src
    end if
    ok = ws_send_binary(voices(s)%ws, b, n + 1)
  end subroutine

  subroutine send_identify(s)
    integer, intent(in) :: s
    associate (v => voices(s))
      call vsend(s, '{"op":0,"d":{"server_id":' // jq(trim(v%guild_id)) // ',"user_id":' // &
        jq(trim(bot_user_id)) // ',"session_id":' // jq(v%session_id) // ',"token":' // jq(v%token) // &
        ',"max_dave_protocol_version":' // itoa(int(daveMaxSupportedProtocolVersion())) // '}}')
    end associate
  end subroutine

  subroutine send_resume(s)
    integer, intent(in) :: s
    associate (v => voices(s))
      call vsend(s, '{"op":7,"d":{"server_id":' // jq(trim(v%guild_id)) // ',"session_id":' // &
        jq(v%session_id) // ',"token":' // jq(v%token) // ',"seq_ack":' // itoa(v%seq_ack) // '}}')
    end associate
  end subroutine

  ! ------------------------------------------------------------ DAVE
  subroutine send_key_package(s)
    integer, intent(in) :: s
    type(c_ptr) :: p
    integer(c_size_t) :: n
    p = c_null_ptr
    n = 0
    call daveSessionGetMarshalledKeyPackage(voices(s)%dave, p, n)
    if (c_associated(p)) then
      call vsend_bin(s, 26, p, int(n))
      call daveFree(p)
    end if
  end subroutine

  subroutine set_self_ratchet(s, version)
    integer, intent(in) :: s, version
    type(c_ptr) :: kr, old
    kr = c_null_ptr
    if (version > 0) kr = daveSessionGetKeyRatchet(voices(s)%dave, cstr(trim(bot_user_id)))
    call omp_set_lock(slot_lock(s))
    associate (v => voices(s))
      old = v%ratchet
      if (c_associated(v%encryptor)) then
        if (version > 0 .and. c_associated(kr)) then
          call daveEncryptorSetKeyRatchet(v%encryptor, kr)
          call daveEncryptorSetPassthroughMode(v%encryptor, .false._c_bool)
        else
          call daveEncryptorSetPassthroughMode(v%encryptor, .true._c_bool)
        end if
      end if
      v%ratchet = kr
      v%dave_version = version
    end associate
    call omp_unset_lock(slot_lock(s))
    if (c_associated(old)) call daveKeyRatchetDestroy(old)
    call log_info('DAVE: guild ' // trim(voices(s)%guild_id) // ' now on protocol v' // itoa(version))
  end subroutine

  subroutine prepare_ratchets(s, tid, version)
    integer, intent(in) :: s, tid, version
    integer :: i
    associate (v => voices(s))
      if (tid == 0) then
        call set_self_ratchet(s, version)
      else
        do i = 1, size(v%tr_id)
          if (v%tr_id(i) == tid .or. v%tr_id(i) < 0) then
            v%tr_id(i) = tid
            v%tr_ver(i) = version
            exit
          end if
        end do
      end if
      v%latest_prepared = version
    end associate
  end subroutine

  subroutine execute_transition(s, tid)
    integer, intent(in) :: s, tid
    integer :: i, ver
    associate (v => voices(s))
      do i = 1, size(v%tr_id)
        if (v%tr_id(i) == tid) then
          ver = v%tr_ver(i)
          v%tr_id(i) = -1
          if (ver == 0) call daveSessionReset(v%dave)
          call set_self_ratchet(s, ver)
          return
        end if
      end do
    end associate
  end subroutine

  subroutine ready_for_transition(s, tid)
    integer, intent(in) :: s, tid
    if (tid /= 0) call vsend(s, '{"op":23,"d":{"transition_id":' // itoa(tid) // '}}')
  end subroutine

  subroutine invalid_commit_welcome(s, tid)
    integer, intent(in) :: s, tid
    call vsend(s, '{"op":31,"d":{"transition_id":' // itoa(tid) // '}}')
  end subroutine

  integer(int64) function group_id(s)
    integer, intent(in) :: s
    logical :: ok
    call parse_int(trim(voices(s)%channel_id), group_id, ok)
  end function

  subroutine dave_protocol_init(s, version)
    integer, intent(in) :: s, version
    if (version > 0) then
      call daveSessionInit(voices(s)%dave, int(version, c_int16_t), group_id(s), cstr(trim(bot_user_id)))
      call send_key_package(s)
    else
      call prepare_ratchets(s, 0, 0)
      call execute_transition(s, 0)
    end if
  end subroutine

  ! ------------------------------------------------------------ UDP
  subroutine udp_open(s)
    integer, intent(in) :: s
    integer(c_int) :: r
    integer :: p
    associate (v => voices(s))
      if (v%udp_fd >= 0) r = c_close(int(v%udp_fd, c_int))
      v%udp_fd = c_socket(AF_INET, ior(ior(SOCK_DGRAM, SOCK_CLOEXEC), SOCK_NONBLOCK), 0_c_int)
      v%addr = sockaddr_in_t()
      v%addr%sin_family = int(AF_INET, c_short)
      p = v%server_port
      v%addr%sin_port(1) = int(ishft(p, -8) - merge(256, 0, ishft(p, -8) > 127), c_int8_t)
      v%addr%sin_port(2) = int(iand(p, 255) - merge(256, 0, iand(p, 255) > 127), c_int8_t)
      r = c_inet_pton(AF_INET, cstr(v%server_ip), v%addr%sin_addr)
      v%discovery_tries = 0
      v%discovery_next = 0
    end associate
  end subroutine

  subroutine udp_send_discovery(s)
    integer, intent(in) :: s
    integer(c_int8_t), target :: pkt(74)
    integer(c_intptr_t) :: r
    integer :: i, x
    pkt = 0
    pkt(2) = 1
    pkt(4) = 70
    do i = 1, 4
      x = int(iand(ishft(voices(s)%ssrc, -8 * (4 - i)), 255_int64))
      pkt(4 + i) = int(x - merge(256, 0, x > 127), c_int8_t)
    end do
    r = c_sendto(int(voices(s)%udp_fd, c_int), c_loc(pkt), 74_c_size_t, 0_c_int, voices(s)%addr, 16_c_int)
  end subroutine

  ! Returns .true. once the discovery reply arrived and op 1 was sent.
  logical function udp_check_discovery(s)
    integer, intent(in) :: s
    integer(c_int8_t), target :: pkt(128)
    integer(c_intptr_t) :: n
    character(:), allocatable :: ip, mode
    integer :: i, port
    udp_check_discovery = .false.
    associate (v => voices(s))
      n = c_recvfrom(int(v%udp_fd, c_int), c_loc(pkt), 128_c_size_t, 0_c_int, c_null_ptr, c_null_ptr)
      if (n < 74) return
      if (pkt(2) /= 2) return
      ip = ''
      do i = 9, 72
        if (pkt(i) == 0) exit
        ip = ip // achar(iand(int(pkt(i)), 255))
      end do
      port = iand(int(pkt(n - 1)), 255) * 256 + iand(int(pkt(n)), 255)
      if (index(v%modes, '"aead_aes256_gcm_rtpsize"') > 0) then
        mode = 'aead_aes256_gcm_rtpsize'
      else
        mode = 'aead_xchacha20_poly1305_rtpsize'
      end if
      call log_debug('Voice: external address ' // ip // ':' // itoa(port) // ', mode ' // mode)
      call vsend(s, '{"op":1,"d":{"protocol":"udp","data":{"address":' // jq(ip) // ',"port":' // &
                 itoa(port) // ',"mode":' // jq(mode) // '}}}')
      udp_check_discovery = .true.
    end associate
  end function

  ! ------------------------------------------------------------ messages
  subroutine handle_text(s, msg)
    integer, intent(in) :: s
    character(*), intent(in) :: msg
    type(jdoc) :: d
    integer :: op, dn, c, k, seq
    character(:), allocatable :: mode
    associate (v => voices(s))
      if (.not. jparse(d, msg)) return
      op = int(jint(d, jget(d, 1, 'op'), -1_int64))
      dn = jget(d, 1, 'd')
      seq = int(jint(d, jget(d, 1, 'seq'), -1_int64))
      if (seq >= 0) v%seq_ack = seq
      select case (op)
      case (8)   ! Hello
        v%hb_interval = int(jreal(d, jget(d, dn, 'heartbeat_interval'), 13750d0))
        v%next_hb = mono_ms() + v%hb_interval
        v%missed_acks = 0
      case (2)   ! Ready
        v%ssrc = jint(d, jget(d, dn, 'ssrc'))
        v%server_ip = jstr(d, jget(d, dn, 'ip'))
        v%server_port = int(jint(d, jget(d, dn, 'port')))
        v%modes = jraw(d, jget(d, dn, 'modes'))
        call udp_open(s)
        v%state = VS_DISCOVERY
      case (4)   ! Session Description
        mode = jstr(d, jget(d, dn, 'mode'))
        call omp_set_lock(slot_lock(s))
        c = jfirst(d, jget(d, dn, 'secret_key'))
        k = 0
        do while (c > 0 .and. k < 32)
          k = k + 1
          v%secret(k) = int(jint(d, c) - merge(256_int64, 0_int64, jint(d, c) > 127), c_int8_t)
          c = jnext(d, c)
        end do
        if (mode == 'aead_aes256_gcm_rtpsize') then
          v%mode = MODE_AES_GCM
        else
          v%mode = MODE_XCHACHA
        end if
        if (.not. c_associated(v%encryptor)) then
          v%encryptor = daveEncryptorCreate()
          call daveEncryptorSetPassthroughMode(v%encryptor, .true._c_bool)
        end if
        call daveEncryptorAssignSsrcToCodec(v%encryptor, int(v%ssrc, c_int32_t), DAVE_CODEC_OPUS)
        v%state = VS_READY
        v%speaking_sent = .false.
        call omp_unset_lock(slot_lock(s))
        call log_info('Voice ready in guild ' // trim(v%guild_id) // ' (' // mode // ', DAVE v' // &
                      itoa(int(jint(d, jget(d, dn, 'dave_protocol_version')))) // ')')
        call dave_protocol_init(s, int(jint(d, jget(d, dn, 'dave_protocol_version'))))
      case (6)   ! Heartbeat ACK
        v%missed_acks = 0
        v%last_ack = mono_ms()
      case (9)   ! Resumed
        v%state = VS_READY
        v%resume_tries = 0
        v%speaking_sent = .false.
        call log_info('Voice resumed in guild ' // trim(v%guild_id))
      case (11)  ! Clients Connect
        c = jfirst(d, jget(d, dn, 'user_ids'))
        do while (c > 0)
          call daveSessionAddRecognizedUser(v%dave, cstr(jstr(d, c)))
          c = jnext(d, c)
        end do
      case (13)  ! Client Disconnect
        call daveSessionRemoveRecognizedUser(v%dave, cstr(jstr(d, jget(d, dn, 'user_id'))))
      case (21)  ! DAVE prepare transition
        k = int(jint(d, jget(d, dn, 'transition_id')))
        call prepare_ratchets(s, k, int(jint(d, jget(d, dn, 'protocol_version'))))
        call ready_for_transition(s, k)
      case (22)  ! DAVE execute transition
        call execute_transition(s, int(jint(d, jget(d, dn, 'transition_id'))))
      case (24)  ! DAVE prepare epoch
        if (jint(d, jget(d, dn, 'epoch')) == 1) then
          call daveSessionInit(v%dave, int(jint(d, jget(d, dn, 'protocol_version')), c_int16_t), &
                               group_id(s), cstr(trim(bot_user_id)))
          call send_key_package(s)
        end if
      end select
    end associate
  end subroutine

  subroutine handle_binary(s, msg)
    integer, intent(in) :: s
    character(*), intent(in) :: msg
    integer(c_int8_t), allocatable, target :: b(:)
    integer :: n, op, tid, seq
    type(c_ptr) :: outp, res
    integer(c_size_t) :: outn
    n = len(msg)
    if (n < 3) return
    allocate(b(n))
    call str_to_bytes(msg, b)
    seq = iand(int(b(1)), 255) * 256 + iand(int(b(2)), 255)
    voices(s)%seq_ack = seq
    op = iand(int(b(3)), 255)
    associate (v => voices(s))
      select case (op)
      case (25)  ! external sender package
        call daveSessionSetExternalSender(v%dave, c_loc(b(min(4, n))), int(n - 3, c_size_t))
      case (27)  ! proposals
        outp = c_null_ptr
        outn = 0
        call daveSessionProcessProposals(v%dave, c_loc(b(min(4, n))), int(n - 3, c_size_t), outp, outn)
        if (c_associated(outp)) then
          if (outn > 0) call vsend_bin(s, 28, outp, int(outn))
          call daveFree(outp)
        end if
      case (29)  ! announce commit transition
        if (n < 5) return
        tid = iand(int(b(4)), 255) * 256 + iand(int(b(5)), 255)
        res = daveSessionProcessCommit(v%dave, c_loc(b(min(6, n))), int(n - 5, c_size_t))
        if (.not. c_associated(res)) return
        if (daveCommitResultIsIgnored(res)) then
          continue
        else if (daveCommitResultIsFailed(res)) then
          call log_warn('DAVE: commit failed in guild ' // trim(v%guild_id) // ', reinitialising')
          call invalid_commit_welcome(s, tid)
          call dave_protocol_init(s, int(daveSessionGetProtocolVersion(v%dave)))
        else
          call prepare_ratchets(s, tid, int(daveSessionGetProtocolVersion(v%dave)))
          call ready_for_transition(s, tid)
        end if
        call daveCommitResultDestroy(res)
      case (30)  ! welcome
        if (n < 5) return
        tid = iand(int(b(4)), 255) * 256 + iand(int(b(5)), 255)
        res = daveSessionProcessWelcome(v%dave, c_loc(b(min(6, n))), int(n - 5, c_size_t))
        if (c_associated(res)) then
          call daveWelcomeResultDestroy(res)
          call prepare_ratchets(s, tid, int(daveSessionGetProtocolVersion(v%dave)))
          call ready_for_transition(s, tid)
        else
          call log_warn('DAVE: welcome rejected in guild ' // trim(v%guild_id))
          call invalid_commit_welcome(s, tid)
          call send_key_package(s)
        end if
      end select
    end associate
  end subroutine

  ! ------------------------------------------------------------ service
  subroutine connect_ws(s, resume)
    integer, intent(in) :: s
    logical, intent(in) :: resume
    character(:), allocatable :: url
    associate (v => voices(s))
      url = 'wss://' // v%endpoint // '/?v=8'
      if (.not. resume) then
        if (.not. c_associated(v%dave)) &
          v%dave = daveSessionCreate(c_null_ptr, c_null_ptr, c_funloc(mls_failure_cb), c_null_ptr)
      end if
      if (.not. ws_connect(v%ws, url, 10000)) then
        call log_warn('Voice: could not connect to ' // v%endpoint)
        return
      end if
      v%hb_interval = 0
      if (resume) then
        call send_resume(s)
        v%state = VS_RESUME
      else
        v%seq_ack = -1
        call send_identify(s)
        v%state = VS_IDENTIFY
      end if
    end associate
  end subroutine

  subroutine on_ws_closed(s)
    integer, intent(in) :: s
    integer :: code
    associate (v => voices(s))
      code = v%ws%close_code
      call log_warn('Voice websocket closed in guild ' // trim(v%guild_id) // ' (code ' // itoa(code) // ')')
      select case (code)
      case (4014)          ! kicked / moved / channel deleted: wait for gateway news
        call teardown_transport(s)
        v%state = VS_LOST
        v%have_server = .false.
        if (v%lost_since == 0) v%lost_since = mono_ms()
      case (4004, 4006, 4009, 4011, 4016, 4017, 4021, 4022)  ! session unusable: rejoin
        call teardown_transport(s)
        v%have_state = .false.
        v%have_server = .false.
        v%state = VS_WAIT
        v%deadline = mono_ms() + VOICE_READY_TIMEOUT_MS
        call gw_push('{"op":4,"d":{"guild_id":' // jq(trim(v%guild_id)) // ',"channel_id":' // &
                     jq(trim(v%channel_id)) // ',"self_mute":false,"self_deaf":true}}')
      case default         ! try to resume the same session
        call ws_close(v%ws)
        v%resume_tries = v%resume_tries + 1
        if (v%resume_tries > 3 .or. v%hb_interval == 0 .and. v%state < VS_READY) then
          call teardown_transport(s)
          v%state = VS_WAIT
          v%have_server = .false.
          v%have_state = .false.
          v%deadline = mono_ms() + VOICE_READY_TIMEOUT_MS
          call gw_push('{"op":4,"d":{"guild_id":' // jq(trim(v%guild_id)) // ',"channel_id":' // &
                       jq(trim(v%channel_id)) // ',"self_mute":false,"self_deaf":true}}')
        else
          call connect_ws(s, .true.)
        end if
      end select
    end associate
  end subroutine

  subroutine service_slot(s, now)
    integer, intent(in) :: s
    integer(int64), intent(in) :: now
    character(:), allocatable :: msg
    integer :: kind, guard
    logical :: ok

    associate (v => voices(s))
      if (v%want_close) then
        call finish_close(s)
        return
      end if

      select case (v%state)
      case (VS_IDLE)
        return
      case (VS_WAIT)
        if (v%have_state .and. v%have_server .and. now >= v%next_hb) then
          v%state = VS_CONNECT
          call connect_ws(s, .false.)
          if (v%state == VS_CONNECT) then                 ! failed: retry in 2 s until deadline
            v%state = VS_WAIT
            v%next_hb = now + 2000
          end if
        end if
        if (v%state == VS_WAIT .and. now > v%deadline) then
          call log_warn('Voice: timed out connecting in guild ' // trim(v%guild_id))
          v%state = VS_LOST
          v%lost_since = now - LOST_GRACE_MS
        end if
      case (VS_LOST)
        if (v%lost_since > 0 .and. now - v%lost_since >= LOST_GRACE_MS) then
          v%lost_since = 0
          ok = ev_push(EV_VOICE_LOST, s, 0, v%guild_id)
          v%want_close = .true.
        end if
        return
      end select

      if (.not. v%ws%open .and. v%state >= VS_IDENTIFY) then
        call on_ws_closed(s)
        return
      end if
      if (v%state < VS_IDENTIFY) return

      do guard = 1, 64
        kind = ws_recv(v%ws, msg)
        if (kind == WS_NONE) exit
        if (kind == WS_CLOSED) then
          call on_ws_closed(s)
          return
        end if
        if (kind == WS_TEXT) then
          call handle_text(s, msg)
        else
          call handle_binary(s, msg)
        end if
      end do

      if (v%hb_interval > 0 .and. now >= v%next_hb) then
        v%missed_acks = v%missed_acks + 1
        if (v%missed_acks > 3) then
          call log_warn('Voice: heartbeat not acknowledged in guild ' // trim(v%guild_id))
          v%ws%close_code = 0
          call ws_close(v%ws)
          call on_ws_closed(s)
          return
        end if
        call vsend(s, '{"op":3,"d":{"t":' // i64toa(now_ms()) // ',"seq_ack":' // itoa(v%seq_ack) // '}}')
        v%next_hb = now + v%hb_interval
      end if

      if (v%state == VS_DISCOVERY) then
        if (udp_check_discovery(s)) then
          v%state = VS_SELECT
        else if (now >= v%discovery_next) then
          if (v%discovery_tries >= 5) then
            call log_warn('Voice: UDP IP discovery failed in guild ' // trim(v%guild_id))
            v%ws%close_code = 4006
            call on_ws_closed(s)
            return
          end if
          call udp_send_discovery(s)
          v%discovery_tries = v%discovery_tries + 1
          v%discovery_next = now + 1000
        end if
      end if

      if (v%state == VS_READY .and. (v%speaking_wanted .neqv. v%speaking_sent)) then
        call vsend(s, '{"op":5,"d":{"speaking":' // merge('1', '0', v%speaking_wanted) // &
                   ',"delay":0,"ssrc":' // i64toa(v%ssrc) // '}}')
        v%speaking_sent = v%speaking_wanted
      end if
    end associate
  end subroutine

  subroutine voice_service_all()
    integer :: s
    integer(int64) :: now
    now = mono_ms()
    do s = 1, MAXSLOTS
      if (voices(s)%state /= VS_IDLE .or. voices(s)%want_close) call service_slot(s, now)
    end do
  end subroutine

  subroutine voice_poll_fds(pfd, n)
    type(pollfd_t), intent(inout) :: pfd(:)
    integer, intent(inout) :: n
    integer :: s
    do s = 1, MAXSLOTS
      if (n >= size(pfd)) return
      if (voices(s)%ws%open .and. voices(s)%ws%sock >= 0) then
        n = n + 1
        pfd(n)%fd = voices(s)%ws%sock
        pfd(n)%events = POLLIN
        pfd(n)%revents = 0
      end if
      if (voices(s)%state == VS_DISCOVERY .and. voices(s)%udp_fd >= 0 .and. n < size(pfd)) then
        n = n + 1
        pfd(n)%fd = voices(s)%udp_fd
        pfd(n)%events = POLLIN
        pfd(n)%revents = 0
      end if
    end do
  end subroutine

end module voice
