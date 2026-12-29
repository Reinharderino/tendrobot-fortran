! Audio pipeline harness: plays a real URL through yt-dlp|ffmpeg -> Opus ->
! DAVE (passthrough) -> AEAD -> UDP to a local socket, and dumps every
! received packet to packets.bin ([u16 len][bytes]) for external checks.
!   test_audio <url> <aes|xchacha> <seconds> [prefetch]
! With "prefetch" the stream is first started via audio_prefetch, as the
! player does for the next song, and audio_start must pick it up.
program test_audio
  use iso_c_binding
  use iso_fortran_env, only: int64
  use omp_lib
  use sys
  use strs
  use config
  use logx
  use net
  use libs
  use timeutil
  use voicecrypto
  use state
  use audio
  implicit none
  interface
    function c_bind(fd, addr, alen) bind(C, name="bind") result(r)
      import :: c_int, sockaddr_in_t
      integer(c_int), value :: fd
      type(sockaddr_in_t), intent(in) :: addr
      integer(c_int), value :: alen
      integer(c_int) :: r
    end function
  end interface
  character(512) :: url, mode, secs, pre
  integer :: rx, i, gen, u, npk, seconds
  integer(c_int) :: r
  type(sockaddr_in_t) :: a
  integer(c_int8_t), target :: buf(4096)
  integer(c_intptr_t) :: n
  integer(int64) :: t_end, t_last, gap, gmax, gsum, t0
  character(:), allocatable :: err
  type(pollfd_t) :: pfd(1)

  call get_command_argument(1, url)
  call get_command_argument(2, mode)
  call get_command_argument(3, secs)
  call get_command_argument(4, pre)
  read(secs, *) seconds
  call config_load()
  call log_init()
  call net_init()
  call state_init()

  a%sin_family = int(AF_INET, c_short)
  a%sin_port(2) = 64_c_int8_t                       ! port 0x9C40 = 40000
  a%sin_port(1) = int(156 - 256, c_int8_t)
  a%sin_addr = [127_c_int8_t, 0_c_int8_t, 0_c_int8_t, 1_c_int8_t]
  rx = c_socket(AF_INET, SOCK_DGRAM, 0_c_int)
  if (c_bind(int(rx, c_int), a, 16_c_int) /= 0) stop 'bind failed'

  associate (v => voices(1))
    v%guild_id = 'test'
    v%state = VS_READY
    v%mode = merge(MODE_XCHACHA, MODE_AES_GCM, trim(mode) == 'xchacha')
    do i = 1, 32
      v%secret(i) = int(i - 1, c_int8_t)
    end do
    v%ssrc = 12345
    v%udp_fd = c_socket(AF_INET, SOCK_DGRAM, 0_c_int)
    v%addr = a
    v%encryptor = daveEncryptorCreate()
    call daveEncryptorSetPassthroughMode(v%encryptor, .true._c_bool)
    call daveEncryptorAssignSsrcToCodec(v%encryptor, 12345_c_int32_t, DAVE_CODEC_OPUS)
  end associate
  queues(1)%used = .true.
  queues(1)%guild_id = 'test'

  if (trim(pre) == 'prefetch') then
    t0 = mono_ms()
    call audio_prefetch(1, trim(url), 0, err)
    if (audios(1)%pre_state /= PRE_READY) stop 'prefetch failed'
    print '(A,I0,A)', 'prefetch ready after ', mono_ms() - t0, ' ms'
    call sleep_ms(5000)                       ! the song before this one still playing
  end if
  t0 = mono_ms()
  if (.not. audio_start(1, trim(url), 0, 50, 1, 0, gen, err)) then
    print '(2A)', 'audio_start failed: ', err
    stop 1
  end if
  print '(A,I0,A)', 'stream ready after ', mono_ms() - t0, ' ms'

  open(newunit=u, file='packets.bin', access='stream', status='replace', form='unformatted')
  npk = 0
  gmax = 0
  gsum = 0
  !$omp parallel num_threads(2)
  if (omp_get_thread_num() == 1) then
    call audio_loop()
  else
    t_end = mono_ms() + seconds * 1000
    t_last = 0
    do while (mono_ms() < t_end)
      pfd(1)%fd = rx
      pfd(1)%events = POLLIN
      r = c_poll(pfd, 1_c_long, 100_c_int)
      if (r <= 0) cycle
      n = c_recvfrom(int(rx, c_int), c_loc(buf), 4096_c_size_t, 0_c_int, c_null_ptr, c_null_ptr)
      if (n <= 8) cycle                       ! skip UDP keepalives
      if (t_last > 0) then
        gap = mono_ms() - t_last
        gsum = gsum + gap
        gmax = max(gmax, gap)
      end if
      t_last = mono_ms()
      npk = npk + 1
      write(u) int(n, c_int16_t), buf(1:n)
    end do
    running = .false.
  end if
  !$omp end parallel
  close(u)
  print '(A,I0,A,F6.2,A,I0,A)', 'packets=', npk, ' mean_gap=', real(gsum) / max(1, npk - 1), &
        'ms max_gap=', gmax, 'ms'
  call audio_stop(1, .false.)
end program
