program test_base
  use iso_c_binding
  use iso_fortran_env, only: int64, real64
  use strs
  use json
  use timeutil
  use voicecrypto
  use ui, only: progress_bar, control_buttons
  use state, only: queue_t
  use equalizer
  use effects
  implicit none
  integer :: fails = 0, i, id, x
  type(jdoc) :: d
  type(eq_t) :: e
  type(fx_t) :: fx
  real(real64) :: fa, xl, xr
  type(queue_t) :: q, q2
  real(real64) :: buf(1920), ref(1920)
  integer(c_int8_t) :: key(0:31), n16(0:15), sub(0:31)
  character(*), parameter :: want = '82413b4227b27bfed30e42508a877d73a0f9e4d58a74a853c12ec41326d3ecdc'
  character(64) :: got
  character(*), parameter :: hx = '0123456789abcdef'

  ! HChaCha20 test vector (draft-irtf-cfrg-xchacha-03, 2.2.1)
  do i = 0, 31
    key(i) = int(i, c_int8_t)
  end do
  n16 = 0
  n16(3) = int(z'09', c_int8_t); n16(7) = int(z'4a', c_int8_t)
  n16(12) = int(z'31', c_int8_t); n16(13) = int(z'41', c_int8_t)
  n16(14) = int(z'59', c_int8_t); n16(15) = int(z'27', c_int8_t)
  call hchacha20(key, n16, sub)
  do i = 0, 31
    x = iand(int(sub(i)), 255)
    got(2*i+1:2*i+2) = hx(x/16+1:x/16+1) // hx(mod(x,16)+1:mod(x,16)+1)
  end do
  call check('hchacha20', got == want)

  ! JSON
  call check('parse', jparse(d, '{"op":0,"t":"READY","s":12,"d":{"user":{"id":"123456789012345678",' // &
    '"username":"bot"},"arr":[1,2.5,"xé🎵\n"],"n":null,"b":true}}'))
  call check('path str', jstr(d, jpath(d, 1, 'd.user.username')) == 'bot')
  call check('snowflake', jint(d, jpath(d, 1, 'd.user.id')) == 123456789012345678_int64)
  call check('arr len', jlen(d, jpath(d, 1, 'd.arr')) == 3)
  call check('real', abs(jreal(d, jpath(d, 1, 'd.arr.1')) - 2.5d0) < 1d-9)
  id = jpath(d, 1, 'd.arr.2')
  call check('unicode', jstr(d, id) == 'x' // achar(195) // achar(169) // achar(240) // achar(159) // &
    achar(142) // achar(181) // achar(10))
  call check('null', .not. jhas(d, jpath(d, 1, 'd'), 'n'))
  call check('bool', jbool(d, jpath(d, 1, 'd.b')))
  call check('bad json', .not. jparse(d, '{"a":}'))
  call check('quote', jq('a"b\c' // achar(10)) == '"a\"b\\c\n"')

  ! strings
  call check('utf16', utf16_len('a' // achar(240) // achar(159) // achar(142) // achar(181)) == 3)
  call check('trunc', utf16_truncate('ab' // achar(240) // achar(159) // achar(142) // achar(181), 3) == 'ab')
  call check('host', url_host('https://www.YouTube.com/watch?v=x&list=y') == 'www.youtube.com')
  call check('param', url_has_param('https://youtube.com/watch?v=x&list=y', 'list'))
  call check('noparam', .not. url_has_param('https://youtube.com/watch?vv=x', 'v'))
  call check('nohost', url_host('hola mundo') == '')
  call check('urlenc', url_encode('a b&ñ') == 'a%20b%26%C3%B1')
  call check('iso', iso8601(1797642154111_int64) == '2026-12-19T01:02:34.111Z')
  call check('replace', replace_all('aXbXc', 'X', '--') == 'a--b--c')
  call check('bar start', progress_bar(0.0, 180, .false.) == '▶️ `0:00` ●' // repeat_str('─', 17) // ' `3:00`')
  call check('bar mid', progress_bar(90.0, 180, .true.) == '⏸️ `1:30` ' // repeat_str('━', 9) // '●' // &
    repeat_str('─', 8) // ' `3:00`')
  call check('bar end', progress_bar(180.0, 180, .false.) == '▶️ `3:00` ' // repeat_str('━', 18) // ' `3:00`')
  call check('bar live', progress_bar(65.0, 0, .false.) == '▶️ `1:05`  🔴 **EN VIVO**')

  ! equalizer
  call check('eq find', eq_find('rock') == 5 .and. eq_find('nope') == 0)
  call eq_set(e, EQ_FLAT)
  call fill_sine(buf, 1000d0)
  ref = buf
  call eq_process(e, buf)
  call check('eq flat identity', all(buf == ref))
  call eq_set(e, eq_find('bass'))
  call check('eq bass shape', eq_response_db(e, 60d0) - eq_response_db(e, 5000d0) > 5d0)
  call check('eq bass headroom', maxval([(eq_response_db(e, 20d0 * 1.1d0**i), i = 0, 72)]) < 4d0)
  call eq_set(e, eq_find('hiphop'))
  call check('eq hiphop shape', eq_response_db(e, 60d0) - eq_response_db(e, 400d0) > 6d0)
  call eq_set(e, eq_find('lofi'))
  call check('eq lofi cuts', eq_response_db(e, 12000d0) < -12d0 .and. eq_response_db(e, 40d0) < -12d0)
  do i = 2, EQ_NPRESETS              ! time-domain gain matches the analytic response
    if (i == EQ_CLEAN) cycle         ! not linear (compressor, limiter)
    call eq_set(e, i)
    call check('eq ' // trim(EQ_KEYS(i)) // ' 100Hz', abs(measured_db(e, 100d0) - eq_response_db(e, 100d0)) < 0.3d0)
    call eq_set(e, i)
    call check('eq ' // trim(EQ_KEYS(i)) // ' 3kHz', abs(measured_db(e, 3000d0) - eq_response_db(e, 3000d0)) < 0.3d0)
  end do
  do i = 2, EQ_NPRESETS              ! full-scale noise stays finite and in range
    call eq_set(e, i)
    call random_number(buf)
    buf = 65534d0 * buf - 32767d0
    call eq_process(e, buf)
    call eq_softclip(buf)
    call check('eq noise ' // trim(EQ_KEYS(i)), all(abs(buf) <= 32767d0))
  end do
  q%guild_id = '100000000000000001'
  ! true clean: under the -1.5 dBFS ceiling even on a full-scale tone, quiet
  ! material comes up (glue + make-up), bass ends up mono, rumble goes
  call eq_set(e, EQ_CLEAN)
  call check('eq clean ceiling', eq_peak(e, 1000d0, 32767d0, 1d0) <= 32767d0 * 10d0**(-1.5d0 / 20d0) + 1d-6)
  call eq_set(e, EQ_CLEAN)
  call check('eq clean lifts quiet', eq_peak(e, 1000d0, 1000d0, 1d0) > 1.2d0 * 1000d0)
  call eq_set(e, EQ_CLEAN)
  call check('eq clean mono bass', eq_peak(e, 50d0, 8000d0, 0d0, xr) < 1.1d0 * xr .and. xr > 0.3d0 * 8000d0)
  call eq_set(e, EQ_CLEAN)
  call check('eq clean rumble', eq_peak(e, 10d0, 8000d0, 1d0) < 0.5d0 * 8000d0)
  call check('eq default clean', q2%eq == EQ_CLEAN)
  q%eq = eq_find('vocal')
  q%playing = .true.
  call check('eq card json', jparse(d, '[' // control_buttons(q) // ']') .and. jlen(d, 1) == 4)
  call check('eq menu default', index(control_buttons(q), '"value":"vocal","description":"Realza la voz, ' // &
    'quita retumbe","emoji":{"name":"🎤"},"default":true}') > 0)
  q%fx = ior(fx_mask_from_key('3d'), fx_mask_from_key('reverb'))
  call check('fx menu', index(control_buttons(q), '"value":"3d","description":"Escenario amplio y profundo, ' // &
    'fijo (no gira)","emoji":{"name":"🌐"},"default":true}') > 0 .and. index(control_buttons(q), '"max_values":6') > 0)

  ! effects
  call check('fx keys', fx_mask_from_key('bass') == 2 .and. fx_mask_from_key('comp') == 0 .and. fx_mask_from_key('nope') == 0)
  call fx_set(fx, 0)
  call fill_sine(buf, 440d0); ref = buf
  call fx_process(fx, buf)
  call check('fx off identity', all(buf == ref))
  ! karaoke: a centred (L == R) mid tone vanishes, a centred bass stays
  call fx_set(fx, fx_mask_from_key('karaoke'))
  call check('fx karaoke voice', fx_rms(fx, 1000d0, .true.) < 0.05d0 * 8000d0 / sqrt(2d0))
  call fx_set(fx, 0); call fx_set(fx, fx_mask_from_key('karaoke'))
  call check('fx karaoke bass', fx_rms(fx, 50d0, .true.) > 0.8d0 * 8000d0 / sqrt(2d0))
  ! compressor comes with any effect: quiet gets louder, loud gets relatively
  ! quieter (bass+ alone scales linearly, so the ratio is the compressor's)
  call fx_set(fx, fx_mask_from_key('bass'))
  fa = fx_rms(fx, 440d0, .true., 500d0)
  call fx_set(fx, 0); call fx_set(fx, fx_mask_from_key('bass'))
  call check('fx comp evens out', fa / (500d0 / sqrt(2d0)) > 2d0 .and. &
    fx_rms(fx, 440d0, .true., 20000d0) / (20000d0 / sqrt(2d0)) < fa / (500d0 / sqrt(2d0)) / 3d0)
  ! 3d: a hard-left signal leaks to the right ear (crossfeed) but stays left-heavy
  call fx_set(fx, fx_mask_from_key('3d'))
  call fx_lr(fx, 440d0, xl, xr)
  call check('fx 3d crossfeed', xr > 0.05d0 * xl .and. xl > 2d0 * xr)
  ! 3d must not move like 8d: same balance a couple of seconds later, and a
  ! centred tone keeps both channels in phase (no anti-phase "swirl")
  fa = xl - xr
  call fx_lr(fx, 440d0, xl, xr)
  call check('fx 3d static', abs((xl - xr) - fa) < 1d-6 * abs(fa))
  call fx_set(fx, 0); call fx_set(fx, fx_mask_from_key('3d'))
  call check('fx 3d in phase', fx_corr(fx, 440d0) > 0.9d0 .and. fx_corr(fx, 3000d0) > 0.9d0)
  ! every combination stays bounded on loud noise after the soft clipper
  do i = 0, 2**FX_N - 1
    call fx_set(fx, 0); call fx_set(fx, i)
    call random_number(buf)
    buf = 60000d0 * (buf - 0.5d0)
    call fx_process(fx, buf)
    call eq_softclip(buf)
    if (.not. all(abs(buf) <= 32767d0)) call check('fx bounded ' // itoa(i), .false.)
  end do
  ! 8d keeps moving: left/right balance differs a couple of seconds apart
  call fx_set(fx, 0); call fx_set(fx, fx_mask_from_key('8d'))
  call fx_lr(fx, 440d0, xl, xr); fa = xl - xr
  call fx_lr(fx, 440d0, xl, xr)
  call check('fx 8d pans', abs((xl - xr) - fa) > 500d0)

  buf = 40000d0
  call eq_softclip(buf)
  call check('eq softclip', all(buf <= 32767d0) .and. all(buf > 30000d0))

  if (fails == 0) then
    print '(A)', 'ALL OK'
  else
    print '(I0,A)', fails, ' FAILED'
    stop 1
  end if
contains
  ! RMS of the left channel after 1 s of a sine (L == R when centred).
  real(real64) function fx_rms(f, hz, centred, amp) result(rms)
    type(fx_t), intent(inout) :: f
    real(real64), intent(in) :: hz
    logical, intent(in) :: centred
    real(real64), intent(in), optional :: amp
    real(real64) :: xl, xr, a
    a = 8000d0
    if (present(amp)) a = amp
    call run_sine(f, hz, a, merge(1d0, 0d0, centred), xl, xr)
    rms = xl
  end function

  ! RMS per ear after 1 s of a hard-left sine.
  subroutine fx_lr(f, hz, xl, xr)
    type(fx_t), intent(inout) :: f
    real(real64), intent(in) :: hz
    real(real64), intent(out) :: xl, xr
    call run_sine(f, hz, 8000d0, 0d0, xl, xr)
  end subroutine

  ! Peak per channel over the second half second of a sine through an eq_t
  ! (left at amplitude a, right at rgain * a); returns the left peak.
  real(real64) function eq_peak(e, hz, a, rgain, rpk) result(lpk)
    type(eq_t), intent(inout) :: e
    real(real64), intent(in) :: hz, a, rgain
    real(real64), intent(out), optional :: rpk
    real(real64) :: x(1920), v, rp
    integer :: fr, k
    lpk = 0; rp = 0
    do fr = 0, 99
      do k = 1, 960
        v = a * sin(2d0 * 3.14159265358979324d0 * hz * (fr * 960 + k - 1) / 48000d0)
        x(2 * k - 1) = v; x(2 * k) = rgain * v
      end do
      call eq_process(e, x)
      if (fr < 50) cycle
      lpk = max(lpk, maxval(abs(x(1::2)))); rp = max(rp, maxval(abs(x(2::2))))
    end do
    if (present(rpk)) rpk = rp
  end function

  ! L/R correlation after 1 s of a centred sine (1 = in phase, -1 = anti-phase).
  real(real64) function fx_corr(f, hz) result(c)
    type(fx_t), intent(inout) :: f
    real(real64), intent(in) :: hz
    real(real64) :: x(1920), v, lr, ll, rr
    integer :: fr, k
    lr = 0; ll = 0; rr = 0
    do fr = 0, 99
      do k = 1, 960
        v = 8000d0 * sin(2d0 * 3.14159265358979324d0 * hz * (fr * 960 + k - 1) / 48000d0)
        x(2 * k - 1) = v; x(2 * k) = v
      end do
      call fx_process(f, x)
      if (fr < 50) cycle
      lr = lr + sum(x(1::2) * x(2::2)); ll = ll + sum(x(1::2)**2); rr = rr + sum(x(2::2)**2)
    end do
    c = lr / sqrt(ll * rr)
  end function

  subroutine run_sine(f, hz, a, rgain, xl, xr)
    type(fx_t), intent(inout) :: f
    real(real64), intent(in) :: hz, a, rgain
    real(real64), intent(out) :: xl, xr
    real(real64) :: x(1920), v
    integer :: fr, k
    xl = 0; xr = 0
    do fr = 0, 99
      do k = 1, 960
        v = a * sin(2d0 * 3.14159265358979324d0 * hz * (fr * 960 + k - 1) / 48000d0)
        x(2 * k - 1) = v; x(2 * k) = rgain * v
      end do
      call fx_process(f, x)
      if (fr < 50) cycle
      xl = xl + sum(x(1::2)**2); xr = xr + sum(x(2::2)**2)
    end do
    xl = sqrt(xl / (50 * 960)); xr = sqrt(xr / (50 * 960))
  end subroutine

  subroutine fill_sine(x, f)
    real(real64), intent(out) :: x(:)
    real(real64), intent(in) :: f
    integer :: k
    do k = 1, size(x) / 2
      x(2 * k - 1) = 8000d0 * sin(2d0 * 3.14159265358979324d0 * f * (k - 1) / 48000d0)
      x(2 * k) = x(2 * k - 1)
    end do
  end subroutine

  ! Steady-state RMS gain of a sine after 25 frames of 20 ms through the EQ.
  real(real64) function measured_db(e, f)
    type(eq_t), intent(inout) :: e
    real(real64), intent(in) :: f
    real(real64) :: x(1920), xin, yo, si, so
    integer :: fr, k
    si = 0; so = 0
    do fr = 0, 24
      do k = 1, 960
        xin = 8000d0 * sin(2d0 * 3.14159265358979324d0 * f * (fr * 960 + k - 1) / 48000d0)
        x(2 * k - 1) = xin; x(2 * k) = xin
      end do
      call eq_process(e, x)
      if (fr < 5) cycle
      do k = 1, 960
        xin = 8000d0 * sin(2d0 * 3.14159265358979324d0 * f * (fr * 960 + k - 1) / 48000d0)
        yo = x(2 * k)
        si = si + xin * xin; so = so + yo * yo
      end do
    end do
    measured_db = 10d0 * log10(so / si)
  end function

  subroutine check(name, ok)
    character(*), intent(in) :: name
    logical, intent(in) :: ok
    if (.not. ok) then
      print '(2A)', 'FAIL: ', name
      fails = fails + 1
    end if
  end subroutine
end program
