! Stackable effects run after the equalizer on the 48 kHz interleaved stereo
! PCM. Fixed order, like a DTS:X / Atmos style chain: the compressor always
! goes first (it is not an option, any effect brings it in), then karaoke,
! bass, the spatial stage and the rooms last. Pure DSP with no shared state;
! callers hold slot_lock while touching an fx_t.
module effects
  use iso_fortran_env, only: real64
  use equalizer, only: biquad, LOWPASS, HIGHPASS
  implicit none
  private

  integer, parameter, public :: FX_N = 6
  integer, parameter, public :: FX_KARAOKE = 1, FX_BASS = 2, FX_3D = 3, FX_8D = 4, &
    FX_ECHO = 5, FX_REVERB = 6
  character(8), parameter, public :: FX_KEYS(FX_N) = [character(8) :: &
    'karaoke', 'bass', '3d', '8d', 'echo', 'reverb']
  character(16), parameter, public :: FX_NAMES(FX_N) = [character(16) :: &
    'Karaoke', 'Bajo+', 'Inmersivo 3D', 'Audio 8D', 'Eco', 'Sala']
  character(8), parameter, public :: FX_EMOJI(FX_N) = [character(8) :: &
    '🎙️', '🔊', '🌐', '🔄', '⛰️', '🏛️']
  character(50), parameter, public :: FX_DESC(FX_N) = [character(50) :: &
    'Quita la voz central y deja el bajo', &
    'Bajo psicoacústico: se siente en parlantes chicos', 'Escenario amplio y profundo, fijo (no gira)', &
    'El sonido gira alrededor de tu cabeza', 'Eco ping-pong estéreo', 'Reverberación de sala grande']

  real(real64), parameter :: FS = 48000d0, PI = 3.14159265358979324d0
  integer, parameter :: DL = 2048                      ! 3D delay line (42 ms)
  integer, parameter :: ECHO_LEN = 15840               ! 330 ms
  integer, parameter :: NCOMB = 8, NAP = 4
  ! Freeverb tunings at 44.1 kHz, scaled to 48 kHz in fx_set
  integer, parameter :: COMB_T(NCOMB) = [1116, 1188, 1277, 1356, 1422, 1491, 1557, 1617]
  integer, parameter :: AP_T(NAP) = [556, 441, 341, 225], SPREAD = 23

  type :: bq_t
    real(real64) :: c(5) = 0d0, z(2) = 0d0
  end type

  type, public :: fx_t
    integer :: mask = 0
    ! karaoke / bass+ / 3d / 8d filters
    type(bq_t) :: kar_lp, bass_lp, bass_hp, bass_top, side_hp, shadow(2), amb_lp(2), back_lp(2)
    ! compressor
    real(real64) :: env = 0d0
    ! 3d delay line
    real(real64) :: d3(0:DL - 1, 2) = 0d0
    integer :: d3pos = 0
    ! 8d rotation
    real(real64) :: phase = 0d0
    ! echo
    real(real64), allocatable :: eb(:, :)
    integer :: epos = 1
    real(real64) :: elp(2) = 0d0
    ! reverb
    real(real64), allocatable :: comb(:, :, :), ap(:, :, :)
    integer :: clen(NCOMB, 2) = 0, alen(NAP, 2) = 0, cpos(NCOMB, 2) = 1, apos(NAP, 2) = 1
    real(real64) :: cst(NCOMB, 2) = 0d0
  end type

  public :: fx_set, fx_process, fx_mask_from_key, fx_has

contains

  logical function fx_has(mask, k)
    integer, intent(in) :: mask, k
    fx_has = btest(mask, k - 1)
  end function

  ! Bit for a key, 0 when unknown.
  integer function fx_mask_from_key(key) result(m)
    character(*), intent(in) :: key
    integer :: i
    m = 0
    do i = 1, FX_N
      if (trim(FX_KEYS(i)) == key) m = ibset(0, i - 1)
    end do
  end function

  subroutine bq_init(b, kind, f0, q)
    type(bq_t), intent(out) :: b
    integer, intent(in) :: kind
    real(real64), intent(in) :: f0, q
    call biquad(kind, f0, 0d0, q, b%c)
    b%z = 0d0
  end subroutine

  real(real64) function bq(b, x) result(y)
    type(bq_t), intent(inout) :: b
    real(real64), intent(in) :: x
    y = b%c(1) * x + b%z(1)
    b%z(1) = b%c(2) * x - b%c(4) * y + b%z(2)
    b%z(2) = b%c(3) * x - b%c(5) * y
  end function

  ! Switch to a new effect set. Effects that were already on keep their state
  ! (no click); newly enabled ones start clean. The compressor follows "any
  ! effect on".
  subroutine fx_set(f, mask)
    type(fx_t), intent(inout) :: f
    integer, intent(in) :: mask
    integer :: new, kept, ch
    new = iand(mask, not(f%mask))
    kept = iand(mask, f%mask)
    if (f%mask == 0) f%env = 0d0
    f%mask = iand(mask, 2**FX_N - 1)
    if (fx_has(new, FX_KARAOKE)) call bq_init(f%kar_lp, LOWPASS, 160d0, 0.707d0)
    if (fx_has(new, FX_BASS)) then
      call bq_init(f%bass_lp, LOWPASS, 120d0, 0.707d0)
      call bq_init(f%bass_hp, HIGHPASS, 140d0, 0.707d0)
      call bq_init(f%bass_top, LOWPASS, 500d0, 0.707d0)
    end if
    if (fx_has(new, FX_3D)) then
      call bq_init(f%side_hp, HIGHPASS, 250d0, 0.707d0)
      call bq_init(f%shadow(1), LOWPASS, 700d0, 0.707d0)
      call bq_init(f%shadow(2), LOWPASS, 700d0, 0.707d0)
      call bq_init(f%amb_lp(1), LOWPASS, 5000d0, 0.707d0)
      call bq_init(f%amb_lp(2), LOWPASS, 5000d0, 0.707d0)
      f%d3 = 0d0
      f%d3pos = 0
    end if
    if (fx_has(new, FX_8D)) then
      call bq_init(f%back_lp(1), LOWPASS, 2500d0, 0.707d0)
      call bq_init(f%back_lp(2), LOWPASS, 2500d0, 0.707d0)
      f%phase = 0d0
    end if
    if (fx_has(new, FX_ECHO)) then
      if (.not. allocated(f%eb)) allocate(f%eb(ECHO_LEN, 2))
      f%eb = 0d0
      f%epos = 1
      f%elp = 0d0
    end if
    ! 8D carries a light room of its own, so it shares the reverb tank
    if ((fx_has(new, FX_REVERB) .or. fx_has(new, FX_8D)) .and. &
        .not. (fx_has(kept, FX_REVERB) .or. fx_has(kept, FX_8D))) then
      if (.not. allocated(f%comb)) then
        do ch = 1, 2
          f%clen(:, ch) = nint((COMB_T + (ch - 1) * SPREAD) * FS / 44100d0)
          f%alen(:, ch) = nint((AP_T + (ch - 1) * SPREAD) * FS / 44100d0)
        end do
        allocate(f%comb(maxval(f%clen), NCOMB, 2), f%ap(maxval(f%alen), NAP, 2))
      end if
      f%comb = 0d0; f%ap = 0d0; f%cst = 0d0
      f%cpos = 1; f%apos = 1
    end if
  end subroutine

  ! Process one block of interleaved stereo samples in place.
  subroutine fx_process(f, x)
    type(fx_t), intent(inout) :: f
    real(real64), intent(inout) :: x(:)
    integer :: i
    real(real64) :: l, r, wet
    if (f%mask == 0) return
    wet = 0d0
    if (fx_has(f%mask, FX_8D)) wet = 0.10d0
    if (fx_has(f%mask, FX_REVERB)) wet = 0.22d0
    do i = 1, size(x) - 1, 2
      l = x(i); r = x(i + 1)
      call compressor(f, l, r)
      if (fx_has(f%mask, FX_KARAOKE)) call karaoke(f, l, r)
      if (fx_has(f%mask, FX_BASS)) call bassplus(f, l, r)
      if (fx_has(f%mask, FX_3D)) call immersive(f, l, r)
      if (fx_has(f%mask, FX_8D)) call rotate8d(f, l, r)
      if (fx_has(f%mask, FX_ECHO)) call echo(f, l, r)
      if (wet > 0d0) call reverb(f, l, r, wet)
      x(i) = l; x(i + 1) = r
    end do
    call denorm(f%kar_lp); call denorm(f%bass_lp); call denorm(f%bass_hp); call denorm(f%bass_top)
    call denorm(f%side_hp); call denorm(f%shadow(1)); call denorm(f%shadow(2))
    call denorm(f%amb_lp(1)); call denorm(f%amb_lp(2))
    call denorm(f%back_lp(1)); call denorm(f%back_lp(2))
    if (abs(f%env) < 1d-15) f%env = 0d0
    if (wet > 0d0) then
      where (abs(f%cst) < 1d-15) f%cst = 0d0
    end if
  contains
    subroutine denorm(b)                       ! no denormals after silence
      type(bq_t), intent(inout) :: b
      where (abs(b%z) < 1d-15) b%z = 0d0
    end subroutine
  end subroutine

  ! Mid/side: drop the centre (where the voice sits) but keep the bass under it.
  subroutine karaoke(f, l, r)
    type(fx_t), intent(inout) :: f
    real(real64), intent(inout) :: l, r
    real(real64) :: m, s, low
    m = 0.5d0 * (l + r); s = 0.5d0 * (l - r)
    low = bq(f%kar_lp, m)
    l = low + 1.4d0 * s
    r = low - 1.4d0 * s
  end subroutine

  ! Stereo-linked RMS compressor: -24 dBFS threshold, 3:1, 8 dB soft knee,
  ! 10 ms attack / 200 ms release, +8 dB make-up.
  subroutine compressor(f, l, r)
    type(fx_t), intent(inout) :: f
    real(real64), intent(inout) :: l, r
    real(real64), parameter :: THR = -24d0, RATIO = 3d0, KNEE = 8d0, MAKEUP = 8d0
    real(real64), parameter :: ATT = exp(-1d0 / (0.010d0 * FS)), REL = exp(-1d0 / (0.200d0 * FS))
    real(real64) :: p, a, lvl, over, gr, g
    p = max(l * l, r * r) / 32768d0**2
    a = merge(ATT, REL, p > f%env)
    f%env = a * f%env + (1d0 - a) * p
    lvl = 10d0 * log10(f%env + 1d-12)
    over = lvl - THR
    if (2d0 * over < -KNEE) then
      gr = 0d0
    else if (2d0 * abs(over) <= KNEE) then
      gr = (1d0 / RATIO - 1d0) * (over + KNEE / 2d0)**2 / (2d0 * KNEE)
    else
      gr = (1d0 / RATIO - 1d0) * over
    end if
    g = 10d0**((gr + MAKEUP) / 20d0)
    l = l * g; r = r * g
  end subroutine

  ! Psychoacoustic bass (MaxxBass / TruBass idea): rectifying the sub band
  ! makes its harmonics, which the ear reads as the missing fundamental.
  subroutine bassplus(f, l, r)
    type(fx_t), intent(inout) :: f
    real(real64), intent(inout) :: l, r
    real(real64) :: sub, h
    sub = bq(f%bass_lp, 0.5d0 * (l + r))
    h = bq(f%bass_top, bq(f%bass_hp, abs(sub)))
    l = l + 0.9d0 * h + 0.25d0 * sub
    r = r + 0.9d0 * h + 0.25d0 * sub
  end subroutine

  ! Static spatialiser, built so it never smears the way 8D does: the centre
  ! stays put, the side widens a little above 250 Hz (bass stays mono), each
  ! ear gets the other channel ~0.3 ms late through a head-shadow low-pass
  ! (virtual speakers at +-30 deg) and depth comes from early reflections.
  ! Every leak is in phase, so on speakers nothing comes out anti-phase and
  ! the image does not wander when you move your head.
  subroutine immersive(f, l, r)
    type(fx_t), intent(inout) :: f
    real(real64), intent(inout) :: l, r
    integer, parameter :: ITD = 14
    integer, parameter :: ERL(3) = [336, 912, 1488], ERR(3) = [624, 1200, 1776]
    real(real64), parameter :: ERG(3) = [0.16d0, 0.11d0, 0.07d0]
    real(real64) :: m, s, wl, wr, xl, xr, al, ar
    integer :: k
    m = 0.5d0 * (l + r); s = 0.5d0 * (l - r)
    s = s + 0.4d0 * bq(f%side_hp, s)
    wl = m + s; wr = m - s
    f%d3(f%d3pos, 1) = wl; f%d3(f%d3pos, 2) = wr
    xl = wl + 0.28d0 * bq(f%shadow(1), tap(2, ITD))
    xr = wr + 0.28d0 * bq(f%shadow(2), tap(1, ITD))
    al = 0d0; ar = 0d0
    do k = 1, 3                               ! reflections alternate walls
      al = al + ERG(k) * tap(1 + mod(k + 1, 2), ERL(k))
      ar = ar + ERG(k) * tap(2 - mod(k + 1, 2), ERR(k))
    end do
    l = 0.75d0 * (xl + bq(f%amb_lp(1), al))
    r = 0.75d0 * (xr + bq(f%amb_lp(2), ar))
    f%d3pos = mod(f%d3pos + 1, DL)
  contains
    real(real64) function tap(ch, n)
      integer, intent(in) :: ch, n
      tap = f%d3(modulo(f%d3pos - n, DL), ch)
    end function
  end subroutine

  ! "8D": equal-power pan circling once every 9 s, duller when it is behind.
  subroutine rotate8d(f, l, r)
    type(fx_t), intent(inout) :: f
    real(real64), intent(inout) :: l, r
    real(real64), parameter :: STEP = 2d0 * PI / (9d0 * FS)
    real(real64) :: m, s, p, back
    m = 0.5d0 * (l + r); s = 0.5d0 * (l - r)
    p = PI / 4d0 * (1d0 + 0.95d0 * sin(f%phase))
    back = 0.25d0 * (1d0 - cos(f%phase))     ! 0 in front, 0.5 behind
    l = sqrt(2d0) * cos(p) * m + 0.4d0 * s
    r = sqrt(2d0) * sin(p) * m - 0.4d0 * s
    l = (1d0 - back) * l + back * bq(f%back_lp(1), l)
    r = (1d0 - back) * r + back * bq(f%back_lp(2), r)
    f%phase = f%phase + STEP
    if (f%phase > 2d0 * PI) f%phase = f%phase - 2d0 * PI
  end subroutine

  ! Ping-pong echo, 330 ms, darker on every bounce.
  subroutine echo(f, l, r)
    type(fx_t), intent(inout) :: f
    real(real64), intent(inout) :: l, r
    real(real64), parameter :: FB = 0.42d0, WET = 0.35d0, DAMP = 0.4d0
    real(real64) :: yl, yr
    yl = f%eb(f%epos, 1); yr = f%eb(f%epos, 2)
    f%elp(1) = f%elp(1) + DAMP * (yl - f%elp(1))
    f%elp(2) = f%elp(2) + DAMP * (yr - f%elp(2))
    f%eb(f%epos, 1) = 0.5d0 * (l + r) + FB * f%elp(2)
    f%eb(f%epos, 2) = FB * f%elp(1)
    f%epos = mod(f%epos, ECHO_LEN) + 1
    l = l + WET * yl; r = r + WET * yr
  end subroutine

  ! Freeverb (Jezar): 8 damped combs + 4 allpasses per channel.
  subroutine reverb(f, l, r, wet)
    type(fx_t), intent(inout) :: f
    real(real64), intent(inout) :: l, r
    real(real64), intent(in) :: wet
    real(real64), parameter :: ROOM = 0.84d0, DAMP = 0.2d0, GAIN = 0.015d0
    real(real64) :: inp, o(2), y, b
    integer :: ch, k, p
    inp = (l + r) * GAIN
    do ch = 1, 2
      o(ch) = 0d0
      do k = 1, NCOMB
        p = f%cpos(k, ch)
        y = f%comb(p, k, ch)
        f%cst(k, ch) = y * (1d0 - DAMP) + f%cst(k, ch) * DAMP
        f%comb(p, k, ch) = inp + f%cst(k, ch) * ROOM
        f%cpos(k, ch) = mod(p, f%clen(k, ch)) + 1
        o(ch) = o(ch) + y
      end do
      do k = 1, NAP
        p = f%apos(k, ch)
        b = f%ap(p, k, ch)
        f%ap(p, k, ch) = o(ch) + 0.5d0 * b
        o(ch) = b - o(ch)
        f%apos(k, ch) = mod(p, f%alen(k, ch)) + 1
      end do
    end do
    l = (1d0 - 0.5d0 * wet) * l + 3d0 * wet * o(1)
    r = (1d0 - 0.5d0 * wet) * r + 3d0 * wet * o(2)
  end subroutine

end module effects
