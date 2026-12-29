! Equalizer presets: a short cascade of RBJ biquads (Audio EQ Cookbook) run in
! place on the 48 kHz interleaved stereo PCM the audio thread encodes. Pure
! DSP with no shared state; callers hold slot_lock while touching an eq_t.
module equalizer
  use iso_fortran_env, only: real64
  implicit none
  private

  integer, parameter, public :: EQ_NPRESETS = 10, EQ_FLAT = 1, EQ_CLEAN = 2
  integer, parameter :: MAXB = 6, LA = 72      ! limiter look-ahead (1.5 ms)
  integer, parameter, public :: LOWSHELF = 1, HIGHSHELF = 2, PEAK = 3, LOWPASS = 4, HIGHPASS = 5
  real(real64), parameter :: FS = 48000d0, PI = 3.14159265358979324d0
  real(real64), parameter :: CLIP_KNEE = 0.85d0 * 32767d0

  character(8), parameter, public :: EQ_KEYS(EQ_NPRESETS) = [character(8) :: &
    'flat', 'clean', 'bass', 'hiphop', 'rock', 'pop', 'vocal', 'treble', 'lofi', 'night']
  character(16), parameter, public :: EQ_NAMES(EQ_NPRESETS) = [character(16) :: &
    'Plano', 'True Clean', 'Bass boost', 'Hip-hop', 'Rock', 'Pop', 'Voces', 'Agudos', 'Lo-fi', 'Noche']
  character(8), parameter, public :: EQ_EMOJI(EQ_NPRESETS) = [character(8) :: &
    '➖', '💎', '💥', '🎧', '🎸', '✨', '🎤', '🔔', '📻', '🌙']
  character(48), parameter, public :: EQ_DESC(EQ_NPRESETS) = [character(48) :: &
    'Sin ecualización', 'Masterizado: lleno, limpio y con pegada', 'Graves más fuertes', 'Sub-bajo con punch y voz clara', 'Graves y agudos, medios atrás', &
    'Medios presentes y brillantes', 'Realza la voz, quita retumbe', 'Más brillo', &
    'Radio vieja: sin graves ni agudos', 'Graves suaves para escuchar bajito']

  type, public :: eq_t
    integer :: preset = EQ_FLAT, nb = 0
    real(real64) :: pre = 1d0                 ! linear preamp (headroom for boosts)
    real(real64) :: c(5, MAXB) = 0d0          ! b0 b1 b2 a1 a2, a0 normalised to 1
    real(real64) :: z(2, 2, MAXB) = 0d0       ! transposed DF-II state (z1:z2, channel, band)
    ! True Clean: glue compressor, side high-pass, limiter
    real(real64) :: env = 0d0, glim = 1d0, sc(5) = 0d0, sz(2) = 0d0, la(2, 0:LA - 1) = 0d0
    integer :: lapos = 0
  end type

  public :: eq_set, eq_process, eq_softclip, eq_response_db, eq_find, biquad

contains

  ! Preset index for a key, 0 when unknown.
  integer function eq_find(key)
    character(*), intent(in) :: key
    integer :: i
    eq_find = 0
    do i = 1, EQ_NPRESETS
      if (trim(EQ_KEYS(i)) == key) eq_find = i
    end do
  end function

  subroutine preset_bands(p, kind, f, g, q, nb)
    integer, intent(in) :: p
    integer, intent(out) :: kind(MAXB), nb
    real(real64), intent(out) :: f(MAXB), g(MAXB), q(MAXB)
    nb = 0
    select case (p)
    case (EQ_CLEAN)     ! true clean: clean-up and tone bands, the rest is in master
      call add(HIGHPASS, 25d0, 0d0, 0.707d0); call add(PEAK, 300d0, -1.5d0, 0.8d0)
      call add(LOWSHELF, 100d0, 1.5d0, 0.7d0); call add(HIGHSHELF, 10000d0, 1.5d0, 0.7d0)
    case (3)            ! bass boost
      call add(LOWSHELF, 110d0, 7d0, 0.7d0); call add(PEAK, 300d0, -1.5d0, 1.0d0)
    case (4)            ! hip-hop
      call add(PEAK, 60d0, 5d0, 0.9d0); call add(LOWSHELF, 150d0, 2d0, 0.7d0)
      call add(PEAK, 400d0, -2.5d0, 1.0d0); call add(PEAK, 3000d0, 2d0, 1.0d0)
      call add(HIGHSHELF, 10000d0, 2d0, 0.7d0)
    case (5)            ! rock
      call add(LOWSHELF, 90d0, 4d0, 0.7d0); call add(PEAK, 450d0, -2.5d0, 0.9d0)
      call add(PEAK, 2500d0, 2d0, 1.0d0); call add(HIGHSHELF, 8000d0, 4d0, 0.7d0)
    case (6)            ! pop
      call add(PEAK, 150d0, 1.5d0, 0.8d0); call add(PEAK, 1000d0, 2.5d0, 0.9d0)
      call add(PEAK, 3000d0, 2d0, 1.0d0); call add(HIGHSHELF, 10000d0, -1d0, 0.7d0)
    case (7)            ! vocal
      call add(HIGHPASS, 90d0, 0d0, 0.707d0); call add(PEAK, 300d0, -2d0, 1.0d0)
      call add(PEAK, 2500d0, 4d0, 1.0d0); call add(PEAK, 5000d0, 2d0, 1.2d0)
      call add(HIGHSHELF, 10000d0, -1d0, 0.7d0)
    case (8)            ! treble
      call add(PEAK, 200d0, -1d0, 0.8d0); call add(HIGHSHELF, 4000d0, 6d0, 0.7d0)
    case (9)            ! lo-fi
      call add(HIGHPASS, 150d0, 0d0, 0.707d0); call add(LOWPASS, 4500d0, 0d0, 0.707d0)
      call add(PEAK, 1000d0, 2d0, 0.7d0)
    case (10)           ! night
      call add(LOWSHELF, 120d0, -6d0, 0.7d0); call add(PEAK, 2500d0, 1.5d0, 0.9d0)
      call add(HIGHSHELF, 8000d0, -3d0, 0.7d0)
    end select
  contains
    subroutine add(k, fc, gain, qq)
      integer, intent(in) :: k
      real(real64), intent(in) :: fc, gain, qq
      nb = nb + 1
      kind(nb) = k; f(nb) = fc; g(nb) = gain; q(nb) = qq
    end subroutine
  end subroutine

  ! RBJ cookbook coefficients; shelves use Q as their slope parameter.
  subroutine biquad(kind, f0, gdb, q, c)
    integer, intent(in) :: kind
    real(real64), intent(in) :: f0, gdb, q
    real(real64), intent(out) :: c(5)
    real(real64) :: amp, w, cw, al, sa, b(0:2), den(0:2)
    amp = 10d0**(gdb / 40d0)
    w = 2d0 * PI * f0 / FS
    cw = cos(w)
    al = sin(w) / (2d0 * q)
    select case (kind)
    case (PEAK)
      b = [1d0 + al * amp, -2d0 * cw, 1d0 - al * amp]
      den = [1d0 + al / amp, -2d0 * cw, 1d0 - al / amp]
    case (LOWSHELF)
      sa = 2d0 * sqrt(amp) * al
      b = [amp * ((amp + 1) - (amp - 1) * cw + sa), 2 * amp * ((amp - 1) - (amp + 1) * cw), amp * ((amp + 1) - (amp - 1) * cw - sa)]
      den = [(amp + 1) + (amp - 1) * cw + sa, -2 * ((amp - 1) + (amp + 1) * cw), (amp + 1) + (amp - 1) * cw - sa]
    case (HIGHSHELF)
      sa = 2d0 * sqrt(amp) * al
      b = [amp * ((amp + 1) + (amp - 1) * cw + sa), -2 * amp * ((amp - 1) + (amp + 1) * cw), amp * ((amp + 1) + (amp - 1) * cw - sa)]
      den = [(amp + 1) - (amp - 1) * cw + sa, 2 * ((amp - 1) - (amp + 1) * cw), (amp + 1) - (amp - 1) * cw - sa]
    case (LOWPASS)
      b = [(1 - cw) / 2, 1 - cw, (1 - cw) / 2]
      den = [1 + al, -2 * cw, 1 - al]
    case default        ! HIGHPASS
      b = [(1 + cw) / 2, -(1 + cw), (1 + cw) / 2]
      den = [1 + al, -2 * cw, 1 - al]
    end select
    c = [b(0), b(1), b(2), den(1), den(2)] / den(0)
  end subroutine

  ! Load a preset (unknown index -> flat) and clear the filter state. The
  ! preamp takes back half of the curve's peak boost; the soft clipper and the
  ! volume (50% by default) cover the rest.
  subroutine eq_set(e, p)
    type(eq_t), intent(inout) :: e
    integer, intent(in) :: p
    integer :: kind(MAXB), i
    real(real64) :: f(MAXB), g(MAXB), q(MAXB), pk
    e%preset = p
    if (p < 1 .or. p > EQ_NPRESETS) e%preset = EQ_FLAT
    call preset_bands(e%preset, kind, f, g, q, e%nb)
    do i = 1, e%nb
      call biquad(kind(i), f(i), g(i), q(i), e%c(:, i))
    end do
    e%z = 0d0
    e%pre = 1d0
    pk = -huge(1d0)
    do i = 0, 120                             ! 20 Hz .. 20 kHz, log spaced
      pk = max(pk, eq_response_db(e, 20d0 * 1000d0**(i / 120d0)))
    end do
    if (e%nb > 0) e%pre = 10d0**(-0.5d0 * max(0d0, pk) / 20d0)
    if (e%preset == EQ_CLEAN) e%pre = 1d0     ! the limiter takes care of headroom
    call biquad(HIGHPASS, 120d0, 0d0, 0.707d0, e%sc)
    e%sz = 0d0; e%env = 0d0; e%glim = 1d0; e%la = 0d0; e%lapos = 0
  end subroutine

  ! Filter one block of interleaved stereo samples in place (no-op when flat).
  subroutine eq_process(e, x)
    type(eq_t), intent(inout) :: e
    real(real64), intent(inout) :: x(:)
    integer :: i, ch, k
    real(real64) :: v, y
    if (e%nb == 0) return
    if (e%preset == EQ_CLEAN) then
      call master(e, x)
      return
    end if
    do i = 1, size(x)
      ch = 2 - mod(i, 2)
      v = x(i) * e%pre
      do k = 1, e%nb
        y = e%c(1, k) * v + e%z(1, ch, k)
        e%z(1, ch, k) = e%c(2, k) * v - e%c(4, k) * y + e%z(2, ch, k)
        e%z(2, ch, k) = e%c(3, k) * v - e%c(5, k) * y
        v = y
      end do
      x(i) = v
    end do
    where (abs(e%z) < 1d-15) e%z = 0d0       ! no denormals after silence
  end subroutine

  ! "True Clean": a light mastering chain in the usual order. Clean-up EQ
  ! (25 Hz high-pass, -1.5 dB at 300 Hz), glue compression (2:1, slow attack,
  ! 1-3 dB on typical music), tape-style saturation, tone EQ (+1.5 dB shelves
  ! at 100 Hz and 10 kHz), mono bass under 120 Hz with a slightly wider top,
  ! and a look-ahead limiter with its ceiling at -1.5 dBFS (sample peak, a
  ! margin for the -1 dBTP target).
  subroutine master(e, x)
    type(eq_t), intent(inout) :: e
    real(real64), intent(inout) :: x(:)
    real(real64), parameter :: THR = -14d0, RATIO = 2d0, KNEE = 6d0, MAKEUP = 1.5d0
    real(real64), parameter :: ATT = exp(-1d0 / (0.030d0 * FS)), REL = exp(-1d0 / (0.250d0 * FS))
    real(real64), parameter :: SAT_K = 2d0, SAT_MIX = 0.5d0, WIDTH = 1.15d0
    real(real64), parameter :: CEIL = 32767d0 * 10d0**(-1.5d0 / 20d0), DRIVE = 10d0**(1d0 / 20d0)
    real(real64), parameter :: LATT = exp(-1d0 / (0.0005d0 * FS)), LREL = exp(-1d0 / (0.080d0 * FS))
    real(real64) :: v(2), o(2), p, a, over, gr, m, s, tgt, y
    integer :: i, ch
    do i = 1, size(x) - 1, 2
      v = x(i:i + 1)
      do ch = 1, 2
        v(ch) = band(2, ch, band(1, ch, v(ch)))
      end do
      ! glue compressor, stereo linked
      p = max(v(1)**2, v(2)**2) / 32768d0**2
      a = merge(ATT, REL, p > e%env)
      e%env = a * e%env + (1d0 - a) * p
      over = 10d0 * log10(e%env + 1d-12) - THR
      if (2d0 * over < -KNEE) then
        gr = 0d0
      else if (2d0 * abs(over) <= KNEE) then
        gr = (1d0 / RATIO - 1d0) * (over + KNEE / 2d0)**2 / (2d0 * KNEE)
      else
        gr = (1d0 / RATIO - 1d0) * over
      end if
      v = v * 10d0**((gr + MAKEUP) / 20d0)
      ! saturation: transparent when quiet, rounds the peaks (odd harmonics)
      v = v / 32768d0
      v = (1d0 - SAT_MIX) * v + SAT_MIX * tanh(SAT_K * v) / SAT_K
      v = v * 32768d0
      do ch = 1, 2
        v(ch) = band(4, ch, band(3, ch, v(ch)))
      end do
      ! stereo image: the side loses everything under 120 Hz, the rest widens
      m = 0.5d0 * (v(1) + v(2)); s = 0.5d0 * (v(1) - v(2))
      y = e%sc(1) * s + e%sz(1)
      e%sz(1) = e%sc(2) * s - e%sc(4) * y + e%sz(2)
      e%sz(2) = e%sc(3) * s - e%sc(5) * y
      s = WIDTH * y
      ! limiter: the gain sees 1.5 ms ahead of the sample it is applied to
      o = e%la(:, e%lapos)
      e%la(1, e%lapos) = DRIVE * (m + s); e%la(2, e%lapos) = DRIVE * (m - s)
      e%lapos = mod(e%lapos + 1, LA)
      tgt = min(1d0, CEIL / max(maxval(abs(e%la)), 1d0))
      a = merge(LATT, LREL, tgt < e%glim)
      e%glim = a * e%glim + (1d0 - a) * tgt
      x(i:i + 1) = max(-CEIL, min(CEIL, e%glim * o))
    end do
    where (abs(e%z) < 1d-15) e%z = 0d0
    where (abs(e%sz) < 1d-15) e%sz = 0d0
    if (e%env < 1d-15) e%env = 0d0
  contains
    real(real64) function band(k, ch, xin) result(yb)
      integer, intent(in) :: k, ch
      real(real64), intent(in) :: xin
      yb = e%c(1, k) * xin + e%z(1, ch, k)
      e%z(1, ch, k) = e%c(2, k) * xin - e%c(4, k) * yb + e%z(2, ch, k)
      e%z(2, ch, k) = e%c(3, k) * xin - e%c(5, k) * yb
    end function
  end subroutine

  ! Smooth knee above 85% of full scale instead of hard clipping at 16 bits.
  subroutine eq_softclip(x)
    real(real64), intent(inout) :: x(:)
    real(real64), parameter :: room = 32767d0 - CLIP_KNEE
    integer :: i
    do i = 1, size(x)
      if (abs(x(i)) > CLIP_KNEE) x(i) = sign(CLIP_KNEE + room * tanh((abs(x(i)) - CLIP_KNEE) / room), x(i))
    end do
  end subroutine

  ! Magnitude response in dB at f Hz (preamp included).
  real(real64) function eq_response_db(e, f) result(db)
    type(eq_t), intent(in) :: e
    real(real64), intent(in) :: f
    complex(real64) :: z1, z2, h
    integer :: k
    z1 = exp(cmplx(0d0, -2d0 * PI * f / FS, real64))
    z2 = z1 * z1
    h = cmplx(e%pre, 0d0, real64)
    do k = 1, e%nb
      h = h * (e%c(1, k) + e%c(2, k) * z1 + e%c(3, k) * z2) / (1d0 + e%c(4, k) * z1 + e%c(5, k) * z2)
    end do
    db = 20d0 * log10(max(abs(h), 1d-12))
  end function

end module equalizer
