! Voice transport encryption for the two "rtpsize" AEAD modes Discord offers.
! Packet layout: RTP header (AAD) | ciphertext | 16-byte tag | 4-byte nonce.
!   aead_aes256_gcm_rtpsize:        AES-256-GCM, 12-byte IV = nonce || 0*8
!   aead_xchacha20_poly1305_rtpsize: XChaCha20-Poly1305 (IETF), 24-byte nonce
!                                    = nonce || 0*20; built from HChaCha20 +
!                                    OpenSSL's ChaCha20-Poly1305.
module voicecrypto
  use iso_c_binding
  use iso_fortran_env, only: int64
  use libs
  implicit none
  private

  integer, parameter, public :: MODE_AES_GCM = 1, MODE_XCHACHA = 2
  integer(int64), parameter :: M32 = 4294967295_int64

  public :: transport_encrypt, hchacha20

contains

  integer(int64) function rotl(x, n)
    integer(int64), intent(in) :: x
    integer, intent(in) :: n
    rotl = iand(ior(ishft(x, n), ishft(x, n - 32)), M32)
  end function

  subroutine qr(s, a, b, c, d)
    integer(int64), intent(inout) :: s(0:15)
    integer, intent(in) :: a, b, c, d
    s(a) = iand(s(a) + s(b), M32); s(d) = rotl(ieor(s(d), s(a)), 16)
    s(c) = iand(s(c) + s(d), M32); s(b) = rotl(ieor(s(b), s(c)), 12)
    s(a) = iand(s(a) + s(b), M32); s(d) = rotl(ieor(s(d), s(a)), 8)
    s(c) = iand(s(c) + s(d), M32); s(b) = rotl(ieor(s(b), s(c)), 7)
  end subroutine

  integer(int64) function le32(b, off)
    integer(c_int8_t), intent(in) :: b(0:)
    integer, intent(in) :: off
    integer :: i
    le32 = 0
    do i = 3, 0, -1
      le32 = ior(ishft(le32, 8), iand(int(b(off + i), int64), 255_int64))
    end do
  end function

  subroutine put_le32(b, off, v)
    integer(c_int8_t), intent(inout) :: b(0:)
    integer, intent(in) :: off
    integer(int64), intent(in) :: v
    integer :: i, x
    do i = 0, 3
      x = int(iand(ishft(v, -8 * i), 255_int64))
      if (x > 127) x = x - 256
      b(off + i) = int(x, c_int8_t)
    end do
  end subroutine

  ! HChaCha20(key[32], nonce16[16]) -> subkey[32]
  subroutine hchacha20(key, n16, sub)
    integer(c_int8_t), intent(in) :: key(0:31), n16(0:15)
    integer(c_int8_t), intent(out) :: sub(0:31)
    integer(int64) :: s(0:15)
    integer :: i
    s(0) = 1634760805_int64; s(1) = 857760878_int64
    s(2) = 2036477234_int64; s(3) = 1797285236_int64
    do i = 0, 7
      s(4 + i) = le32(key, 4 * i)
    end do
    do i = 0, 3
      s(12 + i) = le32(n16, 4 * i)
    end do
    do i = 1, 10
      call qr(s, 0, 4, 8, 12); call qr(s, 1, 5, 9, 13)
      call qr(s, 2, 6, 10, 14); call qr(s, 3, 7, 11, 15)
      call qr(s, 0, 5, 10, 15); call qr(s, 1, 6, 11, 12)
      call qr(s, 2, 7, 8, 13); call qr(s, 3, 4, 9, 14)
    end do
    do i = 0, 3
      call put_le32(sub, 4 * i, s(i))
      call put_le32(sub, 16 + 4 * i, s(12 + i))
    end do
  end subroutine

  ! Encrypt `plain(1:plen)` with RTP header `hdr(1:hlen)` as AAD.
  ! out(1:outlen) receives the full UDP payload. Returns .false. on failure.
  logical function transport_encrypt(mode, key, counter, hdr, hlen, plain, plen, out, outlen)
    integer, intent(in) :: mode
    integer(c_int8_t), intent(in), target :: key(32)
    integer(int64), intent(in) :: counter
    integer(c_int8_t), intent(in), target :: hdr(*)
    integer, intent(in) :: hlen, plen
    integer(c_int8_t), intent(in), target :: plain(*)
    integer(c_int8_t), intent(inout), target :: out(:)
    integer, intent(out) :: outlen
    integer(c_int8_t), target :: iv(12), n16(16), subkey(32), tag(16)
    integer(c_int8_t) :: cnt(4)
    type(c_ptr) :: ctx, cipher
    integer(c_int) :: l1, l2, r
    integer :: i, x

    transport_encrypt = .false.
    outlen = 0
    if (size(out) < hlen + plen + 20) return
    do i = 1, 4
      x = int(iand(ishft(counter, -8 * (4 - i)), 255_int64))
      if (x > 127) x = x - 256
      cnt(i) = int(x, c_int8_t)
    end do
    iv = 0
    if (mode == MODE_AES_GCM) then
      iv(1:4) = cnt
      cipher = EVP_aes_256_gcm()
    else
      n16 = 0
      n16(1:4) = cnt
      call hchacha20(key, n16, subkey)
      cipher = EVP_chacha20_poly1305()
    end if

    out(1:hlen) = hdr(1:hlen)
    ctx = EVP_CIPHER_CTX_new()
    if (.not. c_associated(ctx)) return
    if (mode == MODE_AES_GCM) then
      r = EVP_EncryptInit_ex(ctx, cipher, c_null_ptr, c_loc(key), c_loc(iv))
    else
      r = EVP_EncryptInit_ex(ctx, cipher, c_null_ptr, c_loc(subkey), c_loc(iv))
    end if
    if (r /= 1) goto 99
    r = EVP_EncryptUpdate(ctx, c_null_ptr, l1, c_loc(hdr), int(hlen, c_int))
    if (r /= 1) goto 99
    r = EVP_EncryptUpdate(ctx, c_loc(out(hlen + 1)), l1, c_loc(plain), int(plen, c_int))
    if (r /= 1) goto 99
    r = EVP_EncryptFinal_ex(ctx, c_loc(out(hlen + 1 + l1)), l2)
    if (r /= 1) goto 99
    r = EVP_CIPHER_CTX_ctrl(ctx, EVP_CTRL_AEAD_GET_TAG, 16_c_int, c_loc(tag))
    if (r /= 1) goto 99
    outlen = hlen + l1 + l2
    out(outlen + 1:outlen + 16) = tag
    out(outlen + 17:outlen + 20) = cnt
    outlen = outlen + 20
    transport_encrypt = .true.
99  call EVP_CIPHER_CTX_free(ctx)
  end function

end module voicecrypto
