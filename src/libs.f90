! Bindings for the external C libraries: libcurl (HTTPS + WebSocket),
! libopus (encoder), OpenSSL libcrypto (AEAD for the voice transport) and
! libdave (Discord's DAVE end-to-end encryption).
!
! curl_easy_setopt/curl_easy_getinfo are variadic; they are bound once per
! argument type (long, pointer, function pointer, curl_off_t), which matches
! the Linux x86_64/aarch64 calling convention for these argument kinds.
module libs
  use iso_c_binding
  implicit none
  public

  ! ---- libcurl ----
  integer(c_int), parameter :: CURLOPT_URL = 10002, CURLOPT_WRITEFUNCTION = 20011, &
    CURLOPT_WRITEDATA = 10001, CURLOPT_HTTPHEADER = 10023, CURLOPT_POSTFIELDS = 10015, &
    CURLOPT_POSTFIELDSIZE_LARGE = 30120, CURLOPT_CUSTOMREQUEST = 10036, &
    CURLOPT_TIMEOUT_MS = 155, CURLOPT_CONNECTTIMEOUT_MS = 156, CURLOPT_NOSIGNAL = 99, &
    CURLOPT_CONNECT_ONLY = 141, CURLOPT_USERAGENT = 10018, CURLOPT_ACCEPT_ENCODING = 10102, &
    CURLOPT_HTTPGET = 80, CURLOPT_POST = 47, CURLOPT_PROTOCOLS_STR = 10318, &
    CURLOPT_MAXFILESIZE_LARGE = 30117, CURLOPT_HEADERFUNCTION = 20079, CURLOPT_HEADERDATA = 10029
  integer(c_int), parameter :: CURLINFO_RESPONSE_CODE = 2097154, CURLINFO_ACTIVESOCKET = 5242924
  integer(c_int), parameter :: CURLE_OK = 0, CURLE_AGAIN = 81
  integer(c_long), parameter :: CURL_GLOBAL_DEFAULT = 3
  integer(c_int), parameter :: CURLWS_TEXT = 1, CURLWS_BINARY = 2, CURLWS_CONT = 4, &
    CURLWS_CLOSE = 8, CURLWS_PING = 16, CURLWS_PONG = 64

  type, bind(C) :: curl_ws_frame_t
    integer(c_int) :: age
    integer(c_int) :: flags
    integer(c_int64_t) :: offset
    integer(c_int64_t) :: bytesleft
    integer(c_size_t) :: len
  end type

  interface
    function curl_global_init(flags) bind(C, name="curl_global_init") result(r)
      import :: c_long, c_int
      integer(c_long), value :: flags
      integer(c_int) :: r
    end function
    function curl_easy_init() bind(C, name="curl_easy_init") result(h)
      import :: c_ptr
      type(c_ptr) :: h
    end function
    subroutine curl_easy_cleanup(h) bind(C, name="curl_easy_cleanup")
      import :: c_ptr
      type(c_ptr), value :: h
    end subroutine
    subroutine curl_easy_reset(h) bind(C, name="curl_easy_reset")
      import :: c_ptr
      type(c_ptr), value :: h
    end subroutine
    function curl_easy_perform(h) bind(C, name="curl_easy_perform") result(r)
      import :: c_ptr, c_int
      type(c_ptr), value :: h
      integer(c_int) :: r
    end function
    function curl_setopt_long(h, opt, v) bind(C, name="curl_easy_setopt") result(r)
      import :: c_ptr, c_int, c_long
      type(c_ptr), value :: h
      integer(c_int), value :: opt
      integer(c_long), value :: v
      integer(c_int) :: r
    end function
    function curl_setopt_off(h, opt, v) bind(C, name="curl_easy_setopt") result(r)
      import :: c_ptr, c_int, c_int64_t
      type(c_ptr), value :: h
      integer(c_int), value :: opt
      integer(c_int64_t), value :: v
      integer(c_int) :: r
    end function
    function curl_setopt_ptr(h, opt, v) bind(C, name="curl_easy_setopt") result(r)
      import :: c_ptr, c_int
      type(c_ptr), value :: h
      integer(c_int), value :: opt
      type(c_ptr), value :: v
      integer(c_int) :: r
    end function
    function curl_setopt_fun(h, opt, v) bind(C, name="curl_easy_setopt") result(r)
      import :: c_ptr, c_int, c_funptr
      type(c_ptr), value :: h
      integer(c_int), value :: opt
      type(c_funptr), value :: v
      integer(c_int) :: r
    end function
    function curl_getinfo_long(h, info, v) bind(C, name="curl_easy_getinfo") result(r)
      import :: c_ptr, c_int, c_long
      type(c_ptr), value :: h
      integer(c_int), value :: info
      integer(c_long), intent(out) :: v
      integer(c_int) :: r
    end function
    function curl_getinfo_sock(h, info, v) bind(C, name="curl_easy_getinfo") result(r)
      import :: c_ptr, c_int
      type(c_ptr), value :: h
      integer(c_int), value :: info
      integer(c_int), intent(out) :: v      ! curl_socket_t is int on Linux
      integer(c_int) :: r
    end function
    function curl_easy_strerror(code) bind(C, name="curl_easy_strerror") result(p)
      import :: c_int, c_ptr
      integer(c_int), value :: code
      type(c_ptr) :: p
    end function
    function curl_slist_append(list, s) bind(C, name="curl_slist_append") result(r)
      import :: c_ptr, c_char
      type(c_ptr), value :: list
      character(kind=c_char), intent(in) :: s(*)
      type(c_ptr) :: r
    end function
    subroutine curl_slist_free_all(list) bind(C, name="curl_slist_free_all")
      import :: c_ptr
      type(c_ptr), value :: list
    end subroutine
    function curl_ws_recv(h, buf, buflen, recv, meta) bind(C, name="curl_ws_recv") result(r)
      import :: c_ptr, c_size_t, c_int
      type(c_ptr), value :: h, buf
      integer(c_size_t), value :: buflen
      integer(c_size_t), intent(out) :: recv
      type(c_ptr), intent(out) :: meta
      integer(c_int) :: r
    end function
    function curl_ws_send(h, buf, buflen, sent, fragsize, flags) bind(C, name="curl_ws_send") result(r)
      import :: c_ptr, c_size_t, c_int, c_int64_t
      type(c_ptr), value :: h, buf
      integer(c_size_t), value :: buflen
      integer(c_size_t), intent(out) :: sent
      integer(c_int64_t), value :: fragsize
      integer(c_int), value :: flags
      integer(c_int) :: r
    end function
  end interface

  ! ---- libopus ----
  integer(c_int), parameter :: OPUS_APPLICATION_AUDIO = 2049

  interface
    function opus_encoder_create(fs, channels, app, err) bind(C, name="opus_encoder_create") result(p)
      import :: c_int32_t, c_int, c_ptr
      integer(c_int32_t), value :: fs
      integer(c_int), value :: channels, app
      integer(c_int), intent(out) :: err
      type(c_ptr) :: p
    end function
    subroutine opus_encoder_destroy(p) bind(C, name="opus_encoder_destroy")
      import :: c_ptr
      type(c_ptr), value :: p
    end subroutine
    function opus_encode(p, pcm, frame_size, data, max_bytes) bind(C, name="opus_encode") result(r)
      import :: c_ptr, c_int16_t, c_int, c_int8_t, c_int32_t
      type(c_ptr), value :: p
      integer(c_int16_t), intent(in) :: pcm(*)
      integer(c_int), value :: frame_size
      integer(c_int8_t), intent(out) :: data(*)
      integer(c_int32_t), value :: max_bytes
      integer(c_int32_t) :: r
    end function
  end interface

  ! ---- OpenSSL libcrypto (EVP AEAD) ----
  integer(c_int), parameter :: EVP_CTRL_AEAD_SET_IVLEN = 9, EVP_CTRL_AEAD_GET_TAG = 16

  interface
    function EVP_CIPHER_CTX_new() bind(C, name="EVP_CIPHER_CTX_new") result(p)
      import :: c_ptr
      type(c_ptr) :: p
    end function
    subroutine EVP_CIPHER_CTX_free(p) bind(C, name="EVP_CIPHER_CTX_free")
      import :: c_ptr
      type(c_ptr), value :: p
    end subroutine
    function EVP_aes_256_gcm() bind(C, name="EVP_aes_256_gcm") result(p)
      import :: c_ptr
      type(c_ptr) :: p
    end function
    function EVP_chacha20_poly1305() bind(C, name="EVP_chacha20_poly1305") result(p)
      import :: c_ptr
      type(c_ptr) :: p
    end function
    function EVP_EncryptInit_ex(ctx, cipher, impl, key, iv) bind(C, name="EVP_EncryptInit_ex") result(r)
      import :: c_ptr, c_int
      type(c_ptr), value :: ctx, cipher, impl, key, iv
      integer(c_int) :: r
    end function
    function EVP_EncryptUpdate(ctx, out, outl, inp, inl) bind(C, name="EVP_EncryptUpdate") result(r)
      import :: c_ptr, c_int
      type(c_ptr), value :: ctx, out
      integer(c_int), intent(out) :: outl
      type(c_ptr), value :: inp
      integer(c_int), value :: inl
      integer(c_int) :: r
    end function
    function EVP_EncryptFinal_ex(ctx, out, outl) bind(C, name="EVP_EncryptFinal_ex") result(r)
      import :: c_ptr, c_int
      type(c_ptr), value :: ctx, out
      integer(c_int), intent(out) :: outl
      integer(c_int) :: r
    end function
    function EVP_CIPHER_CTX_ctrl(ctx, ctype, arg, ptr) bind(C, name="EVP_CIPHER_CTX_ctrl") result(r)
      import :: c_ptr, c_int
      type(c_ptr), value :: ctx
      integer(c_int), value :: ctype, arg
      type(c_ptr), value :: ptr
      integer(c_int) :: r
    end function
  end interface

  ! ---- libdave ----
  integer(c_int), parameter :: DAVE_CODEC_OPUS = 1, DAVE_MEDIA_TYPE_AUDIO = 0
  integer(c_int), parameter :: DAVE_ENCRYPTOR_RESULT_CODE_SUCCESS = 0

  interface
    function daveMaxSupportedProtocolVersion() bind(C, name="daveMaxSupportedProtocolVersion") result(v)
      import :: c_int16_t
      integer(c_int16_t) :: v
    end function
    subroutine daveFree(p) bind(C, name="daveFree")
      import :: c_ptr
      type(c_ptr), value :: p
    end subroutine
    function daveSessionCreate(context, authSessionId, callback, userData) &
        bind(C, name="daveSessionCreate") result(h)
      import :: c_ptr, c_funptr
      type(c_ptr), value :: context, authSessionId
      type(c_funptr), value :: callback
      type(c_ptr), value :: userData
      type(c_ptr) :: h
    end function
    subroutine daveSessionDestroy(h) bind(C, name="daveSessionDestroy")
      import :: c_ptr
      type(c_ptr), value :: h
    end subroutine
    subroutine daveSessionInit(h, version, groupId, selfUserId) bind(C, name="daveSessionInit")
      import :: c_ptr, c_int16_t, c_int64_t, c_char
      type(c_ptr), value :: h
      integer(c_int16_t), value :: version
      integer(c_int64_t), value :: groupId
      character(kind=c_char), intent(in) :: selfUserId(*)
    end subroutine
    subroutine daveSessionReset(h) bind(C, name="daveSessionReset")
      import :: c_ptr
      type(c_ptr), value :: h
    end subroutine
    function daveSessionGetProtocolVersion(h) bind(C, name="daveSessionGetProtocolVersion") result(v)
      import :: c_ptr, c_int16_t
      type(c_ptr), value :: h
      integer(c_int16_t) :: v
    end function
    subroutine daveSessionSetExternalSender(h, data, length) bind(C, name="daveSessionSetExternalSender")
      import :: c_ptr, c_size_t
      type(c_ptr), value :: h, data
      integer(c_size_t), value :: length
    end subroutine
    subroutine daveSessionAddRecognizedUser(h, userId) bind(C, name="daveSessionAddRecognizedUser")
      import :: c_ptr, c_char
      type(c_ptr), value :: h
      character(kind=c_char), intent(in) :: userId(*)
    end subroutine
    subroutine daveSessionRemoveRecognizedUser(h, userId) bind(C, name="daveSessionRemoveRecognizedUser")
      import :: c_ptr, c_char
      type(c_ptr), value :: h
      character(kind=c_char), intent(in) :: userId(*)
    end subroutine
    subroutine daveSessionProcessProposals(h, data, length, out, outlen) &
        bind(C, name="daveSessionProcessProposals")
      import :: c_ptr, c_size_t
      type(c_ptr), value :: h, data
      integer(c_size_t), value :: length
      type(c_ptr), intent(inout) :: out
      integer(c_size_t), intent(inout) :: outlen
    end subroutine
    function daveSessionProcessCommit(h, data, length) bind(C, name="daveSessionProcessCommit") result(r)
      import :: c_ptr, c_size_t
      type(c_ptr), value :: h, data
      integer(c_size_t), value :: length
      type(c_ptr) :: r
    end function
    function daveSessionProcessWelcome(h, data, length) bind(C, name="daveSessionProcessWelcome") result(r)
      import :: c_ptr, c_size_t
      type(c_ptr), value :: h, data
      integer(c_size_t), value :: length
      type(c_ptr) :: r
    end function
    subroutine daveSessionGetMarshalledKeyPackage(h, out, outlen) &
        bind(C, name="daveSessionGetMarshalledKeyPackage")
      import :: c_ptr, c_size_t
      type(c_ptr), value :: h
      type(c_ptr), intent(inout) :: out
      integer(c_size_t), intent(inout) :: outlen
    end subroutine
    function daveSessionGetKeyRatchet(h, userId) bind(C, name="daveSessionGetKeyRatchet") result(r)
      import :: c_ptr, c_char
      type(c_ptr), value :: h
      character(kind=c_char), intent(in) :: userId(*)
      type(c_ptr) :: r
    end function
    subroutine daveKeyRatchetDestroy(h) bind(C, name="daveKeyRatchetDestroy")
      import :: c_ptr
      type(c_ptr), value :: h
    end subroutine
    function daveCommitResultIsFailed(h) bind(C, name="daveCommitResultIsFailed") result(r)
      import :: c_ptr, c_bool
      type(c_ptr), value :: h
      logical(c_bool) :: r
    end function
    function daveCommitResultIsIgnored(h) bind(C, name="daveCommitResultIsIgnored") result(r)
      import :: c_ptr, c_bool
      type(c_ptr), value :: h
      logical(c_bool) :: r
    end function
    subroutine daveCommitResultDestroy(h) bind(C, name="daveCommitResultDestroy")
      import :: c_ptr
      type(c_ptr), value :: h
    end subroutine
    subroutine daveWelcomeResultDestroy(h) bind(C, name="daveWelcomeResultDestroy")
      import :: c_ptr
      type(c_ptr), value :: h
    end subroutine
    function daveEncryptorCreate() bind(C, name="daveEncryptorCreate") result(h)
      import :: c_ptr
      type(c_ptr) :: h
    end function
    subroutine daveEncryptorDestroy(h) bind(C, name="daveEncryptorDestroy")
      import :: c_ptr
      type(c_ptr), value :: h
    end subroutine
    subroutine daveEncryptorSetKeyRatchet(h, kr) bind(C, name="daveEncryptorSetKeyRatchet")
      import :: c_ptr
      type(c_ptr), value :: h, kr
    end subroutine
    subroutine daveEncryptorSetPassthroughMode(h, mode) bind(C, name="daveEncryptorSetPassthroughMode")
      import :: c_ptr, c_bool
      type(c_ptr), value :: h
      logical(c_bool), value :: mode
    end subroutine
    subroutine daveEncryptorAssignSsrcToCodec(h, ssrc, codec) bind(C, name="daveEncryptorAssignSsrcToCodec")
      import :: c_ptr, c_int32_t, c_int
      type(c_ptr), value :: h
      integer(c_int32_t), value :: ssrc
      integer(c_int), value :: codec
    end subroutine
    function daveEncryptorGetMaxCiphertextByteSize(h, mtype, frameSize) &
        bind(C, name="daveEncryptorGetMaxCiphertextByteSize") result(r)
      import :: c_ptr, c_int, c_size_t
      type(c_ptr), value :: h
      integer(c_int), value :: mtype
      integer(c_size_t), value :: frameSize
      integer(c_size_t) :: r
    end function
    function daveEncryptorEncrypt(h, mtype, ssrc, frame, flen, out, cap, written) &
        bind(C, name="daveEncryptorEncrypt") result(r)
      import :: c_ptr, c_int, c_int32_t, c_size_t
      type(c_ptr), value :: h
      integer(c_int), value :: mtype
      integer(c_int32_t), value :: ssrc
      type(c_ptr), value :: frame
      integer(c_size_t), value :: flen
      type(c_ptr), value :: out
      integer(c_size_t), value :: cap
      integer(c_size_t), intent(out) :: written
      integer(c_int) :: r
    end function
    subroutine daveSetLogSinkCallback(cb) bind(C, name="daveSetLogSinkCallback")
      import :: c_funptr
      type(c_funptr), value :: cb
    end subroutine
  end interface

end module libs
