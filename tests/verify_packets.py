"""Independent check of captured voice packets (libsodium / OpenSSL via
PyNaCl and cryptography), using Discord's documented rtpsize layout:
header(12, AAD) | ciphertext+tag | nonce(4)."""
import struct, sys
from cryptography.hazmat.primitives.ciphers.aead import AESGCM
from nacl.bindings import crypto_aead_xchacha20poly1305_ietf_decrypt

path, mode = sys.argv[1], sys.argv[2]
key = bytes(range(32))
data = open(path, 'rb').read()
i = ok = bad = 0
seqs, toc = [], {}
while i < len(data):
    (n,) = struct.unpack_from('<H', data, i); i += 2
    pkt = data[i:i+n]; i += n
    hdr, body, nonce = pkt[:12], pkt[12:-4], pkt[-4:]
    assert hdr[0] == 0x80 and hdr[1] == 0x78, hdr[:2]
    seq, ts, ssrc = struct.unpack('>HII', hdr[2:])
    assert ssrc == 12345
    try:
        if mode == 'aes':
            plain = AESGCM(key).decrypt(nonce + bytes(8), body, hdr)
        else:
            plain = crypto_aead_xchacha20poly1305_ietf_decrypt(body, hdr, nonce + bytes(20), key)
        ok += 1
        toc[plain[0]] = toc.get(plain[0], 0) + 1
        seqs.append((seq, ts))
    except Exception as e:
        bad += 1
cont = all((b[0] - a[0]) % 65536 == 1 and (b[1] - a[1]) % 2**32 == 960 for a, b in zip(seqs, seqs[1:]))
print(f'decrypted_ok={ok} failed={bad} seq/ts_contiguous={cont} opus_toc={ {hex(k): v for k, v in toc.items()} }')
sys.exit(0 if ok > 0 and bad == 0 and cont else 1)
