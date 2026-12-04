/* ngtcp2's QUIC key derivation (its OpenSSL crypto backend), as a
 * program, for hyperdrive-tls's differential test of hd_quic.c
 * (scripts/differential-ngtcp2). A separate process, since OpenSSL and
 * AWS-LC cannot share one.
 *
 * Each line read:     SUITE SECRET GENERATIONS
 *   SUITE is 0 (AES-128-GCM), 1 (AES-256-GCM) or 2 (ChaCha20-Poly1305),
 *   as hd_quic.h numbers them; SECRET is hex.
 * Each line written:  for generation 0 to GENERATIONS, the secret, key
 *   and IV in hex, then the header-protection key (from generation 0:
 *   "The header protection key is not updated", RFC 9001 Section 6.1);
 *   or "error".
 */
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include <openssl/evp.h>
#include <ngtcp2/ngtcp2.h>
#include <ngtcp2/ngtcp2_crypto.h>
#include <ngtcp2/ngtcp2_crypto_ossl.h>
#include <ngtcp2-internal/crypto_shared.h>

static int unhex(const char *s, uint8_t *out, size_t cap) {
  size_t n = strlen(s);
  if (n % 2 || n / 2 > cap) return -1;
  for (size_t i = 0; i < n / 2; i++) {
    unsigned v;
    if (sscanf(s + 2 * i, "%2x", &v) != 1) return -1;
    out[i] = (uint8_t)v;
  }
  return (int)(n / 2);
}

static void hex(const uint8_t *d, size_t n) {
  for (size_t i = 0; i < n; i++) printf("%02x", d[i]);
}

int main(void) {
  char line[512], hexsecret[256];
  int suite, gens;
  if (ngtcp2_crypto_ossl_init() != 0) return 1;
  while (fgets(line, sizeof line, stdin)) {
    uint8_t secret[64], next[64], key[32], iv[32], hp[32];
    if (sscanf(line, "%d %255s %d", &suite, hexsecret, &gens) != 3) break;
    int len = unhex(hexsecret, secret, sizeof secret);
    ngtcp2_crypto_aead aead;
    ngtcp2_crypto_md md;
    switch (suite) {
      case 0: ngtcp2_crypto_aead_init(&aead, (void *)EVP_aes_128_gcm()); ngtcp2_crypto_md_init(&md, (void *)EVP_sha256()); break;
      case 1: ngtcp2_crypto_aead_init(&aead, (void *)EVP_aes_256_gcm()); ngtcp2_crypto_md_init(&md, (void *)EVP_sha384()); break;
      default: ngtcp2_crypto_aead_init(&aead, (void *)EVP_chacha20_poly1305()); ngtcp2_crypto_md_init(&md, (void *)EVP_sha256()); break;
    }
    size_t keylen = ngtcp2_crypto_aead_keylen(&aead);
    size_t ivlen = ngtcp2_crypto_packet_protection_ivlen(&aead);
    int ok = len > 0
      && ngtcp2_crypto_derive_packet_protection_key(key, iv, hp, NGTCP2_PROTO_VER_V1, &aead, &md, secret, (size_t)len) == 0;
    for (int g = 0; ok && g <= gens; g++) {
      if (g > 0) {
        ok = ngtcp2_crypto_update_traffic_secret(next, NGTCP2_PROTO_VER_V1, &md, secret, (size_t)len) == 0
          && ngtcp2_crypto_derive_packet_protection_key(key, iv, NULL, NGTCP2_PROTO_VER_V1, &aead, &md, next, (size_t)len) == 0;
        memcpy(secret, next, (size_t)len);
      }
      if (!ok) break;
      hex(secret, (size_t)len); putchar(' ');
      hex(key, keylen); putchar(' ');
      hex(iv, ivlen); putchar(' ');
    }
    if (ok) hex(hp, keylen); else printf("error");
    putchar('\n');
    fflush(stdout);
  }
  return 0;
}
