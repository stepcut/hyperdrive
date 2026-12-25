/* QUIC packet protection through AWS-LC (RFC 9001 Section 5;
 * docs/quic-design.md, Q2 and Q4): what the connection core's crypto
 * shell calls, and nothing else.
 *
 *   - keys from a traffic secret: HKDF-Expand-Label for "quic key",
 *     "quic iv" and "quic hp" (Section 5.1), and the next generation from
 *     "quic ku" (Section 6.1); Haskell holds only a handle;
 *   - the header-protection mask from a sample (Section 5.4): AES-ECB or
 *     ChaCha20;
 *   - AEAD open and seal, in place (Section 5.3), and header protection
 *     applied after sealing;
 *   - the Initial secrets (Section 5.2) and the Retry integrity tag
 *     (Section 5.8);
 *   - HMAC-SHA256, for the endpoint's reset tokens and Retry keys (step
 *     5, part 5c).
 *
 * Only arithmetic is here: which key, the packet number, key phases and
 * the AEAD usage limits are decided by the pure core (the design's
 * second review, CONCERN 17). The one-call receive the spike compared
 * against cost no less (spike/quic-crypto, docs/quic-design.md step 0)
 * and is gone.
 */
#include "hd_quic.h"
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <openssl/aead.h>
#include <openssl/aes.h>
#include <openssl/chacha.h>
#include <openssl/digest.h>
#include <openssl/hkdf.h>
#include <openssl/hmac.h>
#include <openssl/mem.h>


struct hd_quic_keys {
  int suite;
  EVP_AEAD_CTX aead;
  uint8_t iv[12];
  AES_KEY hp_aes;
  uint8_t hp_chacha[32];
  uint8_t secret[48];           /* kept for "quic ku" */
  size_t secret_len;
  /* copies for the tests only */
  uint8_t key[32], hp[32];
  size_t key_len;
};

static const EVP_MD *suite_md(int suite) { return suite == SUITE_AES256 ? EVP_sha384() : EVP_sha256(); }

/* RFC 8446 Section 7.1, with QUIC's labels (RFC 9001 Section 5.1). */
static int expand_label(int suite, const uint8_t *secret, size_t secret_len,
                        const char *label, uint8_t *out, size_t out_len) {
  uint8_t info[2 + 1 + 255 + 1];
  size_t l = strlen(label), n = 0;
  if (6 + l > 255) return 0;
  info[n++] = (uint8_t)(out_len >> 8); info[n++] = (uint8_t)out_len;
  info[n++] = (uint8_t)(6 + l);
  memcpy(info + n, "tls13 ", 6); n += 6;
  memcpy(info + n, label, l); n += l;
  info[n++] = 0; /* empty context */
  return HKDF_expand(out, out_len, suite_md(suite), secret, secret_len, info, n);
}

hd_quic_keys *hd_quic_keys_new(int suite, const uint8_t *secret, size_t secret_len) {
  /* a traffic secret is as long as the suite's hash: SHA-384 for
   * AES-256-GCM, SHA-256 for the others */
  if (secret_len != (suite == SUITE_AES256 ? 48 : 32)) return NULL;
  hd_quic_keys *k = calloc(1, sizeof *k);
  if (!k) return NULL;
  const EVP_AEAD *aead = suite == SUITE_AES128 ? EVP_aead_aes_128_gcm()
                       : suite == SUITE_AES256 ? EVP_aead_aes_256_gcm()
                       : EVP_aead_chacha20_poly1305();
  size_t key_len = EVP_AEAD_key_length(aead);
  size_t hp_len = suite == SUITE_AES128 ? 16 : 32;
  k->suite = suite; k->key_len = key_len;
  memcpy(k->secret, secret, secret_len); k->secret_len = secret_len;
  if (!expand_label(suite, secret, secret_len, "quic key", k->key, key_len)
      || !expand_label(suite, secret, secret_len, "quic iv", k->iv, 12)
      || !expand_label(suite, secret, secret_len, "quic hp", k->hp, hp_len)
      || !EVP_AEAD_CTX_init(&k->aead, aead, k->key, key_len, 16, NULL)) {
    OPENSSL_cleanse(k, sizeof *k); free(k); return NULL;
  }
  if (suite == SUITE_CHACHA) memcpy(k->hp_chacha, k->hp, 32);
  else AES_set_encrypt_key(k->hp, (unsigned)(hp_len * 8), &k->hp_aes);
  return k;
}

void hd_quic_keys_free(hd_quic_keys *k) {
  if (!k) return;
  EVP_AEAD_CTX_cleanup(&k->aead);
  /* OPENSSL_cleanse, which the compiler may not drop as a store before
     free (step 2, review C, S4) */
  OPENSSL_cleanse(k, sizeof *k);
  free(k);
}

/* The next generation (RFC 9001 Section 6.1): the secret from "quic ku",
 * the key and IV from it, and the header-protection key kept: "The
 * header protection key is not updated." */
hd_quic_keys *hd_quic_keys_next(const hd_quic_keys *k) {
  uint8_t next[48];
  if (!expand_label(k->suite, k->secret, k->secret_len, "quic ku", next, k->secret_len)) return NULL;
  hd_quic_keys *n = hd_quic_keys_new(k->suite, next, k->secret_len);
  OPENSSL_cleanse(next, sizeof next);
  if (!n) return NULL;
  memcpy(n->hp, k->hp, sizeof n->hp);
  memcpy(n->hp_chacha, k->hp_chacha, sizeof n->hp_chacha);
  n->hp_aes = k->hp_aes;
  return n;
}

/* For the tests only: the secret these keys came from. */
size_t hd_quic_keys_secret(const hd_quic_keys *k, uint8_t *out) {
  memcpy(out, k->secret, k->secret_len);
  return k->secret_len;
}

/* For the tests only: key, IV and header-protection key as derived. */
void hd_quic_keys_export(const hd_quic_keys *k, uint8_t *key, uint8_t *iv, uint8_t *hp) {
  memcpy(key, k->key, k->key_len); memcpy(iv, k->iv, 12);
  memcpy(hp, k->hp, k->suite == SUITE_AES128 ? 16 : 32);
}

/* RFC 9001 Section 5.4.3 (AES) and 5.4.4 (ChaCha20): five octets from
 * the 16-octet sample at buf[sample_offset]. Refuses (-1) a buffer that
 * does not hold the whole sample, so a short packet is never read past
 * its end (Section 5.4.2; the pure core discards such packets first). */
static void mask_from_sample(const hd_quic_keys *k, const uint8_t *sample, uint8_t *mask) {
  if (k->suite == SUITE_CHACHA) {
    static const uint8_t zeros[5] = {0};
    uint32_t counter = (uint32_t)sample[0] | (uint32_t)sample[1] << 8
                     | (uint32_t)sample[2] << 16 | (uint32_t)sample[3] << 24;
    CRYPTO_chacha_20(mask, zeros, 5, k->hp_chacha, sample + 4, counter);
  } else {
    uint8_t block[16];
    AES_encrypt(sample, block, &k->hp_aes);
    memcpy(mask, block, 5);
  }
}

int hd_quic_hp_mask(const hd_quic_keys *k, const uint8_t *buf, size_t len, size_t sample_offset,
                    uint8_t *mask) {
  if (sample_offset > len || len - sample_offset < 16) return -1;
  mask_from_sample(k, buf + sample_offset, mask);
  return 0;
}

static void nonce_for(const hd_quic_keys *k, uint64_t pn, uint8_t *nonce) {
  memcpy(nonce, k->iv, 12);
  for (int i = 0; i < 8; i++) nonce[11 - i] ^= (uint8_t)(pn >> (8 * i));
}

/* Opens buf[hdr_len..len) in place, with buf[0..hdr_len) as associated
 * data. Returns the plaintext's length, or -1 if it does not
 * authenticate. */
long hd_quic_open(const hd_quic_keys *k, uint64_t pn, uint8_t *buf, size_t hdr_len, size_t len) {
  uint8_t nonce[12];
  size_t out_len;
  if (hdr_len > len || len - hdr_len < 16) return -1;
  nonce_for(k, pn, nonce);
  if (!EVP_AEAD_CTX_open(&k->aead, buf + hdr_len, &out_len, len - hdr_len, nonce, 12,
                         buf + hdr_len, len - hdr_len, buf, hdr_len)) return -1;
  return (long)out_len;
}

/* Seals buf[hdr_len..hdr_len+payload_len) in place; the buffer must
 * have room for the 16-octet tag. Returns the protected payload's
 * length, or -1. */
long hd_quic_seal(const hd_quic_keys *k, uint64_t pn, uint8_t *buf, size_t hdr_len,
                  size_t payload_len, size_t cap) {
  uint8_t nonce[12];
  size_t out_len;
  if (hdr_len > cap || payload_len > cap - hdr_len || cap - hdr_len - payload_len < 16) return -1;
  nonce_for(k, pn, nonce);
  if (!EVP_AEAD_CTX_seal(&k->aead, buf + hdr_len, &out_len, cap - hdr_len, nonce, 12,
                         buf + hdr_len, payload_len, buf, hdr_len)) return -1;
  return (long)out_len;
}

/* Header protection applied after sealing (Section 5.4.1). pn_offset is
 * where the packet number starts; its length is in the first octet. The
 * sample is 4 octets past pn_offset; refuses (-1) a packet too short for
 * it (Section 5.4.2). */
int hd_quic_protect_header(const hd_quic_keys *k, uint8_t *buf, size_t len, size_t pn_offset) {
  uint8_t mask[5];
  if (len == 0 || pn_offset > len || len - pn_offset < 20) return -1;
  size_t pn_len = (buf[0] & 0x03) + 1;
  mask_from_sample(k, buf + pn_offset + 4, mask);
  buf[0] ^= mask[0] & ((buf[0] & 0x80) ? 0x0f : 0x1f);
  for (size_t i = 0; i < pn_len; i++) buf[pn_offset + i] ^= mask[1 + i];
  return 0;
}

/* Initial secrets from the client's Destination Connection ID (RFC 9001
 * Section 5.2), with TLS 1.3's HKDF-Expand-Label whatever TLS versions
 * the client offers. */
//= https://www.rfc-editor.org/rfc/rfc9001#section-5.2
//# The HKDF-Expand-Label function defined in TLS 1.3 MUST be used for
//# Initial packets even where the TLS versions offered do not include
//# TLS 1.3.
int hd_quic_initial_secrets(const uint8_t *dcid, size_t dcid_len, uint8_t *client32, uint8_t *server32) {
  static const uint8_t salt[20] = {
    0x38, 0x76, 0x2c, 0xf7, 0xf5, 0x59, 0x34, 0xb3, 0x4d, 0x17,
    0x9a, 0xe6, 0xa4, 0xc8, 0x0c, 0xad, 0xcc, 0xbb, 0x7f, 0x0a };
  uint8_t initial[32];
  size_t initial_len;
  if (!HKDF_extract(initial, &initial_len, EVP_sha256(), dcid, dcid_len, salt, sizeof salt)) return -1;
  if (!expand_label(SUITE_AES128, initial, initial_len, "client in", client32, 32)
      || !expand_label(SUITE_AES128, initial, initial_len, "server in", server32, 32)) return -1;
  return 0;
}

/* The Retry integrity tag (RFC 9001 Section 5.8) over a pseudo-packet;
 * key and nonce derived from the secret the RFC gives. */
int hd_quic_retry_tag(const uint8_t *pseudo, size_t len, uint8_t *tag16) {
  static const uint8_t secret[32] = {
    0xd9, 0xc9, 0x94, 0x3e, 0x61, 0x01, 0xfd, 0x20, 0x00, 0x21, 0x50, 0x6b, 0xcc, 0x02, 0x81, 0x4c,
    0x73, 0x03, 0x0f, 0x25, 0xc7, 0x9d, 0x71, 0xce, 0x87, 0x6e, 0xca, 0x87, 0x6e, 0x6f, 0xca, 0x8e };
  uint8_t key[16], nonce[12];
  size_t out_len;
  EVP_AEAD_CTX ctx;
  if (!expand_label(SUITE_AES128, secret, 32, "quic key", key, 16)
      || !expand_label(SUITE_AES128, secret, 32, "quic iv", nonce, 12)
      || !EVP_AEAD_CTX_init(&ctx, EVP_aead_aes_128_gcm(), key, 16, 16, NULL)) return -1;
  /* empty plaintext; the pseudo-packet is the associated data */
  int ok = EVP_AEAD_CTX_seal(&ctx, tag16, &out_len, 16, nonce, 12, NULL, 0, pseudo, len)
    && out_len == 16 ? 0 : -1;
  EVP_AEAD_CTX_cleanup(&ctx);
  return ok;
}

/* HMAC-SHA256 (RFC 2104), all 32 octets of it. */
int hd_quic_hmac_sha256(const uint8_t *key, size_t key_len, const uint8_t *data, size_t len, uint8_t *mac32) {
  unsigned out_len;
  return HMAC(EVP_sha256(), key, key_len, data, len, mac32, &out_len) && out_len == 32 ? 0 : -1;
}
