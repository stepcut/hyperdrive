/* QUIC packet protection through AWS-LC (hd_quic.c). */
#ifndef HD_QUIC_H
#define HD_QUIC_H

#include <stddef.h>
#include <stdint.h>

/* The cipher suite a set of keys is for (RFC 9001 Section 5.3). */
enum { SUITE_AES128 = 0, SUITE_AES256 = 1, SUITE_CHACHA = 2 };

typedef struct hd_quic_keys hd_quic_keys;

hd_quic_keys *hd_quic_keys_new(int suite, const uint8_t *secret, size_t secret_len);
hd_quic_keys *hd_quic_keys_next(const hd_quic_keys *k);
void hd_quic_keys_free(hd_quic_keys *k);

int hd_quic_hp_mask(const hd_quic_keys *k, const uint8_t *buf, size_t len, size_t sample_offset,
                    uint8_t *mask);
long hd_quic_open(const hd_quic_keys *k, uint64_t pn, uint8_t *buf, size_t hdr_len, size_t len);
long hd_quic_seal(const hd_quic_keys *k, uint64_t pn, uint8_t *buf, size_t hdr_len,
                  size_t payload_len, size_t cap);
int hd_quic_protect_header(const hd_quic_keys *k, uint8_t *buf, size_t len, size_t pn_offset);

int hd_quic_initial_secrets(const uint8_t *dcid, size_t dcid_len, uint8_t *client32, uint8_t *server32);
int hd_quic_retry_tag(const uint8_t *pseudo, size_t len, uint8_t *tag16);
int hd_quic_hmac_sha256(const uint8_t *key, size_t key_len, const uint8_t *data, size_t len, uint8_t *mac32);

/* for the tests only */
size_t hd_quic_keys_secret(const hd_quic_keys *k, uint8_t *out);
void hd_quic_keys_export(const hd_quic_keys *k, uint8_t *key, uint8_t *iv, uint8_t *hp);

#endif
