/* An ngtcp2 server connection, confirmed, for the connection-level
 * differential of key update (docs/quic-design.md, part 6). Set up as
 * ngtcp2's own tests set one up (tests/ngtcp2_conn_test.c,
 * setup_default_server), with stand-in packet protection that still
 * tells keys apart:
 *
 *   - no header protection (a zero mask);
 *   - a packet's last 16 octets stand for the AEAD tag, and the first of
 *     them names the key generation that sealed it; opening succeeds
 *     only with that generation's key;
 *   - a key's generation is its secret's first octet, and its AEAD
 *     context points at the generation, so each derived generation is
 *     one more.
 *
 * Each read reports the generation ngtcp2 tried (-1 if it tried none)
 * and whether the packet opened. ngtcp2 calls decrypt with the current
 * key even when it has decided to fail the packet unopened (a "forced"
 * failure, conn_recv_pkt), so which key it chose is read from its log:
 * "unexpected KEY_PHASE" then "decrypting with old key" or "decrypting
 * with new key", or neither (forced).
 */
#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <arpa/inet.h>
#include <netinet/in.h>

#include <ngtcp2/ngtcp2.h>
#include <ngtcp2-internal/ngtcp2_conn.h>
#include <ngtcp2-internal/ngtcp2_ksl.h>
#include <ngtcp2-internal/ngtcp2_pq.h>

#define TAG 16
#define GENS 256

static int gens[GENS];
static int tried, opened, unexpected, chose_other;
static uint8_t iv[16];
static const ngtcp2_crypto_cipher_ctx hp_ctx;

typedef struct {
  ngtcp2_conn *conn;
  ngtcp2_path_storage path;
  ngtcp2_crypto_ctx ctx;
  ngtcp2_crypto_ctx initial_ctx;
  ngtcp2_crypto_aead_ctx aead0;
  uint8_t secret0[32];
} hdqc;

static int gen_of(const ngtcp2_crypto_aead_ctx *c) {
  return c->native_handle ? *(const int *)c->native_handle : 0;
}

static int encrypt_cb(uint8_t *dest, const ngtcp2_crypto_aead *aead, const ngtcp2_crypto_aead_ctx *ctx,
                      const uint8_t *plaintext, size_t len, const uint8_t *nonce, size_t noncelen,
                      const uint8_t *aad, size_t aadlen) {
  (void)aead; (void)nonce; (void)noncelen; (void)aad; (void)aadlen;
  if (dest != plaintext) memmove(dest, plaintext, len);
  memset(dest + len, 0, TAG);
  dest[len] = (uint8_t)gen_of(ctx);
  return 0;
}

static int decrypt_cb(uint8_t *dest, const ngtcp2_crypto_aead *aead, const ngtcp2_crypto_aead_ctx *ctx,
                      const uint8_t *ciphertext, size_t len, const uint8_t *nonce, size_t noncelen,
                      const uint8_t *aad, size_t aadlen) {
  (void)aead; (void)nonce; (void)noncelen; (void)aad; (void)aadlen;
  if (len < TAG) return NGTCP2_ERR_DECRYPT;
  tried = gen_of(ctx);
  if (ciphertext[len - TAG] != (uint8_t)tried) return NGTCP2_ERR_DECRYPT;
  memmove(dest, ciphertext, len - TAG);
  opened = 1;
  return 0;
}

static int hp_mask_cb(uint8_t *dest, const ngtcp2_crypto_cipher *hp, const ngtcp2_crypto_cipher_ctx *ctx,
                      const uint8_t *sample) {
  (void)hp; (void)ctx; (void)sample;
  memset(dest, 0, 5);
  return 0;
}

static int update_key_cb(ngtcp2_conn *conn, uint8_t *rx_secret, uint8_t *tx_secret,
                         ngtcp2_crypto_aead_ctx *rx_ctx, uint8_t *rx_iv, ngtcp2_crypto_aead_ctx *tx_ctx,
                         uint8_t *tx_iv, const uint8_t *cur_rx, const uint8_t *cur_tx, size_t secretlen,
                         void *user_data) {
  (void)conn; (void)user_data;
  int rg = cur_rx[0] + 1, tg = cur_tx[0] + 1;
  if (rg >= GENS || tg >= GENS) return NGTCP2_ERR_CALLBACK_FAILURE;
  memset(rx_secret, 0, secretlen);
  memset(tx_secret, 0, secretlen);
  rx_secret[0] = (uint8_t)rg;
  tx_secret[0] = (uint8_t)tg;
  rx_ctx->native_handle = &gens[rg];
  tx_ctx->native_handle = &gens[tg];
  memset(rx_iv, 0, sizeof(iv));
  memset(tx_iv, 0, sizeof(iv));
  return 0;
}

static void rand_cb(uint8_t *dest, size_t len, const ngtcp2_rand_ctx *ctx) {
  (void)ctx;
  memset(dest, 0x5a, len);
}

static int new_cid_cb(ngtcp2_conn *conn, ngtcp2_cid *cid, uint8_t *token, size_t cidlen, void *user_data) {
  (void)user_data;
  memset(cid->data, (int)(conn->scid.last_seq + 2), cidlen);
  cid->datalen = cidlen;
  memset(token, 0, NGTCP2_STATELESS_RESET_TOKENLEN);
  return 0;
}

static void delete_aead_cb(ngtcp2_conn *c, ngtcp2_crypto_aead_ctx *x, void *u) { (void)c; (void)x; (void)u; }
static void delete_cipher_cb(ngtcp2_conn *c, ngtcp2_crypto_cipher_ctx *x, void *u) { (void)c; (void)x; (void)u; }

static int challenge_cb(ngtcp2_conn *conn, uint8_t *data, void *user_data) {
  (void)conn; (void)user_data;
  memset(data, 0, NGTCP2_PATH_CHALLENGE_DATALEN);
  return 0;
}

static void log_cb(void *user_data, const char *fmt, ...) {
  (void)user_data;
  char line[512];
  va_list ap;
  va_start(ap, fmt);
  vsnprintf(line, sizeof(line), fmt, ap);
  va_end(ap);
  if (strstr(line, "unexpected KEY_PHASE")) unexpected = 1;
  if (strstr(line, "decrypting with old key") || strstr(line, "decrypting with new key")) chose_other = 1;
}

/* Never called: the connection starts confirmed. ngtcp2 asserts a
 * server has them. */
static int client_initial_cb(ngtcp2_conn *conn, const ngtcp2_cid *dcid, void *user_data) {
  (void)conn; (void)dcid; (void)user_data;
  return 0;
}

static int crypto_data_cb(ngtcp2_conn *conn, ngtcp2_encryption_level level, uint64_t offset, const uint8_t *data,
                          size_t len, void *user_data) {
  (void)conn; (void)level; (void)offset; (void)data; (void)len; (void)user_data;
  return 0;
}

static void addr(struct sockaddr_in *a, uint16_t port) {
  memset(a, 0, sizeof(*a));
  a->sin_family = AF_INET;
  a->sin_port = htons(port);
  a->sin_addr.s_addr = htonl(0x7f000001);
}

/* A confirmed server at ts, its 1-RTT keys generation 0, the client's
 * Source Connection ID 0x33 x 8, ours 0x11 x 8. The integrity limit is
 * the crypto context's max_decryption_failure. */
hdqc *hdqc_new(uint64_t ts, uint64_t integrity_limit, uint64_t idle_ms) {
  hdqc *h = calloc(1, sizeof(hdqc));
  if (!h) return NULL;
  for (int i = 0; i < GENS; i++) gens[i] = i;
  struct sockaddr_in local, remote;
  addr(&local, 4433);
  addr(&remote, 50000);
  ngtcp2_path_storage_init(&h->path, (struct sockaddr *)&local, sizeof(local), (struct sockaddr *)&remote,
                           sizeof(remote), NULL);
  ngtcp2_cid dcid, scid, odcid;
  uint8_t d[8], s[8], o[8];
  memset(d, 0x33, 8); memset(s, 0x11, 8); memset(o, 0x22, 8);
  ngtcp2_cid_init(&dcid, d, 8);
  ngtcp2_cid_init(&scid, s, 8);
  ngtcp2_cid_init(&odcid, o, 8);

  ngtcp2_callbacks cb;
  memset(&cb, 0, sizeof(cb));
  cb.recv_client_initial = client_initial_cb;
  cb.recv_crypto_data = crypto_data_cb;
  cb.encrypt = encrypt_cb;
  cb.decrypt = decrypt_cb;
  cb.hp_mask = hp_mask_cb;
  cb.update_key = update_key_cb;
  cb.rand = rand_cb;
  cb.get_new_connection_id = new_cid_cb;
  cb.delete_crypto_aead_ctx = delete_aead_cb;
  cb.delete_crypto_cipher_ctx = delete_cipher_cb;
  cb.get_path_challenge_data = challenge_cb;

  ngtcp2_settings settings;
  ngtcp2_settings_default(&settings);
  settings.initial_ts = ts;
  settings.initial_rtt = NGTCP2_DEFAULT_INITIAL_RTT;
  settings.handshake_timeout = UINT64_MAX;
  settings.log_printf = log_cb;

  ngtcp2_transport_params params;
  ngtcp2_transport_params_default(&params);
  params.original_dcid = odcid;
  params.original_dcid_present = 1;
  params.max_idle_timeout = idle_ms * NGTCP2_MILLISECONDS;
  params.stateless_reset_token_present = 1;
  params.active_connection_id_limit = 8;

  if (ngtcp2_conn_server_new(&h->conn, &dcid, &scid, &h->path.path, NGTCP2_PROTO_VER_V1, &cb, &settings, &params,
                             NULL, h) != 0) {
    free(h);
    return NULL;
  }
  ngtcp2_conn *c = h->conn;
  h->initial_ctx.aead.max_overhead = TAG;
  h->initial_ctx.max_encryption = UINT64_MAX;
  h->initial_ctx.max_decryption_failure = integrity_limit;
  h->ctx = h->initial_ctx;
  h->aead0.native_handle = &gens[0];

  ngtcp2_conn_set_initial_crypto_ctx(c, &h->initial_ctx);
  ngtcp2_conn_install_initial_key(c, &h->aead0, iv, &hp_ctx, &h->aead0, iv, &hp_ctx, sizeof(iv));
  ngtcp2_conn_set_crypto_ctx(c, &h->ctx);
  ngtcp2_conn_install_rx_handshake_key(c, &h->aead0, iv, sizeof(iv), &hp_ctx);
  ngtcp2_conn_install_tx_handshake_key(c, &h->aead0, iv, sizeof(iv), &hp_ctx);
  memset(h->secret0, 0, sizeof(h->secret0));
  ngtcp2_conn_install_rx_key(c, h->secret0, sizeof(h->secret0), &h->aead0, iv, sizeof(iv), &hp_ctx);
  ngtcp2_conn_install_tx_key(c, h->secret0, sizeof(h->secret0), &h->aead0, iv, sizeof(iv), &hp_ctx);
  ngtcp2_conn_discard_initial_state(c, ts);
  ngtcp2_conn_discard_handshake_state(c, ts);

  c->state = NGTCP2_CS_POST_HANDSHAKE;
  c->flags |= NGTCP2_CONN_FLAG_INITIAL_PKT_PROCESSED | NGTCP2_CONN_FLAG_TLS_HANDSHAKE_COMPLETED |
              NGTCP2_CONN_FLAG_HANDSHAKE_COMPLETED | NGTCP2_CONN_FLAG_HANDSHAKE_CONFIRMED;
  c->dcid.current.flags |= NGTCP2_DCID_FLAG_PATH_VALIDATED;
  {
    ngtcp2_ksl_it it = ngtcp2_ksl_begin(&c->scid.set);
    ngtcp2_scid *sc = ngtcp2_ksl_it_get(&it);
    sc->flags |= NGTCP2_SCID_FLAG_USED;
    ngtcp2_pq_push(&c->scid.used, &sc->pe);
  }
  ngtcp2_transport_params rparams;
  memset(&rparams, 0, sizeof(rparams));
  ngtcp2_transport_params_default(&rparams);
  rparams.initial_scid = dcid;
  rparams.initial_scid_present = 1;
  rparams.active_connection_id_limit = 8;
  if (ngtcp2_conn_set_remote_transport_params(c, &rparams) != 0) {
    ngtcp2_conn_del(c);
    free(h);
    return NULL;
  }
  c->handshake_confirmed_ts = ts;
  return h;
}

void hdqc_free(hdqc *h) {
  if (!h) return;
  ngtcp2_conn_del(h->conn);
  free(h);
}

/* One packet at ts: ngtcp2's result (0, or a negative library error),
 * the generation tried (-1 if none) and whether it opened. */
int hdqc_read(hdqc *h, const uint8_t *pkt, size_t len, uint64_t ts, int *tried_out, int *opened_out) {
  tried = -1;
  opened = 0;
  unexpected = 0;
  chose_other = 0;
  int rv = ngtcp2_conn_read_pkt(h->conn, &h->path.path, NULL, pkt, len, ts);
  int forced = unexpected && !chose_other;
  *tried_out = forced ? -1 : tried;
  *opened_out = opened && !forced;
  return rv;
}

/* Everything ngtcp2 sends at ts, after its timers: the packet numbers
 * and the generation that sealed each, written to pns and gens (at most
 * max); the count, or a negative library error. */
int hdqc_write(hdqc *h, uint64_t ts, int64_t *pns, int *gens_out, int max) {
  int n = 0;
  if (ngtcp2_conn_get_expiry(h->conn) <= ts) {
    int rv = ngtcp2_conn_handle_expiry(h->conn, ts);
    if (rv != 0) return rv;
  }
  for (;;) {
    uint8_t buf[1500];
    ngtcp2_ssize w = ngtcp2_conn_write_pkt(h->conn, &h->path.path, NULL, buf, sizeof(buf), ts);
    if (w < 0) return (int)w;
    if (w == 0) break;
    /* a short header: 1 + 8 (DCID) octets, then the packet number */
    if (n < max && w >= 1 + 8 + 1) {
      int pnlen = (buf[0] & 0x03) + 1;
      int64_t pn = 0;
      for (int i = 0; i < pnlen; i++) pn = (pn << 8) | buf[9 + i];
      pns[n] = pn;
      gens_out[n] = buf[w - TAG];
      n++;
    }
  }
  return n;
}

/* The transport error code a library error closes with. */
uint64_t hdqc_error_code(int liberr) {
  ngtcp2_ccerr e;
  ngtcp2_ccerr_default(&e);
  ngtcp2_ccerr_set_liberr(&e, liberr, NULL, 0);
  return e.error_code;
}
