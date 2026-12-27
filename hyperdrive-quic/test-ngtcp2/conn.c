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
 * and whether the packet opened.
 *
 * For the stream differential (docs/quic-design.md, part 3d-ii), the
 * server takes stream parameters and has an application: the stream
 * callbacks below, each a row of the table in StreamDiff.hs, which our
 * side's application follows line for line. ngtcp2 calls decrypt with the current
 * key even when it has decided to fail the packet unopened (a "forced"
 * failure, conn_recv_pkt), so which key it chose is read from its log:
 * "unexpected KEY_PHASE" then "decrypting with old key" or "decrypting
 * with new key", or neither (forced).
 *
 * For loss recovery and congestion control (part 4f), hdqc_new_sender is
 * a server that sends: NewReno, no path MTU probes, no skipped packet
 * numbers, a unidirectional stream of its own, and flow control windows
 * no schedule fills. What it does is read from the library's own state,
 * in the functions at the end.
 *
 * For paths and resets (part 5e-ii), hdqc_new_paths is a sender whose
 * connection IDs, reset tokens and challenges are all distinct; a read is
 * given the addresses, a write says where each datagram goes.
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
#include <ngtcp2-internal/ngtcp2_dcidtr.h>
#include <ngtcp2-internal/ngtcp2_frame_chain.h>
#include <ngtcp2-internal/ngtcp2_ksl.h>
#include <ngtcp2-internal/ngtcp2_pq.h>
#include <ngtcp2-internal/ngtcp2_pv.h>
#include <ngtcp2-internal/ngtcp2_rtb.h>

#define TAG 16
#define GENS 256
#define STREAMS 512
#define SENT 64
#define REPLY 4096
#define OFFERED 65536
#define INFLIGHT 4096

static int gens[GENS];
static int tried, opened, unexpected, chose_other;
static uint8_t iv[16];
static const ngtcp2_crypto_cipher_ctx hp_ctx;

/* What the application knows of a peer's stream. */
typedef struct {
  int64_t id;
  uint64_t delivered;   /* octets delivered */
  uint64_t credited;    /* of those, given back to the connection */
  int fin_seen;         /* the fin delivered (everything up to it) */
  int fin_queued;       /* our fin owed, not yet accepted by writev_stream */
  size_t replied;       /* octets of the reply before it, accepted */
} hdqc_strm;

/* The reply's octets, which ngtcp2 reads again to send them again. */
static uint8_t reply_octets[REPLY];

/* What a sender (part 4f) offers its stream, every time from its start. */
static uint8_t offered[OFFERED];

typedef struct {
  ngtcp2_conn *conn;
  int consume;          /* the application consumes what arrives */
  int reset_mode;       /* it ends its side with a reset, not a fin */
  size_t reply;         /* the octets it sends before its fin */
  uint8_t sent[SENT][1500];  /* the last hdqc_write's packets' frames (part 4d-v) */
  size_t sentlen[SENT];
  hdqc_strm strms[STREAMS];
  int nstrms;
  ngtcp2_path_storage path;
  ngtcp2_crypto_ctx ctx;
  ngtcp2_crypto_ctx initial_ctx;
  ngtcp2_crypto_aead_ctx aead0;
  uint8_t secret0[32];
  int64_t sid;          /* a sender's stream (part 4f) */
  int paths;            /* IDs, tokens and challenges all distinct (part 5e-ii) */
  uint32_t drawn;       /* how many of them so far */
  size_t queued;        /* octets of data not yet taken by the library */
} hdqc;

static hdqc_strm *strm_of(hdqc *h, int64_t id) {
  for (int i = 0; i < h->nstrms; i++)
    if (h->strms[i].id == id) return &h->strms[i];
  if (h->nstrms == STREAMS) return NULL;
  hdqc_strm *s = &h->strms[h->nstrms++];
  memset(s, 0, sizeof(*s));
  s->id = id;
  return s;
}

/* A stream the client opened (we are the server). */
static int peers(int64_t id) { return (id & 1) == 0; }
static int bidi(int64_t id) { return (id & 2) == 0; }

/* Data delivered in order: credit given back as it is consumed (the
 * consumption class); at the fin, the connection's credit for what was
 * delivered and not yet given back, as our core gives it back at the
 * application's release or a unidirectional stream's end (Fable's
 * review of the plan, H2); and a peer's bidirectional stream's sending
 * side ended, by a fin or, with the reset flag, a reset. */
static int recv_stream_data_cb(ngtcp2_conn *conn, uint32_t flags, int64_t id, uint64_t offset,
                               const uint8_t *data, size_t len, void *user_data, void *stream_user_data) {
  (void)offset; (void)data; (void)stream_user_data;
  hdqc *h = user_data;
  hdqc_strm *s = strm_of(h, id);
  if (!s) return NGTCP2_ERR_CALLBACK_FAILURE;
  s->delivered += len;
  if (h->consume && len > 0) {
    int rv = ngtcp2_conn_extend_max_stream_offset(conn, id, len);
    if (rv != 0) return NGTCP2_ERR_CALLBACK_FAILURE;
    ngtcp2_conn_extend_max_offset(conn, len);
    s->credited += len;
  }
  if ((flags & NGTCP2_STREAM_DATA_FLAG_FIN) && peers(id)) {
    s->fin_seen = 1;
    if (s->delivered > s->credited) {
      ngtcp2_conn_extend_max_offset(conn, s->delivered - s->credited);
      s->credited = s->delivered;
    }
    if (bidi(id)) {
      if (h->reset_mode) {
        if (ngtcp2_conn_shutdown_stream_write(conn, 0, id, 0) != 0) return NGTCP2_ERR_CALLBACK_FAILURE;
      } else {
        s->fin_queued = 1;
      }
    }
  }
  return 0;
}

/* The peer's reset: the connection's credit for what was delivered and
 * not yet given back (ngtcp2 gives back what was not delivered itself;
 * our core, everything not yet credited: Fable's review of the build,
 * M1); and our side ended with a reset, unless the fin was delivered
 * first, when our core does not tell the application (R15; the plan
 * review's L3). */
static int stream_reset_cb(ngtcp2_conn *conn, int64_t id, uint64_t final_size, uint64_t code, void *user_data,
                           void *stream_user_data) {
  (void)final_size; (void)code; (void)stream_user_data;
  hdqc *h = user_data;
  hdqc_strm *s = strm_of(h, id);
  if (!s) return NGTCP2_ERR_CALLBACK_FAILURE;
  if (peers(id) && s->delivered > s->credited) {
    ngtcp2_conn_extend_max_offset(conn, s->delivered - s->credited);
    s->credited = s->delivered;
  }
  if (peers(id) && bidi(id) && !s->fin_seen) {
    if (ngtcp2_conn_shutdown_stream_write(conn, 0, id, 0) != 0) return NGTCP2_ERR_CALLBACK_FAILURE;
  }
  return 0;
}

/* A peer's stream freed: one more of its kind allowed, as our core
 * counts the streams it frees. */
static int stream_close_cb(ngtcp2_conn *conn, uint32_t flags, int64_t id, uint64_t code, void *user_data,
                           void *stream_user_data) {
  (void)flags; (void)code; (void)user_data; (void)stream_user_data;
  if (peers(id)) {
    if (bidi(id)) ngtcp2_conn_extend_max_streams_bidi(conn, 1);
    else ngtcp2_conn_extend_max_streams_uni(conn, 1);
  }
  return 0;
}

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

/* Octets never given before: a kind's own octet, zeros, and a count. */
static void distinct(hdqc *h, uint8_t kind, uint8_t *dest, size_t len) {
  uint32_t n = htonl(++h->drawn);
  memset(dest, 0, len);
  dest[0] = kind;
  memcpy(dest + len - sizeof(n), &n, sizeof(n));
}

static int new_cid_cb(ngtcp2_conn *conn, ngtcp2_cid *cid, uint8_t *token, size_t cidlen, void *user_data) {
  hdqc *h = user_data;
  if (h->paths) {
    distinct(h, 0x71, cid->data, cidlen);
    cid->datalen = cidlen;
    distinct(h, 0x72, token, NGTCP2_STATELESS_RESET_TOKENLEN);
    return 0;
  }
  memset(cid->data, (int)(conn->scid.last_seq + 2), cidlen);
  cid->datalen = cidlen;
  memset(token, 0, NGTCP2_STATELESS_RESET_TOKENLEN);
  return 0;
}

static void delete_aead_cb(ngtcp2_conn *c, ngtcp2_crypto_aead_ctx *x, void *u) { (void)c; (void)x; (void)u; }
static void delete_cipher_cb(ngtcp2_conn *c, ngtcp2_crypto_cipher_ctx *x, void *u) { (void)c; (void)x; (void)u; }

static int challenge_cb(ngtcp2_conn *conn, uint8_t *data, void *user_data) {
  (void)conn;
  hdqc *h = user_data;
  if (h->paths) distinct(h, 0x73, data, NGTCP2_PATH_CHALLENGE_DATALEN);
  else memset(data, 0, NGTCP2_PATH_CHALLENGE_DATALEN);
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
static hdqc *server_new(uint64_t ts, uint64_t integrity_limit, uint64_t idle_ms, const uint64_t *limits, int consume,
                        int reset_mode, size_t reply, int sender) {
  if (reply > REPLY) return NULL;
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
  cb.recv_stream_data = recv_stream_data_cb;
  cb.stream_reset = stream_reset_cb;
  cb.stream_close = stream_close_cb;
  h->consume = consume;
  h->reset_mode = reset_mode;
  h->reply = reply;
  memset(reply_octets, 0x62, sizeof(reply_octets));

  ngtcp2_settings settings;
  ngtcp2_settings_default(&settings);
  settings.initial_ts = ts;
  settings.initial_rtt = NGTCP2_DEFAULT_INITIAL_RTT;
  settings.handshake_timeout = UINT64_MAX;
  settings.log_printf = log_cb;
  if (sender) {
    settings.cc_algo = NGTCP2_CC_ALGO_RENO;
    settings.no_pmtud = 1;
  }

  ngtcp2_transport_params params;
  ngtcp2_transport_params_default(&params);
  params.original_dcid = odcid;
  params.original_dcid_present = 1;
  params.max_idle_timeout = idle_ms * NGTCP2_MILLISECONDS;
  params.stateless_reset_token_present = 1;
  params.active_connection_id_limit = 8;
  /* max_data, the three stream windows, the two stream counts */
  params.initial_max_data = limits[0];
  params.initial_max_stream_data_bidi_local = limits[1];
  params.initial_max_stream_data_bidi_remote = limits[2];
  params.initial_max_stream_data_uni = limits[3];
  params.initial_max_streams_bidi = limits[4];
  params.initial_max_streams_uni = limits[5];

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
  if (sender) {
    rparams.initial_max_data = 1 << 30;
    rparams.initial_max_stream_data_uni = 1 << 30;
    rparams.initial_max_streams_uni = 1;
  }
  if (ngtcp2_conn_set_remote_transport_params(c, &rparams) != 0) {
    ngtcp2_conn_del(c);
    free(h);
    return NULL;
  }
  c->handshake_confirmed_ts = ts;
  /* the HANDSHAKE_DONE its handshake would have queued
     (conn_enqueue_handshake_done, called where the state set above is
     otherwise reached), so that it can be lost (part 4d-v) */
  ngtcp2_frame_chain *done;
  if (ngtcp2_frame_chain_objalloc_new(&done, &c->frc_objalloc) != 0) {
    ngtcp2_conn_del(c);
    free(h);
    return NULL;
  }
  done->fr.handshake_done.type = NGTCP2_FRAME_HANDSHAKE_DONE;
  done->next = c->pktns.tx.frq;
  c->pktns.tx.frq = done;
  if (sender) {
    /* the library's own "none": conn_handle_skip_pkt never reaches it */
    c->pktns.tx.skip_pkt.next_pkt_num = INT64_MAX;
    if (ngtcp2_conn_open_uni_stream(c, &h->sid, NULL) != 0) {
      ngtcp2_conn_del(c);
      free(h);
      return NULL;
    }
  }
  return h;
}

hdqc *hdqc_new_streams(uint64_t ts, uint64_t integrity_limit, uint64_t idle_ms, const uint64_t *limits, int consume,
                       int reset_mode, size_t reply) {
  return server_new(ts, integrity_limit, idle_ms, limits, consume, reset_mode, reply, 0);
}

/* A sender, for loss recovery (part 4f); no idle timeout. */
hdqc *hdqc_new_sender(uint64_t ts) {
  static const uint64_t none[6];
  return server_new(ts, 1 << 20, 0, none, 0, 0, 0, 1);
}

/* As part 6 had it: no streams. */
hdqc *hdqc_new(uint64_t ts, uint64_t integrity_limit, uint64_t idle_ms) {
  static const uint64_t none[6];
  return hdqc_new_streams(ts, integrity_limit, idle_ms, none, 0, 0, 0);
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
static void noted(hdqc *h, const uint8_t *buf, ngtcp2_ssize w, int64_t *pns, int *gens_out, int max, int *n) {
  /* a short header: 1 + 8 (DCID) octets, then the packet number */
  int pnlen = (buf[0] & 0x03) + 1;
  if (*n < max && w >= 1 + 8 + pnlen + TAG) {
    int64_t pn = 0;
    for (int i = 0; i < pnlen; i++) pn = (pn << 8) | buf[9 + i];
    pns[*n] = pn;
    gens_out[*n] = buf[w - TAG];
    if (*n < SENT) {
      h->sentlen[*n] = (size_t)w - TAG - 9 - (size_t)pnlen;
      memcpy(h->sent[*n], buf + 9 + pnlen, h->sentlen[*n]);
    }
    (*n)++;
  }
}

/* The i-th packet's frames of the last hdqc_write, copied to out (1500
 * octets); their length. */
size_t hdqc_sent(hdqc *h, int i, uint8_t *out) {
  if (i < 0 || i >= SENT) return 0;
  memcpy(out, h->sent[i], h->sentlen[i]);
  return h->sentlen[i];
}

/* Each owed fin, after the reply if there is one. ngtcp2 writes it only once nothing
 * else of its streams is queued, so each is tried until it is accepted
 * or nothing more is written; a stream already shut (the peer's
 * STOP_SENDING) or gone is dropped from the queue, as the header says
 * (Fable's review of the plan, M2). One whose reply the peer's limits
 * stop waits. */
static int write_fins(hdqc *h, uint64_t ts, int64_t *pns, int *gens_out, int max, int *n) {
  for (int i = 0; i < h->nstrms; i++) {
    hdqc_strm *s = &h->strms[i];
    while (s->fin_queued) {
      uint8_t buf[1500];
      ngtcp2_ssize accepted = -1;
      ngtcp2_vec left = {reply_octets + s->replied, h->reply - s->replied};
      ngtcp2_ssize w = ngtcp2_conn_writev_stream(h->conn, &h->path.path, NULL, buf, sizeof(buf), &accepted,
                                                 NGTCP2_WRITE_STREAM_FLAG_FIN, s->id, left.len ? &left : NULL,
                                                 left.len ? 1 : 0, ts);
      if (w == NGTCP2_ERR_STREAM_DATA_BLOCKED) break;
      if (w == NGTCP2_ERR_STREAM_SHUT_WR || w == NGTCP2_ERR_STREAM_NOT_FOUND) {
        s->fin_queued = 0;
        break;
      }
      if (w < 0) return (int)w;
      if (w == 0) break;
      noted(h, buf, w, pns, gens_out, max, n);
      if (accepted >= 0) s->replied += (size_t)accepted;
      if (accepted >= 0 && s->replied == h->reply) s->fin_queued = 0;
    }
  }
  return 0;
}

int hdqc_write(hdqc *h, uint64_t ts, int64_t *pns, int *gens_out, int max) {
  int n = 0;
  if (ngtcp2_conn_get_expiry(h->conn) <= ts) {
    int rv = ngtcp2_conn_handle_expiry(h->conn, ts);
    if (rv != 0) return rv;
  }
  int rv = write_fins(h, ts, pns, gens_out, max, &n);
  if (rv != 0) return rv;
  for (;;) {
    uint8_t buf[1500];
    ngtcp2_ssize w = ngtcp2_conn_write_pkt(h->conn, &h->path.path, NULL, buf, sizeof(buf), ts);
    if (w < 0) return (int)w;
    if (w == 0) break;
    noted(h, buf, w, pns, gens_out, max, &n);
  }
  return n;
}

/* The limits ngtcp2 has sent: MAX_STREAMS of a kind (uni nonzero for
 * unidirectional), a stream's MAX_STREAM_DATA (UINT64_MAX for a stream
 * it does not hold), MAX_DATA. */
uint64_t hdqc_max_streams(hdqc *h, int uni) {
  return uni ? h->conn->remote.uni.max_streams : h->conn->remote.bidi.max_streams;
}

uint64_t hdqc_stream_limit(hdqc *h, int64_t id) {
  ngtcp2_strm *strm = ngtcp2_conn_find_stream(h->conn, id);
  return strm ? strm->rx.max_offset : UINT64_MAX;
}

uint64_t hdqc_conn_limit(hdqc *h) { return h->conn->rx.max_offset; }

/* Whether ngtcp2 still holds a stream. */
int hdqc_held(hdqc *h, int64_t id) { return ngtcp2_conn_find_stream(h->conn, id) != NULL; }

/* The transport error code a library error closes with. */
uint64_t hdqc_error_code(int liberr) {
  ngtcp2_ccerr e;
  ngtcp2_ccerr_default(&e);
  ngtcp2_ccerr_set_liberr(&e, liberr, NULL, 0);
  return e.error_code;
}

/* Loss recovery and congestion control (part 4f). */

#define HDQC_FULL (-9999)

/* ngtcp2's timers, if one is due at ts: 1 if so, 0 if not, or a negative
 * library error. */
int hdqc_expire(hdqc *h, uint64_t ts) {
  if (ngtcp2_conn_get_expiry(h->conn) > ts) return 0;
  int rv = ngtcp2_conn_handle_expiry(h->conn, ts);
  return rv != 0 ? rv : 1;
}

/* The packets in flight that no PTO has reclaimed, highest first; their
 * count, or HDQC_FULL if over INFLIGHT. */
static int unreclaimed(hdqc *h, int64_t *pns) {
  int n = 0;
  ngtcp2_ksl_it it = ngtcp2_rtb_head(&h->conn->pktns.rtb);
  for (; !ngtcp2_ksl_it_end(&it); ngtcp2_ksl_it_next(&it)) {
    ngtcp2_rtb_entry *e = ngtcp2_ksl_it_get(&it);
    if (e->flags & (NGTCP2_RTB_ENTRY_FLAG_LOST_RETRANSMITTED | NGTCP2_RTB_ENTRY_FLAG_PTO_RECLAIMED)) continue;
    if (n == INFLIGHT) return HDQC_FULL;
    pns[n++] = e->hd.pkt_num;
  }
  return n;
}

static int reclaimed(hdqc *h, int64_t pn) {
  ngtcp2_ksl_it it = ngtcp2_ksl_lower_bound(&h->conn->pktns.rtb.ents, &pn);
  if (ngtcp2_ksl_it_end(&it)) return 0;
  ngtcp2_rtb_entry *e = ngtcp2_ksl_it_get(&it);
  return e->hd.pkt_num == pn && (e->flags & NGTCP2_RTB_ENTRY_FLAG_PTO_RECLAIMED);
}

/* A write at ts, until ngtcp2 sends nothing more: new data offered for
 * full packets until that many have taken some, then short_len octets
 * more, then none. Data sent again and probes go first, as ngtcp2 has
 * them. Each call to the library is written to out: the packet's number
 * and size (-1 and 0 for the last, which sent nothing), how many packets
 * the call reclaimed on a PTO, and their numbers. The numbers written,
 * or a negative library error; HDQC_FULL if out cannot hold them. */
int hdqc_send(hdqc *h, uint64_t ts, int full, size_t short_len, int64_t *out, int max) {
  static int64_t before[INFLIGHT];
  int n = 0;
  for (;;) {
    uint8_t buf[1500];
    ngtcp2_ssize accepted = -1;
    ngtcp2_vec v = {offered, full > 0 ? OFFERED : short_len};
    int k = unreclaimed(h, before);
    if (k < 0) return k;
    ngtcp2_ssize w = ngtcp2_conn_writev_stream(h->conn, &h->path.path, NULL, buf, sizeof(buf), &accepted, 0,
                                               v.len ? h->sid : -1, v.len ? &v : NULL, v.len ? 1 : 0, ts);
    if (w < 0) return (int)w;
    if (n + 3 + k > max) return HDQC_FULL;
    out[n++] = w > 0 ? h->conn->pktns.tx.last_pkt_num : -1;  /* the wire has it truncated */
    out[n++] = w;
    int count = n++;
    out[count] = 0;
    for (int i = 0; i < k; i++)
      if (reclaimed(h, before[i])) {
        out[n++] = before[i];
        out[count]++;
      }
    if (w == 0) return n;
    if (accepted > 0) {
      if (full > 0) full--;
      else short_len -= (size_t)accepted;
    }
  }
}

/* The state compared after each event, 16 numbers (UINT64_MAX for none),
 * then the numbers of the packets in flight, lowest last; how many
 * numbers in all. */
int hdqc_recovery(hdqc *h, uint64_t *out, int max) {
  const ngtcp2_conn *c = h->conn;
  const ngtcp2_conn_stat *s = &c->cstat;
  int n = 0;
  if (max < 16) return HDQC_FULL;
  out[n++] = s->latest_rtt;
  out[n++] = s->smoothed_rtt;
  out[n++] = s->rttvar;
  out[n++] = s->min_rtt;
  out[n++] = s->first_rtt_sample_ts;
  out[n++] = s->pto_count;
  out[n++] = s->loss_time[NGTCP2_PKTNS_ID_APPLICATION];
  out[n++] = s->last_tx_pkt_ts[NGTCP2_PKTNS_ID_APPLICATION];
  out[n++] = (uint64_t)c->pktns.rtb.largest_acked_tx_pkt_num;  /* -1 for none */
  out[n++] = s->loss_detection_timer;
  out[n++] = s->bytes_in_flight;
  out[n++] = s->cwnd;
  out[n++] = s->ssthresh;
  out[n++] = s->congestion_recovery_start_ts;
  out[n++] = c->reno.pending_add;
  out[n++] = s->max_tx_udp_payload_size;
  ngtcp2_ksl_it it = ngtcp2_rtb_head(&c->pktns.rtb);
  for (; !ngtcp2_ksl_it_end(&it); ngtcp2_ksl_it_next(&it)) {
    ngtcp2_rtb_entry *e = ngtcp2_ksl_it_get(&it);
    if (e->flags & NGTCP2_RTB_ENTRY_FLAG_LOST_RETRANSMITTED) continue;
    if (n == max) return HDQC_FULL;
    out[n++] = (uint64_t)e->hd.pkt_num;
  }
  return n;
}

/* Paths and resets (part 5e-ii). */

/* A sender whose IDs, tokens and challenges are all distinct. */
hdqc *hdqc_new_paths(uint64_t ts) {
  hdqc *h = hdqc_new_sender(ts);
  if (h) h->paths = 1;
  return h;
}

static uint16_t port_of(const ngtcp2_addr *a) {
  return a->addrlen ? ntohs(((const struct sockaddr_in *)a->addr)->sin_port) : 0;
}

static void path_from(ngtcp2_path_storage *ps, uint16_t remote_port) {
  struct sockaddr_in local, remote;
  addr(&local, 4433);
  addr(&remote, remote_port);
  ngtcp2_path_storage_init(ps, (struct sockaddr *)&local, sizeof(local), (struct sockaddr *)&remote, sizeof(remote),
                           NULL);
}

/* A datagram from a port at ts: ngtcp2's result. */
int hdqc_read_from(hdqc *h, uint16_t port, const uint8_t *pkt, size_t len, uint64_t ts) {
  ngtcp2_path_storage ps;
  path_from(&ps, port);
  return ngtcp2_conn_read_pkt(h->conn, &ps.path, NULL, pkt, len, ts);
}

/* A write at ts, until ngtcp2 sends nothing more, with more new data
 * offered first, and before it what earlier writes could not take. Each
 * datagram is written to out: its port and size (two octets each), its
 * packet number (four), and itself. The octets written, or a negative
 * library error; HDQC_FULL if out cannot hold them. */
int hdqc_write_paths(hdqc *h, uint64_t ts, size_t more, uint8_t *out, size_t max) {
  size_t n = 0;
  h->queued += more;
  for (;;) {
    uint8_t buf[1500];
    ngtcp2_path_storage ps;
    ngtcp2_path_storage_zero(&ps);
    ngtcp2_ssize accepted = -1;
    if (h->queued > OFFERED) return HDQC_FULL;
    ngtcp2_vec v = {offered, h->queued};
    ngtcp2_ssize w = ngtcp2_conn_writev_stream(h->conn, &ps.path, NULL, buf, sizeof(buf), &accepted, 0,
                                               v.len ? h->sid : -1, v.len ? &v : NULL, v.len ? 1 : 0, ts);
    if (w < 0) return (int)w;
    if (w == 0) return (int)n;
    if (accepted > 0) h->queued -= (size_t)accepted;
    if (n + 8 + (size_t)w > max) return HDQC_FULL;
    uint16_t port = port_of(&ps.path.remote);
    uint32_t pn = (uint32_t)h->conn->pktns.tx.last_pkt_num;
    uint8_t head[8] = {(uint8_t)(port >> 8), (uint8_t)port,      (uint8_t)(w >> 8),  (uint8_t)w,
                       (uint8_t)(pn >> 24),  (uint8_t)(pn >> 16), (uint8_t)(pn >> 8), (uint8_t)pn};
    memcpy(out + n, head, sizeof(head));
    memcpy(out + n + sizeof(head), buf, (size_t)w);
    n += sizeof(head) + (size_t)w;
  }
}

/* When ngtcp2 next has something to do (UINT64_MAX for never). */
uint64_t hdqc_expiry(hdqc *h) { return ngtcp2_conn_get_expiry(h->conn); }

static int put_dcid(uint64_t *out, const ngtcp2_dcid *d) {
  out[0] = port_of(&d->ps.path.remote);
  out[1] = d->seq;
  out[2] = (d->flags & NGTCP2_DCID_FLAG_PATH_VALIDATED) != 0;
  out[3] = d->bytes_recv;
  out[4] = d->bytes_sent;
  return 5;
}

/* What ngtcp2 holds of its paths at ts, HDQC_PATHS numbers: whether it is
 * draining, what its window has left, how many IDs are unused, how many
 * challenges wait for their answer; the path in use, the one being
 * validated and the one to go back to, five numbers each (zeros for
 * none), with whether the validation is one whose result it ignores; the
 * four newest addresses of its list, those still good; and the four IDs
 * bound to an address by a probe, five each. */
#define HDQC_PATHS (4 + 15 + 1 + 4 + 20)
int hdqc_paths(hdqc *h, uint64_t ts, uint64_t *out) {
  ngtcp2_conn *c = h->conn;
  uint64_t *p = out;
  memset(out, 0, HDQC_PATHS * sizeof(*out));
  *p++ = c->state == NGTCP2_CS_DRAINING;
  *p++ = c->cstat.cwnd > c->cstat.bytes_in_flight ? c->cstat.cwnd - c->cstat.bytes_in_flight : 0;
  *p++ = ngtcp2_dcidtr_unused_len(&c->dcid.dtr);
  *p++ = ngtcp2_ringbuf_len(&c->rx.path_challenge.rb);
  p += put_dcid(p, &c->dcid.current);
  if (c->pv) {
    put_dcid(p, &c->pv->dcid);
    if (c->pv->flags & NGTCP2_PV_FLAG_FALLBACK_PRESENT) put_dcid(p + 5, &c->pv->fallback_dcid);
    p[10] = (c->pv->flags & NGTCP2_PV_FLAG_DONT_CARE) != 0;
  }
  p += 11;
  for (size_t i = 0; i < 4 && i < ngtcp2_ringbuf_len(&c->path_history.rb); i++) {
    const ngtcp2_path_history_entry *e = ngtcp2_ringbuf_get(&c->path_history.rb, i);
    if (ngtcp2_conn_find_path_history(c, &e->ps.path, ts)) p[i] = port_of(&e->ps.path.remote);
  }
  p += 4;
  for (size_t i = 0; i < ngtcp2_dcidtr_bound_len(&c->dcid.dtr) && i < 4; i++)
    p += put_dcid(p, ngtcp2_ringbuf_get(&c->dcid.dtr.bound.rb, i));
  return HDQC_PATHS;
}

/* Whether ngtcp2 would take a datagram from a port for a reset, ending
 * with a token: the checks of its conn_on_stateless_reset, which is not
 * exported, in its order. */
int hdqc_takes_token(hdqc *h, uint16_t port, const uint8_t *octets) {
  ngtcp2_conn *c = h->conn;
  ngtcp2_path_storage ps;
  ngtcp2_stateless_reset_token token;
  path_from(&ps, port);
  memcpy(token.data, octets, sizeof(token.data));
  if (ngtcp2_dcid_verify_stateless_reset_token(&c->dcid.current, &ps.path, &token) == 0) return 1;
  if (c->pv) {
    if (ngtcp2_dcid_verify_stateless_reset_token(&c->pv->dcid, &ps.path, &token) == 0) return 1;
    if ((c->pv->flags & NGTCP2_PV_FLAG_FALLBACK_PRESENT) &&
        ngtcp2_dcid_verify_stateless_reset_token(&c->pv->fallback_dcid, &ps.path, &token) == 0)
      return 1;
  }
  return ngtcp2_dcidtr_verify_stateless_reset(&c->dcid.dtr, &ps.path, &token) == 0;
}

/* A stateless reset by ngtcp2's writer, with so many random octets; its
 * size, or a negative library error. */
int hdqc_reset(const uint8_t *octets, const uint8_t *random, size_t len, uint8_t *out, size_t max) {
  ngtcp2_stateless_reset_token token;
  memcpy(token.data, octets, sizeof(token.data));
  return (int)ngtcp2_pkt_write_stateless_reset2(out, max, &token, random, len);
}
