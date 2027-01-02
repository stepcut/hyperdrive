/* An HTTP/3 client of nghttp3's, for HTTP/3's core to serve: what it sends
 * on each stream is written down for the Haskell side to carry, and so is
 * what it makes of what it receives. Records of a tag, a stream (8 octets,
 * little-endian), a length (4 octets) and that many octets.
 *
 *   S F      octets to send on the stream; F ends it
 *   N V      a field line's name, then its value
 *   T        its trailers begin
 *   D        content
 *   E        the end of the response
 *   Q R      it asks for the stream to be stopped, or reset
 *   X        an error; the octets are nghttp3's name for it
 *
 * The functions that write return the octets written, or -1 if the output
 * is too small, after which the client is of no more use.
 */
#include <nghttp3/nghttp3.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

struct request { size_t left; int trailers; };

struct client {
  nghttp3_conn *conn;
  uint8_t *at, *end;
  int full;
  struct request requests[64];
};

static uint8_t content[4096];

static void put(struct client *c, char tag, int64_t sid, const uint8_t *data, size_t n) {
  if (c->full || (size_t)(c->end - c->at) < n + 13) { c->full = 1; return; }
  *c->at++ = (uint8_t)tag;
  for (int k = 0; k < 8; k++) *c->at++ = ((uint64_t)sid >> (8 * k)) & 0xff;
  for (int k = 0; k < 4; k++) *c->at++ = (n >> (8 * k)) & 0xff;
  if (n) memcpy(c->at, data, n);
  c->at += n;
}

static void error(struct client *c, int64_t sid, int rv) {
  const char *s = nghttp3_strerror(rv);
  put(c, 'X', sid, (const uint8_t *)s, strlen(s));
}

static int on_header(nghttp3_conn *conn, int64_t sid, int32_t token, nghttp3_rcbuf *name,
                     nghttp3_rcbuf *value, uint8_t flags, void *user, void *stream_user) {
  nghttp3_vec n = nghttp3_rcbuf_get_buf(name), v = nghttp3_rcbuf_get_buf(value);
  (void)conn; (void)token; (void)flags; (void)stream_user;
  put(user, 'N', sid, n.base, n.len);
  put(user, 'V', sid, v.base, v.len);
  return 0;
}

static int on_trailers(nghttp3_conn *conn, int64_t sid, void *user, void *stream_user) {
  (void)conn; (void)stream_user;
  put(user, 'T', sid, 0, 0);
  return 0;
}

static int on_data(nghttp3_conn *conn, int64_t sid, const uint8_t *data, size_t n, void *user, void *stream_user) {
  (void)conn; (void)stream_user;
  put(user, 'D', sid, data, n);
  return 0;
}

static int on_end(nghttp3_conn *conn, int64_t sid, void *user, void *stream_user) {
  (void)conn; (void)stream_user;
  put(user, 'E', sid, 0, 0);
  return 0;
}

static int on_stop(nghttp3_conn *conn, int64_t sid, uint64_t code, void *user, void *stream_user) {
  (void)conn; (void)code; (void)stream_user;
  put(user, 'Q', sid, 0, 0);
  return 0;
}

static int on_reset(nghttp3_conn *conn, int64_t sid, uint64_t code, void *user, void *stream_user) {
  (void)conn; (void)code; (void)stream_user;
  put(user, 'R', sid, 0, 0);
  return 0;
}

static void on_rand(uint8_t *dest, size_t n) { memset(dest, 7, n); }

static nghttp3_ssize on_read(nghttp3_conn *conn, int64_t sid, nghttp3_vec *vec, size_t veccnt,
                             uint32_t *flags, void *user, void *stream_user) {
  struct request *r = stream_user;
  size_t n = r->left < sizeof content ? r->left : sizeof content;
  (void)user;
  if (veccnt == 0) return 0;
  vec[0].base = content;
  vec[0].len = n;
  r->left -= n;
  if (r->left == 0) {
    *flags |= NGHTTP3_DATA_FLAG_EOF;
    if (r->trailers) {
      nghttp3_nv nv = { (const uint8_t *)"x-sum", (const uint8_t *)"abc", 5, 3, NGHTTP3_NV_FLAG_NONE };
      int rv;
      *flags |= NGHTTP3_DATA_FLAG_NO_END_STREAM;
      rv = nghttp3_conn_submit_trailers(conn, sid, &nv, 1);
      if (rv != 0) return NGHTTP3_ERR_CALLBACK_FAILURE;
    }
  }
  return n ? 1 : 0;
}

struct client *hd_client_new(void) {
  struct client *c = calloc(1, sizeof *c);
  nghttp3_callbacks cb;
  nghttp3_settings settings;
  if (!c) return 0;
  memset(content, 'a', sizeof content);
  memset(&cb, 0, sizeof cb);
  cb.recv_header = on_header;
  cb.begin_trailers = on_trailers;
  cb.recv_trailer = on_header;
  cb.recv_data = on_data;
  cb.end_stream = on_end;
  cb.stop_sending = on_stop;
  cb.reset_stream = on_reset;
  cb.rand = on_rand;
  nghttp3_settings_default(&settings);
  if (nghttp3_conn_client_new(&c->conn, &cb, &settings, nghttp3_mem_default(), c) != 0
      || nghttp3_conn_bind_control_stream(c->conn, 2) != 0
      || nghttp3_conn_bind_qpack_streams(c->conn, 6, 10) != 0) {
    free(c);
    return 0;
  }
  return c;
}

void hd_client_free(struct client *c) {
  nghttp3_conn_del(c->conn);
  free(c);
}

static uint32_t get32(const uint8_t **p) {
  const uint8_t *q = *p;
  *p += 4;
  return (uint32_t)q[0] | (uint32_t)q[1] << 8 | (uint32_t)q[2] << 16 | (uint32_t)q[3] << 24;
}

/* A request on the stream 4k, k below 64: its fields as hd_nghttp3_encode
 * has them, and how many octets of content, or -1 for none. */
int hd_client_request(struct client *c, int k, const uint8_t *in, long length, int trailers) {
  size_t n = get32(&in);
  nghttp3_data_reader reader = { on_read };
  nghttp3_nv *nva = calloc(n ? n : 1, sizeof *nva);
  int rv;
  if (!nva) return -1;
  for (size_t i = 0; i < n; i++) {
    nva[i].namelen = get32(&in); nva[i].name = in; in += nva[i].namelen;
    nva[i].valuelen = get32(&in); nva[i].value = in; in += nva[i].valuelen;
  }
  c->requests[k].left = length < 0 ? 0 : (size_t)length;
  c->requests[k].trailers = trailers;
  rv = nghttp3_conn_submit_request(c->conn, 4 * (int64_t)k, nva, n, length < 0 ? 0 : &reader, &c->requests[k]);
  free(nva);
  return rv;
}

/* All that it has to send. It is told at once that it has arrived. */
long hd_client_write(struct client *c, uint8_t *out, size_t capacity) {
  c->at = out; c->end = out + capacity; c->full = 0;
  for (;;) {
    nghttp3_vec vec[16];
    int64_t sid = -1;
    int fin = 0, rv;
    size_t total = 0;
    nghttp3_ssize n = nghttp3_conn_writev_stream(c->conn, &sid, &fin, vec, 16);
    if (n < 0) { error(c, 0, (int)n); break; }
    if (sid < 0) break;
    for (nghttp3_ssize i = 0; i < n; i++) { put(c, 'S', sid, vec[i].base, vec[i].len); total += vec[i].len; }
    if (fin) put(c, 'F', sid, 0, 0);
    if ((rv = nghttp3_conn_add_write_offset(c->conn, sid, total)) != 0
        || (rv = nghttp3_conn_add_ack_offset(c->conn, sid, total)) != 0) { error(c, sid, rv); break; }
  }
  return c->full ? -1 : (long)(c->at - out);
}

/* Octets that came on a stream, and whether they end it. */
long hd_client_read(struct client *c, int64_t sid, const uint8_t *in, size_t n, int fin, uint8_t *out, size_t capacity) {
  nghttp3_ssize rv;
  c->at = out; c->end = out + capacity; c->full = 0;
  rv = nghttp3_conn_read_stream2(c->conn, sid, in, n, fin, 0);
  if (rv < 0) error(c, sid, (int)rv);
  return c->full ? -1 : (long)(c->at - out);
}
