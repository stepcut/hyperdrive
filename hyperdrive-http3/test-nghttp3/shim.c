/* Runs nghttp3's QPACK decoder and encoder, without a dynamic table,
 * over one field section, and writes down what they produce for the
 * Haskell side to read: records of a tag, a length (4 octets,
 * little-endian) and that many octets.
 *
 *   N V      a decoded field line's name, then its value
 *   E        the end of the section, decoded whole
 *   B        an encoded section
 *   X        the end: an error; the octets are nghttp3's name for it
 *
 * They return the octets written, -1 if the output is too small, or -2
 * if nghttp3 has no memory.
 */
#include <nghttp3/nghttp3.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

struct out { uint8_t *at; uint8_t *end; int full; };

static void put(struct out *o, char tag, const uint8_t *data, size_t n) {
  if (o->full || (size_t)(o->end - o->at) < n + 5) { o->full = 1; return; }
  *o->at++ = (uint8_t)tag;
  *o->at++ = n & 0xff; *o->at++ = (n >> 8) & 0xff;
  *o->at++ = (n >> 16) & 0xff; *o->at++ = (n >> 24) & 0xff;
  if (n) memcpy(o->at, data, n);
  o->at += n;
}

static void error(struct out *o, const char *s) {
  put(o, 'X', (const uint8_t *)s, strlen(s));
}

static long finish(struct out *o, uint8_t *start) {
  return o->full ? -1 : (long)(o->at - start);
}

long hd_nghttp3_decode(const uint8_t *in, size_t left, uint8_t *out, size_t capacity) {
  const nghttp3_mem *mem = nghttp3_mem_default();
  nghttp3_qpack_decoder *dec;
  nghttp3_qpack_stream_context *ctx;
  struct out o = { out, out + capacity, 0 };
  if (nghttp3_qpack_decoder_new(&dec, 0, 0, mem) != 0) return -2;
  if (nghttp3_qpack_stream_context_new(&ctx, 0, mem) != 0) {
    nghttp3_qpack_decoder_del(dec);
    return -2;
  }
  for (;;) {
    nghttp3_qpack_nv nv;
    uint8_t flags = 0;
    nghttp3_ssize rv = nghttp3_qpack_decoder_read_request(dec, ctx, &nv, &flags, in, left, 1);
    if (rv < 0) { error(&o, nghttp3_strerror((int)rv)); break; }
    in += rv;
    left -= (size_t)rv;
    if (flags & NGHTTP3_QPACK_DECODE_FLAG_EMIT) {
      nghttp3_vec n = nghttp3_rcbuf_get_buf(nv.name), v = nghttp3_rcbuf_get_buf(nv.value);
      put(&o, 'N', n.base, n.len);
      put(&o, 'V', v.base, v.len);
      nghttp3_rcbuf_decref(nv.name);
      nghttp3_rcbuf_decref(nv.value);
    }
    if (flags & NGHTTP3_QPACK_DECODE_FLAG_FINAL) { put(&o, 'E', 0, 0); break; }
    if (flags & NGHTTP3_QPACK_DECODE_FLAG_BLOCKED) { error(&o, "blocked"); break; }
    if (!(flags & NGHTTP3_QPACK_DECODE_FLAG_EMIT) && left == 0) { error(&o, "no end"); break; }
  }
  nghttp3_qpack_stream_context_del(ctx);
  nghttp3_qpack_decoder_del(dec);
  return finish(&o, out);
}

static uint32_t get32(const uint8_t **p) {
  const uint8_t *q = *p;
  *p += 4;
  return (uint32_t)q[0] | (uint32_t)q[1] << 8 | (uint32_t)q[2] << 16 | (uint32_t)q[3] << 24;
}

/* Encode a field list: a count (4 octets, little-endian), then for each
 * field the name's length, the name, the value's length and the value. */
long hd_nghttp3_encode(const uint8_t *in, uint8_t *out, size_t capacity) {
  const nghttp3_mem *mem = nghttp3_mem_default();
  struct out o = { out, out + capacity, 0 };
  nghttp3_qpack_encoder *enc;
  nghttp3_buf prefix, lines, stream;
  size_t n = get32(&in);
  nghttp3_nv *nva = calloc(n ? n : 1, sizeof *nva);
  if (!nva) return -2;
  for (size_t k = 0; k < n; k++) {
    nva[k].namelen = get32(&in); nva[k].name = in; in += nva[k].namelen;
    nva[k].valuelen = get32(&in); nva[k].value = in; in += nva[k].valuelen;
  }
  if (nghttp3_qpack_encoder_new(&enc, 0, mem) != 0) { free(nva); return -2; }
  nghttp3_buf_init(&prefix); nghttp3_buf_init(&lines); nghttp3_buf_init(&stream);
  int rv = nghttp3_qpack_encoder_encode(enc, &prefix, &lines, &stream, 0, nva, n);
  if (rv != 0) error(&o, nghttp3_strerror(rv));
  else if (stream.last != stream.pos) error(&o, "wrote to the encoder stream");
  else {
    size_t a = (size_t)(prefix.last - prefix.pos), b = (size_t)(lines.last - lines.pos);
    uint8_t *all = malloc(a + b + 1);
    if (!all) { error(&o, "no memory"); }
    else {
      if (a) memcpy(all, prefix.pos, a);
      if (b) memcpy(all + a, lines.pos, b);
      put(&o, 'B', all, a + b);
      free(all);
    }
  }
  nghttp3_buf_free(&prefix, mem); nghttp3_buf_free(&lines, mem); nghttp3_buf_free(&stream, mem);
  nghttp3_qpack_encoder_del(enc);
  free(nva);
  return finish(&o, out);
}
