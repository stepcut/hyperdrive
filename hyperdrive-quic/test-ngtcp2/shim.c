/* ngtcp2's codecs, for the differential tests of hyperdrive-quic's
 * (scripts/differential-ngtcp2). Each function decodes with ngtcp2 and
 * writes what it decoded in a flat form that the Haskell side reads and
 * compares with its own decoding:
 *
 *   a record:  u64 type, u8 count, count x u64 field,
 *              u8 count, count x (u32 length, octets)
 *
 * all integers big-endian. Negative results are ngtcp2's rejections.
 */
#include <stdint.h>
#include <string.h>

#include <ngtcp2/ngtcp2.h>
#include <ngtcp2-internal/ngtcp2_pkt.h>

typedef struct {
  uint8_t *p;
  size_t len, cap;
  int full;
} out_t;

static void put(out_t *o, const uint8_t *d, size_t n) {
  if (o->full || o->len + n > o->cap) {
    o->full = 1;
    return;
  }
  memcpy(o->p + o->len, d, n);
  o->len += n;
}

static void put_u64(out_t *o, uint64_t v) {
  uint8_t b[8];
  for (int i = 7; i >= 0; i--) {
    b[i] = (uint8_t)v;
    v >>= 8;
  }
  put(o, b, 8);
}

static void put_u8(out_t *o, uint8_t v) { put(o, &v, 1); }

static void put_blob(out_t *o, const uint8_t *d, size_t n) {
  uint8_t b[4] = {(uint8_t)(n >> 24), (uint8_t)(n >> 16), (uint8_t)(n >> 8),
                  (uint8_t)n};
  put(o, b, 4);
  if (n) {
    put(o, d, n);
  }
}

/* One record: the type, the fields, the blobs. */
static void record(out_t *o, uint64_t type, const uint64_t *f, size_t nf,
                   const uint8_t **b, const size_t *bl, size_t nb) {
  put_u64(o, type);
  put_u8(o, (uint8_t)nf);
  for (size_t i = 0; i < nf; i++) {
    put_u64(o, f[i]);
  }
  put_u8(o, (uint8_t)nb);
  for (size_t i = 0; i < nb; i++) {
    put_blob(o, b[i], bl[i]);
  }
}

static const uint8_t *vec_base(size_t cnt, const ngtcp2_vec *v) {
  return cnt ? v[0].base : (const uint8_t *)"";
}
static size_t vec_len(size_t cnt, const ngtcp2_vec *v) {
  return cnt ? v[0].len : 0;
}

#define HDQ_DECODE_ERROR -1
#define HDQ_ACK_INVALID -2
#define HDQ_OUT_FULL -3
#define HDQ_EMPTY -4

/* A packet's payload, frame by frame, as ngtcp2 reads it when a packet
 * arrives: each frame decoded, each ACK validated. Returns the number
 * of frames, or a negative HDQ_ code. */
int hdq_frames(const uint8_t *p, size_t len, uint8_t *out, size_t cap,
               size_t *outlen) {
  out_t o = {out, 0, cap, 0};
  ngtcp2_frame_decoder frd;
  ngtcp2_frame fr;
  int n = 0;

  *outlen = 0;
  if (len == 0) {
    return HDQ_EMPTY;
  }
  while (len) {
    ngtcp2_ssize nread = ngtcp2_frame_decoder_decode(&frd, &fr, p, len);
    if (nread < 0) {
      return HDQ_DECODE_ERROR;
    }
    p += nread;
    len -= (size_t)nread;
    n++;

    uint64_t f[80];
    const uint8_t *b[2];
    size_t bl[2];
    uint64_t type = fr.hd.type;

    switch (type) {
    case NGTCP2_FRAME_PADDING:
      f[0] = fr.padding.len;
      record(&o, type, f, 1, b, bl, 0);
      break;
    case NGTCP2_FRAME_PING:
    case NGTCP2_FRAME_HANDSHAKE_DONE:
      record(&o, type, f, 0, b, bl, 0);
      break;
    case NGTCP2_FRAME_ACK:
    case NGTCP2_FRAME_ACK_ECN: {
      if (ngtcp2_pkt_validate_ack(&fr.ack, 0) != 0) {
        return HDQ_ACK_INVALID;
      }
      size_t k = 0;
      uint64_t hi = (uint64_t)fr.ack.largest_ack;
      uint64_t lo = hi - fr.ack.first_ack_range;
      f[k++] = (uint64_t)fr.ack.largest_ack;
      f[k++] = fr.ack.ack_delay;
      f[k++] = hi;
      f[k++] = lo;
      for (size_t i = 0; i < fr.ack.rangecnt; i++) {
        hi = lo - fr.ack.ranges[i].gap - 2;
        lo = hi - fr.ack.ranges[i].len;
        f[k++] = hi;
        f[k++] = lo;
      }
      if (type == NGTCP2_FRAME_ACK_ECN) {
        f[k++] = fr.ack.ecn.ect0;
        f[k++] = fr.ack.ecn.ect1;
        f[k++] = fr.ack.ecn.ce;
      }
      record(&o, type, f, k, b, bl, 0);
      break;
    }
    case NGTCP2_FRAME_RESET_STREAM:
      f[0] = (uint64_t)fr.reset_stream.stream_id;
      f[1] = fr.reset_stream.app_error_code;
      f[2] = fr.reset_stream.final_size;
      record(&o, type, f, 3, b, bl, 0);
      break;
    case NGTCP2_FRAME_STOP_SENDING:
      f[0] = (uint64_t)fr.stop_sending.stream_id;
      f[1] = fr.stop_sending.app_error_code;
      record(&o, type, f, 2, b, bl, 0);
      break;
    case NGTCP2_FRAME_CRYPTO:
      f[0] = fr.stream.offset;
      b[0] = vec_base(fr.stream.datacnt, fr.stream.data);
      bl[0] = vec_len(fr.stream.datacnt, fr.stream.data);
      record(&o, type, f, 1, b, bl, 1);
      break;
    case NGTCP2_FRAME_NEW_TOKEN:
      b[0] = fr.new_token.token;
      bl[0] = fr.new_token.tokenlen;
      record(&o, type, f, 0, b, bl, 1);
      break;
    case NGTCP2_FRAME_STREAM:
      f[0] = (uint64_t)fr.stream.stream_id;
      f[1] = fr.stream.offset;
      f[2] = fr.stream.fin ? 1 : 0;
      b[0] = vec_base(fr.stream.datacnt, fr.stream.data);
      bl[0] = vec_len(fr.stream.datacnt, fr.stream.data);
      record(&o, type, f, 3, b, bl, 1);
      break;
    case NGTCP2_FRAME_MAX_DATA:
      f[0] = fr.max_data.max_data;
      record(&o, type, f, 1, b, bl, 0);
      break;
    case NGTCP2_FRAME_MAX_STREAM_DATA:
      f[0] = (uint64_t)fr.max_stream_data.stream_id;
      f[1] = fr.max_stream_data.max_stream_data;
      record(&o, type, f, 2, b, bl, 0);
      break;
    case NGTCP2_FRAME_MAX_STREAMS_BIDI:
    case NGTCP2_FRAME_MAX_STREAMS_UNI:
      f[0] = fr.max_streams.max_streams;
      record(&o, type, f, 1, b, bl, 0);
      break;
    case NGTCP2_FRAME_DATA_BLOCKED:
      f[0] = fr.data_blocked.offset;
      record(&o, type, f, 1, b, bl, 0);
      break;
    case NGTCP2_FRAME_STREAM_DATA_BLOCKED:
      f[0] = (uint64_t)fr.stream_data_blocked.stream_id;
      f[1] = fr.stream_data_blocked.offset;
      record(&o, type, f, 2, b, bl, 0);
      break;
    case NGTCP2_FRAME_STREAMS_BLOCKED_BIDI:
    case NGTCP2_FRAME_STREAMS_BLOCKED_UNI:
      f[0] = fr.streams_blocked.max_streams;
      record(&o, type, f, 1, b, bl, 0);
      break;
    case NGTCP2_FRAME_NEW_CONNECTION_ID:
      f[0] = fr.new_connection_id.seq;
      f[1] = fr.new_connection_id.retire_prior_to;
      b[0] = fr.new_connection_id.cid.data;
      bl[0] = fr.new_connection_id.cid.datalen;
      b[1] = fr.new_connection_id.token.data;
      bl[1] = sizeof(fr.new_connection_id.token.data);
      record(&o, type, f, 2, b, bl, 2);
      break;
    case NGTCP2_FRAME_RETIRE_CONNECTION_ID:
      f[0] = fr.retire_connection_id.seq;
      record(&o, type, f, 1, b, bl, 0);
      break;
    case NGTCP2_FRAME_PATH_CHALLENGE:
      b[0] = fr.path_challenge.data.data;
      bl[0] = sizeof(fr.path_challenge.data.data);
      record(&o, type, f, 0, b, bl, 1);
      break;
    case NGTCP2_FRAME_PATH_RESPONSE:
      b[0] = fr.path_response.data.data;
      bl[0] = sizeof(fr.path_response.data.data);
      record(&o, type, f, 0, b, bl, 1);
      break;
    case NGTCP2_FRAME_CONNECTION_CLOSE:
      f[0] = fr.connection_close.error_code;
      f[1] = fr.connection_close.frame_type;
      b[0] = fr.connection_close.reason;
      bl[0] = fr.connection_close.reasonlen;
      record(&o, type, f, 2, b, bl, 1);
      break;
    case NGTCP2_FRAME_CONNECTION_CLOSE_APP:
      f[0] = fr.connection_close.error_code;
      b[0] = fr.connection_close.reason;
      bl[0] = fr.connection_close.reasonlen;
      record(&o, type, f, 1, b, bl, 1);
      break;
    case NGTCP2_FRAME_DATAGRAM:
    case NGTCP2_FRAME_DATAGRAM_LEN:
      b[0] = vec_base(fr.datagram.datacnt, fr.datagram.data);
      bl[0] = vec_len(fr.datagram.datacnt, fr.datagram.data);
      record(&o, NGTCP2_FRAME_DATAGRAM, f, 0, b, bl, 1);
      break;
    default:
      /* a type the shim does not know: recorded bare */
      record(&o, type, f, 0, b, bl, 0);
      break;
    }
    if (o.full) {
      return HDQ_OUT_FULL;
    }
  }
  *outlen = o.len;
  return n;
}

/* Transport parameters as ngtcp2 decodes them, in one record of type 0:
 * fields  present: odcid, iscid, rscid, reset token, preferred address;
 *         max_idle_timeout (ms), max_udp_payload_size, initial_max_data,
 *         ..._bidi_local, ..._bidi_remote, ..._uni, ..._streams_bidi,
 *         ..._streams_uni, ack_delay_exponent, max_ack_delay (ms),
 *         disable_active_migration, active_connection_id_limit
 * blobs   odcid, iscid, rscid, reset token, preferred address's
 *         connection ID and reset token.
 * Returns 0, or ngtcp2's error. */
int hdq_transport_params(const uint8_t *p, size_t len, uint8_t *out,
                         size_t cap, size_t *outlen) {
  out_t o = {out, 0, cap, 0};
  ngtcp2_transport_params tp;
  *outlen = 0;
  int rv = ngtcp2_transport_params_decode(&tp, p, len);
  if (rv != 0) {
    return rv;
  }
  uint64_t f[22];
  size_t k = 0;
  f[k++] = tp.original_dcid_present;
  f[k++] = tp.initial_scid_present;
  f[k++] = tp.retry_scid_present;
  f[k++] = tp.stateless_reset_token_present;
  f[k++] = tp.preferred_addr_present;
  f[k++] = tp.max_idle_timeout / NGTCP2_MILLISECONDS;
  f[k++] = tp.max_udp_payload_size;
  f[k++] = tp.initial_max_data;
  f[k++] = tp.initial_max_stream_data_bidi_local;
  f[k++] = tp.initial_max_stream_data_bidi_remote;
  f[k++] = tp.initial_max_stream_data_uni;
  f[k++] = tp.initial_max_streams_bidi;
  f[k++] = tp.initial_max_streams_uni;
  f[k++] = tp.ack_delay_exponent;
  f[k++] = tp.max_ack_delay / NGTCP2_MILLISECONDS;
  f[k++] = tp.disable_active_migration;
  f[k++] = tp.active_connection_id_limit;
  const uint8_t *b[6] = {tp.original_dcid.data, tp.initial_scid.data,
                         tp.retry_scid.data, tp.stateless_reset_token,
                         tp.preferred_addr.cid.data,
                         tp.preferred_addr.stateless_reset_token};
  size_t bl[6] = {tp.original_dcid_present ? tp.original_dcid.datalen : 0,
                  tp.initial_scid_present ? tp.initial_scid.datalen : 0,
                  tp.retry_scid_present ? tp.retry_scid.datalen : 0,
                  tp.stateless_reset_token_present ? 16 : 0,
                  tp.preferred_addr_present ? tp.preferred_addr.cid.datalen
                                            : 0,
                  tp.preferred_addr_present ? 16 : 0};
  record(&o, 0, f, k, b, bl, 6);
  if (o.full) {
    return HDQ_OUT_FULL;
  }
  *outlen = o.len;
  return 0;
}

/* A packet header as ngtcp2 reads it: long if the first bit is set,
 * else short with the given Destination Connection ID length. One
 * record of ngtcp2's packet type:
 * fields  the header's length (to the packet number), version, flags,
 *         the Length field (long headers)
 * blobs   dcid, scid, token.
 * Returns 0, or ngtcp2's error. */
int hdq_header(const uint8_t *p, size_t len, size_t short_dcidlen,
               uint8_t *out, size_t cap, size_t *outlen) {
  out_t o = {out, 0, cap, 0};
  ngtcp2_pkt_hd hd;
  ngtcp2_ssize nread;
  *outlen = 0;
  if (len == 0) {
    return HDQ_EMPTY;
  }
  if (p[0] & 0x80) {
    nread = ngtcp2_pkt_decode_hd_long(&hd, p, len);
  } else {
    nread = ngtcp2_pkt_decode_hd_short(&hd, p, len, short_dcidlen);
  }
  if (nread < 0) {
    return (int)nread;
  }
  uint64_t f[4] = {(uint64_t)nread, hd.version, hd.flags, hd.len};
  const uint8_t *b[3] = {hd.dcid.data, hd.scid.data,
                         hd.token ? hd.token : (const uint8_t *)""};
  size_t bl[3] = {hd.dcid.datalen, hd.scid.datalen, hd.tokenlen};
  record(&o, hd.type, f, 4, b, bl, 3);
  if (o.full) {
    return HDQ_OUT_FULL;
  }
  *outlen = o.len;
  return 0;
}
