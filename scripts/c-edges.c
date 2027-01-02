/* The C of hyperdrive-tls and hyperdrive-server at the edges of its
 * buffers: every call with sizes drawn at random, right and wrong ones,
 * on a buffer that begins or ends at a page which cannot be touched. The
 * Haskell tests give these functions memory of GHC's own, where a step
 * past the end is not noticed, by AddressSanitizer either; and what
 * AWS-LC's assembly touches it never sees. scripts/sanitize-c builds this
 * with the sanitizers and runs it.
 *
 *   c-edges DIR [ROUNDS [SEED]]     DIR has ec.pem and ec.key
 */
#include <errno.h>
#include <netinet/in.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/socket.h>
#include <time.h>
#include <unistd.h>
#include "hd_quic.h"
#include "hd_tls.h"
#include "hd_udp.h"
#include "hd_wake.h"

#define LEN(a) (sizeof (a) / sizeof (a)[0])
#define CHECK(ok) do { if (!(ok)) { \
  fprintf(stderr, "%s:%d: not so: %s (seed %llu)\n", __FILE__, __LINE__, #ok, (unsigned long long)seed); abort(); } } while (0)

static uint64_t seed, state;

/* splitmix64 */
static uint64_t draw(void) {
  uint64_t z = state += 0x9e3779b97f4a7c15u;
  z = (z ^ z >> 30) * 0xbf58476d1ce4e5b9u;
  z = (z ^ z >> 27) * 0x94d049bb133111ebu;
  return z ^ z >> 31;
}
static size_t below(size_t n) { return (size_t)(draw() % n); }
static size_t pick(const size_t *xs, size_t n) { return xs[below(n)]; }

/* ---- buffers with an edge ------------------------------------------- */

struct edged { uint8_t *at, *base; size_t len, mapped; };

static struct edged edged(size_t len, int at_end) {
  size_t page = (size_t)sysconf(_SC_PAGESIZE), room = (len + page - 1) / page * page;
  struct edged e = { NULL, NULL, len, room + 2 * page };
  e.base = mmap(NULL, e.mapped, PROT_NONE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  CHECK(e.base != MAP_FAILED);
  if (room) CHECK(mprotect(e.base + page, room, PROT_READ | PROT_WRITE) == 0);
  e.at = e.base + page + (at_end ? room - len : 0);
  return e;
}
static struct edged buffer(size_t len) {
  struct edged e = edged(len, below(4) != 0);
  for (size_t i = 0; i < len; i++) e.at[i] = (uint8_t)draw();
  return e;
}
static struct edged holding(const void *p, size_t len) {
  struct edged e = edged(len, 1);
  if (len) memcpy(e.at, p, len);
  return e;
}
static void drop(struct edged e) { CHECK(munmap(e.base, e.mapped) == 0); }

/* ---- hd_quic.c ------------------------------------------------------ */

static size_t length(void) {
  static const size_t likely[] = { 0, 1, 4, 15, 16, 17, 19, 20, 21, 24, 36, 100, 1200, 1452, 1472, 2048 };
  return below(3) ? pick(likely, LEN(likely)) : below(1500);
}

static void packets(void) {
  int suite = (int)below(3);
  size_t right = suite == SUITE_AES256 ? 48 : 32, secret_len = below(8) ? right : below(65);
  struct edged secret = buffer(secret_len);
  hd_quic_keys *k = hd_quic_keys_new(suite, secret.at, secret_len);
  CHECK((k != NULL) == (secret_len == right));
  drop(secret);
  if (!k) return;
  if (below(4) == 0) {
    hd_quic_keys *n = hd_quic_keys_next(k);
    CHECK(n);
    hd_quic_keys_free(k);
    k = n;
  }
  uint64_t pn = below(2) ? below(1000) : draw();

  { /* sealed, protected; the mask; opened, whole and altered */
    size_t hdr = below(3) ? below(60) : length(), payload = length(),
           cap = below(2) ? length() : hdr + payload + 13 + below(6);   /* 16 is just enough */
    struct edged b = buffer(cap);
    int fits = hdr <= cap && payload <= cap - hdr && cap - hdr - payload >= 16;
    long sealed = hd_quic_seal(k, pn, b.at, hdr, payload, cap);
    CHECK(sealed == (fits ? (long)payload + 16 : -1));
    if (fits) {
      size_t len = hdr + (size_t)sealed;
      struct edged p = holding(b.at, len);
      int altered = below(3) == 0;
      if (altered) p.at[below(len)] ^= (uint8_t)(1 + below(255));
      CHECK(hd_quic_open(k, pn, p.at, hdr, len) == (altered ? -1 : (long)payload));
      drop(p);
    }
    drop(b);
  }
  { /* sizes that nothing vouches for */
    size_t at = length(), len = below(2) ? length() : at + 13 + below(10);   /* 16 and 20 are just enough */
    struct edged b = buffer(len), mask = buffer(5);
    CHECK(hd_quic_open(k, pn, b.at, at, len) == -1);
    CHECK(hd_quic_hp_mask(k, b.at, len, at, mask.at) == (at <= len && len - at >= 16 ? 0 : -1));
    CHECK(hd_quic_protect_header(k, b.at, len, at) == (len > 0 && at <= len && len - at >= 20 ? 0 : -1));
    CHECK(hd_quic_hp_mask(k, b.at, len, SIZE_MAX - below(20), mask.at) == -1);
    CHECK(hd_quic_protect_header(k, b.at, len, SIZE_MAX - below(20)) == -1);
    CHECK(hd_quic_seal(k, pn, b.at, below(len + 1), SIZE_MAX - below(20), len) == -1);
    drop(b); drop(mask);
  }
  hd_quic_keys_free(k);

  size_t dcid_len = below(21), key_len = below(200), len = length();
  struct edged dcid = buffer(dcid_len), client = buffer(32), server = buffer(32), tag = buffer(16),
               key = buffer(key_len), data = buffer(len), mac = buffer(32);
  CHECK(hd_quic_initial_secrets(dcid.at, dcid_len, client.at, server.at) == 0);
  CHECK(hd_quic_retry_tag(data.at, len, tag.at) == 0);
  CHECK(hd_quic_hmac_sha256(key.at, key_len, data.at, len, mac.at) == 0);
  drop(dcid); drop(client); drop(server); drop(tag); drop(key); drop(data); drop(mac);
}

/* ---- hd_tls.c ------------------------------------------------------- */

static struct edged chain, private_key;
static hd_tls_config *configs[2][2];   /* server; quic */

static struct edged file(const char *dir, const char *name) {
  char path[4096];
  static uint8_t octets[65536];
  snprintf(path, sizeof path, "%s/%s", dir, name);
  FILE *f = fopen(path, "rb");
  if (!f) { perror(path); exit(2); }
  size_t n = fread(octets, 1, sizeof octets, f);
  fclose(f);
  return holding(octets, n);
}

static void configure(void) {
  static const uint8_t alpn[] = "\x02h3\x02h2";
  for (int server = 0; server < 2; server++) for (int quic = 0; quic < 2; quic++) {
    size_t cap = 1 + below(300);
    struct edged err = buffer(cap), wire = holding(alpn, 6);
    hd_tls_config *c = hd_tls_config_new(server, quic, (char *)err.at, cap);
    if (quic) hd_tls_config_set_key_log(c);
    CHECK(c);
    if (server) {
      struct edged part = holding(chain.at, below(chain.len - 30));
      CHECK(hd_tls_config_set_cert(c, part.at, part.len, private_key.at, private_key.len, (char *)err.at, cap) == -1);
      CHECK(memchr(err.at, 0, cap));
      drop(part);
      part = holding(private_key.at, below(private_key.len - 30));
      CHECK(hd_tls_config_set_cert(c, chain.at, chain.len, part.at, part.len, (char *)err.at, cap) == -1);
      drop(part);
      /* the same certificate many times: a flight that outgrows the first buffer */
      part = edged(chain.len * 20, 1);
      for (int i = 0; i < 20; i++) memcpy(part.at + (size_t)i * chain.len, chain.at, chain.len);
      CHECK(hd_tls_config_set_cert(c, part.at, part.len, private_key.at, private_key.len, (char *)err.at, cap) == 0);
      drop(part);
    }
    CHECK(hd_tls_config_set_groups(c, "no such group", (char *)err.at, cap) == -1 && memchr(err.at, 0, cap));
    CHECK(hd_tls_config_set_alpn(c, wire.at, 6) == 0);
    struct edged long_list = buffer(257 + below(100));
    CHECK(hd_tls_config_set_alpn(c, long_list.at, long_list.len) == -1);
    drop(long_list); drop(err); drop(wire);
    configs[server][quic] = c;
  }
}

/* what one has for the other, in pieces, altered or not */
static void ciphertext(hd_tls *from, hd_tls *to, int hostile) {
  long waiting = hd_tls_pending_out(from);
  while (waiting > 0) {
    size_t cap = 1 + below(below(2) ? 20000 : 40);
    struct edged b = buffer(cap);
    long n = hd_tls_drain(from, b.at, cap);
    CHECK(n > 0 && (size_t)n <= cap);
    struct edged in = holding(b.at, (size_t)n);
    if (hostile && below(3) == 0) in.at[below((size_t)n)] ^= (uint8_t)(1 + below(255));
    (void)hd_tls_feed(to, in.at, in.len);
    drop(in); drop(b);
    waiting = hd_tls_pending_out(from);
  }
}

static void over_tcp(void) {
  int hostile = below(3) == 0;
  hd_tls *c = hd_tls_new(configs[0][0], "localhost", 100000), *s = hd_tls_new(configs[1][0], NULL, 100000);
  CHECK(c && s);
  int a = HD_WANT_READ, b = HD_WANT_READ;
  for (int i = 0; i < 6; i++) {
    if (a == HD_WANT_READ) a = hd_tls_handshake(c);
    ciphertext(c, s, hostile);
    if (b == HD_WANT_READ) b = hd_tls_handshake(s);
    ciphertext(s, c, hostile);
  }
  CHECK(hostile || (a == HD_DONE && b == HD_DONE));
  CHECK(strlen(hd_tls_error(c)) < 256 && strlen(hd_tls_error(s)) < 256);
  if (a == HD_DONE && b == HD_DONE) {
    static const size_t sizes[] = { 0, 1, 9, 100, 5000, 16383, 16384, 16385, 40000 };
    enum { PIECES = 5 };
    struct edged pieces[PIECES];
    size_t total = 0, n = 1 + below(PIECES);
    struct edged at = edged(n * sizeof(uint8_t *), 1), lens = edged(n * sizeof(size_t), 1);
    for (size_t i = 0; i < n; i++) {
      pieces[i] = buffer(pick(sizes, LEN(sizes)));
      ((const uint8_t **)at.at)[i] = pieces[i].at;
      ((size_t *)lens.at)[i] = pieces[i].len;
      total += pieces[i].len;
    }
    if (n == 1 && total > 0 && below(2))
      CHECK(hd_tls_write(s, pieces[0].at, total) == (long)total);
    else
      CHECK(hd_tls_writev(s, (const uint8_t *const *)at.at, (const size_t *)lens.at, (int)n) == (long)total);
    /* each piece as it was, though read in others */
    size_t piece = 0, in_piece = 0, got = 0;
    long r = 0;
    for (;;) {
      size_t cap = 1 + below(20000);
      struct edged out = buffer(cap), some = buffer(1 + below(20000));
      long k = hd_tls_drain(s, some.at, some.len);
      if (k > 0) {
        if (hostile && below(10) == 0) some.at[below((size_t)k)] ^= 1;
        (void)hd_tls_feed(c, some.at, (size_t)k);
      }
      while ((r = hd_tls_read(c, out.at, cap)) > 0) {
        CHECK((size_t)r <= cap);
        for (long i = 0; i < r; i++) {
          while (in_piece == pieces[piece].len) { piece++; in_piece = 0; CHECK(piece < n); }
          CHECK(out.at[i] == pieces[piece].at[in_piece++]);
        }
        got += (size_t)r;
      }
      drop(out); drop(some);
      if (r < 0 || k == 0) break;
    }
    CHECK(hostile ? got <= total : got == total);
    for (size_t i = 0; i < n; i++) drop(pieces[i]);
    drop(at); drop(lens);
    (void)hd_tls_shutdown(s);
  }
  { /* more than it is to hold */
    struct edged much = buffer(100001);
    CHECK(hd_tls_feed(s, much.at, much.len) == HD_ERROR);
    drop(much);
  }
  hd_tls_free(c); hd_tls_free(s);
}

static void keys_of(hd_tls *t, int *taken) {
  int level, write;
  void *k;
  while (hd_tls_quic_take_keys(t, &level, &write, &k) == 1) {
    CHECK(level >= 1 && level <= 2 && write >= 0 && write <= 1);
    hd_quic_keys_free(k);
    ++*taken;
  }
  CHECK(hd_tls_quic_taken_wiped(t));
  size_t lines = hd_tls_key_log_pending(t);
  if (lines) {
    struct edged small = buffer(below(lines)), all = buffer(lines + below(3));
    CHECK(hd_tls_key_log_take(t, small.at, small.len) == HD_ERROR && hd_tls_key_log_pending(t) == lines);
    if (below(4)) {   /* or left, for the next or for the session's end */
      CHECK(hd_tls_key_log_take(t, all.at, all.len) == (long)lines && all.at[lines - 1] == '\n');
      CHECK(hd_tls_key_log_pending(t) == 0 && hd_tls_key_log_take(t, small.at, 0) == 0 && hd_tls_key_log_wiped(t));
    }
    drop(small); drop(all);
  }
}

static void crypto(hd_tls *from, hd_tls *to, int hostile) {
  size_t n;
  while ((n = hd_tls_quic_pending(from)) > 0) {
    int level = -1;
    struct edged small = buffer(n - 1), b = buffer(n);
    CHECK(hd_tls_quic_take(from, &level, small.at, small.len) == HD_ERROR);
    CHECK(hd_tls_quic_take(from, &level, b.at, n) == (long)n && level >= 0 && level <= 2);
    if (hostile && below(2)) b.at[below(n)] ^= (uint8_t)(1 + below(255));
    for (size_t done = 0; done < n; ) {
      size_t k = 1 + below(n - done);
      struct edged part = holding(b.at + done, k);
      int as = hostile && below(10) == 0 ? (int)below(5) - 1 : level;
      (void)hd_tls_quic_provide(to, as, part.at, k);
      if (below(2)) (void)hd_tls_handshake(to);
      drop(part);
      done += k;
    }
    (void)hd_tls_handshake(to);   /* the next level's are taken only once these are read */
    drop(small); drop(b);
  }
}

static void over_quic(void) {
  int hostile = below(3) == 0, a = HD_WANT_READ, b = HD_WANT_READ, of_c = 0, of_s = 0;
  hd_tls *c = hd_tls_new(configs[0][1], "localhost", 0), *s = hd_tls_new(configs[1][1], NULL, 0);
  CHECK(c && s);
  struct edged pc = buffer(1 + below(300)), ps = buffer(1 + below(300));   /* AWS-LC takes none for not set */
  CHECK(hd_tls_quic_set_transport_params(c, pc.at, pc.len) == 0 && hd_tls_quic_set_transport_params(s, ps.at, ps.len) == 0);
  for (int i = 0; i < 6; i++) {
    if (a == HD_WANT_READ) a = hd_tls_handshake(c);
    crypto(c, s, hostile);
    if (b == HD_WANT_READ) b = hd_tls_handshake(s);
    crypto(s, c, hostile);
    keys_of(c, &of_c);
    if (below(4)) keys_of(s, &of_s);   /* or some are never taken */
  }
  CHECK(hostile || (a == HD_DONE && b == HD_DONE && of_c == 4));
  if (!hostile) {
    size_t n = 0;
    const uint8_t *p = hd_tls_quic_peer_transport_params(s, &n);
    CHECK(n == pc.len && memcmp(p, pc.at, n) == 0);
  }
  if (a == HD_DONE) {
    struct edged junk = buffer(1 + below(200));
    (void)hd_tls_quic_provide(c, 2, junk.at, junk.len);
    (void)hd_tls_quic_post_handshake(c);
    drop(junk);
  }
  drop(pc); drop(ps);
  hd_tls_free(c); hd_tls_free(s);
}

/* ---- hd_udp.c ------------------------------------------------------- */

#define MAPPED(a) ((uint64_t)0xffff << 32 | (a))
#define LOOPBACK4 MAPPED(0x7f000001u)

static int have6 = 1;   /* a machine may be without */

static uint16_t port_of(int fd) {
  struct sockaddr_storage ss;
  socklen_t n = sizeof ss;
  CHECK(getsockname(fd, (struct sockaddr *)&ss, &n) == 0);
  return ntohs(ss.ss_family == AF_INET6 ? ((struct sockaddr_in6 *)&ss)->sin6_port : ((struct sockaddr_in *)&ss)->sin_port);
}

static int opened(int v6, int any) {
  int fd = hd_udp_socket(v6), size = 0;
  CHECK(fd >= 0);
  if (v6) CHECK(hd_udp_set(fd, HD_DUAL_STACK, 1) == 0 && hd_udp_set(fd, HD_PACKET_INFO6, 1) == 0);
  CHECK(hd_udp_set(fd, HD_PACKET_INFO4, 1) == 0 && hd_udp_set(fd, HD_DROP_COUNT, 1) == 0);
  CHECK(hd_udp_set(fd, 1000, 1) == -ENOPROTOOPT && hd_udp_get(fd, -1, &size) == -ENOPROTOOPT);
  CHECK(hd_udp_get(fd, HD_RECEIVE_BUFFER, &size) == 0 && size > 0);
  CHECK(hd_udp_bind(fd, 0, any ? (v6 ? 0 : MAPPED(0)) : v6 ? 1 : LOOPBACK4, 0, 0) == 0);
  return fd;
}

static void datagrams(void) {
  int v6 = have6 && below(2), any = below(4) != 0;
  /* the one written to over IPv4 if it can be, or IPv6 */
  int to4 = !v6 || (any && below(2));
  uint64_t lo = to4 ? LOOPBACK4 : 1;
  int here = opened(v6, any), there = opened(!to4, 1);
  uint16_t port = port_of(here);
  for (int i = 0; i < 8; i++) {
    static const size_t controls[] = { 0, 1, 15, 16, 17, 24, 40, 64, 96, 255, 256, 1000 };
    size_t len = length(), cap = below(2) ? 2048 : length(), control = below(3) ? 256 : pick(controls, LEN(controls));
    struct edged sent = buffer(len), got = buffer(cap), words = edged(HD_OUT_WORDS * sizeof(uint64_t), 1);
    uint64_t *out = (uint64_t *)words.at;
    CHECK(hd_udp_send(there, !to4, 1, 0, lo, 0, lo, port, 0, sent.at, len) == 0);
    int n = hd_udp_recv(here, got.at, cap, control, any, out);
    CHECK(n == (int)(len < cap ? len : cap) && memcmp(got.at, sent.at, (size_t)n) == 0);
    CHECK(out[HD_FROM_HI] == 0 && out[HD_FROM_LO] == lo && out[HD_FROM_PORT] == port_of(there));
    if (control >= 256) {
      CHECK(out[HD_REFUSED] == (len > cap ? HD_TOO_LONG : len == 0 ? HD_EMPTY : 0));
      CHECK(out[HD_TO_HI] == 0 && out[HD_TO_LO] == lo);
    } else if (control <= 24 && any) CHECK(out[HD_REFUSED] != 0);
    CHECK(hd_udp_recv(here, got.at, cap, control, any, out) == -EAGAIN);
    /* and an answer, from the address written to */
    if (len) {
      CHECK(hd_udp_send(here, v6, any, 0, lo, 0, lo, port_of(there), 0, sent.at, len) == 0);
      struct edged back = buffer(2048);
      CHECK(hd_udp_recv(there, back.at, 2048, 256, 1, out) == (int)len && out[HD_FROM_LO] == lo && out[HD_FROM_PORT] == port);
      drop(back);
    }
    /* any address at all; the system may refuse it */
    if (below(4) == 0)
      (void)hd_udp_send(here, v6, any, draw(), draw(), 0, LOOPBACK4, 9, (uint32_t)draw(), sent.at, len);
    drop(sent); drop(got); drop(words);
  }
  close(here); close(there);
}

/* ---- hd_wake.c ------------------------------------------------------ */

static void wakes(void) {
  hd_wake *w = hd_wake_new();
  CHECK(w);
  hd_wake_wait(w, 1);
  /* more than the pipe holds */
  static const size_t rings[] = { 1, 255, 256, 257, 70000 };
  size_t n = pick(rings, LEN(rings));
  for (size_t i = 0; i < n; i++) hd_wake_ring(w);
  hd_wake_wait(w, -1);
  struct timespec a, b;
  clock_gettime(CLOCK_MONOTONIC, &a);
  hd_wake_wait(w, 20);   /* all of it was taken */
  clock_gettime(CLOCK_MONOTONIC, &b);
  CHECK((b.tv_sec - a.tv_sec) * 1000 + (b.tv_nsec - a.tv_nsec) / 1000000 >= 19);
  hd_wake_free(w);
}

int main(int argc, char **argv) {
  if (argc < 2) { fprintf(stderr, "c-edges DIR [ROUNDS [SEED]]\n"); return 2; }
  long rounds = argc > 2 ? atol(argv[2]) : 2000;
  seed = argc > 3 ? strtoull(argv[3], NULL, 0) : (uint64_t)time(NULL);
  state = seed;
  printf("seed %llu, %ld rounds\n", (unsigned long long)seed, rounds);
  fflush(stdout);
  int probe = hd_udp_socket(1);
  if (probe < 0 || hd_udp_bind(probe, 0, 1, 0, 0) < 0) { have6 = 0; printf("no IPv6 here: IPv4 alone\n"); }
  if (probe >= 0) close(probe);
  chain = file(argv[1], "ec.pem");
  private_key = file(argv[1], "ec.key");
  configure();
  for (long i = 0; i < rounds; i++) {
    packets();
    datagrams();
    if (i % 4 == 0) { over_tcp(); over_quic(); }
    if (i % 100 == 0) wakes();
  }
  for (int i = 0; i < 4; i++) hd_tls_config_free(configs[i / 2][i % 2]);
  drop(chain); drop(private_key);
  printf("c-edges: all as it should be\n");
  return 0;
}
