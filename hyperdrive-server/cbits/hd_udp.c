/* The UDP socket under QUIC (docs/quic-design.md, step 6, part 6c): the
 * options' numbers, and recvmsg and sendmsg with their control messages.
 * What is asked of a socket, and what it means if that is refused, is
 * decided in Hyperdrive.Server.UDP.
 *
 * Every call is on a non-blocking socket and is made `unsafe` from
 * Haskell. Only Linux is tested. Elsewhere an option the system does not
 * have is refused with ENOPROTOOPT.
 */
#ifdef __linux__
#define _GNU_SOURCE
#endif
#ifdef __APPLE__
#define __APPLE_USE_RFC_3542
#endif
#include <errno.h>
#include <fcntl.h>
#include <netinet/in.h>
#include <string.h>
#include <sys/socket.h>
#include <unistd.h>
#include "hd_udp.h"

#if defined(__linux__) && !defined(IPV6_AUTOFLOWLABEL)
#define IPV6_AUTOFLOWLABEL 70   /* linux/in6.h's, which glibc's headers leave out */
#endif

static int mapped(uint64_t hi, uint64_t lo) { return hi == 0 && lo >> 32 == 0xffff; }

static void put64(uint8_t *p, uint64_t w) { for (int i = 0; i < 8; i++) p[i] = (uint8_t)(w >> (56 - 8 * i)); }
static uint64_t get64(const uint8_t *p) { uint64_t w = 0; for (int i = 0; i < 8; i++) w = w << 8 | p[i]; return w; }

/* a socket address as a socket of either family takes it */
static socklen_t name_of(struct sockaddr_storage *ss, int v6, uint64_t hi, uint64_t lo, uint16_t port, uint32_t scope) {
  memset(ss, 0, sizeof *ss);
  if (v6) {
    struct sockaddr_in6 *s = (struct sockaddr_in6 *)ss;
    s->sin6_family = AF_INET6;
    s->sin6_port = htons(port);
    s->sin6_scope_id = scope;
    /* sin6_flowinfo stays 0: Linux then sets the flow label itself, from
     * a keyed hash of the addresses and ports (HD_AUTO_FLOW_LABEL) */
    put64(s->sin6_addr.s6_addr, hi);
    put64(s->sin6_addr.s6_addr + 8, lo);
    return sizeof *s;
  } else {
    struct sockaddr_in *s = (struct sockaddr_in *)ss;
    s->sin_family = AF_INET;
    s->sin_port = htons(port);
    s->sin_addr.s_addr = htonl((uint32_t)lo);
    return sizeof *s;
  }
}

int hd_udp_socket(int v6) {
  int family = v6 ? AF_INET6 : AF_INET;
#if defined(SOCK_NONBLOCK) && defined(SOCK_CLOEXEC)
  int fd = socket(family, SOCK_DGRAM | SOCK_NONBLOCK | SOCK_CLOEXEC, 0);
  return fd < 0 ? -errno : fd;
#else
  int fd = socket(family, SOCK_DGRAM, 0);
  if (fd < 0) return -errno;
  if (fcntl(fd, F_SETFL, O_NONBLOCK) < 0 || fcntl(fd, F_SETFD, FD_CLOEXEC) < 0) {
    int e = errno;
    close(fd);
    return -e;
  }
  return fd;
#endif
}

int hd_udp_bind(int fd, uint64_t hi, uint64_t lo, uint16_t port, uint32_t scope) {
  struct sockaddr_storage ss;
  socklen_t n = name_of(&ss, !mapped(hi, lo), hi, lo, port, scope);
  return bind(fd, (struct sockaddr *)&ss, n) < 0 ? -errno : 0;
}

/* an option's level and name; 0 if this system does not have it */
static int numbers(int option, int *level, int *name) {
  switch (option) {
  case HD_DUAL_STACK: *level = IPPROTO_IPV6; *name = IPV6_V6ONLY; return 1;
#ifdef IP_PKTINFO
  case HD_PACKET_INFO4: *level = IPPROTO_IP; *name = IP_PKTINFO; return 1;
#endif
#ifdef IPV6_RECVPKTINFO
  case HD_PACKET_INFO6: *level = IPPROTO_IPV6; *name = IPV6_RECVPKTINFO; return 1;
#endif
#ifdef IP_PMTUDISC_PROBE
  case HD_DONT_FRAGMENT4: *level = IPPROTO_IP; *name = IP_MTU_DISCOVER; return 1;
#endif
#ifdef IPV6_PMTUDISC_PROBE
  case HD_DONT_FRAGMENT6: *level = IPPROTO_IPV6; *name = IPV6_MTU_DISCOVER; return 1;
#endif
#ifdef SO_RCVBUFFORCE
  case HD_RECEIVE_BUFFER_FORCED: *level = SOL_SOCKET; *name = SO_RCVBUFFORCE; return 1;
  case HD_SEND_BUFFER_FORCED: *level = SOL_SOCKET; *name = SO_SNDBUFFORCE; return 1;
#endif
  case HD_RECEIVE_BUFFER: *level = SOL_SOCKET; *name = SO_RCVBUF; return 1;
  case HD_SEND_BUFFER: *level = SOL_SOCKET; *name = SO_SNDBUF; return 1;
#ifdef SO_RXQ_OVFL
  case HD_DROP_COUNT: *level = SOL_SOCKET; *name = SO_RXQ_OVFL; return 1;
#endif
#ifdef IPV6_AUTOFLOWLABEL
  case HD_AUTO_FLOW_LABEL: *level = IPPROTO_IPV6; *name = IPV6_AUTOFLOWLABEL; return 1;
#endif
  default: return 0;
  }
}

/* The options that are on or off take 1 or 0; what "on" is to the system
 * is decided here. */
int hd_udp_set(int fd, int option, int value) {
  int level, name;
  if (!numbers(option, &level, &name)) return -ENOPROTOOPT;
  if (option == HD_DUAL_STACK) value = !value;   /* IPV6_V6ONLY */
  /* PROBE: the don't-fragment bit is set, and what an ICMP message says
   * of the path is not believed, as anyone can send one */
#ifdef IP_PMTUDISC_PROBE
  if (option == HD_DONT_FRAGMENT4) value = value ? IP_PMTUDISC_PROBE : IP_PMTUDISC_DONT;
#endif
#ifdef IPV6_PMTUDISC_PROBE
  if (option == HD_DONT_FRAGMENT6) value = value ? IPV6_PMTUDISC_PROBE : IPV6_PMTUDISC_DONT;
#endif
  return setsockopt(fd, level, name, &value, sizeof value) < 0 ? -errno : 0;
}

int hd_udp_get(int fd, int option, int *value) {
  int level, name;
  socklen_t n = sizeof *value;
  if (!numbers(option, &level, &name)) return -ENOPROTOOPT;
  if (getsockopt(fd, level, name, value, &n) < 0) return -errno;
  if (option == HD_DUAL_STACK) *value = !*value;
#ifdef IP_PMTUDISC_PROBE
  if (option == HD_DONT_FRAGMENT4) *value = *value == IP_PMTUDISC_PROBE;
#endif
#ifdef IPV6_PMTUDISC_PROBE
  if (option == HD_DONT_FRAGMENT6) *value = *value == IPV6_PMTUDISC_PROBE;
#endif
#ifdef __linux__
  /* Linux keeps and reports twice what was asked, for its own
   * bookkeeping (socket(7)) */
  if (option == HD_RECEIVE_BUFFER || option == HD_SEND_BUFFER) *value /= 2;
#endif
  return 0;
}

int hd_udp_recv(int fd, uint8_t *buf, size_t len, size_t control, int any, uint64_t *out) {
  struct sockaddr_storage ss;
  union { struct cmsghdr align; uint8_t octets[256]; } c;
  struct iovec iov = { buf, len };
  struct msghdr m;
  struct cmsghdr *h;
  ssize_t n;
  int from4, told = 0, to_one = 1;

  memset(&ss, 0, sizeof ss);
  memset(&m, 0, sizeof m);
  m.msg_iov = &iov;
  m.msg_iovlen = 1;
  do {
    m.msg_name = &ss;
    m.msg_namelen = sizeof ss;
    m.msg_control = c.octets;
    m.msg_controllen = control < sizeof c.octets ? control : sizeof c.octets;
    n = recvmsg(fd, &m, 0);
  } while (n < 0 && errno == EINTR);
  if (n < 0) return -errno;

  if (ss.ss_family == AF_INET6) {
    const struct sockaddr_in6 *s = (const struct sockaddr_in6 *)&ss;
    out[HD_FROM_HI] = get64(s->sin6_addr.s6_addr);
    out[HD_FROM_LO] = get64(s->sin6_addr.s6_addr + 8);
    out[HD_FROM_PORT] = ntohs(s->sin6_port);
    out[HD_FROM_SCOPE] = s->sin6_scope_id;
  } else {
    const struct sockaddr_in *s = (const struct sockaddr_in *)&ss;
    out[HD_FROM_HI] = 0;
    out[HD_FROM_LO] = (uint64_t)0xffff << 32 | ntohl(s->sin_addr.s_addr);
    out[HD_FROM_PORT] = ntohs(s->sin_port);
    out[HD_FROM_SCOPE] = 0;
  }
  from4 = mapped(out[HD_FROM_HI], out[HD_FROM_LO]);
  out[HD_TO_HI] = out[HD_TO_LO] = 0;
  out[HD_DROPS] = UINT64_MAX;

  /* An IPv4 datagram on a dual-stack socket brings both families' packet
   * information. Only its own tells a broadcast. */
  for (h = CMSG_FIRSTHDR(&m); h != NULL; h = CMSG_NXTHDR(&m, h)) {
#ifdef IP_PKTINFO
    if (from4 && h->cmsg_level == IPPROTO_IP && h->cmsg_type == IP_PKTINFO
        && h->cmsg_len >= CMSG_LEN(sizeof(struct in_pktinfo))) {
      struct in_pktinfo p;
      memcpy(&p, CMSG_DATA(h), sizeof p);
      out[HD_TO_LO] = (uint64_t)0xffff << 32 | ntohl(p.ipi_addr.s_addr);
      /* the address to answer from differs from the one written to:
       * broadcast or multicast */
      to_one = p.ipi_spec_dst.s_addr == p.ipi_addr.s_addr;
      told = 1;
    }
#endif
#ifdef IPV6_PKTINFO
    if (!from4 && h->cmsg_level == IPPROTO_IPV6 && h->cmsg_type == IPV6_PKTINFO
        && h->cmsg_len >= CMSG_LEN(sizeof(struct in6_pktinfo))) {
      struct in6_pktinfo p;
      memcpy(&p, CMSG_DATA(h), sizeof p);
      out[HD_TO_HI] = get64(p.ipi6_addr.s6_addr);
      out[HD_TO_LO] = get64(p.ipi6_addr.s6_addr + 8);
      to_one = p.ipi6_addr.s6_addr[0] != 0xff;
      told = 1;
    }
#endif
#ifdef SO_RXQ_OVFL
    if (h->cmsg_level == SOL_SOCKET && h->cmsg_type == SO_RXQ_OVFL && h->cmsg_len >= CMSG_LEN(sizeof(uint32_t))) {
      uint32_t drops;
      memcpy(&drops, CMSG_DATA(h), sizeof drops);
      out[HD_DROPS] = drops;
    }
#endif
  }

  out[HD_REFUSED] =
    m.msg_flags & MSG_TRUNC ? HD_TOO_LONG :
    m.msg_flags & MSG_CTRUNC ? HD_CONTROL_CUT :
    n == 0 ? HD_EMPTY :
    out[HD_FROM_PORT] == 0 ? HD_NO_SOURCE_PORT :
    any && !told ? HD_NO_DESTINATION :
    any && !to_one ? HD_NOT_TO_ONE_HOST : 0;
  return (int)n;
}

int hd_udp_send(int fd, int v6, int any, uint64_t from_hi, uint64_t from_lo,
                uint64_t to_hi, uint64_t to_lo, uint16_t port, uint32_t scope,
                const uint8_t *buf, size_t len) {
  struct sockaddr_storage ss;
  union { struct cmsghdr align; uint8_t octets[64]; } c;
  struct iovec iov = { (void *)buf, len };
  struct msghdr m;
  int to4 = mapped(to_hi, to_lo);
  ssize_t n;

  memset(&m, 0, sizeof m);
  m.msg_name = &ss;
  /* an IPv6 address on an IPv4 socket is left to the kernel to refuse */
  m.msg_namelen = name_of(&ss, v6 || !to4, to_hi, to_lo, port, scope);
  m.msg_iov = &iov;
  m.msg_iovlen = 1;
  if (any) {
    struct cmsghdr *h = &c.align;
    memset(&c, 0, sizeof c);
    m.msg_control = c.octets;
    /* the interface stays 0: routing chooses it. An index given back
     * would send into silence once it is stale. */
#ifdef IP_PKTINFO
    if (to4) {
      struct in_pktinfo p;
      memset(&p, 0, sizeof p);
      p.ipi_spec_dst.s_addr = htonl((uint32_t)from_lo);
      h->cmsg_level = IPPROTO_IP;
      h->cmsg_type = IP_PKTINFO;
      h->cmsg_len = CMSG_LEN(sizeof p);
      memcpy(CMSG_DATA(h), &p, sizeof p);
      m.msg_controllen = CMSG_SPACE(sizeof p);
    }
#endif
#ifdef IPV6_PKTINFO
    if (!to4) {
      struct in6_pktinfo p;
      memset(&p, 0, sizeof p);
      put64(p.ipi6_addr.s6_addr, from_hi);
      put64(p.ipi6_addr.s6_addr + 8, from_lo);
      h->cmsg_level = IPPROTO_IPV6;
      h->cmsg_type = IPV6_PKTINFO;
      h->cmsg_len = CMSG_LEN(sizeof p);
      memcpy(CMSG_DATA(h), &p, sizeof p);
      m.msg_controllen = CMSG_SPACE(sizeof p);
    }
#endif
  }
  do n = sendmsg(fd, &m, 0); while (n < 0 && errno == EINTR);
  return n < 0 ? -errno : 0;
}
