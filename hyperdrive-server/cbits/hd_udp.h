#ifndef HD_UDP_H
#define HD_UDP_H
#include <stddef.h>
#include <stdint.h>

/* An address is two words of 64 bits, the first octet highest; an IPv4
 * one is mapped into IPv6 (::ffff:a.b.c.d). Results are 0 (or a length)
 * or a negative errno. */

int hd_udp_socket(int v6);
int hd_udp_bind(int fd, uint64_t hi, uint64_t lo, uint16_t port, uint32_t scope);

/* Hyperdrive.Server.UDP's Option, in its order */
enum {
  HD_DUAL_STACK, HD_PACKET_INFO4, HD_PACKET_INFO6, HD_DONT_FRAGMENT4, HD_DONT_FRAGMENT6,
  HD_RECEIVE_BUFFER_FORCED, HD_RECEIVE_BUFFER, HD_SEND_BUFFER_FORCED, HD_SEND_BUFFER, HD_DROP_COUNT,
  HD_AUTO_FLOW_LABEL
};
int hd_udp_set(int fd, int option, int value);
int hd_udp_get(int fd, int option, int *value);

/* what hd_udp_recv fills in */
enum {
  HD_FROM_HI, HD_FROM_LO, HD_FROM_PORT, HD_FROM_SCOPE, HD_TO_HI, HD_TO_LO,
  HD_DROPS,                     /* the kernel's total, or UINT64_MAX: not said */
  HD_REFUSED,                   /* 0, or Refusal's number */
  HD_OUT_WORDS
};
enum { HD_TOO_LONG = 1, HD_CONTROL_CUT, HD_EMPTY, HD_NO_SOURCE_PORT, HD_NO_DESTINATION, HD_NOT_TO_ONE_HOST };

/* `control`: the control buffer's size, 256 at most; `any`: the socket is
 * bound to the wildcard address, so the destination must be told. */
int hd_udp_recv(int fd, uint8_t *buf, size_t len, size_t control, int any, uint64_t *out);

int hd_udp_send(int fd, int v6, int any, uint64_t from_hi, uint64_t from_lo,
                uint64_t to_hi, uint64_t to_lo, uint16_t port, uint32_t scope,
                const uint8_t *buf, size_t len);
#endif
