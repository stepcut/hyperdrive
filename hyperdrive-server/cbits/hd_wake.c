/* A thread's sleep that another can end: a pipe, and poll. What it is for
 * is said in Hyperdrive.Server.TimerQueue. hd_wake_wait blocks, so it is
 * called `safe` from Haskell; the others do not.
 */
#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <stdlib.h>
#include <time.h>
#include <unistd.h>
#include "hd_wake.h"

/* NULL, and errno, if there is none to be had */
hd_wake *hd_wake_new(void) {
  int fds[2];
  hd_wake *w = malloc(sizeof *w);
  if (!w) return NULL;
  if (pipe(fds) < 0) {
    int e = errno;
    free(w);
    errno = e;
    return NULL;
  }
  w->in = fds[0];
  w->out = fds[1];
  for (int i = 0; i < 2; i++) {
    int flags = fcntl(fds[i], F_GETFL);
    if (flags < 0 || fcntl(fds[i], F_SETFL, flags | O_NONBLOCK) < 0 || fcntl(fds[i], F_SETFD, FD_CLOEXEC) < 0) {
      int e = errno;
      hd_wake_free(w);
      errno = e;
      return NULL;
    }
  }
  return w;
}

/* a full pipe wakes as well as one more octet would */
void hd_wake_ring(const hd_wake *w) {
  char c = 0;
  while (write(w->out, &c, 1) < 0 && errno == EINTR) { }
}

/* until it is rung, or so many milliseconds have passed; -1 is for ever.
 * An interrupted wait ends early, as a ring does. What was rung is taken.
 * poll fails otherwise only if the kernel has no memory: then a
 * millisecond's sleep, so that the caller does not try without a pause. */
void hd_wake_wait(const hd_wake *w, int millis) {
  struct pollfd p = { .fd = w->in, .events = POLLIN };
  char buf[256];
  int n = poll(&p, 1, millis);
  if (n < 0 && errno != EINTR) nanosleep(&(struct timespec){ .tv_nsec = 1000000 }, NULL);
  if (n > 0) while (read(w->in, buf, sizeof buf) == (ssize_t)sizeof buf) { }
}

void hd_wake_free(hd_wake *w) {
  close(w->in);
  close(w->out);
  free(w);
}
