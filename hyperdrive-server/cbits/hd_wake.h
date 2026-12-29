#ifndef HD_WAKE_H
#define HD_WAKE_H

typedef struct { int in, out; } hd_wake;

hd_wake *hd_wake_new(void);
void hd_wake_ring(const hd_wake *w);
void hd_wake_wait(const hd_wake *w, int millis);
void hd_wake_free(hd_wake *w);

#endif
