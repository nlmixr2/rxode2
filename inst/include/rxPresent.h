// The value of an optional input (present(x) in the model) nothing supplies: an
// NA with its own payload, so is.na(x) is true and present(x) can tell it from
// an NA in the data.  R only checks the low word (1954) of an NA.
#ifndef __RXPRESENT_H__
#define __RXPRESENT_H__

#include <stdint.h>
#include <string.h>

#define RX_ABSENT_BITS UINT64_C(0x7FF85258000007A2)

static inline double rxAbsentValue(void) {
  uint64_t bits = RX_ABSENT_BITS;
  double ret;
  memcpy(&ret, &bits, sizeof(double));
  return ret;
}

static inline double _rxPresent(double x) {
  uint64_t bits;
  memcpy(&bits, &x, sizeof(double));
  return bits == RX_ABSENT_BITS ? 0.0 : 1.0;
}

#endif // __RXPRESENT_H__
