#ifndef RXSOLVECLOCK_H
#define RXSOLVECLOCK_H
#include <chrono>
// Monotonic wall-clock seconds, read in user space; `clock()` is a system call
// and timing every subject with it dominated large solves (#1745).
static inline double rxSolveClock(void) {
  return std::chrono::duration<double>(
           std::chrono::steady_clock::now().time_since_epoch()).count();
}
#endif // RXSOLVECLOCK_H
