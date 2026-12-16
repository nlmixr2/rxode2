// A thread's own object of a type with a destructor (a std::vector, a struct holding
// one): declare it with RX_TLS_OBJ(storage, T, name) instead of `thread_local T name`.
//
// MinGW's emulated TLS can free a thread_local object's storage before the object's
// destructor runs (GCC bug 80816), so an OpenMP worker that exits (the team shrinks
// when a solve asks for fewer threads) crashed in the destructor of one of them.  On
// Windows the object therefore lives on the heap, `name` is a thread_local reference
// to it (a reference has no destructor), and a pthread key deletes the thread's objects
// when it exits: the key's destructor gets its list as an argument and reads no TLS.  A
// destructor of T must not read thread_local variables either.  Elsewhere the macro is
// the plain thread_local declaration.
#ifndef RXODE2_RXTLS_H
#define RXODE2_RXTLS_H

#ifdef _WIN32
#include <pthread.h>
#include <utility>
#include <vector>

typedef std::vector<std::pair<void *, void (*)(void *)> > rxTlsList;

inline void rxTlsFreeList(void *v) {
  rxTlsList *l = static_cast<rxTlsList *>(v);
  for (size_t i = l->size(); i-- > 0;) (*l)[i].second((*l)[i].first);
  delete l;
}
// the process-wide key (an inline function's static is one object across translation units)
inline pthread_key_t *rxTlsKey(void) {
  static pthread_key_t key;
  static bool ok = (pthread_key_create(&key, rxTlsFreeList) == 0);
  return ok ? &key : NULL;
}
template <class T>
inline void rxTlsDelete(void *p) {
  delete static_cast<T *>(p);
}
// a new T for this thread, deleted when the thread exits
template <class T>
inline T &rxTlsNew(void) {
  T *p = new T();
  pthread_key_t *key = rxTlsKey();
  if (key != NULL) {
    rxTlsList *l = static_cast<rxTlsList *>(pthread_getspecific(*key));
    if (l == NULL) {
      l = new rxTlsList();
      pthread_setspecific(*key, l);
    }
    l->push_back(std::make_pair(static_cast<void *>(p), &rxTlsDelete<T>));
  }
  return *p;
}
// at unload: a thread exiting later must not call into the unloaded library (its
// objects are left allocated)
inline void rxTlsUnload(void) {
  pthread_key_t *key = rxTlsKey();
  if (key != NULL) pthread_key_delete(*key);
}
#define RX_TLS_OBJ(storage, T, name) storage thread_local T &name = rxTlsNew<T>()
#else
inline void rxTlsUnload(void) {}
#define RX_TLS_OBJ(storage, T, name) storage thread_local T name
#endif

#endif  // RXODE2_RXTLS_H
