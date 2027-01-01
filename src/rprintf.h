#ifndef __RPRINTF_H__
#define __RPRINTF_H__

#if defined(__cplusplus)
extern "C" {
#endif

/* The messages of DLSODA and DLSODE are held from rxOdepackHold() until
   rxOdepackRelease(), which prints or drops them */
void rxOdepackHold(void);
void rxOdepackRelease(int print);
void rxOdepackPrintf(const char *fmt, ...);

#if defined(__cplusplus)
}
#endif

#endif
