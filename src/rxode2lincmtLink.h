#ifndef RXODE2LINCMT_LINK_H
#define RXODE2LINCMT_LINK_H
/*
 * rxode2's side of the rxode2lincmt tables (src/rxode2lincmtLink.cpp).  The
 * _p_* pointers start at harmless stubs and are re-bound by `.linkAll()`;
 * call the linCmt kernels only through them.  Self-contained: uses the struct
 * tags, so it can be included before rxode2.h.
 */
#include <rxode2lincmtPtrs.h>

#if defined(__cplusplus)
extern "C" {
#endif

double rxode2LinCmtAFwd(struct rx_solve_s *rx, int id, double _t, int linCmt, int ncmt,
                        int oral0, int which, int trans, double p1, double v1,
                        double p2, double p3, double p4, double p5, double ka);
double rxode2LinCmtBFwd(struct rx_solve_s *rx, int id, double _t, int linCmt, int ncmt,
                        int oral0, int which1, int which2, int trans, double p1,
                        double v1, double p2, double p3, double p4, double p5,
                        double ka);
int rxode2LinCmtThread(int mx);

/*
 * The least rxode2lincmt this rxode2 can solve linCmt() with.  rxode2lincmt
 * reports a capability level (RXLC_CAPABILITY in rxode2lincmtPtrs.h; no such
 * function before level 1, which reads as 0); a build below
 * RXLC_CAPABILITY_NEEDED returns wrong linCmt() values without an error, so a
 * linCmt() solve stops on it.  Raise both with the DESCRIPTION bound on
 * rxode2lincmt whenever rxode2 starts to rely on a newer level.
 */
#define RXLC_CAPABILITY_NEEDED 1
#define RXLC_VERSION_NEEDED "0.1.1.9001"

/* NULL when the linked rxode2lincmt is new enough, else the reason */
const char *rxLcCapabilityError(void);

#if defined(__cplusplus)
}
#endif

#endif
