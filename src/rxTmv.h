// In-model truncated draws (src/rxTmv.cpp): rxTnorm(), rxTt(), rxTcauchy(), their
// ri versions, rxTnormAr() and rxTtAr()
#ifndef __RXTMV_H__
#define __RXTMV_H__

#include "../inst/include/rxode2.h"

#if defined(__cplusplus)
extern "C" {
#endif
  double _rxTmv(int site, double df, double mean, double sd,
                double lower, double upper, double phi);
  double _riTmv(int id, double df, double mean, double sd, double lower, double upper);
  // The output pass (src/rxode2_df.cpp): rxTnormAr() and rxTtAr() need every record of the
  // subject, so it asks for a pass that collects them first.
  void rxTmvStart(void);       // new subject
  int rxTmvNeedCollect(void);  // 1 when the last record asked for that pass
  void rxTmvCollect(void);     // calls record their arguments
  void rxTmvDraw(void);        // draws jointly; calls then return the draws
  // Blocks drawn record by record since the last call, as too long or failed
  int rxTmvFallbacks(void);
  double rxTmvBytes(double maxRec, int cores);
#if defined(__cplusplus)
}
#endif

#endif // __RXTMV_H__
