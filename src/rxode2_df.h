#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#ifndef __RXODE2_DF_H__
#define __RXODE2_DF_H__


// metaOnly: stop after the row count, with no column allocated and no row
// filled, for a solve whose output stays in the solve's own memory
SEXP rxode2_df(int doDose0, int doTBS, std::vector<int>& lvlI, bool isIdentity,
               int metaOnly = 0);


#endif // __RXODE2_DF_H__
