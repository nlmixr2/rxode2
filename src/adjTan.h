// The tangent states of an adjoint's forward model (rxAdjTanSet(), par_solve.cpp): tan[d * nB + c] is the state holding
// d x_c / d p_d, -1 none.  A replace, multiply or compartment-off record on c acts on them as on c (the forward's jump,
// _esPrunedJump()), however their own doses are formed.
#ifndef RXODE2_ADJTAN_H
#define RXODE2_ADJTAN_H
extern int _rxAdjTanNB, _rxAdjTanND;
extern const int *_rxAdjTan;
// scale the entries of v at c's tangent states by f (0: a replace or compartment off): the transpose's costates, and the
// right-hand side before a record that a lag time moves
static inline void rxAdjTanScale(double *v, int c, double f, int nBase) {
  if (_rxAdjTan == NULL || _rxAdjTanNB != nBase || c < 0 || c >= nBase) return;
  for (int d = 0; d < _rxAdjTanND; ++d) {
    const int t = _rxAdjTan[(size_t)d * nBase + c];
    if (t >= 0 && t < nBase && t != c) v[t] *= f;
  }
}
#endif
