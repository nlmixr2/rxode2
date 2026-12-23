// The dose history (tad(), podo(), dose(), dosenum(), ...) that alag() is read with, for the reverse of a lagged dose.
// The solve times a dose with the history from before it, and doses that land together in one compartment with that
// from before the first of them; _esLagHistArm() (rxode2parseHandleEvid.h) does the same for the forward sensitivities.
#ifndef RX_ADJ_LAG_HIST_H
#define RX_ADJ_LAG_HIST_H
static inline bool rxAdjIsSs(int wh0) {
  return wh0 == EVID0_SS || wh0 == EVID0_SS2 || wh0 == EVID0_SS0 || wh0 == EVID0_SS20 || wh0 == EVID0_SSINF;
}
// The compartment that the record in place i doses, or -1.  unknown: alag() is read more than once for it, an
// infusion's stop or a steady-state dose's cycles with another history
static inline int rxAdjDoseCmt(rx_solving_options_ind *ind, int i, bool *unknown = NULL) {
  const int ev = getEvid(ind, ind->ix[i]);
  int wh, c, wh100, whI, wh0;
  if (!isDose(ev) || ev == 3) return -1;
  getWh(ev, &wh, &c, &wh100, &whI, &wh0);
  if (unknown != NULL) *unknown = _rxIsInfusionFlg(whI) || rxAdjIsSs(wh0);
  return wh0 == EVID0_OFF ? -1 : c;
}
// the record whose dose history (from before it) alag() was read with for the dose in place i
static inline int rxAdjLagRec(rx_solving_options_ind *ind, int i) {
  const int c = rxAdjDoseCmt(ind, i);
  int r = i;
  for (int j = i - 1; j >= 0 && ind->timeThread[ind->ix[j]] == ind->timeThread[ind->ix[i]]; --j)
    if (rxAdjDoseCmt(ind, j) == c) r = j;
  return r;
}
// a dose lands between the record time of dose i and its landing: the solve timed i without it
static inline bool rxAdjLagLate(rx_solving_options_ind *ind, int i) {
  const double td = getAllTimes(ind, ind->ix[i]);
  for (int j = rxAdjLagRec(ind, i) - 1; j >= 0; --j) {
    const double t = ind->timeThread[ind->ix[j]];
    if (rxAdjDoseCmt(ind, j) >= 0 && t > td && !isSameTime(t, td)) return true;
  }
  return false;
}
// Whether the lag rows change with the history for a dose whose history at that read is not known (above).  rows(i, h):
// the block d alag(c)/dp (state x parameter) for dose i with the history from before record h, or (-1) from after i
template <class Rows>
static bool rxAdjLagHistUnknown(rx_solving_options_ind *ind, int nBase, int np, Rows &&rows) {
  std::vector<double> l;
  for (int i = 0; i < ind->n_all_times; ++i) {
    bool unknown = false;
    const int c = rxAdjDoseCmt(ind, i, &unknown);
    if (c < 0 || c >= nBase || getDose(ind, ind->ix[i]) <= 0.0 || !(unknown || rxAdjLagLate(ind, i))) continue;
    const double *p = rows(i, rxAdjLagRec(ind, i)) + (size_t)c * np;
    rxMemAssign(adjointSweep, l, p, p + np);
    p = rows(i, -1) + (size_t)c * np;
    if (!std::equal(l.begin(), l.end(), p)) return true;
  }
  return false;
}
static const char *const rxAdjLagHistWhy =
  "an alag() that reads the dose history (tad(), podo(), dosenum(), ...) of an infusion, a steady-state dose or a dose "
  "that another one overtakes has no term";
#endif
