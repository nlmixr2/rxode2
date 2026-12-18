// The GPU timeline path: each subject of a chunk integrated over its whole
// timeline in one launch.  Body of gpu_solve.cpp, #included once there.
#ifndef RXODE2_GPU_TIMELINE_H
#define RXODE2_GPU_TIMELINE_H

// Can subject ind be solved as a timeline: do its events never depend on its
// states?  Observations, boluses and infusions with a fixed rate or duration
// (and their ends) only: no steady state, reset, replace, multiply, turning a
// compartment off, phantom doses or mtime().  The model was checked in R
// (.rxGpuTimelineModelOk()).
static int rxGpuTlSubjectOk(rx_solving_options_ind *ind) {
  for (int j = 0; j < ind->n_all_times; j++) {
    int evid = getEvid(ind, j);
    if (evid == 3) return 0;
    if (isObs(evid)) continue;
    if (evid >= 10 && evid <= 99) return 0;
    int wh, cmt, wh100, whI, wh0;
    getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
    if (wh0 != EVID0_REGULAR && wh0 != EVID0_RATEADJ) return 0;
    if (whI != EVIDF_NORMAL && whI != EVIDF_INF_RATE && whI != EVIDF_INF_DUR) return 0;
  }
  return 1;
}

// Every subject of the solve as a timeline, and a launch holding a full batch
// of nslot subjects: their records average at most the rows a slot has (with
// fewer subjects a launch would fill the device less than a round does)
static int rxGpuTlSolveOk(rx_solve *rx, int nsolve, int nslot, int nrow) {
  if (rxGpuSolveCfg.timeline == NULL || nrow < 1 || rx->nMtime > 0 ||
      (rx->needSort & needSortAlag) != 0) {
    return 0;
  }
  double tot = 0.0;
  for (int k = 0; k < nsolve; k++) {
    rx_solving_options_ind *ind = &(rx->subjects[rx->ordId[k] - 1]);
    if (ind->n_all_times > nrow || !rxGpuTlSubjectOk(ind)) return 0;
    tot += ind->n_all_times;
  }
  return tot <= (double)nsolve*((double)nrow/(double)nslot);
}

// the next chunk of timeline subjects from *next: subjects while their
// records (a bound on their requests) fit the nrow rows.  Fills sub[].id and
// off[] (m + 1 offsets); *rows gets the rows used.  Returns m.
static int rxGpuTlChunk(rx_solve *rx, rxGpuWork &w, int nslot, int nsolve,
                        int nrow, int *next, int *rows) {
  int m = 0;
  *rows = 0;
  while (*next < nsolve && m < nslot) {
    int id = rx->ordId[*next] - 1;
    int b = rx->subjects[id].n_all_times;
    if (m > 0 && *rows + b > nrow) break;
    w.sub[m].id = id;
    w.off[m] = *rows;
    *rows += b;
    m++;
    (*next)++;
  }
  w.off[m] = *rows;
  return m;
}

// record subject k of the chunk: run its events without integrating (the
// states come back zero), each request a row of w.qt.  w.map[k] gets its
// rows, or -1 when it has more requests than records.
static void rxGpuTlRecord(rx_solve *rx, rx_solving_options *op, rxGpuWork &w,
                          int k, uint32_t seed0) {
  const int *d = rxGpuSolveCfg.dims;
  std::vector<int> &off = w.off, &used = w.map;
  rxGpuReq &scratch = w.q, &tl = w.qt;
  rxGpuSub *s = &w.sub[k];
  s->st = RXGS_INIT;
  setSeedEng1(seed0 + s->id);
  int row = off[k];
  used[k] = 0;
  while (rxGpuAdvance(rx, op, s, scratch, k, k)) {
    int restart = s->istate == 1;
    // the integration's result: zero states, so the next request's y is
    // what the events add
    int ne = s->neq[0] < d[RXG_D_NEQ1] ? s->neq[0] : d[RXG_D_NEQ1];
    for (int j = 0; j < ne; j++) s->yp[j] = 0.0;
    s->istate = 2;
    if (row >= off[k + 1]) {
      used[k] = -1; // more requests than records: the replay solves it alone
      continue;
    }
    rxGpuCopyRow(tl, row, scratch, k);
    tl.rd[(size_t)row*d[RXG_D_RD] + RXGS_RD_H] = restart ? 0.0 : -1.0;
    row++;
  }
  if (used[k] == 0) used[k] = row - off[k];
  for (int r = row; r < off[k + 1]; r++) tl.ri[(size_t)r*d[RXG_D_RI] + RXGS_RI_SUB] = -1;
}

// one launch over the chunk's m timelines (rows rows); 0, or 1 when an
// OpenCL launch failed
static int rxGpuTlLaunch(rxGpuWork &w, int m, int rows, int threads) {
  rxGpuReq &tl = w.qt;
  if (rxTestParFailMode == 5) return 1;
  if (rxGpuSolveCfg.cl != NULL) {
    return rxGpuClTimeline(rxGpuSolveCfg.cl, m, rows, w.off.data(), tl.y.data(),
                           tl.rd.data(), tl.ri.data(), tl.p0.data(), tl.p1.data(),
                           tl.pl.data(), tl.ir.data(), tl.on.data()) != 0;
  }
  rxGpuSolveCfg.timeline(&m, &threads, w.off.data(), RXG_HOST_ARGS(tl, w.st));
  return 0;
}

// does request k of the scratch rows ask for the interval timeline row has?
static int rxGpuTlSameRow(const rxGpuReq &scratch, int k, const rxGpuReq &tl, int row) {
  const size_t rd = (size_t)rxGpuSolveCfg.dims[RXG_D_RD];
  return scratch.rd[(size_t)k*rd + RXGS_RD_T0] == tl.rd[(size_t)row*rd + RXGS_RD_T0] &&
    scratch.rd[(size_t)k*rd + RXGS_RD_T1] == tl.rd[(size_t)row*rd + RXGS_RD_T1];
}

// replay subject k of the chunk: the same requests, answered by its rows;
// a subject whose requests differ from the recording solves alone on the host
static void rxGpuTlReplay(rx_solve *rx, rx_solving_options *op, rxGpuWork &w,
                          int k, uint32_t seed0) {
  std::vector<int> &off = w.off, &used = w.map;
  rxGpuReq &scratch = w.q, &tl = w.qt;
  rxGpuSub *s = &w.sub[k];
  int ok = used[k] >= 0;
  if (ok) {
    s->st = RXGS_INIT;
    setSeedEng1(seed0 + s->id);
    int row = off[k];
    while (rxGpuAdvance(rx, op, s, scratch, k, k)) {
      if (row >= off[k] + used[k] || !rxGpuTlSameRow(scratch, k, tl, row)) {
        ok = 0;
        break;
      }
      rxGpuResult(s, tl, row);
      row++;
    }
  }
  if (!ok) {
    // in a workspace of its own (the shared ones are per thread, and slot k
    // may share one with another slot)
    setSeedEng1(seed0 + s->id);
    rxGpuWork local;
    local.ensure(1, true, false);
    rxGpuSolveAlone(rx, s->id, &local);
  }
}

// a subject that threw while its timeline was recorded: the launch skips its
// rows and the replay skips it
#define RXGS_TL_FAILED -2
static void rxGpuTlFailed(rx_solve *rx, rx_solving_options *op, rxGpuWork &w, int k) {
  rxGpuSlotFailed(rx, op, w, k);
  const size_t ri = (size_t)rxGpuSolveCfg.dims[RXG_D_RI];
  for (int r = w.off[k]; r < w.off[k + 1]; r++) w.qt.ri[(size_t)r*ri + RXGS_RI_SUB] = -1;
  w.map[k] = RXGS_TL_FAILED;
}

// All subjects as timelines: a launch integrates each subject of a chunk over
// its whole timeline (rxg_timeline1()).  A chunk's subjects are first run
// through their events without integrating (the states come back zero), which
// records each request as a row: its first row starts from the subject's
// initial states and every later row's y is what the events added since the
// previous request.  After the launch the subjects run again, taking the rows'
// results in order.  Returns 0, or 1 when an OpenCL launch failed.
static int rxGpuTimelines(rx_solve *rx, rx_solving_options *op, rxGpuWork &w,
                          int nslot, int nsolve, int threads, uint32_t seed0) {
  const int nrow = rxGpuSolveCfg.dims[RXG_D_NROW];
  int next = 0;
  while (next < nsolve) {
    auto _t0 = std::chrono::steady_clock::now();
    int rows = 0;
    int m = rxGpuTlChunk(rx, w, nslot, nsolve, nrow, &next, &rows);
#ifdef _OPENMP
#pragma omp parallel for num_threads(threads) schedule(dynamic)
#endif
    for (int k = 0; k < m; k++) {
      setRxThreadId(k);
      try {
        rxParTestThrow();
        rxGpuTlRecord(rx, op, w, k, seed0);
      } catch (...) {
        rxGpuTlFailed(rx, op, w, k);
      }
      setRxThreadId(-1);
    }
    auto _t1 = std::chrono::steady_clock::now();
    rxGpuStats.advance += std::chrono::duration<double>(_t1 - _t0).count();
    rxGpuStats.rounds++;
    for (int k = 0; k < m; k++) if (w.map[k] > 0) rxGpuStats.requests += w.map[k];
    if (rxGpuTlLaunch(w, m, rows, threads)) return 1;
    auto _t2 = std::chrono::steady_clock::now();
    rxGpuStats.round += std::chrono::duration<double>(_t2 - _t1).count();
#ifdef _OPENMP
#pragma omp parallel for num_threads(threads) schedule(dynamic)
#endif
    for (int k = 0; k < m; k++) {
      if (w.map[k] == RXGS_TL_FAILED) continue;
      setRxThreadId(k);
      try {
        rxGpuTlReplay(rx, op, w, k, seed0);
      } catch (...) {
        rxGpuSlotFailed(rx, op, w, k);
      }
      setRxThreadId(-1);
    }
    rxGpuStats.advance += std::chrono::duration<double>(std::chrono::steady_clock::now() - _t2).count();
  }
  return 0;
}

#endif // RXODE2_GPU_TIMELINE_H
