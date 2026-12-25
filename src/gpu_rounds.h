// The GPU round path: every waiting subject integrated in one batched round.
// Body of gpu_solve.cpp, #included once there.
#ifndef RXODE2_GPU_ROUNDS_H
#define RXODE2_GPU_ROUNDS_H

// the slots of a solve: the ones the setup sized the per-thread pools for,
// within the buffers and the solve count.  op->cores drops to the host team
// after each solve (par_gpu0()), and a caller re-solving without a new setup
// (nlmixr2est's SAEM, every iteration) would otherwise round only that many
// subjects at a time
static int rxGpuSlotCount(rx_solve *rx, int nsolve) {
  int cores = rx->op->cores;
  int nslot = rxGpuSolveCfg.slots > cores ? rxGpuSolveCfg.slots : cores;
  if (rxGpuSolveCfg.cl != NULL && rxGpuSolveCfg.cl->dims[RXG_D_NSUB] < nslot) {
    nslot = rxGpuSolveCfg.cl->dims[RXG_D_NSUB];
  }
  if (rxGpuSolveCfg.dims[RXG_D_NSUB] < nslot) nslot = rxGpuSolveCfg.dims[RXG_D_NSUB];
  if (nslot < 1) nslot = 1;
  if (nslot > nsolve) nslot = nsolve;
  return nslot;
}

// apply the last round's result (row s->row of res) to the subject on slot
// k, then advance it until it waits on a request, the slot taking the next
// subject (from *next) each time one finishes
static void rxGpuRunSlot(rx_solve *rx, rx_solving_options *op, int k,
                         rxGpuWork &w, rxGpuReq &res, uint32_t seed0,
                         int *next, int nsolve) {
  rxGpuSub *s = &w.sub[k];
  if (s->row >= 0) {
    rxGpuResult(s, res, s->row);
    s->row = -1;
  }
  for (;;) {
    if (s->st == RXGS_INIT) setSeedEng1(seed0 + s->id);
    if (rxGpuAdvance(rx, op, s, w.q, k, k)) {
      s->req = 1;
      return;
    }
    // finished: the slot takes the next subject
    s->req = 0;
    int nx;
#ifdef _OPENMP
#pragma omp atomic capture
#endif
    nx = (*next)++;
    if (nx >= nsolve) {
      w.active[k] = 0;
      return;
    }
    s->id = rx->ordId[nx] - 1;
    s->st = RXGS_INIT;
  }
}

// gather the slots' requests into one round: the slots' own rows when every
// slot posted one (no copies), else the packed rows w.q2.  Sets each
// requesting slot's row, *n the requests and *nact the active slots; returns
// the round's rows.
static rxGpuReq *rxGpuGather(rxGpuWork &w, int nslot, int *n, int *nact) {
  std::vector<rxGpuSub> &sub = w.sub;
  rxGpuReq *res = &w.q;
  *n = 0;
  *nact = 0;
  for (int k = 0; k < nslot; k++) {
    if (!w.active[k]) continue;
    (*nact)++;
    if (sub[k].req) (*n)++;
  }
  if (*n == nslot) {
    for (int k = 0; k < nslot; k++) sub[k].row = k;
  } else {
    res = &w.q2;
    *n = 0;
    for (int k = 0; k < nslot; k++) {
      if (!w.active[k] || !sub[k].req) continue;
      rxGpuCopyRow(w.q2, *n, w.q, k);
      sub[k].row = *n;
      (*n)++;
    }
  }
  for (int k = 0; k < nslot; k++) sub[k].req = 0;
  return res;
}

// integrate the round's n requests in rows q (OpenCL or the host build); 0,
// or 1 when an OpenCL round failed
static int rxGpuRunRound(rxGpuWork &w, rxGpuReq &q, int n, int threads) {
  if (rxGpuSolveCfg.cl != NULL) {
    return rxGpuClRound(rxGpuSolveCfg.cl, n, q.y.data(), q.rd.data(),
                        q.ri.data(), q.p0.data(), q.p1.data(), q.pl.data(),
                        q.ir.data(), q.on.data()) != 0;
  }
  rxGpuSolveCfg.round(&n, &threads, RXG_HOST_ARGS(q, w.st));
  return 0;
}

// the rounds until every subject finished; 0, or 1 when an OpenCL round failed
static int rxGpuRounds(rx_solve *rx, rx_solving_options *op, rxGpuWork &w,
                       int nslot, int nsolve, int threads, uint32_t seed0,
                       int next) {
  int nact = nslot;
  int fail = 0;
  // the last round's rows (see rxGpuGather())
  rxGpuReq *res = &w.q;
  while (nact > 0 && !fail) {
    auto _t0 = std::chrono::steady_clock::now();
    // advance every subject (applying its last result) until it waits
#ifdef _OPENMP
#pragma omp parallel for num_threads(threads) schedule(dynamic, 8)
#endif
    for (int k = 0; k < nslot; k++) {
      if (!w.active[k]) continue;
      setRxThreadId(k);
      try {
        rxParTestThrow();
        rxGpuRunSlot(rx, op, k, w, *res, seed0, &next, nsolve);
      } catch (...) {
        // the slot leaves the rounds; the other slots take the remaining
        // subjects
        rxGpuSlotFailed(rx, op, w, k);
        w.sub[k].req = 0;
        w.active[k] = 0;
      }
      setRxThreadId(-1);
    }
    auto _tg = std::chrono::steady_clock::now();
    int n = 0;
    res = rxGpuGather(w, nslot, &n, &nact);
    auto _t1 = std::chrono::steady_clock::now();
    rxGpuStats.advance += std::chrono::duration<double>(_t1 - _t0).count();
    rxGpuStats.gather += std::chrono::duration<double>(_t1 - _tg).count();
    if (n == 0) continue;
    rxGpuStats.rounds++;
    rxGpuStats.requests += n;
    fail = rxGpuRunRound(w, *res, n, threads);
    if (fail) break;
    rxGpuStats.round += std::chrono::duration<double>(std::chrono::steady_clock::now() - _t1).count();
  }
  // a failed round leaves results unapplied: the slots start fresh next solve
  for (int k = 0; k < nslot; k++) w.sub[k].row = -1;
  return fail;
}

#endif // RXODE2_GPU_ROUNDS_H
