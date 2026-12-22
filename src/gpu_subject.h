// One subject of a GPU solve as a resumable state machine.
// Body of gpu_solve.cpp, #included once there.
#ifndef RXODE2_GPU_SUBJECT_H
#define RXODE2_GPU_SUBJECT_H

// A subject's place in rxode2's per-subject loop
enum {
  RXGS_INIT,     // start the subject
  RXGS_TOP,      // record i
  RXGS_EXTRA,    // the next extra (pushed or lagged) dose before xout
  RXGS_EXTRA_RES,// the integration up to that dose finished
  RXGS_EXTRA_EV, // apply that dose
  RXGS_MAIN,     // integrate up to record i
  RXGS_MAIN_RES, // that integration finished
  RXGS_POST,     // the events of record i
  RXGS_DONE
};


// what an rxGpuAdvance() state step did
enum {
  RXGA_DONE = 0, // the subject finished
  RXGA_POSTED,   // it posted a request
  RXGA_NEXT      // it moved to another state
};

// post the request to integrate s from t0 to t1 in q row r, then wait in
// state next
static int rxGpuPost(rxGpuSub *s, int next, double t0, double t1, rxGpuReq &q,
                     int r, int slot, rx_solve *rx, rx_solving_options *op,
                     rx_solving_options_ind *ind) {
  rxGpuFillReq(q, r, slot, s->init, (s->istate == 1) ? 0.0 : s->h, rx, op, ind,
               s->yp, t0, t1);
  s->init = 0;
  s->t1 = t1;
  s->st = next;
  return RXGA_POSTED;
}

static int rxGpuStInit(rx_solve *rx, rx_solving_options *op, rxGpuSub *s,
                       rx_solving_options_ind *ind) {
  int *neq = s->neq;
  neq[0] = op->neq;
  neq[1] = s->id;
  neq[0] = rxEffNeq(ind, op);
  s->bad = 0;
  s->istate = 1;
  s->init = RXGS_INIT_ALL;
  s->h = 0.0;
  s->i = 0;
  if (!iniSubject(neq[1], 0, ind, op, rx, update_inis)) {
    s->st = RXGS_DONE;
    return RXGA_DONE;
  }
  s->xp = getAllTimes(ind, 0);
  ind->solvedIdx = 0;
  s->st = RXGS_TOP;
  return RXGA_NEXT;
}

static int rxGpuStTop(rx_solving_options *op, rxGpuSub *s,
                      rx_solving_options_ind *ind) {
  if (s->i >= ind->n_all_times) {
    s->st = RXGS_DONE;
    return RXGA_DONE;
  }
  int i = s->i;
  ind->idx = i;
  ind->linSS = 0;
  if (ind->mainSorted == 0) rxResortMainTimeline(ind, i);
  _growSolveIfNeeded(ind, op, i, 1);
  s->yp = getSolve(i);
  s->xout = ind->timeThread[ind->ix[i]];
  if (getEvid(ind, ind->ix[i]) == 3 || isSameTime(s->xout, s->xp)) {
    s->st = RXGS_POST;
  } else if (ind->err) {
    ind->rc[0] = -1000;
    badSolveExit(s->i);
    s->bad = 1;
    s->st = RXGS_POST;
  } else {
    s->st = RXGS_EXTRA;
  }
  return RXGA_NEXT;
}

static int rxGpuStExtra(rx_solve *rx, rx_solving_options *op, rxGpuSub *s,
                        rx_solving_options_ind *ind, int neqOde, rxGpuReq &q,
                        int r, int slot) {
  if (s->bad ||
      !handleExtraDose(s->neq, ind->BadDose, ind->InfusionRate, ind->dose,
                       s->yp, s->xout, s->xp, ind->id, &(s->i),
                       ind->n_all_times, &(s->istate), op, ind,
                       update_inis, NULL)) {
    s->st = RXGS_MAIN;
    return RXGA_NEXT;
  }
  if (isSameTime(ind->extraDoseNewXout, s->xp)) {
    s->st = RXGS_EXTRA_EV;
    return RXGA_NEXT;
  }
  double xo = ind->extraDoseNewXout;
  preSolve(op, ind, s->xp, xo, s->yp);
  s->st = RXGS_EXTRA_RES;
  if (neqOde > 0) return rxGpuPost(s, RXGS_EXTRA_RES, s->xp, xo, q, r, slot, rx, op, ind);
  return RXGA_NEXT;
}

// the integration s posted finished: rxode2's post-solve checks
static void rxGpuStResult(rx_solve *rx, rx_solving_options *op, rxGpuSub *s,
                          rx_solving_options_ind *ind) {
  copyLinCmt(s->neq, ind, op, s->yp);
  postSolve(s->neq, &(s->istate), ind->rc, &(s->i), s->yp, rxGpuErr, 5, true,
            ind, op, rx);
  if (*(ind->rc) < 0) s->bad = 1;
}

static void rxGpuStExtraEv(rxGpuSub *s, rx_solving_options_ind *ind) {
  if (!s->bad) {
    rxApplyNextExtraDose(ind, s->neq, s->yp, s->xout);
    s->istate = 1;
    s->xp = ind->extraDoseNewXout;
  }
  s->st = RXGS_EXTRA;
}

static int rxGpuStMain(rx_solve *rx, rx_solving_options *op, rxGpuSub *s,
                       rx_solving_options_ind *ind, int neqOde, rxGpuReq &q,
                       int r, int slot) {
  if (s->bad || isSameTime(s->xout, s->xp)) {
    s->xp = s->xout;
    s->st = RXGS_POST;
    return RXGA_NEXT;
  }
  preSolve(op, ind, s->xp, s->xout, s->yp);
  s->st = RXGS_MAIN_RES;
  if (neqOde > 0) return rxGpuPost(s, RXGS_MAIN_RES, s->xp, s->xout, q, r, slot, rx, op, ind);
  return RXGA_NEXT;
}

// the dose or reset events of record s->i
static void rxGpuPostEvents(rx_solve *rx, rx_solving_options *op, rxGpuSub *s,
                            rx_solving_options_ind *ind) {
  int *neq = s->neq;
  if (getEvid(ind, ind->ix[s->i]) == 3) {
    handleEvid3(ind, op, rx, neq, &(s->xp), &(s->xout), s->yp,
                &(s->istate), update_inis);
    // a reset that restarts time starts a new delay() history (rxode2#2821)
    if (op->hasDelay && ind->delaySegNew && rxResetShift(rx, ind, ind->ix[s->i]) != 0.0) {
      s->init |= RXGS_INIT_HIST;
    }
  } else if (handleEvid1(&(s->i), rx, neq, s->yp, &(s->xout))) {
    handleSS(neq, ind->BadDose, ind->InfusionRate, ind->dose, s->yp,
             s->xout, s->xp, ind->id, &(s->i), ind->n_all_times,
             &(s->istate), op, ind, update_inis, NULL);
    // the event changed the state or the right-hand side, so the integrator
    // restarts here
    s->istate = 1;
    s->xp = s->xout;
  }
}

static void rxGpuStPost(rx_solve *rx, rx_solving_options *op, rxGpuSub *s,
                        rx_solving_options_ind *ind) {
  if (!s->bad) {
    ind->idx = s->i;
    rxGpuPostEvents(rx, op, s, ind);
    int requeued = rxRetimeAfterRecord(rx, ind, s->yp, s->i, s->xout);
    updateSolve(ind, op, s->neq, s->xout, s->i, ind->n_all_times);
    if (requeued) s->i--;
  }
  rxNewindAfterRecord(ind, s->i);
  ind->solvedIdx = s->i;
  s->i++;
  s->st = RXGS_TOP;
}

// one state of subject s; an RXGA_* code
static int rxGpuStep(rx_solve *rx, rx_solving_options *op, rxGpuSub *s,
                     rx_solving_options_ind *ind, int neqOde, rxGpuReq &q,
                     int r, int slot) {
  switch (s->st) {
  case RXGS_INIT:
    return rxGpuStInit(rx, op, s, ind);
  case RXGS_TOP:
    return rxGpuStTop(op, s, ind);
  case RXGS_EXTRA:
    return rxGpuStExtra(rx, op, s, ind, neqOde, q, r, slot);
  case RXGS_EXTRA_RES:
    rxGpuStResult(rx, op, s, ind);
    s->xp = ind->extraDoseNewXout;
    s->st = RXGS_EXTRA_EV;
    return RXGA_NEXT;
  case RXGS_EXTRA_EV:
    rxGpuStExtraEv(s, ind);
    return RXGA_NEXT;
  case RXGS_MAIN:
    return rxGpuStMain(rx, op, s, ind, neqOde, q, r, slot);
  case RXGS_MAIN_RES:
    rxGpuStResult(rx, op, s, ind);
    s->xp = s->xout;
    s->st = RXGS_POST;
    return RXGA_NEXT;
  case RXGS_POST:
    rxGpuStPost(rx, op, s, ind);
    return RXGA_NEXT;
  default:
    return RXGA_DONE;
  }
}

// Advance subject s until it posts a request (returns 1) or finishes
// (returns 0).  Runs on the subject's slot; q row r receives the request.
static int rxGpuAdvance(rx_solve *rx, rx_solving_options *op, rxGpuSub *s,
                        rxGpuReq &q, int r, int slot) {
  rx_solving_options_ind *ind = &(rx->subjects[s->id]);
  int neqOde = op->neq - op->numLin - op->numLinSens - op->numLinCarry;
  for (;;) {
    int st = rxGpuStep(rx, op, s, ind, neqOde, q, r, slot);
    if (st != RXGA_NEXT) return st == RXGA_POSTED;
  }
}

// Apply a request's result to its subject (its effective states, s->neq[0])
static void rxGpuResult(rxGpuSub *s, rxGpuReq &q, int r) {
  const int *d = rxGpuSolveCfg.dims;
  int neq = s->neq[0];
  if (neq > d[RXG_D_NEQ1]) neq = d[RXG_D_NEQ1];
  const double *y = &q.y[(size_t)r*d[RXG_D_NEQ1]];
  for (int j = 0; j < neq; j++) s->yp[j] = y[j];
  s->h = q.rd[(size_t)r*d[RXG_D_RD] + RXGS_RD_H];
  int st = q.ri[(size_t)r*d[RXG_D_RI] + RXGS_RI_ISTATE];
  s->istate = (st == 2) ? 2 : st;
}

// One subject solved alone on the host with workspace w (one row)
static void rxGpuSolveAlone(rx_solve *rx, int solveid, rxGpuWork *w) {
  rx_solving_options *op = rx->op;
  rxGpuReq &q = w->q;
  rxGpuHostState &st = w->st;
  rxGpuSub s;
  s.id = solveid;
  s.st = RXGS_INIT;
  while (rxGpuAdvance(rx, op, &s, q, 0, 0)) {
    rxGpuHostOne(q, st, q.y.data(), op->neq, NULL);
    rxGpuResult(&s, q, 0);
  }
}

#endif // RXODE2_GPU_SUBJECT_H
