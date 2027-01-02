// Exact discrete-adjoint driver for Adams-Bashforth (method="abs", code 208).
// Fills the same rx__sens_<state>_BY_<param>__ columns as the other adjoint
// methods, as the exact reverse-mode transpose of ab.cpp's fixed-order
// fixed-step AB step map.
//
// #included into par_solve.cpp after ab.cpp (same TU), so it sees ab.cpp's
// recording buffers (abAdjSteps/abAdjCalls) and ab_coef, plus calc_lhs/dydt.
//
// Per call (order k, step dt, y-points p_0..p_M): a startup step is RK4, an AB
// step is p_{m+1} = p_m + dt*sum c_i f(p_{m-i}).  The reverse mode keeps a costate
// per y-point; an AB step distributes lam[j+1] via dt*c_i*J(p_{j-i})^T and
// accumulates mu += dt*c_i*F_p(p_{j-i})^T lam[j+1], a startup step uses the RK4
// transpose.  The events at a call start (a bolus with its modeled f() and alag()
// duals, reset, replace, multiply) transpose last first; infusion duals are not
// carried, and rxSolve() refuses them for abs.
//
// Observations land on call ends (no interpolation).  y0 is p-independent, so
// there is no t0 quadrature term.  Each call is reversed with the on flags and
// dose history it was integrated with (adjRecCtx.h); a compartment-off record
// sets the costate of its compartment to 0.
//
// delay(): the forward records each step's cubic-Hermite history (ab.cpp), and
// rk4s_dde (rk4s.cpp) sends the cotangent of every f evaluation -- the RK4
// stages, and each AB history point once per AB step that reads it -- back
// through the history it read, as for the s methods.
#ifdef IN_PAR_SOLVE

// The state after each of the events at one time is the state before the next, the last one's is yPost
// (a record without a recorded state before it leaves its xm and the previous event's xp empty).
template <class Ev> static void abLinkPost(std::vector<Ev> &ev, const double *yPost, int nBase) {
  for (size_t e = 0; e < ev.size(); ++e) {
    if (e + 1 < ev.size()) ev[e].xp = ev[e + 1].xm;
    else if (!ev[e].xm.empty()) rxMemAssign(adjointSweep, ev[e].xp, yPost, yPost + nBase);
  }
}

// The landing-time term of a record whose time moves with a modeled alag() (as rk4sLagJump):
// mu += dlag/dp[c] * lambda+^T (g'(x-) f(x-) - f(x+)), g' = I for a bolus, the replaced row 0 for
// a replace and the factor on that row for a multiply.  false: x- or x+ was not recorded.
template <class FE, class DL>
static bool abLagTerm(const std::vector<double> &xm, const std::vector<double> &xp, int type, int cmt,
                      double factor, double t, const double *cost, double *muP, int nBase, int np,
                      FE fE, DL dlagOf, int eff) {
  if (xm.empty() || xp.empty()) return false;
  std::vector<double> fm(eff, 0.0), fpl(eff, 0.0);
  fE(t, xm.data(), fm); fE(t, xp.data(), fpl);
  if (type == 5) fm[cmt] = 0.0;
  else if (type == 6) fm[cmt] *= factor;
  double sc = 0.0;
  for (int b = 0; b < nBase; ++b) sc += cost[b] * (fm[b] - fpl[b]);
  const double *dlag = dlagOf();
  if (dlag == NULL) return false;
  for (int p = 0; p < np; ++p) muP[p] += dlag[cmt * np + p] * sc;
  return true;
}

// no backward sweep after a failed forward solve or for a refused subject
static bool rxAbAdjStop(rx_solving_options *op, rx_solving_options_ind *ind, int nBase, int np, int sensOff) {
  return ind->rc[0] < 0 || ind->err != 0 || rxAdjTanRefused(op, ind, nBase, np, sensOff);
}
extern "C" void ind_ab_adj_0(rx_solve *rx, rx_solving_options *op, int solveid, int *neqUnused,
                             t_dydt c_dydt, t_update_inis u_inis) {
  rxAdjArenaScope _adjArena(op->cores);   // this subject's backward work (src/rxAdjArena.h)
  (void) neqUnused;
  int cSub = solveid; // subject id, not an rx->ordId position
  rx_solving_options_ind *ind = &(rx->subjects[cSub]);
  int nBase = op->adjNbase, np = op->adjNp, eff = rxEffNeq(ind, op);
  int fxOff = op->adjFxOff, fpOff = op->adjFpOff, sensOff = op->adjSensOff;

  // ---- forward: run the ordinary AB solve, recording each call's steps -----------
  abAdjSteps.clear(); abAdjCalls.clear(); abAdjRecCx.clear(); abAdjPre.clear(); abAdjNbase = nBase;
  rxAdjRecCtx cx;   // the record state of each call; initialized once iniSubject() has set ind up
  rk4s_rec drec;    // delay(): the steps' history record rk4s_dde reverses through
  drec.nq = nBase;
  rk4s_rec *prevRec = rk4sDsRec; int prevNq = rk4sDsNq;
  abAdjActive = true; abAdjCx = &cx; abAdjRefuse = np > 0;
  if (op->hasDelay) { abAdjDde = &drec; rk4sDsRec = &drec; rk4sDsNq = nBase; }
  int neqF[2]; neqF[0] = op->neq; neqF[1] = 0;
  rxAdjLagLog lagLog;   // (the reads of alag(), for rk4s_dde::doseDlag())
  const rxAdjLagLog::On lagReads(lagLog, ind, op->adjDlagOff >= 0);
  ind_ab_0(rx, op, solveid, neqF, c_dydt, u_inis);
  abAdjActive = false; abAdjCx = NULL; abAdjRefuse = false; abAdjDde = NULL;
  rk4sDsRec = prevRec; rk4sDsNq = prevNq;
  // this subject's failure, not op->badSolve, which any subject's sets
  if (rxAbAdjStop(op, ind, nBase, np, sensOff)) return;
  if (abAdjCalls.empty()) {             // no step taken: still at the initial conditions
    rk4sIniOnlyFill(op, ind, cSub, nBase, np, sensOff);
    return;
  }

  // ---- reconstruct the events at each call's start from the event table, in the
  // order the forward solve applied them: 0 bolus (dPhi/dy=I; its modeled F and
  // alag duals, raw amt in factor and F*amt in amtF) | 3 reset (->0) | 5
  // replace[c] (->0) | 6 multiply[c] (*=factor = F*raw).  A replace or multiply
  // keeps its raw value in raw and a multiply its pre-event y[c] in pre.
  // xm: the base state just before the record (modeled alag() only: the lag term reads f(x-))
  // ini: a reset's number (rk4sIniDx0())
  struct abJump { int type, cmt; double factor, amtF = 0.0, raw = 0.0, pre = 0.0; std::vector<double> xm, xp;
      int ini = 0, rec = -1; };   // (rec: the place of its record)
  // the events at time t among the first `upTo` records (a reset only when it
  // follows a solved interval, `reset`); yPost is the base state after them
  auto abEventsAt = [&](double t, int upTo, bool reset, const double *yPost) {
    std::vector<abJump> ev;
    for (int i = 0; i < upTo; ++i) {
      size_t nev = ev.size();
      int e = getEvid(ind, ind->ix[i]);
      if (isObs(e)) continue;
      if (fabs(ind->timeThread[ind->ix[i]] - t) > 1e-9) continue;
      if (e == 3) { if (reset) { ev.push_back({3, -1, 1.0}); ev.back().ini = rk4sResetsTo(ind, i + 1); } continue; }
      if (!isDose(e)) continue;
      int _wh, _cmt, _wh100, _whI, _wh0; getWh(e, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
      if (_cmt < 0 || _cmt >= nBase) continue;
      const rxDoseReadAt rd(ind, i);
      if (_wh0 == EVID0_OFF) {
        ev.push_back({11, _cmt, 0.0});
      } else if (_whI == EVIDF_REPLACE || _whI == EVIDF_MULT) {
        abJump _j = {_whI == EVIDF_REPLACE ? 5 : 6, _cmt, 0.0};
        _j.raw = getDose(ind, ind->ix[i]);
        if (_j.type == 6) {
          std::vector<double> _y(eff, 0.0);
          for (int b = 0; b < nBase; ++b) _y[b] = yPost[b];
          _j.factor = getAmt(ind, ind->id, _cmt, _j.raw, t, _y.data());
        }
        ev.push_back(_j);
      } else if (_whI == 0 && _wh0 == EVID0_REGULAR &&
                 (op->adjDfOff >= 0 || op->adjDlagOff >= 0 || op->hasDelay)) {   // (delay(): its later arrival)
        double _amt = getDose(ind, ind->ix[i]);
        std::vector<double> _y(eff, 0.0);
        for (int b = 0; b < nBase; ++b) _y[b] = yPost[b];
        abJump _j = {0, _cmt, _amt};
        _j.amtF = getAmt(ind, ind->id, _cmt, _amt, t, _y.data());
        ev.push_back(_j);
      }
      if (ev.size() == nev) continue;
      ev.back().rec = i;
      if (i < (int)abAdjPre.size()) ev.back().xm = abAdjPre[i];
    }
    abLinkPost(ev, yPost, nBase);
    rxAdjJumpPre(ev, yPost, nBase);
    return ev;
  };
  size_t nCalls = abAdjCalls.size();
  std::vector<std::vector<abJump> > callEv(nCalls);
  // base state after the call-start events: the call's first recorded point (0 if none)
  std::vector<double> zeroY(nBase, 0.0);
  std::vector<const double *> callY(nCalls);
  for (size_t c = 0; c < nCalls; ++c) {
    const abRecCall &C = abAdjCalls[c];
    callY[c] = C.stepEnd > C.stepBegin ? abAdjSteps[C.stepBegin].y.data() : zeroY.data();
    cx.apply(C.cx);   // a modeled f() reads the record state after the events
    callEv[c] = abEventsAt(C.t0, ind->n_all_times, c >= 1, callY[c]);
  }
  cx.restore();

  double *lhs = ind->lhs;
  std::vector<double> A(eff, 0.0), Aw(eff, 0.0);
  std::vector<double> mu(np, 0.0);
  std::vector<double> k1(eff), k2(eff), k3(eff), k4(eff);
  int neqA[2]; neqA[0] = eff; neqA[1] = cSub;

  // fx = df_i/dy_j (row-major i*nBase+j), fp = df_i/dp (i*np+p), at (t, base state yb),
  // with the record state put on the subject (cxK); an off compartment's rows and columns are 0
  int cxK = -1;
  // a delay() lookup at an end of the step in scope (rk4sDelayStep) reads the history from that step's side, as
  // the forward did (rk4sDelaySide: 0 without delay())
  auto sided = [&](double t, double dir) {
    double off = rk4sDelaySide(t);
    if (off != 0.0) ind->delayTOff += dir * off;
  };
  auto abEval = [&](double t, const double *yb, const double **fx, const double **fp) {
    for (int i = 0; i < eff; ++i) A[i] = 0.0;
    for (int i = 0; i < nBase; ++i) A[i] = yb[i];
    sided(t, 1.0);
    calc_lhs(cSub, t, A.data(), lhs);
    sided(t, -1.0);
    if (cxK >= 0) cx.zeroOff(cxK, nBase, np, &lhs[fxOff], &lhs[fpOff]);
    *fx = &lhs[fxOff]; *fp = &lhs[fpOff];
  };
  // the record state of call c (-1: the end-of-solve state)
  // the infusion rates running over call c (-1: those at the end of the solve), which the recomputed RK4
  // stages read
  std::vector<double> infEnd(ind->InfusionRate, ind->InfusionRate + op->neq);
  auto infSet = [&](int c) {
    const std::vector<double> &r = c < 0 ? infEnd : abAdjCalls[c].inf;
    if (r.size() == (size_t)op->neq) std::copy(r.begin(), r.end(), ind->InfusionRate);
  };
  auto cxSet = [&](int c) {
    infSet(c);
    if (c < 0) { cx.restore(); cxK = -1; return; }
    cxK = abAdjCalls[c].cx; cx.apply(cxK);
  };
  // the record state after record i (the end-of-solve state if not recorded)
  auto cxRec = [&](int i) {
    if (i < 0 || i >= (int)abAdjRecCx.size()) { cxSet(-1); return; }
    cxK = abAdjRecCx[i]; cx.apply(cxK);
  };
  auto fEval = [&](double t, const double *yb, std::vector<double> &out) {
    for (int i = 0; i < eff; ++i) Aw[i] = 0.0;
    for (int i = 0; i < nBase; ++i) Aw[i] = yb[i];
    sided(t, 1.0);
    dydt(neqA, t, Aw.data(), out.data());
    sided(t, -1.0);
  };

  // Classical RK4 reverse mode over one startup step (stages recomputed from yb).
  // yout = yb + dt/6 (k1+2k2+2k3+k4); k1=f(yb), k2=f(yb+.5dt k1), k3=f(yb+.5dt k2),
  // k4=f(yb+dt k3).  Adds to lamIn (costate of yb) and mu; with delay() each stage's cotangent also goes back
  // through the history it read (dde.stage of step g).
  std::vector<double> s2(nBase), s3(nBase), s4(nBase), tmp(nBase);
  std::vector<double> k1b(nBase), k2b(nBase), k3b(nBase), k4b(nBase), sb(nBase);
  rk4s_dde dde;   // delay(): no-op unless the model has delay()
  auto rk4T = [&](size_t g, const double *yb, double t, double dt, const double *lamOut, double *lamIn) {
    rk4sDelayStep _ds(ind, t, dt);
    fEval(t, yb, k1);
    for (int b = 0; b < nBase; ++b) s2[b] = yb[b] + 0.5 * dt * k1[b];  fEval(t + 0.5*dt, s2.data(), k2);
    for (int b = 0; b < nBase; ++b) s3[b] = yb[b] + 0.5 * dt * k2[b];  fEval(t + 0.5*dt, s3.data(), k3);
    for (int b = 0; b < nBase; ++b) s4[b] = yb[b] + dt * k3[b];        fEval(t + dt, s4.data(), k4);
    const double *fx1, *fp1, *fx2, *fp2, *fx3, *fp3, *fx4, *fp4;
    // (each abEval overwrites lhs, so pull the needed blocks by copying out.)
    std::vector<double> J1(nBase*nBase), P1(nBase*np), J2(nBase*nBase), P2(nBase*np),
                        J3(nBase*nBase), P3(nBase*np), J4(nBase*nBase), P4(nBase*np);
    abEval(t, yb, &fx1, &fp1);           for (int q=0;q<nBase*nBase;++q) J1[q]=fx1[q]; for(int q=0;q<nBase*np;++q) P1[q]=fp1[q];
    abEval(t+0.5*dt, s2.data(), &fx2,&fp2); for (int q=0;q<nBase*nBase;++q) J2[q]=fx2[q]; for(int q=0;q<nBase*np;++q) P2[q]=fp2[q];
    abEval(t+0.5*dt, s3.data(), &fx3,&fp3); for (int q=0;q<nBase*nBase;++q) J3[q]=fx3[q]; for(int q=0;q<nBase*np;++q) P3[q]=fp3[q];
    abEval(t+dt, s4.data(), &fx4,&fp4);     for (int q=0;q<nBase*nBase;++q) J4[q]=fx4[q]; for(int q=0;q<nBase*np;++q) P4[q]=fp4[q];
    auto Jt = [&](const std::vector<double> &J, const double *v, std::vector<double> &r){ for(int b=0;b<nBase;++b){double s=0;for(int a=0;a<nBase;++a)s+=J[a*nBase+b]*v[a];r[b]=s;} };
    auto Pt = [&](const std::vector<double> &P, const double *v){ for(int p=0;p<np;++p){double s=0;for(int a=0;a<nBase;++a)s+=P[a*np+p]*v[a];mu[p]+=s;} };
    // reverse (topological): yout -> k4,s4 -> k3,s3 -> k2,s2 -> k1
    for (int b=0;b<nBase;++b){ double a=lamOut[b]; sb[b]=a; k1b[b]=(dt/6)*a; k2b[b]=(2*dt/6)*a; k3b[b]=(2*dt/6)*a; k4b[b]=(dt/6)*a; }
    dde.stage(g, 3, k4b.data(), mu);
    Jt(J4, k4b.data(), tmp); Pt(P4, k4b.data());                 // k4=f(s4)
    for (int b=0;b<nBase;++b){ sb[b]+=tmp[b]; k3b[b]+=dt*tmp[b]; } // s4=yb+dt k3
    dde.stage(g, 2, k3b.data(), mu);
    Jt(J3, k3b.data(), tmp); Pt(P3, k3b.data());                 // k3=f(s3)
    for (int b=0;b<nBase;++b){ sb[b]+=tmp[b]; k2b[b]+=0.5*dt*tmp[b]; } // s3=yb+.5dt k2
    dde.stage(g, 1, k2b.data(), mu);
    Jt(J2, k2b.data(), tmp); Pt(P2, k2b.data());                 // k2=f(s2)
    for (int b=0;b<nBase;++b){ sb[b]+=tmp[b]; k1b[b]+=0.5*dt*tmp[b]; } // s2=yb+.5dt k1
    dde.stage(g, 0, k1b.data(), mu);
    Jt(J1, k1b.data(), tmp); Pt(P1, k1b.data());                 // k1=f(yb)
    for (int b=0;b<nBase;++b) lamIn[b] += sb[b] + tmp[b];
  };

  rxAdjVec dx0V;                                    // parameter-dependent initial conditions
  rk4sIniDx0(op, ind, cSub, eff, nBase, np, dx0V);
  const double *dx0P = dx0V.empty() ? NULL : dx0V.data();
  const int ini0 = rk4sResetsTo(ind, ind->n_all_times, abAdjCalls[0].t0);   // the last reset before the first interval
  // the dF or dlag block (at off) as the solve read f() or alag() for the record of E
  auto abAt = [&](const abJump &E, double t, const double *yb, int off) -> const double * {
    const rxDoseReadAt rd(ind, E.rec);
    const double *fx, *fp; abEval(t, yb, &fx, &fp);
    return &lhs[off];
  };
  // the landing-time term of an event whose time moves with a modeled alag() (abLagTerm)
  auto abLagT = [&](const abJump &E, double t, const double *cost, double *muP) {
    return abLagTerm(E.xm, E.xp, E.type, E.cmt, E.factor, t, cost, muP, nBase, np,
                     [&](double tt, const double *y, std::vector<double> &o) { fEval(tt, y, o); },
                     [&]() { return op->adjDlagOff >= 0 ? abAt(E, t, E.xp.data(), op->adjDlagOff) : NULL; }, eff);
  };

  // delay(): the stages of each step (an RK4 step's four, recomputed as the forward ran them; an AB step's one,
  // its history point), for rk4s_dde's exact transpose through the recorded history
  std::vector<double> ddeA(eff, 0.0);
  std::vector<rk4s_dose> ddeDoses;   // the doses, for a parameter-dependent delay's dose jump
  std::vector<double> rkY;           // the stage states of the RK4 steps, 4 per step
  std::vector<size_t> rkOff;         // step -> its stages in rkY (SIZE_MAX: an AB step)
  if (op->hasDelay && drec.nStep() == abAdjSteps.size()) {
    size_t nStep = abAdjSteps.size();
    rxMemAssign(adjointSweep, rkOff, nStep, SIZE_MAX);
    size_t callN = 0;
    for (size_t n = 0; n < nStep; ++n) {
      const abRecStep &st = abAdjSteps[n];
      if (!st.isRK4) continue;
      while (callN + 1 < nCalls && abAdjCalls[callN].stepEnd <= n) ++callN;
      infSet((int)callN);
      rkOff[n] = rkY.size();
      rxMemResize(adjointSweep, rkY, rkY.size() + 4 * (size_t)nBase);
      double *y4 = &rkY[rkOff[n]], h = st.dt;
      rk4sCtxScope _cx(&drec, n, ind);
      rk4sDelayStep _ds(ind, st.t, h);
      for (int b = 0; b < nBase; ++b) y4[b] = st.y[b];
      fEval(st.t, y4, k1);
      for (int b = 0; b < nBase; ++b) y4[nBase + b] = st.y[b] + 0.5 * h * k1[b];
      fEval(st.t + 0.5 * h, y4 + nBase, k2);
      for (int b = 0; b < nBase; ++b) y4[2 * nBase + b] = st.y[b] + 0.5 * h * k2[b];
      fEval(st.t + 0.5 * h, y4 + 2 * nBase, k3);
      for (int b = 0; b < nBase; ++b) y4[3 * nBase + b] = st.y[b] + h * k3[b];
    }
    infSet(-1);
    static const double rkC[4] = {0.0, 0.5, 0.5, 1.0}, abC[1] = {0.0};
    // every step's stages into drec.a (an AB step: its start state, an RK4 step: its 4 stages), which the
    // arrival state reads
    rxMemAssign(adjointSweep, drec.aOff, nStep, (size_t)0);
    size_t nA = 0;
    for (size_t n = 0; n < nStep; ++n) { drec.aOff[n] = nA; nA += (rkOff[n] == SIZE_MAX ? 1 : 4) * (size_t)nBase; }
    rxMemAssign(adjointSweep, drec.a, nA, 0.0);
    for (size_t n = 0; n < nStep; ++n) {
      if (rkOff[n] == SIZE_MAX) std::copy(abAdjSteps[n].y.begin(), abAdjSteps[n].y.begin() + nBase, drec.a.begin() + drec.aOff[n]);
      else std::copy(rkY.begin() + rkOff[n], rkY.begin() + rkOff[n] + 4 * (size_t)nBase, drec.a.begin() + drec.aOff[n]);
    }
    dde.init(op, ind, cSub, drec, nBase, np, eff, ddeA, [&](size_t n) { return (const double *)&drec.a[drec.aOff[n]]; },
             [&](size_t n, const double **c) { *c = rkOff[n] == SIZE_MAX ? abC : rkC; return rkOff[n] == SIZE_MAX ? 1 : 4; });
    dde.initExact(op, ind, cSub, fxOff, fpOff, eff, ddeA,
                  [&](size_t n) { return rkOff[n] == SIZE_MAX ? 1 : 4; },
                  [&](size_t n, int i) { return rkOff[n] == SIZE_MAX ? 0.0 : rkC[i]; },
                  [&](size_t n, int i) { return (const double *)&drec.a[drec.aOff[n] + (size_t)i * nBase]; });
    // the jump of each bolus, replace and multiply that opens a call, for its delayed arrival
    for (size_t c = 0; (dde.hasDtau || dde.dlagOff >= 0) && c < nCalls; ++c) for (const abJump &E : callEv[c]) {
      if (E.type != 0 && E.type != 5 && E.type != 6) continue;
      rk4s_dose d; d.step = abAdjCalls[c].stepBegin; d.cmt = E.cmt; d.type = E.type; d.idx = E.rec;
      d.jy = E.xp.empty() ? E.amtF : E.xp[E.cmt] - E.xm[E.cmt];
      ddeDoses.push_back(d);
    }
  }
  std::vector<double> ddeV(nBase), ddeW(nBase);
  // dde.f(g, v): v (nBase) through a vector of the helper's kind
  auto ddeOn = [&](double *v, void (*fn)(rk4s_dde &, size_t, std::vector<double> &, std::vector<double> &), size_t g) {
    if (!dde.active) return;
    for (int b = 0; b < nBase; ++b) ddeV[b] = v[b];
    fn(dde, g, ddeV, mu);
    for (int b = 0; b < nBase; ++b) v[b] = ddeV[b];
  };
  auto ddeEnd = [](rk4s_dde &d, size_t g, std::vector<double> &v, std::vector<double> &m) { d.endState(g, v, m); };
  auto ddeStart = [](rk4s_dde &d, size_t g, std::vector<double> &v, std::vector<double> &) {
    d.startState(g, v); d.applyStep(g, v);
  };
  // the events `ev` at time t, last first: a bolus adds its modeled-F dual
  // mu += amt*dF/dp*lam and alag transversality mu += -F*amt*dlag/dp*(lam^T
  // F_X[:,c]) with F_X at the post-event state yPost; reset adds the
  // initial-condition term, then 0; replace[c] -> 0; multiply[c] *= factor
  auto abJumpT = [&](const std::vector<abJump> &ev, double t, const double *yPost,
                     double *cost, double *muP) {
    for (size_t e = ev.size(); e-- > 0;) {
      const abJump &E = ev[e];
      if (E.type == 0) {
        std::vector<double> _y(yPost, yPost + nBase);
        if (op->adjDfOff >= 0) {
          const double *dF = abAt(E, t, _y.data(), op->adjDfOff);
          for (int p = 0; p < np; ++p) muP[p] += E.factor * dF[E.cmt * np + p] * cost[E.cmt];
        }
        if (op->adjDlagOff >= 0 && !abLagT(E, t, cost, muP)) {
          const double *q = abAt(E, t, _y.data(), op->adjDlagOff);   // no x-: exact for a linear f only
          const std::vector<double> dlag(q, q + (size_t)nBase * np);
          const double *fx, *fp; abEval(t, _y.data(), &fx, &fp);
          double sc = 0.0;
          for (int b = 0; b < nBase; ++b) sc += cost[b] * fx[b * nBase + E.cmt];
          for (int p = 0; p < np; ++p) muP[p] += -E.amtF * dlag[E.cmt * np + p] * sc;
        }
      }
      else if (E.type == 11) {                    // compartment off: y_c := its initial value
        cost[E.cmt] = 0.0;
      }
      else if (E.type == 3) {
        rk4sAddIni(rk4sIniBlock(dx0P, E.ini, nBase, np), cost, muP, nBase, np);
        for (int b = 0; b < nBase; ++b) cost[b] = 0.0;
      } else if (E.type == 5 || E.type == 6) {
        abLagT(E, t, cost, muP);   // costate of x+, before it is cut or scaled
        // value v = F*raw: mu += cost[c] * dv/dp (raw*dF/dp, times y[c]- for a multiply)
        if (op->adjDfOff >= 0) {
          std::vector<double> _y(yPost, yPost + nBase);
          const double *dF = abAt(E, t, _y.data(), op->adjDfOff);
          double sc = (E.type == 6 ? E.pre : 1.0) * E.raw * cost[E.cmt];
          for (int p = 0; p < np; ++p) muP[p] += sc * dF[E.cmt * np + p];
        }
        if (E.type == 5) cost[E.cmt] = 0.0;
        else cost[E.cmt] *= E.factor;
      }
    }
  };
  std::vector<double> endCostate(nBase), lam, seedV(nBase);
  // The backward from observation record i for nk starting costates: seedOf(k, lam) fills the costate of the
  // observed state (e_k, or a seed callback's covector), put(k, mu) takes its gradient (np)
  auto obsSweep = [&](int i, int nk, auto &&seedOf, auto &&put) {
    double ti = ind->timeThread[ind->ix[i]];
    int cObs = -1;
    for (int c = (int)abAdjCalls.size() - 1; c >= 0; --c) { if (fabs(abAdjCalls[c].t1 - ti) < 1e-9) { cObs = c; break; } }
    double *out = getSolve(i);
    // the events at ti the observation reads: those in the records before it, in the
    // order tieOrder set, not every record at ti; out is the state after them
    cxRec(i);
    std::vector<abJump> obsEv = abEventsAt(ti, i, true, out);
    for (int k = 0; k < nk; ++k) {
      std::fill(mu.begin(), mu.end(), 0.0);
      seedOf(k, seedV.data());
      if (cObs >= 0) {
        std::copy(seedV.begin(), seedV.end(), endCostate.begin());
        // an observation at an event time reads the state after the jumps recorded
        // before it
        cxRec(i);
        abJumpT(obsEv, ti, out, endCostate.data(), mu.data());
        if (dde.active) {
          for (int b = 0; b < nBase; ++b) ddeV[b] = endCostate[b];
          dde.beginSweep(abAdjCalls[cObs].stepEnd, ddeV);
        }
        for (int c = cObs; c >= 0; --c) {
          const abRecCall &call = abAdjCalls[c];
          cxSet(c);
          int M = (int)(call.stepEnd - call.stepBegin), ord = call.order;
          const double *cc = ab_coef[ord - 1];
          lam.assign((size_t)(M + 1) * nBase, 0.0);
          for (int b = 0; b < nBase; ++b) lam[(size_t)M * nBase + b] = endCostate[b];
          for (int j = M - 1; j >= 0; --j) {
            size_t g = call.stepBegin + j;
            const abRecStep &st = abAdjSteps[g];
            ddeOn(&lam[(size_t)(j + 1) * nBase], ddeEnd, g);   // the history's cotangent of the step's end
            const double *lamOut = &lam[(size_t)(j + 1) * nBase];
            double *lamJ = &lam[(size_t)j * nBase];
            if (st.isRK4) {
              rk4T(g, st.y.data(), st.t, st.dt, lamOut, lamJ);
            } else {
              for (int ii = 0; ii < ord; ++ii) {
                const abRecStep &sh = abAdjSteps[g - ii];      // history point p_{j-ii}
                const double *fx, *fp;
                {
                  rk4sDelayStep _ds(ind, sh.t, sh.dt);           // read at the start of its own step
                  abEval(sh.t, sh.y.data(), &fx, &fp);
                }
                if (dde.exact) {
                  for (int a = 0; a < nBase; ++a) ddeW[a] = st.dt * cc[ii] * lamOut[a];
                  dde.stage(g - ii, 0, ddeW.data(), mu);
                }
                double *lamTgt = &lam[(size_t)(j - ii) * nBase];
                for (int b = 0; b < nBase; ++b) { double s = 0; for (int a = 0; a < nBase; ++a) s += fx[a * nBase + b] * lamOut[a]; lamTgt[b] += st.dt * cc[ii] * s; }
                if (ii == 0) for (int b = 0; b < nBase; ++b) lamTgt[b] += lamOut[b];  // + identity from p_j
                for (int p = 0; p < np; ++p) { double s = 0; for (int a = 0; a < nBase; ++a) s += fp[a * np + p] * lamOut[a]; mu[p] += st.dt * cc[ii] * s; }
              }
            }
            ddeOn(lamJ, ddeStart, g);   // ... and of its start, complete once the step is reversed
          }
          for (int b = 0; b < nBase; ++b) endCostate[b] = lam[b];  // costate of call c's start
          // the jumps at t0_c -> costate of the pre-event state (call c-1's end, or
          // the initial conditions for call 0)
          abJumpT(callEv[c], call.t0, callY[c], endCostate.data(), mu.data());
        }
        dde.applyDoseJumps(mu, ddeDoses);
        rk4sAddIni(rk4sIniBlock(dx0P, ini0, nBase, np), endCostate.data(), mu.data(), nBase, np);   // window start t0
      } else {
        // no call ends at ti: the observation is at t0, or at a reset (abs does not
        // integrate up to a reset).  It reads the initial conditions after the
        // jumps recorded before it.
        std::copy(seedV.begin(), seedV.end(), endCostate.begin());
        cxRec(i);
        abJumpT(obsEv, ti, out, endCostate.data(), mu.data());
        rk4sAddIni(rk4sIniBlock(dx0P, rk4sResetsTo(ind, i), nBase, np), endCostate.data(), mu.data(), nBase, np);
      }
      put(k, mu.data());
    }
  };
  if (rk4sSeedActive()) {
    // Seeded (.rxAdjointSeeded()): every term is linear in the costate, so the backward from each
    // observation starts at its covector and the gradients add up.  ok[cSub] is set by rk4sSeedRun().
    auto runSet = [&](const std::vector<int> &obsI, const rxAdjVec &cv, std::vector<double> &g) {
      std::fill(g.begin(), g.end(), 0.0);
      for (int o = (int)obsI.size() - 1; o >= 0; --o) {
        const double *c = &cv[(size_t)o * nBase];
        bool any = false;
        for (int j = 0; j < nBase; ++j) any = any || c[j] != 0.0;
        if (!any) continue;
        obsSweep(obsI[o], 1, [&](int, double *l) { std::copy(c, c + nBase, l); },
                 [&](int, const double *r) { for (int p = 0; p < np; ++p) g[p] += r[p]; });
      }
    };
    auto runSets = [&](const std::vector<int> &obsI, const std::vector<const double *> &cvs, double *g) {
      rxAdjVec cv((size_t)obsI.size() * nBase);
      std::vector<double> gk(np);
      for (size_t k = 0; k < cvs.size(); ++k) {
        std::copy(cvs[k], cvs[k] + cv.size(), cv.begin());
        runSet(obsI, cv, gk);
        std::copy(gk.begin(), gk.end(), g + k * np);
      }
    };
    rk4sSeedRun(op, ind, cSub, nBase, np, NULL, runSet, runSets, false);
  } else {
    for (int i = 0; i < ind->n_all_times; ++i) {
      if (!isObs(getEvid(ind, ind->ix[i]))) continue;
      double *out = getSolve(i);
      obsSweep(i, nBase, [&](int k, double *l) { for (int j = 0; j < nBase; ++j) l[j] = (j == k) ? 1.0 : 0.0; },
               [&](int k, const double *r) { for (int p = 0; p < np; ++p) out[sensOff + k * np + p] = r[p]; });
    }
  }
  cxSet(-1);
}

extern "C" void ind_ab_adj(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis) {
  rx_solving_options *op = rx->op;
  int neq[2]; neq[0] = op->neq; neq[1] = 0;
  ind_ab_adj_0(rx, op, solveid, neq, c_dydt, u_inis);
}

extern "C" void par_ab_adj(rx_solve *rx) {
  // Parallel across subjects: the recording buffers (abAdjSteps/abAdjCalls) are
  // thread_local and each subject uses its own ind->lhs / getSolve storage, so
  // distinct subjects never alias (bit-identical to serial).
  rx_solving_options *op = &op_global;
#ifdef _OPENMP
  int cores = op->cores;
#else
  int cores = 1;
#endif
  int nsolve = (int)(rx->nsim * rx->nsub);
  int displayProgress = (op->nDisplayProgress <= nsolve);
  clock_t t0 = clock();
  int curTick = 0, cur = 0, abort = 0;
  uint32_t seed0 = getRxSeed1(cores);
#ifdef _OPENMP
#pragma omp parallel for num_threads(op->cores) schedule(dynamic,1)
#endif
  for (int solveid = 0; solveid < nsolve; solveid++) {
    int localAbort;
#pragma omp atomic read
    localAbort = abort;
    if (localAbort == 0) {
      // rx->ordId walks positions (sortIds); the drivers take subject ids.
      int _id = rx->ordId[solveid] - 1;
      setSeedEng1(seed0 + _id);
      int neq[2]; neq[0] = op->neq; neq[1] = 0;
      RX_PAR_SUBJECT(rx, op, _id, ind_ab_adj_0(rx, op, _id, neq, dydt, update_inis);)
      if (displayProgress) {
#pragma omp critical
        cur++;
#ifdef _OPENMP
        if (omp_get_thread_num() == 0)
#endif
        {
          curTick = par_progress(cur, nsolve, curTick, cores, t0, 0);
          int la2;
#pragma omp atomic read
          la2 = abort;
          if (la2 == 0 && checkInterrupt()) { int nA = 1;
#pragma omp atomic write
            abort = nA; }
        }
      }
    }
  }
  setRxSeedFinal(seed0 + (uint32_t)nsolve);
  if (abort == 1) { op->abort = 1; par_progress(cur, nsolve, curTick, cores, t0, 1); }
  else if (displayProgress && curTick < 50) par_progress(nsolve, nsolve, curTick, cores, t0, 0);
}

#endif // IN_PAR_SOLVE
