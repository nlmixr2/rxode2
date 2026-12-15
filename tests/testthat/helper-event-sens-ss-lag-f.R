## Shared by test-event-sens-ss-lag-dur-f-t.R and test-event-sens-lag0-f.R: a
## lagged dose into depot whose f() reads t or a linearly interpolated covariate,
## and a tight solve.  .esSsLagFEv(): one dose (steady state when ss > 0) and
## observations off every infusion start and stop.
.esSsLagFBody <- "\nalag(depot) <- lg\nd/dt(depot) <- -ka*depot\nd/dt(central) <- ka*depot - ke*central"
.esSsLagFCs <- c("lg", "tf", "ka")
.esSsLagFMod <- function(f, o) {
  .txt <- paste0("f(depot) <- ", f, .esSsLagFBody)
  if (o == 0) {
    rxode2(.txt)
  } else if (o == 1) {
    rxode2(.txt, calcSens = .esSsLagFCs)
  } else if (o == 2) {
    rxode2(.txt, calcSens = .esSsLagFCs, calcSens2 = .esSsLagFCs)
  } else {
    rxode2(.txt, calcSens = .esSsLagFCs, calcSens2 = .esSsLagFCs, calcSens3 = .esSsLagFCs)
  }
}
.esSsLagFFs <- c(t = "exp(tf + 0.02*t)", cov = "exp(tf + 0.02*WT)")
.esSsLagFP <- c(ka = 1.3, ke = 0.2, lg = 0.7, tf = 0.1)
.esSsLagFObs <- c(0.31, 1.7, 3.3, 5.2, 8.9, 10.4, 13.1) + 0.01
.esSsLagFEv <- function(ss, ii, dur, t0 = 24) {
  .n <- length(.esSsLagFObs)
  .tm <- c(t0, t0 + .esSsLagFObs)
  data.frame(
    id = 1,
    time = .tm,
    evid = c(1, rep(0, .n)),
    amt = c(100, rep(0, .n)),
    ii = c(ii, rep(0, .n)),
    ss = c(ss, rep(0, .n)),
    addl = 0,
    dur = c(dur, rep(0, .n)),
    cmt = "depot",
    WT = 70 + 1.5 * (.tm - t0)
  )
}
.esSsLagFSv <- function(m, e, p, ...) {
  as.data.frame(rxSolve(
    m,
    p,
    e,
    atol = 1e-12,
    rtol = 1e-12,
    atolSens = 1e-12,
    rtolSens = 1e-12,
    ssAtol = 1e-12,
    ssRtol = 1e-12,
    ssAtolSens = 1e-12,
    ssRtolSens = 1e-12,
    covsInterpolation = "linear",
    cores = 1,
    ...
  ))
}
