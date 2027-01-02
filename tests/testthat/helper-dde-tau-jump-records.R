# The model, data and solve shared by the test-dde-tau-jump-*.R files (#2571):
# a delay() whose breaking point moves with tlag (alag) and ltau (the delay)
.ddeJumpOde <- "
  tau <- exp(ltau)
  alag(central) <- exp(tlag)
  dur(central) <- exp(ld)
  d/dt(depot)   = -ka * depot
  d/dt(central) =  ka * depot - cl / v * central - kd * delay(central, tau)
"
.ddeJumpPars <- c(ka = 0.5, cl = 0.2, v = 10, kd = 0.05, tlag = log(0.5), ltau = log(1.5), ld = log(1.2))
.ddeJumpPar <- c("tlag", "ltau", "ld")
.ddeJumpObs <- c(5.6, 6.3, 7.2, 7.9, 8.7, 9.4, 10.2, 11.3)

.ddeJumpSolve <- function(ev, mod, pars = .ddeJumpPars) {
  as.data.frame(rxSolve(
    mod,
    events = ev,
    params = pars,
    atol = 1e-12,
    rtol = 1e-12,
    checkModeledRateDur = FALSE
  ))
}

# classic records: state 1 = depot, state 2 = central
.ddeJumpClassic <- function(evid = c(101, 201)) {
  data.frame(time = c(0, 5, .ddeJumpObs), amt = c(100, 100, rep(NA, 8)), evid = c(evid, rep(0, 8)))
}
