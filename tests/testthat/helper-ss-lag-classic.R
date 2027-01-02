# Hand-encoded classic lagged ss infusions (rxode2#2732, #2750, #2787): a
# model with alag(), its observations, a dose row of each kind, the classic
# records etTrans() makes of a dose row, and a solve of the central amount
.ssLagMod <- function(kind) {
  .extra <- switch(kind, mrate = "rate(central) <- 20;", mdur = "dur(central) <- 3;", "")
  eval(parse(
    text = sprintf(
      "function() { ini({ cl <- 1; v <- 10 }); model({ alag(central) <- 2; %s d/dt(central) <- -cl/v*central }) }",
      .extra
    )
  ))
}
.ssLagObs <- data.frame(
  id = 1,
  time = seq(0.5, 30, by = 0.5),
  amt = 0,
  ss = 0,
  ii = 0,
  evid = 0,
  cmt = "central",
  rate = 0
)
.ssLagDose <- function(kind, amt, ss) {
  data.frame(
    id = 1,
    time = 0,
    amt = amt,
    ss = ss,
    ii = 24,
    evid = 1,
    cmt = "central",
    rate = switch(kind, drate = 20, ddur = amt / 3, mrate = -1, mdur = -2)
  )
}
# the classic records etTrans() makes of one dose row
.ssLagHand <- function(m, d) {
  .x <- as.data.frame(etTrans(rbind(d, .ssLagObs[1, ]), m))
  .x <- .x[.x$EVID >= 100, ]
  data.frame(id = 1, time = .x$TIME, amt = .x$AMT, ii = .x$II, evid = .x$EVID, cmt = "central")
}
.ssLagSolve <- function(m, d, obs, ...) {
  suppressMessages(suppressWarnings(
    rxSolve(m, rbind(d, obs), returnType = "data.frame", ...)$central
  ))
}
.ssLagHandObs <- .ssLagObs[, c("id", "time", "amt", "ii", "evid", "cmt")]
# the classic records of dose row d with its start and stop repeated by addl
.ssLagAddl <- function(m, d) {
  .h <- transform(.ssLagHand(m, d), addl = 0)
  .rep <- .h$ii == 0 & .h$evid %% 100 == 1
  .h$ii[.rep] <- 24
  .h$addl[.rep] <- 2
  .h
}
