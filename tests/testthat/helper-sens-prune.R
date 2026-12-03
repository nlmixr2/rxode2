# Shared fixtures for test-sens-prune*.R
.warf <- "
ka <- exp(tka + eta.ka); cl <- exp(tcl + eta.cl); v <- exp(tv + eta.v); q <- exp(tq); vp <- exp(tvp)
d/dt(depot) <- -ka*depot
d/dt(center) <- ka*depot - cl/v*center - q/v*center + q/vp*periph
d/dt(periph) <- q/v*center - q/vp*periph
cp <- center/v"
.warfE <- c("eta.ka", "eta.cl", "eta.v")
.warfP <- c(tka = 0.4, tcl = -2, tv = 2, tq = -1.5, tvp = 2.5, eta.ka = 0.05, eta.cl = 0.05, eta.v = 0.05)
.tr <- "
ktr <- 4/exp(tmtt + eta.mtt); cl <- exp(tcl + eta.cl); v <- exp(tv + eta.v); ke0 <- exp(tke0 + eta.ke0)
d/dt(depot) <- -ktr*depot
d/dt(t1) <- ktr*depot - ktr*t1
d/dt(t2) <- ktr*t1 - ktr*t2
d/dt(t3) <- ktr*t2 - ktr*t3
d/dt(center) <- ktr*t3 - cl/v*center
d/dt(ce) <- ke0*(center/v - ce)
cp <- center/v"
.trE <- c("eta.mtt", "eta.cl", "eta.v", "eta.ke0")
.trP <- c(tmtt = 0.5, tcl = -2, tv = 2, tke0 = -1, eta.mtt = 0.05, eta.cl = 0.05, eta.v = 0.05, eta.ke0 = 0.05)
.ev <- et(amt = 100, cmt = "depot", ii = 24, addl = 3) |> et(seq(0.25, 120, length.out = 40))
.sn <- function(st, ...) paste0("rx__sens_", st, "_BY_", paste(..., sep = "_BY_"), "__")
.sens <- function(m) grep("^rx__sens_", rxModelVars(m)$state, value = TRUE)

.build <- function(txt, e, prune, e2 = NULL) {
  withr::with_options(list(rxode2.sensPrune = prune), {
    if (is.null(e2)) rxode2(txt, calcSens = e) else rxode2(txt, calcSens = e, calcSens2 = e2)
  })
}
.cmp <- function(full, pr, p) {
  .a <- rxSolve(full, p, .ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
  .b <- rxSolve(pr, p, .ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
  .s <- .sens(pr)
  expect_true(all(.s %in% names(.b)))
  for (.c in c("cp", .s)) {
    expect_equal(.b[[.c]], .a[[.c]], tolerance = 1e-8, info = .c)
  }
}
