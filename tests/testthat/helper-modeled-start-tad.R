# Shared by test-modeled-start-tad-2630.R and test-modeled-start-tad-sens-2630.R:
# a lagged modeled rate()/dur() start reading tad0() (#2630)
.mstP0 <- c(eta_f = 0.1, tka = log(0.8))

# a one-compartment depot model with `line` (rate()/dur()/f()) and alag() `lag`
.mstTxt <- function(line, lag) {
  paste0(
    "ka <- exp(tka)\n",
    if (lag != 0) paste0("alag(depot) <- ", lag, "\n"),
    line,
    "\nd/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
  )
}

# the same model with a fixed ka, prefixed with `pre` (alag(), dur(), ...)
.mstFixed <- function(pre = "") {
  paste0(pre, "ka <- 0.8\nd/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n")
}

.mstSolve <- function(m, ev, p = .mstP0, ...) {
  as.data.frame(suppressWarnings(rxSolve(
    m,
    p,
    ev,
    atol = 1e-10,
    rtol = 1e-10,
    atolSens = 1e-10,
    rtolSens = 1e-10,
    ...
  )))
}

# `n` repeated doses every 12; the lagged regimen samples `shift` later
.mstEv <- function(rate, shift = 0, n = 60) {
  et(time = 0, amt = 100, rate = rate, cmt = "depot", addl = n - 1, ii = 12) |>
    et(seq(0.13, 12 * n, 0.37) + shift)
}

# modeled rate()/dur() lines reading tad0(), with the data rate that requests them
.mstLines <- list(
  c("dur(depot) <- exp(eta_f + 0.004*tad0())", -2),
  c("rate(depot) <- 50*exp(eta_f + 0.004*tad0())", -1),
  # 0 once the dose is in the history: a bolus, with or without the lag
  c("dur(depot) <- exp(eta_f)*2*tad0()/12", -2)
)

# Largest error of the central sensitivities in `s` against Richardson central
# differences of solve(p)$central, relative to max(1, |reference|)
.mstCdErr <- function(s, solve, p, n) {
  .d <- function(h) {
    .a <- p
    .b <- p
    .a[n] <- .a[n] + h
    .b[n] <- .b[n] - h
    (solve(.a)$central - solve(.b)$central) / (2 * h)
  }
  .ref <- (4 * .d(5e-5) - .d(1e-4)) / 3
  .fw <- s[[paste0("rx__sens_central_BY_", n, "__")]]
  max(abs(.fw - .ref)) / max(1, abs(.ref))
}
