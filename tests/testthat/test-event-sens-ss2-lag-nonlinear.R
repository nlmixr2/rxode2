rxTest({
  # A classic EVID 120 (ss = 2) record lands at its lagged time as a whole: on a nonlinear model the forward event
  # sensitivities of a lag that reads an eta take the exact jump f(x-) - f(x+), not the added regimen's -f(x_ss) (#2428)
  .txt <- function(nl) {
    paste0(
      "param(tka, tcl, tv, eka, ecl)\n",
      "d/dt(depot) = -exp(tka+eka)*depot\n",
      "d/dt(central) = exp(tka+eka)*depot - exp(tcl+ecl-tv)*central",
      if (nl) "*(1 + central/(50 + central))" else "",
      "\nalag(depot) = exp(-0.3 + eka)\n"
    )
  }
  .p <- c(tka = 0.3, tcl = 1, tv = 3, eka = 0.1, ecl = -0.05)
  .tl <- list(atol = 1e-12, rtol = 1e-12, ssAtol = 1e-12, ssRtol = 1e-12, maxSS = 100000L)
  .ev <- function(evid) {
    .obs <- c(1, 4, 7, 8, 12, 20)
    .d <- rbind(
      data.frame(time = 0, amt = 100, ii = 0, evid = 101),
      data.frame(time = 6, amt = 50, ii = 12, evid = evid),
      data.frame(time = .obs, amt = NA, ii = NA, evid = 0)
    )
    .d[order(.d$time, .d$evid == 0), ]
  }
  .check <- function(nl, evid) {
    .fw <- rxode2(.txt(nl), calcSens = c("eka", "ecl"))
    .pl <- rxode2(.txt(nl))
    .d <- .ev(evid)
    .s <- as.data.frame(do.call(
      rxSolve,
      c(list(.fw, .p, .d, atolSens = 1e-12, rtolSens = 1e-12, ssAtolSens = 1e-12, ssRtolSens = 1e-12), .tl)
    ))
    .f <- function(q) as.matrix(as.data.frame(do.call(rxSolve, c(list(.pl, q, .d), .tl)))[, c("depot", "central")])
    for (.e in c("eka", "ecl")) {
      .a <- .p
      .b <- .p
      .a[.e] <- .a[.e] + 1e-4
      .b[.e] <- .b[.e] - 1e-4
      .fd <- (.f(.a) - .f(.b)) / 2e-4
      .fs <- as.matrix(.s[, paste0("rx__sens_", c("depot", "central"), "_BY_", .e, "__")])
      expect_lt(max(abs(.fs - .fd)) / max(abs(.fd)), 1e-6)
    }
  }

  test_that("forward event sensitivities after a lagged classic ss = 2 bolus on a nonlinear model (#2428)", {
    .check(TRUE, 120)
    .check(FALSE, 120)
    .check(TRUE, 110)
  })
})
