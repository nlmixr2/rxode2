rxTest({
  # A classic EVID 120 (ss = 2) record lands at its lagged time as a whole: on a nonlinear model the forward event
  # sensitivities of a lag that reads an eta take the exact jump f(x-) - f(x+), not the added regimen's -f(x_ss) (#2428)
  .txt <- function(nl, lagCmt = "depot") {
    paste0(
      "param(tka, tcl, tv, eka, ecl)\n",
      "d/dt(depot) = -exp(tka+eka)*depot\n",
      "d/dt(central) = exp(tka+eka)*depot - exp(tcl+ecl-tv)*central",
      if (nl) "*(1 + central/(50 + central))" else "",
      "\nalag(",
      lagCmt,
      ") = exp(-0.3 + eka)\n"
    )
  }
  .p <- c(tka = 0.3, tcl = 1, tv = 3, eka = 0.1, ecl = -0.05)
  .tl <- list(atol = 1e-12, rtol = 1e-12, ssAtol = 1e-12, ssRtol = 1e-12, maxSS = 100000L)
  .ev <- function(rec) {
    .obs <- c(1, 4, 7, 8, 12, 20)
    .d <- rbind(
      data.frame(time = 0, amt = 100, ii = 0, evid = 101),
      rec,
      data.frame(time = .obs, amt = NA, ii = NA, evid = 0)
    )
    .d[order(.d$time, .d$evid == 0), ]
  }
  .bolus <- function(evid) data.frame(time = 6, amt = 50, ii = 12, evid = evid)
  # a classic ss = 2 infusion into central: its start and stop records
  .inf <- data.frame(time = c(5, 7), amt = c(30, -30), ii = c(12, 0), evid = 10220)
  .check <- function(nl, rec, lagCmt = "depot", fw = NULL) {
    .fw <- if (is.null(fw)) rxode2(.txt(nl, lagCmt), calcSens = c("eka", "ecl")) else fw
    .pl <- rxode2(.txt(nl, lagCmt))
    .d <- .ev(rec)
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
    .check(TRUE, .bolus(120))
    .check(FALSE, .bolus(120))
    .check(TRUE, .bolus(110))
  })

  test_that("forward event sensitivities after a lagged classic ss = 2 infusion on a nonlinear model (#2428)", {
    .check(TRUE, .inf, "central")
    .check(FALSE, .inf, "central")
  })

  test_that("a lagged classic ss = 2 record that ends a running infusion (#2428)", {
    # the record cancels the infusion at its lagged time: that rate change takes the lag term too
    .run <- data.frame(time = c(0, 10, 6), amt = c(10, -10, 50), ii = c(0, 0, 12), evid = c(10201, 10201, 120))
    .check(TRUE, .run)
    .check(FALSE, .run)
    # and a lagged ss = 2 infusion that ends one in the same compartment
    .run2 <- rbind(.run[1:2, ], .inf)
    .check(TRUE, .run2, "central")
  })

  test_that("a lagged classic ss = 2 record that ends a running infusion, matExp() and indLin() models (#2447)", {
    # their right-hand side reads the infusion rates through IndF(), so f0(x-) takes the rates before the record
    .lin <- .txt(FALSE)
    .s <- c("eka", "ecl")
    .mk <- list(
      matExp = function(txt) rxode2(rxSensMatExp(txt, calcSens = .s)),
      indLin = function(txt) rxode2(txt, calcSens = .s, indLin = TRUE, eventSens = "jump")
    )
    .run <- data.frame(time = c(0, 10, 6), amt = c(10, -10, 50), ii = c(0, 0, 12), evid = c(10201, 10201, 120))
    .run2 <- rbind(.run[1:2, ], .inf)
    for (.m in .mk) {
      .check(FALSE, .run, fw = .m(.lin))
      .check(FALSE, .run2, "central", fw = .m(.txt(FALSE, "central")))
    }
  })
})
