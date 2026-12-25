# The jumps of the eta tangents at the dosing records (helper-adjoint-tangent-jump.R): what each modifier reads, and records during an infusion
rxTest({
  .t0 <- c("tcl", "tvm")
  .E <- c("eta.cl", "eta.F")
  .EL <- c(.E, "eta.lag")
  .FL <- c(.t0, "tF", "tlag", .EL)
  .m <- paste0(.tjOne, .tjF, .tjL)

  test_that("rate() and dur() on one compartment have their own derivatives in every engine", {
    .txt <- paste0(.tjOne, .tjR, .tjD)
    .ev <- .tjEv(et(amt = 100, cmt = "cent", rate = -1) |> et(amt = 60, time = 5, cmt = "cent", rate = -2))
    .cs <- c("tcl", "trate", "tdur")
    .s <- .tjSolve(rxode2(.txt, calcSens = .cs), .tjP, .ev)
    .s <- .s[.s$time %in% .tjObs, ]
    .ref <- vapply(.cs, function(n) sum(.s[[sprintf("rx__sens_cent_BY_%s__", n)]]), 0, USE.NAMES = FALSE)
    .ev$id <- 1L
    for (.me in c("liblsodaadj", "dop853s", "ros4s")) {
      .g <- do.call(
        rxSolveAdjointSeeded,
        c(
          list(.txt, .ev, .tjP, .cs, list(list(matrix(1, length(.tjObs), 1))), method = .me),
          .tjCtl
        )
      )
      expect_equal(as.integer(.g$ok), 1L, info = .me)
      expect_lt(.tjErr(.g$grad[[1]][1, ], .ref), 1e-7, label = .me)
    }
    .e <- c(.EL, "eta.r", "eta.d")
    .tjExpect(
      "tangents, both",
      paste0(.m, .tjR, .tjD),
      .e,
      c(.t0, "tF", "tlag", "trate", "tdur", .e),
      .tjEv(et(amt = 100, cmt = "cent", rate = -1) |> et(amt = 60, time = 5, cmt = "cent", rate = -2)),
      fd = TRUE
    )
  })

  test_that("an f() that reads time: right without a lag, and with one, for the states and the tangents", {
    .ft <- "\nf(cent) <- exp(tF + eta.F - 0.05 * t)"
    .mix <- .tjEv(et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent", rate = 35))
    .tjExpect("no lag", paste0(.tjOne, .ft), .E, c(.t0, "tF", .E), .mix, fd = TRUE)
    .cs <- c("tcl", "tF", "tlag")
    .m1 <- rxode2(paste0(.tjOne, .ft, .tjL))
    .y <- function(n, d) {
      .p <- .tjP
      .p[n] <- .p[n] + d
      .s <- .tjSolve(.m1, .p, .mix)
      sum(.s$cent[.s$time %in% .tjObs])
    }
    .h <- 2e-3
    .fd <- vapply(.cs, function(n) (.y(n, -2 * .h) - 8 * .y(n, -.h) + 8 * .y(n, .h) - .y(n, 2 * .h)) / (12 * .h), 0)
    .ev <- .mix
    .ev$id <- 1L
    for (.me in c("liblsodaadj", "dop853s")) {
      .g <- do.call(
        rxSolveAdjointSeeded,
        c(
          list(paste0(.tjOne, .ft, .tjL), .ev, .tjP, .cs, list(list(matrix(1, length(.tjObs), 1))), method = .me),
          .tjCtl
        )
      )
      expect_equal(as.integer(.g$ok), 1L, info = .me)
      expect_lt(.tjErr(.g$grad[[1]][1, ], unname(.fd)), 1e-7, label = .me)
    }
    .tjExpect("lag", paste0(.tjOne, .ft, .tjL), .EL, .FL, .mix, fd = TRUE)
    # a fixed rate or a modeled infusion reads f() at the time of its record: no term, nothing to decline
    .r <- .tjBoth(paste0(.tjOne, .ft, .tjL), .EL, .FL, .tjEv(et(amt = 60, time = 5, cmt = "cent", rate = 35)))
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$ref), 1e-7)
  })

  test_that("an alag() that reads the dose history, with its eta among the tangents", {
    # (the states' own gradient: test-adjoint-alag-dose-history.R)
    .tjExpect(
      "history",
      paste0(.tjOne, "\nalag(cent) <- exp(tlag + eta.lag + 0.002 * dose0())"),
      "eta.lag",
      c("tcl", "tlag", "eta.lag"),
      .tjEv(et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent")),
      me = "liblsodaadj" # (the one-step methods refuse such a model)
    )
  })

  test_that("a lagged replace or multiply during an infusion whose rate a parameter moves", {
    # the tangents jump by L_a (g - 1) R there, so its derivative has R_p: f() of a fixed duration, rate() and dur()
    .r5 <- function(e) et(e, amt = 10, time = 2, cmt = "cent", evid = 5)
    .r6 <- function(e) et(e, amt = 0.5, time = 2, cmt = "cent", evid = 6)
    .fix <- et(amt = 100, cmt = "cent", dur = 5)
    .two <- et(.fix, amt = 60, time = 1, cmt = "cent", dur = 4)
    .p <- .tjP
    .p["tdur"] <- log(5)
    .er <- c(.EL, "eta.r")
    .ed <- c(.EL, "eta.d")
    .csR <- c(.t0, "tF", "tlag", "trate", .er)
    .csD <- c(.t0, "tF", "tlag", "tdur", .ed)
    .mr <- et(amt = 200, cmt = "cent", rate = -1)
    .md <- et(amt = 100, cmt = "cent", rate = -2)
    .tjExpect("replace, duration", .m, .EL, .FL, .tjEv(.r5(.fix)), fd = TRUE)
    .tjExpect("multiply, duration", .m, .EL, .FL, .tjEv(.r6(.fix)), fd = TRUE)
    .tjExpect("replace, two infusions", .m, .EL, .FL, .tjEv(.r5(.two)), fd = TRUE)
    .tjExpect("replace, rate()", paste0(.m, .tjR), .er, .csR, .tjEv(.r5(.mr)), fd = TRUE)
    .tjExpect("multiply, dur()", paste0(.m, .tjD), .ed, .csD, .tjEv(.r6(.md)), p = .p, fd = TRUE)
    # not an infusion that a reset has ended, nor one that starts or stops later at the same time
    .cut <- et(.fix, time = 1, evid = 3)
    .tjExpect("multiply after a reset", .m, .EL, .FL, .tjEv(.r6(et(.cut, amt = 50, time = 1.5, cmt = "cent"))))
    .tjExpect("start after it", .m, .EL, .FL, .tjEv(et(.r5(.fix), amt = 60, time = 2, cmt = "cent", dur = 3)))
    # an eta in the lag only, a theta in the rate
    .b <- paste0(.tjOne, "\nf(cent) <- exp(tF)", .tjL)
    .tjExpect("theta in f()", .b, "eta.lag", c(.t0, "tF", "tlag", "eta.lag"), .tjEv(.r5(.fix)), fd = TRUE)
  })
})
