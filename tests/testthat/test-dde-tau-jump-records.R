rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The breaking-point jump of a delay() sensitivity, for each way a dose
  # record can be written (#2571)
  .ode <- .ddeJumpOde
  .pars <- .ddeJumpPars
  .par <- .ddeJumpPar
  .sens <- paste0("rx__sens_central_BY_", .par, "__")
  .obs <- .ddeJumpObs
  .classic <- .ddeJumpClassic
  .m <- rxode2(.ode, calcSens = .par)
  .solve <- function(ev, mod = .m, pars = .pars) .ddeJumpSolve(ev, mod, pars)
  .ev <- et(amt = 100, time = 0, cmt = "depot") |>
    et(amt = 100, time = 5, cmt = "central") |>
    et(.obs)
  .ref <- .solve(.ev)
  .same <- function(ev, ref = .ref) {
    .s <- .solve(ev)
    expect_equal(.s$central, ref$central, tolerance = 1e-8)
    expect_equal(as.matrix(.s[.sens]), as.matrix(ref[.sens]), tolerance = 1e-8)
  }

  test_that("the delay() jump reads the compartment and amount aliases (#2571)", {
    .d <- as.data.frame(.ev)
    for (.a in c("state", "var", "ytype", "STATE")) {
      .d2 <- .d
      names(.d2)[names(.d2) == "cmt"] <- .a
      .same(.d2)
    }
    .d2 <- .d
    .d2$cmt <- ifelse(.d$cmt %in% "depot", 1, 2)
    names(.d2)[names(.d2) == "cmt"] <- "ytype"
    .same(.d2)
    # no evid column: a nonzero 'value' is the dose
    .d2 <- .d[, c("time", "cmt", "amt")]
    names(.d2)[3] <- "value"
    .same(.d2)
  })

  test_that("the delay() jump reads classic evid >= 100 records (#2571)", {
    .same(.classic())
    # next to a NONMEM-style record with a numeric cmt
    .d <- .classic(c(101, 1))
    .d$cmt <- 2
    .same(.d)
    # a classic infusion (start and stop) moves no jump
    .d <- .classic(c(101, 10201))
    .d <- rbind(.d, data.frame(time = 7, amt = -100, evid = 10201))
    .same(.d, .solve(et(amt = 100, cmt = "depot") |> et(amt = 200, time = 5, rate = 100, cmt = "central") |> et(.obs)))
  })

  test_that("the delay() jump reads a deSolve event table (#2571)", {
    .d <- data.frame(
      time = c(0, 5, .obs),
      var = c("depot", "central", rep("central", 8)),
      value = c(100, 100, rep(0, 8)),
      method = c(2, 2, rep(0, 8)) # 2 = add
    )
    .same(.d)
    # method 0 is an observation, whatever its value
    .d$value[-(1:2)] <- 3
    .same(.d)
    expect_equal(
      unname(.rxDelayJumpMethodEvid(c("add", "2", "Replace", "1", "multiply", "3", "0"))),
      c(1, 1, 5, 5, 6, 6, NA)
    )
  })

  test_that("the delay() jump reads a cmt of 0 or NA as the first state (#2571)", {
    .one <- "
      tau <- exp(ltau)
      d/dt(central) = -cl / v * central - kd * delay(central, tau)
    "
    .m1 <- rxode2(.one, calcSens = "ltau")
    .d <- data.frame(time = c(0, .obs), amt = c(100, rep(NA, 8)), evid = c(1, rep(0, 8)), cmt = 1)
    .r <- .solve(.d, .m1)
    expect_gt(max(abs(.r$rx__sens_central_BY_ltau__)), 1)
    for (.cmt in c(0, NA)) {
      .d$cmt <- .cmt
      expect_equal(.solve(.d, .m1)$rx__sens_central_BY_ltau__, .r$rx__sens_central_BY_ltau__, tolerance = 1e-8)
    }
  })

  test_that("the delay() jump reads numeric data with endpoints, addl or an evid 0 dose (#2571)", {
    .end <- rxode2(paste0(.ode, "\n cp <- central / v\n cmt(cp)\n dvid(2, 3)"), calcSens = .par)
    .n <- as.data.frame(.ev)
    .n$ytype <- c(1, 2, rep(3, 8)) # 3 is cp, not the first sensitivity state
    .n$cmt <- NULL
    .s <- .solve(.n, .end)
    expect_equal(as.matrix(.s[.sens]), as.matrix(.ref[.sens]), tolerance = 1e-8)
    .map <- .rxDelaySensJumpMap(.end, .par)
    .cmtOf <- function(ev) {
      .e <- as.data.frame(etTrans(ev, .end, checkModeledRateDur = FALSE))
      .e$CMT[.e$EVID == 0]
    }
    expect_equal(.cmtOf(.rxDelaySensJumpEvents(.map$jumpMap, .map$st, .n)), .cmtOf(.n))
    # without an evid column
    .n$evid <- NULL
    .s <- .solve(.n, .end)
    expect_equal(as.matrix(.s[.sens]), as.matrix(.ref[.sens]), tolerance = 1e-8)
    # a number past every compartment on an observation, and one turned off
    .n <- .classic(c(1, 1))
    .n$cmt <- c(1, 2, rep(9, 8))
    .same(.n)
    .n$evid[10] <- 2
    .n$cmt[10] <- -1
    expect_equal(as.matrix(.solve(.n)[1:7, .sens]), as.matrix(.ref[1:7, .sens]), tolerance = 1e-8)
    # addl of a numeric table
    .a <- et(amt = 100, time = 5, cmt = "central", addl = 2, ii = 1.3) |> et(.obs)
    .n <- as.data.frame(.a)
    .n$cmt <- 2
    .same(.n, .solve(.a))
    # an evid 0 record with an amount and no dv is a dose, with mdv 0 as well
    .n <- .classic(c(1, 0))
    .n$dv <- c(NA, NA, rep(1, 8))
    .n$mdv <- c(1, 0, rep(0, 8))
    for (.cmt in list(c("depot", rep("central", 9)), c(1, rep(2, 9)))) {
      .n$cmt <- .cmt
      suppressWarnings(.same(.n))
    }
  })

  test_that("a numeric cmt gives the second-order delay() jump of a named one (#2571)", {
    .m2 <- rxode2(
      "
      tau <- exp(ltau)
      d/dt(depot)   = -ka * depot
      d/dt(central) =  ka * depot - kd * delay(central, tau)
    ",
      calcSens = "ltau",
      calcSens2 = "ltau"
    )
    # (the mirrored doses only, as the solve itself is slow)
    .map <- .rxDelaySensJumpMap(.m2, "ltau")
    .map2 <- .rxDelaySensJump2Map(.m2)
    .f <- function(ev) {
      .e <- .rxDelaySensJump2Events(.map2, .rxDelaySensJumpEvents(.map$jumpMap, .map$st, ev), .pars)
      .e[.e$evid %in% 1, c("time", "cmt", "amt")]
    }
    .n <- as.data.frame(.ev)
    .r <- .f(.n)
    expect_true("rx__sens_central_BY_ltau_BY_ltau__" %in% .r$cmt)
    .n$cmt <- ifelse(.n$cmt %in% "depot", 1, 2)
    expect_equal(.f(.n), .r)
  })

  test_that("the delay() jump doses keep the order of data whose time restarts after a reset (#2571)", {
    .map <- .rxDelaySensJumpMap(.m, .par)
    for (.evid in list(c(201, 0, 3, 201, 0), c(1, 0, 3, 1, 0), c(1, 0, 4, 1, 0))) {
      .d <- data.frame(time = c(0, 6, 0, 0, 6), amt = c(100, NA, 100, 100, NA), evid = .evid, cmt = "central")
      .e <- .rxDelaySensJumpEvents(.map$jumpMap, .map$st, .d)
      expect_gt(nrow(.e), nrow(.d))
      # time goes back only on the reset, or etTrans() would sort the occasions together
      expect_true(all(.e$evid[which(diff(.e$time) < 0) + 1L] %in% c(3, 4)))
    }
  })

  test_that("the delay() jump reads the classic records of a linCmt() model (#2571)", {
    .lin <- rxode2(
      "
      cp <- linCmt(cl, v, ka)
      tau <- exp(ltau)
      d/dt(resp) = 1 - 0.1 * resp - kd * delay(resp, tau)
    ",
      calcSens = "ltau"
    )
    .nm <- .solve(et(amt = 100, time = 0, cmt = "depot") |> et(amt = 100, time = 5, cmt = "resp") |> et(.obs), .lin)
    # resp is state 1; the classic numbers follow etTrans()
    .cl <- .classic(c(201, 101))
    .cl$evid[1] <- as.data.frame(etTrans(et(amt = 1, cmt = "depot") |> et(1), .lin))$EVID[1]
    .cl <- .solve(.cl, .lin)
    expect_equal(.cl$cp, .nm$cp, tolerance = 1e-6)
    expect_equal(.cl$rx__sens_resp_BY_ltau__, .nm$rx__sens_resp_BY_ltau__, tolerance = 1e-6)
    expect_gt(max(abs(.nm$rx__sens_resp_BY_ltau__)), 1)
  })

  test_that("a replace or multiply dose into the delayed state is refused (#2571)", {
    .m0 <- rxode2(.ode)
    .dose <- function(evid, cmt) {
      et(amt = 100, time = 0, cmt = "depot") |> et(amt = 3, time = 5, cmt = cmt, evid = evid) |> et(.obs)
    }
    for (.evid in 5:6) {
      expect_error(.solve(.dose(.evid, "central")), "replace .* or multiply", class = "rxDelaySensJumpError")
      # the model without sensitivities, and a dose no delay() reads, still solve
      expect_no_error(.solve(.dose(.evid, "central"), .m0))
      .s <- .solve(.dose(.evid, "depot"))
      expect_equal(.s$central, .solve(.dose(.evid, "depot"), .m0)$central, tolerance = 1e-6)
      .f <- function(h) .solve(.dose(.evid, "depot"), .m0, .pars + h * (names(.pars) == "ltau"))$central
      .fd <- (.f(5e-4) - .f(-5e-4)) / 1e-3
      expect_lt(max(abs(.s$rx__sens_central_BY_ltau__ - .fd)) / max(abs(.fd)), 1e-4)
    }
    for (.evid in c(40201, 50201)) {
      expect_error(.solve(.classic(c(101, .evid))), class = "rxDelaySensJumpError")
    }
    .d <- as.data.frame(.dose(5, "central"))
    names(.d)[names(.d) == "cmt"] <- "state"
    expect_error(.solve(.d), class = "rxDelaySensJumpError")
    expect_no_error(.solve(.classic(c(101, 40230)))) # a turn-off
    # a record without a time is ignored
    .d <- as.data.frame(.dose(5, "central"))
    .d$time[.d$evid %in% 5] <- NA
    expect_no_error(suppressWarnings(.solve(.d)))
    # a clock time is not a missing one
    .d <- data.frame(
      DATE = "10-1-86",
      TIME = c("8:00", "13:00", "14:00", "16:00"),
      EVID = c(1, 5, 0, 0),
      AMT = c(100, 3, NA, NA),
      CMT = c("depot", "central", "central", "central")
    )
    expect_error(.solve(.d), class = "rxDelaySensJumpError")
    # deSolve: 1 = replace, 3 = multiply
    for (.method in c(1, 3)) {
      .d <- data.frame(
        time = c(0, 5, .obs),
        var = c("depot", "central", rep("central", 8)),
        value = c(100, 3, rep(0, 8)),
        method = c(2, .method, rep(0, 8))
      )
      expect_error(.solve(.d), class = "rxDelaySensJumpError")
    }
  })
})
