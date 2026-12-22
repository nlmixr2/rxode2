rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The breaking-point jump of a delay() sensitivity, for each way a dose
  # record can be written (#2571)
  .ode <- "
    tau <- exp(ltau)
    alag(central) <- exp(tlag)
    dur(central) <- exp(ld)
    d/dt(depot)   = -ka * depot
    d/dt(central) =  ka * depot - cl / v * central - kd * delay(central, tau)
  "
  .pars <- c(ka = 0.5, cl = 0.2, v = 10, kd = 0.05, tlag = log(0.5), ltau = log(1.5), ld = log(1.2))
  .par <- c("tlag", "ltau", "ld")
  .sens <- paste0("rx__sens_central_BY_", .par, "__")
  .obs <- c(5.6, 6.3, 7.2, 7.9, 8.7, 9.4, 10.2, 11.3)
  .ev <- et(amt = 100, time = 0, cmt = "depot") |>
    et(amt = 100, time = 5, cmt = "central") |>
    et(.obs)
  .m0 <- rxode2(.ode)
  .m <- rxode2(.ode, calcSens = .par)
  .solve <- function(ev, mod = .m, pars = .pars) {
    as.data.frame(rxSolve(mod, events = ev, params = pars, atol = 1e-12, rtol = 1e-12, checkModeledRateDur = FALSE))
  }
  .ref <- .solve(.ev)
  .same <- function(ev, ref = .ref) {
    .s <- .solve(ev)
    expect_equal(.s$central, ref$central, tolerance = 1e-8)
    expect_equal(as.matrix(.s[.sens]), as.matrix(ref[.sens]), tolerance = 1e-8)
  }
  # classic records: state 1 = depot, state 2 = central
  .classic <- function(evid = c(101, 201)) {
    data.frame(time = c(0, 5, .obs), amt = c(100, 100, rep(NA, 8)), evid = c(evid, rep(0, 8)))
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

  test_that("a table translated by etTrans() is solved as it is, with a warning (#2571)", {
    .cov <- as.data.frame(.ev)
    .cov$kd <- 0.05 # constant, so kept only in the class attribute
    .p <- .pars[names(.pars) != "kd"]
    .f <- function(ev) {
      as.data.frame(rxSolve(.m, events = ev, params = .p, method = "dop853", checkModeledRateDur = FALSE))
    }
    .tr <- etTrans(.cov, .m, checkModeledRateDur = FALSE)
    expect_warning(.s <- .f(.tr), class = "rxDelaySensJumpTranslated")
    expect_equal(.s$central, .f(.cov)$central, tolerance = 1e-4)
    # once per solve, also when the solve recurses for the Jacobian
    .n <- 0
    withCallingHandlers(
      .solve(etTrans(.ev, .m, checkModeledRateDur = FALSE)),
      rxDelaySensJumpTranslated = function(w) {
        .n <<- .n + 1
        invokeRestart("muffleWarning")
      }
    )
    expect_equal(.n, 1)
    # no dose into the delayed state
    .tr <- etTrans(et(amt = 100, time = 0, cmt = "depot") |> et(.obs), .m)
    expect_no_warning(.solve(.tr))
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

  test_that("an infusion moves no delay() jump, and its sensitivities are exact (#2571)", {
    # y stays continuous, so no breaking-point jump is needed
    .evi <- et(amt = 100, time = 0, cmt = "depot") |>
      et(amt = 100, time = 5, cmt = "central", rate = -2) |>
      et(.obs)
    .s <- .solve(.evi)
    for (.i in seq_along(.par)) {
      .d <- function(h) {
        .pu <- .pd <- .pars
        .pu[.par[.i]] <- .pu[.par[.i]] + h
        .pd[.par[.i]] <- .pd[.par[.i]] - h
        (.solve(.evi, .m0, .pu)$central - .solve(.evi, .m0, .pd)$central) / (2 * h)
      }
      .fd <- (4 * .d(5e-4) - .d(1e-3)) / 3
      expect_lt(max(abs(.s[[.sens[.i]]] - .fd)) / max(abs(.fd)), 1e-4, label = .par[.i])
    }
  })

  test_that("sensitivities of a transitDose() model are refused (#2571)", {
    expect_error(rxode2(paste0("transitDose(central)\n", .ode), calcSens = "ltau"), "transitDose")
  })
})
