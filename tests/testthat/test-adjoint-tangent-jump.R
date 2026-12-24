# The eta tangents rx_as_<state>_<eta> of a seeded solve (liblsodaadj, one-step methods) are moved at the dosing records by the event
# sensitivities (eventSens = "jump"), without dosed copies, and the sweep transposes those jumps.
rxTest({
  .tjM <- c("liblsodaadj", "dop853s")
  .tjCtl <- list(atol = 1e-12, rtol = 1e-12, maxsteps = 500000L)

  .tjOne <- "
    cl <- exp(tcl + eta.cl); v <- exp(tv)
    d/dt(cent) <- -cl / v * cent - exp(tvm) * cent / (exp(tkm) + cent)
  "
  .tjOral <- "
    ka <- exp(tka); cl <- exp(tcl + eta.cl); v <- exp(tv)
    d/dt(depot) <- -ka * depot
    d/dt(cent) <- ka * depot - cl / v * cent - exp(tvm) * cent / (exp(tkm) + cent)
  "
  .tjF <- "\nf(cent) <- exp(tF + eta.F)"
  .tjL <- "\nalag(cent) <- exp(tlag + eta.lag)"
  .tjR <- "\nrate(cent) <- exp(trate + eta.r)"
  .tjD <- "\ndur(cent) <- exp(tdur + eta.d)"
  .tjFd <- "\nf(depot) <- exp(tF + eta.F)"
  .tjLd <- "\nalag(depot) <- exp(tlag + eta.lag)"
  .tjP <- c(
    tka = 0.2,
    tcl = -1,
    tv = 1,
    tvm = 0.5,
    tkm = 2,
    tF = -0.3,
    tlag = -0.7,
    trate = log(40),
    tdur = 0.6,
    eta.cl = 0.1,
    eta.F = 0.2,
    eta.lag = 0.1,
    eta.r = 0.2,
    eta.d = -0.1
  )
  .tjObs <- c(0.25, 0.9, 1.3, 2.45, 3.1, 4.7, 6.3, 7.6, 9.1, 12.3)

  .tjSolve <- function(m, p, ev, ...) as.data.frame(do.call(rxSolve, c(list(m, p, ev, ...), .tjCtl)))

  # `base` with the tangents of `dirs` as ordinary states
  .tjText <- function(base, dirs) {
    .l <- strsplit(rxNorm(rxode2(base, calcSens = dirs)), "\n", fixed = TRUE)[[1]]
    .l <- .l[startsWith(.l, "d/dt(rx__sens_")]
    .l <- gsub("rx__sens_(.+?)_BY_(.+?)__", "rx_as_\\1_\\2", .l, perl = TRUE)
    paste(c(base, .l), collapse = "\n")
  }

  # the adjoint gradient of sum(C * (states, tangents)) and the forward second-order sensitivities' one;
  # `fd`: also central differences (not at an observation tied with a stop: a kink)
  .tjBoth <- function(base, dirs, cs, ev, tobs = .tjObs, p = .tjP, fd = FALSE, fwd2 = TRUE, me = .tjM, ...) {
    .txt <- .tjText(base, dirs)
    .st <- rxModelVars(rxode2(.txt))$state
    withr::with_seed(11, .C <- matrix(rnorm(length(tobs) * length(.st)), length(tobs)))
    .ev <- ev
    .ev$id <- 1L
    .g <- lapply(me, function(.m) {
      do.call(rxSolveAdjointSeeded, c(list(.txt, .ev, p, cs, list(list(.C)), method = .m, ...), .tjCtl))
    })
    # one row of grad per method
    .r <- list(
      ok = min(vapply(.g, function(x) as.integer(x$ok), 0L)),
      grad = do.call(rbind, lapply(.g, function(x) x$grad[[1]][1, ]))
    )
    if (fwd2) {
      .s2 <- .tjSolve(rxode2(base, calcSens = cs, calcSens2 = cs), p, ev)
      .s2 <- .s2[.s2$time %in% tobs, ]
      .col <- function(x, n) {
        if (!startsWith(x, "rx_as_")) {
          return(sprintf("rx__sens_%s_BY_%s__", x, n))
        }
        .k <- dirs[vapply(dirs, function(d) endsWith(x, paste0("_", d)), NA)]
        .j <- substr(x, 7L, nchar(x) - nchar(.k) - 1L)
        .n <- c(sprintf("rx__sens_%s_BY_%s_BY_%s__", .j, .k, n), sprintf("rx__sens_%s_BY_%s_BY_%s__", .j, n, .k))
        .n[.n %in% names(.s2)][1]
      }
      .ref <- vapply(
        cs,
        function(n) {
          sum(vapply(seq_along(.st), function(i) sum(.C[, i] * .s2[[.col(.st[i], n)]]), 0))
        },
        0
      )
      .r$ref <- unname(.ref)
    }
    if (fd) {
      .m <- rxode2(.rxAdjointExpand(.txt, cs, slots = FALSE)$text)
      .y <- function(n, d) {
        p[n] <- p[n] + d
        .s <- .tjSolve(.m, p, ev, ...)
        # (after a reset that restarts time the times come back with a rounding error)
        sum(.C * as.matrix(.s[round(.s$time, 8) %in% tobs, .st]))
      }
      .h <- 2e-3
      .r$fd <- vapply(
        cs,
        function(n) {
          (.y(n, -2 * .h) - 8 * .y(n, -.h) + 8 * .y(n, .h) - .y(n, 2 * .h)) / (12 * .h)
        },
        0,
        USE.NAMES = FALSE
      )
    }
    .r
  }
  .tjErr <- function(a, b) max(abs(sweep(rbind(a), 2, b))) / max(abs(b))
  .tjExpect <- function(nm, ..., fd = FALSE) {
    .r <- .tjBoth(..., fd = fd)
    expect_equal(as.integer(.r$ok), 1L, info = nm)
    expect_lt(.tjErr(.r$grad, .r$ref), 1e-8, label = nm)
    if (fd) expect_lt(.tjErr(.r$grad, .r$fd), 1e-7, label = paste(nm, "(differences)"))
  }
  # ok = 0 and the reason is printed, never a value
  .tjDeclined <- function(..., why) {
    rxSetSilentErr(0L)
    on.exit(rxSetSilentErr(1L))
    .o <- utils::capture.output(.r <- .tjBoth(...))
    expect_equal(as.integer(.r$ok), 0L)
    expect_true(all(is.na(.r$grad)))
    expect_true(any(grepl(why, .o, fixed = TRUE)), label = why)
  }
  .tjEv <- function(e, tobs = .tjObs) et(e, tobs)
  .t0 <- c("tcl", "tvm")
  .E <- c("eta.cl", "eta.F")
  .EL <- c(.E, "eta.lag")
  .FL <- c(.t0, "tF", "tlag", .EL)
  .m <- paste0(.tjOne, .tjF, .tjL)

  test_that("eta tangents are recognized as first-order sensitivities", {
    .z <- rxode2(.tjText(paste0(.tjOne, .tjF), .E))
    .mv <- rxModelVars(.z)
    .t <- .rxEventSensTangents(.mv$state, .mv$params, rxNorm(.z))
    expect_equal(.t$sens, c("rx_as_cent_eta.cl", "rx_as_cent_eta.F"))
    expect_equal(.t$param, .E)
    # a dosed copy: the model moves the tangents itself
    expect_null(.rxEventSensTangents(.mv$state, .mv$params, paste0(rxNorm(.z), "\nf(rx_as_cent_eta.F)=1")))
    expect_true(.rxAdjointDoseFixes()[["tanJump"]])
    expect_true(.rxAdjointDoseFixes()[["tanJumpMovingRate"]])
  })

  test_that("an eta of a tangent state that a modifier reads must be a parameter of the gradient", {
    expect_error(
      .rxAdjointExpand(.tjText(paste0(.tjOne, .tjF), .E), c("tcl", "tF"), slots = FALSE),
      "need it in 'calcSens'"
    )
    expect_error(
      .rxAdjointExpand(.tjText(paste0(.tjOne, .tjF), .E), c(.E, "tcl", "tF"), slots = FALSE),
      "must be the last"
    )
  })

  test_that("bolus and infusions, fixed and modeled, with f() and alag()", {
    .bol <- .tjEv(et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent"))
    .inf <- .tjEv(et(amt = 100, cmt = "cent", rate = 40) |> et(amt = 60, time = 5, cmt = "cent", rate = 35))
    .idr <- .tjEv(et(amt = 100, cmt = "cent", dur = 2) |> et(amt = 60, time = 5, cmt = "cent", dur = 1.5))
    .mr <- .tjEv(et(amt = 100, cmt = "cent", rate = -1) |> et(amt = 60, time = 5, cmt = "cent", rate = -1))
    .md <- .tjEv(et(amt = 100, cmt = "cent", rate = -2) |> et(amt = 60, time = 5, cmt = "cent", rate = -2))
    .tjExpect("bolus", .m, .EL, .FL, .bol, fd = TRUE)
    .tjExpect("fixed rate", .m, .EL, .FL, .inf, fd = TRUE)
    .tjExpect("fixed duration", .m, .EL, .FL, .idr, fd = TRUE)
    .er <- c(.EL, "eta.r")
    .ed <- c(.EL, "eta.d")
    .tjExpect("modeled rate", paste0(.m, .tjR), .er, c(.t0, "tF", "tlag", "trate", .er), .mr, fd = TRUE)
    .tjExpect("modeled duration", paste0(.m, .tjD), .ed, c(.t0, "tF", "tlag", "tdur", .ed), .md, fd = TRUE)
  })

  test_that("several kinds of dose into one compartment, overlapping, addl, two dosed compartments", {
    .tjExpect(
      "bolus, rate and duration",
      .m,
      .EL,
      .FL,
      .tjEv(
        et(amt = 100, cmt = "cent") |>
          et(amt = 50, time = 1, cmt = "cent", rate = 35) |>
          et(amt = 60, time = 1.5, cmt = "cent", dur = 2)
      )
    )
    .tjExpect("addl", .m, .EL, .FL, .tjEv(et(amt = 100, cmt = "cent", rate = 80, ii = 3, addl = 3)))
    .tjExpect(
      "etas in two compartments",
      paste0(.tjOral, .tjFd, .tjL),
      .EL,
      c("tka", .FL),
      .tjEv(
        et(amt = 100, cmt = "depot") |>
          et(amt = 60, time = 5, cmt = "cent", rate = 35) |>
          et(amt = 20, time = 8, cmt = "cent")
      )
    )
  })

  test_that("one eta in two modifiers of a compartment", {
    .f <- "\nf(cent) <- exp(tF + eta.F)"
    .md <- .tjEv(et(amt = 100, cmt = "cent", rate = -2) |> et(amt = 60, time = 5, cmt = "cent", rate = -2))
    .mr <- .tjEv(et(amt = 100, cmt = "cent", rate = -1) |> et(amt = 60, time = 5, cmt = "cent", rate = -1))
    .inf <- .tjEv(et(amt = 100, cmt = "cent", rate = 40) |> et(amt = 60, time = 5, cmt = "cent", rate = 35))
    .tjExpect("f, dur", paste0(.tjOne, .f, "\ndur(cent) <- exp(tdur + eta.F)"), .E, c(.t0, "tF", "tdur", .E), .md)
    .tjExpect("f, rate", paste0(.tjOne, .f, "\nrate(cent) <- exp(trate + eta.F)"), .E, c(.t0, "tF", "trate", .E), .mr)
    .tjExpect("f, lag", paste0(.tjOne, .f, "\nalag(cent) <- exp(tlag + eta.F)"), .E, c(.t0, "tF", "tlag", .E), .inf)
  })

  test_that("replace, multiply, compartment off, resets and EVID 7", {
    .b0 <- et(amt = 100, cmt = "cent")
    .i0 <- .b0 |> et(amt = 100, time = 2, cmt = "cent", rate = 20)
    .off <- function(e, t, c = "cent") et(e, amt = 0, time = t, cmt = paste0("-", c), evid = 2)
    .x <- list(
      replace = et(.i0, amt = 4, time = 4, cmt = "cent", evid = 5),
      multiply = et(.i0, amt = 0.3, time = 4, cmt = "cent", evid = 6),
      `replace, lagged dose under way` = et(.b0, amt = 50, time = 0.3, cmt = "cent", evid = 5),
      `multiply, lagged dose under way` = et(.b0, amt = 0.5, time = 0.3, cmt = "cent", evid = 6),
      off = .off(.i0, 4) |> et(amt = 60, time = 8, cmt = "cent"),
      `off, two lagged doses at one time` = .off(.b0, 2) |>
        et(amt = 60, time = 3, cmt = "cent") |>
        et(amt = 20, time = 3, cmt = "cent"),
      reset = et(.i0, time = 3.5, evid = 3) |> et(amt = 60, time = 5, cmt = "cent"),
      `reset and dose` = et(.i0, amt = 60, time = 5, cmt = "cent", evid = 4),
      `wiped stop, then an infusion` = et(amt = 100, cmt = "cent", rate = 20) |>
        et(time = 3, evid = 3) |>
        et(amt = 50, time = 3, cmt = "cent", rate = 20),
      `evid 7` = et(.b0, amt = 50, time = 3, cmt = "cent", evid = 7)
    )
    for (.n in names(.x)) {
      .tjExpect(.n, .m, .EL, .FL, .tjEv(.x[[.n]]))
    }
    # a lagged dose that switches its compartment on while drug flows in
    .tjExpect(
      "off with inflow",
      paste0(.tjOral, .tjFd, .tjL),
      .EL,
      c("tka", .FL),
      .tjEv(.off(et(amt = 100, cmt = "depot"), 0.5) |> et(amt = 60, time = 3, cmt = "cent"))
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

  test_that("an eta whose derivatives are all zero at the current parameters is seen", {
    .p <- c(.tjP, th = 0)
    .p[c("eta.F", "eta.lag")] <- 0
    .f <- paste0(.tjOne, "\nf(cent) <- exp(tF + th * eta.F)")
    .l <- paste0(.tjOne, "\nalag(cent) <- 0.5 + th * eta.lag")
    .cs <- c(.t0, "tF", "th", .E)
    .bol <- .tjEv(et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent"))
    .ss <- .tjEv(et(amt = 100, cmt = "cent", ii = 12, ss = 1))
    .tjExpect("f()", .f, .E, .cs, .bol, p = .p, fd = TRUE)
    # d2 alag / dth deta is 1 while both first derivatives are 0
    .csL <- c(.t0, "th", "eta.cl", "eta.lag")
    # (against differences: the forward second-order sensitivities to alag() are 0 there)
    .r <- .tjBoth(.l, c("eta.cl", "eta.lag"), .csL, .bol, p = .p, fd = TRUE, fwd2 = FALSE)
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
    .inf <- .tjEv(et(amt = 100, cmt = "cent", rate = 40) |> et(amt = 60, time = 5, cmt = "cent", rate = 35))
    .tjExpect("alag() of an infusion", .l, c("eta.cl", "eta.lag"), .csL, .inf, p = .p, fd = TRUE)
    # a steady state too
    for (.th in c(0, 0.3)) {
      .p["th"] <- .th
      .r <- .tjBoth(.f, .E, .cs, .ss, p = .p, fd = TRUE, fwd2 = FALSE)
      expect_equal(as.integer(.r$ok), 1L)
      expect_lt(.tjErr(.r$grad, .r$fd), 1e-6)
    }
    .tjExpect(
      "steady state, no eta in f()",
      paste0(.tjOne, "\nf(cent) <- exp(tF)"),
      "eta.cl",
      c(.t0, "tF", "eta.cl"),
      .ss
    )
  })

  test_that("a lagged infusion that switches on a compartment with inflow is declined, a bolus is not", {
    .ev <- function(rate) {
      et(amt = 100, cmt = "depot") |>
        et(amt = 0, time = 0.5, cmt = "-cent", evid = 2) |>
        et(amt = 60, time = 3, cmt = "cent", rate = rate) |>
        .tjEv()
    }
    .b <- paste0(.tjOral, .tjL)
    .cs <- c("tka", .t0, "tlag", "eta.lag")
    .tjDeclined(.b, "eta.lag", .cs, .ev(20), why = "with inflow")
    .r <- .tjBoth(.b, "eta.lag", .cs, .ev(0))
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$ref), 1e-8)
  })

  test_that("ties: stops, doses and resets at one time and at the first and last observation", {
    .p <- .tjP
    .p[c("tF", "eta.F")] <- 0 # (an infusion of 100 at rate 25 stops at 4)
    .t <- c(0.5, 1.2, 4)
    .s <- et(amt = 100, cmt = "cent", rate = 25)
    .x <- list(
      stop = .s,
      `two stops` = et(.s, amt = 60, time = 2, cmt = "cent", rate = 30),
      `stop and replace` = et(.s, amt = 30, time = 4, cmt = "cent", evid = 5),
      `stop and bolus` = et(.s, amt = 30, time = 4, cmt = "cent"),
      `stop and reset` = et(.s, time = 4, evid = 3),
      `stop and start` = et(.s, amt = 50, time = 4, cmt = "cent", rate = 25),
      `cancelled stop` = et(.s, time = 2, evid = 3) |> et(amt = 10, time = 2.5, cmt = "cent"),
      `bolus at the last observation` = et(amt = 100, cmt = "cent") |> et(amt = 40, time = 4, cmt = "cent")
    )
    .f <- paste0(.tjOne, .tjF)
    .cs <- c(.t0, "tF", .E)
    for (.n in names(.x)) {
      .tjExpect(.n, .f, .E, .cs, et(.x[[.n]], .t), tobs = .t, p = .p)
    }
    .tjExpect("stop between observations' records", .f, .E, .cs, et(.s, c(0, .t, 6)), tobs = c(0, .t, 6), p = .p)
    .tjExpect(
      "two starts and a bolus at one time",
      .m,
      .EL,
      .FL,
      .tjEv(
        et(amt = 100, cmt = "cent", rate = 40) |>
          et(amt = 50, time = 0, cmt = "cent", dur = 3) |>
          et(amt = 20, time = 0, cmt = "cent")
      )
    )
    .tjExpect(
      "start and multiply at one time",
      .m,
      .EL,
      .FL,
      .tjEv(
        et(amt = 60, cmt = "cent") |>
          et(amt = 100, time = 5, cmt = "cent", rate = 40) |>
          et(amt = 0.5, time = 5, cmt = "cent", evid = 6)
      )
    )
  })

  test_that("lagged doses into two compartments at one time, seen in the tangents of the other one", {
    .l2 <- "\nalag(depot) <- exp(tlag + eta.lag)\nalag(cent) <- exp(tlag + eta.lag)"
    .two <- et(amt = 100, cmt = "depot") |>
      et(amt = 60, time = 5, cmt = "depot") |>
      et(amt = 40, time = 5, cmt = "cent")
    .cs <- c("tka", .t0, "tlag", "eta.cl", "eta.lag")
    .tjExpect("two compartments", paste0(.tjOral, .l2), c("eta.cl", "eta.lag"), .cs, .tjEv(.two))
    # (with a multiply there too the forward second-order sensitivities are 3e-6 off: against differences)
    .mult <- et(.two, amt = 0.5, time = 5, cmt = "depot", evid = 6)
    .r <- .tjBoth(
      paste0(.tjOral, .l2),
      c("eta.cl", "eta.lag"),
      .cs,
      .tjEv(.mult),
      fd = TRUE,
      fwd2 = FALSE
    )
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-8)
  })

  test_that("a start or stop within rounding of an observation counts on the side the solve puts it", {
    .lag <- exp(sum(.tjP[c("tlag", "eta.lag")]))
    .dur <- exp(sum(.tjP[c("tdur", "eta.d")]))
    for (.d in c(0, -1e-10, 1e-10, -5e-9, 5e-9)) {
      .o <- c(0.25, .lag + .d, 7.6)
      .e <- et(et(amt = 100, cmt = "cent", rate = 40), .o)
      .tjExpect(
        paste("start", .d),
        paste0(.tjOne, .tjL),
        c("eta.cl", "eta.lag"),
        c("tcl", "tlag", "eta.cl", "eta.lag"),
        .e,
        .o
      )
      .o <- c(0.25, 1.3, 2 + .dur + .d)
      .e <- et(et(amt = 100, cmt = "cent", rate = -2, time = 2), .o)
      .tjExpect(
        paste("stop", .d),
        paste0(.tjOne, .tjD),
        c("eta.cl", "eta.d"),
        c("tcl", "tdur", "eta.cl", "eta.d"),
        .e,
        .o
      )
    }
  })

  test_that("zero amounts and a bioavailability of zero", {
    .tjExpect("zero amount", .m, .EL, .FL, .tjEv(et(amt = 100, cmt = "cent") |> et(amt = 0, time = 5, cmt = "cent")))
    .p <- .tjP
    .p[c("tF", "eta.F")] <- 0
    .f0 <- paste0(.tjOne, "\nf(cent) <- tF + eta.F")
    .cs <- c(.t0, "tF", .E)
    .tjExpect("f = 0, duration", .f0, .E, .cs, .tjEv(et(amt = 100, cmt = "cent", dur = 2)), p = .p)
    .tjExpect("f = 0, bolus", .f0, .E, .cs, .tjEv(et(amt = 100, cmt = "cent")), p = .p)
  })

  test_that("the bioavailability of an infusion is read at its start, not at its stop", {
    # dx/db = 0 for f = 0.5 + b * t and an infusion that starts at 0
    .g <- do.call(
      rxSolveAdjointSeeded,
      c(
        list(
          "d/dt(x) <- -x\nf(x) <- 0.5 + b * t",
          et(amt = 144, cmt = "x", rate = 12) |> et(c(1, 6)) |> et(id = 1L),
          c(b = 0),
          "b",
          list(list(matrix(1, 2, 1)))
        ),
        .tjCtl
      )
    )
    expect_equal(as.integer(.g$ok), 1L)
    expect_equal(unname(.g$grad[[1]][1, ]), 0, tolerance = 1e-10)
  })

  test_that("an alag() with a covariate that changes between the start and the stop of an infusion", {
    .lw <- "\nalag(cent) = exp(tlag + eta.lag)*(1 + 0.05*WT)"
    .ev <- function(e) {
      .d <- as.data.frame(.tjEv(e))
      .d$WT <- ifelse(.d$time < 1, 6, 9)
      .d
    }
    .bol <- .ev(et(amt = 100, cmt = "cent"))
    .rate <- .ev(et(amt = 100, cmt = "cent", rate = 40))
    .dur <- .ev(et(amt = 100, cmt = "cent", dur = 2.5))
    .mod <- .ev(et(amt = 100, cmt = "cent", rate = -1))
    .csL <- c(.t0, "tlag", "eta.cl", "eta.lag")
    .cases <- list(
      # an f() next to a fixed rate: the solve then times the stop with the start's lag
      list("bolus", .tjF, .EL, .FL, .bol, c(FALSE, TRUE)),
      list("rate, f()", .tjF, .EL, .FL, .rate, c(FALSE, TRUE)),
      list("rate", "", c("eta.cl", "eta.lag"), .csL, .rate, c(FALSE, TRUE)),
      list("dur, f()", .tjF, .EL, .FL, .dur, c(FALSE, TRUE)),
      list("modeled rate", .tjR, c("eta.cl", "eta.lag"), .csL, .mod, c(FALSE, TRUE))
    )
    for (.c in .cases) {
      for (.rec in .c[[6]]) {
        .r <- .tjBoth(
          paste0(.tjOne, .c[[2]], .lw),
          .c[[3]],
          .c[[4]],
          .c[[5]],
          fd = TRUE,
          fwd2 = FALSE,
          doseAtRecord = .rec
        )
        expect_equal(as.integer(.r$ok), 1L, info = .c[[1]])
        .fd <- .r$fd
        if (.c[[1]] == "rate, f()" && !.rec) {
          # The solve times this stop with its start's lag, as with doseAtRecord: the same solution.  The differences are
          # those of forward tangents, which move it by the stop's own lag in an ordinary solve
          .t <- paste0(.tjOne, .c[[2]], .lw)
          .s <- lapply(c(FALSE, TRUE), function(.d) {
            .y <- .tjSolve(rxode2(.t), .tjP, .c[[5]], doseAtRecord = .d)
            .y[, rxModelVars(rxode2(.t))$state]
          })
          expect_equal(.s[[1]], .s[[2]], tolerance = 1e-10)
          .fd <- .tjBoth(.t, .c[[3]], .c[[4]], .c[[5]], fd = TRUE, fwd2 = FALSE, doseAtRecord = TRUE)$fd
        }
        expect_lt(.tjErr(.r$grad, .fd), 1e-7, label = paste(.c[[1]], .rec))
      }
    }
    # without an eta in the lag
    .r <- .tjBoth(
      paste0(.tjOne, .tjF, "\nalag(cent) = exp(tlag)*(1 + 0.05*WT)"),
      .E,
      c(.t0, "tF", "tlag", .E),
      .rate,
      fd = TRUE,
      fwd2 = FALSE
    )
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
  })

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

  test_that("the landing time enters f() with an eta, and a right-hand side that changes in time", {
    # f() does not change in time at eta = 0, its derivative along the eta does
    .p <- .tjP
    .p["eta.F"] <- 0
    .fa <- "\nf(cent) <- exp(tF + eta.F * (1 + t / 5))"
    .rec <- et(amt = 100, cmt = "cent") |>
      et(amt = 0.5, time = 3, cmt = "cent", evid = 6) |>
      et(amt = 60, time = 5, cmt = "cent", dur = 1.5) |>
      et(amt = 20, time = 8, cmt = "cent", evid = 5)
    .tjExpect("f() along the eta", paste0(.tjOne, .fa, .tjL), .EL, .FL, .tjEv(.rec), p = .p, fd = TRUE)
    .rhs <- "
      cl <- exp(tcl + eta.cl); v <- exp(tv)
      d/dt(cent) <- -cl / v * (1 + 0.4 * sin(t)) * cent - exp(tvm) * cent / (exp(tkm) + cent)
    "
    .tjExpect("clearance in time", paste0(.rhs, .tjF, .tjL), .EL, .FL, .tjEv(.rec), fd = TRUE)
    .cov <- sub("(1 + 0.4 * sin(t))", "WT", .rhs, fixed = TRUE)
    .ev <- as.data.frame(.tjEv(et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent")))
    .ev$WT <- 0.6 + 0.3 * .ev$time
    for (.i in c("linear", "locf")) {
      .r <- .tjBoth(paste0(.cov, .tjF, .tjL), .EL, .FL, .ev, fd = TRUE, fwd2 = FALSE, covsInterpolation = .i)
      expect_equal(as.integer(.r$ok), 1L)
      expect_lt(.tjErr(.r$grad, .r$fd), 1e-7, label = .i)
    }
    # f() reads the covariate too, along the eta (its value and slope at the landing time)
    .fw <- "\nf(cent) <- exp(tF + eta.F * (1 + WT * t / 9))"
    .ev$WT <- 0.6 + 0.3 * .ev$time + 0.1 * sin(.ev$time)
    for (.i in c("linear", "spline")) {
      .r <- .tjBoth(paste0(.cov, .fw, .tjL), .EL, .FL, .ev, fd = TRUE, fwd2 = FALSE, covsInterpolation = .i)
      expect_equal(as.integer(.r$ok), 1L)
      expect_lt(.tjErr(.r$grad, .r$fd), 1e-6, label = paste("f()", .i))
    }
    # an ODE that switches where the dose lands, and an f() that reads the dose history: declined
    .at <- sprintf("%.16g", 5 + exp(.tjP[["tlag"]] + .tjP[["eta.lag"]]))
    .sw <- sub("(1 + 0.4 * sin(t))", paste0("(1 + 0.4 * (t > ", .at, "))"), .rhs, fixed = TRUE)
    .hs <- "\nf(cent) <- exp(tF + eta.F - 0.02 * tad())"
    .ev$WT <- NULL
    for (.m in c(paste0(.sw, .tjF, .tjL), paste0(.tjOne, .hs, .tjL))) {
      .r <- suppressWarnings(.tjBoth(.m, .EL, .FL, .ev, fwd2 = FALSE))
      expect_equal(as.integer(.r$ok), 0L)
    }
    # so is the one of a fixed rate, which is read at the data time
    .ri <- .tjEv(et(amt = 60, time = 5, cmt = "cent", rate = 35))
    for (.h in c("tad()", "tad0()", "tlast()")) {
      .m <- paste0(.tjOne, "\nf(cent) <- exp(tF + eta.F - 0.02 * ", .h, ")", .tjL)
      .r <- suppressWarnings(.tjBoth(.m, .EL, .FL, .ri, fwd2 = FALSE))
      expect_equal(as.integer(.r$ok), 0L, info = .h)
    }
  })

  test_that("an eta in alag() with an ODE that reads the dose history is refused, a theta is served", {
    .rhs <- "
      ka <- exp(tka); cl <- exp(tcl + eta.cl); v <- exp(tv)
      d/dt(depot) <- -ka * depot
      d/dt(cent) <- ka * depot - cl / v * (1 + 0.4 * exp(-tad())) * cent
    "
    .ev <- .tjEv(et(amt = 100, cmt = "depot") |> et(amt = 60, time = 5, cmt = "cent"))
    expect_error(
      .tjBoth(paste0(.rhs, .tjL), c("eta.cl", "eta.lag"), c("tcl", "tlag", "eta.cl", "eta.lag"), .ev),
      "dose history"
    )
    .r <- .tjBoth(
      paste0(.rhs, "\nalag(cent) <- exp(tlag)"),
      "eta.cl",
      c("tcl", "tlag", "eta.cl"),
      .ev,
      fd = TRUE,
      fwd2 = FALSE,
      me = "liblsodaadj" # (the one-step methods refuse such a model)
    )
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
  })

  test_that("declared state blocks: the tangents' jumps feed the state's costate", {
    # a linear model: no equation of a tangent reads the states, and the sets seed the tangents only
    .b <- "
      cl <- exp(tcl + eta.cl); v <- exp(tv); ka <- exp(tka)
      d/dt(depot) <- -ka * depot
      d/dt(cent) <- ka * depot - cl / v * cent
    "
    .ev <- as.data.frame(.tjEv(
      et(amt = 100, cmt = "depot") |>
        et(amt = 60, time = 5, cmt = "cent") |>
        et(amt = 0.5, time = 3, cmt = "cent", evid = 6)
    ))
    .ev$id <- 1L
    for (.l in list(list(.tjF, "eta.F", "tF"), list(paste0(.tjF, .tjL), .EL[-1], c("tF", "tlag")))) {
      .txt <- .tjText(paste0(.b, .l[[1]]), .l[[2]])
      .cs <- c("tka", "tcl", .l[[3]], .l[[2]])
      .st <- rxModelVars(rxode2(.txt))$state
      .tan <- startsWith(.st, "rx_as_")
      withr::with_seed(4, .C <- matrix(rnorm(length(.tjObs) * length(.st)), length(.tjObs)))
      .C[, !.tan] <- 0
      .x <- .rxAdjointExpand(.txt, .cs, slots = FALSE, jac = FALSE)
      .z <- rxode2(.x$text)
      .jac <- c(
        list(model = .rxAdjointVjpModel(.z, .x$jacComp$text)),
        .x$jacComp[c("row", "col", "val", "h2")],
        list(
          blk = t(vapply(.l[[2]], function(e) match(paste0("rx_as_", .st, "_", e), .st, 0L) - 1L, integer(length(.st))))
        )
      )
      .run <- function(jac) {
        do.call(
          .rxAdjointSeeded,
          c(
            list(.z, .tjP, .ev, NULL, .x$np, passes = list(list(list(.C), list(2 * .C), list(.C)))),
            list(method = "liblsodaadj", jac = jac),
            .tjCtl
          )
        )
      }
      .d <- .run(.jac[names(.jac) != "blk"])
      .g <- .run(.jac)
      expect_equal(as.integer(c(.d$ok, .g$ok)), c(1L, 1L))
      for (.k in 1:3) {
        expect_lt(.tjErr(.g$grad[[1]][[.k]][1, ], .d$grad[[1]][[.k]][1, ]), 1e-10, label = paste(.l[[3]][1], .k))
      }
    }
  })

  test_that("steady state: an eta in each modifier, for every engine", {
    # (one interval of the regimen is a list of the same entries: boluses, starts, stops, and the infusions that run)
    .me <- c(.tjM, "ros4s", "radauiia5s")
    .fd <- function(base, dirs, cs, e, me = .me) {
      .r <- .tjBoth(
        base,
        dirs,
        cs,
        .tjEv(e),
        fd = TRUE,
        fwd2 = FALSE,
        me = me,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 20000L
      )
      expect_equal(as.integer(.r$ok), 1L, info = base)
      expect_lt(.tjErr(.r$grad, .r$fd), 1e-6, label = paste(deparse(as.data.frame(e)[1, ]), collapse = ""))
    }
    .fl <- paste0(.tjOne, .tjF, .tjL)
    .ce <- c("tcl", "tF", "tlag", "eta.F", "eta.lag")
    .pre <- et(amt = 50, cmt = "cent")
    for (.s in 1:3) {
      .fd(.fl, c("eta.F", "eta.lag"), .ce, et(.pre, time = 0.6, amt = 30, cmt = "cent", ss = .s, ii = 6))
      # shorter and longer than the interval, and as long as it
      for (.d in c(2, 6, 14)) {
        .fd(.fl, c("eta.F", "eta.lag"), .ce, et(.pre, time = 0.6, amt = 60, dur = .d, cmt = "cent", ss = .s, ii = 6))
      }
      .fd(.fl, c("eta.F", "eta.lag"), .ce, et(.pre, time = 0.6, amt = 60, rate = 25, cmt = "cent", ss = .s, ii = 6))
    }
    .fd(
      paste0(.tjOne, .tjR, .tjL),
      c("eta.r", "eta.lag"),
      c("tcl", "trate", "tlag", "eta.r", "eta.lag"),
      et(amt = 60, rate = -1, cmt = "cent", ss = 1, ii = 6)
    )
    .fd(
      paste0(.tjOne, .tjD, .tjL),
      c("eta.d", "eta.lag"),
      c("tcl", "tdur", "tlag", "eta.d", "eta.lag"),
      et(amt = 60, rate = -2, cmt = "cent", ss = 2, ii = 6)
    )
  })

  test_that("a constant steady-state infusion with an eta in its lag", {
    .r <- .tjBoth(
      paste0(.tjOne, .tjL),
      c("eta.cl", "eta.lag"),
      c("tcl", "tvm", "tlag", "eta.cl", "eta.lag"),
      .tjEv(et(amt = 0, rate = 20, cmt = "cent", ss = 1)),
      fd = TRUE,
      fwd2 = FALSE,
      me = c(.tjM, "ros4s", "radauiia5s"),
      ssAtol = 1e-13,
      ssRtol = 1e-13,
      maxSS = 20000L
    )
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-6)
  })

  test_that("a lag with an eta and a linear covariate, in data whose time starts again", {
    .ev <- data.frame(
      time = c(0, 0.9, 5, 0, 0, 0.4, 0.9, 2.45, 6.3),
      evid = c(1, 0, 0, 3, 1, 0, 0, 0, 0),
      amt = c(100, 0, 0, 0, 60, 0, 0, 0, 0),
      cmt = "cent",
      WT = c(0.7, 0.8, 1.4, 0.9, 0.9, 1, 1.05, 1.3, 1.6)
    )
    .r <- .tjBoth(
      paste0(sub("cl / v * cent", "cl / v * WT * cent", .tjOne, fixed = TRUE), .tjL),
      c("eta.cl", "eta.lag"),
      c("tcl", "tlag", "eta.cl", "eta.lag"),
      .ev,
      tobs = .ev$time[.ev$evid == 0],
      fd = TRUE,
      fwd2 = FALSE,
      me = c(.tjM, "ros4s", "radauiia5s"),
      covsInterpolation = "linear"
    )
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
  })

  test_that("a steady-state bolus whose search stops early, with and without a lag", {
    # (the search starts from a state that holds the first dose)
    for (.x in list(.tjF, paste0(.tjF, "\nalag(cent) <- exp(tlag)"))) {
      .r <- .tjBoth(
        paste0(.tjOne, .x),
        "eta.F",
        c("tcl", "tF", if (grepl("alag", .x)) "tlag", "eta.F"),
        .tjEv(et(amt = 50, cmt = "cent") |> et(amt = 60, time = 0.6, cmt = "cent", ss = 1, ii = 6)),
        fd = TRUE,
        fwd2 = FALSE,
        me = c(.tjM, "ros4s", "radauiia5s"),
        minSS = 2L,
        maxSS = 3L
      )
      expect_equal(as.integer(.r$ok), 1L)
      expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
    }
  })

  test_that("an accumulator next to a lagged steady-state dose with f()", {
    # (it holds every dose of the search, also the first one)
    for (.x in list(et(amt = 60, cmt = "cent", ss = 1, ii = 6), et(amt = 60, cmt = "cent", dur = 2, ss = 1, ii = 6))) {
      .r <- .tjBoth(
        paste0(.tjOne, "\nd/dt(auc) <- cent", .tjF, "\nalag(cent) <- exp(tlag)"),
        "eta.F",
        c("tcl", "tF", "tlag", "eta.F"),
        .tjEv(.x),
        fd = TRUE,
        fwd2 = FALSE,
        me = c(.tjM, "ros4s", "radauiia5s"),
        minSS = 2L,
        maxSS = 5L
      )
      expect_equal(as.integer(.r$ok), 1L)
      expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
    }
  })

  test_that("a steady-state dose while a compartment is off", {
    .off <- et(amt = 100, cmt = "depot") |> et(amt = 0, time = 1, cmt = "-depot", evid = 2)
    for (.s in 1:2) {
      for (.d in c(0, 2)) {
        .e <- if (.d > 0) {
          et(.off, amt = 60, time = 2, cmt = "cent", dur = .d, ss = .s, ii = 6)
        } else {
          et(.off, amt = 60, time = 2, cmt = "cent", ss = .s, ii = 6)
        }
        .r <- .tjBoth(
          paste0(.tjOral, .tjF),
          .E,
          c("tka", "tcl", "tF", .E),
          .tjEv(.e),
          fd = TRUE,
          fwd2 = FALSE,
          me = c(.tjM, "ros4s", "radauiia5s"),
          ssAtol = 1e-13,
          ssRtol = 1e-13,
          maxSS = 20000L
        )
        expect_equal(as.integer(.r$ok), 1L)
        expect_lt(.tjErr(.r$grad, .r$fd), 1e-6, label = paste("ss", .s, "dur", .d))
      }
    }
  })

  test_that("steady state without an eta in a modifier", {
    .ss <- .tjEv(et(amt = 30, cmt = "cent", ss = 1, ii = 6))
    .tjExpect("theta in f()", paste0(.tjOne, "\nf(cent) <- exp(tF)"), "eta.cl", c(.t0, "tF", "eta.cl"), .ss)
    .tjExpect("no modifier", .tjOne, "eta.cl", c(.t0, "eta.cl"), .ss)
  })

  test_that("an eta that is in a modifier at some doses only is seen at each of them", {
    .cov <- function(e) {
      .d <- as.data.frame(.tjEv(e))
      .d$WT <- as.numeric(.d$time >= 4.7) # (0 at the first dose)
      .d
    }
    .f <- "\nf(cent) <- exp(tF + eta.F * WT)"
    .ft <- "\nf(cent) <- exp(tF + eta.F * WT - 0.05 * t)\nalag(cent) <- exp(tlag + eta.lag * WT)"
    .two <- .cov(et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent"))
    .ss <- .cov(et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent", ss = 1, ii = 12))
    .r <- .tjBoth(paste0(.tjOne, .ft), .EL[-1], .FL[-5], .two, fd = TRUE, fwd2 = FALSE)
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
    .r <- .tjBoth(paste0(.tjOne, .f), .E[-1], c(.t0, "tF", "eta.F"), .ss, fd = TRUE, fwd2 = FALSE)
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-6)
    .r <- .tjBoth(paste0(.tjOne, .f), .E[-1], c(.t0, "tF", "eta.F"), .two, fd = TRUE, fwd2 = FALSE)
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
  })

  test_that("a tangent state left out: declined where a dose moves the tangents, right elsewhere", {
    # (depot does not depend on eta.cl, so its tangent is zero)
    .less <- function(base, dirs) {
      .l <- strsplit(.tjText(base, dirs), "\n", fixed = TRUE)[[1]]
      .l <- .l[!startsWith(.l, "d/dt(rx_as_depot_eta.cl)")]
      gsub("rx_as_depot_eta.cl", "0", paste(.l, collapse = "\n"), fixed = TRUE)
    }
    .run <- function(txt, ev, cs, n) {
      .ev <- as.data.frame(ev)
      .ev$id <- 1L
      .C <- matrix(1, length(.tjObs), n)
      .g <- NULL
      utils::capture.output(.g <- do.call(rxSolveAdjointSeeded, c(list(txt, .ev, .tjP, cs, list(list(.C))), .tjCtl)))
      .g
    }
    .cs <- c(.t0, "eta.cl")
    .b <- et(amt = 100, cmt = "depot") |> et(amt = 30, time = 2, cmt = "cent")
    .a <- .run(.less(.tjOral, "eta.cl"), .tjEv(.b), .cs, 3)
    expect_equal(as.integer(.a$ok), 1L)
    expect_equal(.a$grad, .run(.tjText(.tjOral, "eta.cl"), .tjEv(.b), .cs, 4)$grad, tolerance = 1e-9)
    .r <- .tjEv(et(.b, amt = 20, time = 4, cmt = "cent", evid = 5))
    expect_equal(as.integer(.run(.less(.tjOral, "eta.cl"), .r, .cs, 3)$ok), 0L)
    expect_error(
      .run(.less(paste0(.tjOral, .tjF), .E), .tjEv(.b), c(.t0, "tF", .E), 5),
      "need a tangent state of every state"
    )
  })

  test_that("dosed copies of the tangents: a steady-state infusion is declined", {
    .b <- "cl <- exp(tcl + eta.cl); v <- exp(tv); d/dt(cent) <- -cl / v * cent; dur(cent) <- exp(tdur + eta.d)"
    .z <- .adjDoseZText(.b, "eta.d", "infusion")$txt
    .o <- c(3, 9, 14, 24)
    .ev <- as.data.frame(et(et(amt = 100, time = 6, cmt = "cent", rate = -2, ii = 12, ss = 2), .o))
    .ev$id <- 1L
    .C <- matrix(1, length(.o), length(rxModelVars(rxode2(.z))$state))
    .ok <- function(dur) {
      .p <- .tjP
      .p["tdur"] <- log(dur) - .p["eta.d"]
      .g <- NULL
      utils::capture.output(.g <- do.call(rxSolveAdjointSeeded, c(list(.z, .ev, .p, "tdur", list(list(.C))), .tjCtl)))
      as.integer(.g$ok)
    }
    expect_equal(.ok(3), 0L)
    expect_equal(.ok(15), 0L)
  })

  test_that("a model without a dosing modifier: plain doses, and records that still move the tangents", {
    .cs <- c(.t0, "eta.cl")
    .plain <- et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent", rate = 35)
    .tjExpect("plain", .tjOne, "eta.cl", .cs, .tjEv(.plain))
    .tjExpect("steady state", .tjOne, "eta.cl", .cs, .tjEv(et(amt = 30, cmt = "cent", ss = 1, ii = 6)))
    .tjExpect("replace", .tjOne, "eta.cl", .cs, .tjEv(et(.plain, amt = 20, time = 4, cmt = "cent", evid = 5)))
    .tjExpect("multiply", .tjOne, "eta.cl", .cs, .tjEv(et(.plain, amt = 0.4, time = 4, cmt = "cent", evid = 6)))
    .tjExpect("off", .tjOne, "eta.cl", .cs, .tjEv(et(.plain, amt = 0, time = 4, cmt = "-cent", evid = 2)))
    .tjExpect("reset", .tjOne, "eta.cl", .cs, .tjEv(et(.plain, time = 4, evid = 3)))
  })

  test_that("ros4s and radauiia5s reverse the same records", {
    .me <- c("ros4s", "radauiia5s")
    .mix <- et(amt = 100, cmt = "cent") |>
      et(amt = 50, time = 1, cmt = "cent", rate = 35) |>
      et(amt = 60, time = 1.5, cmt = "cent", dur = 2) |>
      et(amt = 0.3, time = 4, cmt = "cent", evid = 6) |>
      et(amt = 20, time = 6, cmt = "cent", evid = 5)
    .tjExpect("mixed", .m, .EL, .FL, .tjEv(.mix), me = .me)
    .e <- c(.EL, "eta.r")
    .tjExpect(
      "modeled rate",
      paste0(.m, .tjR),
      .e,
      c(.t0, "tF", "tlag", "trate", .e),
      .tjEv(et(amt = 100, cmt = "cent", rate = -1) |> et(amt = 60, time = 5, cmt = "cent", rate = -1)),
      me = .me
    )
    .off <- et(amt = 100, cmt = "depot") |>
      et(amt = 0, time = 0.5, cmt = "-cent", evid = 2) |>
      et(amt = 60, time = 3, cmt = "cent")
    .tjExpect("off with inflow", paste0(.tjOral, .tjFd, .tjL), .EL, c("tka", .FL), .tjEv(.off), me = .me)
  })

  test_that("threads and repeated solves give identical gradients", {
    .txt <- .tjText(paste0(.m, .tjR), c(.EL, "eta.r"))
    .cs <- c(.t0, "tF", "tlag", "trate", .EL, "eta.r")
    .e <- as.data.frame(.tjEv(et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent", rate = -1)))
    .ev <- do.call(
      rbind,
      lapply(1:8, function(i) {
        .e$id <- i
        .e$amt <- .e$amt * (1 + i / 10)
        .e
      })
    )
    .C <- rep(list(matrix(1, length(.tjObs), 5)), 8)
    for (.me in .tjM) {
      .run <- function(n) {
        .old <- getRxThreads()
        on.exit(setRxThreads(.old))
        setRxThreads(n)
        do.call(rxSolveAdjointSeeded, c(list(.txt, .ev, .tjP, .cs, list(.C), method = .me), .tjCtl))
      }
      .g1 <- .run(1L)
      expect_true(all(.g1$ok == 1))
      expect_identical(.run(1L)$grad, .g1$grad)
      expect_identical(.run(4L)$grad, .g1$grad)
    }
  })

  test_that("an infusion that stops while another compartment is off", {
    .ev <- .tjEv(et(amt = 100, rate = 20, cmt = "depot") |> et(amt = 0, time = 2, cmt = "-cent", evid = 2))
    .me <- c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")
    .r <- .tjBoth(
      paste0(.tjOral, .tjFd),
      "eta.F",
      c("tka", "tcl", "tF", "eta.F"),
      .ev,
      fd = TRUE,
      fwd2 = FALSE,
      me = .me
    )
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
  })
})
