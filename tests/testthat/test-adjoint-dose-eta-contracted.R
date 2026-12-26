rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # An eta in a modeled f() / alag() of a bolus moves the contracted second-order
  # states sigma_j = sum_kl W_kl d2x_j/deta_k deta_l at the dose (#2219).
  # .rxAdjointDoseTangents(contracted =, weight =) writes that jump as a dose copy
  # into sigma with its own f(), as it does for the tangents.

  .tan <- .ctTan
  .sg <- .ctSg
  .wn <- .ctWn
  .zText <- .ctModel

  .solve <- function(m, p, ev) {
    as.data.frame(rxSolve(m, p, ev, atol = 1e-13, rtol = 1e-13, ssAtol = 1e-13, ssRtol = 1e-13, maxSS = 100000L))
  }

  .check <- function(base, dirs, ev, p, cs, tobs, method = "liblsodaadj", kind = "bolus") {
    .q <- length(dirs)
    .w <- .wn(dirs)
    set.seed(7)
    for (.b in seq_len(.q)) {
      for (.a in seq_len(.b)) {
        p[.w(dirs[.a], dirs[.b])] <- round(stats::runif(1, 0.2, 1), 3)
      }
    }
    .W <- function(k, l) p[[.w(dirs[min(match(c(k, l), dirs))], dirs[max(match(c(k, l), dirs))])]]
    .z <- .zText(base, dirs, kind)
    expect_true(any(grepl("^f\\(rx_sg_", .z$h$lines)))
    .m <- rxode2(.z$txt)
    .sz <- .solve(.m, p, ev)
    # forward: sigma == sum_kl W_kl dT_k/deta_l, from central differences of the tangents
    .hh <- 1e-4
    .dT <- lapply(dirs, function(.l) {
      .pp <- p
      .pm <- p
      .pp[.l] <- .pp[.l] + .hh
      .pm[.l] <- .pm[.l] - .hh
      list(up = .solve(.m, .pp, ev), dn = .solve(.m, .pm, ev))
    })
    names(.dT) <- dirs
    for (.j in .z$st) {
      .ref <- 0
      for (.k in dirs) {
        for (.l in dirs) {
          .ref <- .ref + .W(.k, .l) * (.dT[[.l]]$up[[.tan(.j, .k)]] - .dT[[.l]]$dn[[.tan(.j, .k)]]) / (2 * .hh)
        }
      }
      expect_equal(.sz[[.sg(.j)]], .ref, tolerance = 1e-6, info = .j)
    }
    # backward: the seeded gradient == 4th order central differences of the weighted states (sigma included)
    .st <- rxModelVars(.m)$state
    .ev <- ev
    .ev$id <- 1L
    .no <- length(tobs)
    .cov <- list(list(matrix(stats::rnorm(.no * length(.st)), .no, length(.st))))
    .r <- rxSolveAdjointSeeded(
      .z$txt,
      .ev,
      p,
      cs,
      .cov,
      method = method,
      atol = 1e-11,
      rtol = 1e-11,
      ssAtol = 1e-11,
      ssRtol = 1e-11,
      maxSS = 100000L
    )
    expect_equal(.r$ok, 1L)
    .x <- .rxAdjointExpand(.z$txt, cs, slots = FALSE)
    .mx <- rxode2(.x$text)
    .stx <- rxModelVars(.mx)$state[seq_along(.st)]
    .Y <- function(q) {
      .s <- .solve(.mx, q, ev)
      as.matrix(.s[.s$time %in% tobs, .stx])
    }
    .fd <- vapply(
      cs,
      function(.n) {
        .h <- 1e-3
        .f <- function(d) {
          .p <- p
          .p[.n] <- .p[.n] + d
          sum(.cov[[1]][[1]] * .Y(.p))
        }
        (-.f(2 * .h) + 8 * .f(.h) - 8 * .f(-.h) + .f(-2 * .h)) / (12 * .h)
      },
      numeric(1)
    )
    expect_equal(unname(.r$grad[[1]][1, ]), unname(.fd), tolerance = 1e-7)
    invisible(.r)
  }

  .oral <- "
    ka <- exp(tka + eta.ka); cl <- exp(tcl); v <- exp(tv)
    d/dt(depot) <- -ka * depot
    d/dt(cent) <- ka * depot - cl / v * cent
  "
  .p <- c(tka = 0.1, tcl = -1, tv = 1, tF = 0.3, tlag = -1, eta.F = 0.2, eta.lag = 0.1, eta.ka = -0.1)
  .tobs <- c(0.25, 0.5, 1, 2, 4, 8, 12)

  test_that("an eta in the bioavailability of a bolus moves sigma by the contracted F_kl", {
    .base <- paste0(.oral, "\nf(depot) <- expit(tF + eta.F)")
    .ev <- et(amt = 100, cmt = "depot") |> et(amt = 60, time = 4, cmt = "depot") |> et(.tobs)
    .check(.base, "eta.F", .ev, .p, c("tka", "tcl", "tF", "eta.F"), .tobs)
    # with a lag that has no eta, and the eta of ka (no second-order jump in its direction)
    .base <- paste0(.base, "\nalag(depot) <- exp(tlag)")
    .check(.base, c("eta.F", "eta.ka"), .ev, .p, c("tka", "tF", "tlag", "eta.F", "eta.ka"), .tobs)
  })

  test_that("an eta in the lag of a bolus, repeated doses", {
    .base <- paste0(.oral, "\nalag(depot) <- exp(tlag + eta.lag)")
    .ev <- et(amt = 100, cmt = "depot", ii = 6, addl = 1) |> et(.tobs)
    .check(.base, "eta.lag", .ev, .p, c("tka", "tcl", "tlag", "eta.lag"), .tobs)
  })

  test_that("etas in the bioavailability, the lag and the Jacobian column of the dosed compartment", {
    .base <- paste0(.oral, "\nf(depot) <- expit(tF + eta.F)\nalag(depot) <- exp(tlag + eta.lag)")
    .t <- c(.tobs, 6)
    .ev <- et(amt = 100, cmt = "depot") |> et(amt = 40, time = 6, cmt = "depot") |> et(.t)
    .check(
      .base,
      c("eta.F", "eta.lag", "eta.ka"),
      .ev,
      .p,
      c("tka", "tF", "tlag", "eta.F", "eta.lag", "eta.ka"),
      .t
    )
  })

  test_that("a steady-state bolus with etas in the bioavailability and the lag", {
    .base <- paste0(.oral, "\nf(depot) <- expit(tF + eta.F)\nalag(depot) <- exp(tlag + eta.lag)")
    .t <- c(0.35, 0.7, 1.4, 2.2, 4.3, 6.1, 8.3, 11.9, 15.2, 23.2)
    .ev <- et(amt = 100, cmt = "depot", ii = 24, ss = 1) |> et(.t)
    .check(.base, c("eta.F", "eta.lag"), .ev, .p, c("tka", "tF", "tlag", "eta.F", "eta.lag"), .t)
  })

  test_that("a theta lag on a bolus into a Michaelis-Menten compartment, with an eta in f()", {
    .base <- "
      d/dt(cent) <- -exp(tvm) * cent / (exp(tkm) + cent)
      f(cent) <- expit(tF + eta.F)
      alag(cent) <- exp(tlag)
    "
    .pm <- c(tvm = 1.5, tkm = 2, tF = 0.3, tlag = -0.5, eta.F = 0.2)
    .ev <- et(amt = 100, cmt = "cent") |> et(amt = 60, time = 4, cmt = "cent") |> et(.tobs)
    .check(.base, "eta.F", .ev, .pm, c("tvm", "tkm", "tF", "tlag", "eta.F"), .tobs)
  })

  test_that("an eta in the lag of a fixed infusion: sigma gets a bolus at the start and the opposite one at the stop", {
    .base <- paste0(.oral, "\nalag(depot) <- exp(tlag + eta.lag)")
    .t <- c(0.4, 0.9, 1.3, 2.1, 3.3, 4.4, 6.2, 7.5, 9.3, 12.1)
    .ev <- et(amt = 100, cmt = "depot", dur = 2) |> et(amt = 50, time = 6, cmt = "depot", dur = 3) |> et(.t)
    .check(.base, c("eta.lag", "eta.ka"), .ev, .p, c("tka", "tcl", "tlag", "eta.lag", "eta.ka"), .t, kind = "infusion")
    .ev2 <- et(amt = 100, cmt = "depot", rate = 40, ii = 8, addl = 1) |> et(.t)
    .check(.base, "eta.lag", .ev2, .p, c("tka", "tlag", "eta.lag"), .t, kind = "infusion")
  })

  test_that("an eta in a modeled duration: sigma gets the window's rate change and the moving stop's Jacobian term", {
    .base <- paste0(.oral, "\ndur(depot) <- exp(tdur + eta.dur)")
    .pd <- c(.p, tdur = 0.4, eta.dur = 0.15, eta.cl = 0.1)
    .t <- c(0.4, 0.9, 1.3, 2.1, 3.3, 4.4, 6.2, 7.5, 9.3, 12.1)
    .ev <- et(amt = 100, cmt = "depot", rate = -2) |> et(amt = 50, time = 6, cmt = "depot", rate = -2) |> et(.t)
    for (.m in c("liblsodaadj", "rk4s")) {
      .check(
        .base,
        c("eta.dur", "eta.ka"),
        .ev,
        .pd,
        c("tka", "tcl", "tdur", "eta.dur", "eta.ka"),
        .t,
        method = .m,
        kind = "infusion"
      )
    }
    # into the central compartment of a one-compartment model, with a modeled f() without an eta, repeated doses
    .base <- "
      cl <- exp(tcl + eta.cl); v <- exp(tv)
      d/dt(cent) <- -cl / v * cent
      f(cent) <- expit(tF)
      dur(cent) <- exp(tdur + eta.dur)
    "
    .ev <- et(amt = 100, cmt = "cent", rate = -2, ii = 6, addl = 1) |> et(.t)
    .check(
      .base,
      c("eta.dur", "eta.cl"),
      .ev,
      .pd,
      c("tcl", "tv", "tF", "tdur", "eta.dur", "eta.cl"),
      .t,
      kind = "infusion"
    )
    # two etas in the duration: the off-diagonal weight and the D_kl cross term
    .base <- sub("exp(tdur + eta.dur)", "exp(tdur + eta.dur + 0.5 * eta.cl * eta.dur)", .base, fixed = TRUE)
    .z <- .ctModel(.base, c("eta.dur", "eta.cl"), "infusion")
    expect_true(any(grepl("rx_lw_1_2_", .z$h$lines, fixed = TRUE)))
    .check(
      .base,
      c("eta.dur", "eta.cl"),
      .ev,
      .pd,
      c("tcl", "tv", "tF", "tdur", "eta.dur", "eta.cl"),
      .t,
      kind = "infusion"
    )
    # a steady-state dose has no contracted copy: an error, not a wrong sigma
    .ss <- et(amt = 100, cmt = "cent", rate = -2, ii = 12, ss = 1) |> et(c(1, 2, 4))
    expect_error(rxSolve(rxode2(.z$txt), .pd, .ss), "steady-state modeled-rate or modeled-duration")
  })

  test_that("an eta in a modeled rate: sigma gets the window's rate change and the stop's term quadratic in the amount", {
    .base <- paste0(.oral, "\nrate(depot) <- exp(trate + eta.rate)")
    .pr <- c(.p, trate = 3.5, eta.rate = 0.15, eta.cl = 0.1)
    .t <- c(0.4, 0.9, 1.3, 2.1, 3.3, 4.4, 6.2, 7.5, 9.3, 12.1)
    # two amounts: a stop term linear in the amount would be wrong for one of them
    .ev <- et(amt = 100, cmt = "depot", rate = -1) |> et(amt = 50, time = 6, cmt = "depot", rate = -1) |> et(.t)
    for (.m in c("liblsodaadj", "rk4s")) {
      .check(
        .base,
        c("eta.rate", "eta.ka"),
        .ev,
        .pr,
        c("tka", "tcl", "trate", "eta.rate", "eta.ka"),
        .t,
        method = .m,
        kind = "infusion"
      )
    }
    # into the central compartment, with a modeled f() without an eta (it stretches the window), repeated doses
    .base <- "
      cl <- exp(tcl + eta.cl); v <- exp(tv)
      d/dt(cent) <- -cl / v * cent
      f(cent) <- expit(tF)
      rate(cent) <- exp(trate + eta.rate + 0.5 * eta.cl * eta.rate)
    "
    .ev <- et(amt = 100, cmt = "cent", rate = -1, ii = 6, addl = 1) |>
      et(amt = 40, time = 15, cmt = "cent", rate = -1) |>
      et(c(.t, 15.5, 17))
    .z <- .ctModel(.base, c("eta.rate", "eta.cl"), "infusion")
    expect_true(any(grepl("rx_lw_1_2_", .z$h$lines, fixed = TRUE)))
    .check(
      .base,
      c("eta.rate", "eta.cl"),
      .ev,
      .pr,
      c("tcl", "tv", "tF", "trate", "eta.rate", "eta.cl"),
      c(.t, 15.5, 17),
      kind = "infusion"
    )
    # the rk4s sweep squares the amount of the stop's copy too
    .check(
      .base,
      c("eta.rate", "eta.cl"),
      .ev,
      .pr,
      c("tcl", "tv", "tF", "trate", "eta.rate", "eta.cl"),
      c(.t, 15.5, 17),
      method = "rk4s",
      kind = "infusion"
    )
    # cvodesadj has no dual for the squared stop: the subject is refused, not a wrong gradient
    .e1 <- .ev
    .e1$id <- 1L
    .nst <- length(rxModelVars(rxode2(.z$txt))$state)
    .pw <- c(.pr, rx_lw_1_1_ = 0.5, rx_lw_1_2_ = 0.3, rx_lw_2_2_ = 0.7)
    .seed <- function(m) {
      rxSolveAdjointSeeded(.z$txt, .e1, .pw, c("tcl", "trate"), list(list(matrix(1, 12L, .nst))), method = m)
    }
    # (the same call solves under liblsodaadj: the refusal is cvodesadj's, its reason printed to stderr)
    expect_equal(.seed("liblsodaadj")$ok, 1L)
    expect_error(suppressWarnings(.seed("cvodesadj")), "could not solve")
    # a rate linear in the eta: R_kl = 0, the copies declare f() only (the squared mark without the rate bit)
    .lin <- sub("exp(trate + eta.rate + 0.5 * eta.cl * eta.rate)", "30 + 10 * eta.rate", .base, fixed = TRUE)
    .zl <- .ctModel(.lin, c("eta.rate", "eta.cl"), "infusion")
    expect_false(any(grepl("^rate\\(rx_sg_", .zl$h$lines)))
    for (.m in c("liblsodaadj", "rk4s")) {
      .check(
        .lin,
        c("eta.rate", "eta.cl"),
        .ev,
        .pr,
        c("tcl", "tv", "tF", "eta.rate", "eta.cl"),
        c(.t, 15.5, 17),
        method = .m,
        kind = "infusion"
      )
    }
    # a steady-state dose has no contracted copy: an error, not a wrong sigma
    .ss <- et(amt = 100, cmt = "cent", rate = -1, ii = 12, ss = 1) |> et(c(1, 2, 4))
    expect_error(rxSolve(rxode2(.z$txt), .pr, .ss), "steady-state modeled-rate or modeled-duration")
  })
})
