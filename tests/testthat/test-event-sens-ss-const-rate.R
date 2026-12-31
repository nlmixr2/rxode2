rxTest({
  # Forward sensitivities of a constant steady-state infusion (AMT = 0, SS = 1):
  # d(rate)/dp of a modeled rate() while the state reaches steady state, and the
  # end of the infusion moved by alag().  Reference: Richardson differences.
  .body <- "\nd/dt(depot) <- -ka*depot\nd/dt(central) <- ka*depot - ke*central"
  .obs <- c(0.5, 2, 4.3, 8, 11.5)
  .ev <- function(rate, later = FALSE) {
    .d <- data.frame(id = 1, time = 3, evid = 1, amt = 0, rate = rate, ss = 1, ii = 0, cmt = 1)
    if (later) {
      .d <- rbind(.d, data.frame(id = 1, time = 9, evid = 1, amt = 20, rate = rate, ss = 0, ii = 0, cmt = 1))
    }
    rbind(.d, data.frame(id = 1, time = 3 + .obs, evid = 0, amt = 0, rate = 0, ss = 0, ii = 0, cmt = 2))
  }
  .sv <- function(m, p, e) {
    as.data.frame(rxSolve(
      m,
      p,
      e,
      atol = 1e-12,
      rtol = 1e-12,
      atolSens = 1e-12,
      rtolSens = 1e-12,
      ssAtol = 1e-13,
      ssRtol = 1e-13,
      ssAtolSens = 1e-13,
      ssRtolSens = 1e-13,
      maxSS = 100000,
      cores = 1
    ))
  }
  # relative error of column v of m against differences of column v0 of m0 in n
  .err <- function(m, m0, v, v0, n, p, e) {
    .d <- function(h) {
      .a <- .b <- p
      .a[n] <- .a[n] + h
      .b[n] <- .b[n] - h
      (.sv(m0, .a, e)[[v0]] - .sv(m0, .b, e)[[v0]]) / (2 * h)
    }
    .r <- (4 * .d(5e-4) - .d(1e-3)) / 3
    max(abs(.sv(m, p, e)[[v]] - .r)) / max(abs(.r), 1e-2) # (some are 0: only the noise of the difference, up to 3e-9, is left)
  }
  .col <- function(...) paste0("rx__sens_central", paste0("_BY_", c(...), collapse = ""), "__")
  # every column of central of order up to `order` against differences one order lower
  .check <- function(mod, cs, p, e, order) {
    .txt <- paste0(mod, .body)
    .m <- list(
      rxode2(.txt),
      rxode2(.txt, calcSens = cs, eventSens = "jump"),
      rxode2(.txt, calcSens = cs, calcSens2 = cs, eventSens = "jump")
    )
    if (order == 3) {
      .m <- c(.m, list(rxode2(.txt, calcSens = cs, calcSens2 = cs, calcSens3 = cs, eventSens = "jump")))
    }
    for (.a in cs) {
      expect_lt(.err(.m[[2]], .m[[1]], .col(.a), "central", .a, p, e), 1e-6)
      for (.b in cs) {
        if (order > 1) {
          expect_lt(.err(.m[[3]], .m[[2]], .col(.a, .b), .col(.a), .b, p, e), 1e-6)
        }
        for (.c in cs) {
          if (order > 2) {
            expect_lt(.err(.m[[4]], .m[[3]], .col(.a, .b, .c), .col(.a, .b), .c, p, e), 1e-6)
          }
        }
      }
    }
  }
  .p <- c(trate = 2, ka = 1.3, ke = 0.2, tl = -0.7, b = 0.3)

  test_that("modeled rate(): first and second order", {
    .check("rate(depot) <- exp(trate + b*ke)", c("trate", "ke", "b"), .p, .ev(-1), 2)
    .check("rate(depot) <- exp(trate + b*ke)", c("trate", "ke", "b"), .p, .ev(-1, later = TRUE), 2)
  })

  test_that("modeled rate() with alag(): first to third order", {
    .check("rate(depot) <- exp(trate)\nalag(depot) <- exp(tl)", c("trate", "tl"), .p, .ev(-1), 3)
    .check("rate(depot) <- exp(trate + b*ke)\nalag(depot) <- exp(tl)", c("trate", "tl", "ke"), .p, .ev(-1, TRUE), 2)
  })

  test_that("modeled rate() that reads a state: read before the steady state at both ends", {
    .rate <- "rate(depot) <- exp(trate)*(1 + b*central)"
    .cs <- c("trate", "ke", "b")
    .check(.rate, .cs, .p, .ev(-1), 2)
    # with drug on board: rate() and its derivatives read the state the ss dose replaces
    .before <- data.frame(id = 1, time = 0, evid = 1, amt = 20, rate = 0, ss = 0, ii = 0, cmt = 1)
    .check(.rate, .cs, .p, rbind(.before, .ev(-1)), 2)
    .check(.rate, "ke", .p, rbind(.before, .ev(-1)), 3)
    .check(paste0(.rate, "\nalag(depot) <- exp(tl)"), c("trate", "tl"), .p, .ev(-1), 3)
    # alag() also moves the time rate() reads the state
    .check(paste0(.rate, "\nalag(depot) <- exp(tl)"), c("trate", "tl"), .p, rbind(.before, .ev(-1)), 3)
    .check(paste0(.rate, "\nalag(depot) <- exp(tl)"), c("tl", "ke", "b"), .p, rbind(.before, .ev(-1)), 2)
  })

  test_that("a lag that only its third derivative moves: rate() reads the state at the moved time", {
    .txt <- paste0("rate(depot) <- exp(trate) + central\nalag(depot) <- 0.5 + tl^3", .body)
    .m2 <- rxode2(.txt, calcSens = "tl", calcSens2 = "tl", eventSens = "jump")
    .m3 <- rxode2(.txt, calcSens = "tl", calcSens2 = "tl", calcSens3 = "tl", eventSens = "jump")
    .before <- data.frame(id = 1, time = 0, evid = 1, amt = 20, rate = 0, ss = 0, ii = 0, cmt = 1)
    .ss <- .ev(-1)
    .ss$time[2] <- 3.8 # not at the lagged start
    .dose <- .ss
    .dose$amt[1] <- 10
    .dose$ss[1] <- 0
    for (.e in list(.ss, .dose)) {
      .p0 <- c(.p[names(.p) != "tl"], tl = 0)
      expect_lt(.err(.m3, .m2, .col("tl", "tl", "tl"), .col("tl", "tl"), "tl", .p0, rbind(.before, .e)), 1e-6)
    }
  })

  test_that("data rate with alag(): first to third order", {
    .check("alag(depot) <- exp(tl)", c("tl", "ke"), .p, .ev(5), 3)
    # another covariate where the dose lands than at its record, whose steady state it starts from
    .e <- .ev(5)
    .e$WT <- seq(0.7, 1.2, 0.1)
    .check("ka <- exp(lka)*WT\nalag(depot) <- exp(tl)*WT", c("tl", "lka"), c(lka = 0.2, .p[c("ke", "tl")]), .e, 3)
  })

  # an infusion lasting exactly ii: the state is that of a constant rate, its
  # sensitivities to what moves the stop are not
  .full <- function(rate, amt = 30) {
    data.frame(
      id = 1,
      time = c(3, 3 + .obs),
      evid = c(1, rep(0, 5)),
      amt = c(amt, rep(0, 5)),
      rate = c(rate, rep(0, 5)),
      ss = c(1, rep(0, 5)),
      ii = c(6, rep(0, 5)),
      cmt = c(1, rep(2, 5))
    )
  }
  .p2 <- c(.p, tf = 0, tr = log(5), td = log(6))

  test_that("an infusion lasting ii: fixed rate with f(), modeled rate() and dur()", {
    .check("f(depot) <- exp(tf)", c("tf", "ke"), .p2, .full(5), 2)
    # no observation next to the lagged start, where the differences would straddle it
    .check(
      "f(depot) <- exp(tf)\nalag(depot) <- exp(tl)",
      c("tf", "tl"),
      c(.p2[names(.p2) != "tl"], tl = -1.5),
      .full(5),
      2
    )
    .check("rate(depot) <- exp(tr)", c("tr", "ke"), .p2, .full(-1), 2)
    .check("dur(depot) <- exp(td)\nf(depot) <- exp(tf)", c("td", "tf"), .p2, .full(-2), 2)
  })

  test_that("a constant steady-state infusion lands while its right-hand side moves in time: second order", {
    .txt <- "cl <- exp(tcl + 0.3*WT)\nd/dt(cent) <- -cl*cent*(1 + cent/90)\nalag(cent) <- exp(tlag)"
    .e <- data.frame(time = c(0, 2, 2.3, 2.9, 4, 6), evid = c(1, 1, 0, 0, 0, 0), amt = c(40, 0, 0, 0, 0, 0))
    .e$rate <- c(0, 20, 0, 0, 0, 0)
    .e$ss <- c(0, 1, 0, 0, 0, 0)
    .e$WT <- c(0.5, 1, 1.4, 0.6, 1.8, 1)
    .e$cmt <- "cent"
    .q <- c(tcl = -1, tlag = -0.3)
    .cs <- names(.q)
    .m <- rxode2(.txt, calcSens = .cs, calcSens2 = .cs)
    .s <- function(p) {
      as.data.frame(rxSolve(
        .m,
        p,
        .e,
        covsInterpolation = "linear",
        method = "dop853",
        atol = 1e-12,
        rtol = 1e-12,
        ssAtol = 1e-12,
        ssRtol = 1e-12,
        maxSS = 5000
      ))
    }
    .s0 <- .s(.q)
    for (.a in .cs) {
      for (.b in .cs) {
        .d <- .q * 0
        .d[.b] <- 1e-3
        .n <- paste0("rx__sens_cent_BY_", .a, "__")
        .fd <- (8 * (.s(.q + .d)[[.n]] - .s(.q - .d)[[.n]]) - (.s(.q + 2 * .d)[[.n]] - .s(.q - 2 * .d)[[.n]])) / 0.012
        expect_equal(.s0[[paste0("rx__sens_cent_BY_", .a, "_BY_", .b, "__")]], .fd, tolerance = 1e-7)
      }
    }
  })
})
