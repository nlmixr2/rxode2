rxTest({
  # Third-order forward sensitivities of a right-hand side reading
  # tad()/tlast()/tafd()/tfirst() of a dose moved by a modeled alag() (#1921):
  # the dose-time slots carry the third alag() derivatives and the switch of the
  # dose history jumps the third order.  Reference: Richardson differences of
  # the second-order sensitivities.
  .tad3 <- function(h, e, pars, .p = c("eta_ka", "eta_lag"), tol = 1e-6, lag = "exp(tlag + eta_lag)") {
    .ode <- sprintf(
      "
      ka <- exp(tka + eta_ka)
      cl <- exp(tcl)
      v  <- exp(tv)
      alag(depot) <- %s
      d/dt(depot)   <- -ka * depot * (1 + 0.1 * %s)
      d/dt(central) <-  ka * depot - cl / v * central - 0.02 * %s * central",
      lag,
      h,
      h
    )
    m2 <- rxode2(.ode, calcSens = .p, calcSens2 = .p, eventSens = "jump")
    m3 <- rxode2(.ode, calcSens = .p, calcSens2 = .p, calcSens3 = .p, eventSens = "jump")
    .sol <- function(m, p) {
      as.data.frame(rxSolve(m, e, p, atol = 1e-12, rtol = 1e-12, method = "dop853"))
    }
    s3 <- .sol(m3, pars)
    for (.r in .p) {
      .d <- function(h) {
        pp <- pm <- pars
        pp[.r] <- pp[.r] + h
        pm[.r] <- pm[.r] - h
        list(.sol(m2, pp), .sol(m2, pm))
      }
      .A <- .d(2e-3)
      .B <- .d(1e-3)
      for (.a in .p) {
        for (.b in .p) {
          for (.st in c("depot", "central")) {
            c2 <- sprintf("rx__sens_%s_BY_%s_BY_%s__", .st, .a, .b)
            c3 <- sprintf("rx__sens_%s_BY_%s_BY_%s_BY_%s__", .st, .a, .b, .r)
            fd <- (4 * (.B[[1]][[c2]] - .B[[2]][[c2]]) / 2e-3 - (.A[[1]][[c2]] - .A[[2]][[c2]]) / 4e-3) / 3
            expect_lt(max(abs(s3[[c3]] - fd)) / max(1, abs(fd)), tol, label = paste(h, c3))
          }
        }
      }
    }
  }

  test_that("third order of tad()/tlast()/tafd()/tfirst() of a dose with a modeled alag() matches FD (#1921)", {
    pars <- c(tka = log(1.1), tlag = log(0.4), eta_ka = 0.1, eta_lag = 0.1, tcl = log(2), tv = log(10))
    e <- et(amt = 50, cmt = "central") |>
      et(amt = 100, cmt = "depot") |>
      et(amt = 100, time = 6, cmt = "depot") |>
      et(seq(0.9, 12, by = 0.7))
    for (.h in c("tad0(depot)", "(t-tlast0(depot))", "tlast0(depot)", "tad()", "tafd0(depot)", "tfirst0(depot)")) {
      .tad3(.h, e, pars)
    }
  })

  test_that("third order with mixed alag() derivatives matches FD", {
    pars <- c(tka = log(1.1), tlag = log(0.4), eta_ka = 0.1, eta_lag = 0.1, tcl = log(2), tv = log(10))
    e <- et(amt = 100, cmt = "depot") |> et(seq(0.9, 12, by = 0.7))
    .tad3("tad0(depot)", e, pars, lag = "exp(tlag + eta_lag) * (1 + eta_ka + eta_ka * eta_lag)")
  })

  test_that("tad0() and tlast0() of the same dose share their slot: second and third order match FD", {
    # the slot is differentiated once, not once per call; the slot terms of
    # tad0() + tlast0() cancel, so the third-order jump runs without slot reads
    pars <- c(tka = log(1.1), tlag = log(0.4), eta_ka = 0.1, eta_lag = 0.1, tcl = log(2), tv = log(10))
    e <- et(amt = 50, cmt = "central") |>
      et(amt = 100, cmt = "depot") |>
      et(amt = 100, time = 6, cmt = "depot") |>
      et(seq(0.9, 12, by = 0.7))
    .ode <- "
      ka <- exp(tka + eta_ka); cl <- exp(tcl); v <- exp(tv)
      alag(depot) <- exp(tlag + eta_lag)
      d/dt(depot) <- -ka * depot * (1 + 0.1 * tad0(depot) * tlast0(depot))
      d/dt(central) <- ka * depot - cl / v * central - 0.02 * (tad0(depot) + tlast0(depot)) * central"
    .p <- c("eta_ka", "eta_lag")
    m1 <- rxode2(.ode, calcSens = .p, eventSens = "jump")
    m2 <- rxode2(.ode, calcSens = .p, calcSens2 = .p, eventSens = "jump")
    .sol <- function(m, p) {
      as.data.frame(rxSolve(m, e, p, atol = 1e-12, rtol = 1e-12, method = "dop853"))
    }
    s2 <- .sol(m2, pars)
    for (.r in .p) {
      .d <- function(h, .c) {
        pp <- pm <- pars
        pp[.r] <- pp[.r] + h
        pm[.r] <- pm[.r] - h
        (.sol(m1, pp)[[.c]] - .sol(m1, pm)[[.c]]) / (2 * h)
      }
      for (.a in .p) {
        for (.st in c("depot", "central")) {
          .c1 <- sprintf("rx__sens_%s_BY_%s__", .st, .a)
          fd <- (4 * .d(1e-3, .c1) - .d(2e-3, .c1)) / 3
          expect_equal(s2[[sprintf("rx__sens_%s_BY_%s_BY_%s__", .st, .a, .r)]], fd, tolerance = 1e-6)
        }
      }
    }
    .tad3("(tad0(depot) + tlast0(depot))", e, pars)
  })

  test_that("a time variation too fast for the moving third-order rows gives non-finite sensitivities", {
    .ode <- "
      alag(depot) <- exp(tlag + eta_lag)
      d/dt(depot) <- -exp(tka) * depot * (1 + 0.1 * sin(30000 * t))
      d/dt(central) <- exp(tka) * depot - 0.2 * central"
    .p <- "eta_lag"
    .pars <- c(tka = 0, tlag = log(0.4), eta_lag = 0)
    e <- et(amt = 100, cmt = "depot") |> et(c(0.2, 1, 2))
    m2 <- rxode2(.ode, calcSens = .p, calcSens2 = .p, eventSens = "jump")
    s2 <- as.data.frame(rxSolve(m2, e, .pars, method = "dop853"))
    expect_true(all(is.finite(s2$rx__sens_central_BY_eta_lag_BY_eta_lag__)))
    m3 <- rxode2(.ode, calcSens = .p, calcSens2 = .p, calcSens3 = .p, eventSens = "jump")
    expect_error(
      suppressWarnings(rxSolve(m3, e, .pars, method = "dop853")),
      "could not solve"
    )
  })

  test_that("third-order tad() sensitivities with fewer calcSens2/calcSens3 parameters match the full sets", {
    pars <- c(tka = log(1.1), tlag = log(0.4), eta_ka = 0.1, eta_lag = 0.1, tcl = log(2), tv = log(10))
    e <- et(amt = 100, cmt = "depot") |>
      et(amt = 100, time = 6, cmt = "depot") |>
      et(seq(0.9, 12, by = 0.7))
    .ode <- "
      ka <- exp(tka + eta_ka); cl <- exp(tcl); v <- exp(tv)
      alag(depot) <- exp(tlag + eta_lag) * (1 + eta_ka)
      d/dt(depot) <- -ka * depot * (1 + 0.1 * tad0(depot))
      d/dt(central) <- ka * depot - cl / v * central - 0.02 * tad0(depot) * central"
    .p2 <- c("eta_ka", "eta_lag")
    .p1 <- c(.p2, "tcl")
    .sol <- function(m) {
      as.data.frame(rxSolve(m, e, pars, atol = 1e-12, rtol = 1e-12, method = "dop853"))
    }
    a <- .sol(rxode2(.ode, calcSens = .p1, calcSens2 = .p2, calcSens3 = .p2, eventSens = "jump"))
    b <- .sol(rxode2(.ode, calcSens = .p1, calcSens2 = .p1, calcSens3 = .p1, eventSens = "jump"))
    .c <- grep("^rx__sens_", names(a), value = TRUE)
    expect_true(any(grepl("_BY_.*_BY_.*_BY_", .c)))
    for (.n in .c) {
      expect_equal(a[[.n]], b[[.n]], tolerance = 1e-8, label = .n)
    }
  })

  test_that("third order with a modeled alag() and a right-hand side reading t matches FD (#1921)", {
    pars <- c(tka = log(1.1), tlag = log(0.4), eta_ka = 0.1, eta_lag = 0.1, tcl = log(2), tv = log(10))
    e <- et(amt = 100, cmt = "depot") |>
      et(amt = 100, time = 6, cmt = "depot") |>
      et(seq(0.9, 12, by = 0.7))
    .tad3("(0.2 * t)", e, pars)
  })

  test_that("third order with a modeled alag() and a right-hand side reading sin(t) at a late dose", {
    # the moving rows' time differences do not scale with |t|
    pars <- c(tka = log(1.1), tlag = log(0.4), eta_ka = 0.1, eta_lag = 0.1, tcl = log(2), tv = log(10))
    e <- et(amt = 100, time = 1e5, cmt = "depot") |>
      et(amt = 100, time = 1e5 + 6, cmt = "depot") |>
      et(1e5 + seq(0.9, 12, by = 0.7))
    .tad3("sin(2 * t)", e, pars)
  })

  test_that("third order of the #1921 model: tad0() read only by central", {
    .ode <- "
      ka <- exp(tka + eta_ka); cl <- exp(tcl); v <- exp(tv)
      alag(depot) <- exp(tlag + eta_lag)
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl / v * central - 0.02 * tad0(depot) * central"
    .p <- c("eta_ka", "eta_lag")
    m3 <- rxode2(.ode, calcSens = .p, calcSens2 = .p, calcSens3 = .p, eventSens = "jump")
    m2 <- rxode2(.ode, calcSens = .p, calcSens2 = .p, eventSens = "jump")
    pars <- c(tka = log(1.1), tlag = log(0.4), eta_ka = 0, eta_lag = 0, tcl = log(2), tv = log(10))
    e <- et(amt = 100, cmt = "depot", ii = 6, addl = 1) |> et(seq(0.9, 12, by = 0.7))
    .sol <- function(m, p) {
      as.data.frame(rxSolve(m, e, p, atol = 1e-12, rtol = 1e-12, method = "dop853"))
    }
    s3 <- .sol(m3, pars)
    .d <- function(h) {
      pp <- pm <- pars
      pp["eta_lag"] <- pp["eta_lag"] + h
      pm["eta_lag"] <- pm["eta_lag"] - h
      (.sol(m2, pp)$rx__sens_central_BY_eta_lag_BY_eta_lag__ -
        .sol(m2, pm)$rx__sens_central_BY_eta_lag_BY_eta_lag__) /
        (2 * h)
    }
    fd <- (4 * .d(1e-3) - .d(2e-3)) / 3
    expect_equal(s3$rx__sens_central_BY_eta_lag_BY_eta_lag_BY_eta_lag__, fd, tolerance = 1e-6)
  })
})
