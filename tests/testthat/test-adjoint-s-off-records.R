rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # central differences of the plain solve (dop853, 1e-13), Richardson-extrapolated
  .adjFdSolve <- function(m, ev, p, method = "dop853", ...) {
    .r <- rxSolve(
      m,
      ev,
      params = p,
      method = method,
      atol = 1e-13,
      rtol = 1e-13,
      ssAtol = 1e-13,
      ssRtol = 1e-13,
      maxSS = 50000,
      ...
    )
    as.data.frame(.r)
  }

  # Central finite difference of rxSolve() for each parameter in `cs` at a relative
  # step h0, named like the adjoint output (rx__sens_<state>_BY_<param>__): dop853
  # (or `method`) with tight solver and steady-state tolerances; `...` goes to
  # rxSolve().
  .adjFdStep <- function(m, ev, p, cs, h0, method = "dop853", ...) {
    .ret <- list()
    for (.pn in cs) {
      .h <- max(abs(p[[.pn]]), 1) * h0
      .pu <- p
      .pd <- p
      .pu[.pn] <- .pu[.pn] + .h
      .pd[.pn] <- .pd[.pn] - .h
      .u <- .adjFdSolve(m, ev, .pu, method, ...)
      .d <- .adjFdSolve(m, ev, .pd, method, ...)
      for (.s in rxStateOde(m)) {
        .ret[[paste0("rx__sens_", .s, "_BY_", .pn, "__")]] <- (.u[[.s]] -
          .d[[.s]]) /
          (2 * .h)
      }
    }
    .ret
  }

  # The finite-difference reference for the adjoint tests: Richardson-extrapolated
  # from relative steps of 1e-4 and 5e-5, which removes the O(h^2) error.
  .adjFd <- function(txt, ev, p, cs = names(p), ...) {
    .m <- rxode2(txt)
    .a <- .adjFdStep(.m, ev, p, cs, 1e-4, ...)
    .b <- .adjFdStep(.m, ev, p, cs, 5e-5, ...)
    for (.n in names(.a)) {
      .a[[.n]] <- (4 * .b[[.n]] - .a[[.n]]) / 3
    }
    .a
  }

  # The one-step `s` methods' discrete adjoint across compartment-off records (a negative compartment, evid = 2) and
  # a dose history that changes between records (EVID 7 transit records, several doses with tad() / podo()): a
  # switched-off compartment has d/dt = 0 and reads as 0 until a dose or an evid = 2 record switches it on; the
  # reversal evaluates every recorded step with the on flags and the dose history that step was integrated with,
  # and the record's transpose cuts the compartment's costate.  Against central differences of the plain solve.
  .two <- "
d/dt(central) <- -(cl/v)*central - (q/v)*central + (q/vp)*periph
d/dt(periph) <- (q/v)*central - (q/vp)*periph"
  .p2 <- c(cl = 1.1, v = 5, q = 0.8, vp = 7)
  .obs <- c(0.5, 1, 2, 3, 4, 5, 6, 8, 10, 12)
  .rec <- function(e, t, cmt) e |> et(time = t, amt = 0, evid = 2, cmt = cmt)
  .meths <- c("rk4s", "dop853s", "radauiia5s", "ros4s", "dop853s+ros4s")
  .expectFo <- function(txt, ev, p, meth = .meths, tol = 1e-5) {
    .ref <- .adjFd(txt, ev, p)
    .sc <- max(vapply(.ref, function(x) max(abs(x)), 0))
    for (.m in meth) {
      .a <- rxSolveAdjointRk4(
        txt,
        ev,
        params = p,
        calcSens = names(p),
        method = .m,
        atol = 1e-10,
        rtol = 1e-10,
        hmin = if (.m == "rk4s") 0.001 else 0
      )
      expect_equal(nrow(.a), length(.ref[[1]]), label = .m)
      for (.n in names(.ref)) {
        expect_lt(
          max(abs(.a[[.n]] - .ref[[.n]])) / .sc,
          tol,
          label = paste(.m, .n)
        )
      }
    }
  }

  # a refused subject: the solve stops, and the printed reason names the record the adjoint cannot reverse
  .expectRefused <- function(expr, label = NULL) {
    .out <- utils::capture.output(
      .err <- tryCatch(suppressWarnings(expr), error = function(e) e)
    )
    expect_s3_class(.err, "error")
    expect_match(conditionMessage(.err), "could not solve", label = label)
    expect_true(
      any(grepl("cannot reverse a record", .out, fixed = TRUE)),
      label = label
    )
  }

  test_that("a compartment switched off and on again", {
    .c <- list(
      offPeriph = et(amt = 100, cmt = "central") |>
        .rec(3, "-periph") |>
        .rec(6, "periph") |>
        et(.obs),
      offCentral = et(amt = 100, cmt = "central") |>
        .rec(3, "-central") |>
        .rec(6, "central") |>
        et(.obs),
      atObs = et(amt = 100, cmt = "central") |>
        .rec(4, "-periph") |>
        .rec(8, "periph") |>
        et(.obs),
      neverOn = et(amt = 100, cmt = "central") |>
        .rec(3, "-periph") |>
        et(.obs),
      doseOn = et(amt = 100, cmt = "central") |>
        .rec(3, "-periph") |>
        et(time = 7, amt = 50, cmt = "periph") |>
        et(.obs)
    )
    for (.n in names(.c)) {
      .expectFo(.two, .c[[.n]], .p2)
    }
    # a right-hand side that reads t: the Rosenbrock df/dt term of an off step
    .twoT <- "
d/dt(central) <- -(cl/v)*central - (q/v)*central + (q/vp)*periph
d/dt(periph) <- (q/v)*central*exp(-0.1*t) - (q/vp)*periph"
    for (.n in c("offPeriph", "neverOn")) {
      .expectFo(
        .twoT,
        .c[[.n]],
        .p2,
        meth = c("ros4s", "dop853s+ros4s"),
        tol = 1e-8
      )
    }
  })

  test_that("an off record with a steady-state dose", {
    # on again before the end: the period runs with the on flags the solve ends with
    .expectFo(
      .two,
      et(amt = 100, ii = 12, ss = 1, cmt = "central") |>
        .rec(3, "-periph") |>
        .rec(6, "periph") |>
        et(.obs),
      .p2,
      meth = c("rk4s", "dop853s")
    )
    # never on again: an error, not a wrong value
    .expectRefused(
      rxSolveAdjointRk4(
        .two,
        et(amt = 100, ii = 12, ss = 1, cmt = "central") |>
          .rec(3, "-periph") |>
          et(.obs),
        params = .p2,
        calcSens = names(.p2),
        method = "rk4s"
      )
    )
    # switched off before the steady-state dose and never on again
    .expectRefused(
      rxSolveAdjointRk4(
        .two,
        et(amt = 50, cmt = "central") |>
          .rec(1, "-periph") |>
          et(time = 2, amt = 100, ii = 12, ss = 1, cmt = "central") |>
          et(.obs),
        params = .p2,
        calcSens = names(.p2),
        method = "rk4s"
      )
    )
  })

  test_that("a dose history that changes between records: tad(), podo() and EVID 7", {
    .ot <- c(0.25, 0.5, 1, 2, 3, 4, 6, 8, 10, 12)
    # (the stiff methods cannot differentiate tad() or transit())
    .td <- "
d/dt(depot) <- -ka*depot
d/dt(cen) <- ka*depot - k*(1 + 0.05*tad(depot))*cen"
    .expectFo(
      .td,
      et(amt = 100, cmt = "depot") |>
        et(time = 4, amt = 60, cmt = "depot") |>
        et(.ot),
      c(ka = 0.9, k = 0.25),
      meth = c("rk4s", "dop853s")
    )
    .dn <- "
d/dt(depot) <- -ka*depot
d/dt(cen) <- ka*depot - k*(1 + 0.1*dosenum())*cen"
    .expectFo(
      .dn,
      et(amt = 100, cmt = "depot") |>
        et(time = 4, amt = 60, cmt = "depot") |>
        et(.ot),
      c(ka = 0.9, k = 0.25),
      meth = c("rk4s", "dop853s")
    )
    # a fixed lag time: the doses' history records come from the sorted, lagged records
    .tl <- "
d/dt(depot) <- -ka*depot
d/dt(cen) <- ka*depot - k*(1 + 0.05*tad0(depot) + 0.1*dosenum())*cen
alag(depot) <- 0.7"
    .expectFo(
      .tl,
      et(amt = 100, cmt = "depot") |>
        et(time = 4, amt = 60, cmt = "depot") |>
        et(.ot),
      c(ka = 0.9, k = 0.25),
      meth = c("rk4s", "dop853s")
    )
    .tx <- "
d/dt(depot) <- transit(n, mtt, bio) - ka*depot
d/dt(cen) <- ka*depot - k*cen"
    .pT <- c(n = 4.5, mtt = 1.3, bio = 0.8, ka = 0.9, k = 0.25)
    .ev <- et(amt = 20, cmt = "depot", evid = 7) |>
      et(time = 5, amt = 10, cmt = "depot", evid = 7) |>
      et(.ot)
    .expectFo(.tx, .ev, .pT, meth = c("rk4s", "dop853s"))
  })
  test_that("an off record with a modeled lag time is an error, not a wrong value", {
    .lg <- paste0(.two, "\nalag(central) <- exp(ll)")
    .ev <- et(amt = 100, cmt = "central") |>
      .rec(3, "-periph") |>
      .rec(6, "periph") |>
      et(.obs)
    .expectRefused(rxSolveAdjointRk4(
      .lg,
      .ev,
      params = c(.p2, ll = -1),
      calcSens = c(names(.p2), "ll"),
      method = "dop853s",
      atol = 1e-10,
      rtol = 1e-10
    ))
  })
  test_that("an off record into a compartment with a modeled rate infusion is an error, not a wrong value", {
    .ir <- paste0(.two, "\nrate(central) <- exp(lr)")
    .ev <- et(amt = 100, rate = -1, cmt = "central") |>
      .rec(3, "-central") |>
      .rec(7, "central") |>
      et(.obs)
    .expectRefused(rxSolveAdjointRk4(
      .ir,
      .ev,
      params = c(.p2, lr = 3),
      calcSens = c(names(.p2), "lr"),
      method = "dop853s",
      atol = 1e-10,
      rtol = 1e-10
    ))
  })

  test_that("the other adjoint engines refuse a compartment-off record", {
    .ev <- et(amt = 100, cmt = "central") |>
      .rec(3, "-periph") |>
      .rec(6, "periph") |>
      et(.obs)
    for (.m in c("cvodesadj", "abs")) {
      .expectRefused(
        rxSolveAdjointRk4(
          .two,
          .ev,
          params = .p2,
          calcSens = names(.p2),
          method = .m,
          atol = 1e-10,
          rtol = 1e-10
        ),
        label = .m
      )
    }
  })

  test_that("cvodesadj and abs: a phantom record before the first step is served, a later one is an error", {
    .tp <- "d/dt(cen) <- -k*(1 + 0.05*tad(cen))*cen\ncen(0) <- c0"
    .pp <- c(k = 0.3, c0 = 2)
    .pr <- function(...) data.frame(id = 1L, evid = 7L, amt = 5, cmt = "cen", ...)
    .ob <- function(tt) data.frame(id = 1L, time = tt, evid = 0L, amt = 0, cmt = "cen")
    .first <- rbind(.pr(time = 0), .ob(c(0.5, 1, 2, 4)))
    .later <- rbind(.pr(time = 0), .pr(time = 2), .ob(c(0.5, 1, 2, 4)))
    .ref <- .adjFd(.tp, .first, .pp)
    for (.m in c("cvodesadj", "abs")) {
      .a <- rxSolveAdjointRk4(.tp, .first, params = .pp, calcSens = names(.pp), method = .m, atol = 1e-10, rtol = 1e-10)
      for (.n in names(.ref)) {
        expect_equal(.a[[.n]], .ref[[.n]], tolerance = 1e-5, label = paste(.m, .n))
      }
      # tad() with a second phantom dose: refused before the solve, as a dose history that changes
      expect_error(
        rxSolveAdjointRk4(
          .tp,
          .later,
          params = .pp,
          calcSens = names(.pp),
          method = .m,
          atol = 1e-10,
          rtol = 1e-10
        ),
        "dose history",
        label = .m
      )
    }
  })
})
