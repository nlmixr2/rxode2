rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # cvodesadj and abs reverse each recorded piece with the compartments' on
  # flags and the dose history it was integrated with, and a compartment-off
  # record cuts that compartment's costate (#2252).  Against central
  # differences of the plain solve (helper-adjoint-fd.R).
  .two <- "
d/dt(central) <- -(cl/v)*central - (q/v)*central + (q/vp)*periph
d/dt(periph) <- (q/v)*central - (q/vp)*periph"
  .p2 <- c(cl = 1.1, v = 5, q = 0.8, vp = 7)
  .obs <- c(0.5, 1, 2, 3, 4, 5, 6, 8, 10, 12)
  .rec <- function(e, t, cmt) e |> et(time = t, amt = 0, evid = 2, cmt = cmt)
  .meths <- c("cvodesadj", "abs")
  .expectFd <- function(txt, ev, p, tol = 1e-6) {
    .ref <- .adjFd(txt, ev, p)
    .sc <- max(vapply(.ref, function(x) max(abs(x)), 0))
    for (.m in .meths) {
      .a <- rxSolveAdjointRk4(
        txt,
        ev,
        params = p,
        calcSens = names(p),
        method = .m,
        atol = 1e-10,
        rtol = 1e-10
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

  test_that("cvodesadj and abs: a compartment switched off (and on again)", {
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
      .expectFd(.two, .c[[.n]], .p2)
    }
    # a parameter-dependent initial condition: the off record resets the
    # compartment to the solve's fixed inits, not to periph(0)
    .expectFd(
      paste0("periph(0) <- p0\n", .two),
      .c$offPeriph,
      c(.p2, p0 = 3)
    )
    # an off record pushed by the model (evid_())
    .expectFd(
      paste0(.two, "\nif (t < 1e-8) evid_(3, 2, 0, -periph, 0, 0, 0, 0)"),
      et(amt = 100, cmt = "central") |> et(c(0.5, 1, 2, 4, 6)),
      .p2
    )
  })

  test_that("cvodesadj and abs: a dose history that changes between records", {
    .ot <- c(0.25, 0.5, 1, 2, 3, 4, 6, 8, 10, 12)
    .ev2 <- et(amt = 100, cmt = "depot") |>
      et(time = 4, amt = 60, cmt = "depot") |>
      et(.ot)
    .pk <- c(ka = 0.9, k = 0.25)
    .expectFd(
      "
d/dt(depot) <- -ka*depot
d/dt(cen) <- ka*depot - k*(1 + 0.05*tad(depot))*cen",
      .ev2,
      .pk
    )
    .expectFd(
      "
d/dt(depot) <- -ka*depot
d/dt(cen) <- ka*depot - k*(1 + 0.1*dosenum())*cen",
      .ev2,
      .pk
    )
    # transit() with a second phantom (evid = 7) record
    .expectFd(
      "
d/dt(depot) <- transit(n, mtt, bio) - ka*depot
d/dt(cen) <- ka*depot - k*cen",
      et(amt = 20, cmt = "depot", evid = 7) |>
        et(time = 5, amt = 10, cmt = "depot", evid = 7) |>
        et(.ot),
      c(n = 4.5, mtt = 1.3, bio = 0.8, ka = 0.9, k = 0.25)
    )
  })

  test_that("cvodesadj and abs: an off record with a modeled lag time is an error", {
    .ev <- et(amt = 100, cmt = "central") |>
      .rec(3, "-periph") |>
      .rec(6, "periph") |>
      et(.obs)
    for (.m in .meths) {
      .expectRefused(
        rxSolveAdjointRk4(
          paste0(.two, "\nalag(central) <- exp(ll)"),
          .ev,
          params = c(.p2, ll = -1),
          calcSens = c(names(.p2), "ll"),
          method = .m,
          atol = 1e-10,
          rtol = 1e-10
        ),
        label = .m
      )
    }
  })

  test_that("cvodesadj: an off record after a modeled-rate infusion ended is served", {
    .p <- c(.p2, lr = 3)
    .txt <- paste0(.two, "\nrate(central) <- exp(lr)")
    .ev <- et(amt = 100, rate = -1, cmt = "central") |>
      .rec(7, "-periph") |>
      .rec(9, "periph") |>
      et(.obs)
    .ref <- .adjFd(.txt, .ev, .p)
    .sc <- max(vapply(.ref, function(x) max(abs(x)), 0))
    .a <- rxSolveAdjointRk4(
      .txt,
      .ev,
      params = .p,
      calcSens = names(.p),
      method = "cvodesadj",
      atol = 1e-10,
      rtol = 1e-10
    )
    for (.n in names(.ref)) {
      expect_lt(max(abs(.a[[.n]] - .ref[[.n]])) / .sc, 1e-6, label = .n)
    }
  })

  test_that("cvodesadj: an off record ending a modeled-rate infusion is an error", {
    .expectRefused(rxSolveAdjointRk4(
      paste0(.two, "\nrate(central) <- exp(lr)"),
      et(amt = 100, rate = -1, cmt = "central") |>
        .rec(3, "-central") |>
        .rec(7, "central") |>
        et(.obs),
      params = c(.p2, lr = 3),
      calcSens = c(names(.p2), "lr"),
      method = "cvodesadj",
      atol = 1e-10,
      rtol = 1e-10
    ))
  })
})
