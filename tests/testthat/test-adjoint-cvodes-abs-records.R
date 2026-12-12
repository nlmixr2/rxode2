rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # compartment-off records (helper-adjoint-cvodes-abs.R)
  test_that("cvodesadj and abs: a compartment switched off (and on again)", {
    .c <- list(
      offPeriph = et(amt = 100, cmt = "central") |>
        .caRec(3, "-periph") |>
        .caRec(6, "periph") |>
        et(.caObs),
      offCentral = et(amt = 100, cmt = "central") |>
        .caRec(3, "-central") |>
        .caRec(6, "central") |>
        et(.caObs),
      atObs = et(amt = 100, cmt = "central") |>
        .caRec(4, "-periph") |>
        .caRec(8, "periph") |>
        et(.caObs),
      neverOn = et(amt = 100, cmt = "central") |>
        .caRec(3, "-periph") |>
        et(.caObs),
      doseOn = et(amt = 100, cmt = "central") |>
        .caRec(3, "-periph") |>
        et(time = 7, amt = 50, cmt = "periph") |>
        et(.caObs)
    )
    for (.n in names(.c)) {
      .caExpectFd(.caTwo, .c[[.n]], .caP2)
    }
    # a parameter-dependent initial condition: the off record resets the
    # compartment to the solve's fixed inits, not to periph(0)
    .caExpectFd(
      paste0("periph(0) <- p0\n", .caTwo),
      .c$offPeriph,
      c(.caP2, p0 = 3)
    )
    # an off record pushed by the model (evid_())
    .caExpectFd(
      paste0(.caTwo, "\nif (t < 1e-8) evid_(3, 2, 0, -periph, 0, 0, 0, 0)"),
      et(amt = 100, cmt = "central") |> et(c(0.5, 1, 2, 4, 6)),
      .caP2
    )
  })

  test_that("cvodesadj and abs: an off record ending a running fixed-rate infusion", {
    .caExpectFd(
      .caTwo,
      et(amt = 50, rate = 10, cmt = "periph") |>
        et(amt = 100, cmt = "central") |>
        .caRec(3, "-periph") |>
        .caRec(6, "periph") |>
        et(.caObs),
      .caP2
    )
  })

  test_that("an off record in a subject that takes no step", {
    # every record at t = 0: the sensitivity is dX0/dp changed by the records
    .ic <- paste0("central(0) <- c0\nperiph(0) <- p0\n", .caTwo)
    .p <- c(.caP2, c0 = 2, p0 = 3)
    .ev <- et(time = 0, amt = 0, evid = 2, cmt = "-periph") |> et(0)
    for (.m in c(.caMeths, "rk4s", "liblsodaadj")) {
      .a <- rxSolveAdjointRk4(.ic, .ev, params = .p, calcSens = names(.p), method = .m)
      expect_equal(.a$rx__sens_periph_BY_p0__, 0, label = .m)
      expect_equal(.a$rx__sens_central_BY_c0__, 1, label = .m)
    }
  })

  test_that("abs: off records on several threads match one thread", {
    .ev <- rbind(
      as.data.frame(
        et(amt = 100, cmt = "central") |> .caRec(3, "-periph") |> .caRec(6, "periph") |> et(.caObs) |> et(id = 1:2)
      ),
      as.data.frame(
        et(amt = 100, cmt = "central") |> .caRec(4, "-central") |> .caRec(8, "central") |> et(.caObs) |> et(id = 3:4)
      )
    )
    .s <- lapply(c(1L, 2L), function(.cores) {
      as.data.frame(rxSolveAdjointRk4(
        .caTwo,
        .ev,
        params = .caP2,
        calcSens = names(.caP2),
        method = "abs",
        cores = .cores
      ))
    })
    expect_equal(.s[[1]], .s[[2]])
  })

  test_that("cvodesadj and abs: an off record with a modeled lag time is an error", {
    # the off record into central moves with central's lag time
    .ev <- et(amt = 100, cmt = "central") |>
      .caRec(3, "-central") |>
      .caRec(6, "central") |>
      et(.caObs)
    for (.m in .caMeths) {
      .caExpectRefused(
        rxSolveAdjointRk4(
          paste0(.caTwo, "\nalag(central) <- exp(ll)"),
          .ev,
          params = c(.caP2, ll = -1),
          calcSens = c(names(.caP2), "ll"),
          method = .m,
          atol = 1e-10,
          rtol = 1e-10
        ),
        label = .m
      )
    }
  })

  test_that("cvodesadj and abs: an off record into a compartment without a modeled lag", {
    # a modeled lag time of another compartment, and a fixed one of this one
    .ev <- et(amt = 100, cmt = "central") |>
      .caRec(3, "-periph") |>
      .caRec(6, "periph") |>
      et(.caObs)
    .caExpectFd(paste0(.caTwo, "\nalag(central) <- exp(ll)"), .ev, c(.caP2, ll = -1))
    .caExpectFd(
      paste0(.caTwo, "\nalag(central) <- 0.5\nalag(periph) <- 0.3"),
      et(amt = 100, cmt = "central") |> .caRec(3, "-central") |> .caRec(6, "central") |> et(.caObs),
      .caP2
    )
  })

  test_that("cvodesadj: an off record after a modeled-rate infusion ended is served", {
    .p <- c(.caP2, lr = 3)
    .txt <- paste0(.caTwo, "\nrate(central) <- exp(lr)")
    .ev <- et(amt = 100, rate = -1, cmt = "central") |>
      .caRec(7, "-periph") |>
      .caRec(9, "periph") |>
      et(.caObs)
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
    .caExpectRefused(rxSolveAdjointRk4(
      paste0(.caTwo, "\nrate(central) <- exp(lr)"),
      et(amt = 100, rate = -1, cmt = "central") |>
        .caRec(3, "-central") |>
        .caRec(7, "central") |>
        et(.caObs),
      params = c(.caP2, lr = 3),
      calcSens = c(names(.caP2), "lr"),
      method = "cvodesadj",
      atol = 1e-10,
      rtol = 1e-10
    ))
  })
})
