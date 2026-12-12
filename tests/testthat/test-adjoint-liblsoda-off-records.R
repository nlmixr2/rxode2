rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # liblsodaadj across compartment-off records (#2333): every recorded step is
  # reversed with the on flags and dose history it was integrated with, and the
  # record cuts the compartment's costate.  Against central differences of the
  # plain solve (helper-adjoint-fd.R, helper-adjoint-cvodes-abs.R).
  .lsExpectFd <- function(txt, ev, p, tol = 1e-6) {
    .ref <- .adjFd(txt, ev, p)
    .sc <- max(vapply(.ref, function(x) max(abs(x)), 0))
    .a <- rxSolveAdjointRk4(
      txt,
      ev,
      params = p,
      calcSens = names(p),
      method = "liblsodaadj",
      atol = 1e-10,
      rtol = 1e-10
    )
    expect_equal(nrow(.a), length(.ref[[1]]))
    for (.n in names(.ref)) {
      expect_lt(max(abs(.a[[.n]] - .ref[[.n]])) / .sc, tol, label = .n)
    }
  }
  .lsRefused <- function(txt, ev, p) {
    .caExpectRefused(rxSolveAdjointRk4(
      txt,
      ev,
      params = p,
      calcSens = names(p),
      method = "liblsodaadj",
      atol = 1e-10,
      rtol = 1e-10
    ))
  }
  .offPeriph <- et(amt = 100, cmt = "central") |>
    .caRec(3, "-periph") |>
    .caRec(6, "periph") |>
    et(.caObs)

  test_that("liblsodaadj: a compartment switched off (and on again)", {
    .c <- list(
      offPeriph = .offPeriph,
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
        et(.caObs),
      atEnd = et(amt = 100, cmt = "central") |>
        et(.caObs) |>
        .caRec(12, "-periph")
    )
    for (.n in names(.c)) {
      .lsExpectFd(.caTwo, .c[[.n]], .caP2)
    }
    # an off record pushed by the model (evid_())
    .lsExpectFd(
      paste0(.caTwo, "\nif (t < 1e-8) evid_(3, 2, 0, -periph, 0, 0, 0, 0)"),
      et(amt = 100, cmt = "central") |> et(c(0.5, 1, 2, 4, 6)),
      .caP2
    )
    # the off record resets to the solve's fixed inits, not to periph(0)
    .lsExpectFd(paste0("periph(0) <- p0\n", .caTwo), .offPeriph, c(.caP2, p0 = 3))
    # a right-hand side that reads t, and an off record ending a fixed-rate infusion
    .lsExpectFd(
      "d/dt(central) <- -(cl/v)*central - (q/v)*central + (q/vp)*periph
d/dt(periph) <- (q/v)*central*exp(-0.1*t) - (q/vp)*periph",
      .offPeriph,
      .caP2
    )
    .lsExpectFd(
      .caTwo,
      et(amt = 50, rate = 10, cmt = "periph") |>
        et(amt = 100, cmt = "central") |>
        .caRec(3, "-periph") |>
        .caRec(6, "periph") |>
        et(.caObs),
      .caP2
    )
  })

  test_that("liblsodaadj: an off record with modeled dose modifiers it can reverse", {
    # a modeled f() and a lag time of another compartment
    .lsExpectFd(
      paste0(.caTwo, "\nf(central) <- fc\nalag(central) <- exp(ll)"),
      .offPeriph,
      c(.caP2, fc = 0.8, ll = -1)
    )
    # a modeled-rate infusion that ended before the off record
    .lsExpectFd(
      paste0(.caTwo, "\nrate(central) <- exp(lr)"),
      et(amt = 100, rate = -1, cmt = "central") |>
        .caRec(7, "-periph") |>
        .caRec(9, "periph") |>
        et(.caObs),
      c(.caP2, lr = 3)
    )
  })

  test_that("liblsodaadj: off records it does not reverse are an error, not a wrong value", {
    # the off record moves with its compartment's modeled lag time
    .lsRefused(
      paste0(.caTwo, "\nalag(central) <- exp(ll)"),
      et(amt = 100, cmt = "central") |>
        .caRec(3, "-central") |>
        .caRec(6, "central") |>
        et(.caObs),
      c(.caP2, ll = -1)
    )
    # it ends a running modeled-rate infusion
    .lsRefused(
      paste0(.caTwo, "\nrate(central) <- exp(lr)"),
      et(amt = 100, rate = -1, cmt = "central") |>
        .caRec(3, "-central") |>
        .caRec(7, "central") |>
        et(.caObs),
      c(.caP2, lr = 3)
    )
    # in a subject with a steady-state dose
    .lsRefused(
      .caTwo,
      et(amt = 100, ii = 12, ss = 1, cmt = "central") |>
        .caRec(3, "-periph") |>
        .caRec(6, "periph") |>
        et(.caObs),
      .caP2
    )
  })

  test_that("liblsodaadj: the seeded sweep across an off record, dense and small-block", {
    .x <- .rxAdjointExpand(.caTwo, names(.caP2), slots = FALSE)
    .m <- rxode2(.x$text)
    .jl <- list(
      model = .rxAdjointVjpModel(.m, .x$jacComp$text),
      row = .x$jacComp$row,
      col = .x$jacComp$col,
      val = .x$jacComp$val
    )
    # the per-observation rows of the same method (checked against finite differences above)
    .ref <- as.data.frame(rxSolveAdjointRk4(
      .caTwo,
      .offPeriph,
      params = .caP2,
      calcSens = names(.caP2),
      method = "liblsodaadj",
      atol = 1e-10,
      rtol = 1e-10
    ))
    .ref <- .ref[.ref$evid == 0, , drop = FALSE]
    withr::with_seed(11, {
      .cv <- matrix(rnorm(length(.caObs) * length(.x$st)), length(.caObs), length(.x$st))
    })
    .g <- vapply(
      names(.caP2),
      function(p) {
        sum(vapply(
          seq_along(.x$st),
          function(k) sum(.cv[, k] * .ref[[sprintf("rx__sens_%s_BY_%s__", .x$st[k], p)]]),
          0
        ))
      },
      0
    )
    for (.dense in c(TRUE, FALSE)) {
      .r <- suppressWarnings(.rxAdjointSeeded(
        .m,
        .caP2,
        .offPeriph,
        NULL,
        .x$np,
        method = "liblsodaadj",
        atol = 1e-10,
        rtol = 1e-10,
        passes = list(list(list(.cv))),
        jac = if (.dense) NULL else .jl
      ))
      expect_equal(.r$ok, 1L, label = paste("dense", .dense))
      expect_lt(
        max(abs(as.numeric(.r$grad[[1]][[1]]) - .g)) / max(abs(.g)),
        1e-9,
        label = paste("dense", .dense)
      )
    }
  })
})
