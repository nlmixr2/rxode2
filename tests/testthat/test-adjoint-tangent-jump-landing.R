# The jumps of the eta tangents at the dosing records (helper-adjoint-tangent-jump.R): a landing time that enters f() or the right-hand side
rxTest({
  .t0 <- c("tcl", "tvm")
  .E <- c("eta.cl", "eta.F")
  .EL <- c(.E, "eta.lag")
  .FL <- c(.t0, "tF", "tlag", .EL)
  .m <- paste0(.tjOne, .tjF, .tjL)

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
    # an ODE that switches where the dose lands: declined
    .at <- sprintf("%.16g", 5 + exp(.tjP[["tlag"]] + .tjP[["eta.lag"]]))
    .sw <- sub("(1 + 0.4 * sin(t))", paste0("(1 + 0.4 * (t > ", .at, "))"), .rhs, fixed = TRUE)
    .ev$WT <- NULL
    .r <- suppressWarnings(.tjBoth(paste0(.sw, .tjF, .tjL), .EL, .FL, .ev, fwd2 = FALSE))
    expect_equal(as.integer(.r$ok), 0L)
    # an f() that reads the dose history: at the landing, and of a fixed rate at the data time
    .ri <- et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent", rate = 35)
    for (.e in list(.ev, .tjEv(et(.ri, amt = 30, time = 7, cmt = "cent")))) {
      for (.h in c("tad()", "tafd0()")) {
        .m <- paste0(.tjOne, "\nf(cent) <- exp(tF + eta.F - 0.02 * ", .h, ")", .tjL)
        .tjExpect(.h, .m, .EL, .FL, .e, fd = TRUE)
      }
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
})
