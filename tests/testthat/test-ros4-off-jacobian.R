rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # A switched-off compartment has d/dt = 0, and so do its sensitivities, so
  # their rows of df/dy are zero.  The frozen Jacobian of a Rosenbrock step must
  # be exact or the step loses its order.
  .mod <- "
d/dt(central) <- -(cl/v)*central - (q/v)*central + (q/vp)*periph
d/dt(periph) <- (q/v)*central*exp(-0.1*t) - (q/vp)*periph"
  .p <- c(cl = 1.1, v = 5, q = 0.8, vp = 7)
  .rec <- function(e, t, cmt) e |> et(time = t, amt = 0, evid = 2, cmt = cmt)
  .ev <- et(amt = 100, cmt = "central") |>
    .rec(3, "-periph") |>
    .rec(6, "periph") |>
    et(c(0.5, 1, 2, 3.5, 4, 5, 5.5, 8, 10, 12))
  .s <- function(m, meth, tol) {
    as.data.frame(rxSolve(m, .ev, .p, method = meth, atol = tol, rtol = tol))
  }
  .err <- function(r, ref, v) max(abs(r[[v]] - ref[[v]]) / pmax(1, abs(ref[[v]])))

  test_that("plain ros4 is accurate on a model with an off compartment", {
    .m <- rxode2(.mod)
    .ref <- .s(.m, "liblsoda", 1e-12)
    .r <- .s(.m, "ros4", 1e-8)
    expect_lt(.err(.r, .ref, "central"), 5e-8)
    expect_lt(.err(.r, .ref, "periph"), 5e-8)
  })

  test_that("ros4 sensitivities are accurate while their compartment is off", {
    .m <- rxode2(.mod, calcSens = c("cl", "q"))
    .ref <- .s(.m, "liblsoda", 1e-12)
    .r <- .s(.m, "ros4", 1e-8)
    for (.v in c("central", "periph", grep("^rx__sens_", names(.ref), value = TRUE))) {
      expect_lt(.err(.r, .ref, .v), 5e-8)
    }
  })

  test_that("calc_jac gates a sensitivity row on its own state and its base state", {
    .m <- rxode2(paste0(.mod, "
d/dt(rx__sens_periph_BY_q__) <- -(q/vp)*rx__sens_periph_BY_q__
df(central)/dy(central) <- -(cl/v) - (q/v)
df(periph)/dy(periph) <- -(q/vp)
df(rx__sens_periph_BY_q__)/dy(rx__sens_periph_BY_q__) <- -(q/vp)"))
    .c <- paste(capture.output(summary(rxC(.m))), collapse = "\n")
    expect_true(grepl("if (!_ON[__DDT0__]) for", .c, fixed = TRUE))
    expect_true(grepl("if (!_ON[__DDT1__]) for", .c, fixed = TRUE))
    expect_true(grepl("if (!_ON[__DDT2__] || !_ON[__DDT1__]) for", .c, fixed = TRUE))
  })

  test_that("calc_jac gates a sensitivity row as its d/dt() is gated", {
    # declared before its base state, the sensitivity's d/dt() is gated on
    # itself only, and so is its Jacobian row
    .m <- rxode2("
d/dt(rx__sens_central_BY_cl__) <- -(cl/v)*rx__sens_central_BY_cl__ - central/v
d/dt(central) <- -(cl/v)*central
df(rx__sens_central_BY_cl__)/dy(rx__sens_central_BY_cl__) <- -(cl/v)
df(central)/dy(central) <- -(cl/v)")
    .c <- paste(capture.output(summary(rxC(.m))), collapse = "\n")
    expect_true(grepl("if (!_ON[__DDT0__]) for", .c, fixed = TRUE))
    expect_false(grepl("if (!_ON[__DDT0__] ||", .c, fixed = TRUE))
  })
})
