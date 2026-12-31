# A steady-state bolus into a compartment that is off, in a model with x(0): the state before an ss = 2 dose, not x(0), is
# added back, and its switch-on jumps with the lag
rxTest({
  test_that("a steady-state bolus into a switched-off compartment, with x(0)", {
    skip_on_cran()
    .ode <- "ka <- exp(tka)\nd/dt(depot) <- -ka * depot\nd/dt(cent) <- ka * depot - 0.2 * cent
      d/dt(eff) <- 1 - exp(tk) * (1 + cent) * eff\neff(0) <- exp(-tk)"
    .p <- c(tka = 0, tk = -2, tl = -0.5)
    .ctl <- list(atol = 1e-12, rtol = 1e-12, ssAtol = 1e-12, ssRtol = 1e-12, maxsteps = 500000L)
    .run <- function(m, p, e) as.data.frame(do.call(rxSolve, c(list(m, p, e), .ctl)))
    for (.lag in c("", "\nalag(depot) <- exp(tl)")) {
      .plain <- rxode2(paste0(.ode, .lag))
      .cs <- if (.lag == "") c("tka", "tk") else names(.p)
      .sens <- rxode2(paste0(.ode, .lag), calcSens = .cs)
      for (.ss in 1:2) {
        .e <- et(amt = 100, cmt = "depot") |>
          et(time = 10, amt = 0, evid = 2, cmt = "-depot") |>
          et(time = 12, amt = 100, cmt = "depot", ii = 12, ss = .ss) |>
          et(c(11.9, 13, 15, 22))
        .n <- paste("ss", .ss, .lag)
        .a <- .run(.plain, .p, .e)
        .b <- .run(.sens, .p, .e)
        expect_equal(.b$eff, .a$eff, tolerance = 1e-8, info = .n)
        for (.s in c("cent", "eff")) {
          .fd <- .adjFdOf(function(q) .run(.plain, q, .e)[[.s]], .p, .cs)
          .g <- as.matrix(.b[paste0("rx__sens_", .s, "_BY_", .cs, "__")])
          expect_equal(unname(.g), unname(.fd), tolerance = 1e-5, info = paste(.n, .s))
        }
      }
    }
  })
})
