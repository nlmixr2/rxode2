rxTest({
  # A dotted parameter name used in f()/alag()/dur()/rate() must build and
  # give the same sensitivities as its underscore spelling.
  test_that("dotted dosing-parameter names work in event sensitivities", {
    .mk <- function(p, ef, ea, ed) {
      paste0(
        "ka <- exp(tka); cl <- exp(tcl); v <- exp(tv)\n",
        "f(depot) <- exp(",
        ef,
        ")\n",
        "alag(depot) <- exp(",
        ea,
        ")\n",
        "dur(depot) <- exp(",
        ed,
        ")\n",
        "d/dt(depot) <- -ka * depot\n",
        "d/dt(central) <- ka * depot - cl / v * central\n"
      )
    }
    .th <- c(tka = log(0.5), tcl = 0, tv = log(10), eta_f = 0.1, eta_a = -1, eta_d = 0.3)
    .ev <- et(time = 0, amt = 100, rate = -2, cmt = "depot") |> et(seq(0.5, 14, 0.7))
    for (.o2 in c(FALSE, TRUE)) {
      .run <- function(ef, ea, ed) {
        .p <- c(ef, ea, ed)
        .m <- if (.o2) {
          rxode2(.mk(.p, ef, ea, ed), calcSens = .p, calcSens2 = .p)
        } else {
          rxode2(.mk(.p, ef, ea, ed), calcSens = .p)
        }
        .t <- .th
        names(.t)[4:6] <- .p
        as.data.frame(rxSolve(.m, .t, .ev))
      }
      .u <- .run("eta_f", "eta_a", "eta_d")
      .d <- .run("eta.f", "eta.a", "eta.d")
      expect_equal(unname(as.matrix(.d)), unname(as.matrix(.u)), tolerance = 1e-8)
    }
  })
})
