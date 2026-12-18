rxTest({
  # A pooled event table translated for a larger model (nlmixr2est's adjoint and Hessian sweeps) can dose a compartment
  # the solved model lacks; its F/Lag/Rate/Dur must then give the no-modifier value, not read past their arrays.  Two
  # models cannot be pooled from R (rxSolve() re-translates the table), so the generated code is asserted.
  test_that("modeled f/alag/rate/dur lookups are bounded to the model's compartments", {
    .m <- rxode2({
      ka <- 1
      alag(depot) <- 0.5
      f(depot) <- 0.7
      rate(central) <- 3
      dur(depot) <- 2
      d / dt(depot) <- -ka * depot
      d / dt(central) <- ka * depot - 0.1 * central
    })
    .l <- readLines(rxC(.m))
    .has <- function(x) expect_true(any(grepl(x, .l, fixed = TRUE)), info = x)
    .has("(_cmt >= 0 && _cmt < (int)(sizeof(_f)/sizeof(_f[0]))) ? _f[_cmt]*_amt : _amt;")
    .has("if (_cmt < 0 || _cmt >= (int)(sizeof(_alag)/sizeof(_alag[0]))) return __t;")
    .has("(_cmt >= 0 && _cmt < (int)(sizeof(_rate)/sizeof(_rate[0]))) ? _rate[_cmt] : 0.0;")
    .has("(_cmt >= 0 && _cmt < (int)(sizeof(_dur)/sizeof(_dur[0]))) ? _dur[_cmt] : 0.0;")
    for (.u in c("return _f[_cmt]*_amt;", "return _rate[_cmt];", "return _dur[_cmt];")) {
      expect_false(any(grepl(.u, .l, fixed = TRUE)), info = .u)
    }
    # the bounded lookups still give the modeled values for the model's own compartments
    .ev <- et(amt = 100, cmt = "depot", rate = -2) |> et(seq(0, 4, by = 1))
    .s <- rxSolve(.m, .ev)
    expect_true(all(is.finite(.s$central)))
    expect_equal(.s$depot[.s$time == 0], 0)
  })
})
