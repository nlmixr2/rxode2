rxTest({
  test_that("time derivatives of a dosing modifier are generated without a step size", {
    .sym <- function(x) {
      .m <- .rxLoadPrune(
        paste0("param(eka,ka,wt)\nd/dt(depot)=-ka*depot\nf(depot)=", x, "\nalag(depot)=exp(eka)"),
        doConst = FALSE
      )
      get("rx_f_depot_", envir = .m)
    }
    .tx <- function(x, history = "moves", order = 3L) {
      .d <- .rxTimePartials(.sym(x), order, history)
      if (is.list(.d$d)) vapply(.d$d, function(.e) rxFromSE(.e), "") else .d$d
    }
    .val <- function(x, t, history = "moves", eka = 0.3, tlast = function(...) 2, tad0 = function(...) t - 2) {
      vapply(.tx(x, history), function(.e) as.numeric(eval(str2lang(.e), list(M_PI = pi, Rx_pow_di = `^`, Rx_pow = `^`))), 0, USE.NAMES = FALSE)
    }
    # against the closed form
    expect_equal(.val("exp(eka - 0.05*t)", 7), exp(0.3 - 0.35) * c(-0.05, 0.05^2, -0.05^3))
    .w <- 2 * pi / 24
    .x <- .w * 5000 + 0.3
    expect_equal(
      .val("0.7 + 0.3*sin(2*pi*t/24 + eka)", 5000),
      0.3 * c(.w * cos(.x), -.w^2 * sin(.x), -.w^3 * cos(.x)),
      tolerance = 1e-10
    )
    # a switch is constant on both sides, also inside ifelse() and max()
    expect_null(.tx("1 - 0.3*(t > 4.525)"))
    expect_equal(.val("ifelse(t < 3, 1, exp(-0.1*t))", 2), c(0, 0, 0))
    expect_equal(.val("ifelse(t < 3, 1, exp(-0.1*t))", 4), exp(-0.4) * c(-0.1, 0.01, -0.001))
    expect_equal(.val("1 - max(t, 3)*0.01", 4), c(-0.01, 0, 0))
    # no time in it
    expect_null(.tx("exp(eka)*wt"))
    expect_false(.rxTimePartials(.sym("exp(eka)*wt"))$history)
    # the dose times move with the landing: the time after a dose is constant
    for (.f in c("exp(-0.05*tad())", "exp(-0.05*tad0())", "exp(-0.05*tafd0(depot))")) {
      .r <- .rxTimePartials(.sym(.f), 2L)
      expect_null(.r$d)
      expect_true(.r$history)
    }
    expect_equal(.val("exp(-0.05*tlast())", 7), exp(-0.1) * c(-0.05, 0.05^2, -0.05^3))
    expect_true(is.na(.tx("exp(-0.05*tlast0())")))
    # they stay: slope 1
    expect_equal(.val("exp(-0.05*tad())", 7, "fixed"), exp(-0.25) * c(-0.05, 0.05^2, -0.05^3))
    expect_equal(.val("exp(-0.05*tad0())", 7, "fixed"), exp(-0.25) * c(-0.05, 0.05^2, -0.05^3))
  })
})
