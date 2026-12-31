rxTest({
  # .rxSeShare() resolves the derivatives of step functions (Subs(Derivative(ifelse(...)))) on the expression graph,
  # without their substituted values: the values are those of rxFromSE() (which drops them on the text).
  .env0 <- function(env) {
    list2env(c(
      env,
      list(
        Rx_pow_di = function(a, b) a^b,
        Rx_pow = function(a, b) a^b,
        M_E = exp(1),
        M_PI = pi,
        rxEq = function(a, b) as.numeric(a == b),
        rxLeq = function(a, b) as.numeric(a <= b),
        rxLt = function(a, b) as.numeric(a < b),
        rxGt = function(a, b) as.numeric(a > b),
        ifelse = function(c, a, b) if (c != 0) a else b
      )
    ))
  }
  .ev <- function(defs, text, env) {
    .e <- .env0(env)
    for (.l in defs) {
      .p <- regmatches(.l, regexpr("[~=]", .l), invert = TRUE)[[1]]
      assign(.p[1], eval(parse(text = .p[2]), .e), .e)
    }
    vapply(text, function(.t) eval(parse(text = .t), .e), 0)
  }

  test_that("step-function derivatives on the graph have the values of rxFromSE()", {
    .sd <- "sqrt(x^2*th^2 + s^2)"
    .g <- sprintf("ifelse(rxLeq(1e30*%s, 0.0), 1.0, %s)", .sd, .sd)
    .L <- symengine::S(sprintf(
      "ifelse(rxEq(CMT, 4.0), -0.5*((y - x)/%s)^2 - log(%s), ifelse(rxEq(CMT, 5.0), x*y, 0.0))",
      .g,
      .g
    ))
    .d1 <- symengine::D(.L, "x")
    .d2 <- symengine::D(.d1, "th")
    .d3 <- symengine::D(.d2, "x")
    expect_true(grepl("Subs(", as.character(.d3), fixed = TRUE))
    .es <- list(.d1, .d2, .d3)
    .sh <- .rxSeShare(.es)
    expect_false(any(grepl("Subs|Derivative", c(.sh$defs, .sh$text))))
    for (.cmt in c(4, 5, 6)) {
      .env <- list(x = 1.3, y = 2.1, th = 0.4, s = 0.7, CMT = .cmt)
      .ref <- vapply(.es, function(.e) eval(parse(text = rxFromSE(.e)), .env0(.env)), 0)
      expect_equal(unname(.ev(.sh$defs, .sh$text, .env)), .ref, tolerance = 1e-12)
    }
  })

  test_that("a whole-number power of a delay() (exponent read as a double) is written as Rx_pow_di (#2344)", {
    skip_on_cran()
    # the model environment holds `^2` as 2.0 (RealDouble): the text is the one of rxFromSE()
    .m <- rxode2::rxS("d/dt(y) = 0\nd/dt(z) = delay(y, tau)^2")
    .e <- get("rx__d_dt_z__", envir = .m)
    .t <- rxode2:::.rxSeShare(list(.e))$text
    expect_equal(.t, rxFromSE(.e))
    expect_match(.t, "Rx_pow_di(delay(y, tau),2)", fixed = TRUE)
    .ex <- rxode2::.rxAdjointExpand("d/dt(y)=0\nd/dt(z)=delay(y,tau)^2", "tau")$text
    expect_match(.ex, "d/dt(z)=Rx_pow_di(delay(y, tau),2)", fixed = TRUE)
    # a constant right-hand side (d/dt(x) = 1) is kept
    .ex <- rxode2::.rxAdjointExpand("d/dt(x)=1\nd/dt(y)=0\nd/dt(z)=x*delay(y,tau)", "tau")$text
    expect_match(.ex, "d/dt(x)=1\n", fixed = TRUE)
  })
})
