rxTest({
  # The event sensitivity lines are pasted into the model's C file, so they have
  # to be the C that the parser writes for model lines (abs -> fabs, ...)
  .g <- c(
    abs = "abs(exp(eka)-6)",
    gamma = "gamma(exp(eka)+1.7)",
    factorial = "factorial(exp(eka)+0.7)",
    mod = "((5*exp(eka))%%3)",
    divisor = "((5*exp(eka)+0.3)%%(exp(eka)+1))", # the divisor is estimated
    dnorm = "dnorm(exp(eka))",
    is = "(exp(eka)*(1+is.na(exp(eka))+is.nan(exp(eka))+is.finite(exp(eka))+is.infinite(exp(eka))))",
    tend = "(exp(eka)*(1+0.1*tend()))",
    lowergamma = "lowergamma(2,exp(eka))",
    uppergamma = "uppergamma(2,exp(eka))"
  )
  .ev <- data.frame(
    time = c(0, 0, 0, 0, 1, 2, 3, 5),
    evid = c(1, 1, 1, 1, 0, 0, 0, 0),
    amt = c(40, 40, 40, 40, 0, 0, 0, 0),
    cmt = c("a", "b", "c", "d", "a", "a", "a", "a"),
    rate = c(0, 0, -1, -2, 0, 0, 0, 0)
  )
  .solve <- function(m, eka) {
    as.data.frame(rxSolve(m, c(eka = eka), .ev, atol = 1e-12, rtol = 1e-12, atolSens = 1e-12, rtolSens = 1e-12))
  }
  # Richardson extrapolated central difference of column `v` along eka
  .fd <- function(m, v, eka = 0.1, h = 1e-3) {
    .d <- function(h) (.solve(m, eka + h)[[v]] - .solve(m, eka - h)[[v]]) / (2 * h)
    (4 * .d(h) - .d(2 * h)) / 3
  }
  for (.n in names(.g)) {
    test_that(paste0(.n, "() in f(), alag(), rate() and dur() matches differences"), {
      .m <- paste(
        c(
          sprintf("d/dt(%s) = -0.3*%s", c("a", "b", "c", "d"), c("a", "b", "c", "d")),
          sprintf("f(a) = exp(0.05*%s)", .g[[.n]]),
          sprintf("alag(b) = 0.3*exp(0.02*%s)", .g[[.n]]),
          sprintf("f(b) = exp(0.03*%s)", .g[[.n]]), # f() under a lag
          sprintf("rate(c) = 20*exp(0.05*%s)", .g[[.n]]),
          sprintf("dur(d) = 1.5*exp(0.02*%s)", .g[[.n]])
        ),
        collapse = "\n"
      )
      .m1 <- rxode2(.m, calcSens = "eka")
      .m2 <- rxode2(.m, calcSens = "eka", calcSens2 = "eka")
      .s1 <- .solve(.m1, 0.1)
      .s2 <- .solve(.m2, 0.1)
      for (.st in c("a", "b", "c", "d")) {
        .v1 <- paste0("rx__sens_", .st, "_BY_eka__")
        .v2 <- paste0("rx__sens_", .st, "_BY_eka_BY_eka__")
        expect_equal(.s1[[.v1]], .fd(.m1, .st), tolerance = 1e-5, info = .st)
        expect_equal(.s2[[.v2]], .fd(.m1, .v1), tolerance = 1e-5, info = .st)
      }
    })
  }

  test_that("a derivative that is a sum stays together in a product", {
    for (.c in c(TRUE, FALSE)) {
      withr::with_options(list(rxode2.symengineC = .c), {
        for (.x in c(
          "Derivative(lowergamma(k,2),k,k)",
          "Derivative(uppergamma(k,2),k,k)",
          "Derivative(etaSinhAsinh(k,p,q),p)"
        )) {
          .d <- rxFromSE(.x)
          expect_equal(str2lang(.d)[[1]], quote(`(`), info = .x)
          .ax <- paste0("a*", .x) # NSE: a plain variable
          expect_equal(rxFromSE(.ax), paste0("a*", .d), info = .x)
        }
      })
    }
    .e <- et(amt = 40, cmt = "a") |> et(c(0.5, 1, 2))
    for (.f in c("lowergamma", "uppergamma")) {
      .m <- rxode2(sprintf("d/dt(a) = -a*%s(k,2)", .f), calcSens = "k", calcSens2 = "k")
      .s <- function(k) {
        as.data.frame(rxSolve(.m, c(k = k), .e, atol = 1e-12, rtol = 1e-12, atolSens = 1e-12, rtolSens = 1e-12))
      }
      expect_equal(
        .s(1.7)$rx__sens_a_BY_k_BY_k__,
        (.s(1.7 + 1e-4)$rx__sens_a_BY_k__ - .s(1.7 - 1e-4)$rx__sens_a_BY_k__) / 2e-4,
        tolerance = 1e-4,
        info = .f
      )
    }
  })

  test_that("%% with an estimated divisor in d/dt() matches differences", {
    .m <- rxode2("d/dt(a) = -0.1*((5*exp(eka)+0.3)%%(exp(eka)+1))*a", calcSens = "eka", calcSens2 = "eka")
    .e <- et(amt = 40, cmt = "a") |> et(c(1, 2, 3, 5))
    .s <- function(eka) as.data.frame(rxSolve(.m, c(eka = eka), .e, atol = 1e-12, rtol = 1e-12))
    .d <- function(v, h = 1e-3) {
      .f <- function(h) (.s(0.1 + h)[[v]] - .s(0.1 - h)[[v]]) / (2 * h)
      (4 * .f(h) - .f(2 * h)) / 3
    }
    expect_equal(.s(0.1)$rx__sens_a_BY_eka__, .d("a"), tolerance = 1e-6)
    expect_equal(.s(0.1)$rx__sens_a_BY_eka_BY_eka__, .d("rx__sens_a_BY_eka__"), tolerance = 1e-6)
  })

  test_that("what only the model lines can read is refused with a message", {
    .gg <- function(x) x + 1
    assign("rxTestGg", .gg, envir = globalenv())
    on.exit(rm("rxTestGg", envir = globalenv()))
    .m <- function(g) sprintf("d/dt(a) = -0.3*a\nf(a) = exp(eka)*%s", g)
    expect_error(rxode2(.m("rxTestGg(exp(eka))"), calcSens = "eka"), "R user function 'rxTestGg\\(\\)'")
    for (.f in c("lag0", "first", "last")) {
      expect_error(rxode2(.m(paste0(.f, "(WT)")), calcSens = "eka"), "reads another record")
    }
  })

  test_that("the incomplete gamma functions have analytic derivatives in f()", {
    .m <- "d/dt(a) = 0\nf(a) = %s"
    for (.f in c("lowergamma", "uppergamma")) {
      # near 0 a difference of fixed width is far off
      .esCnCheck(sprintf(.m, paste0(.f, "(0.5,k)")), c(k = 1e-12), "k", h = 1e-15)
      .esCnCheck(sprintf(.m, paste0(.f, "(2.5,k)")), c(k = 1.3), "k")
      .esCnCheck(sprintf(.m, paste0(.f, "(k,2)")), c(k = 1.3), "k")
    }
    .esCnCheck(sprintf(.m, "lowergamma(k,2)"), c(k = 1e-4), "k")
  })

  test_that("a C function named like a generated history call is accepted", {
    rxFun("lag_sc", "x", "double lag_sc(double x) { return x * x; }")
    on.exit(rxRmFun("lag_sc"))
    rxD("lag_sc", list(function(x) paste0("lag_sc(", x, ")*2/(", x, ")")))
    .esCnCheck("d/dt(a) = 0\nf(a) = lag_sc(k)", c(k = 1.3), "k")
  })

  test_that("a comparison in an event expression has its locally constant derivative", {
    # the smoothed derivative of max() gave 0.39 instead of 0 at p = 1.95
    for (.p in c(1.95, 2.05)) {
      .esCnCheck("d/dt(a) = 0\nf(a) = 1+(5%%max(p,2))", c(p = .p), "p")
      .esCnCheck("d/dt(a) = 0\nf(a) = 1+(p>2)*(p-2)", c(p = .p), "p")
    }
  })

  test_that("constants are folded as the compiled model computes them", {
    expect_equal(rxFromSE("Derivative(rxMod(1+round(2.5),p),p)"), "(-trunc((4)/(p)))")
  })

  test_that("the incomplete gamma derivatives hold in the tail and for large shapes", {
    .m <- "d/dt(a) = 0\nf(a) = %s"
    .esCnCheck(sprintf(.m, "1e21*uppergamma(k,50)"), c(k = 1), "k")
    .esCnCheck(sprintf(.m, "lowergamma(150,k)"), c(k = 150), "k", h = 1e-4)
    .esCnCheck(sprintf(.m, "uppergamma(150,k)"), c(k = 150), "k", h = 1e-4)
  })

  test_that("parameter names that look like generated names are left alone", {
    for (.n in c("lag_dose.wt", "first_dose.wt", "diff_x.y", "lead0_b.c")) {
      .esCnCheck(paste0("d/dt(a) = -0.3*a\nf(a) = exp(k)*", .n), setNames(c(0.2, 2), c("k", .n)), "k")
    }
    .esCnCheck("d/dt(a) = -k1*a\nf(a) = p*k__DDT1__", c(k1 = 0.1, k__DDT1__ = 0.8, p = 1), "p")
  })

  test_that("translating the expressions leaves no file behind", {
    .n <- function() length(list.files(tempdir(), recursive = TRUE, include.dirs = TRUE))
    .n0 <- .n()
    .rxEventSensCExpr("exp(k)", stateCmt = c(a = 1L))
    expect_equal(.n(), .n0)
  })

  test_that("mtime() reads the dose history of the model's compartment", {
    .m <- rxode2("mtime(fast) <- exp(p)\nmtime(t0) <- tlast(depot)+1\nd/dt(cen) = -0.3*cen*(1+(t>=fast))\nd/dt(depot) = -depot")
    .code <- paste(
      .rxEventSensCodeStrings(.rxEventSensInfo(rxode2(.m, calcSens = "p"), "jump")),
      collapse = "\n"
    )
    # depot is the second compartment
    expect_match(.code, "_tlast1(1)", fixed = TRUE)
  })

  test_that("rxFromSE() keeps the operands of a mod together", {
    for (.c in c(TRUE, FALSE)) {
      withr::with_options(list(rxode2.symengineC = .c), {
        expect_equal(rxFromSE("rxMod(x+1,3)"), "((x+1)%%3)")
        expect_equal(rxFromSE("rxMod(5*x,y-1)"), "((5*x)%%(y-1))")
        expect_equal(rxFromSE("rxMod(a,b)"), "(a%%b)")
        expect_equal(rxFromSE("rxMod(a,1e-04)"), "(a%%1e-04)")
        expect_equal(rxFromSE("Derivative(rxMod(a,b),b)"), "(-trunc((a)/(b)))")
        # `%%` as the call head, as R's parser reads the text back
        expect_equal(rxFromSE("`%%`(x+1,3)"), "((x+1)%%3)")
      })
    }
  })
})
