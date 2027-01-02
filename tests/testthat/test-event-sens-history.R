rxTest({
  # lag(), lead(), first(), last() and diff() of a parameter, and the variables
  # that they keep as symbols
  test_that("first()/last() of a parameter have their derivative in f()", {
    for (.f in c("first", "last")) {
      .esCnCheck(sprintf("d/dt(a) = 0\nf(a) = 2*%s(k)+(5%%%%k)", .f), c(k = 2.1), "k")
    }
  })

  test_that("first()/last()/lag()/diff() of a parameter have their derivative in d/dt()", {
    .e <- et(c(0, 1, 2, 3))
    # (lag(k), lag(k,2) and diff(k,2) have no value at the first records)
    for (.f in c("first(k)", "last(k)", "diff(k)", "lag0(k)", "diff0(k)", "lag0(k,2)", "diff0(k,2)")) {
      .m <- rxode2(sprintf("d/dt(a) = 0.5+0.1*%s*k", .f), calcSens = "k")
      # dop853 stops at each record; liblsoda steps past one and interpolates, so a
      # value read from the records changes with its step sizes (also in a plain solve)
      .s <- function(k) {
        as.data.frame(rxSolve(
          .m,
          c(k = k),
          .e,
          method = "dop853",
          atol = 1e-12,
          rtol = 1e-12,
          atolSens = 1e-12,
          rtolSens = 1e-12
        ))
      }
      expect_equal(.s(2.1)$rx__sens_a_BY_k__, (.s(2.1 + 1e-5)$a - .s(2.1 - 1e-5)$a) / 2e-5, tolerance = 1e-6, info = .f)
    }
  })

  test_that("a variable that lag() keeps as a symbol is followed to its definition", {
    .m <- "%s\nd/dt(a) = 0\nf(a) = %s"
    # z = first(k): 2*1 from z and -trunc(5/2.1) from the mod
    expect_equal(.esCnDF(sprintf(.m, "z = first(k)", "2*z+(5%%k)")), 0)
    expect_equal(.esCnDF(sprintf(.m, "z = 3*k\nw = lag(z)", "z")), 3)
    expect_equal(.esCnDF(sprintf(.m, "z = 3*wt\nw = lag(z)", "w*0+k")), 1)
    for (.d in c("z = 3*k\nw = lag0(z)", "z = 3*k\nw = lag(z)\nz = 4*k")) {
      expect_error(.esCnDF(sprintf(.m, .d, "w+z")), "cannot differentiate through 'z'", info = .d)
    }
  })

  test_that("every variable that lag() keeps is followed or refused", {
    # z1 is reassigned but constant, z2 moves with k: neither hides the other,
    # whichever name comes first
    for (.v in list(c("z1", "z2"), c("z2", "z1"), c("ab", "cd"), c("cd", "ab"))) {
      .c <- sprintf("%1$s = 3*wt\nw1 = lag(%1$s)\nq1 = %1$s\n%1$s = 4*wt\n", .v[1])
      .k <- sprintf("%1$s = 3*k\nw2 = lag(%1$s)\n", .v[2])
      .q <- sprintf("q2 = %1$s\n%1$s = 4*k\n", .v[2])
      .f <- "d/dt(a) = 0\nf(a) = "
      expect_equal(.esCnDF(paste0(.c, .k, .f, .v[1], "+", .v[2])), 3)
      expect_equal(.esCnDF(paste0(.k, .c, .f, .v[1], "+", .v[2])), 3)
      # a reassigned variable has the derivative of the value it holds there
      expect_equal(.esCnDF(paste0(.c, .k, .q, .f, .v[1], "+", .v[2])), 4)
      # the earlier values q1 and q2
      expect_equal(.esCnDF(paste0(.c, .k, .q, .f, "q1+q2")), 3)
      # the history of a variable that holds an earlier value
      expect_error(
        .esCnDF(paste0(.k, .q, "y = q2\nw3 = lag(y)\n", .f, "lag(y)")),
        "cannot differentiate through"
      )
    }
  })

  test_that("reassigned variables that lag() keeps: f() against differences", {
    .esCnCheck("z = 3*k\nw = lag0(z)\nq = z\nz = 4*k*k\nd/dt(a) = 0\nf(a) = q+z", c(k = 2.1), "k")
  })

  test_that("definitions with dotted names and constant histories are followed", {
    .f <- "%s\nd/dt(a) = 0\nf(a) = %s"
    expect_equal(.esCnDF(sprintf(.f, "z.a = 3*k + tv.x\nw = lag(z.a)", "2*z.a")), 6)
    # lag() keeps its variable: lag(3*wt) is no model syntax
    .s <- .rxLoadPrune(rxode2(sprintf(.f, "z.b = 3*wt", "k*lag(z.b,1) + z.b")), doConst = FALSE)
    .sym <- .rxSEfollow(.s, get("rx_f_a_", envir = .s), by = c("k", "a"))
    expect_equal(.rxEventSensDExpr(.s, .sym, "k", "a"), "lag(z.b,1)")
  })

  test_that("the adjoint companion differentiates first() of a parameter", {
    .e <- .rxAdjointExpand(rxode2("d/dt(a) = 5%%(3+k-first(k))"), calcSens = "k", vjp = TRUE)
    .fp <- grep("^rx__adjFP_0_0__=", strsplit(.e$text, "\n")[[1]], value = TRUE)
    expect_equal(eval(parse(text = sub("^[^=]*=", "", .fp)), list(k = 2.1, first = identity, trunc = trunc)), 0)
  })
})
