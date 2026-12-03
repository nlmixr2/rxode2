rxTest({
  # .rxFromSE() folds the RIGHT operand of a binary operator by evaluating the
  # emitted text in baseenv().  Two things build on that:
  #
  #  - the whole expression is folded the same way, so a fully constant one
  #    collapses to its value instead of being emitted as arithmetic on
  #    constants (1/gamma(2) is 1, not 1/1);
  #  - the arithmetic identities are applied, the same shape as the ^1 rule
  #    that was already there.
  #
  # Only the right operand is folded, which is why the divide and subtract
  # identities test only that side.

  test_that("a fully constant expression folds to its value", {
    expect_equal(rxode2::rxFromSE("1/1"), "1")
    expect_equal(rxode2::rxFromSE("2*3"), "6")
    expect_equal(rxode2::rxFromSE("6/3"), "2")
    expect_equal(rxode2::rxFromSE("2+3"), "5")
    # gamma(2) is 1 and does evaluate in baseenv()
    expect_equal(rxode2::rxFromSE("1/gamma(2)"), "1")
  })

  test_that("arithmetic identities are applied", {
    expect_equal(rxode2::rxFromSE("a/1"), "a")
    expect_equal(rxode2::rxFromSE("a*1"), "a")
    expect_equal(rxode2::rxFromSE("1*a"), "a")
    expect_equal(rxode2::rxFromSE("a+0"), "a")
    expect_equal(rxode2::rxFromSE("0+a"), "a")
    expect_equal(rxode2::rxFromSE("a-0"), "a")
    # the right operand is folded first, so this arrives as a/1
    expect_equal(rxode2::rxFromSE("a/gamma(2)"), "a")
  })

  test_that("identities that do not hold are left alone", {
    # 0-x is -x, not x, and 1/x is not x -- only the right operand is folded
    expect_equal(rxode2::rxFromSE("0-a"), "0-a")
    expect_equal(rxode2::rxFromSE("1/a"), "1/a")
    expect_equal(rxode2::rxFromSE("0/a"), "0/a")
  })

  test_that("the constant peepholes still win over the fold", {
    # otherwise pi*2 would come back as 6.28...
    expect_equal(rxode2::rxFromSE("pi*2"), "M_2PI")
    expect_equal(rxode2::rxFromSE("2*pi"), "M_2PI")
    expect_equal(rxode2::rxFromSE("pi/2"), "M_PI_2")
    expect_equal(rxode2::rxFromSE("1/pi"), "M_1_PI")
    expect_equal(rxode2::rxFromSE("log(2)"), "M_LN2")
    expect_equal(rxode2::rxFromSE("sqrt(2)"), "M_SQRT2")
  })

  test_that("the C emitter and the R walker agree on all of these", {
    .in <- c(
      "1/1",
      "2*3",
      "6/3",
      "2+3",
      "1/gamma(2)",
      "a/1",
      "a*1",
      "1*a",
      "a+0",
      "0+a",
      "a-0",
      "a/gamma(2)",
      "0-a",
      "1/a",
      "0/a",
      "pi*2",
      "2*pi",
      "pi/2",
      "1/pi",
      "log(2)",
      "sqrt(2)",
      "a*(2+3)"
    )
    .withC <- withr::with_options(
      list(rxode2.symengineC = TRUE),
      vapply(.in, function(x) rxode2::rxFromSE(x), character(1), USE.NAMES = FALSE)
    )
    .withR <- withr::with_options(
      list(rxode2.symengineC = FALSE),
      vapply(.in, function(x) rxode2::rxFromSE(x), character(1), USE.NAMES = FALSE)
    )
    expect_equal(.withC, .withR)
  })

  test_that("rxS() folds comparisons and ifelse() of numbers", {
    .s <- rxS(
      paste(
        "kbase <- 5",
        "tb <- ifelse(kbase > 1, 3, 4)",
        "q <- 4*(1-(kbase>1))+3*(kbase>1)",
        "w <- (kbase == 5) && (2 < 1.5)",
        "n <- !(kbase > 7)",
        "e1 <- ifelse(kbase < 1, a, a^2)",
        "m <- (a > 1) * 2",
        "e2 <- ifelse(a > 1, 3, 4)",
        "d/dt(x) <- -tb*x",
        sep = "\n"
      ),
      TRUE
    )
    .v <- function(n) {
      .txt <- paste(eval(parse(text = paste0("assign(\"rxtmp1\", ", n, ")")), envir = .s))
      rxFromSE(.txt)
    }
    expect_equal(.v("tb"), "3")
    expect_equal(.v("q"), "3")
    expect_equal(.v("w"), "0")
    expect_equal(.v("n"), "1")
    expect_equal(.v("e1"), "Rx_pow_di(a,2)")
    # a comparison that reads a symbol is kept
    expect_equal(.v("m"), "2*(a>1)")
    expect_equal(.v("e2"), "ifelse((a>1), 3, 4)")
  })

  test_that("rxS() folds ifelse() with identical branches (#2110)", {
    .s <- rxS(
      paste(
        "k <- a*b",
        "y0 <- ifelse(x > 1, 0, 0)",
        "y1 <- ifelse(x > 1, a*b, a*b)",
        "y2 <- ifelse(x > 1, a*b, b*a)",
        "y3 <- ifelse(x > 1, k, a*b)",
        "z <- y3 - a*b",
        "y5 <- ifelse(x > 1, a, b)",
        "y6 <- ifelse(x > 1, 0, 1)",
        "d/dt(c) <- -ifelse(x > 1, k, a*b)*c",
        sep = "\n"
      ),
      TRUE
    )
    .v <- function(n) {
      .txt <- paste(eval(parse(text = paste0("assign(\"rxtmp1\", ", n, ")")), envir = .s))
      rxFromSE(.txt)
    }
    expect_equal(.v("y0"), "0")
    expect_equal(.v("y1"), "a*b")
    expect_equal(.v("y2"), "a*b")
    expect_equal(.v("y3"), "a*b")
    expect_equal(.v("z"), "0")
    expect_equal(.v("y5"), "ifelse((x>1), a, b)")
    expect_equal(.v("y6"), "ifelse((x>1), 0, 1)")
    .jac <- .rxJacobian(.s)
    expect_setequal(
      .jac,
      c("df(c)/dy(c)=-a*b", "df(c)/dy(a)=-b*c", "df(c)/dy(b)=-a*c", "df(c)/dy(x)=0")
    )
    .sens <- .rxSens(.s, "a")
    expect_equal(unname(.sens), "d/dt(rx__sens_c_BY_a__)=-b*c-a*b*rx__sens_c_BY_a__")
  })

  test_that("ifelse() folds branches only when they are exactly equal (#2110)", {
    .s <- rxS(
      paste(
        "k0 <- a - a",
        "m1 <- ifelse(x > 1, k0, 0)",
        "m2 <- ifelse(x > 1, 0, k0)",
        "m3 <- ifelse(x > 1, a, 0)",
        "m4 <- ifelse(x > 1, 0, a)",
        "n1 <- ifelse(x > 1, -2.5, -2.5)",
        "n2 <- ifelse(x > 1, ifelse(z > 1, a, a), a)",
        "n3 <- ifelse(x > 1, floor(a), floor(a))",
        "n4 <- ifelse(x > 1, ifelse(z > 1, a, b), ifelse(z > 1, a, b))",
        sep = "\n"
      ),
      TRUE
    )
    .v <- function(n) {
      .txt <- paste(eval(parse(text = paste0("assign(\"rxtmp1\", ", n, ")")), envir = .s))
      rxFromSE(.txt)
    }
    expect_equal(.v("m1"), "0")
    expect_equal(.v("m2"), "0")
    expect_equal(.v("m3"), "ifelse((x>1), a, 0)")
    expect_equal(.v("m4"), "ifelse((x>1), 0, a)")
    expect_equal(.v("n1"), "-2.5")
    expect_equal(.v("n2"), "a")
    expect_equal(.v("n3"), "floor(a)")
    expect_equal(.v("n4"), "ifelse((z>1), a, b)")
    # numbers that differ but round to the same double stay unfolded
    .ifelse <- .rxFunction("ifelse")
    .cond <- symengine::S("rxGt(x, 1)")
    expect_equal(
      symengine::get_type(.ifelse(
        .cond,
        symengine::S("100000000000000000001"),
        symengine::S("100000000000000000000")
      )),
      "FunctionSymbol"
    )
    expect_equal(
      symengine::get_type(.ifelse(.cond, symengine::S("1/3"), 1 / 3)),
      "FunctionSymbol"
    )
    expect_equal(
      as.character(.ifelse(.cond, symengine::S("1/3"), symengine::S("1/3"))),
      "1/3"
    )
    expect_equal(symengine::get_type(.ifelse(.cond, 1e15, 1e15 + 1)), "FunctionSymbol")
    expect_equal(symengine::get_type(.ifelse(.cond, 0.1 + 0.2, 0.3)), "FunctionSymbol")
    expect_equal(
      symengine::get_type(.ifelse(.cond, symengine::S("1"), 1 + .Machine$double.eps)),
      "FunctionSymbol"
    )
    expect_equal(as.character(.ifelse(.cond, Inf, Inf)), as.character(symengine::S(Inf)))
    expect_equal(as.character(.ifelse(.cond, -Inf, -Inf)), as.character(symengine::S(-Inf)))
    expect_equal(
      symengine::get_type(.ifelse(.cond, symengine::S("nan"), symengine::S("nan"))),
      "FunctionSymbol"
    )
    expect_null(.rxSEexactBasic(NA_real_))
    expect_null(.rxSEexactBasic(NA_integer_))
    expect_null(.rxSEexactBasic(NaN))
    expect_null(.rxSEexactBasic("a"))
    expect_null(.rxSEexactBasic(TRUE))
    expect_null(.rxSEexactBasic(c(1, 2)))
    expect_null(.rxSEexactBasic(numeric(0)))
    expect_equal(
      symengine::get_type(.ifelse(.cond, "a", symengine::S("a"))),
      "FunctionSymbol"
    )
    expect_equal(symengine::get_type(.ifelse(.cond, Inf, -Inf)), "FunctionSymbol")
    expect_equal(symengine::get_type(.ifelse(.cond, NaN, NaN)), "FunctionSymbol")
    # without doConst a constant lhs stays a symbol, so it is not folded
    .s2 <- rxS("k <- 0\ny1 <- ifelse(x > 1, k, 0)\ny2 <- ifelse(x > 1, k, k)", FALSE)
    .v2 <- function(n) {
      .txt <- paste(eval(parse(text = paste0("assign(\"rxtmp1\", ", n, ")")), envir = .s2))
      rxFromSE(.txt)
    }
    expect_equal(.v2("y1"), "ifelse((x>1), k, 0)")
    expect_equal(.v2("y2"), "k")
  })
})
