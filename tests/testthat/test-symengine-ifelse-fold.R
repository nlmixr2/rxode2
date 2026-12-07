rxTest({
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

  test_that("rxS() folds a blend after symengine merges like terms (#2125)", {
    .s <- rxS(
      paste(
        "y1 <- ((x>1)*(a*b)+(1-(x>1))*(a*b))+((x>1)*(a*b)+(1-(x>1))*(b))",
        "y2 <- ((x>1)*(a*b)+(1-(x>1))*(a*b))+((x>1)*(b)+(1-(x>1))*(a*b))",
        "y3 <- ((x>1)*(2*a)+(1-(x>1))*(3*a))",
        "y4 <- ((x>1)*(-2*a)+(1-(x>1))*(3*a))",
        "y5 <- ((x>1)*(0.5*a)+(1-(x>1))*(0.5*a))",
        "y6 <- (x>1)*3+(1-(x>1))*3",
        "y7 <- (x>1)*(a/2)+(1-(x>1))*(a/4)",
        "y8 <- (x>1)*(-a)+(1-(x>1))*(-3*a)",
        "y9 <- (x>1)*(0.1*a)+(1-(x>1))*(0.7*a)",
        "y10 <- a*(z>1)+(1-(x>1))*(1-(z>1))*a+(x>1)*(1-(z>1))*a",
        sep = "\n"
      ),
      TRUE
    )
    .v <- function(n) {
      .txt <- paste(eval(parse(text = paste0("assign(\"rxtmp1\", ", n, ")")), envir = .s))
      rxFromSE(.txt)
    }
    expect_equal(.v("y1"), "a*b+b*(1-(x>1))+a*b*(x>1)")
    expect_equal(.v("y2"), "a*b+b*(x>1)+a*b*(1-(x>1))")
    expect_equal(.v("y3"), "2*a+a*(1-(x>1))")
    # coefficients of opposite sign are left alone
    expect_equal(.v("y4"), "3*a*(1-(x>1))-2*a*(x>1)")
    expect_equal(.v("y5"), "0.5*a")
    expect_equal(.v("y6"), "3")
    expect_equal(.v("y7"), "0.25*a+0.25*a*(x>1)")
    expect_equal(.v("y8"), "-a-2*a*(1-(x>1))")
    # unequal doubles whose difference is rounded are left alone
    expect_equal(.v("y9"), "0.7*a*(1-(x>1))+0.1*a*(x>1)")
    # a fold that exposes another blend is folded again
    expect_equal(.v("y10"), "a")
    # exact rationals fold even when their double difference would be rounded
    .e <- symengine::S("(1/7)*a*(1 - rxGt(x, 1)) + (1/3)*a*rxGt(x, 1)")
    expect_true(.rxSEfoldBlendAdd(.e) == symengine::S("(1/7)*a + (4/21)*a*rxGt(x, 1)"))
  })
})
