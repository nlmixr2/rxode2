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

  test_that("rxS() folds the indicator blends rxPrune() writes (#2110)", {
    .m <- paste(
      "k <- a*b",
      "if (x > 2) {v <- k} else {v <- a*b}",
      "if (x > 2) {v2 <- a} else {v2 <- b}",
      "if (x > 3) {u <- 1} else if (x > 4) {u <- 2} else {u <- 1}",
      "if (x > 3) {u2 <- a} else if (x > 1) {u2 <- b} else {u2 <- a*b}",
      "w <- ifelse(x > 1, a, b) + ifelse(x > 1, k, a*b)",
      "z <- (1-(x>1))*(x>1)*a + (x>1)^2*b",
      "h <- 1-(1-(x>1))*a",
      "y2 <- 1-(1-(x>1))",
      "y <- ifelse(x > 1, k, a*b)",
      "d/dt(c) <- -ifelse(x > 1, k, a*b)*c",
      sep = "\n"
    )
    .p <- rxPrune(.m)
    .s <- rxS(.p, TRUE)
    .v <- function(n) {
      .txt <- paste(eval(parse(text = paste0("assign(\"rxtmp1\", ", n, ")")), envir = .s))
      rxFromSE(.txt)
    }
    expect_equal(.v("y"), "a*b")
    expect_equal(.v("v"), "a*b")
    expect_equal(.v("w"), "a*b+ifelse((x>1), a, b)")
    expect_equal(.v("z"), "b*(x>1)+a*(1-(x>1))*(x>1)")
    expect_equal(.v("y2"), "(x>1)")
    # every comparison and logical operator is an indicator
    .s4 <- rxS(
      rxPrune(paste(
        "k <- a*b",
        "y1 <- ifelse(x >= 1, k, a*b)",
        "y2 <- ifelse(x <= 1, k, a*b)",
        "y3 <- ifelse(x == 1, k, a*b)",
        "y4 <- ifelse(x != 1, k, a*b)",
        "y5 <- ifelse(x > 1 && x < 3, k, a*b)",
        "y6 <- ifelse(x > 1 || x < 3, k, a*b)",
        "y7 <- ifelse(!(x > 1), k, a*b)",
        "k2 <- a + b",
        "y8 <- ifelse(x > 1, k2, a + b)*a*b",
        "y9 ~ ifelse(x > 1, k, a*b)",
        sep = "\n"
      )),
      TRUE
    )
    .t <- paste(eval(parse(text = "assign(\"rxtmp1\", y8)"), envir = .s4))
    expect_equal(rxFromSE(.t), "a*b*(a+b)")
    for (.n in c(paste0("y", 1:7), "y9")) {
      .t <- paste(eval(parse(text = paste0("assign(\"rxtmp1\", ", .n, ")")), envir = .s4))
      expect_equal(rxFromSE(.t), "a*b", info = .n)
    }
    # the power and double-complement rules need an indicator and a positive
    # integer power
    .f <- function(txt) as.character(.rxSEfoldBlend(symengine::S(txt)))
    expect_equal(.f("rxGt(x, 1)^2"), "rxGt(x, 1)")
    expect_equal(.f("(1 - rxGt(x, 1))^3"), "1 - rxGt(x, 1)")
    expect_equal(.f("rxGt(x, 1)^0.5"), "rxGt(x, 1)^0.5")
    expect_equal(.f("rxGt(x, 1)^(-1)"), "rxGt(x, 1)^(-1)")
    expect_equal(.f("q^2"), "q^2")
    expect_equal(.f("1 - (1 - q)"), as.character(symengine::S("1 - (1 - q)")))
    # only an indicator is folded: q*A+(1-q)*A is not A at q = Inf
    .s3 <- rxS("y3 <- q*a + (1-q)*a", TRUE)
    .txt3 <- paste(eval(parse(text = "assign(\"rxtmp1\", y3)"), envir = .s3))
    expect_equal(rxFromSE(.txt3), "a*q+a*(1-q)")
    .jac <- .rxJacobian(.s)
    expect_setequal(
      .jac,
      c("df(c)/dy(c)=-a*b", "df(c)/dy(a)=-b*c", "df(c)/dy(b)=-a*c", "df(c)/dy(x)=0")
    )
    # the model builder prunes before loading, so it folds too
    for (.calc in list(list(calcJac = TRUE), list(calcSens = "a"))) {
      .mod <- rxNorm(do.call(
        rxGetModel,
        c(
          list("k <- a*b\nif (x > 2) {v <- k} else {v <- a*b}\nd/dt(c) <- -ifelse(x > 1, k, a*b)*v*c"),
          .calc,
          list(collapseModel = FALSE)
        )
      ))
      .ode <- grep("^(d/dt|df)", strsplit(.mod, "\n")[[1]], value = TRUE)
      expect_false(any(grepl("x>", .ode, fixed = TRUE)), info = names(.calc))
    }
    # every folded expression has the value of the pruned model
    .vars <- c("v", "v2", "u", "u2", "w", "z", "h", "y")
    .txt <- vapply(.vars, .v, character(1))
    for (.x in c(0, 1, 1.5, 2, 2.5, 3, 3.5, 4, 5)) {
      for (.a in c(0.3, 2)) {
        for (.b in c(-1, 7)) {
          .e <- list2env(list(x = .x, a = .a, b = .b, c = 1, u = NA, u2 = NA, v = NA, v2 = NA))
          for (.l in strsplit(.p, "\n")[[1]]) {
            if (!startsWith(.l, "d/dt")) eval(parse(text = .l), .e)
          }
          for (.n in .vars) {
            expect_equal(
              eval(parse(text = .txt[[.n]]), list(x = .x, a = .a, b = .b)),
              get(.n, .e),
              info = paste(.n, .x, .a, .b)
            )
          }
        }
      }
    }
  })
})
