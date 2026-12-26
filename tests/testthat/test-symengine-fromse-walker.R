rxTest({
  # The R walker's symbol rewrites are shortcut for speed
  # (#1673); the text they produce must not change.
  test_that("R walker symbol rewrites are unchanged", {
    .in <- c(
      "rx__d_dt_x__",
      "rx__df_x_dy_THETA_2___",
      "rx__df_x_dy_y__",
      "rx_x_ini_0__",
      "rx_f_x_",
      "rx_lag_x_",
      "rx_dur_x_",
      "rx_rate_x_",
      "THETA_12_",
      "ETA_3_",
      "THETA_0_",
      "xETA_1_",
      "a"
    )
    .out <- c(
      "d/dt(x)",
      "df(x)/dy(THETA[2])",
      "df(x)/dy(y)",
      "x(0)",
      "f(x)",
      "alag(x)",
      "dur(x)",
      "rate(x)",
      "THETA[12]",
      "ETA[3]",
      "THETA_0_",
      "xETA_1_",
      "a"
    )
    expect_identical(
      vapply(.in, function(x) .rxFromSE(as.name(x)), character(1), USE.NAMES = FALSE),
      .out
    )
  })

  test_that("R walker constant fold still evaluates what baseenv() can", {
    # only pi-or-name-free text folds (#1692): a model variable stays one
    expect_identical(.rxFromSE(str2lang("1 + rxOr(rxEq(1, 1), a)")), "1+((1==1)||a)")
    expect_identical(
      .rxFromSE(quote(a * {
      2
      3
    })),
      "a*3"
    )
    expect_identical(.rxFromSE(str2lang("a/gamma(2)")), "a")
    expect_identical(.rxFromSE(str2lang("a + THETA_1_*exp(b)")), "a+THETA[1]*exp(b)")
  })
})

test_that(".rxSubsTupleExpand expands tuple Subs and scales linearly", {
  .ex <- rxode2:::.rxSubsTupleExpand
  expect_identical(.ex("a+b"), "a+b")
  expect_identical(.ex("Subs(f(x),(a),(b))"), "Subs(f(x),(a),(b))")
  expect_identical(
    .ex("Subs(D(g(a,b),a,b), (a, b), (1+c, phi(e)))"),
    "Subs(Subs(D(g(a,b),a,b),(a),(1+c)),(b),(phi(e)))"
  )
  expect_identical(
    .ex("z*Subs(D(g(a,b),a,b),(a,b),(Subs(D(h(p,q),p,q),(p,q),(1,2)),3))+k"),
    "z*Subs(Subs(D(g(a,b),a,b),(a),(Subs(Subs(D(h(p,q),p,q),(p),(1)),(q),(2)))),(b),(3))+k"
  )
  # a model with many if/else branches gives hundreds of tuple Subs in one text; the
  # expansion took hours (nlmixr2est warfarin Laplace set-up) and must finish in seconds
  .one <- function(i) {
    paste0("Subs(Derivative(rxLeq(rx_xi_1, ", i, ".0), rx_xi_1, rx_xi_2),(rx_xi_1, rx_xi_2),(THETA_", i, "_, ETA_1_))")
  }
  .txt <- paste(vapply(seq_len(400), .one, character(1)), collapse = " + ")
  .t <- system.time(.r <- .ex(.txt))[["elapsed"]]
  expect_false(grepl("(rx_xi_1, rx_xi_2)", .r, fixed = TRUE))
  expect_equal(lengths(regmatches(.r, gregexpr("Subs(", .r, fixed = TRUE))), 800L)
  expect_lt(.t, 20)
})

rxTest({
  # #2761: the step-derivative rewrite (.rxSubsTupleExpand(dropStepD = TRUE) then
  # .rxZeroProp()) runs in C; it must give the parse tree the R rewrite gives
  .rDrop <- function(x) {
    .x <- vapply(x, .rxSubsTupleExpand, character(1), dropStepD = TRUE, USE.NAMES = FALSE)
    .rxZeroProp(eval(parse(text = paste0("quote({", .x, "})"))))
  }
  .cDrop <- function(x) .Call(`_rxode2_rxSEstepDrop`, x)

  test_that("C step-derivative rewrite matches the R rewrite", {
    .in <- c(
      "a + b*c^2",
      "0*a + b",
      "a*0.0 - c",
      "a - 0 + 0",
      "0 - b*c + a",
      "(0) + x/0 + 0/x + 0^x",
      "-0 + +0 + f(0 + a, b*0) + g()",
      "1e-400*a + .5 + 2.5e+3 + 0.1",
      "2*Subs(Derivative(rxLt(rx_xi_1, 1e-50), rx_xi_1), (rx_xi_1), (1e+30*(a + b)))*b + c",
      "Subs(Derivative(ifelse(rx_xi_1, 1.0, rx_xi_3), rx_xi_1, rx_xi_3), (rx_xi_1, rx_xi_3), (rxLeq(a, 0.0), b + c))*d + e",
      "Subs(Derivative(ifelse(rxLeq(1e+30*(a + b), 0.0), 1.0, rx_xi_3), rx_xi_3), (rx_xi_3), (a + b))*b",
      "Subs(Derivative(ifelse(rxLeq(a, 0.0), rx_xi_3, 2), rx_xi_3), (rx_xi_3), (a + b))",
      "Subs(Derivative(ifelse(rxLeq(a, 0.0), 1.0, rx_xi_3), rx_xi_3, rx_xi_3), (rx_xi_3), (a^2))*b + a",
      "Subs(Derivative(ifelse(rxLeq(rx_xi_1, 0.0), 1.0, rx_xi_3), rx_xi_3), (rx_xi_1, rx_xi_3), (a, b))",
      "Subs(Derivative(gammapInv(rx_xi_1, rx_xi_2), rx_xi_1, rx_xi_2), (rx_xi_1, rx_xi_2), (1.0*exp(-THETA_4_), phiU(ETA_1_)))",
      "Subs(Derivative(f(rx_xi_1), rx_xi_1), (rx_xi_1), (a*Subs(Derivative(rxGt(rx_xi_2, 1), rx_xi_2), (rx_xi_2), (b))))",
      "a**2*b**-1 - (c - 0)*exp(-(a)) + a^-b^2"
    )
    for (.x in .in) {
      expect_identical(.cDrop(.x), .rDrop(.x), info = .x)
    }
    # text the C rewrite does not take is NULL, and the R rewrite runs instead
    for (.x in c("a %% b", "f((a, b))", "2L*a", "a + TRUE", "Inf*a", "a[1]", "a\n-b", "a +\n b")) {
      expect_null(.cDrop(.x), info = .x)
    }
    # nesting past the depth limit is declined rather than overflowing the C stack
    .deep <- c(
      paste(rep("a", 50000), collapse = "^"),
      paste0(strrep("(", 50000), "a", strrep(")", 50000)),
      paste0(strrep("-", 50000), "a"),
      paste0(strrep("f(", 50000), "a", strrep(")", 50000))
    )
    for (.x in .deep) {
      expect_null(.cDrop(.x))
      expect_null(.Call(`_rxode2_rxSEstepDropText`, .x))
    }
    .x <- "Subs(Derivative(rxLt(rx_xi_1, 0), rx_xi_1), (rx_xi_1), (a)) + a %% b"
    expect_identical(.rxStepDropLang(.x), .rDrop(.x))
    # the text form parses to the same tree, but 0 - b*c keeps its parentheses
    for (.x in .in) {
      .t <- .Call(`_rxode2_rxSEstepDropText`, .x)
      .e <- if (.x == "0 - b*c + a") str2lang("{-(b*c) + a}") else .rDrop(.x)
      expect_identical(eval(parse(text = paste0("quote({", .t, "})"))), .e, info = .x)
    }
    expect_null(.Call(`_rxode2_rxSEstepDropText`, "f((a, b))"))
  })

  test_that("floored derivatives translate the same through the C rewrite", {
    .s <- rxS("sd = sqrt(a^2 + (b*exp(eta)*f)^2)\nr = sd", TRUE)
    assign(
      "r",
      eval(parse(text = "with(.s, ifelse(rxLeq(1e30*sd, 0), 1, ifelse(rxLt(1e30*sd, 1e-50), 1e-25, sd)))")),
      envir = .s
    )
    .d <- c(
      as.character(with(.s, D(r, eta))),
      as.character(with(.s, D(D(r, eta), a))),
      as.character(with(.s, D(D(D(r, eta), eta), a)))
    )
    expect_true(all(vapply(.d, .rxSEhasStepD, logical(1))))
    Rx_pow_di <- function(x, n) x^n
    .env <- list(a = 0.3, b = 0.2, eta = 0.1, f = 2)
    for (.x in .d) {
      .u <- .rxUnXi(.x)
      expect_identical(.rxStepDropLang(.u), .rDrop(.u))
      # the C translator takes the rewritten text; the walker gives the same value
      expect_false(is.na(.rxFromSEC(.Call(`_rxode2_rxSEstepDropText`, .u))))
      .w <- .rxFromSE(.rDrop(.u))
      .c <- rxFromSE(.x)
      expect_equal(eval(str2lang(.c), .env), eval(str2lang(.w), .env))
      withr::with_options(list(rxode2.symengineC = FALSE), expect_identical(rxFromSE(.x), .w))
    }
  })
})
