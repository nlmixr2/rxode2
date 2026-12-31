rxTest({
  # .rxSeShare() writes the forms rxFromSE() writes where they change the value: the ifelse() guard of a product,
  # log1p()/log1pexp()/cospi(), and an impure call at each use
  test_that(".rxSeShare takes the factors of a product into ifelse(C, a, 0)", {
    .e <- symengine::S(rxToSE("ifelse(a>1,1,0)*exp(x)+ifelse(a>1,1,0)*exp(x)*b+ifelse(a>1,2,3)*b"))
    .r <- .rxSeShare(list(.e), "rx_frm_t_")
    .all <- paste(c(.r$defs, .r$text), collapse = "\n")
    # exp(x) is read only inside the true branch, so a large x with a false condition gives 0, not 0*Inf
    expect_match(.r$text, "ifelse(rx_frm_t_1__, rx_frm_t_2__, 0)", fixed = TRUE)
    expect_match(.r$text, "ifelse(rx_frm_t_1__, b*rx_frm_t_2__, 0)", fixed = TRUE)
    # an ifelse() is never a temporary of its own (no unused definition)
    expect_false(grepl("~ifelse(", .all, fixed = TRUE))
    .env <- list2env(list(
      a = 0,
      x = 1000,
      b = 2,
      ifelse = function(c, y, n) if (c != 0) y else n
    ))
    for (.l in .r$defs) {
      .p <- strsplit(.l, "~", fixed = TRUE)[[1]]
      assign(.p[1], eval(parse(text = .p[2]), .env), .env)
    }
    expect_equal(eval(parse(text = .r$text), .env), 6)
  })

  test_that(".rxSeShare keeps log1p(), log1pexp() and cospi()", {
    .e <- symengine::S(rxToSE("log1p(x)*2+log1p(x)*b+cos(pi*y)*2+log(1+exp(z))*b"))
    .r <- .rxSeShare(list(.e), "rx_frm_t_")
    expect_match(.r$text, "log1p(x)", fixed = TRUE)
    expect_match(.r$text, "log1pexp(z)", fixed = TRUE)
    expect_match(.r$text, "cospi(y)", fixed = TRUE)
    expect_false(grepl("log((1+x))", .r$text, fixed = TRUE))
  })

  test_that(".rxSeShare keeps log1pexp() of a 1 written as a double", {
    # a model writes log(1.0 + exp(x)): the naive sum loses the value for a small exp(x)
    .e <- symengine::S(rxToSE("log(1.0+exp(z))*b+log(1.0+x)"))
    .r <- .rxSeShare(list(.e), "rx_frm_t_")
    expect_match(.r$text, "log1pexp(z)", fixed = TRUE)
    expect_match(.r$text, "log1p(x)", fixed = TRUE)
  })

  test_that(".rxSeShare writes an impure call at each use", {
    .u <- symengine::S("k*q*rxunif(t, 0, 1, 2)")
    .r <- .rxSeShare(list(.u + 1, .u + 2), "rx_frm_t_")
    expect_length(.r$defs, 0L)
    expect_true(all(grepl("rxunif(", .r$text, fixed = TRUE)))
    # a pure product used twice is still shared
    .p <- symengine::S("k*q*exp(t)")
    expect_length(.rxSeShare(list(.p + 1, .p + 2), "rx_frm_t_")$defs, 1L)
  })

  test_that(".rxSeShare writes a product over 10000 bytes", {
    .s <- paste(sprintf("xlongname%04d", 1:1000), collapse = "+")
    .e <- symengine::S(sprintf("(%s)*exp(y)", .s))
    expect_type(.rxSeShare(list(.e, .e * 2), "rx_frm_t_")$text, "character")
  })

  test_that("a temporary that reads a model time stands after its mtime() line", {
    .m <- "x(0) = 10
      d/dt(x) = -k*x
      mtime(tm) = 2
      d/dt(y) = k*exp(-tm*k)*x - y
      d/dt(z) = exp(-tm*k)*x*(t > tm) - z*k"
    .ev <- et(c(1, 3, 5))
    .at <- function(k) {
      .s <- rxSolve(rxode2(.m), c(k = k), .ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
      as.matrix(.s[.s$time %in% c(1, 3, 5), c("x", "y", "z")])
    }
    .fd <- (.at(0.4 + 1e-5) - .at(0.4 - 1e-5)) / 2e-5
    .r <- as.data.frame(
      rxSolveAdjointRk4(rxode2(.m), .ev, c(k = 0.4), "k", method = "dop853s", atol = 1e-10, rtol = 1e-10)
    )
    .r <- .r[.r$time %in% c(1, 3, 5), ]
    expect_equal(unname(as.matrix(.r[grep("_BY_k__$", names(.r))])), unname(.fd), tolerance = 1e-6)
  })
})
