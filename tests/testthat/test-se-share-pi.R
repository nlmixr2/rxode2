rxTest({
  test_that("pi from rxS() is written as M_PI, not as a parameter (#2834)", {
    # rxS() holds pi as a symbol, symengine::S() as a constant
    .env <- list(b = 0.7, c = 1.3, pip = 2, x.pi = 3)
    for (.t in c(
      "log(2*pi)*b",
      "pi",
      "sin(pi*b)",
      "b/sqrt(pi)",
      "b^pi",
      "b^(b+pi)",
      "b^(pi*b)",
      "lgamma(pi)*b",
      "atan2(b,pi)+c",
      "(b>pi)*c",
      "pip*pi+x.pi"
    )) {
      .s <- rxS(paste0("a=", .t), TRUE, FALSE)
      .sh <- .rxSeShare(list(.s$a, .s$a * symengine::S("c")))
      .txt <- paste(c(sub("~", "=", .sh$defs), paste0("z", 1:2, "=", .sh$text)), collapse = "\n")
      expect_false("pi" %in% rxModelVars(.txt)$params, info = .t)
      .ref <- eval(str2lang(.t), .env)
      expect_equal(unname(.seShareEval(.sh$defs, .sh$text, .env)), c(.ref, .ref * .env$c), info = .t)
    }
    .sh <- .rxSeShare(list(symengine::S("log(2*pi)*b")))
    expect_false("pi" %in% rxModelVars(paste0("z=", .sh$text))$params)
    # a string and a function named pi are kept
    .s <- rxS("a=(arm==\"drug-pi\")*pi", TRUE, FALSE)
    .txt <- .rxSeShare(list(.s$a))$text
    expect_match(.txt, "\"drug-pi\"", fixed = TRUE)
    expect_match(.txt, "M_PI", fixed = TRUE)
    expect_identical(gsub(.rxSePiRe, "M_PI", "pi(x,pi)", perl = TRUE), "pi(x,M_PI)")
    expect_identical(
      gsub(.rxSePiRe, "M_PI", r"(f((a=="b\"-pi"),pi,(a=="c")))", perl = TRUE),
      r"(f((a=="b\"-pi"),M_PI,(a=="c")))"
    )
  })

  test_that(".rxSens(share = TRUE) adds no pi parameter (#2834)", {
    .m <- "d/dt(x)=-exp(ETA_1_)*(1+sin(2*pi*t/24))*x"
    .mk <- function(share) {
      .model <- rxS(.m, TRUE, FALSE)
      invisible(.rxJacobian(.model, c("x", "ETA_1_")))
      .rxSens(.model, "ETA_1_", share = share)
    }
    .old <- .mk(FALSE)
    .new <- .mk(TRUE)
    expect_true(any(grepl("M_PI", .new, fixed = TRUE)))
    .base <- "d/dt(x)=-exp(ETA_1_)*(1+sinpi(t/12))*x"
    .par <- function(.s) rxModelVars(paste(c(.base, .s), collapse = "\n"))$params
    expect_identical(.par(.new), .par(.old))
    expect_false("pi" %in% .par(.new))
  })
})
