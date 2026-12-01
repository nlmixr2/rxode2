rxTest({
  .pruneC <- function(expr, strAssign = list(), capture = FALSE, naSafe = FALSE) {
    .Call(`_rxode2_rxPruneC`, expr, strAssign, capture, naSafe)
  }

  test_that("the C rxPrune() walker matches the R walker on the model set", {
    for (.n in names(.rxPruneModelSet())) {
      .m <- .rxPruneModelSet()[[.n]]
      .p <- .rxPruneParse(.m)
      for (.na in c(TRUE, FALSE)) {
        .info <- paste0(.n, ", naSafe=", .na)
        .c <- .pruneC(.p$expr, .p$strAssign, TRUE, .na)
        expect_false(is.null(.c), info = .info)
        expect_identical(.c, .rxPruneR(.m, naSafe = .na), info = .info)
        expect_identical(rxPrune(.m, naSafe = .na), .c, info = .info)
      }
    }
  })

  test_that("the C walker matches .rxPrune() for string levels and literals", {
    .cases <- list(
      list("{a<-'a'; b<-1}", list(a = "a")),
      list("{a<-'a'; b<-1}", list(a = c("b", "a"))),
      list("{a<-'a'; b<-1}", list(c = c("b", "a"))),
      list("{b <- (a == 'a')}", list(a = c("b", "a"))),
      list("{b <- ('a' == a)}", list(a = c("b", "a"))),
      list("{b <- (a != 'a')}", list(a = "a")),
      list("{b <- (a == 'z')}", list(a = c("b", "a"))),
      list("{b <- (a == NA_character_)}", list(a = c("b", NA))),
      list("{if (c1) {a <- (a <- 1) + 2}}", list()),
      list("{b <- 'x\\\"y\\n'; c <- 1e5 + 1e-20 + 0.1 + TRUE}", list()),
      list("{b <- THETA[1] + eta[2]; c <- !(a > 1) & a <= 2 || a >= 3 && a < 4}", list()),
      list("{if (a > 1) {b <- 1} else if (a > 2) {b <- 2; c <- 1} else {c <- 3}; d <- -b + +c}", list())
    )
    for (.c in .cases) {
      .e <- str2lang(.c[[1]])
      for (.na in c(FALSE, TRUE)) {
        expect_identical(
          .pruneC(.e, .c[[2]], naSafe = .na),
          .rxPrune(.e, envir = new.env(), strAssign = .c[[2]], naSafe = .na),
          info = paste0(.c[[1]], ", naSafe=", .na)
        )
      }
    }
  })

  test_that("rxPrune() falls back to the R walker on constructs C does not handle", {
    expect_null(.pruneC(quote({
      f(, 1)
    })))
    expect_null(.pruneC(
      quote({
      a <- f(1)(2)
    }),
      capture = TRUE
    ))
    # strAssign not shaped like rxModelVars()$strAssign
    expect_null(.pruneC(
      quote({
      a <- "x"
    }),
      list(a = c(u = "x"))
    ))
    expect_null(.pruneC(
      quote({
      a <- "x"
    }),
      list(`d/dt(a)` = "x")
    ))
    expect_null(.pruneC(quote({
      a <- THETA[]
    })))
    # non-ASCII text: R marks its encoding, so the R walker handles it
    expect_null(.pruneC(str2lang("{a <- '\\u00e9'}")))
  })
})
