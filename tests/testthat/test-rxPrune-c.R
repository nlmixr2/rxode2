rxTest({
  .pruneC <- function(expr, strAssign = list(), capture = FALSE) {
    .Call(`_rxode2_rxPruneC`, expr, strAssign, capture)
  }

  test_that("the C rxPrune() walker matches the R walker on the model set", {
    for (.n in names(.rxPruneModelSet())) {
      .m <- .rxPruneModelSet()[[.n]]
      .p <- .rxPruneParse(.m)
      .c <- .pruneC(.p$expr, .p$strAssign, TRUE)
      expect_false(is.null(.c), info = .n)
      expect_identical(.c, .rxPruneR(.m), info = .n)
      expect_identical(rxPrune(.m), .c, info = .n)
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
      list("{if ((c1)) a <- 1 else a <- 2; b <- ifelse(c1 + 1, 1, 2)}", list()),
      list("{if (!c1) a <- 1; if (0) a <- 2; if (2) a <- 3; if (FALSE) a <- 4}", list()),
      list("{b <- 'x\\\"y\\n'; c <- 1e5 + 1e-20 + 0.1 + TRUE}", list()),
      list("{b <- THETA[1] + eta[2]; c <- !(a > 1) & a <= 2 || a >= 3 && a < 4}", list()),
      list("{if (a > 1) {b <- 1} else if (a > 2) {b <- 2; c <- 1} else {c <- 3}; d <- -b + +c}", list())
    )
    for (.c in .cases) {
      .e <- str2lang(.c[[1]])
      expect_identical(.pruneC(.e, .c[[2]]), .rxPrune(.e, envir = new.env(), strAssign = .c[[2]]), info = .c[[1]])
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
  test_that("pruning keeps the grouping of operands without a `(` call (#2131)", {
    # substitute() puts a compound argument in without a `(` call
    .subs <- list(
      p = quote(f + e),
      m = quote(s1 * s2),
      n = quote(-a),
      k = -2,
      o = quote(a < b),
      w = quote(a^b),
      r = quote(!a),
      d = quote(f - e)
    )
    .cases <- list(
      list(quote(y - p), "y-(f+e)"),
      list(quote(y / m), "y/(s1*s2)"),
      list(quote(y * p), "y*(f+e)"),
      list(quote(p * y), "(f+e)*y"),
      list(quote(p - y), "f+e-y"),
      list(quote(y + d), "y+(f-e)"),
      list(quote(m / y), "s1*s2/y"),
      list(quote(n^2), "(-a)^2"),
      list(quote(k^2), "(-2)^2"),
      list(quote(y^k), "y^-2"),
      list(quote(y^n), "y^-a"),
      list(quote(w^2), "(a^b)^2"),
      list(quote(2^w), "2^(a^b)"),
      list(quote(y^-w), "y^(-a^b)"),
      list(quote(y^-p), "y^-(f+e)"),
      list(quote(y^p), "y^(f+e)"),
      list(quote(-p), "-(f+e)"),
      list(quote(-w), "-a^b"),
      list(quote(-r), "-(!(a))"),
      list(quote(-n), "-(-a)"),
      list(quote(-k), "-(-2)"),
      list(quote(y - n), "y--a"),
      list(quote(o < y), "(a<b)<y"),
      list(quote(y < n), "y<(-a)"),
      list(quote(y < k), "y<(-2)"),
      list(quote(y > n), "y>-a"),
      list(quote(y == o), "y==(a<b)"),
      list(quote(r * y), "(!(a))*y"),
      list(quote(y + r), "y+(!(a))"),
      list(quote(o & r), "a<b&!(a)"),
      list(quote(p %% y), "(f+e)%%y"),
      list(quote(log(p) * m), "log(f+e)*(s1*s2)"),
      list(
        quote(y * {
        f + e
      }),
        "y*(f+e)"
      ),
      list(
        quote(y^-{
        a^b
      }),
        "y^(-a^b)"
      ),
      list(
        quote(y^{
        -w
      }),
        "y^(-a^b)"
      ),
      list(quote(y < NA), "y<NA"),
      list(quote(z <- y - p), "z<-y-(f+e)")
    )
    .env <- list(y = 3, f = 1.5, e = 0.25, s1 = 2, s2 = 5, a = 0.5, b = 2)
    for (.c in .cases) {
      .e <- do.call(substitute, list(.c[[1]], .subs))
      .r <- .rxPrune(.e, envir = new.env(), strAssign = list())
      expect_identical(.r, .c[[2]], info = deparse1(.e))
      expect_identical(.pruneC(.e), .r, info = deparse1(.e))
      if (!identical(.e[[1]], quote(`<-`))) {
        expect_equal(eval(str2lang(.r), .env), eval(.e, .env), info = .r)
        .r <- paste0("z<-", .r)
      }
      # the text is still rxode2
      expect_error(rxGetModel(.r), NA, info = .r)
    }
  })

  test_that("an infix operator prunes its left operand first (#2131)", {
    .e <- quote((x <- 1) + (if (k) x <- 2))
    .r <- .rxPrune(.e, envir = new.env(), strAssign = list())
    expect_identical(.r, "(x<-1)+(x<-ifelse(((k)!=0), 2, x))")
    expect_identical(.pruneC(.e), .r)
    .e <- substitute(l + r, list(l = quote(x <- 1), r = quote(if (k) x <- 2)))
    expect_identical(.rxPrune(.e, envir = new.env(), strAssign = list()), .r)
    expect_identical(.pruneC(.e), .r)
  })

  test_that("pruning a model built with bquote() keeps the grouping (#2131)", {
    .e <- bquote(
      rx_pred_ ~ -0.5 * log(2 * pi) - log(.(quote(s1 * s2))) - 0.5 * ((y - .(quote(f + e))) / .(quote(s1 * s2)))^2
    )
    .r <- .rxPrune(.e, envir = new.env(), strAssign = list())
    expect_identical(.r, "rx_pred_~-0.5*log(2*pi)-log(s1*s2)-0.5*((y-(f+e))/(s1*s2))^2")
    expect_identical(.pruneC(.e), .r)
  })

  test_that("rxPrune() tests a condition that is not 0/1 as `!= 0` (#2226)", {
    .m <- rxode2({
      if (DOSE) {
        tvcl <- tcl
      } else {
        tvcl <- tcl * 0.8
      }
      if (SEX) a <- 1 else a <- 2
      b <- ifelse(SEX, 1, 2)
      if (!SEX) d <- 3 else d <- 4
      if (SEX == 2) e <- 5 else e <- 6
    })
    .pr <- rxPrune(.m)
    expect_identical(.pr, .rxPruneR(.m))
    expect_true(grepl("ifelse(((DOSE)!=0), tcl, 0)", .pr, fixed = TRUE))
    expect_true(grepl("ifelse((!(SEX)), 3, 0)", .pr, fixed = TRUE))
    expect_true(grepl("ifelse((SEX==2), 5, 0)", .pr, fixed = TRUE))
    .ev <- et(1)
    .vars <- c("tvcl", "a", "b", "d", "e")
    for (.sex in c(0, 1, 2)) {
      .p <- c(tcl = 1, DOSE = 100, SEX = .sex)
      .s1 <- as.data.frame(rxSolve(.m, .p, .ev))[, .vars]
      .s2 <- as.data.frame(rxSolve(rxode2(.pr), .p, .ev))[, .vars]
      expect_equal(.s2, .s1, info = paste("SEX =", .sex))
    }
  })

  test_that("a pruned `(cond)!=0` condition has a derivative (#2226)", {
    expect_identical(
      .rxD$rxNeq[[1]]("a", "b"),
      paste0("(-", .rxD$rxEq[[1]]("a", "b"), ")")
    )
    expect_identical(
      .rxD$rxNeq[[2]]("a", "b"),
      paste0("(-", .rxD$rxEq[[2]]("a", "b"), ")")
    )
    expect_error(
      rxode2(
        "if (DOSE) cl = tcl else cl = tcl*0.8; d/dt(cent) = -cl*cent",
        calcSens = TRUE
      ),
      NA
    )
  })
})

test_that("a value the if/else does not take stays out of the pruned result (#2002)", {
  .m <- rxode2({
    td <- x
    if (dosed == 0) td <- 0
    if (a > 1) {
      y <- 1
    } else {
      y <- z
    }
    w <- ifelse(b > 0, 3, z)
  })
  .p <- rxode2(rxPrune(.m))
  .par <- c(x = NA, dosed = 0, a = 2, b = 1, z = NA)
  .r <- rxSolve(.p, .par, et(1))
  expect_equal(c(.r$td, .r$y, .r$w), c(0, 1, 3))
  .r0 <- rxSolve(.m, .par, et(1))
  expect_equal(c(.r$td, .r$y, .r$w), c(.r0$td, .r0$y, .r0$w))
})

test_that("pruning a pruned if/else again leaves its conditions alone (#2002)", {
  .m <- rxode2({
    if (a > 1) {
      if (b > 2) {
        y <- 1
      } else {
        y <- 2
      }
    } else {
      y <- 3
    }
  })
  .p1 <- rxPrune(.m)
  expect_false(grepl("!=0", .p1, fixed = TRUE))
  expect_identical(rxPrune(rxode2(.p1)), .p1)

  test_that("an if whose branch assigns a variable of its condition takes one branch (#3144)", {
    .e <- et(amt = 1, cmt = "x", time = 1) |> et(c(0, 0.5, 2, 5))
    .s <- function(m, p) {
      .r <- rxSolve(m, c(p = p), .e, returnType = "data.frame", addDosing = FALSE)
      .r[, c("time", "a", "b", "x")]
    }
    .models <- c(
      "a <- p\nif (a < 2) {\n a <- 3\n b <- 1\n} else if (a < 4) {\n a <- 1\n b <- 2\n} else {\n b <- 3\n a <- 0.5\n}",
      "a <- p\nb <- 0\nif (p > 0) {\n if (a < 2) {\n  a <- 3\n  b <- 1\n } else {\n  b <- 2\n }\n}",
      "a <- p\nb <- 0\nif (a < 2) {\n if (p > 0) {\n  a <- 3\n }\n b <- 1\n} else {\n b <- 2\n}",
      "a <- p - 1\nif (a) {\n a <- 0\n b <- 1\n} else {\n a <- 2\n b <- 2\n}",
      "a <- p\nif (a < 2) {\n a <- 3\n f(x) <- a\n b <- 1\n} else {\n f(x) <- a / 2\n b <- 2\n}",
      "a ~ p\nif (a < 2) {\n a ~ 3\n b ~ 1\n} else {\n b ~ 2\n}\na <- a\nb <- b"
    )
    for (.m in paste0(.models, "\nd/dt(x) <- -(a + b) * x / 10\nx(0) <- 1")) {
      .u <- rxode2(.m)
      .p <- rxode2(rxPrune(.m))
      .sens <- rxode2(.m, calcSens = "p")
      expect_equal(rxModelVars(.p)$lhs, rxModelVars(.u)$lhs, info = .m)
      expect_identical(rxPrune(.m), .rxPruneR(.m), info = .m)
      expect_identical(rxPrune(rxPrune(.m)), rxPrune(.m), info = .m)
      for (.v in c(1, 3, 5)) {
        expect_equal(.s(.p, .v), .s(.u, .v), tolerance = 1e-6, info = .m)
        expect_equal(.s(.sens, .v), .s(.u, .v), tolerance = 1e-5, info = .m)
      }
    }
    # mtime(), the model time is read by the condition
    .m <- paste(
      "m1 <- p\nif (m1 < 2) {\n mtime(m1) <- 3\n} else {\n mtime(m1) <- 4\n}",
      "d/dt(x) <- -m1 * x / 10\nx(0) <- 1",
      sep = "\n"
    )
    for (.v in c(1, 5)) {
      .r <- lapply(c(.m, rxPrune(.m)), function(.z) {
        rxSolve(rxode2(.z), c(p = .v), .e, returnType = "data.frame", addDosing = FALSE)
      })
      expect_equal(.r[[2]], .r[[1]], tolerance = 1e-6, info = .v)
    }
  })

  test_that("only an if that reads its condition after assigning it gets a hidden value (#3144)", {
    for (.m in c(
      "if (a < 0) a <- 0",
      "if (a < 2) {\n b <- 1\n a <- 3\n}",
      "if (a < 2) {\n a <- 3\n}\nif (a < 2) {\n b <- 1\n} else {\n b <- 2\n}",
      "if (WT > 70) {\n cl <- 2\n v <- 3\n} else {\n cl <- 1\n v <- 4\n}"
    )) {
      expect_false(grepl("rx_if", rxPrune(.m), fixed = TRUE), info = .m)
    }
    expect_match(rxPrune("if (a < 2) {\n a <- 3\n b <- 1\n}"), "rx_if1_~a<2", fixed = TRUE)
    # nlmixr2est gives the block to .rxPrune() with an environment of its own
    .env <- new.env(parent = emptyenv())
    .env$.if <- NULL
    .env$.def1 <- NULL
    .block <- quote({
      rx_if1_ <- 1
      if (a < 2) {
        a <- 3
        b <- rx_if1_
      } else {
        b <- 2
      }
    })
    expect_identical(
      .rxPrune(.block, envir = .env, strAssign = list()),
      paste(
        "rx_if1_<-1",
        "rx_if2_~a<2",
        "a<-ifelse(((rx_if2_)!=0), 3, 0)",
        "b<-ifelse(((rx_if2_)!=0), rx_if1_, 0)",
        "b<-ifelse(((rx_if2_)!=0), b, 2)",
        sep = "\n"
      )
    )
  })
})
