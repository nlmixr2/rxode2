rxTest({
  .base <- "ka <- 1; k <- 0.2\n"
  .tail <- "\nd/dt(depot) <- -ka*depot\nd/dt(cen) <- ka*depot - k*cen"
  .ev <- et(amt = 10, cmt = "depot") |> et(c(0.7, 1, 2, 4, 8))
  .cen <- function(text, cnd) {
    rxSolve(rxode2(text), .ev, c(cnd = cnd), atol = 1e-12, rtol = 1e-12)$cen
  }

  test_that("alag()/f()/rate()/dur() in if/else prune to a model that solves the same", {
    .mods <- list(
      alag = "if (cnd > 0) {\n alag(depot) <- 1.5\n } else {\n alag(depot) <- 0.5\n }",
      f = "if (cnd > 0) {\n f(depot) <- 0.6\n } else {\n f(depot) <- 0.9\n }",
      both = paste0(
        "if (cnd > 0) {\n alag(depot) <- 1.5\n f(depot) <- 0.6\n } else {\n",
        " alag(depot) <- 0.5\n f(depot) <- 0.9\n }"
      ),
      before = "alag(depot) <- 0.3\nif (cnd > 0) {\n alag(depot) <- 1.5\n }",
      only = "if (cnd > 0) {\n f(depot) <- 0.6\n }"
    )
    for (.n in names(.mods)) {
      .m <- paste0(.base, .mods[[.n]], .tail)
      .p <- rxPrune(.m)
      expect_false(grepl("(alag|f)\\(depot\\), ", .p), info = .n)
      for (.c in c(1, -1)) {
        expect_equal(.cen(.p, .c), .cen(.m, .c), tolerance = 1e-8, info = paste(.n, .c))
      }
    }
  })

  test_that("a modifier set in if/else keeps the value of its earlier assignment", {
    .chain <- paste0(
      "if (cnd > 7) {\n alag(depot) <- 0.8\n }",
      paste0(" else if (cnd > ", 6:1, ") {\n alag(depot) <- 0.", 7:2, "\n }", collapse = ""),
      " else {\n alag(depot) <- 0.1\n }"
    )
    .mods <- list(
      stale = "tl <- 0.3\nalag(depot) <- tl\ntl <- 2\nif (cnd > 0) {\n alag(depot) <- 1.5\n }",
      condStale = paste0(
        "tl <- 0.3\nalag(depot) <- tl\nif (cnd > 0) {\n tl <- 2\n }\n",
        "if (cnd < 5) {\n alag(depot) <- 1.5\n }"
      ),
      inBranch = "tl <- 0.3\nalag(depot) <- tl\nif (cnd > 0) {\n tl <- 2\n alag(depot) <- 1.5\n }",
      chain = .chain,
      twoCmt = paste0(
        "alag(cen) <- 0.2\nif (cnd > 0) {\n alag(depot) <- 1.5\n alag(cen) <- 0.7\n } else {\n",
        " alag(depot) <- 0.5\n }"
      )
    )
    for (.n in names(.mods)) {
      .m <- paste0(.base, .mods[[.n]], .tail)
      .p <- rxPrune(.m)
      expect_lt(nchar(.p), 2000)
      for (.c in c(8, 3, 1, -1)) {
        expect_equal(.cen(.p, .c), .cen(.m, .c), tolerance = 1e-8, info = paste(.n, .c))
      }
    }
  })

  test_that("a modeled dur() set only in an if keeps its default otherwise", {
    .m <- paste0(.base, "dur(depot) <- 0.5\nif (cnd > 0) {\n dur(depot) <- 2\n }", .tail)
    .p <- rxPrune(.m)
    .evd <- et(amt = 10, cmt = "depot", rate = -2) |> et(c(0.25, 1, 2, 4))
    for (.c in c(1, -1)) {
      expect_equal(
        rxSolve(rxode2(.p), .evd, c(cnd = .c))$cen,
        rxSolve(rxode2(.m), .evd, c(cnd = .c))$cen,
        tolerance = 1e-8,
        info = .c
      )
    }
  })

  test_that("an mtime() set inside if/else is pruned, also for sensitivities and adjoints (#3092)", {
    .p <- c(lka = 0.3, lcl = -2)
    .ode <- "d/dt(d) <- -exp(lka)*d\nd/dt(c) <- exp(lka)*d*(1 + (t > m1)) - exp(lcl)*c"
    # (two mtime() statements give a plain solve one more record, at time 0)
    .c0 <- function(m, p, e) {
      .r <- as.data.frame(rxSolve(rxode2(m), p, e, method = "dop853", atol = 1e-10, rtol = 1e-10))
      .r$c[.r$time > 0]
    }
    for (.mt in c(
      "if (WT > 30) {\n  mtime(m1) <- 2\n} else {\n  mtime(m1) <- 5\n}",
      "mtime(m1) <- 5\nif (WT > 30) {\n  mtime(m1) <- 2\n}"
    )) {
      .m <- paste(.mt, .ode, sep = "\n")
      for (.wt in c(20, 40)) {
        .e <- data.frame(time = c(0, 1, 3, 6), amt = c(100, 0, 0, 0), evid = c(1, 0, 0, 0), cmt = c("d", "c", "c", "c"))
        .e$WT <- .wt
        .c <- .c0(.m, .p, .e)
        .s <- rxSolve(rxode2(.m, calcSens = names(.p)), .p, .e, method = "dop853", atol = 1e-10, rtol = 1e-10)
        expect_equal(.c0(rxPrune(.m), .p, .e), .c, tolerance = 1e-7)
        expect_equal(.s$c, .c, tolerance = 1e-7)
        .a <- rxSolveAdjointRk4(.m, .e, params = .p, calcSens = names(.p), method = "ros4s", atol = 1e-9, rtol = 1e-9)
        expect_equal(.a$c, .c, tolerance = 1e-6)
        expect_equal(.a$rx__sens_c_BY_lcl__, .s$rx__sens_c_BY_lcl__, tolerance = 1e-6)
      }
    }
  })

  test_that("a pruned mtime() keeps its `~`, and a.b and a_b are two model times", {
    .h <- "if (WT > 30) {\n mtime(m1) ~ 2\n} else {\n mtime(m1) ~ 5\n}\nd/dt(x) = -k*x*(1 + (t > m1))"
    expect_equal(rxModelVars(rxPrune(.h))$lhs, rxModelVars(.h)$lhs)
    .m <- paste(
      "mtime(a.b) = 2\nmtime(a_b) = 5\nif (WT > 30) {\n mtime(a.b) = 3\n mtime(a_b) = 7\n}",
      "d/dt(x) = -k*x*(1 + (t > a.b) + (t > a_b))",
      sep = "\n"
    )
    for (.wt in c(20, 40)) {
      .e <- data.frame(time = c(0, 1, 4, 8), amt = c(1, 0, 0, 0), evid = c(1, 0, 0, 0), cmt = "x", WT = .wt)
      .x <- lapply(c(.m, rxPrune(.m)), function(.z) {
        .r <- as.data.frame(rxSolve(rxode2(.z), c(k = 0.1), .e, method = "dop853"))
        .r$x[.r$time %in% c(1, 4, 8)]
      })
      expect_equal(.x[[2]], .x[[1]], tolerance = 1e-6, info = .wt)
    }
  })
})

rxTest({
  test_that("modifiers of a.b and a_dot_b set in an if keep their own values", {
    .m <- paste(
      "d/dt(a.b) = 0",
      "d/dt(a_dot_b) = 0",
      "if (flag > 0) { f(a.b) = 0.25 }",
      "if (flag < 0) { f(a_dot_b) = 0.5 }",
      sep = "\n"
    )
    .e <- et(amt = 100, cmt = "a_dot_b") |> et(1)
    for (.flag in c(-1, 1)) {
      .x <- lapply(c(.m, rxPrune(.m)), function(.z) rxSolve(rxode2(.z), c(flag = .flag), .e)$a_dot_b)
      expect_equal(.x[[2]], .x[[1]], info = .flag)
    }
  })
})
