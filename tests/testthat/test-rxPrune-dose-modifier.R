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
})
