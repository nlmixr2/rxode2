rxTest({
  # _update_par_ptr() keeps a time-varying covariate's value per record
  # interval (src/approx.cpp, rxCovCacheOpen()); a solve with it must be
  # identical to one that searches and interpolates on every call.
  withr::local_options(rxode2.useLinCmt = FALSE)
  .cacheOn <- function(on) .Call(`_rxode2_rxCovCacheOn_`, on)

  .expectCacheIdentical <- function(solve, label = "") {
    .prev <- .cacheOn(FALSE)
    on.exit(.cacheOn(.prev), add = TRUE)
    .off <- as.data.frame(solve())
    .cacheOn(TRUE)
    .on <- as.data.frame(solve())
    expect_identical(.on, .off, label = label)
  }

  .mod <- function() {
    ini({
      ka <- 1.2
      cl <- 3.5
      v <- 25
    })
    model({
      d / dt(depot) <- -ka * depot
      d / dt(center) <- ka * depot - (cl * wt / v) * center
      cp <- center / v
    })
  }

  .d <- data.frame(
    id = rep(1:2, each = 8),
    time = rep(c(0, 1, 2, 4, 6, 8, 12, 24), 2),
    evid = rep(c(1, rep(0, 7)), 2),
    amt = rep(c(100, rep(0, 7)), 2),
    cmt = "depot",
    wt = c(1, 1.5, NA, 2, NA, 0.5, 3, 3, 2, 2.5, 1, NA, 4, 0.7, NA, 1.1)
  )

  test_that("the covariate interval cache matches the uncached read", {
    for (.interp in c("linear", "locf", "nocb", "midpoint")) {
      for (.method in c("liblsoda", "dop853", "rk4s")) {
        .expectCacheIdentical(
          function() rxSolve(.mod, .d, method = .method, cores = 2, covsInterpolation = .interp),
          label = paste(.interp, .method)
        )
      }
    }
  })

  test_that("the covariate interval cache matches with addl repeats and a lag", {
    .da <- data.frame(
      id = 1,
      time = c(0, 1, 2, 5, 7, 9, 14, 30),
      evid = c(1, 0, 0, 0, 0, 0, 0, 0),
      amt = c(100, 0, 0, 0, 0, 0, 0, 0),
      ii = c(6, 0, 0, 0, 0, 0, 0, 0),
      addl = c(3, 0, 0, 0, 0, 0, 0, 0),
      cmt = "depot",
      wt = c(1, 2, NA, 0.5, 3, NA, 1.5, 2)
    )
    .lag <- function() {
      ini({
        ka <- 1.2
        cl <- 3.5
        v <- 25
      })
      model({
        d / dt(depot) <- -ka * depot
        alag(depot) <- 0.5 * wt
        d / dt(center) <- ka * depot - (cl * wt / v) * center
        cp <- center / v
      })
    }
    for (.interp in c("linear", "locf", "nocb")) {
      for (.keep in c(TRUE, FALSE)) {
        .expectCacheIdentical(
          function() rxSolve(.mod, .da, covsInterpolation = .interp, addlKeepsCov = .keep),
          label = paste("addl", .interp, .keep)
        )
        .expectCacheIdentical(
          function() rxSolve(.lag, .da, covsInterpolation = .interp, addlKeepsCov = .keep),
          label = paste("alag", .interp, .keep)
        )
      }
    }
  })

  test_that("the covariate interval cache matches past 32 covariates and with pushed doses", {
    .nc <- 34
    .cv <- paste0("c", seq_len(.nc))
    .many <- rxode2(paste0(
      "d/dt(center) = -(cl/v)*center*(",
      paste(.cv, collapse = "+"),
      ")/",
      .nc,
      "\ncl = 3.5\nv = 25\n",
      "if (t < 1e-8) {\n  evid_(2, 1, 100, 1, 10, 12, 2, 0)\n}"
    ))
    .dm <- data.frame(id = 1, time = c(0, 1, 2, 4, 8, 12, 24, 36), evid = 0, amt = 0)
    .dm$evid[1] <- 1
    .dm$amt[1] <- 100
    for (.k in seq_len(.nc)) {
      .dm[[.cv[.k]]] <- 1 + ((seq_len(8) * .k) %% 5) / 5
    }
    for (.interp in c("linear", "locf")) {
      .expectCacheIdentical(
        function() rxSolve(.many, .dm, covsInterpolation = .interp),
        label = paste("many", .interp)
      )
    }
  })
})
