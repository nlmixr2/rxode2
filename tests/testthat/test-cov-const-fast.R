rxTest({
  # A covariate with one value in every record of a subject is set without a
  # search; the result must be what the full read gives.
  .mod <- rxode2({
    d/dt(depot) <- -ka * depot
    d/dt(center) <- ka * depot - 0.1 * (WT / 70)^0.75 * (1 + 0.01 * AGE) * center
    cp <- center
  })
  .ev <- function(wt, age) {
    .t <- c(0.5, 1, 2, 4, 8, 12, 24)
    do.call(
      rbind,
      lapply(seq_along(wt), function(i) {
        rbind(
          data.frame(id = i, time = 0, evid = 1, amt = 100, cmt = "depot", WT = wt[i], AGE = age[i]),
          data.frame(id = i, time = .t, evid = 0, amt = 0, cmt = NA, WT = wt[i], AGE = age[i])
        )
      })
    )
  }

  for (.int in c("locf", "nocb", "linear", "midpoint")) {
    test_that(paste("constant covariates in the data equal subject covariates,", .int), {
      .d <- .ev(c(60, 75, 90), c(30, 40, 50))
      .a <- rxSolve(.mod, .d, params = c(ka = 1), covsInterpolation = .int, returnType = "data.frame")
      .b <- rxSolve(
        .mod,
        .d[, c("id", "time", "evid", "amt", "cmt")],
        params = c(ka = 1),
        iCov = data.frame(id = 1:3, WT = c(60, 75, 90), AGE = c(30, 40, 50)),
        covsInterpolation = .int,
        returnType = "data.frame"
      )
      expect_identical(.a$cp, .b$cp)
    })
  }

  test_that("a constant covariate beside a time-varying one", {
    .d <- .ev(c(60, 75), c(30, 40))
    .d$AGE <- .d$AGE + 0.5 * .d$time
    .a <- rxSolve(.mod, .d, params = c(ka = 1), covsInterpolation = "linear", returnType = "data.frame")
    .b <- rxSolve(
      .mod,
      .d[, c("id", "time", "evid", "amt", "cmt", "AGE")],
      params = c(ka = 1),
      iCov = data.frame(id = 1:2, WT = c(60, 75)),
      covsInterpolation = "linear",
      returnType = "data.frame"
    )
    expect_equal(.a$cp, .b$cp, tolerance = 1e-8)
  })

  test_that("a covariate with a missing value is not taken as constant", {
    .d <- .ev(60, 30)
    .d$AGE[4] <- NA_real_
    .d$AGE[6] <- 80
    .a <- rxSolve(.mod, .d, params = c(ka = 1), covsInterpolation = "locf", returnType = "data.frame")
    .d$AGE[c(4, 6)] <- 30
    .b <- rxSolve(.mod, .d, params = c(ka = 1), covsInterpolation = "locf", returnType = "data.frame")
    expect_false(identical(.a$cp, .b$cp))
  })

  test_that("interval search starts at the integrated interval, same values as before", {
    .d <- .ev(70, 30)
    .d$AGE <- 30 + 2 * .d$time
    .a <- rxSolve(.mod, .d, params = c(ka = 1), covsInterpolation = "linear", returnType = "data.frame")
    # one record per subject at a time between records: the search is not guided
    .e <- .d[.d$time %in% c(0, 24), ]
    .f <- rxSolve(.mod, .e, params = c(ka = 1), covsInterpolation = "linear", returnType = "data.frame")
    expect_equal(.a$cp[.a$time == 24], .f$cp[.f$time == 24], tolerance = 1e-6)
  })
  # A read set (_rxRd) is passed only when dydt skips a parameter; V is read
  # outside the ODE, so the repeated call takes the early return.
  .modRd <- rxode2({
    d/dt(depot) <- -ka * depot
    d/dt(center) <- ka * depot - 0.1 * (WT / 70)^0.75 * (1 + 0.01 * AGE) * center
    alag(depot) <- lagD
    cp <- center / V
  })

  test_that("the generated dydt passes a covariate read set", {
    expect_true(any(grepl("_rxRd", readLines(rxC(.modRd)), fixed = TRUE)))
  })

  for (.meth in c("liblsoda", "lsoda", "dop853")) {
    for (.int in c("locf", "nocb")) {
      test_that(paste("constant covariates with a read set,", .meth, .int), {
        .d <- .ev(c(60, 75, 90), c(30, 40, 50))
        .d <- .d[.d$evid == 0 | .d$time == 0, ]
        .d$ii <- ifelse(.d$evid == 1, 6, 0)
        .d$addl <- ifelse(.d$evid == 1, 2L, 0L)
        .p <- c(ka = 1, V = 10, lagD = 0.25)
        .a <- rxSolve(.modRd, .d, params = .p, method = .meth, covsInterpolation = .int, returnType = "data.frame")
        .b <- rxSolve(
          .modRd,
          .d[, c("id", "time", "evid", "amt", "cmt", "ii", "addl")],
          params = .p,
          iCov = data.frame(id = 1:3, WT = c(60, 75, 90), AGE = c(30, 40, 50)),
          method = .meth,
          covsInterpolation = .int,
          returnType = "data.frame"
        )
        expect_identical(.a$cp, .b$cp)
      })
    }
  }
})
