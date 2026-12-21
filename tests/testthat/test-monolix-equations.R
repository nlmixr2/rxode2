rxTest({
  # Equation-level checks of the double-absorption library.  The library
  # splits one dose line with "absorption(cmt = 1, ka = ka1, p = F1)" and
  # "absorption(cmt = 1, ka = ka2, ..., p = 1 - F1)": F1 of the dose goes
  # to the first route and 1 - F1 to the second, with no dose duplication.
  # Each case below compares the piped model against that closed form.

  .b <- function() readModelDb("PK_1cmt_des")()

  .one <- function(t, ka, f, kel) f * 100 * ka / (ka - kel) * (exp(-kel * t) - exp(-ka * t))
  .oneLag <- function(t, ka, f, kel, lag) {
    tt <- t - lag
    tt[tt < 0] <- 0
    f * 100 * ka / (ka - kel) * (exp(-kel * tt) - exp(-ka * tt))
  }
  .zero <- function(t, tk0, f, kel) {
    A <- f * 100
    R <- A / tk0
    ifelse(t <= tk0, R / kel * (1 - exp(-kel * t)), R / kel * (exp(-kel * (t - tk0)) - exp(-kel * t)))
  }

  test_that("oral1_oral1: F1 and 1-F1 of the dose reach the two first-order paths", {
    f1 <- 0.6
    ka1 <- 1.2
    ka2 <- 0.5
    kel <- 0.1
    v <- 10
    res <- .b() |> addSecondAbsorption(type = "first", delay = "none", f1 = f1)
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |> rxode2::et(seq(0, 24, by = 0.5))
    s <- as.data.frame(rxode2::rxSolve(
      res,
      e,
      params = c(
        lka = log(ka1),
        lka2 = log(ka2),
        lcl = log(kel * v),
        lvc = log(v),
        logitfDepot = logit(f1),
        propSd = 0.5
      )
    ))
    .ref <- .one(s$time, ka1, f1, kel) + .one(s$time, ka2, 1 - f1, kel)
    expect_equal(s$central, .ref, tolerance = 1e-4)
  })

  test_that("oral1_oral1 with a second lag: the second route starts Tlag later", {
    f1 <- 0.6
    ka1 <- 1.2
    ka2 <- 0.5
    kel <- 0.1
    v <- 10
    lag2 <- 2
    res <- .b() |> addSecondAbsorption(type = "first", delay = "lag", f1 = f1)
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |> rxode2::et(seq(0, 24, by = 0.5))
    s <- as.data.frame(rxode2::rxSolve(
      res,
      e,
      params = c(
        lka = log(ka1),
        lka2 = log(ka2),
        lcl = log(kel * v),
        lvc = log(v),
        llagDepot2 = log(lag2),
        logitfDepot = logit(f1),
        propSd = 0.5
      )
    ))
    .ref <- .one(s$time, ka1, f1, kel) + .oneLag(s$time, ka2, 1 - f1, kel, lag2)
    expect_equal(s$central, .ref, tolerance = 1e-4)
  })

  test_that("oral1_oral0: the first route is first-order, the second zero-order", {
    f1 <- 0.6
    ka1 <- 1.2
    tk0 <- 4
    kel <- 0.1
    v <- 10
    res <- .b() |> addSecondAbsorption(type = "zero", delay = "none", f1 = f1)
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |> rxode2::et(seq(0, 24, by = 0.5))
    s <- as.data.frame(rxode2::rxSolve(
      res,
      e,
      params = c(
        lka = log(ka1),
        lcl = log(kel * v),
        lvc = log(v),
        ltk0 = log(tk0),
        logitfDepot = logit(f1),
        propSd = 0.5
      )
    ))
    .ref <- .one(s$time, ka1, f1, kel) + .zero(s$time, tk0, 1 - f1, kel)
    expect_equal(s$central, .ref, tolerance = 1e-4)
  })

  test_that("oral1_oral1 with a transit delay: the second route is delayed by the chain", {
    f1 <- 0.6
    ka1 <- 1.2
    ka2 <- 0.5
    ktr <- 0.8
    n <- 2
    kel <- 0.1
    v <- 10
    res <- .b() |> addSecondAbsorption(type = "first", delay = "transit", n = n, f1 = f1)
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |> rxode2::et(seq(0, 24, by = 0.5))
    .params <- c(
      lka = log(ka1),
      lka2 = log(ka2),
      lcl = log(kel * v),
      lvc = log(v),
      lktrB = log(ktr),
      logitfDepot = logit(f1),
      propSd = 0.5
    )
    s <- as.data.frame(rxode2::rxSolve(res, e, params = .params))

    # the library's system written out: the second route is a chain of n
    # compartments at ktr that receives (1 - F1) of the dose at ka2
    .lib <- rxode2::rxode2(function() {
      ini({
        lka <- log(1.2); lka2 <- log(0.5); lcl <- log(0.1); lvc <- log(10)
        lktrB <- log(0.8); logitfDepot <- logit(0.6); propSd <- 0.5
      })
      model({
        ka <- exp(lka); ka2 <- exp(lka2); cl <- exp(lcl); vc <- exp(lvc)
        kel <- cl / vc; ktr <- exp(lktrB); f <- expit(logitfDepot, 0, 1)
        splitInfusionBolus(depot, depot, depot2)
        d/dt(depot) <- -ka * depot
        f(depot) <- f
        f(depot2) <- 1 - f
        d/dt(depot2) <- -ktr * depot2
        d/dt(chain1) <- ktr * depot2 - ktr * chain1
        d/dt(chain2) <- ktr * chain1 - ka2 * chain2
        d/dt(central) <- ka * depot - kel * central + ka2 * chain2
        Cc <- central / vc
        Cc ~ prop(propSd)
      })
    })
    .sLib <- as.data.frame(rxode2::rxSolve(.lib, e, params = .params))
    expect_equal(s$central, .sLib$central, tolerance = 1e-6)
  })

  test_that("oral0_oral1 seqAbs: the second route starts when the first ends", {
    f1 <- 0.6
    ka2 <- 0.5
    tk0 <- 4
    kel <- 0.1
    v <- 10
    # the library's sequential model: Tlag2 = Tk01, so the second route
    # starts after the zero-order process finished
    res <- suppressWarnings(addZeroOrderAbs(.b())) |>
      addSecondAbsorption(type = "first", delay = "lag", f1 = f1) |>
      convertAbsSequential()
    expect_equal(modelExtract(res, "lag(depot2)"), "lag(depot2) <- tk0")
    e <- rxode2::et(time = 0, amt = 100, cmt = "central") |> rxode2::et(seq(0, 24, by = 0.5))
    s <- as.data.frame(rxode2::rxSolve(
      res,
      e,
      params = c(
        lka2 = log(ka2),
        lcl = log(kel * v),
        lvc = log(v),
        ltk0 = log(tk0),
        logitfCentral = logit(f1),
        propSd = 0.5
      )
    ))
    # the zero-order route runs over tk0, then the first-order route starts
    .ref <- .zero(s$time, tk0, f1, kel) + .oneLag(s$time, ka2, 1 - f1, kel, tk0)
    expect_equal(s$central, .ref, tolerance = 1e-4)
  })

  test_that("oral1_oral1 seqDelay: the second delay is estimated above the first", {
    f1 <- 0.6
    ka1 <- 1.2
    ka2 <- 0.5
    kel <- 0.1
    v <- 10
    lag1 <- 1
    diff2 <- 2
    res <- .b() |>
      addLag(depot) |>
      addSecondAbsorption(type = "first", delay = "lag", f1 = f1) |>
      convertAbsForceLongerDelay()
    # the library writes Tlag2 = Tlag1 + diffTlag2
    expect_equal(modelExtract(res, "lag(depot2)"), "lag(depot2) <- lagDepot + diffTlag2")
    expect_true("diffTlag2" %in% res$iniDf$name)
    expect_false("llagDepot2" %in% res$iniDf$name)
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |> rxode2::et(seq(0, 24, by = 0.5))
    s <- as.data.frame(rxode2::rxSolve(
      res,
      e,
      params = c(
        lka = log(ka1),
        lka2 = log(ka2),
        lcl = log(kel * v),
        lvc = log(v),
        llagDepot = log(lag1),
        diffTlag2 = diff2,
        logitfDepot = logit(f1),
        propSd = 0.5
      )
    ))
    # the second route starts lag1 + diffTlag2 after the dose
    .ref <- .oneLag(s$time, ka1, f1, kel, lag1) + .oneLag(s$time, ka2, 1 - f1, kel, lag1 + diff2)
    expect_equal(s$central, .ref, tolerance = 1e-4)
  })

  test_that("oral0_oral1: the first route is zero-order, the second first-order", {
    f1 <- 0.6
    ka2 <- 0.5
    tk0 <- 4
    kel <- 0.1
    v <- 10
    res <- suppressWarnings(addZeroOrderAbs(.b())) |>
      addSecondAbsorption(type = "first", delay = "none", f1 = f1)
    e <- rxode2::et(time = 0, amt = 100, cmt = "central") |> rxode2::et(seq(0, 24, by = 0.5))
    s <- as.data.frame(rxode2::rxSolve(
      res,
      e,
      params = c(
        lka2 = log(ka2),
        lcl = log(kel * v),
        lvc = log(v),
        ltk0 = log(tk0),
        logitfCentral = logit(f1),
        propSd = 0.5
      )
    ))
    .ref <- .zero(s$time, tk0, f1, kel) + .one(s$time, ka2, 1 - f1, kel)
    expect_equal(s$central, .ref, tolerance = 1e-4)
  })
})
