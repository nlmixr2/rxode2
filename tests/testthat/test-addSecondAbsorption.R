rxTest({
  res0 <- readModelDb("PK_1cmt_des")

  test_that("addSecondAbsorption adds a first-order second path with an F1 split", {
    res <- res0 |> addSecondAbsorption(type = "first", delay = "none")

    # modelExtract() does not resolve the split directives (rxode2
    # #1374); assert on the lstExpr line and the mv/ui accessors
    .splitLines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    expect_true("splitInfusionBolus(depot, depot, depot2)" %in% .splitLines)
    expect_equal(unname(rxModelVars(res)$splitInfusionBolus), c(1L, 1L, 2L))
    expect_equal(as.character(res$splitInfusionBolus), "splitInfusionBolus(depot, depot, depot2)")
    expect_equal(modelExtract(res, "f(depot)"), "f(depot) <- fDepot")
    expect_equal(modelExtract(res, "f(depot2)"), "f(depot2) <- 1 - fDepot")
    expect_equal(modelExtract(res, "fDepot"), "fDepot <- expit(logitfDepot, 0, 1)")

    # one fraction drives both paths; the default is the library's 0.5
    expect_equal(sum(res$iniDf$name == "logitfDepot"), 1L)
    expect_equal(res$iniDf$est[res$iniDf$name == "logitfDepot"], logit(0.5))

    expect_null(res$meta$description)
  })

  test_that("addSecondAbsorption can use the library's parameter names", {
    res <- addSecondAbsorption(res0, type = "zero", libraryNames = TRUE)
    .lines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    # the library names the fraction F1 and the zero-order duration Tk01
    expect_true("F1 <- expit(logitF1, 0, 1)" %in% .lines)
    expect_true("f(depot) <- F1" %in% .lines)
    expect_true("f(central) <- 1 - F1" %in% .lines)
    expect_true("dur(central) <- Tk01" %in% .lines)
    expect_true("Tk01 <- exp(lTk01)" %in% .lines)
    expect_true("logitF1" %in% res$iniDf$name)
    expect_false("logitfDepot" %in% res$iniDf$name)

    # a first-order second path: F1 on the split, the parent's ka kept
    res <- addSecondAbsorption(res0, type = "first", libraryNames = TRUE)
    .lines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    expect_true("f(depot2) <- 1 - F1" %in% .lines)
    expect_true("d/dt(depot) <- -ka * depot" %in% .lines)
    expect_false(any(grepl("ka1", .lines, fixed = TRUE)))

    # a supplied duration name wins over the library's
    res <- addSecondAbsorption(res0, type = "zero", tk0 = "myDur", libraryNames = TRUE)
    expect_true("dur(central) <- myDur" %in% vapply(res$lstExpr, deparse1, character(1)))
    expect_true("logitF1" %in% res$iniDf$name)

    # the transit paths carry F1 into transit()'s bioavailability
    res <- addSecondAbsorption(
      res0,
      type = "first",
      delay = "transit",
      transitType = "analytic",
      libraryNames = TRUE
    )
    .lines <- vapply(res$lstExpr, deparse1, character(1))
    expect_true(any(grepl("transit(Mtt2 * Ktr2 - 1, Mtt2, 1 - F1)", .lines, fixed = TRUE)))
    res <- addSecondAbsorption(res0, type = "zero", delay = "transit", n = 2, libraryNames = TRUE)
    .lines <- vapply(res$lstExpr, deparse1, character(1))
    expect_true("dur(depot2) <- Tk01" %in% .lines)
    expect_true("f(depot2) <- 1 - F1" %in% .lines)

    # an existing Tk01 is not shadowed
    .tk <- addLogEstimates(res0, "Tk01")
    expect_error(
      addSecondAbsorption(.tk, type = "zero", libraryNames = TRUE),
      "'Tk01' is already in the model"
    )
  })

  test_that("addBioavailability f1 names the fraction and refuses a clash", {
    res <- addBioavailability(res0, depot, scale = "logit", f1 = "Fabs")
    expect_equal(modelExtract(res, "f(depot)"), "f(depot) <- Fabs")
    expect_true("logitFabs" %in% res$iniDf$name)
    # an existing variable is not shadowed
    expect_error(
      addBioavailability(res0, depot, scale = "logit", f1 = "ka"),
      "'ka' is already in the model"
    )
    expect_error(
      addBioavailability(addLogEstimates(res0, "logitQ"), depot, scale = "logit", f1 = "Q"),
      "'logitQ' is already in the model"
    )
    # the name only applies to the logit form
    expect_error(addBioavailability(res0, depot, f1 = "Fabs"), "logit")
  })

  test_that("addSecondAbsorption lag and transit delays", {
    res <- res0 |> addSecondAbsorption(type = "first", delay = "lag")

    expect_equal(modelExtract(res, "lag(depot2)"), "lag(depot2) <- lagDepot2")
    expect_true("llagDepot2" %in% res$iniDf$name)

    res <- res0 |> addSecondAbsorption(type = "first", delay = "transit", n = 3)

    expect_true("transitB3" %in% res$state)
    expect_true("lktrB" %in% res$iniDf$name)

    # transit count is required and validated
    expect_error(res0 |> addSecondAbsorption(delay = "transit"), regexp = "ntransit|n")
    expect_error(res0 |> addSecondAbsorption(delay = "transit", n = 0))
  })

  test_that("addSecondAbsorption zero-order second path is Monolix Tk02", {
    res <- res0 |> addSecondAbsorption(type = "zero", delay = "none")

    # Monolix's zero-order route is a modeled duration directly on the
    # central compartment with the first-order depot as the F1 path; no
    # second depot and no extra absorption rate are introduced
    expect_equal(modelExtract(res, "dur(central)"), "dur(central) <- tk0")
    expect_true("ltk0" %in% res$iniDf$name)
    expect_false("depot2" %in% res$state)
    expect_false("lka2" %in% res$iniDf$name)
    expect_equal(modelExtract(res, "f(depot)"), "f(depot) <- fDepot")
    expect_equal(modelExtract(res, "f(central)"), "f(central) <- 1 - fDepot")
    # the modeled-duration target must come first so the split promotes it
    expect_true(
      "splitInfusionBolus(depot, central, depot)" %in%
        vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    )

    # F1 of the dose is first-order via depot, 1-F1 is zero-order over
    # tk0 into central: compare with the closed form
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |>
      rxode2::et(c(1, 4, 8, 24, 48))
    s <- as.data.frame(rxode2::rxSolve(
      res,
      e,
      params = c(
        lka = log(1.2),
        lcl = log(0.1),
        lvc = log(10),
        ltk0 = log(4),
        logitfDepot = logit(0.7),
        propSd = 0.5
      )
    ))
    ka <- 1.2
    kel <- 0.01
    tk0 <- 4
    f1 <- 0.7
    cFirst <- function(t) 100 * f1 * ka / (ka - kel) * (exp(-kel * t) - exp(-ka * t))
    cZero <- function(t) {
      r <- 100 * (1 - f1) / tk0
      ifelse(t <= tk0, r / kel * (1 - exp(-kel * t)), r / kel * (exp(-kel * (t - tk0)) - exp(-kel * t)))
    }
    expect_equal(
      s$central[match(c(1, 4, 8, 24, 48), s$time)],
      cFirst(c(1, 4, 8, 24, 48)) + cZero(c(1, 4, 8, 24, 48)),
      tolerance = 1e-6
    )
  })

  test_that("addSecondAbsorption zero-order second path lag delays central dosing", {
    res <- res0 |> addSecondAbsorption(type = "zero", delay = "lag")
    expect_equal(modelExtract(res, "lag(central)"), "lag(central) <- lagCentral")
    expect_true("llagCentral" %in% res$iniDf$name)
    expect_equal(modelExtract(res, "dur(central)"), "dur(central) <- tk0")

    # the lag shifts only the zero-order (1-F1) share
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |>
      rxode2::et(c(1, 4, 8, 24, 48))
    s <- as.data.frame(rxode2::rxSolve(
      res,
      e,
      params = c(
        lka = log(1.2),
        lcl = log(0.1),
        lvc = log(10),
        ltk0 = log(4),
        llagCentral = log(2),
        logitfDepot = logit(0.7),
        propSd = 0.5
      )
    ))
    ka <- 1.2
    kel <- 0.01
    tk0 <- 4
    tlag <- 2
    f1 <- 0.7
    cFirst <- function(t) 100 * f1 * ka / (ka - kel) * (exp(-kel * t) - exp(-ka * t))
    cZero <- function(t) {
      r <- 100 * (1 - f1) / tk0
      tt <- pmax(t - tlag, 0)
      ifelse(tt <= tk0, r / kel * (1 - exp(-kel * tt)), r / kel * (exp(-kel * (tt - tk0)) - exp(-kel * tt)))
    }
    expect_equal(
      s$central[match(c(1, 4, 8, 24, 48), s$time)],
      cFirst(c(1, 4, 8, 24, 48)) + cZero(c(1, 4, 8, 24, 48)),
      tolerance = 1e-6
    )
  })

  test_that("addSecondAbsorption adds a zero-order second path to a zero-order first path", {
    res <- suppressWarnings(addZeroOrderAbs(res0)) |>
      addSecondAbsorption(type = "zero", delay = "lag")
    .lines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    # the second duration is on the input port depot2, delivered into central
    expect_true("infusionInto(depot2, central)" %in% .lines)
    expect_true("splitInfusionBolus(central, central, depot2)" %in% .lines)
    expect_equal(modelExtract(res, "dur(central)"), "dur(central) <- tk0")
    expect_equal(modelExtract(res, "dur(depot2)"), "dur(depot2) <- tk02")
    expect_equal(modelExtract(res, "f(central)"), "f(central) <- fCentral")
    expect_equal(modelExtract(res, "f(depot2)"), "f(depot2) <- 1 - fCentral")
    expect_equal(modelExtract(res, "lag(depot2)"), "lag(depot2) <- lagDepot2")
    expect_true(all(c("ltk0", "ltk02", "llagDepot2") %in% res$iniDf$name))

    # F1 of the dose infuses over tk0, 1-F1 over tk02 after the lag
    e <- rxode2::et(time = 0, amt = 100, cmt = "central") |>
      rxode2::et(c(1, 3, 4, 8, 24, 48))
    s <- as.data.frame(expect_no_warning(rxode2::rxSolve(
      res,
      e,
      params = c(
        lcl = log(0.1),
        lvc = log(10),
        ltk0 = log(4),
        ltk02 = log(6),
        llagDepot2 = log(2),
        logitfCentral = logit(0.7),
        propSd = 0.5
      )
    )))
    kel <- 0.01
    f1 <- 0.7
    cZero <- function(t, amt, dur, tlag = 0) {
      r <- amt / dur
      tt <- pmax(t - tlag, 0)
      ifelse(tt <= dur, r / kel * (1 - exp(-kel * tt)), r / kel * (exp(-kel * (tt - dur)) - exp(-kel * tt)))
    }
    .t <- c(1, 3, 4, 8, 24, 48)
    expect_equal(
      s$central[match(.t, s$time)],
      cZero(.t, 100 * f1, 4) + cZero(.t, 100 * (1 - f1), 6, 2),
      tolerance = 1e-6
    )
    expect_true(all(s$depot2 == 0))
    # a user-chosen second duration name is kept
    res2 <- suppressWarnings(addZeroOrderAbs(res0)) |>
      addSecondAbsorption(type = "zero", tk0 = "tkSecond")
    expect_equal(modelExtract(res2, "dur(depot2)"), "dur(depot2) <- tkSecond")
    # Monolix sequential oral0_oral0: the second path starts when the first ends
    res3 <- convertAbsSequential(res)
    expect_equal(modelExtract(res3, "lag(depot2)"), "lag(depot2) <- tk0")
    expect_false("llagDepot2" %in% res3$iniDf$name)
  })

  test_that("convertAbsForceLongerDelay ties a zero-order second path's central lag", {
    res <- res0 |>
      addLag(depot) |>
      addSecondAbsorption(type = "zero", delay = "lag") |>
      convertAbsForceLongerDelay()
    expect_equal(modelExtract(res, "lag(central)"), "lag(central) <- lagDepot + diffTlag2")
    expect_true("diffTlag2" %in% res$iniDf$name)
    expect_false("llagCentral" %in% res$iniDf$name)
  })

  test_that("addSecondAbsorption refuses unsupported zero-order routes", {
    # the central compartment must exist
    expect_error(
      res0 |> addSecondAbsorption(type = "zero", central = "nonexistent"),
      regexp = "nonexistent"
    )
    # a zero-order second path behind a transit chain is not built
    expect_error(
      suppressWarnings(addZeroOrderAbs(res0)) |>
        addSecondAbsorption(type = "zero", delay = "transit", n = 2),
      regexp = "transit-compartment delay"
    )
    # the analytic transit() input only delays a bolus
    expect_error(
      res0 |> addSecondAbsorption(type = "zero", delay = "transit", transitType = "analytic"),
      regexp = "transitType"
    )
    # a zero-order first path cannot pair with a zero-order transit second path
    expect_error(
      suppressWarnings(addZeroOrderAbs(res0)) |>
        addSecondAbsorption(type = "zero", delay = "transit", n = 2),
      regexp = "two zero-order absorption routes"
    )
    # a model without a depot has no first-order first path to pair with
    expect_error(
      readModelDb("PK_2cmt_no_depot") |> addSecondAbsorption(type = "zero"),
      regexp = "first-order or zero-order first path"
    )
    # dur(central) needs an ODE block, not linCmt()
    expect_error(
      readModelDb("PK_1cmt") |> addSecondAbsorption(type = "zero"),
      regexp = "ODE model"
    )
  })

  test_that("addSecondAbsorption zero-order second path behind a transit delay (#2374)", {
    res <- res0 |> addSecondAbsorption(type = "zero", delay = "transit", n = 3)
    .lines <- vapply(res$lstExpr, deparse1, character(1), USE.NAMES = FALSE)
    # depot2 takes the modeled-duration infusion, depot the bolus copy
    expect_true("splitInfusionBolus(depot, depot2, depot)" %in% .lines)
    expect_equal(modelExtract(res, "dur(depot2)"), "dur(depot2) <- tk0")
    expect_equal(modelExtract(res, "f(depot2)"), "f(depot2) <- 1 - fDepot")
    expect_true(all(c("depot2", paste0("transitB", 1:3)) %in% res$state))
    expect_true(all(c("ltk0", "lktrB") %in% res$iniDf$name))
    expect_false("lka2" %in% res$iniDf$name)
    expect_false(any(grepl("^dur\\(central\\)", .lines)))

    # same profile as the hand-written chain dosed with an explicit infusion
    e <- et(amt = 100, cmt = "depot") |> et(c(0.5, 1, 2, 4, 8, 12, 24, 48))
    s <- rxSolve(
      res,
      e,
      params = c(
        lka = log(1.2),
        lcl = log(0.1),
        lvc = log(10),
        ltk0 = log(4),
        lktrB = log(0.8),
        logitfDepot = logit(0.7),
        propSd = 0.5
      )
    )
    ref <- function() {
      model({
        ka <- 1.2
        kel <- 0.01
        ktrB <- 0.8
        d / dt(depot) <- -ka * depot
        d / dt(depot2) <- -ktrB * depot2
        d / dt(transitB1) <- ktrB * depot2 - ktrB * transitB1
        d / dt(transitB2) <- ktrB * transitB1 - ktrB * transitB2
        d / dt(transitB3) <- ktrB * transitB2 - ktrB * transitB3
        d / dt(central) <- ka * depot + ktrB * transitB3 - kel * central
      })
    }
    e2 <- et(amt = 70, cmt = "depot") |>
      et(amt = 30, dur = 4, cmt = "depot2") |>
      et(c(0.5, 1, 2, 4, 8, 12, 24, 48))
    s2 <- rxSolve(ref(), e2)
    expect_equal(s$central, s2$central, tolerance = 1e-6)

    # the chain reparameterizes by its mean transit time: ktrB = (3 + 1)/Mtt2
    res2 <- res |> convertTransitMtt(transit = "transitB", ktr = "ktrB", mtt = "Mtt2")
    expect_equal(modelExtract(res2, "ktrB"), "ktrB <- (3 + 1)/Mtt2")
    expect_false("lktrB" %in% res2$iniDf$name)
  })

  test_that("addZeroOrderAbs refuses to remove a depot that feeds a second path (#2374)", {
    for (.type in c("first", "zero")) {
      for (.delay in c("none", "transit")) {
        expect_error(
          res0 |>
            addSecondAbsorption(type = .type, delay = .delay, n = 2, tk0 = "tk02") |>
            addZeroOrderAbs(),
          regexp = "before addSecondAbsorption"
        )
      }
    }
  })

  test_that("addSecondAbsorption guards", {
    expect_error(
      res0 |> addSecondAbsorption() |> addSecondAbsorption(),
      regexp = "already present"
    )

    expect_error(res0 |> addSecondAbsorption(depot2 = "depot"))

    expect_error(addSecondAbsorption())
  })

  test_that("addSecondAbsorption works on a zero-order first path", {
    res <- suppressWarnings(res0 |> addZeroOrderAbs())
    res <- res |>
      addSecondAbsorption(type = "first", delay = "lag")

    # dose records live on central; the split fans out from there and
    # the F1 fraction is named for central
    .splitLines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    expect_true("splitInfusionBolus(central, central, depot2)" %in% .splitLines)
    expect_equal(as.character(res$splitInfusionBolus), "splitInfusionBolus(central, central, depot2)")
    expect_equal(modelExtract(res, "f(central)"), "f(central) <- fCentral")
    expect_true("logitfCentral" %in% res$iniDf$name)
  })

  test_that("convertAbsSequential ties the second lag to the first duration", {
    res <- suppressWarnings(res0 |> addZeroOrderAbs())
    res <- res |>
      addSecondAbsorption(type = "first", delay = "lag") |>
      convertAbsSequential()

    expect_equal(modelExtract(res, "lag(depot2)"), "lag(depot2) <- tk0")
    # the orphaned second lag parameter is dropped
    expect_false("llagDepot2" %in% res$iniDf$name)
    expect_true("ltk0" %in% res$iniDf$name)

    # first path must be zero-order
    expect_error(
      res0 |> addSecondAbsorption(type = "first", delay = "lag") |> convertAbsSequential(),
      regexp = "zero-order first path"
    )

    # a second path with no delay gets the Monolix sequential lag
    resNoLag <- suppressWarnings(addZeroOrderAbs(res0)) |>
      addSecondAbsorption(type = "first", delay = "none") |>
      convertAbsSequential()
    expect_equal(modelExtract(resNoLag, "lag(depot2)"), "lag(depot2) <- tk0")
    expect_false("llagDepot2" %in% resNoLag$iniDf$name)
  })

  test_that("convertAbsSequential adds the first lag to the second delay", {
    res <- suppressWarnings(addZeroOrderAbs(res0)) |>
      addLag(central) |>
      addSecondAbsorption(type = "first", delay = "lag") |>
      convertAbsSequential()

    # Monolix: Tlag2 = Tlag1 + Tk01
    expect_equal(modelExtract(res, "lag(depot2)"), "lag(depot2) <- lagCentral + tk0")
    expect_false("llagDepot2" %in% res$iniDf$name)
    expect_true("llagCentral" %in% res$iniDf$name)
  })

  test_that("convertAbsSequential reparameterizes a transit second delay by Mtt2", {
    base <- function() {
      suppressWarnings(addZeroOrderAbs(res0)) |>
        addSecondAbsorption(type = "first", delay = "transit", n = 3)
    }
    res <- base() |> convertAbsSequential()
    # Monolix: Mtt2 = Tk01 + diffMtt2, estimated as diffMtt2
    expect_equal(modelExtract(res, "Mtt2"), "Mtt2 <- tk0 + diffMtt2")
    expect_true("diffMtt2" %in% res$iniDf$name)
    expect_false("lMtt2" %in% res$iniDf$name)
    expect_false("lktrB" %in% res$iniDf$name)
    expect_equal(modelExtract(res, "ktrB"), "ktrB <- (3 + 1)/Mtt2")

    resLag <- base() |> addLag(central) |> convertAbsSequential()
    # Monolix: Mtt2 = Tlag1 + Tk01 + diffMtt2
    expect_equal(modelExtract(resLag, "Mtt2"), "Mtt2 <- lagCentral + tk0 + diffMtt2")
  })

  test_that("convertAbsSequential leaves the transit model unchanged at matched values", {
    base <- function() {
      suppressWarnings(addZeroOrderAbs(res0)) |>
        addSecondAbsorption(type = "first", delay = "transit", n = 3)
    }
    .tk0 <- 4
    .mtt2 <- 6
    .common <- c(
      lka2 = log(1.2),
      lcl = log(0.1),
      lvc = log(10),
      logitfCentral = logit(0.7),
      propSd = 0.5
    )
    e <- rxode2::et(time = 0, amt = 100, cmt = "central") |>
      rxode2::et(c(1, 4, 8, 24, 48))
    .before <- base()
    .sBefore <- as.data.frame(rxode2::rxSolve(
      .before,
      e,
      params = c(.common, ltk0 = log(.tk0), lktrB = log((3 + 1) / .mtt2))
    ))
    .after <- .before |> convertAbsSequential()
    .sAfter <- as.data.frame(rxode2::rxSolve(
      .after,
      e,
      params = c(.common, ltk0 = log(.tk0), diffMtt2 = .mtt2 - .tk0)
    ))
    expect_equal(.sAfter$central, .sBefore$central, tolerance = 1e-6)
  })

  test_that("convertAbsForceLongerDelay estimates the lag increment", {
    res <- res0 |>
      addLag(depot) |>
      addSecondAbsorption(type = "first", delay = "lag") |>
      convertAbsForceLongerDelay()

    expect_equal(modelExtract(res, "lag(depot2)"), "lag(depot2) <- lagDepot + diffTlag2")
    expect_true("diffTlag2" %in% res$iniDf$name)
    # the replaced second lag parameter is dropped
    expect_false("llagDepot2" %in% res$iniDf$name)

    # both paths need lags
    expect_error(
      res0 |> addSecondAbsorption(type = "first", delay = "none") |> convertAbsForceLongerDelay(),
      regexp = "both absorption paths"
    )
  })

  test_that("addSecondAbsorption analytic second transit matches the ODE chain", {
    .n <- 3
    .ktr <- 0.8
    .ka <- 1.2
    .ka2 <- 0.9
    .kel <- 0.01
    .v <- 10
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |>
      rxode2::et(c(1, 2, 4, 8, 24, 48))
    .ode <- res0 |> addSecondAbsorption(type = "first", delay = "transit", n = .n)
    .sOde <- as.data.frame(rxode2::rxSolve(
      .ode,
      e,
      params = c(
        lka = log(.ka),
        lka2 = log(.ka2),
        lcl = log(.kel * .v),
        lvc = log(.v),
        lktrB = log(.ktr),
        logitfDepot = logit(0.7),
        propSd = 0.5
      )
    ))
    .ana <- res0 |> addSecondAbsorption(type = "first", delay = "transit", transitType = "analytic")
    .lines <- vapply(.ana$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    expect_true(any(grepl("transit(Mtt2 * Ktr2 - 1, Mtt2, 1 - fDepot)", .lines, fixed = TRUE)))
    expect_true("transitDose(depot2)" %in% .lines)
    expect_false(any(grepl("^transitB[0-9]+$", .ana$state)))
    expect_false(any(grepl("^f\\(depot2\\) <-", .lines)))
    .sAna <- as.data.frame(rxode2::rxSolve(
      .ana,
      e,
      params = c(
        lka = log(.ka),
        lka2 = log(.ka2),
        lcl = log(.kel * .v),
        lvc = log(.v),
        lMtt2 = log(.n / .ktr),
        lKtr2 = log(.ktr),
        logitfDepot = logit(0.7),
        propSd = 0.5
      )
    ))
    expect_equal(.sAna$central, .sOde$central, tolerance = 1e-4)
  })

  test_that("addSecondAbsorption moves an analytic first path's fraction into transit()", {
    .common <- c(
      lka = log(1.2),
      lka2 = log(0.9),
      lcl = log(0.1),
      lvc = log(10),
      logitfDepot = logit(0.6),
      propSd = 0.5
    )
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |>
      rxode2::et(c(1, 2, 4, 8, 24, 48))
    .ode <- res0 |>
      addTransit(3) |>
      addSecondAbsorption(type = "first", delay = "none", f1 = 0.6)
    .sOde <- as.data.frame(rxode2::rxSolve(
      .ode,
      e,
      params = c(.common, lktr = log(0.8))
    ))
    .ana <- res0 |>
      addTransitAnalytic() |>
      addSecondAbsorption(type = "first", delay = "none", f1 = 0.6)
    .lines <- vapply(.ana$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    expect_true(any(grepl("transit(Mtt * Ktr - 1, Mtt, fDepot)", .lines, fixed = TRUE)))
    expect_false(any(grepl("^f\\(depot\\) <-", .lines)))
    .sAna <- as.data.frame(rxode2::rxSolve(
      .ana,
      e,
      params = c(.common, lMtt = log(3 / 0.8), lKtr = log(0.8))
    ))
    expect_equal(.sAna$central, .sOde$central, tolerance = 1e-4)
  })

  test_that("both absorption paths can use the analytic transit", {
    .common <- c(
      lka = log(1.2),
      lka2 = log(0.9),
      lcl = log(0.1),
      lvc = log(10),
      logitfDepot = logit(0.6),
      propSd = 0.5
    )
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |>
      rxode2::et(c(1, 2, 4, 8, 24, 48))
    .ode <- res0 |>
      addTransit(3) |>
      addSecondAbsorption(type = "first", delay = "transit", n = 2)
    .sOde <- as.data.frame(rxode2::rxSolve(
      .ode,
      e,
      params = c(.common, lktr = log(0.8), lktrB = log(0.5))
    ))
    .ana <- res0 |>
      addTransitAnalytic() |>
      addSecondAbsorption(type = "first", delay = "transit", transitType = "analytic")
    .lines <- vapply(.ana$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    expect_true(any(grepl("transit(Mtt2 * Ktr2 - 1, Mtt2, 1 - fDepot)", .lines, fixed = TRUE)))
    expect_equal(sum(grepl("^transitDose\\(", .lines)), 2L)
    expect_false(any(grepl("^f\\(depot", .lines)))
    .sAna <- as.data.frame(rxode2::rxSolve(
      .ana,
      e,
      params = c(.common, lMtt = log(3 / 0.8), lKtr = log(0.8), lMtt2 = log(2 / 0.5), lKtr2 = log(0.5))
    ))
    expect_equal(.sAna$central, .sOde$central, tolerance = 1e-4)
  })

  test_that("convertAbsSequential reparameterizes an analytic second transit by Mtt2", {
    res <- suppressWarnings(addZeroOrderAbs(res0)) |>
      addSecondAbsorption(type = "first", delay = "transit", transitType = "analytic") |>
      convertAbsSequential()
    expect_equal(modelExtract(res, "Mtt2"), "Mtt2 <- tk0 + diffMtt2")
    expect_true("diffMtt2" %in% res$iniDf$name)
    expect_false("lMtt2" %in% res$iniDf$name)
  })

  test_that("convertAbsForceLongerDelay handles an analytic second transit", {
    res <- res0 |>
      addLag(depot) |>
      addSecondAbsorption(type = "first", delay = "transit", transitType = "analytic") |>
      convertAbsForceLongerDelay()
    expect_equal(modelExtract(res, "Mtt2"), "Mtt2 <- lagDepot + diffMtt2")
    expect_true("diffMtt2" %in% res$iniDf$name)
    expect_false("lMtt2" %in% res$iniDf$name)
  })

  test_that("convertAbsForceLongerDelay detects an analytic transit first path", {
    .ana <- function() res0 |> addTransitAnalytic()
    .tt <- .ana() |>
      addSecondAbsorption(type = "first", delay = "transit", transitType = "analytic") |>
      convertAbsForceLongerDelay()
    expect_equal(modelExtract(.tt, "Mtt2"), "Mtt2 <- Mtt + diffMtt2")
    expect_true("diffMtt2" %in% .tt$iniDf$name)
    expect_false("lMtt2" %in% .tt$iniDf$name)

    .tl <- .ana() |>
      addSecondAbsorption(type = "first", delay = "lag") |>
      convertAbsForceLongerDelay()
    expect_equal(modelExtract(.tl, "lag(depot2)"), "lag(depot2) <- Mtt + diffTlag2")
    expect_true("diffTlag2" %in% .tl$iniDf$name)
    expect_false("llagDepot2" %in% .tl$iniDf$name)
  })

  test_that("convertAbsForceLongerDelay ties a transit second delay to the first delay", {
    # lag first, transit second
    res <- res0 |>
      addLag(depot) |>
      addSecondAbsorption(type = "first", delay = "transit", n = 2) |>
      convertAbsForceLongerDelay()
    expect_equal(modelExtract(res, "Mtt2"), "Mtt2 <- lagDepot + diffMtt2")
    expect_true("diffMtt2" %in% res$iniDf$name)
    expect_false("lMtt2" %in% res$iniDf$name)
    expect_false("lktrB" %in% res$iniDf$name)
    expect_equal(modelExtract(res, "ktrB"), "ktrB <- (2 + 1)/Mtt2")

    # transit first, transit second
    resTT <- res0 |>
      addTransit(3) |>
      addSecondAbsorption(type = "first", delay = "transit", n = 2) |>
      convertAbsForceLongerDelay()
    expect_equal(modelExtract(resTT, "Mtt2"), "Mtt2 <- Mtt + diffMtt2")
    expect_equal(modelExtract(resTT, "Mtt"), "Mtt <- exp(lMtt)")
    expect_equal(modelExtract(resTT, "ktr"), "ktr <- (3 + 1)/Mtt")

    # transit first, lag second
    resTL <- res0 |>
      addTransit(3) |>
      addSecondAbsorption(type = "first", delay = "lag") |>
      convertAbsForceLongerDelay()
    expect_equal(modelExtract(resTL, "lag(depot2)"), "lag(depot2) <- Mtt + diffTlag2")
    expect_false("llagDepot2" %in% resTL$iniDf$name)
    expect_true("diffTlag2" %in% resTL$iniDf$name)
  })

  test_that("convertAbsForceLongerDelay keeps the transit model at matched values", {
    .base <- function() {
      res0 |>
        addTransit(3) |>
        addSecondAbsorption(type = "first", delay = "transit", n = 2)
    }
    .mtt <- 5
    .mtt2 <- 9
    .common <- c(
      lka2 = log(1.2),
      lcl = log(0.1),
      lvc = log(10),
      logitfDepot = logit(0.7),
      propSd = 0.5
    )
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |>
      rxode2::et(c(1, 4, 8, 24, 48))
    .before <- .base()
    .sBefore <- as.data.frame(rxode2::rxSolve(
      .before,
      e,
      params = c(.common, lka = log(1.2), lktr = log((3 + 1) / .mtt), lktrB = log((2 + 1) / .mtt2))
    ))
    .after <- .before |> convertAbsForceLongerDelay()
    .sAfter <- as.data.frame(rxode2::rxSolve(
      .after,
      e,
      params = c(.common, lka = log(1.2), lMtt = log(.mtt), diffMtt2 = .mtt2 - .mtt)
    ))
    expect_equal(.sAfter$central, .sBefore$central, tolerance = 1e-6)
  })

  test_that("double absorption solves like the simultaneous first-order seed", {
    # piping: one dose row on depot fans out to depot + depot2 with
    # F1/(1-F1); seed: two explicit dose rows with the same fractions.
    # By superposition, dosing each piped path separately and summing
    # must equal the seed solved with both explicit rows at matched
    # parameters (ka=ka1=ka2=1.2, lag 9 on depot2, F1 0.7).
    piped <- res0 |>
      addSecondAbsorption(type = "first", delay = "lag", f1 = 0.7)
    pPipe <- c(
      lka = log(1.2),
      lka2 = log(1.2),
      lcl = log(0.1),
      lvc = log(10),
      logitfDepot = logit(0.7),
      llagDepot2 = log(9),
      propSd = 0.5
    )
    # A dose on depot fires the split -- fDepot of it stays in depot and the
    # rest reaches depot2 after the lag -- so the piped model dosed at depot
    # alone must equal the seed dosed at both of its depots. A dose placed
    # directly on depot2 bypasses the split and must equal the seed dosed at
    # depot2 alone. (Before rxode2 issue 1381 was fixed on 2026-09-21 the split
    # statement was dropped from the simulated model, and this test summed the
    # two paths instead.)
    eA <- rxode2::et(time = 0, amt = 100, cmt = "depot") |>
      rxode2::et(seq(0, 48, by = 0.5))
    eB <- rxode2::et(time = 0, amt = 100, cmt = "depot2") |>
      rxode2::et(seq(0, 48, by = 0.5))
    sA <- as.data.frame(rxode2::rxSolve(piped, eA, params = pPipe, addDosing = TRUE))
    sB <- as.data.frame(rxode2::rxSolve(piped, eB, params = pPipe, addDosing = TRUE))

    ref <- rxode2(readModelDb("PK_double_sim_11"))
    eRef <- rxode2::et(time = 0, amt = 100, cmt = "depot1") |>
      rxode2::et(time = 0, amt = 100, cmt = "depot2") |>
      rxode2::et(seq(0, 48, by = 0.5))
    pRef <- c(
      lka1 = log(1.2),
      lka2 = log(1.2),
      lcl = log(0.1),
      lvc = log(10),
      lgfdepot1 = logit(0.7),
      ltlag = log(9),
      propSd = 0.5
    )
    sRef <- as.data.frame(rxode2::rxSolve(ref, eRef, addDosing = TRUE, params = pRef))
    eRefB <- rxode2::et(time = 0, amt = 100, cmt = "depot2") |>
      rxode2::et(seq(0, 48, by = 0.5))
    sRefB <- as.data.frame(rxode2::rxSolve(ref, eRefB, addDosing = TRUE, params = pRef))

    dA <- sA[sA$evid == 0 & sA$time %in% c(12, 24, 48), c("time", "central")]
    dB <- sB[sB$evid == 0 & sB$time %in% c(12, 24, 48), c("time", "central")]
    dR <- sRef[sRef$evid == 0 & sRef$time %in% c(12, 24, 48), c("time", "central")]
    dRB <- sRefB[sRefB$evid == 0 & sRefB$time %in% c(12, 24, 48), c("time", "central")]
    expect_equal(dA$time, dR$time)
    expect_equal(dA$central, dR$central, tolerance = 1e-6)
    expect_equal(dB$central, dRB$central, tolerance = 1e-6)
  })

  test_that("addSecondAbsorption resolves compartment names in all NSE forms", {
    # unquoted names resolve to their spelling
    expect_no_error(res0 |> addSecondAbsorption(depot2 = my_depot))

    # quoted and variable forms work as well
    expect_no_error(res0 |> addSecondAbsorption(depot2 = "dq"))

    .v <- "dv"
    expect_no_error(res0 |> addSecondAbsorption(depot2 = .v))

    # a second call with a DIFFERENT depot2 name still refuses: the
    # split directive means a second path is already present
    expect_error(
      res0 |> addSecondAbsorption(depot2 = "d2", delay = "lag") |> addSecondAbsorption(depot2 = "d3", delay = "lag"),
      regexp = "already present"
    )
  })

  test_that("convertAbsSequential refuses a non-zero-order first path", {
    # central carries a modeled duration for an IV infusion, but the
    # depot is still first-order -- the lag must NOT tie to it
    expect_error(
      res0 |> addDur(central) |> addSecondAbsorption(delay = "lag") |> convertAbsSequential(),
      regexp = "zero-order first path"
    )
  })

  test_that("convertAbsForceLongerDelay reads a custom first lag variable", {
    mkT <- function() {
      ini({
      lka <- log(1)
      lcl <- log(0.1)
      lvc <- log(10)
      propSd <- 0.5
      ltlag1 <- log(9)
    })
      model({
      ka <- exp(lka)
      cl <- exp(lcl)
      vc <- exp(lvc)
      kel <- cl / vc
      tlag1 <- exp(ltlag1)
      d/dt(depot) <- -ka * depot
      lag(depot) <- tlag1
      d/dt(central) <- ka * depot - kel * central
      Cc <- central / vc
      Cc ~ prop(propSd)
    })
    }

    res <- rxode2(mkT) |>
      addSecondAbsorption(type = "first", delay = "lag") |>
      convertAbsForceLongerDelay()

    # the increment builds on the CUSTOM first lag variable, not lagDepot
    expect_equal(modelExtract(res, "lag(depot2)"), "lag(depot2) <- tlag1 + diffTlag2")
    expect_true("diffTlag2" %in% res$iniDf$name)
  })

  test_that("convertAbsForceLongerDelay refuses a model with one absorption path", {
    # a lone zero-order path's lag(central) is not a second delay
    expect_error(
      suppressWarnings(addZeroOrderAbs(res0)) |> addLag(central) |> convertAbsForceLongerDelay(),
      regexp = "both absorption paths"
    )
    expect_error(
      res0 |> addLag(depot) |> addLag(central) |> convertAbsForceLongerDelay(),
      regexp = "both absorption paths"
    )
  })

  test_that("convertAbsSequential drops a custom-named second lag", {
    res <- suppressWarnings(addZeroOrderAbs(res0)) |>
      addSecondAbsorption(type = "first", delay = "lag")
    res <- rxRename(res, tlag2 = lagDepot2, ltlag2 = llagDepot2) |>
      convertAbsSequential()
    expect_equal(modelExtract(res, "lag(depot2)"), "lag(depot2) <- tk0")
    expect_false("ltlag2" %in% res$iniDf$name)
    expect_false(any(grepl("tlag2", vapply(res$lstExpr, deparse1, character(1)))))
  })

  test_that("convertAbsForceLongerDelay keeps a lag shared by both paths", {
    res <- res0 |>
      addLag(depot) |>
      addSecondAbsorption(type = "first", delay = "lag")
    res <- rxode2::model(res, lag(depot2) <- lagDepot)
    res <- suppressMessages(rxode2::ini(res, -llagDepot2))
    res <- convertAbsForceLongerDelay(res)
    expect_equal(modelExtract(res, "lag(depot2)"), "lag(depot2) <- lagDepot + diffTlag2")
    expect_true("llagDepot" %in% res$iniDf$name)
  })

  test_that("addSecondAbsorption transit on a transit first path keeps both chains", {
    # the second chain uses its own letter-tagged prefix (transitB1..N,
    # ktrB), so the first path's transit1..N chain is left untouched
    res <- suppressWarnings(
      res0 |> addTransit(2) |> addSecondAbsorption(delay = "transit", n = 2)
    )

    expect_true(all(c("transit1", "transit2", "transitB1", "transitB2") %in% res$state))
    expect_true("lktrB" %in% res$iniDf$name)
    expect_equal(
      modelExtract(res, "d/dt(central)"),
      "d/dt(central) <- ka * transit2 - kel * central + ka2 * transitB2"
    )

    # mass is conserved: with elimination off, the two paths together
    # hold the full dose (F1 and 1-F1) at the end of the run
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |>
      rxode2::et(seq(0, 400, by = 10))
    s <- as.data.frame(rxode2::rxSolve(
      res,
      e,
      params = c(
        lka = log(1.2),
        lcl = log(1e-9),
        lvc = log(10),
        lka2 = log(1.5),
        lktr = log(2),
        lktrB = log(3),
        logitfDepot = logit(0.7),
        propSd = 0.5
      ),
      addDosing = TRUE
    ))
    last <- s[s$time == max(s$time), ]
    cmts <- intersect(c("depot", "transit1", "transit2", "depot2", "transitB1", "transitB2", "central"), names(last))
    expect_equal(sum(last[, cmts]), 100, tolerance = 1e-3)
  })

  test_that("removeTransit leaves the second transit chain alone", {
    # the first chain's numbered compartments are removed; transitB1..N
    # is a different chain and must survive untouched
    res <- suppressWarnings(
      res0 |> addTransit(2) |> addSecondAbsorption(delay = "transit", n = 2) |> removeTransit()
    )

    expect_false(any(c("transit1", "transit2") %in% res$state))
    expect_true(all(c("transitB1", "transitB2") %in% res$state))
    expect_true("ktrB" %in% rxModelVars(res)$params || "lktrB" %in% res$iniDf$name)
  })
})
