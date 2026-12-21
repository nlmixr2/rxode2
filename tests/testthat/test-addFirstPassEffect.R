rxTest({
  res0 <- readModelDb("PK_1cmt_des")

  test_that("addFirstPassEffect splits the dose between parent and metabolite", {
    res <- addFirstPassEffect(res0)
    .lines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)

    # the dose is recorded on the parent's depot and split from there
    expect_true("splitInfusionBolus(depot, depot, depotm)" %in% .lines)
    expect_true("f(depot) <- fd" %in% .lines)
    expect_true("f(depotm) <- 1 - fd" %in% .lines)
    expect_true("fd <- expit(logitfd, 0, 1)" %in% .lines)
    # the metabolite has its own depot and central compartment
    expect_true(all(c("depotm", "metabCentral") %in% res$state))
    # the parent's compartments keep their numbers (CMT = 1, 2)
    expect_equal(res$state[1:2], c("depot", "central"))
    expect_equal(addFirstPassEffect(res0, absorption = "zero")$state[1:2], c("depot", "central"))
    expect_equal(addFirstPassEffect(res0, apportionment = FALSE)$state[1:2], c("depot", "central"))
    expect_true(any(grepl("d/dt(metabCentral) <- kam * depotm", .lines, fixed = TRUE)))
    expect_true(all(c("lkam", "lclm", "lvmc", "logitfd") %in% res$iniDf$name))
    # the logit fraction starts at 0.5
    expect_equal(res$iniDf$est[res$iniDf$name == "logitfd"], 0)
  })

  test_that("addFirstPassEffect sends fd to the parent and 1-fd to the metabolite", {
    fd <- 0.6
    ka <- 1.2
    kam <- 0.5
    kel <- 0.1
    kelm <- 0.05
    v <- 10
    vm <- 5
    res <- addFirstPassEffect(res0)
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |> rxode2::et(seq(0, 48, by = 0.5))
    s <- as.data.frame(rxode2::rxSolve(
      res,
      e,
      params = c(
        lka = log(ka),
        lkam = log(kam),
        lcl = log(kel * v),
        lvc = log(v),
        lclm = log(kelm * vm),
        lvmc = log(vm),
        logitfd = logit(fd),
        propSd = 0.5
      )
    ))
    t <- s$time
    .refPar <- fd * 100 * ka / (ka - kel) * (exp(-kel * t) - exp(-ka * t))
    .refMet <- (1 - fd) * 100 * kam / (kam - kelm) * (exp(-kelm * t) - exp(-kam * t))
    expect_equal(s$central, .refPar, tolerance = 1e-4)
    expect_equal(s$metabCentral, .refMet, tolerance = 1e-4)
    # the split neither creates nor loses drug: each depot follows the
    # one-route closed form with its own share of the dose
    # the depots only drain into their central compartment
    .refDepot <- fd * 100 * exp(-ka * t)
    .refMetDepot <- (1 - fd) * 100 * exp(-kam * t)
    expect_equal(s$depot, .refDepot, tolerance = 1e-4)
    expect_equal(s$depotm, .refMetDepot, tolerance = 1e-4)
  })

  test_that("addFirstPassEffect zero-order route gives the metabolite tk0m", {
    fd <- 0.6
    ka <- 1.2
    tk0m <- 3
    kel <- 0.1
    kelm <- 0.05
    v <- 10
    vm <- 5
    res <- addFirstPassEffect(res0, absorption = "zero")
    .lines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    # the modeled-duration target comes first so the split promotes it
    expect_true("splitInfusionBolus(depot, metabCentral, depot)" %in% .lines)
    expect_true("dur(metabCentral) <- tk0m" %in% .lines)
    expect_true("f(depot) <- fd" %in% .lines)
    expect_true("f(metabCentral) <- 1 - fd" %in% .lines)

    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |> rxode2::et(seq(0, 48, by = 0.5))
    s <- as.data.frame(rxode2::rxSolve(
      res,
      e,
      params = c(
        lka = log(ka),
        lcl = log(kel * v),
        lvc = log(v),
        lclm = log(kelm * vm),
        lvmc = log(vm),
        ltk0m = log(tk0m),
        logitfd = logit(fd),
        propSd = 0.5
      )
    ))
    t <- s$time
    .refPar <- fd * 100 * ka / (ka - kel) * (exp(-kel * t) - exp(-ka * t))
    .r <- (1 - fd) * 100 / tk0m
    .refMet <- ifelse(
      t <= tk0m,
      .r / kelm * (1 - exp(-kelm * t)),
      .r / kelm * (exp(-kelm * (t - tk0m)) - exp(-kelm * t))
    )
    expect_equal(s$central, .refPar, tolerance = 1e-4)
    expect_equal(s$metabCentral, .refMet, tolerance = 1e-4)
  })

  test_that("addFirstPassEffect can leave the split to the absorption rates", {
    res <- addFirstPassEffect(res0, apportionment = FALSE)
    .lines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    expect_false(any(grepl("^f\\(depot", .lines)))
    expect_false("logitfd" %in% res$iniDf$name)
    expect_false(any(grepl("^split", .lines)))
    expect_false("depotm" %in% res$state)

    ka <- 1.2
    kam <- 0.5
    kel <- 0.1
    kelm <- 0.05
    v <- 10
    vm <- 5
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |> rxode2::et(seq(0, 48, by = 0.5))
    s <- as.data.frame(rxode2::rxSolve(
      res,
      e,
      params = c(
        lka = log(ka),
        lkam = log(kam),
        lcl = log(kel * v),
        lvc = log(v),
        lclm = log(kelm * vm),
        lvmc = log(vm),
        propSd = 0.5
      )
    ))
    t <- s$time
    .k <- ka + kam
    # the dose is conserved: the depot drains into both compartments
    expect_equal(s$depot, 100 * exp(-.k * t), tolerance = 1e-4)
    expect_equal(s$central, 100 * ka / (.k - kel) * (exp(-kel * t) - exp(-.k * t)), tolerance = 1e-4)
    expect_equal(
      s$metabCentral,
      100 * kam / (.k - kelm) * (exp(-kelm * t) - exp(-.k * t)),
      tolerance = 1e-4
    )
  })

  test_that("addFirstPassEffect extends an existing metabolite compartment", {
    res1 <- addMetabolite(res0, metab = "metabCentral")
    res <- addFirstPassEffect(res1)
    .lines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    .ddt <- .lines[startsWith(.lines, "d/dt(metabCentral)")]
    expect_length(.ddt, 1L)
    expect_true(grepl("kam * depotm", .ddt, fixed = TRUE))
    # the formation from the parent is kept
    expect_true(grepl("central", sub("^d/dt\\(metabCentral\\)", "", .ddt)))
    expect_equal(sum(res$iniDf$name == "lclm"), 1L)
    expect_no_error(rxode2::rxode2(res))
  })

  test_that("addFirstPassEffect adds the absorbed input to an existing metabolite", {
    # linear model: the metabolite is the parent-formed part (fd of the
    # parent-only model, whose parent gets the whole dose) plus the
    # absorbed part
    fd <- 0.6
    ka <- 1.2
    kam <- 0.5
    tk0m <- 3
    kel <- 0.1
    kelm <- 0.05
    v <- 10
    vm <- 5
    .p <- c(
      lka = log(ka),
      lcl = log(kel * v),
      lvc = log(v),
      lclm = log(kelm * vm),
      lvmc = log(vm),
      logitfm = 0,
      propSd = 0.5
    )
    res1 <- addMetabolite(res0, metab = "metabCentral")
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |> rxode2::et(seq(0.5, 48, by = 0.5))
    s0 <- as.data.frame(rxode2::rxSolve(res1, e, params = .p))
    t <- s0$time

    s <- as.data.frame(rxode2::rxSolve(
      addFirstPassEffect(res1),
      e,
      params = c(.p, lkam = log(kam), logitfd = logit(fd))
    ))
    .abs <- (1 - fd) * 100 * kam / (kam - kelm) * (exp(-kelm * t) - exp(-kam * t))
    expect_equal(s$metabCentral, fd * s0$metabCentral + .abs, tolerance = 1e-4)

    .r <- (1 - fd) * 100 / tk0m
    .abs <- ifelse(
      t <= tk0m,
      .r / kelm * (1 - exp(-kelm * t)),
      .r / kelm * (exp(-kelm * (t - tk0m)) - exp(-kelm * t))
    )
    s <- as.data.frame(rxode2::rxSolve(
      addFirstPassEffect(res1, absorption = "zero"),
      e,
      params = c(.p, ltk0m = log(tk0m), logitfd = logit(fd))
    ))
    expect_equal(s$metabCentral, fd * s0$metabCentral + .abs, tolerance = 1e-4)

    # without apportionment the parent gets ka / (ka + kam) of the dose
    .k <- ka + kam
    s <- as.data.frame(rxode2::rxSolve(
      addFirstPassEffect(res1, apportionment = FALSE),
      e,
      params = c(.p, lkam = log(kam))
    ))
    # y' = c * exp(-a * t) - kelm * y, y(0) = 0
    .resp <- function(c, a) c * (exp(-a * t) - exp(-kelm * t)) / (kelm - a)
    .a <- 100 * ka / (.k - kel)
    fm <- 0.5
    .form <- .resp(fm * kel * .a, kel) - .resp(fm * kel * .a, .k)
    .abs <- .resp(100 * kam, .k)
    expect_equal(s$central, .a * (exp(-kel * t) - exp(-.k * t)), tolerance = 1e-4)
    expect_equal(s$metabCentral, .form + .abs, tolerance = 1e-4)
  })

  test_that("addFirstPassEffect refuses unsupported combinations", {
    .dur <- addMetabolite(res0, metab = "metabCentral") |>
      model(dur(metabCentral) <- 2, append = TRUE)
    expect_error(addFirstPassEffect(.dur, absorption = "zero"), "dur\\(\\) or rate\\(\\)")
    expect_error(addFirstPassEffect(res0, absorption = "zero", apportionment = FALSE), "apportionment")
    expect_error(addFirstPassEffect(addFirstPassEffect(res0)), "split directive")
    expect_error(addFirstPassEffect(res0, kam = "ka"))
    expect_error(addFirstPassEffect(res0, absorption = "zero", tk0m = "ka"))
    expect_error(
      addFirstPassEffect(addBioavailability(res0, "depot")),
      "bioavailability already present"
    )
  })

  test_that("addFirstPassEffect moves the parent fraction into an analytic transit input", {
    res <- addFirstPassEffect(addTransitAnalytic(res0))
    .lines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    expect_false("f(depot) <- fd" %in% .lines)
    expect_true("f(depotm) <- 1 - fd" %in% .lines)
    .wTransit <- which(grepl("transit(", .lines, fixed = TRUE) & grepl("fd", .lines, fixed = TRUE))
    expect_length(.wTransit, 1L)
    # fd is defined before the depot equation reads it
    expect_lt(which(.lines == "fd <- expit(logitfd, 0, 1)"), .wTransit)

    # the parent gets fd of the dose: a linear model, so its central
    # amount is fd times that of the transit model alone
    fd <- 0.6
    .ref <- addTransitAnalytic(res0)
    .fpe <- res |> ini(logitfd = logit(0.6))
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |> rxode2::et(seq(0.5, 48, by = 0.5))
    s0 <- as.data.frame(rxode2::rxSolve(.ref, e))
    s1 <- as.data.frame(rxode2::rxSolve(.fpe, e))
    expect_equal(s1$central, fd * s0$central, tolerance = 1e-4)
    # the metabolite's copy is an ordinary dose scaled by 1 - fd
    .kam <- exp(.fpe$iniDf$est[.fpe$iniDf$name == "lkam"])
    expect_equal(s1$depotm, (1 - fd) * 100 * exp(-.kam * s1$time), tolerance = 1e-4)
  })
})
