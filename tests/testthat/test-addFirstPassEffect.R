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
    expect_true("splitInfusionBolus(depot, depot, depotm)" %in% .lines)
  })
})
