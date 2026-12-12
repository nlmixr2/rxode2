rxTest({
  res0 <- readModelDb("PK_1cmt_des")

  test_that("addMetabolite builds the parent-to-metabolite ODE", {
    res <- addMetabolite(res0)
    .lines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)

    expect_true("fm <- expit(logitfm, 0, 1)" %in% .lines)
    expect_true(any(grepl(
      "d/dt(metab) <- fm * (cl/vc) * central - (clm/vmc) * metab",
      .lines,
      fixed = TRUE
    )))
    expect_true(any(grepl("Cm <- metab/vmc", .lines, fixed = TRUE)))
    expect_true("metab" %in% res$state)
    expect_true(all(c("lclm", "lvmc", "logitfm") %in% res$iniDf$name))
    # the logit fraction starts at 0.5
    expect_equal(res$iniDf$est[res$iniDf$name == "logitfm"], 0)
  })

  test_that("addMetabolite can read a kel elimination", {
    res <- addMetabolite(res0, parameterization = "kel")
    .lines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    expect_true(any(grepl(
      "d/dt(metab) <- fm * kel * central - (clm/vmc) * metab",
      .lines,
      fixed = TRUE
    )))
  })

  test_that("addMetabolite apportions the eliminated parent by fm", {
    res <- addMetabolite(res0)
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |>
      rxode2::et(c(100, 300))
    # metabolite elimination is negligible, so the metabolite holds the
    # fm share of everything the parent lost
    s <- as.data.frame(rxode2::rxSolve(
      res,
      e,
      params = c(
        lka = log(1.2),
        lcl = log(1),
        lvc = log(10),
        lclm = log(1e-8),
        lvmc = log(1),
        logitfm = logit(0.6),
        propSd = 0.5
      )
    ))
    .lost <- 100 - s$depot - s$central
    expect_equal(s$metab, 0.6 * .lost, tolerance = 1e-5)

    for (.f in c(0.3, 0.9)) {
      .sf <- as.data.frame(rxode2::rxSolve(
        res,
        e,
        params = c(
          lka = log(1.2),
          lcl = log(1),
          lvc = log(10),
          lclm = log(1e-8),
          lvmc = log(1),
          logitfm = logit(.f),
          propSd = 0.5
        )
      ))
      expect_equal(.sf$metab, .f * (100 - .sf$depot - .sf$central), tolerance = 1e-5)
    }
  })

  test_that("addMetabolite apportions the elimination of a two-compartment parent", {
    res2 <- addMetabolite(readModelDb("PK_2cmt_des")())
    .lines <- vapply(res2$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    expect_true(any(grepl("d/dt(metab) <- fm * (cl/vc) * central", .lines, fixed = TRUE)))
    # the peripheral compartment is not an elimination route: the flux
    # stays on the central compartment
    expect_false(any(grepl("d/dt(metab) <- .*peripheral1", .lines)))

    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |>
      rxode2::et(c(1, 4, 24, 96))
    s <- as.data.frame(rxode2::rxSolve(
      res2,
      e,
      params = c(
        lka = log(1.2),
        lcl = log(1),
        lvc = log(10),
        lvp = log(20),
        lq = log(2),
        lclm = log(1e-8),
        lvmc = log(1),
        logitfm = logit(0.6),
        propSd = 0.5
      )
    ))
    .lost <- 100 - s$depot - s$central - s$peripheral1
    expect_equal(s$metab, 0.6 * .lost, tolerance = 1e-4)
  })

  test_that("removeMetabolite restores the parent model", {
    .plain <- rxode2::rxode2(res0)
    .restored <- res0 |> addMetabolite() |> removeMetabolite()
    expect_equal(
      vapply(.restored$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE),
      vapply(.plain$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    )
    expect_equal(.restored$iniDf$name, .plain$iniDf$name)
    expect_false("metab" %in% .restored$state)
    expect_error(.restored |> removeMetabolite(), regexp = "no metabolite compartment")
  })

  test_that("removeMetabolite drops metabolite property lines and dotted names", {
    .plain <- rxode2::rxode2(res0)
    .withProps <- res0 |>
      addMetabolite(metab = "met.a", fm = "f.m", concentration = "C.m") |>
      model(met.a(0) <- 0, append = TRUE) |>
      model(f(met.a) <- 1, append = TRUE)
    .restored <- .withProps |>
      removeMetabolite(metab = "met.a", fm = "f.m", concentration = "C.m")
    expect_equal(
      vapply(.restored$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE),
      vapply(.plain$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    )
    expect_equal(.restored$iniDf$name, .plain$iniDf$name)
  })

  test_that("addMetabolite guards", {
    expect_error(res0 |> addMetabolite(metab = "central"), regexp = "already exists")
    expect_error(res0 |> addMetabolite(parameterization = "kel", kel = "nokel"), regexp = "needs")
    expect_error(res0 |> addMetabolite() |> addMetabolite(), regexp = "already exists")
  })
})
