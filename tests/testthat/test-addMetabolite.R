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

  test_that("addMetabolite rate form adds a free transfer to the parent loss", {
    res <- addMetabolite(res0, transform = "rate")
    .lines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    expect_true(any(grepl("d/dt(central) <- ka * depot - kel * central - kpm * central", .lines, fixed = TRUE)))
    expect_true(any(grepl("d/dt(metab) <- kpm * central - (clm/vmc) * metab", .lines, fixed = TRUE)))
    expect_true(all(c("lkpm", "lclm", "lvmc") %in% res$iniDf$name))
    expect_false(any(grepl("fm|logitfm", .lines)))
    expect_false(any(grepl("kmp", .lines)))
  })

  test_that("addMetabolite reversible rate adds the back-transfer", {
    res <- addMetabolite(res0, transform = "rate", reversible = TRUE)
    .lines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    expect_true(any(grepl("- kpm * central + kmp * metab", .lines, fixed = TRUE)))
    expect_true(any(grepl("- kmp * metab", .lines, fixed = TRUE)))
    expect_true("lkmp" %in% res$iniDf$name)
    expect_error(res0 |> addMetabolite(reversible = TRUE), regexp = "transform = \"rate\"")
  })

  test_that("the rate form conserves mass when the parent is not eliminated", {
    res <- addMetabolite(res0, transform = "rate", reversible = TRUE)
    e <- rxode2::et(amt = 100, cmt = "depot") |> rxode2::et(seq(0, 48, by = 0.5))
    s <- as.data.frame(rxode2::rxSolve(
      res,
      e,
      params = c(
        lka = log(1.2),
        lcl = log(1e-12),
        lvc = log(10),
        lclm = log(1e-12),
        lvmc = log(5),
        lkpm = log(0.2),
        lkmp = log(0.1),
        propSd = 0.5
      )
    ))
    expect_equal(s$depot + s$central + s$metab, rep(100, nrow(s)), tolerance = 1e-8)
  })

  test_that("the rate form moves Kpm out of the parent and into the metabolite", {
    res <- addMetabolite(res0, transform = "rate")
    kpm <- 0.2
    kel <- 0.1
    e <- rxode2::et(amt = 100, cmt = "depot") |> rxode2::et(seq(0, 48, by = 0.01))
    sRate <- as.data.frame(rxode2::rxSolve(
      res,
      e,
      params = c(
        lka = log(1.2),
        lcl = log(kel * 10),
        lvc = log(10),
        lclm = log(1e-12),
        lvmc = log(1),
        lkpm = log(kpm),
        propSd = 0.5
      )
    ))
    # the parent loses kel + kpm in total: the same central profile as a
    # plain model whose elimination is kel + kpm
    sPlain <- as.data.frame(rxode2::rxSolve(
      rxode2::rxode2(res0),
      e,
      params = c(lka = log(1.2), lcl = log((kel + kpm) * 10), lvc = log(10), propSd = 0.5)
    ))
    expect_equal(sRate$central, sPlain$central, tolerance = 1e-6)
    # with a negligible metabolite clearance the metabolite holds kpm times
    # the AUC of the parent central amount
    .auc <- cumsum(c(0, diff(sRate$time) * (head(sRate$central, -1) + tail(sRate$central, -1)) / 2))
    .i <- match(48, sRate$time)
    expect_equal(sRate$metab[.i], kpm * .auc[.i], tolerance = 1e-3)
  })

  test_that("removeMetabolite removes a rate-form metabolite's transfers", {
    .plain <- rxode2::rxode2(res0)
    .restored <- res0 |>
      addMetabolite(transform = "rate", reversible = TRUE) |>
      removeMetabolite(kpm = "kpm", kmp = "kmp")
    expect_equal(
      vapply(.restored$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE),
      vapply(.plain$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    )
    expect_false(any(c("lkpm", "lkmp", "lclm") %in% .restored$iniDf$name))
  })

  test_that("removeMetabolite only removes what the named metabolite owns", {
    .two <- res0 |>
      addMetabolite(transform = "rate") |>
      addMetabolite(metab = "m2", clm = "clm2", vm = "vm2", fm = "fm2", concentration = "Cm2")
    .rm <- removeMetabolite(.two, metab = "m2", clm = "clm2", vm = "vm2", fm = "fm2", concentration = "Cm2")
    .lines <- vapply(.rm$lstExpr, deparse1, character(1), USE.NAMES = FALSE)
    expect_true(any(grepl("- kpm * central", .lines, fixed = TRUE)))
    expect_true("lkpm" %in% .rm$iniDf$name)
    expect_false(any(grepl("m2|fm2", .lines)))
    # the rate form's kpm is not the default name: removal refuses rather
    # than leaving the parent transfer behind
    expect_error(
      res0 |> addMetabolite(transform = "rate", kpm = "kt") |> removeMetabolite(),
      "pass the fm or kpm"
    )
    expect_error(
      res0 |> addMetabolite(transform = "rate", reversible = TRUE, kmp = "kpm"),
      "must differ"
    )
  })

  test_that("removeMetabolite works when the parent is not named central", {
    m <- function() {
      ini({
        lka <- 0.45
        lcl <- 1
        lvc <- 3.45
        propSd <- 0.5
      })
      model({
        ka <- exp(lka)
        cl <- exp(lcl)
        vc <- exp(lvc)
        kel <- cl / vc
        d/dt(depot) <- -ka * depot
        d/dt(center) <- ka * depot - kel * center
        cp <- center / vc
        cp ~ prop(propSd)
      })
    }
    .plain <- vapply(rxode2::rxode2(m)$lstExpr, deparse1, character(1), USE.NAMES = FALSE)
    .rm <- removeMetabolite(addMetabolite(m, central = "center"))
    expect_equal(vapply(.rm$lstExpr, deparse1, character(1), USE.NAMES = FALSE), .plain)
    .rm <- m |>
      addMetabolite(central = "center", transform = "rate") |>
      removeMetabolite(central = "center")
    expect_equal(vapply(.rm$lstExpr, deparse1, character(1), USE.NAMES = FALSE), .plain)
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

  test_that("addMetabolite adds a peripheral metabolite compartment", {
    res <- addMetabolite(res0, nperipheral = 1)
    .lines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    # the library's system: ddt_A1m = ... - (km + k12m)*A1m + k21m*A2m
    expect_true(any(grepl(
      "d/dt(metab) <- fm * (cl/vc) * central - (clm/vmc) * metab - k12m * metab + k21m * metabPeripheral1",
      .lines,
      fixed = TRUE
    )))
    expect_true(any(grepl(
      "d/dt(metabPeripheral1) <- k12m * metab - k21m * metabPeripheral1",
      .lines,
      fixed = TRUE
    )))
    expect_true("metabPeripheral1" %in% res$state)
    expect_true(all(c("lk12m", "lk21m") %in% res$iniDf$name))
  })

  test_that("the metabolite with a peripheral compartment matches the library system", {
    fm <- 0.6
    kel <- 0.1
    v <- 10
    vm <- 5
    k12m <- 0.3
    k21m <- 0.15
    clm <- 0.05
    res <- addMetabolite(res0, nperipheral = 1)
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |> rxode2::et(seq(0, 48, by = 0.5))
    .params <- c(
      lka = log(1.2),
      lcl = log(kel * v),
      lvc = log(v),
      lclm = log(clm),
      lvmc = log(vm),
      lk12m = log(k12m),
      lk21m = log(k21m),
      logitfm = logit(fm)
    )
    s <- as.data.frame(rxode2::rxSolve(res, e, params = .params))
    .lib <- rxode2::rxode2(function() {
      ini({
        lka <- log(1.2); lcl <- log(1); lvc <- log(10); lclm <- log(0.05); lvmc <- log(5)
        lk12m <- log(0.3); lk21m <- log(0.15); logitfm <- logit(0.6)
      })
      model({
        ka <- exp(lka); cl <- exp(lcl); vc <- exp(lvc); kel <- cl / vc
        clm <- exp(lclm); vm <- exp(lvmc); k12m <- exp(lk12m); k21m <- exp(lk21m)
        f <- expit(logitfm, 0, 1)
        d/dt(depot) <- -ka * depot
        d/dt(central) <- ka * depot - kel * central
        d/dt(metab) <- f * kel * central - (clm/vm) * metab - k12m * metab + k21m * metabP
        d/dt(metabP) <- k12m * metab - k21m * metabP
      })
    })
    .sLib <- as.data.frame(rxode2::rxSolve(.lib, e, params = .params))
    expect_equal(s$metab, .sLib$metab, tolerance = 1e-8)
    expect_equal(s$metabPeripheral1, .sLib$metabP, tolerance = 1e-8)
  })

  test_that("addMetabolite can use Michaelis-Menten elimination", {
    res <- addMetabolite(res0, elimination = "mm")
    .lines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    expect_true(any(grepl("vmm * (metab/vmc)", .lines, fixed = TRUE)))
    expect_true(all(c("lvmm", "lkmm") %in% res$iniDf$name))

    vmm <- 0.1
    kmm <- 2
    vm <- 5
    fm <- 0.6
    kel <- 0.1
    v <- 10
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |> rxode2::et(seq(0, 48, by = 0.5))
    .params <- c(
      lka = log(1.2),
      lcl = log(kel * v),
      lvc = log(v),
      lvmm = log(vmm),
      lkmm = log(kmm),
      lvmc = log(vm),
      logitfm = logit(fm)
    )
    s <- as.data.frame(rxode2::rxSolve(res, e, params = .params))
    .lib <- rxode2::rxode2(function() {
      ini({
        lka <- log(1.2); lcl <- log(1); lvc <- log(10); lvmm <- log(0.1); lkmm <- log(2)
        lvmc <- log(5); logitfm <- logit(0.6)
      })
      model({
        ka <- exp(lka); cl <- exp(lcl); vc <- exp(lvc); kel <- cl / vc
        vmm <- exp(lvmm); kmm <- exp(lkmm); vm <- exp(lvmc)
        f <- expit(logitfm, 0, 1)
        d/dt(depot) <- -ka * depot
        d/dt(central) <- ka * depot - kel * central
        d/dt(metab) <- f * kel * central - (vmm * (metab/vm))/(kmm + (metab/vm)) * vm
      })
    })
    .sLib <- as.data.frame(rxode2::rxSolve(.lib, e, params = .params))
    expect_equal(s$metab, .sLib$metab, tolerance = 1e-8)
  })

  test_that("removeMetabolite removes a peripheral metabolite and its parameters", {
    .plain <- rxode2::rxode2(res0)
    .restored <- res0 |> addMetabolite(nperipheral = 1) |> removeMetabolite()
    expect_equal(
      vapply(.restored$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE),
      vapply(.plain$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    )
    expect_false("metabPeripheral1" %in% .restored$state)
    expect_false(any(c("lk12m", "lk21m") %in% .restored$iniDf$name))
  })

  test_that("removeMetabolite removes the Michaelis-Menten parameters", {
    .restored <- res0 |> addMetabolite(elimination = "mm") |> removeMetabolite()
    expect_false(any(c("lvmm", "lkmm") %in% .restored$iniDf$name))
    expect_false(any(grepl("vmm|kmm", vapply(.restored$lstExpr, deparse1, character(1)))))
  })

  test_that("a second peripheral metabolite has its own exchange rates", {
    res <- addMetabolite(res0, nperipheral = 2)
    .lines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    expect_true(any(grepl(
      paste0(
        "d/dt(metab) <- fm * (cl/vc) * central - (clm/vmc) * metab - ",
        "k12m * metab + k21m * metabPeripheral1 - k13m * metab + k31m * metabPeripheral2"
      ),
      .lines,
      fixed = TRUE
    )))
    expect_true(any(grepl(
      "d/dt(metabPeripheral2) <- k13m * metab - k31m * metabPeripheral2",
      .lines,
      fixed = TRUE
    )))
    expect_true(all(c("metabPeripheral1", "metabPeripheral2") %in% res$state))
    expect_true(all(c("lk12m", "lk21m", "lk13m", "lk31m") %in% res$iniDf$name))
    # the two peripherals are distinct: with different rates their amounts differ
    e <- rxode2::et(time = 0, amt = 100, cmt = "depot") |> rxode2::et(seq(0, 48, by = 4))
    s <- as.data.frame(rxode2::rxSolve(
      res,
      e,
      params = c(
        lka = log(1.2),
        lcl = log(1),
        lvc = log(10),
        lclm = log(0.05),
        lvmc = log(5),
        lk12m = log(0.3),
        lk21m = log(0.15),
        lk13m = log(0.03),
        lk31m = log(0.01),
        logitfm = logit(0.6)
      )
    ))
    expect_false(isTRUE(all.equal(s$metabPeripheral1, s$metabPeripheral2)))
    .restored <- res |> removeMetabolite()
    expect_false(any(c("metabPeripheral1", "metabPeripheral2") %in% .restored$state))
    expect_false(any(c("lk12m", "lk21m", "lk13m", "lk31m") %in% .restored$iniDf$name))
  })

  test_that("Michaelis-Menten elimination does not add a metabolite clearance", {
    res <- addMetabolite(res0, elimination = "mm")
    .lines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    expect_false("lclm" %in% res$iniDf$name)
    expect_false(any(grepl("clm", .lines)))
  })

  test_that("the peripheral and Michaelis-Menten options reach the rate form", {
    res <- addMetabolite(res0, transform = "rate", nperipheral = 1, elimination = "mm")
    .lines <- vapply(res$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    expect_true(any(grepl("d/dt(central) <- ka * depot - kel * central - kpm * central", .lines, fixed = TRUE)))
    .metabOde <- .lines[grepl("d/dt(metab) <-", .lines, fixed = TRUE)]
    expect_true(any(grepl("kpm * central", .metabOde, fixed = TRUE)))
    expect_true(any(grepl("vmm", .metabOde) & grepl("kmm", .metabOde)))
    expect_false(any(grepl("clm", .metabOde)))
    expect_true(any(grepl(
      "d/dt(metabPeripheral1) <- k12m * metab - k21m * metabPeripheral1",
      .lines,
      fixed = TRUE
    )))
    expect_true(all(c("lvmm", "lkmm", "lk12m", "lk21m") %in% res$iniDf$name))
    expect_false("lclm" %in% res$iniDf$name)
    .restored <- res |> removeMetabolite()
    expect_equal(
      vapply(.restored$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE),
      vapply(rxode2::rxode2(res0)$lstExpr, function(l) deparse1(l), character(1), USE.NAMES = FALSE)
    )
    expect_false(any(c("lvmm", "lkmm", "lk12m", "lk21m", "lkpm") %in% .restored$iniDf$name))
  })

  test_that("the metabolite peripherals follow the metabolite name", {
    res <- addMetabolite(res0, metab = "m1", concentration = "Cm1", nperipheral = 1)
    expect_true("m1Peripheral1" %in% res$state)
    .restored <- res |> removeMetabolite(metab = "m1", concentration = "Cm1")
    expect_false("m1Peripheral1" %in% .restored$state)
    expect_false(any(c("lk12m", "lk21m") %in% .restored$iniDf$name))
  })

  test_that("removeMetabolite leaves an unrelated compartment alone", {
    .withOther <- res0 |>
      addMetabolite() |>
      addMetabolite(
        metab = "other",
        concentration = "Cother",
        clm = "clo",
        vm = "vo",
        fm = "fo",
        nperipheral = 1
      )
    .restored <- .withOther |> removeMetabolite()
    # the other metabolite and its peripheral are untouched
    expect_true(all(c("other", "otherPeripheral1") %in% .restored$state))
    expect_true(all(c("lk12m", "lk21m") %in% .restored$iniDf$name))
    expect_false("metab" %in% .restored$state)
  })

  test_that("addMetabolite guards", {
    expect_error(res0 |> addMetabolite(metab = "central"), regexp = "already exists")
    expect_error(res0 |> addMetabolite(nperipheral = 3), regexp = "nperipheral")
    expect_error(res0 |> addMetabolite(nperipheral = 1.5), regexp = "nperipheral")
    expect_error(res0 |> addMetabolite(nperipheral = 2, k13m = "k12m"), regexp = "must differ")
    # a parent variable named k12m only clashes when a peripheral is added
    .k12m <- res0 |> rxode2::model(k12m <- 1, append = TRUE)
    expect_error(.k12m |> addMetabolite(), regexp = NA)
    expect_error(.k12m |> addMetabolite(nperipheral = 1), regexp = "already in the model")
    expect_error(res0 |> addMetabolite(parameterization = "kel", kel = "nokel"), regexp = "needs")
    expect_error(res0 |> addMetabolite() |> addMetabolite(), regexp = "already exists")
  })
})
