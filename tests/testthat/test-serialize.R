rxTest({
  withr::with_tempdir({
    mod <- rxode2({
      d/dt(depot) = -ka * depot
      d/dt(centr) = ka * depot - cl / v * centr
      cp = centr / v
    })

    theta <- c(ka = 1.5, cl = 10, v = 50)

    ev <- et(amt = 100, ii = 24, addl = 2) |>
      et(seq(0, 72, by = 6))

    # Solve normally (reference)
    set.seed(42)
    ref <- rxSolve(mod, theta, ev, serializeFile = NULL)

    # Solve with serialization -- saves state before integration
    stateFile <- tempfile(fileext = ".rxbin")
    set.seed(42)
    ser <- rxSolve(mod, theta, ev, serializeFile = stateFile)

    test_that("rxSolve with serializeFile produces file", {
      expect_equal(ser, stateFile)
    })

    test_that("serialization file is created", {
      expect_true(file.exists(stateFile))
      expect_gt(file.size(stateFile), 0)
    })

    test_that("If file exists, rxSolve throws error with too many arguments", {
      expect_error(rxSolve(mod, theta, ev, serializeFile = stateFile))
    })

    test_that("rxIsSerializeFile detects magic bytes", {
      expect_true(.rxIsSerializeFile(stateFile))
      expect_false(.rxIsSerializeFile(tempfile())) # non-existent -> FALSE
    })

    mod2 <- rxode2({
      d/dt(centr) = cl / v * centr
      cp = centr / v
    })

    test_that("solve from wrong model throws error", {
      expect_error(rxSolve(mod2, stateFile))
    })

    test_that("serialized solve rejects explicit serializeFile override", {
      expect_error(rxSolve(mod, stateFile, serializeFile = tempfile(fileext = ".rxbin")))
    })

    # fmt: skip
    modFn <- function() {
      d/dt(depot) = -ka * depot
      d/dt(centr) = ka * depot - cl / v * centr
      cp = centr / v
    }

    test_that("serialized ui replay rejects a useLinCmt override (#1389)", {
      .ui <- suppressMessages(rxode2(function() {
        ini({
          ka <- 1.5
          cl <- 10
          v <- 50
        })
        model({
          d/dt(depot) <- -ka * depot
          d/dt(centr) <- ka * depot - cl / v * centr
          cp <- centr / v
        })
      }))
      expect_error(rxSolve(.ui, stateFile, useLinCmt = TRUE), "disallowed inputs")
    })

    test_that("serialized function-dispatch replay rejects iCov/keep overrides", {
      expect_error(
        rxSolve(modFn, stateFile, iCov = data.frame(id = 1:4, WT = c(70, 70, 80, 80))),
        "disallowed inputs"
      )
      expect_error(
        rxSolve(modFn, stateFile, keep = "grp"),
        "disallowed inputs"
      )
    })

    # Solve from file -- dispatch via rxSolve(mod, stateFile)
    set.seed(42)
    fromFile <- rxSolve(mod, stateFile)

    test_that("rxSolve(mod, stateFile) produces identical output", {
      expect_equal(ref$cp, fromFile$cp, tolerance = 1e-10)
    })

    test_that("serialized solve has same dimensions", {
      expect_equal(nrow(ref), nrow(fromFile))
      expect_equal(ncol(ref), ncol(fromFile))
    })

    groupedEv <- eventTable()
    groupedEv$add.dosing(dose = 100, nbr.doses = 2, dosing.interval = 24)
    groupedEv$add.sampling(seq(0, 48, by = 12))
    groupedEv <- et(groupedEv, id = 1:3)

    groupedRef <- rxSolve(mod, theta, groupedEv)
    groupedStateFile <- tempfile(fileext = ".rxbin")
    rxSolve(mod, theta, groupedEv, serializeFile = groupedStateFile)
    groupedBundle <- .rxReadStateBundle(groupedStateFile)
    groupedFromFile <- rxSolve(mod, groupedStateFile)

    test_that("grouped homogeneous serialize bundle keeps shared event attrs", {
      expect_s3_class(groupedBundle$events, "data.frame")
      expect_equal(attr(groupedBundle$events, "rxHomGroups"), list(1:3))
      expect_equal(attr(groupedBundle$events, "rxHomIdLevels"), c("1", "2", "3"))
      expect_equal(sort(unique(groupedBundle$events$id)), 1L)
    })

    test_that("grouped homogeneous replay from file matches direct solve", {
      expect_equal(
        as.data.frame(groupedRef)[, c("id", "time", "cp")],
        as.data.frame(groupedFromFile)[, c("id", "time", "cp")]
      )
    })

    doseOnlyEv <- eventTable()
    doseOnlyEv$add.dosing(dose = 100, nbr.doses = 2, dosing.interval = 12)
    doseOnlyEv <- et(doseOnlyEv, id = 1:4)

    doseOnlyRef <- rxSolve(mod, theta, doseOnlyEv, from = 0, to = 24, by = 12)
    doseOnlyStateFile <- tempfile(fileext = ".rxbin")
    rxSolve(mod, theta, doseOnlyEv, from = 0, to = 24, by = 12, serializeFile = doseOnlyStateFile)
    doseOnlyBundle <- .rxReadStateBundle(doseOnlyStateFile)
    doseOnlyFromFile <- rxSolve(mod, doseOnlyStateFile)
    doseOnlyTempReplay <- rxSolve(mod, theta, doseOnlyEv, from = 0, to = 24, by = 12, serializeFile = TRUE)

    test_that("grouped dose-only serialize bundle keeps shared event attrs", {
      expect_s3_class(doseOnlyBundle$events, "data.frame")
      expect_equal(attr(doseOnlyBundle$events, "rxHomGroups"), list(1:4))
      expect_equal(attr(doseOnlyBundle$events, "rxHomIdLevels"), c("1", "2", "3", "4"))
      expect_equal(sort(unique(doseOnlyBundle$events$id)), 1L)
      expect_equal(sum(doseOnlyBundle$events$evid == 0L), 3L)
    })

    test_that("grouped dose-only replay matches direct solve", {
      expect_equal(
        as.data.frame(doseOnlyRef)[, c("id", "time", "cp")],
        as.data.frame(doseOnlyFromFile)[, c("id", "time", "cp")]
      )
    })

    test_that("temporary grouped dose-only serialization replay matches direct solve", {
      expect_equal(
        as.data.frame(doseOnlyRef)[, c("id", "time", "cp")],
        as.data.frame(doseOnlyTempReplay)[, c("id", "time", "cp")]
      )
    })

    modICov <- rxode2({
      wtScale <- WT / 70
      d/dt(depot) = -ka * depot
      d/dt(centr) = ka * depot - cl * wtScale / v * centr
      cp = centr / v
    })
    thetaICov <- c(ka = 1.5, cl = 10, v = 50)
    iCov <- data.frame(id = 1:4, WT = c(70, 70, 80, 80))

    groupedICovEv <- eventTable()
    groupedICovEv$add.dosing(dose = 100, nbr.doses = 2, dosing.interval = 24)
    groupedICovEv$add.sampling(seq(0, 48, by = 12))
    groupedICovEv <- et(groupedICovEv, id = 1:4)
    groupedICovFile <- tempfile(fileext = ".rxbin")
    rxSolve(mod, theta, groupedICovEv, serializeFile = groupedICovFile)
    groupedICovBundle <- .rxReadStateBundle(groupedICovFile)
    groupedICovFileForModel <- tempfile(fileext = ".rxbin")
    rxSolve(modICov, thetaICov, groupedICovEv, iCov = iCov, serializeFile = groupedICovFileForModel)

    groupedICovFromBundle <- rxSolve(modICov, thetaICov, groupedICovBundle$events, iCov = iCov)
    groupedICovExpanded <- rxSolve(modICov, thetaICov, as.data.frame(groupedICovEv), iCov = iCov)

    test_that("grouped serialized event data supports direct iCov replay path", {
      expect_equal(
        as.data.frame(groupedICovFromBundle)[, c("id", "time", "cp")],
        as.data.frame(groupedICovExpanded)[, c("id", "time", "cp")]
      )
    })

    groupedKeepFromBundle <- suppressWarnings(
      rxSolve(
        modICov,
        thetaICov,
        groupedICovBundle$events,
        iCov = transform(iCov, grp = c("a", "a", "b", "b")),
        keep = "grp"
      )
    )
    groupedKeepExpanded <- suppressWarnings(
      rxSolve(
        modICov,
        thetaICov,
        as.data.frame(groupedICovEv),
        iCov = transform(iCov, grp = c("a", "a", "b", "b")),
        keep = "grp"
      )
    )

    test_that("grouped serialized event data keeps iCov-only keep columns on replay", {
      expect_equal(
        as.data.frame(groupedKeepFromBundle)[, c("id", "time", "cp", "grp")],
        as.data.frame(groupedKeepExpanded)[, c("id", "time", "cp", "grp")]
      )
    })

    groupedKeepFromBundleNoId <- suppressWarnings(
      rxSolve(
        modICov,
        thetaICov,
        groupedICovBundle$events,
        iCov = data.frame(WT = c(70, 70, 80, 80), grp = c("a", "a", "b", "b")),
        keep = "grp"
      )
    )
    groupedKeepFromBundleWithId <- suppressWarnings(
      rxSolve(
        modICov,
        thetaICov,
        groupedICovBundle$events,
        iCov = data.frame(id = 1:4, WT = c(70, 70, 80, 80), grp = c("a", "a", "b", "b")),
        keep = "grp"
      )
    )
    groupedKeepFromFileNoId <- suppressWarnings(
      rxSolve(
        modICov,
        groupedICovFileForModel,
        iCov = data.frame(WT = c(70, 70, 80, 80), grp = c("a", "a", "b", "b")),
        keep = "grp"
      )
    )
    groupedKeepFromFileWithId <- suppressWarnings(
      rxSolve(
        modICov,
        groupedICovFileForModel,
        iCov = data.frame(id = 1:4, WT = c(70, 70, 80, 80), grp = c("a", "a", "b", "b")),
        keep = "grp"
      )
    )

    test_that("grouped serialized bundle replay infers iCov ids when omitted", {
      expect_equal(
        as.data.frame(groupedKeepFromBundleNoId)[, c("id", "time", "cp", "grp")],
        as.data.frame(groupedKeepFromBundleWithId)[, c("id", "time", "cp", "grp")]
      )
    })

    test_that("grouped serialized file replay accepts iCov and infers omitted ids", {
      expect_equal(
        as.data.frame(groupedKeepFromFileNoId)[, c("id", "time", "cp", "grp")],
        as.data.frame(groupedKeepFromFileWithId)[, c("id", "time", "cp", "grp")]
      )
    })

    groupedDoseOnlyICovEv <- eventTable()
    groupedDoseOnlyICovEv$add.dosing(dose = 100, nbr.doses = 2, dosing.interval = 12)
    groupedDoseOnlyICovEv <- et(groupedDoseOnlyICovEv, id = 1:4)
    groupedDoseOnlyICovFile <- tempfile(fileext = ".rxbin")
    rxSolve(mod, theta, groupedDoseOnlyICovEv, from = 0, to = 24, by = 12, serializeFile = groupedDoseOnlyICovFile)
    groupedDoseOnlyICovBundle <- .rxReadStateBundle(groupedDoseOnlyICovFile)

    groupedDoseOnlyKeepFromBundle <- suppressWarnings(
      rxSolve(
        modICov,
        thetaICov,
        groupedDoseOnlyICovBundle$events,
        iCov = transform(iCov, grp = c("a", "a", "b", "b")),
        keep = "grp",
        from = 0,
        to = 24,
        by = 12
      )
    )
    groupedDoseOnlyKeepExpanded <- suppressWarnings(
      rxSolve(
        modICov,
        thetaICov,
        as.data.frame(groupedDoseOnlyICovEv),
        iCov = transform(iCov, grp = c("a", "a", "b", "b")),
        keep = "grp",
        from = 0,
        to = 24,
        by = 12
      )
    )
    groupedDoseOnlyKeepTempReplay <- suppressWarnings(
      rxSolve(
        modICov,
        thetaICov,
        groupedDoseOnlyICovEv,
        iCov = transform(iCov, grp = c("a", "a", "b", "b")),
        keep = "grp",
        from = 0,
        to = 24,
        by = 12,
        serializeFile = TRUE
      )
    )

    test_that("grouped serialized dose-only events keep iCov-only keep columns on replay", {
      expect_equal(
        as.data.frame(groupedDoseOnlyKeepFromBundle)[, c("id", "time", "cp", "grp")],
        as.data.frame(groupedDoseOnlyKeepExpanded)[, c("id", "time", "cp", "grp")]
      )
    })

    test_that("temporary grouped dose-only serialization replay keeps iCov-only keep columns", {
      expect_equal(
        as.data.frame(groupedDoseOnlyKeepTempReplay)[, c("id", "time", "cp", "grp")],
        as.data.frame(groupedDoseOnlyKeepExpanded)[, c("id", "time", "cp", "grp")]
      )
    })

    # The C-state restore path (rxLoadState()/rxSolveFromRaw_()) rebuilds the
    # solver from the binary alone, without the setup that normally fills
    # op->indLin and the gsolve layout (rxode2#1189).
    cStateSolve <- function(object, bundle, control = rxControl(), params = NULL) {
      .rxRestoreStateBundle(bundle)
      rxSolveFromRaw_(object, bundle$cState, bundle$solveState, control, NULL, NULL, params, NULL, NULL)
    }

    cStateFile <- tempfile(fileext = ".rxbin")
    rxSolve(mod, theta, ev, serializeFile = cStateFile)
    cStateBundle <- .rxReadStateBundle(cStateFile)

    test_that("rxLoadState() restores the saved C state", {
      expect_true(rxLoadState(cStateFile))
    })

    test_that("C-state replay reproduces the direct solve", {
      cStateRep <- cStateSolve(mod, cStateBundle, params = theta)
      expect_equal(as.data.frame(cStateRep), as.data.frame(ref))
      expect_equal(cStateRep$params, ref$params)
    })

    # indLin() forcing: op->indLin is the convergence set the Picard iteration
    # indexes with, and it is built from mv$indLin[[4]] only on a full setup.
    indLinMod <- suppressMessages(rxode2({
      ka <- 1
      Vc <- 1
      Vmax <- 0.00734
      Km <- 0.3672
      Cp <- center / Vc
      d / dt(depot) <- -ka * depot
      d / dt(center) <- ka * depot - Vmax / (Km + Cp) * Cp
    }, indLin = TRUE))
    indLinEv <- et(amt = 100) |> et(seq(0, 24, by = 1))
    indLinRef <- rxSolve(indLinMod, indLinEv, method = "indLin")
    indLinFile <- tempfile(fileext = ".rxbin")
    rxSolve(indLinMod, indLinEv, method = "indLin", serializeFile = indLinFile)

    test_that("indLin() replay from a serialization file matches direct solve", {
      expect_equal(as.data.frame(rxSolve(indLinMod, indLinFile)), as.data.frame(indLinRef))
    })

    test_that("indLin() C-state replay keeps the convergence set", {
      expect_equal(
        as.data.frame(cStateSolve(indLinMod, .rxReadStateBundle(indLinFile), rxControl(method = "indLin"))),
        as.data.frame(indLinRef)
      )
    })

    # op->linCmtLagMask (which linCmt() compartments carry a modeled alag()) is
    # only computed on a full setup, so the C-state replay has to carry it in
    # the stream: without it linCmtB(which1 = -3) reads a zero mask and falls
    # back to answering a regimen it should refuse (nlmixr2/rxode2#1119).
    lagMod <- rxode2({
      cl <- exp(tcl); v <- exp(tv); ka <- exp(tka); lag <- 2 * exp(eta_lag)
      alag(depot) <- lag
      cp <- linCmtB(rx__PTR__, t, 2, 1, 1, -1, -1, 1, cl, v, 0, 0, 0, 0, ka)
      dcp <- lag * linCmtB(rx__PTR__, t, 2, 1, 1, -3, -3, 1, cl, v, 0, 0, 0, 0, ka)
    })
    lagTheta <- c(tcl = log(4), tv = log(20), tka = log(1.1), eta_lag = 0.1)
    # doses BOTH the lagged depot and the unlagged central -- a mixed-delay
    # regimen, which must be refused (NA) on the replay just as on the solve
    lagEv <- et(amt = 100, cmt = "depot") |>
      et(amt = 50, cmt = "central", time = 0) |>
      et(seq(0.1, 24, 0.5))
    lagRef <- rxSolve(lagMod, lagTheta, lagEv)
    lagFile <- tempfile(fileext = ".rxbin")
    rxSolve(lagMod, lagTheta, lagEv, serializeFile = lagFile)

    test_that("C-state replay keeps the linCmt() modeled-alag mask", {
      expect_true(all(is.na(lagRef$dcp))) # the behavior being preserved
      expect_equal(
        as.data.frame(cStateSolve(lagMod, .rxReadStateBundle(lagFile), params = lagTheta)),
        as.data.frame(lagRef)
      )
    })

    # ind->pkSkip (rxode2#1429): addl repeats must not end a nocb interval
    pkMod <- rxode2({
      cl <- 3 * (1 + 1 * (1 - exp(-0.05 * time)))
      d/dt(central) <- -cl / 30 * central
      cp <- central / 30
    })
    pkEv <- et(amt = 100, ii = 12, addl = 3) |> et(c(2, 8, 14, 20, 26, 44))
    pkRef <- rxSolve(pkMod, pkEv, covsInterpolation = "nocb", nonmem = TRUE)
    pkFile <- tempfile(fileext = ".rxbin")
    rxSolve(pkMod, pkEv, covsInterpolation = "nocb", nonmem = TRUE, serializeFile = pkFile)

    test_that("C-state replay keeps the nocb non-data records", {
      expect_equal(
        as.data.frame(cStateSolve(pkMod, .rxReadStateBundle(pkFile), control = rxControl(nonmem = TRUE))),
        as.data.frame(pkRef)
      )
    })

    # ind->doseRow: with doseAtRecord a lagged steady-state infusion's
    # companion reads its dose row's WT (70), not the next record's (100),
    # under nocb
    drMod <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - k * center
      f(depot) <- 0.8 * WT / 70
      alag(depot) <- 0.3
    })
    drEv <- data.frame(
      id = 1,
      time = c(0, 0.5, 1.5, 2.5, 4, 8, 12),
      evid = c(1, rep(0, 6)),
      amt = c(80, rep(0, 6)),
      rate = c(40, rep(0, 6)),
      ss = c(1L, rep(0L, 6)),
      ii = c(12, rep(0, 6)),
      cmt = "depot",
      WT = c(70, rep(100, 6))
    )
    drPar <- c(ka = 1.2, k = 0.2)
    drRef <- rxSolve(drMod, drPar, drEv, covsInterpolation = "nocb", doseAtRecord = TRUE)
    drFile <- tempfile(fileext = ".rxbin")
    rxSolve(
      drMod,
      drPar,
      drEv,
      covsInterpolation = "nocb",
      doseAtRecord = TRUE,
      serializeFile = drFile
    )

    test_that("C-state replay keeps the records' dose rows", {
      expect_equal(
        as.data.frame(cStateSolve(
          drMod,
          .rxReadStateBundle(drFile),
          control = rxControl(covsInterpolation = "nocb", doseAtRecord = TRUE),
          params = drPar
        )),
        as.data.frame(drRef)
      )
    })
    # gevid slab tail is sized by event-table columns, not model parameters (#1760)
    m7 <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - (cl / v) * central
      cp <- central / v + p1 + p2 + p3 + p4
    })
    m7Par <- c(ka = 1, cl = 4, v = 25, p1 = 0, p2 = 0, p3 = 0, p4 = 0)
    m7Ev <- et(amt = 100) |> et(0:4)
    m7Ref <- rxSolve(m7, m7Par, m7Ev)
    m7File <- tempfile(fileext = ".rxbin")
    rxSolve(m7, m7Par, m7Ev, serializeFile = m7File)

    test_that("more parameters than event-table columns saves and replays (#1760)", {
      expect_true(is.raw(rxSaveState_()))
      expect_equal(
        as.data.frame(cStateSolve(m7, .rxReadStateBundle(m7File), params = m7Par)),
        as.data.frame(m7Ref)
      )
    })

    covMod <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - (cl * wt / 70 / v) * central
      cp <- central / v + p1 + p2 + p3 + p4 + p5
    })
    covPar <- c(ka = 1, cl = 4, v = 25, p1 = 0, p2 = 0, p3 = 0, p4 = 0, p5 = 0)
    covEv <- et(amt = 100) |> et(0:6) |> as.data.frame()
    covEv$wt <- seq(50, 110, length.out = nrow(covEv))
    covRef <- rxSolve(covMod, covPar, covEv)
    covFile <- tempfile(fileext = ".rxbin")
    rxSolve(covMod, covPar, covEv, serializeFile = covFile)

    test_that("C-state replay keeps time-varying covariates (#1760)", {
      expect_equal(
        as.data.frame(cStateSolve(covMod, .rxReadStateBundle(covFile), params = covPar)),
        as.data.frame(covRef)
      )
    })

    # The solve's linCmtScale is rxode2's own copy, which a restore frees and
    # replaces.  stiff2 = 1 is refused after the solve has copied it but before
    # anything else is allocated; the next restore, after the control list is
    # garbage collected, must free only that copy.
    lcsMod <- rxode2({
      cl <- exp(tcl)
      v <- exp(tv)
      cp <- linCmt()
    })
    lcsTheta <- c(tcl = log(4), tv = log(20))
    lcsEv <- et(amt = 100) |> et(seq(0, 24, 2))
    lcsRef <- rxSolve(lcsMod, lcsTheta, lcsEv, linCmtScale = TRUE)
    lcsFile <- tempfile(fileext = ".rxbin")
    rxSolve(lcsMod, lcsTheta, lcsEv, linCmtScale = TRUE, serializeFile = lcsFile)

    test_that("a solve refused after copying linCmtScale leaves the next restore safe", {
      expect_identical(
        tryCatch(
          rxSolve(lcsMod, lcsTheta, lcsEv, linCmtScale = TRUE, stiff2 = 1L),
          error = conditionMessage
        ),
        "stiff2=1 is not allowed for AutoSwitch; use a single-step stiff method (e.g. ros4=13, grk4a=31)"
      )
      gc()
      expect_true(rxLoadState(lcsFile))
    })

    test_that("linCmt() C-state replay with linCmtScale survives repeated restores", {
      lcsBundle <- .rxReadStateBundle(lcsFile)
      for (.i in 1:3) {
        expect_equal(
          as.data.frame(cStateSolve(lcsMod, lcsBundle, rxControl(linCmtScale = TRUE), params = lcsTheta)),
          as.data.frame(lcsRef)
        )
        expect_true(rxLoadState(lcsFile))
      }
    })

    # rx->linCmtScale has one finite-difference scale per linCmt() parameter
    # (p1, v1, p2, p3, p4, p5, ka).  A C state holds it as a blob: its entry
    # count (uint64) and then the entries, in the machine's byte order; format
    # 13 and earlier kept only the first linCmtNcmt entries.
    lcsBytes <- function(x) {
      writeBin(as.numeric(x), raw(), size = 8, endian = .Platform$endian)
    }
    lcsCount <- function(n) {
      .w <- as.integer(c(n, 0L))
      if (.Platform$endian == "big") {
        .w <- rev(.w)
      }
      writeBin(.w, raw(), size = 4, endian = .Platform$endian)
    }
    lcsBlob <- function(x) c(lcsCount(length(x)), lcsBytes(x))
    # Where `needle` starts in `hay`
    lcsFind <- function(hay, needle) {
      .n <- length(needle)
      .w <- which(hay == needle[1])
      .w <- .w[.w + .n - 1L <= length(hay)]
      .w[vapply(.w, function(.i) identical(hay[.i:(.i + .n - 1L)], needle), logical(1))]
    }
    # A C state as format 14 wrote it: that format number, and only the first
    # `keep` linCmtScale entries
    lcsFormat14 <- function(cState, scale, keep) {
      .at <- lcsFind(cState, lcsBlob(scale))
      stopifnot(length(.at) == 1L)
      .end <- .at + length(lcsBlob(scale))
      .old <- c(cState[seq_len(.at - 1L)], lcsBlob(scale[seq_len(keep)]), cState[.end:length(cState)])
      .old[9:12] <- writeBin(14L, raw(), size = 4, endian = .Platform$endian)
      .old
    }
    lcs7 <- c(0.111, 0.222, 0.333, 0.444, 0.555, 0.666, 0.777)
    lcsOral1 <- rxode2({
      cl <- exp(tcl)
      v <- exp(tv)
      ka <- exp(tka)
      cp <- linCmt()
    })
    lcsIv2 <- rxode2({
      cl <- exp(tcl)
      v <- exp(tv)
      q <- 1
      v2 <- 30
      cp <- linCmt()
    })
    lcsPar <- c(tcl = log(4), tv = log(20), tka = log(1.1))
    lcsState <- function(mod, scale, ...) {
      .f <- tempfile(fileext = ".rxbin")
      .p <- lcsPar[names(lcsPar) %in% rxModelVars(mod)$params]
      rxSolve(mod, .p, lcsEv, linCmtScale = scale, serializeFile = .f, ...)
      .rxReadStateBundle(.f)$cState
    }

    test_that("a saved state keeps all seven linCmtScale entries", {
      .st <- lcsState(lcsOral1, lcs7)
      expect_length(lcsFind(.st, lcsBlob(lcs7)), 1L)
      expect_null(rxRestoreState_(.st))
      expect_length(lcsFind(rxSaveState_(), lcsBlob(lcs7)), 1L)
    })

    test_that("a format 14 state's kept linCmtScale entry fills the others", {
      # one kept entry: rxControl() gives all seven the same value unless it is
      # handed seven, so the kept value is the best guess for the rest
      expect_null(rxRestoreState_(lcsFormat14(lcsState(lcsOral1, rep(2, 7)), rep(2, 7), 1L)))
      expect_length(lcsFind(rxSaveState_(), lcsBlob(rep(2, 7))), 1L)
      expect_null(rxRestoreState_(lcsFormat14(lcsState(lcsOral1, lcs7), lcs7, 1L)))
      expect_length(lcsFind(rxSaveState_(), lcsBlob(rep(0.111, 7))), 1L)
    })

    test_that("a format 14 state's differing linCmtScale entries leave the rest at the default", {
      # entries that differ came from a seven-entry linCmtScale, so the missing
      # ones are unknown and take rxControl()'s default, 0 (no scaling), which
      # a solve without finite-difference linCmt() sensitivities never reads
      .old <- lcsFormat14(lcsState(lcsIv2, lcs7), lcs7, 2L)
      expect_null(rxRestoreState_(.old))
      expect_length(lcsFind(rxSaveState_(), lcsBlob(c(0.111, 0.222, 0, 0, 0, 0, 0))), 1L)
    })

    test_that("rxControl() gives linCmtScale the RX_LINCMT_SCALE_N (7) entries the solve saves", {
      expect_identical(length(rxControl()$linCmtScale), 7L)
      expect_identical(length(rxControl(linCmtScale = 2)$linCmtScale), 7L)
    })

    # rxLinCmtScaleUpgrade() over every model shape, sensitivity type, ndiff
    # mask and kind of kept entries.  A format 14 state kept the first ncmt
    # entries; a finite-difference linCmtB() solve reads the entries of the
    # parameters in its ndiff mask (all the model's when it is 0).
    lcsNames <- c("p1", "v1", "p2", "p3", "p4", "p5", "ka")
    lcsBit <- c(p1 = 2L, v1 = 4L, p2 = 8L, p3 = 16L, p4 = 32L, p5 = 64L, ka = 1L)
    lcsModelPars <- function(ncmt, oral) {
      c(lcsNames[seq_len(2L * ncmt)], if (oral == 1L) "ka")
    }
    # a bit of the model's last parameter, or one no parameter of the model has
    # (ka for an intravenous model, p2 or p4 for an oral one, diffHess 128 for
    # the three-compartment oral model, which has all seven)
    lcsNdiff <- function(nd, ncmt, oral) {
      .pars <- lcsModelPars(ncmt, oral)
      switch(
        nd,
        whole = 0L,
        inModel = lcsBit[[.pars[length(.pars)]]],
        outside = if (oral == 0L) lcsBit[["ka"]] else c(8L, 32L, 128L)[ncmt]
      )
    }
    lcsUpgrade <- function(kept, sensType, ncmt, oral, ndiff) {
      .Call("_rxTestLinCmtScaleUpgrade", kept, 1L, sensType, ncmt, oral, ndiff, 14L, PACKAGE = "rxode2")
    }
    # The value of `expr` and the messages of the warnings it gives
    lcsWarnings <- function(expr) {
      .acc <- new.env(parent = emptyenv())
      .acc$msg <- character(0)
      .val <- withCallingHandlers(expr, warning = function(w) {
        .acc$msg <- c(.acc$msg, conditionMessage(w))
        invokeRestart("muffleWarning")
      })
      list(value = .val, warnings = .acc$msg)
    }
    lcsCases <- expand.grid(
      ncmt = 1:3,
      oral = 0:1,
      sens = c("AD", "forward"),
      nd = c("whole", "inModel", "outside"),
      kept = c("equal", "differing"),
      stringsAsFactors = FALSE
    )

    test_that("a format 14 linCmtScale loads, warns or is refused as its solve needs", {
      .outcome <- character(nrow(lcsCases))
      for (.r in seq_len(nrow(lcsCases))) {
        .c <- lcsCases[.r, ]
        .full <- if (.c$kept == "equal") rep(0.5, 7) else lcs7
        .kept <- .full[seq_len(.c$ncmt)]
        .ndiff <- lcsNdiff(.c$nd, .c$ncmt, .c$oral)
        .sensType <- if (.c$sens == "AD") 3L else 1L
        .used <- if (.c$sens == "AD") {
          character(0)
        } else if (.ndiff == 0L) {
          lcsModelPars(.c$ncmt, .c$oral)
        } else {
          names(lcsBit)[bitwAnd(.ndiff, lcsBit) != 0L & names(lcsBit) %in% lcsModelPars(.c$ncmt, .c$oral)]
        }
        .missing <- lcsNames[-seq_len(.c$ncmt)]
        .needed <- .missing[.missing %in% .used]
        .agree <- length(unique(.kept)) == 1L
        .outcome[.r] <- if (length(.needed) == 0L) {
          "silent"
        } else if (.agree) {
          "warn"
        } else {
          "refuse"
        }
        .label <- paste(names(.c), unlist(.c), sep = "=", collapse = " ")
        if (.agree) {
          .r1 <- lcsWarnings(lcsUpgrade(.kept, .sensType, .c$ncmt, .c$oral, .ndiff))
          expect_identical(.r1$value, rep(.kept[1], 7), label = .label)
          expect_identical(
            .r1$warnings,
            if (length(.needed) == 0L) {
              character(0)
            } else {
              sprintf(
                paste0(
                  "linCmtScale entries %s were not saved in this older state (format 14); ",
                  "using p1's value %g, which is right when linCmtScale was a single ",
                  "value or logical. Re-save the state to keep all seven."
                ),
                paste(.needed, collapse = ", "),
                .kept[1]
              )
            },
            label = .label
          )
        } else if (length(.needed) == 0L) {
          .r1 <- lcsWarnings(lcsUpgrade(.kept, .sensType, .c$ncmt, .c$oral, .ndiff))
          expect_identical(.r1, list(value = c(.kept, rep(0, 7 - .c$ncmt)), warnings = character(0)), label = .label)
        } else {
          expect_identical(
            tryCatch(lcsUpgrade(.kept, .sensType, .c$ncmt, .c$oral, .ndiff), error = conditionMessage),
            paste0(
              "rxRestoreState: this state was saved by an older rxode2 (format 14), ",
              "which kept ",
              .c$ncmt,
              " of the 7 'linCmtScale' entries; its finite-difference ",
              "linCmt() sensitivities need the ones for ",
              paste(.needed, collapse = ", "),
              ", which cannot be rebuilt: re-save the state with this version of rxode2"
            ),
            label = .label
          )
        }
      }
      # the table reaches all three outcomes
      expect_identical(c(table(.outcome)), c(refuse = 8L, silent = 48L, warn = 16L))
    })

    test_that("a one-compartment oral finite-difference state saved with seven values warns for v1 and ka", {
      .r1 <- lcsWarnings(lcsUpgrade(0.111, 1L, 1L, 1L, 0L))
      expect_identical(.r1$value, rep(0.111, 7))
      expect_identical(
        .r1$warnings,
        paste0(
          "linCmtScale entries v1, ka were not saved in this older state (format 14); ",
          "using p1's value 0.111, which is right when linCmtScale was a single value or logical. ",
          "Re-save the state to keep all seven."
        )
      )
    })

    # A one-compartment oral finite-difference linCmtB() model differentiating
    # ka: a format 14 state of it keeps p1's scale only, and ka's is guessed
    lcsOralB <- rxode2({
      cl <- exp(tcl)
      v <- exp(tv)
      ka <- exp(tka)
      cp <- linCmtB(rx__PTR__, t, 2, 1, 1, -1, -1, 1, cl, v, 0, 0, 0, 0, ka)
      dka <- linCmtB(rx__PTR__, t, 2, 1, 1, -2, 2, 1, cl, v, 0, 0, 0, 0, ka)
    })
    lcsKaMsg <- paste0(
      "linCmtScale entries ka were not saved in this older state (format 14); ",
      "using p1's value 0.111, which is right when linCmtScale was a single value or logical. ",
      "Re-save the state to keep all seven."
    )

    test_that("a guessed linCmtScale entry warns once the state is installed", {
      # the restore gives the warning after the whole state is installed, so
      # with warn = 2 its error leaves a complete state, and later restores and
      # solves work
      .old <- lcsFormat14(lcsState(lcsOralB, lcs7, linCmtSensType = "forward"), lcs7, 1L)
      .r1 <- lcsWarnings(rxRestoreState_(.old))
      expect_identical(.r1, list(value = NULL, warnings = lcsKaMsg))
      withr::with_options(list(warn = 2), {
        expect_identical(
          tryCatch(rxRestoreState_(.old), error = conditionMessage),
          paste0("(converted from warning) ", lcsKaMsg)
        )
      })
      expect_length(lcsFind(rxSaveState_(), lcsBlob(rep(0.111, 7))), 1L)
      expect_null(rxRestoreState_(lcsState(lcsOral1, lcs7)))
      expect_identical(
        as.data.frame(rxSolve(lcsMod, lcsTheta, lcsEv, linCmtScale = TRUE)),
        as.data.frame(lcsRef)
      )
    })

    # A one-compartment oral linCmtB() model with only the value call: it has
    # no sensitivity directions (ndiff 0), so a finite-difference sensType
    # uses the scale of every model parameter, and unlike a model with
    # sensitivity calls rxSolve() can run it.  Its format 14 state guesses
    # v1's and ka's scales.
    lcsOralV <- rxode2({
      cl <- exp(tcl)
      v <- exp(tv)
      ka <- exp(tka)
      cp <- linCmtB(rx__PTR__, t, 1, 1, 1, -1, -1, 1, cl, v, 0, 0, 0, 0, ka)
    })
    lcsV1KaMsg <- paste0(
      "linCmtScale entries v1, ka were not saved in this older state (format 14); ",
      "using p1's value 0.111, which is right when linCmtScale was a single value or logical. ",
      "Re-save the state to keep all seven."
    )

    test_that("a replay gives the guessed-entry warning after its solve", {
      # rxSolveFromRaw_() gives the warning once its solve has returned, and
      # rxSolve(model, file) collects warnings and gives them after the solve,
      # so under warn = 2 both errors come after a finished solve
      .p <- lcsPar[names(lcsPar) %in% rxModelVars(lcsOralV)$params]
      .ref <- as.data.frame(rxSolve(lcsOralV, .p, lcsEv, linCmtScale = lcs7, linCmtSensType = "forward"))
      .f <- tempfile(fileext = ".rxbin")
      rxSolve(lcsOralV, .p, lcsEv, linCmtScale = lcs7, linCmtSensType = "forward", serializeFile = .f)
      .b <- .rxReadStateBundle(.f)
      .b$cState <- lcsFormat14(.b$cState, lcs7, 1L)
      # without the saved R inputs, rxSolve(model, file) replays the C state
      # instead of solving again from them
      .b$params <- NULL
      .b$events <- NULL
      .b$inits <- NULL
      .f14 <- tempfile(fileext = ".rxbin")
      writeBin(memCompress(serialize(.b, NULL), type = "xz"), .f14)
      .ctl <- rxControl(linCmtScale = lcs7, linCmtSensType = "forward")
      expect_identical(
        lcsWarnings(as.data.frame(cStateSolve(lcsOralV, .b, .ctl, params = .p))),
        list(value = .ref, warnings = lcsV1KaMsg)
      )
      expect_identical(
        lcsWarnings(as.data.frame(rxSolve(lcsOralV, .f14))),
        list(value = .ref, warnings = lcsV1KaMsg)
      )
      # a calling handler that solves another model meets a finished replay
      .acc <- new.env(parent = emptyenv())
      .acc$n <- 0L
      .rep <- withCallingHandlers(
        as.data.frame(cStateSolve(lcsOralV, .b, .ctl, params = .p)),
        warning = function(w) {
          .acc$n <- .acc$n + 1L
          .acc$other <- as.data.frame(rxSolve(lcsMod, lcsTheta, lcsEv, linCmtScale = TRUE))
          invokeRestart("muffleWarning")
        }
      )
      expect_identical(.acc$n, 1L)
      expect_identical(.rep, .ref)
      expect_identical(.acc$other, as.data.frame(lcsRef))
      withr::with_options(list(warn = 2), {
        expect_identical(
          tryCatch(cStateSolve(lcsOralV, .b, .ctl, params = .p), error = conditionMessage),
          paste0("(converted from warning) ", lcsV1KaMsg)
        )
        expect_identical(
          tryCatch(rxSolve(lcsOralV, .f14), error = conditionMessage),
          paste0("(converted from warning) ", lcsV1KaMsg)
        )
      })
      expect_null(rxRestoreState_(lcsState(lcsOral1, lcs7)))
      expect_identical(
        as.data.frame(rxSolve(lcsMod, lcsTheta, lcsEv, linCmtScale = TRUE)),
        as.data.frame(lcsRef)
      )
      expect_identical(
        as.data.frame(cStateSolve(
          lcsMod,
          .rxReadStateBundle(lcsFile),
          rxControl(linCmtScale = TRUE),
          params = lcsTheta
        )),
        as.data.frame(lcsRef)
      )
    })

    test_that("a replay of a state that needs a lost entry is refused and the next replay works", {
      .p <- lcsPar[names(lcsPar) %in% rxModelVars(lcsOralV)$params]
      .ctl <- rxControl(linCmtScale = lcs7, linCmtSensType = "forward")
      .f <- tempfile(fileext = ".rxbin")
      rxSolve(lcsOralV, .p, lcsEv, linCmtScale = lcs7, linCmtSensType = "forward", serializeFile = .f)
      .b <- .rxReadStateBundle(.f)
      .old <- lcsFormat14(.b$cState, lcs7, 2L)
      .msg <- paste0(
        "rxRestoreState: this state was saved by an older rxode2 (format 14), ",
        "which kept 2 of the 7 'linCmtScale' entries; its finite-difference ",
        "linCmt() sensitivities need the ones for ka, which cannot be rebuilt: ",
        "re-save the state with this version of rxode2"
      )
      for (.i in 1:3) {
        expect_identical(
          tryCatch(
            rxSolveFromRaw_(lcsOralV, .old, .b$solveState, .ctl, NULL, NULL, .p, NULL, NULL),
            error = conditionMessage
          ),
          .msg
        )
      }
      expect_identical(
        as.data.frame(cStateSolve(lcsOralV, .b, .ctl, params = .p)),
        as.data.frame(rxSolve(lcsOralV, .p, lcsEv, linCmtScale = lcs7, linCmtSensType = "forward"))
      )
    })

    test_that("a format 14 state from a model without linCmt() loads with the default scale", {
      .ode <- rxode2({
        d / dt(central) <- -exp(tcl) / exp(tv) * central
        cp <- central / exp(tv)
      })
      expect_identical(
        .Call("_rxTestLinCmtScaleUpgrade", numeric(0), 0L, 100L, 0L, 0L, 0L, 14L, PACKAGE = "rxode2"),
        rep(0, 7)
      )
      .old <- lcsFormat14(lcsState(.ode, lcs7), lcs7, 0L)
      expect_null(rxRestoreState_(.old))
    })

    test_that("a format 15 state with another linCmtScale count is refused as corrupt", {
      .st <- lcsState(lcsOral1, lcs7)
      for (.n in c(3L, 8L)) {
        .at <- lcsFind(.st, lcsBlob(lcs7))
        .end <- .at + length(lcsBlob(lcs7))
        .bad <- c(
          .st[seq_len(.at - 1L)],
          lcsBlob(rep(lcs7, 2)[seq_len(.n)]),
          .st[.end:length(.st)]
        )
        expect_identical(
          tryCatch(rxRestoreState_(.bad), error = conditionMessage),
          sprintf("rxRestoreState: corrupt state (%d linCmtScale entries, not 7)", .n)
        )
      }
    })

    test_that("a format 14 state whose finite-difference sensitivities need a lost entry is refused", {
      .mod <- rxode2({
        cl <- exp(tcl)
        v <- exp(tv)
        q <- 1
        v2 <- 30
        cp <- linCmtB(rx__PTR__, t, 2, 2, 0, -1, -1, 1, cl, v, q, v2, 0, 0, 0)
        dq <- linCmtB(rx__PTR__, t, 2, 2, 0, -2, 2, 1, cl, v, q, v2, 0, 0, 0)
      })
      .old <- lcsFormat14(lcsState(.mod, lcs7, linCmtSensType = "forward"), lcs7, 2L)
      expect_identical(
        tryCatch(rxRestoreState_(.old), error = conditionMessage),
        paste0(
          "rxRestoreState: this state was saved by an older rxode2 (format 14), ",
          "which kept 2 of the 7 'linCmtScale' entries; its finite-difference ",
          "linCmt() sensitivities need the ones for p2, which cannot be rebuilt: ",
          "re-save the state with this version of rxode2"
        )
      )
      # with AD sensitivities nothing reads the scale, so the same state loads
      .oldAd <- lcsFormat14(lcsState(.mod, lcs7), lcs7, 2L)
      expect_null(rxRestoreState_(.oldAd))
    })
  })
})
