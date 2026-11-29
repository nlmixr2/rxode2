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
    lcsFormat13 <- function(cState, scale, keep) {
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
      expect_true(is.null(rxRestoreState_(.st)))
      expect_length(lcsFind(rxSaveState_(), lcsBlob(lcs7)), 1L)
    })

    test_that("a format 13 state's kept linCmtScale entry fills the others", {
      # one kept entry: rxControl() gives all seven the same value unless it is
      # handed seven, so the kept value is the best guess for the rest
      expect_true(is.null(rxRestoreState_(lcsFormat13(lcsState(lcsOral1, rep(2, 7)), rep(2, 7), 1L))))
      expect_length(lcsFind(rxSaveState_(), lcsBlob(rep(2, 7))), 1L)
      expect_true(is.null(rxRestoreState_(lcsFormat13(lcsState(lcsOral1, lcs7), lcs7, 1L))))
      expect_length(lcsFind(rxSaveState_(), lcsBlob(rep(0.111, 7))), 1L)
    })

    test_that("a format 13 state's differing linCmtScale entries leave the rest at the default", {
      # entries that differ came from a seven-entry linCmtScale, so the missing
      # ones are unknown and take rxControl()'s default, 0 (no scaling), which
      # a solve without finite-difference linCmt() sensitivities never reads
      .old <- lcsFormat13(lcsState(lcsIv2, lcs7), lcs7, 2L)
      expect_true(is.null(rxRestoreState_(.old)))
      expect_length(lcsFind(rxSaveState_(), lcsBlob(c(0.111, 0.222, 0, 0, 0, 0, 0))), 1L)
    })

    test_that("a format 13 state whose finite-difference sensitivities need a lost entry is refused", {
      .mod <- rxode2({
        cl <- exp(tcl)
        v <- exp(tv)
        q <- 1
        v2 <- 30
        cp <- linCmtB(rx__PTR__, t, 2, 2, 0, -1, -1, 1, cl, v, q, v2, 0, 0, 0)
        dq <- linCmtB(rx__PTR__, t, 2, 2, 0, -2, 2, 1, cl, v, q, v2, 0, 0, 0)
      })
      .old <- lcsFormat13(lcsState(.mod, lcs7, linCmtSensType = "forward"), lcs7, 2L)
      expect_identical(
        tryCatch(rxRestoreState_(.old), error = conditionMessage),
        paste0(
          "rxRestoreState: this state was saved by an older rxode2 (format 14), ",
          "which kept 2 of the 7 'linCmtScale' entries; its finite-difference ",
          "linCmt() sensitivities need entry 3, which cannot be rebuilt: ",
          "re-save the state with this version of rxode2"
        )
      )
      # with AD sensitivities nothing reads the scale, so the same state loads
      .oldAd <- lcsFormat13(lcsState(.mod, lcs7), lcs7, 2L)
      expect_true(is.null(rxRestoreState_(.oldAd)))
    })
  })
})
