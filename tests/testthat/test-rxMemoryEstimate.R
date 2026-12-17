rxTest({
  test_that("rxMemSummary constructs correctly", {
    .s <- rxMemSummary(nobs = c(10L, 20L), ndoses = c(5L, 8L))
    expect_s3_class(.s, "rxMemSummary")
    expect_s3_class(.s, "data.frame")
    expect_equal(.s$nobs, c(10L, 20L))
    expect_equal(.s$ndoses, c(5L, 8L))
    expect_equal(.s$id, 1:2)
  })

  test_that("rxMemSummary accepts explicit id", {
    .s <- rxMemSummary(nobs = 10L, ndoses = 5L, id = 99L)
    expect_equal(.s$id, 99L)
  })

  test_that("rxMemoryEstimate returns correct class", {
    .s <- rxMemSummary(nobs = 100L, ndoses = 20L)
    .est <- rxMemoryEstimate(.s, neq = 2L, nlhs = 1L, npars = 3L)
    expect_s3_class(.est, "rxMemoryEstimate")
  })

  test_that("rxMemoryEstimate total equals the bytes actually allocated", {
    .s <- rxMemSummary(nobs = 100L, ndoses = 20L)
    .est <- rxMemoryEstimate(.s, neq = 2L, nlhs = 1L, npars = 3L)
    .meta <- c("total", "sizeofInd", "rxLlikSaveSize", "ramBytes", "freeRamBytes", "effectiveSubs")
    .comps <- .est[!names(.est) %in% c(.meta, names(.rxMemSubItems))]
    expect_equal(as.numeric(.est$total), sum(vapply(.comps, as.numeric, numeric(1))))
  })

  test_that("gsolve_n0 is reported but not double-counted in total", {
    .s <- rxMemSummary(nobs = 100L, ndoses = 20L)
    .est <- rxMemoryEstimate(.s, neq = 2L, nlhs = 1L, npars = 3L)
    # `[[` throughout: `$` partial-matches, so a missing `gsolve` would
    # silently resolve to `gsolve_n0` and the comparison would pass vacuously
    expect_true("gsolve_n0" %in% names(.est))
    expect_true("gsolve" %in% names(.est))
    expect_gt(as.numeric(.est[["gsolve_n0"]]), 0)
    # ... and genuinely a piece of gsolve, not a sibling of it
    expect_lt(as.numeric(.est[["gsolve_n0"]]), as.numeric(.est[["gsolve"]]))
    # summing every reported element would exceed total by exactly n0
    .meta <- c("total", "sizeofInd", "rxLlikSaveSize", "ramBytes", "freeRamBytes", "effectiveSubs")
    .all <- sum(vapply(.est[!names(.est) %in% .meta], as.numeric, numeric(1)))
    expect_equal(.all - as.numeric(.est[["gsolve_n0"]]), as.numeric(.est[["total"]]))
  })

  test_that("every sub-item is smaller than the component it belongs to", {
    .s <- rxMemSummary(nobs = 100L, ndoses = 20L)
    .est <- rxMemoryEstimate(.s, neq = 2L, nlhs = 1L, npars = 3L)
    for (.sub in names(.rxMemSubItems)) {
      expect_true(.sub %in% names(.est))
      expect_true(.rxMemSubItems[[.sub]] %in% names(.est))
      expect_lte(as.numeric(.est[[.sub]]), as.numeric(.est[[unname(.rxMemSubItems[[.sub]])]]))
    }
  })

  test_that(".getRamBytes()/.getFreeRamBytes() query RAM natively", {
    .ram <- .getRamBytes()
    .free <- .getFreeRamBytes()
    expect_true(is.numeric(.ram) && length(.ram) == 1L)
    expect_true(is.numeric(.free) && length(.free) == 1L)
    # Windows, macOS and Linux all have a native C path; none should be NA
    expect_gt(.ram, 0)
    expect_gt(.free, 0)
    expect_true(is.finite(.ram))
    expect_true(is.finite(.free))
    # no free <= total invariant: .getFreeRamBytes() is the allocation
    # budget, which may exceed physical RAM (page file on Windows, swap
    # on Linux)
  })

  test_that("rxMemoryEstimate contains memory availability metadata", {
    .s <- rxMemSummary(nobs = 100L, ndoses = 20L)
    .est <- rxMemoryEstimate(.s, neq = 1L)
    expect_true("outputData" %in% names(.est))
    expect_gt(as.numeric(.est$outputData), 0)
    expect_true("ramBytes" %in% names(.est))
    expect_true("freeRamBytes" %in% names(.est))
    .rb <- .est$ramBytes
    .fb <- .est$freeRamBytes
    expect_true(is.numeric(.rb))
    expect_true(is.numeric(.fb))
    if (!is.na(.rb)) {
      expect_gt(.rb, 0)
    }
    if (!is.na(.fb)) expect_gt(.fb, 0)
  })

  test_that("rxMemoryEstimate accepts nobs/ndoses data.frame", {
    .df <- data.frame(id = 1:3, nobs = c(10L, 20L, 30L), ndoses = c(2L, 4L, 6L))
    .est <- rxMemoryEstimate(.df, neq = 1L)
    expect_s3_class(.est, "rxMemoryEstimate")
    expect_equal(nrow(attr(.est, "summary")), 3L)
  })

  test_that("rxMemoryEstimate accepts evid event-table data.frame", {
    .df <- data.frame(
      id = c(1L, 1L, 1L, 2L, 2L),
      evid = c(1L, 0L, 0L, 1L, 0L)
    )
    .est <- rxMemoryEstimate(.df, neq = 1L)
    expect_s3_class(.est, "rxMemoryEstimate")
    .summ <- attr(.est, "summary")
    expect_equal(nrow(.summ), 2L)
    expect_equal(.summ$ndoses[.summ$id == 1L], 1L)
    expect_equal(.summ$nobs[.summ$id == 1L], 2L)
  })

  test_that("rxMemoryEstimate summarizes large compressed rxEt without losing ids", {
    .ev <- et(1, id = 1:2000)
    .est <- rxMemoryEstimate(.ev, neq = 1L)
    .summ <- attr(.est, "summary")
    expect_equal(nrow(.summ), 2000L)
    expect_equal(sum(.summ$nobs), 2000L)
    expect_equal(sum(.summ$ndoses), 0L)
  })

  test_that("grouped homogeneous rxEt lowers internal memory estimates", {
    .ev <- eventTable()
    .ev$add.dosing(dose = 100, nbr.doses = 2, dosing.interval = 24)
    .ev$add.sampling(seq(0, 48, by = 12))
    .ev <- et(.ev, id = 1:3)

    .grouped <- rxMemoryEstimate(.ev, neq = 2L, nlhs = 1L)
    .expanded <- rxMemoryEstimate(as.data.frame(.ev), neq = 2L, nlhs = 1L)

    expect_lt(as.numeric(.grouped$gall_times), as.numeric(.expanded$gall_times))
    expect_lt(as.numeric(.grouped$gevid), as.numeric(.expanded$gevid))
    # ordId is the solve order over INDIVIDUALS, so grouping -- which shares
    # event storage, not subjects -- leaves it alone
    expect_equal(as.numeric(.grouped$ordId), as.numeric(.expanded$ordId))
    expect_equal(as.numeric(.grouped$outputData), as.numeric(.expanded$outputData))
  })

  test_that("grouped dose-only rxEt lowers internal memory estimates", {
    .ev <- eventTable()
    .ev$add.dosing(dose = 100, nbr.doses = 2, dosing.interval = 12)
    .ev <- et(.ev, id = 1:4)
    .ctrl <- rxControl(from = 0, to = 24, by = 12)

    .grouped <- rxMemoryEstimate(.ev, neq = 2L, control = .ctrl)
    .expanded <- rxMemoryEstimate(as.data.frame(.ev), neq = 2L, control = .ctrl)

    expect_lt(as.numeric(.grouped$gall_times), as.numeric(.expanded$gall_times))
    expect_lt(as.numeric(.grouped$gevid), as.numeric(.expanded$gevid))
    # ordId is the solve order over INDIVIDUALS, so grouping -- which shares
    # event storage, not subjects -- leaves it alone
    expect_equal(as.numeric(.grouped$ordId), as.numeric(.expanded$ordId))
  })

  test_that("grouped dose-only rxEt with iCov keep stays compressed in memory estimate", {
    .mod <- rxode2({
      WT2 <- WT/70
      C2 <- centr / V2
      d/dt(depot) <- -KA * depot
      d/dt(centr) <- KA * depot - CL * WT2 * C2
    })
    .ev <- eventTable()
    .ev$add.dosing(dose = 100, nbr.doses = 2, dosing.interval = 12)
    .ev <- et(.ev, id = 1:4)
    .iCov <- data.frame(id = 1:4, WT = c(70, 70, 80, 80), grp = c("a", "a", "b", "b"))
    .ctrl <- rxControl(from = 0, to = 24, by = 12, iCov = .iCov, keep = "grp")

    .grouped <- rxMemoryEstimate(.ev, model = .mod, control = .ctrl)
    .expanded <- rxMemoryEstimate(as.data.frame(.ev), model = .mod, control = .ctrl)

    expect_lt(as.numeric(.grouped$gall_times), as.numeric(.expanded$gall_times))
    expect_lt(as.numeric(.grouped$gevid), as.numeric(.expanded$gevid))
    # ordId is the solve order over INDIVIDUALS, so grouping -- which shares
    # event storage, not subjects -- leaves it alone
    expect_equal(as.numeric(.grouped$ordId), as.numeric(.expanded$ordId))
    expect_equal(as.numeric(.grouped$outputData), as.numeric(.expanded$outputData))
  })

  test_that("grouped dose-only iCov keep affects solve layout without model", {
    .ev <- eventTable()
    .ev$add.dosing(dose = 100, nbr.doses = 2, dosing.interval = 12)
    .ev <- et(.ev, id = 1:4)
    .iCov <- data.frame(id = 1:4, grp = c("a", "a", "b", "b"))
    .ctrlNoKeep <- rxControl(from = 0, to = 24, by = 12, iCov = .iCov)
    .ctrlKeep <- rxControl(from = 0, to = 24, by = 12, iCov = .iCov, keep = "grp")

    .noKeep <- rxMemoryEstimate(.ev, neq = 2L, control = .ctrlNoKeep)
    .withKeep <- rxMemoryEstimate(.ev, neq = 2L, control = .ctrlKeep)
    .expanded <- rxMemoryEstimate(as.data.frame(.ev), neq = 2L, control = .ctrlKeep)

    expect_gt(as.numeric(.withKeep$gall_times), as.numeric(.noKeep$gall_times))
    expect_lt(as.numeric(.withKeep$gall_times), as.numeric(.expanded$gall_times))
  })

  test_that("grouped homogeneous data.frame preserves subject counts in memory estimate", {
    .ev <- eventTable()
    .ev$add.dosing(dose = 100, nbr.doses = 2, dosing.interval = 12)
    .ev$add.sampling(c(0, 12, 24))
    .ev <- et(.ev, id = 1:5)
    .groupedDf <- .etGroupedSolveData(.ev)

    .fromRxEt <- rxMemoryEstimate(.ev, neq = 2L)
    .fromGroupedDf <- rxMemoryEstimate(.groupedDf, neq = 2L)

    expect_equal(.fromGroupedDf$effectiveSubs, .fromRxEt$effectiveSubs)
    expect_equal(nrow(attr(.fromGroupedDf, "summary")), nrow(attr(.fromRxEt, "summary")))
    expect_equal(as.numeric(.fromGroupedDf$total), as.numeric(.fromRxEt$total))
    expect_equal(as.numeric(.fromGroupedDf$outputData), as.numeric(.fromRxEt$outputData))
  })

  test_that("rxMemoryEstimate errors on bad input", {
    expect_error(rxMemoryEstimate(data.frame(x = 1)), "'dat' must be")
  })

  test_that("print.rxMemoryEstimate runs without error", {
    .s <- rxMemSummary(nobs = 50L, ndoses = 10L)
    .est <- rxMemoryEstimate(.s, neq = 1L)
    expect_output(print(.est), "rxSolve\\(\\) memory estimate")
    expect_output(print(.est), "Total:")
    if (!is.na(.est$freeRamBytes) && .est$freeRamBytes > 0) {
      expect_output(print(.est), "available memory")
    }
  })

  test_that("print.rxMemoryEstimate keeps n0 under gsolve and percents to 100", {
    .s <- rxMemSummary(nobs = 500L, ndoses = 50L)
    .est <- rxMemoryEstimate(.s, neq = 3L, nlhs = 2L, npars = 4L)
    .out <- utils::capture.output(print(.est))
    .iG <- grep("gsolve \\(double buffer total\\)", .out, fixed = FALSE)
    .iN <- grep("|_ n0:", .out, fixed = TRUE)
    expect_length(.iG, 1L)
    expect_length(.iN, 1L)
    # the sub-item is printed on the line directly below its parent
    expect_equal(.iN, .iG + 1L)
    .pctOf <- function(lines) {
      as.numeric(sub(".*\\(\\s*([0-9.]+)%\\).*", "\\1", grep("%\\)", lines, value = TRUE)))
    }
    # the percentage base excludes sub-items, so the non-sub-item lines sum to 100
    expect_equal(sum(.pctOf(.out[-.iN])), 100, tolerance = 0.5)
    # and the sub-item still shows a percentage -- its own share of `total`,
    # which is what makes it readable as a piece of its parent
    .n0pct <- .pctOf(.out[.iN])
    expect_length(.n0pct, 1L)
    expect_equal(.n0pct, 100 * as.numeric(.est[["gsolve_n0"]]) / as.numeric(.est[["total"]]), tolerance = 0.05)
  })

  test_that("indOwnAlloc per-individual arrays are counted, and only when on", {
    # bolus() sets the evid_ parser flag, which is what rxSolve() defaults
    # op->indOwnAlloc to -- so the MODEL turns this on, not the method
    .push <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      cp <- center / v
      if (t > 10 && cp < 1) {
        bolus(100, 1, 0, 0, 0)
      }
    })
    .plain <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      cp <- center / v
    })
    expect_equal(rxModelVars(.push)$flags[["evid_"]], 1L)
    expect_equal(rxModelVars(.plain)$flags[["evid_"]], 0L)

    .s <- rxMemSummary(nobs = 200L, ndoses = 20L)
    .ePush <- rxMemoryEstimate(.s, model = .push)
    .ePlain <- rxMemoryEstimate(.s, model = .plain)

    # a plain model points ind->solve into gsolve's n0 region: nothing extra
    expect_equal(as.numeric(.ePlain[["indOwnAlloc"]]), 0)
    # a dose-pushing model callocs per-individual arrays ON TOP of gsolve
    expect_gt(as.numeric(.ePush[["indOwnAlloc"]]), 0)

    # exactly what rxAllocInd() callocs: neq*(nat+EVID_EXTRA_SIZE) doubles for
    # solve, 4*(nat+1) doubles for dose/ii/all_times/timeThread, 2*(nat+1) ints
    # for evid/ix, and (nd+1) ints for idose
    .neq <- 2
    .nat <- 220
    .nd <- 20
    expect_equal(
      as.numeric(.ePush[["indOwnAlloc"]]),
      .neq * (.nat + 16) * 8 + 4 * (.nat + 1) * 8 + 2 * (.nat + 1) * 4 + (.nd + 1) * 4
    )
  })

  test_that("control$indOwnAlloc overrides the model's evid_ flag", {
    .plain <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      cp <- center / v
    })
    .s <- rxMemSummary(nobs = 200L, ndoses = 20L)
    .off <- rxMemoryEstimate(.s, model = .plain, control = rxControl(indOwnAlloc = FALSE))
    .on <- rxMemoryEstimate(.s, model = .plain, control = rxControl(indOwnAlloc = TRUE))
    .dflt <- rxMemoryEstimate(.s, model = .plain, control = rxControl(indOwnAlloc = NA))
    expect_equal(as.numeric(.off[["indOwnAlloc"]]), 0)
    expect_gt(as.numeric(.on[["indOwnAlloc"]]), 0)
    # NA means "let the model decide", and this model says no
    expect_equal(as.numeric(.dflt[["indOwnAlloc"]]), 0)
    # and it moves `total`, which is the whole point -- the OOM guard reads it
    expect_gt(as.numeric(.on[["total"]]), as.numeric(.off[["total"]]))
  })

  test_that("indOwnAlloc scales with subjects and simulations", {
    .b <- function(nsub) {
      .s <- rxMemSummary(nobs = rep(100L, nsub), ndoses = rep(10L, nsub))
      as.numeric(rxMemoryEstimate(.s, neq = 2L, control = rxControl(indOwnAlloc = TRUE))[["indOwnAlloc"]])
    }
    expect_equal(.b(4L), 4 * .b(1L))

    # nsim at the component level, where it is unambiguously the simulation
    # count (rxControl(nsim=) also sets nStud, which rescales nsub)
    .c <- function(nsim) {
      unname(rxMemoryComponents_(
        neq = 2L,
        stateSize = 2L,
        nlhs = 0L,
        npars = 2L,
        neta = 0L,
        neps = 0L,
        ncov = 0L,
        nsim = nsim,
        cores = 1L,
        nMtime = 0L,
        extraCmt = 0L,
        linB = 0L,
        nLlik = 0L,
        nIndSim = 0L,
        numLinSens = 0L,
        numLin = 0L,
        nsub = 1L,
        nallTotal = 110,
        ndosesTotal = 10,
        maxAllTimes = 110,
        stiff = -1L,
        doIndLin = 0L,
        indOwnAlloc = 1L,
        sample = 0L,
        nDelayState = 0L
      )[["indOwnAlloc"]])
    }
    expect_equal(.c(3L), 3 * .c(1L))
  })

  test_that("rxMemoryEstimate scales with subject count", {
    .s1 <- rxMemSummary(nobs = rep(50L, 10L), ndoses = rep(5L, 10L))
    .s2 <- rxMemSummary(nobs = rep(50L, 100L), ndoses = rep(5L, 100L))
    .e1 <- rxMemoryEstimate(.s1, neq = 2L, npars = 3L)
    .e2 <- rxMemoryEstimate(.s2, neq = 2L, npars = 3L)
    expect_gt(.e2$total, .e1$total)
  })

  test_that("rxMemoryEstimate with compiled model", {
    skip_on_cran()
    .mod <- rxode2::rxode2({
      d/dt(depot)  <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
    })
    .s <- rxMemSummary(nobs = 100L, ndoses = 10L)
    .est <- rxMemoryEstimate(.s, model = .mod)
    expect_s3_class(.est, "rxMemoryEstimate")
    expect_gt(as.integer(.est$sizeofInd), 0L)
  })

  test_that("rxControl cores and nsim increase memory estimate", {
    .s <- rxMemSummary(nobs = 100L, ndoses = 10L)
    .base <- rxMemoryEstimate(.s, neq = 2L, npars = 3L)
    .ctrl4 <- rxControl(cores = 4L)
    .est4 <- rxMemoryEstimate(.s, neq = 2L, npars = 3L, control = .ctrl4)
    expect_gt(.est4$total, .base$total)
  })

  test_that("addDosing increases estimated output data memory", {
    .s <- rxMemSummary(nobs = 100L, ndoses = 10L)
    .base <- rxMemoryEstimate(.s, neq = 2L, nlhs = 1L)
    .ctrl <- rxControl(addDosing = TRUE)
    .dosing <- rxMemoryEstimate(.s, neq = 2L, nlhs = 1L, control = .ctrl)
    expect_gt(as.numeric(.dosing$outputData), as.numeric(.base$outputData))
  })

  test_that("rxControl omega sets neta, sigma sets neps", {
    .s <- rxMemSummary(nobs = 100L, ndoses = 10L)
    .ctrl <- rxControl(
      omega = lotri::lotri(eta.ka ~ 0.09, eta.cl ~ 0.04)
    )
    .est <- rxMemoryEstimate(.s, neq = 2L, npars = 3L, control = .ctrl)
    expect_gt(.est$gomega, 0)
  })

  test_that("rxControl nLlikAlloc raises nLlik floor", {
    .s <- rxMemSummary(nobs = 100L, ndoses = 10L)
    .base <- rxMemoryEstimate(.s, neq = 2L, nLlik = 1L)
    .ctrl <- rxControl(nLlikAlloc = 5L)
    .est <- rxMemoryEstimate(.s, neq = 2L, nLlik = 1L, control = .ctrl)
    expect_gt(.est$total, .base$total)
  })

  test_that("rxControl nSub overrides data subject count per study", {
    .s <- rxMemSummary(nobs = rep(100L, 5L), ndoses = rep(10L, 5L))
    .base <- rxMemoryEstimate(.s, neq = 2L)
    .ctrl <- rxControl(nSub = 50L)
    .est <- rxMemoryEstimate(.s, neq = 2L, control = .ctrl)
    expect_equal(.est$effectiveSubs, 50L)
  })

  test_that("rxControl nSub and nStud multiply: nSub overrides data subjects", {
    .s <- rxMemSummary(nobs = rep(100L, 5L), ndoses = rep(10L, 5L))
    .ctrl <- rxControl(nSub = 10L, nStud = 5L)
    .est <- rxMemoryEstimate(.s, neq = 2L, control = .ctrl)
    expect_equal(.est$effectiveSubs, 50L)
  })

  test_that("rxControl nSub=1 leaves subject count data-derived", {
    .s <- rxMemSummary(nobs = rep(100L, 5L), ndoses = rep(10L, 5L))
    .ctrl <- rxControl(nSub = 1L)
    .est <- rxMemoryEstimate(.s, neq = 2L, control = .ctrl)
    expect_equal(.est$effectiveSubs, 5L)
  })

  test_that("rxControl nStud multiplies data subject count", {
    .s <- rxMemSummary(nobs = rep(100L, 5L), ndoses = rep(10L, 5L))
    .base <- rxMemoryEstimate(.s, neq = 2L)
    .ctrl <- rxControl(nStud = 100L)
    .est <- rxMemoryEstimate(.s, neq = 2L, control = .ctrl)
    expect_equal(.est$effectiveSubs, 500L)
    expect_gt(.est$total, .base$total)
  })

  test_that("rxControl nStud with 1-subject dataset scales correctly", {
    .s <- rxMemSummary(nobs = 100L, ndoses = 10L)
    .base <- rxMemoryEstimate(.s, neq = 2L)
    .ctrl <- rxControl(nStud = 100L)
    .est <- rxMemoryEstimate(.s, neq = 2L, control = .ctrl)
    expect_equal(.est$effectiveSubs, 100L)
    expect_gt(.est$total, .base$total)
  })

  test_that("event-indexed buffers scale with nSub/nStud/nsim", {
    # `nsub`/`nsim` mean to the components what they mean in rxData.cpp: nSub
    # replicates subjects WITHIN a simulation, so it grows rx->nall (and with
    # it gall_times/gevid); nStud replicates the simulation, so it grows n0 and
    # the extra-sim copies in gall_timesS instead.  Either way the ODE state
    # matrix has to grow -- it did not before, by a factor of the replicate
    # count, which is the direction that makes the OOM guard useless.
    .s <- rxMemSummary(nobs = 100L, ndoses = 10L) # 1 subject, 110 events
    .b <- rxMemoryEstimate(.s, neq = 2L)
    .g <- function(ctrl) rxMemoryEstimate(.s, neq = 2L, control = ctrl)
    .nStud <- .g(rxControl(nStud = 100L))
    .nSub <- .g(rxControl(nSub = 100L))
    .nsim <- .g(rxControl(nsim = 100L))

    for (.e in list(.nStud, .nSub, .nsim)) {
      expect_equal(as.integer(.e[["effectiveSubs"]]), 100L)
      # the ODE state output matrix is 100 individuals' worth in every form
      expect_equal(as.numeric(.e[["gsolve_n0"]]), 100 * as.numeric(.b[["gsolve_n0"]]))
      # so are the per-individual arrays
      expect_equal(as.numeric(.e[["gpars"]]), 100 * as.numeric(.b[["gpars"]]))
      expect_equal(as.numeric(.e[["inds_global"]]), 100 * as.numeric(.b[["inds_global"]]))
      expect_equal(as.numeric(.e[["ordId"]]), 100 * as.numeric(.b[["ordId"]]))
    }

    # nSub grows the event table of one simulation ...
    expect_equal(as.numeric(.nSub[["gall_times"]]), 100 * as.numeric(.b[["gall_times"]]))
    expect_equal(as.numeric(.nSub[["gevid"]]), 100 * as.numeric(.b[["gevid"]]))
    expect_equal(as.numeric(.nSub[["gall_timesS"]]), 0)
    # ... while nStud leaves it alone and pays for the replicates in
    # gall_timesS: per replicate, the records and a guard slot per subject
    expect_equal(as.numeric(.nStud[["gall_times"]]), as.numeric(.b[["gall_times"]]))
    expect_equal(as.numeric(.nStud[["gall_timesS"]]), 2 * 99 * (110 + 1) * 8)
    # rxControl(nsim=) is just the nStud form spelled differently
    expect_equal(as.numeric(.nsim[["total"]]), as.numeric(.nStud[["total"]]))
  })

  test_that("gall_timesS counts the own dose records as they are allocated", {
    .m <- rxode2("d/dt(central) = -0.15 * central
                  rate(central) = 30")
    .gs <- function(ev, ...) {
      as.numeric(rxMemoryEstimate(ev, model = .m, control = rxControl(...))[["gall_timesS"]])
    }
    .one <- et(amt = 100, rate = -1, cmt = "central") |> et(1:5)
    .rows <- do.call(
      rbind,
      lapply(1:4, function(i) {
        cbind(id = i, as.data.frame(.one))
      })
    )
    # 6 records per subject; own rows: the first simulation needs no block
    expect_equal(.gs(.rows, nStud = 3L), 2 * 2 * (24 + 4) * 8)
    expect_equal(.gs(.rows), 0)
    # subjects of an et(id=) group share, so the first simulation has a block too
    .grp <- et(.one, id = 1:4)
    expect_equal(.gs(.grp, nStud = 3L), 2 * 3 * (24 + 4) * 8)
    expect_equal(.gs(.grp), 2 * 1 * (24 + 4) * 8)
    # a large event table keeps its records in its groups only
    expect_equal(.gs(et(.one, id = 1:300)), 2 * 300 * (6 + 1) * 8)
    # doses only: rxSolve() adds the observation times
    .doses <- et(amt = 100, rate = -1, cmt = "central") |> et(id = 1:4)
    .est <- rxMemoryEstimate(.doses, model = .m)
    expect_equal(as.numeric(.est$gall_timesS), 2 * 4 * (201 + 1) * 8)
    # a bolus the model splits into a modeled infusion
    .split <- rxode2("dur(inf) = 2
                      splitInfusionBolus(src, inf, bol)
                      d/dt(src) = -0.1 * src
                      d/dt(inf) = -0.1 * inf
                      d/dt(bol) = -0.1 * bol")
    .ev <- et(amt = 100, cmt = "src") |> et(1:5) |> et(id = 1:4)
    expect_equal(as.numeric(rxMemoryEstimate(.ev, model = .split)$gall_timesS), 2 * (24 + 4) * 8)
    # no records at all
    .none <- .rxMemOwnRecords(as.data.frame(.ev)[0, ], FALSE, 1, FALSE, 0, TRUE)
    expect_equal(.none, 0)
    expect_no_error(suppressWarnings(rxMemoryEstimate(as.data.frame(.ev)[0, ], model = .split)))
    # classed rate and evid columns
    expect_true(.rxMemHasModeledDose(data.frame(evid = 1, rate = rxRateDur(-1))))
    expect_true(.rxMemHasModeledDose(data.frame(evid = rxEvid(90101))))
    # the modeled rate (9) and duration (8) flags are the only ones that count,
    # whatever else the internal evid carries
    for (.r in 0:9) {
      expect_equal(
        .rxMemHasModeledDose(data.frame(evid = c(0, 1, .r * 10000 + 101, NA))),
        .r == 8 || .r == 9
      )
    }
    # nothing to decode: no internal evid, no evid column, no numeric evid
    expect_false(.rxMemHasModeledDose(data.frame(evid = c(0, 1, 2, 3, 4))))
    expect_false(.rxMemHasModeledDose(data.frame(evid = c(NA_real_, NA_real_))))
    expect_false(.rxMemHasModeledDose(data.frame(evid = numeric(0))))
    expect_false(.rxMemHasModeledDose(data.frame(time = 1:3)))
    expect_false(.rxMemHasModeledDose(data.frame(evid = c("1", "2"))))
    # a rate or duration column rules in only -1 and -2
    expect_true(.rxMemHasModeledDose(data.frame(evid = 1, dur = -2)))
    expect_false(.rxMemHasModeledDose(data.frame(evid = 1, rate = c(0, 5, NA))))
    expect_false(.rxMemHasModeledDose(data.frame(evid = 1, rate = c(0, -10))))
    # one subject shares nothing in the first simulation
    .big <- et(amt = 100, rate = -1, cmt = "central") |> et(seq(0.1, 150, by = 0.1))
    expect_equal(.gs(.big, nStud = 3L), 2 * 2 * (1501 + 1) * 8)
    # a modeled duration in the dur column, and classic modeled evids
    .dur <- data.frame(time = 0:2, evid = c(1, 0, 0), amt = c(10, NA, NA), dur = c(-2, 0, 0))
    expect_equal(.gs(.dur, nStud = 3L), 2 * 2 * (3 + 1) * 8)
    .classic <- data.frame(time = c(0, 0, 1), evid = c(90101, 70101, 0), amt = c(10, 10, NA))
    expect_equal(.gs(.classic, nSub = 5L), 2 * 5 * (3 + 1) * 8)
    .classic$evid[1:2] <- 10101
    expect_equal(.gs(.classic, nStud = 3L), 0)
    # nothing is copied without a modeled dose, or with own arrays per subject
    expect_equal(.gs(et(et(amt = 100) |> et(1:5), id = 1:4), nStud = 3L), 0)
    expect_equal(.gs(.grp, nStud = 3L, indOwnAlloc = TRUE), 0)
  })

  test_that("nSub and nStud compose", {
    .s <- rxMemSummary(nobs = rep(100L, 5L), ndoses = rep(10L, 5L))
    .e <- rxMemoryEstimate(.s, neq = 2L, control = rxControl(nSub = 10L, nStud = 5L))
    .b <- rxMemoryEstimate(.s, neq = 2L)
    expect_equal(as.integer(.e[["effectiveSubs"]]), 50L)
    # 50 individuals against the data's 5
    expect_equal(as.numeric(.e[["gsolve_n0"]]), 10 * as.numeric(.b[["gsolve_n0"]]))
    expect_equal(as.numeric(.e[["inds_global"]]), 10 * as.numeric(.b[["inds_global"]]))
    # 10 subjects per simulation against the data's 5
    expect_equal(as.numeric(.e[["gall_times"]]), 2 * as.numeric(.b[["gall_times"]]))
  })

  test_that("ordId is sized by individuals, not events", {
    # rxData.cpp: malloc(rx->nsub * rx->nsim * sizeof(int))
    .s <- rxMemSummary(nobs = rep(100L, 7L), ndoses = rep(10L, 7L))
    .e <- rxMemoryEstimate(.s, neq = 2L)
    expect_equal(as.numeric(.e[["ordId"]]), 7 * 4)
  })

  test_that("gSampleCov is charged only when resample asks for it", {
    .s <- rxMemSummary(nobs = rep(100L, 4L), ndoses = rep(10L, 4L))
    .off <- rxMemoryEstimate(.s, neq = 2L, ncov = 3L)
    .on <- rxMemoryEstimate(.s, neq = 2L, ncov = 3L, control = rxControl(resample = "WT"))
    expect_equal(as.numeric(.off[["gSampleCov"]]), 0)
    expect_equal(as.numeric(.on[["gSampleCov"]]), 3 * 4 * 1 * 4)
    # ncov * nsub * nsim: with nsim left at 1 the nsim factor is invisible, so
    # pin it with a replicate count too
    .onStud <- rxMemoryEstimate(.s, neq = 2L, ncov = 3L, control = rxControl(resample = "WT", nStud = 10L))
    expect_equal(as.numeric(.onStud[["gSampleCov"]]), 3 * 4 * 10 * 4)
  })

  test_that("huge event counts do not overflow to NA", {
    # integer sum() returns NA past 2^31, and a solve that big is exactly the
    # one this estimate exists to size
    .s <- rxMemSummary(nobs = rep(0L, 4L), ndoses = rep(1073741824L, 4L))
    .e <- rxMemoryEstimate(.s, neq = 1L)
    expect_true(is.finite(as.numeric(.e[["total"]])))
    expect_gt(as.numeric(.e[["total"]]), 2^31)
  })

  test_that("delay() models are charged for the per-individual dense history", {
    .dde <- rxode2({
      d/dt(a) <- -a * delay(a, 1)
    })
    .ode <- rxode2({
      d/dt(a) <- -a * a
    })
    expect_equal(rxModelVars(.dde)$flags[["hasDelay"]], 1L)
    expect_equal(rxModelVars(.ode)$flags[["hasDelay"]], 0L)
    expect_equal(.rxMemNDelayState(rxModelVars(.dde)), 1L)
    expect_equal(.rxMemNDelayState(rxModelVars(.ode)), 0L)

    .s <- rxMemSummary(nobs = rep(100L, 3L), ndoses = rep(10L, 3L))
    .eD <- rxMemoryEstimate(.s, model = .dde)
    .eO <- rxMemoryEstimate(.s, model = .ode)
    expect_equal(as.numeric(.eO[["delayHist"]]), 0)
    # a bound, not a mirror: capacity doubles from 256 to at least the busiest
    # individual's event count, stride 8*nDelayState+3, once per individual
    expect_equal(as.numeric(.eD[["delayHist"]]), 3 * 256 * (8 * 1 + 3) * 8)
    expect_gt(as.numeric(.eD[["total"]]), as.numeric(.eO[["total"]]))
  })

  test_that("the delay history bound follows the doubling past 256", {
    # 300 events per individual pushes the capacity to the next power of two
    .s <- rxMemSummary(nobs = 290L, ndoses = 10L)
    .dde <- rxode2({
      d/dt(a) <- -a * delay(a, 1)
    })
    .e <- rxMemoryEstimate(.s, model = .dde)
    expect_equal(as.numeric(.e[["delayHist"]]), 512 * (8 * 1 + 3) * 8)
  })

  test_that("linCmtRateHist is charged at numLin wide, and only when numLin > 0", {
    .s <- rxMemSummary(nobs = rep(100L, 2L), ndoses = rep(10L, 2L))
    .off <- rxMemoryEstimate(.s, neq = 2L)
    .on <- rxMemoryEstimate(.s, neq = 2L, numLin = 3L)
    expect_equal(as.numeric(.off[["linCmtRateHist"]]), 0)
    # capacity doubles from 64 to at least 110 -> 128, width numLin
    expect_equal(as.numeric(.on[["linCmtRateHist"]]), 2 * 128 * 3 * 8)
  })

  test_that("gEtaPre charges the pre-generated eta draws", {
    # rxPreGenEta() mallocs nsim*nsub*neta doubles up front whenever the model
    # has etas and a nonzero omega
    .s <- rxMemSummary(nobs = rep(100L, 4L), ndoses = rep(10L, 4L))
    .none <- rxMemoryEstimate(.s, neq = 2L)
    .om <- lotri::lotri(eta.ka ~ 0.09, eta.cl ~ 0.04)
    .eta <- rxMemoryEstimate(.s, neq = 2L, control = rxControl(omega = .om))
    expect_equal(as.numeric(.none[["gEtaPre"]]), 0)
    expect_equal(as.numeric(.eta[["gEtaPre"]]), 4 * 1 * 2 * 8)
    # and it follows the replicate count, like every other per-individual cost
    .studs <- rxMemoryEstimate(.s, neq = 2L, control = rxControl(omega = .om, nStud = 10L))
    expect_equal(as.numeric(.studs[["gEtaPre"]]), 10 * as.numeric(.eta[["gEtaPre"]]))
  })

  test_that("rxMemoryEstimate accepts serialized state files and bundles", {
    skip_on_cran()
    .mod <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(centr) <- ka * depot - cl / v * centr
      cp <- centr / v
    })
    .theta <- c(ka = 1.5, cl = 10, v = 50)
    .ev <- eventTable()
    .ev$add.dosing(dose = 100, nbr.doses = 2, dosing.interval = 12)
    .ev$add.sampling(c(0, 1, 2, 12, 13, 24))
    .ev <- et(.ev, id = 1:4)
    .stateFile <- tempfile(fileext = ".rxbin")
    rxSolve(.mod, .theta, .ev, serializeFile = .stateFile)
    .bundle <- .rxReadStateBundle(.stateFile)

    .fromFile <- rxMemoryEstimate(.stateFile, model = .mod)
    .fromBundle <- rxMemoryEstimate(.bundle, model = .mod)
    .fromEvents <- rxMemoryEstimate(.bundle$events, model = .mod)

    expect_equal(as.numeric(.fromFile$total), as.numeric(.fromEvents$total))
    expect_equal(as.numeric(.fromBundle$total), as.numeric(.fromEvents$total))
    expect_equal(as.numeric(.fromFile$outputData), as.numeric(.fromEvents$outputData))
    expect_equal(as.numeric(.fromBundle$outputData), as.numeric(.fromEvents$outputData))
  })

  test_that("rxMemoryEstimate accepts rxSolve objects", {
    skip_on_cran()
    .mod <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(centr) <- ka * depot - cl / v * centr
      cp <- centr / v
    })
    .theta <- c(ka = 1.5, cl = 10, v = 50)
    .ev <- eventTable()
    .ev$add.dosing(dose = 100, nbr.doses = 2, dosing.interval = 12)
    .ev$add.sampling(c(0, 1, 2, 12, 13, 24))
    .ev <- et(.ev, id = 1:4)
    .solved <- rxSolve(.mod, .theta, .ev)
    .env <- attr(class(.solved), ".rxode2.env")
    .fromSolve <- rxMemoryEstimate(.solved, model = .mod)
    .fromEvents <- rxMemoryEstimate(.env$.args.events, model = .mod, control = .env$.args)

    expect_equal(as.numeric(.fromSolve$total), as.numeric(.fromEvents$total))
    expect_equal(as.numeric(.fromSolve$outputData), as.numeric(.fromEvents$outputData))
  })

  test_that("rxMemoryEstimate infers control defaults from rxSolve objects", {
    skip_on_cran()
    .mod <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(centr) <- ka * depot - cl / v * centr
      cp <- centr / v
    })
    .theta <- c(ka = 1.5, cl = 10, v = 50)
    .ev <- eventTable()
    .ev$add.dosing(dose = 100, nbr.doses = 2, dosing.interval = 12)
    .ev <- et(.ev, id = 1:4)
    .solved <- rxSolve(.mod, .theta, .ev, from = 0, to = 24, by = 12, nsim = 3)
    .env <- attr(class(.solved), ".rxode2.env")

    .fromSolve <- rxMemoryEstimate(.solved, model = .mod)
    .fromEvents <- rxMemoryEstimate(.env$.args.events, model = .mod, control = .env$.args)

    expect_equal(.fromSolve$effectiveSubs, .fromEvents$effectiveSubs)
    expect_equal(as.numeric(.fromSolve$total), as.numeric(.fromEvents$total))
    expect_equal(as.numeric(.fromSolve$gall_times), as.numeric(.fromEvents$gall_times))
  })

  test_that("rxMemoryEstimate explicit control overrides rxSolve defaults", {
    skip_on_cran()
    .mod <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(centr) <- ka * depot - cl / v * centr
      cp <- centr / v
    })
    .theta <- c(ka = 1.5, cl = 10, v = 50)
    .ev <- eventTable()
    .ev$add.dosing(dose = 100, nbr.doses = 2, dosing.interval = 12)
    .ev <- et(.ev, id = 1:4)
    .solved <- rxSolve(.mod, .theta, .ev, from = 0, to = 24, by = 12, nsim = 3)
    .env <- attr(class(.solved), ".rxode2.env")

    .override <- rxControl(from = 0, to = 24, by = 12, nsim = 1)
    .fromSolveDefault <- rxMemoryEstimate(.solved, model = .mod)
    .fromSolveOverride <- rxMemoryEstimate(.solved, model = .mod, control = .override)
    .fromEventsOverride <- rxMemoryEstimate(.env$.args.events, model = .mod, control = .override)

    expect_equal(.fromSolveOverride$effectiveSubs, .fromEventsOverride$effectiveSubs)
    expect_equal(as.numeric(.fromSolveOverride$total), as.numeric(.fromEventsOverride$total))
    expect_equal(as.numeric(.fromSolveOverride$gall_times), as.numeric(.fromEventsOverride$gall_times))
    expect_false(isTRUE(all.equal(as.numeric(.fromSolveOverride$total), as.numeric(.fromSolveDefault$total))))
  })

  test_that("rxMemoryEstimate file/bundle/rxSolve parity for same dose-only grouped solve", {
    skip_on_cran()
    .mod <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(centr) <- ka * depot - cl / v * centr
      cp <- centr / v
    })
    .theta <- c(ka = 1.5, cl = 10, v = 50)
    .ev <- eventTable()
    .ev$add.dosing(dose = 100, nbr.doses = 2, dosing.interval = 12)
    .ev <- et(.ev, id = 1:4)
    .ctrl <- rxControl(from = 0, to = 24, by = 12)
    .stateFile <- tempfile(fileext = ".rxbin")

    rxSolve(.mod, .theta, .ev, serializeFile = .stateFile)
    .bundle <- .rxReadStateBundle(.stateFile)
    .solved <- rxSolve(.mod, .theta, .ev)

    .fromFile <- rxMemoryEstimate(.stateFile, model = .mod, control = .ctrl)
    .fromBundle <- rxMemoryEstimate(.bundle, model = .mod, control = .ctrl)
    .fromSolve <- rxMemoryEstimate(.solved, model = .mod, control = .ctrl)

    expect_equal(as.numeric(.fromFile$total), as.numeric(.fromBundle$total))
    expect_equal(as.numeric(.fromFile$total), as.numeric(.fromSolve$total))
    expect_equal(as.numeric(.fromFile$gall_times), as.numeric(.fromBundle$gall_times))
    expect_equal(as.numeric(.fromFile$gall_times), as.numeric(.fromSolve$gall_times))
  })

  # --- method="indLin" ---------------------------------------------------------
  # What a matExp() model costs depends on which of the four drivers it runs:
  # a pure matrix exponential holds one rate matrix, while true inductive
  # linearization iterates and carries a Jacobian, P(h) and its inverse too.
  # Both are per THREAD, so they grew with rxode2#1216 making indLin parallel.

  .memOde <- suppressMessages(rxode2(paste0(
    "d/dt(depot) = -ka*depot\nd/dt(central) = ka*depot - ke*central\n")))
  .memPure <- suppressMessages(rxode2(paste("matExp()", "cmt(depot)", "cmt(central)",
                                            "k_depot_central = ka",
                                            "k_central_output = ke", sep = "\n")))
  .memFree <- suppressMessages(rxode2(paste("matExp()", "cmt(depot)", "cmt(central)",
                                            "k_depot_central = ka",
                                            "k_central_output = ke",
                                            "indLin(central) <- kin", sep = "\n")))
  .memIl <- suppressMessages(rxode2(rxToIndLin(paste0(
    "d/dt(depot) = -ka*depot\n",
    "d/dt(central) = ka*depot - vmax*(central/v)/(km + central/v)\n"))))
  .memEv <- as.data.frame(et(amt = 100, cmt = "depot") |> et(seq(0, 24, by = 1)) |> et(id = 1:100))

  test_that(".rxMemDoIndLin names the driver the model will run", {
    expect_equal(.rxMemDoIndLin(rxModelVars(.memOde)), 0L) # not a matExp model
    expect_equal(.rxMemDoIndLin(rxModelVars(.memPure)), 1L) # pure matrix exponential
    expect_equal(.rxMemDoIndLin(rxModelVars(.memFree)), 2L) # + state-free forcing
    expect_equal(.rxMemDoIndLin(rxModelVars(.memIl)), 4L) # inductive linearization
  })

  test_that("an ODE model is charged nothing for indLin", {
    .e <- rxMemoryEstimate(.memEv, model = .memOde, control = rxControl(cores = 4L, method = "liblsoda"))
    expect_equal(as.numeric(.e$indLinExpCache), 0)
    expect_equal(as.numeric(.e$indLinWork), 0)
  })

  test_that("a matExp() model is charged even when the control says otherwise", {
    # rxSolve() force-selects method 3 for any matExp() model, so the control
    # cannot veto the allocation.
    .e <- rxMemoryEstimate(.memEv, model = .memPure, control = rxControl(cores = 4L, method = "liblsoda"))
    expect_gt(as.numeric(.e$indLinExpCache), 0)
    expect_gt(as.numeric(.e$indLinWork), 0)
  })

  test_that("the indLin estimate grows with the driver's augmented dimension", {
    .est <- function(m) {
      rxMemoryEstimate(.memEv, model = m, control = rxControl(cores = 4L))
    }
    .pure <- .est(.memPure)
    .free <- .est(.memFree)
    # The forcing can be nonzero in every compartment, so meOnly() augments
    # further than a bolus does.
    expect_gt(as.numeric(.free$indLinExpCache), as.numeric(.pure$indLinExpCache))
    # The iterating driver holds far more scratch than the fixed grid.
    expect_gt(as.numeric(.est(.memIl)$indLinWork), as.numeric(.pure$indLinWork))
  })

  test_that("indLinWork matches the scratch formula exactly", {
    # the sum-identity test below would pass with indLinWork stuck at 0, so pin
    # the absolute bytes: cores * (sq + vec) * 8, with the fixed-grid driver
    # holding meOnly()'s rate matrix and its augmented exponential (m = 2*neq
    # for the state-free forcing) and the iterating one holding the Jacobian,
    # P(h), its inverse, the ramp and the Richardson table
    .neq <- length(rxModelVars(.memPure)$state)
    .m <- .neq + 1 # doIndLin 1: augmented while infusing
    .e <- rxMemoryEstimate(.memEv, model = .memPure, control = rxControl(cores = 4L))
    expect_equal(as.numeric(.e[["indLinWork"]]), 4 * ((.neq * .neq + 2 * .m * .m) + 4 * .neq) * 8)
    # and it is per thread
    .e1 <- rxMemoryEstimate(.memEv, model = .memPure, control = rxControl(cores = 1L))
    expect_equal(as.numeric(.e[["indLinWork"]]), 4 * as.numeric(.e1[["indLinWork"]]))
  })

  test_that("the indLin estimate is per thread, not per subject", {
    .cache <- function(nc) {
      as.numeric(rxMemoryEstimate(.memEv, model = .memIl, control = rxControl(cores = nc))$indLinExpCache)
    }
    expect_equal(.cache(4L), 4 * .cache(1L))
    expect_equal(.cache(8L), 8 * .cache(1L))
  })

  test_that("indLin components are included in the total", {
    .e <- rxMemoryEstimate(.memEv, model = .memIl, control = rxControl(cores = 4L))
    .meta <- c("total", "sizeofInd", "rxLlikSaveSize", "ramBytes", "freeRamBytes", "effectiveSubs")
    .comps <- .e[!names(.e) %in% c(.meta, names(.rxMemSubItems))]
    expect_true("indLinExpCache" %in% names(.comps))
    expect_true("indLinWork" %in% names(.comps))
    expect_equal(as.numeric(.e$total), sum(vapply(.comps, as.numeric, numeric(1))))
  })

  test_that("the exponential cache stops being charged once it stops caching", {
    # matrixExpCached() skips the cache above RX_INDLIN_EXPCACHE_MAXN2 (a
    # 128-row operand), so the estimate has to fall off the same cliff rather
    # than growing without bound.  The iterating driver reaches it at 3*neq.
    .cache <- function(neq, doIndLin) {
      unname(rxMemoryComponents_(
        neq = neq,
        stateSize = neq,
        nlhs = 0L,
        npars = neq,
        neta = 0L,
        neps = 0L,
        ncov = 0L,
        nsim = 1L,
        cores = 4L,
        nMtime = 0L,
        extraCmt = 0L,
        linB = 0L,
        nLlik = 0L,
        nIndSim = 0L,
        numLinSens = 0L,
        numLin = 0L,
        nsub = 10L,
        nallTotal = 100,
        ndosesTotal = 10,
        maxAllTimes = 10,
        stiff = 3L,
        doIndLin = doIndLin,
        indOwnAlloc = 0L,
        sample = 0L,
        nDelayState = 0L
      )[["indLinExpCache"]])
    }
    expect_gt(.cache(42L, 3L), .cache(10L, 3L)) # 3*42 = 126, still cached
    expect_lt(.cache(43L, 3L), .cache(42L, 3L)) # 3*43 = 129, over the cap
    expect_lt(.cache(128L, 1L), .cache(127L, 1L)) # pure matExp: neq+1
  })

  test_that("a GPU method's per-slot memory is in the estimate (rxMemoryGpuComponents_)", {
    .m <- rxode2({
      d / dt(depot) <- -ka * depot
      d / dt(center) <- ka * depot - cl / v * center
      cp <- center / v
    })
    .ev <- as.data.frame(et(amt = 100, ii = 12, addl = 2) |> et(seq(0, 24, by = 4)) |> et(id = 1:2000))
    .gpuNames <- c("gpuHostWork", "gpuHostState", "gpuSlotWork", "gpuStage")
    .host <- rxMemoryEstimate(.ev, model = .m, control = rxControl(method = "t54", cores = 2L))
    expect_false(any(.gpuNames %in% names(.host)))
    expect_null(attr(.host, "gpuDeviceBytes"))
    expect_gt(as.numeric(.host$extraDosing), 0)
    .gpu <- rxMemoryEstimate(
      .ev,
      model = .m,
      control = rxControl(method = "gpuT54", gpuBackend = "cpu", gpuBatch = 512L, cores = 2L)
    )
    expect_true(all(.gpuNames %in% names(.gpu)))
    expect_gt(as.numeric(.gpu$gpuHostWork), 0)
    expect_gt(as.numeric(.gpu$gpuHostState), 0)
    .meta <- c("total", "sizeofInd", "rxLlikSaveSize", "ramBytes", "freeRamBytes", "effectiveSubs")
    .comps <- .gpu[!names(.gpu) %in% c(.meta, "gsolve_n0")]
    expect_equal(as.numeric(.gpu$total), sum(vapply(.comps, as.numeric, numeric(1))))
    ## the solve runs with op->cores set to the batch: per-thread pools scale with it
    expect_gt(as.numeric(.gpu$extraDosing), as.numeric(.host$extraDosing))
    ## the bytes follow the layout the solve allocates with
    .dims <- c(512L, 2L, 3L, 1L, 0L, 0L, 0L, 1L, 4L, 6L, 10L, 2L, 3L, 4L, 0L, -1L)
    .a <- rxMemoryGpuComponents_(.dims, 0L, 1L, 2L)
    .dims2 <- .dims
    .dims2[1] <- 1024L
    .b <- rxMemoryGpuComponents_(.dims2, 0L, 1L, 2L)
    expect_equal(.b[["gpuHostWork"]], 2 * .a[["gpuHostWork"]])
    expect_gt(.b[["gpuDevice"]], .a[["gpuDevice"]])
    expect_equal(.a[["gpuHostState"]], 0)
    expect_gt(rxMemoryGpuComponents_(.dims, 0L, 0L, 2L)[["gpuHostState"]], 0)
    expect_lt(rxMemoryGpuComponents_(.dims, 1L, 1L, 2L)[["gpuDevice"]], .a[["gpuDevice"]])
    ## timelines (RXG_D_NROW > 0): their rows on the host and the device
    expect_equal(.a[["gpuTimeline"]], 0)
    .dims3 <- .dims
    .dims3[15] <- 8192L
    .c <- rxMemoryGpuComponents_(.dims3, 0L, 1L, 2L)
    ## a row: (2 neq + rd + 2 npar + nlhs) doubles and (ri + neq) ints; and
    ## the slots' offsets
    expect_equal(.c[["gpuTimeline"]], 8192 * ((2 * 2 + 4 + 2 * 3 + 1) * 8 + (6 + 2) * 4) + 513 * 4)
    expect_gt(.c[["gpuDevice"]], .a[["gpuDevice"]])
    ## the largest single device buffer, checked against the device's
    ## CL_DEVICE_MAX_MEM_ALLOC_SIZE
    .big <- attr(.a, "gpuDeviceMaxBuffer")
    expect_gt(.big, 0)
    expect_lt(.big, .a[["gpuDevice"]])
    expect_equal(attr(.b, "gpuDeviceMaxBuffer"), 2 * .big)
    expect_error(.rxGpuCheckDeviceMem0(.a[["gpuDevice"]], c(1e12, .big - 1), 1L, 512L, .big), "at most")
    expect_true(.rxGpuCheckDeviceMem0(.a[["gpuDevice"]], c(1e12, .big), 1L, 512L, .big))
    expect_false(.rxGpuCheckDeviceMem0(.a[["gpuDevice"]], c(1e12, .big - 1), 1L, 512L, .big, stop = FALSE))
    expect_error(.rxGpuCheckDeviceMem0(1e12, c(1e12, NA), 1L, 512L, .big), "device memory")
  })

  test_that("the out-of-memory chunk size sizes a GPU method's slot buffers per chunk (#1988)", {
    .m <- rxode2({
      d / dt(depot) <- -ka * depot
      d / dt(center) <- ka * depot - cl / v * center
      cp <- center / v
    })
    .ev <- as.data.frame(et(amt = 100, ii = 12, addl = 2) |> et(seq(0, 24, by = 4)) |> et(id = 1:2000))
    .ctl <- rxControl(method = "gpuT54", gpuBackend = "cpu", gpuBatch = 512L, cores = 2L)
    .est <- rxMemoryEstimate(.ev, model = .m, control = .ctl)
    .gpuNames <- c("gpuHostWork", "gpuHostState", "gpuSlotWork", "gpuStage")
    ## the names .rxOomChunkSize() takes off the top are the estimate's own
    expect_true(all(c("extraDosing", .gpuNames) %in% names(.est)))
    expect_equal(attr(.est, "gpuBatch"), 512L)
    .fixedOf <- function(e) {
      .nm <- c(
        "indLinExpCache",
        "indLinWork",
        "ros4Work",
        "sensBlkWork",
        "extraDosing",
        .gpuNames,
        "subjConst",
        "gInfusionRate",
        "invCdfMemo",
        "adjointWork",
        "adjointSsState",
        "gomega",
        "gsigma"
      )
      sum(vapply(e[intersect(names(e), .nm)], as.numeric, numeric(1)))
    }
    ## memory a chunk of n subjects needs: its slot buffers are sized for n
    .need <- function(n) {
      .c <- .ctl
      .c$gpuBatch <- n
      .e <- rxMemoryEstimate(.ev, model = .m, control = .c)
      .fixed <- .fixedOf(.e)
      .fixed + n * (as.numeric(.e$total) - .fixed) / .e$effectiveSubs
    }
    ## the full batch's slot buffers alone exceed the free RAM, yet a chunk of
    ## fewer subjects, with fewer slots, fits
    .free <- as.numeric(.est$gpuHostWork)
    local_mocked_bindings(.getFreeRamBytes = function() .free)
    .n <- .rxOomChunkSize(.m, .ev, .ctl)
    expect_gt(.n, 1L)
    expect_lt(.n, 512L)
    expect_lte(.need(.n), 0.8 * .free)
    expect_gt(.need(.n + 1L), 0.8 * .free)
    ## with no RAM to spare, one subject at a time
    .free <- 1
    expect_equal(.rxOomChunkSize(.m, .ev, .ctl), 1L)
    ## each subject of nsim = 4 is 4 solves, so 4 slots
    .ctl4 <- .ctl
    .ctl4$nsim <- 4L
    .need4 <- function(n) {
      .c <- .ctl4
      .c$gpuBatch <- 4L * n
      .e <- rxMemoryEstimate(.ev, model = .m, control = .c)
      .fixed <- .fixedOf(.e)
      .fixed + n * (as.numeric(.e$total) - .fixed) / .e$effectiveSubs
    }
    .free <- as.numeric(.est$gpuHostWork)
    expect_equal(attr(rxMemoryEstimate(.ev, model = .m, control = .ctl4), "gpuSolves"), 8000)
    .n4 <- .rxOomChunkSize(.m, .ev, .ctl4)
    expect_gt(.n4, 1L)
    expect_lt(.n4, 128L)
    expect_lte(.need4(.n4), 0.8 * .free)
    expect_gt(.need4(.n4 + 1L), 0.8 * .free)
    ## at or above gpuBatch the slot buffers stay fixed at gpuBatch slots
    .free <- 1e12
    .fixed <- .fixedOf(.est)
    expect_equal(
      .rxOomChunkSize(.m, .ev, .ctl),
      as.integer(floor((0.8 * .free - .fixed) / ((as.numeric(.est$total) - .fixed) / .est$effectiveSubs)))
    )
  })

  test_that("the automatic chunk size shares the free RAM among parallel daemons (#1970)", {
    .m <- rxode2({
      d / dt(depot) <- -ka * depot
      d / dt(center) <- ka * depot - cl / v * center
      cp <- center / v
    })
    .ev <- as.data.frame(et(amt = 100, ii = 12, addl = 2) |> et(seq(0, 24, by = 4)) |> et(id = 1:2000))
    .ctl <- rxControl(cores = 1L)
    local_mocked_bindings(.getFreeRamBytes = function() 1e9)
    .serial <- .rxOomChunkSize(.m, .ev, .ctl)
    .par <- .rxOomChunkSize(.m, .ev, .ctl, nDaemons = 4L, daemonOverhead = 0)
    expect_gt(.serial, 1L)
    ## four daemons at once together stay within the serial chunk's RAM
    expect_lte(.par, .serial %/% 4L + 1L)
    ## each daemon's own R session is taken off its share
    .over <- .rxOomChunkSize(.m, .ev, .ctl, nDaemons = 4L, daemonOverhead = 100e6)
    expect_lt(.over, .par)
    ## no room left after the session overhead: one subject at a time
    expect_equal(.rxOomChunkSize(.m, .ev, .ctl, nDaemons = 4L, daemonOverhead = 1e9), 1L)
    ## no daemons: unchanged
    expect_equal(.rxOomChunkSize(.m, .ev, .ctl, nDaemons = 0L), .serial)
    ## the default per-daemon overhead leaves room on a larger machine
    local_mocked_bindings(.getFreeRamBytes = function() 8e9)
    .def <- .rxOomChunkSize(.m, .ev, .ctl, nDaemons = 4L)
    expect_gt(.def, 1L)
    expect_lt(.def, .rxOomChunkSize(.m, .ev, .ctl, nDaemons = 4L, daemonOverhead = 0))
    ## a chunk size past the integer range is capped, not NA
    local_mocked_bindings(.getFreeRamBytes = function() 1e30)
    expect_equal(.rxOomChunkSize(.m, .ev, .ctl), .Machine$integer.max)
  })

  test_that("an adjoint expansion's ss backward work is in the estimate (rxMemoryAdjointComponents_)", {
    .txt <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center"
    .ev <- as.data.frame(et(amt = 100, cmt = "depot", time = 5, ss = 1, ii = 12) |> et(c(1, 6, 12)))
    .plain <- rxMemoryEstimate(.ev, model = rxode2(.txt))
    expect_false("adjointWork" %in% names(.plain))
    .b <- .rxAdjointModel(.txt, c("ka", "k"), stiff = .rxAdjointMethodStiff("rk4s"))
    .adj <- rxMemoryEstimate(.ev, model = .b$model, control = rxControl(cores = 2L))
    expect_equal(.rxMemAdjDims(rxModelVars(.b$model)), c(2L, 2L))
    expect_equal(
      as.numeric(.adj$adjointWork),
      as.numeric(rxMemoryAdjointComponents_(
        length(rxModelVars(.b$model)$state),
        2L,
        2L,
        2L,
        as.double(nrow(.ev))
      )[["adjointWork"]])
    )
    expect_gt(as.numeric(.adj$adjointWork), 0)
    expect_gt(as.numeric(.adj$adjointSsState), 0)
    .meta <- c("total", "sizeofInd", "rxLlikSaveSize", "ramBytes", "freeRamBytes", "effectiveSubs")
    .comps <- .adj[!names(.adj) %in% c(.meta, "gsolve_n0")]
    expect_equal(as.numeric(.adj$total), sum(vapply(.comps, as.numeric, numeric(1))))
  })

  test_that("the out-of-memory chunk size counts every study of a chunk subject (nStud)", {
    .m <- rxode2({
      d / dt(depot) <- -ka * depot
      d / dt(center) <- ka * depot - cl / v * center
      cp <- center / v
    })
    .ev <- as.data.frame(et(amt = 100, ii = 12, addl = 2) |> et(seq(0, 24, by = 1)) |> et(id = 1:2000))
    local_mocked_bindings(.getFreeRamBytes = function() 2e9)
    .one <- .rxOomChunkSize(.m, .ev, rxControl(cores = 1L))
    .ten <- .rxOomChunkSize(.m, .ev, rxControl(cores = 1L, nStud = 10L))
    expect_gt(.one, 10L)
    ## each chunk subject is solved ten times (the event data is shared, so
    ## not quite a tenth)
    expect_lt(.ten, .one / 5)
    expect_gt(.ten, .one / 20)
  })

  test_that("the out-of-memory chunk size counts the per-thread adjoint arena as fixed", {
    .txt <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center"
    .ev <- as.data.frame(et(amt = 100, cmt = "depot") |> et(c(1, 6, 12)) |> et(id = 1:2000))
    .b <- .rxAdjointModel(.txt, c("ka", "k"), stiff = .rxAdjointMethodStiff("rk4s"))
    .ctl <- rxControl(cores = 8L)
    ## an adjoint solve leaves its record on the thread, so one is held here whatever ran before
    rxSolve(.b$model, c(ka = 1, k = 0.1), .ev, method = "liblsodaadj", cores = 1L)
    .est <- rxMemoryEstimate(.ev, model = .b$model, control = .ctl)
    expect_gt(as.numeric(.est$adjointKeep), 0)
    .perProc <- c(
      "adjointWork",
      "adjointSsState",
      "adjointSweep",
      "invCdfMemo",
      "gInfusionRate",
      "gomega",
      "gsigma",
      "extraDosing",
      "subjConst"
    )
    expect_true(all(setdiff(.perProc, c("gomega", "gsigma", "adjointSweep")) %in% names(.est)))
    .fixed <- sum(vapply(.est[intersect(names(.est), .perProc)], as.numeric, numeric(1)))
    ## the records an earlier solve of the session left are held already: they
    ## are no part of a subject's cost
    .perSub <- (as.numeric(.est$total) - .fixed - as.numeric(.est$adjointKeep)) / 2000
    ## room for the per-process buffers plus 10.5 subjects: 10 per chunk
    local_mocked_bindings(.getFreeRamBytes = function() (.fixed + 10.5 * .perSub) / 0.80)
    expect_equal(.rxOomChunkSize(.b$model, .ev, .ctl), 10L)
  })

  test_that("the memory estimate counts the block system for every implicit method", {
    .m <- rxode2("d/dt(x) = -a*x", calcSens = "a")
    .est <- function(...) rxMemoryEstimate(et(1:10), model = .m, control = rxControl(cores = 4L, ...))
    for (.me in c("ros4", "radauiia5", "ros6", "iem", "dop853+ros4")) {
      expect_gt(as.numeric(.est(method = .me)$sensBlkWork), 0)
    }
    expect_null(.est(method = "dop853")$sensBlkWork)
  })
})

rxTest({
  test_that("the estimate counts ros4s's stepper scratch and its copy of the Jacobian, per thread", {
    .m <- rxode2("d/dt(a) = -k*a\nd/dt(b) = k*a - k*b", calcSens = "k")
    .s <- data.frame(id = 1L, time = 1:5, amt = c(100, 0, 0, 0, 0), evid = c(1, 0, 0, 0, 0))
    .est <- function(method, cores = 1L) {
      as.numeric(rxMemoryEstimate(.s, model = .m, control = rxControl(method = method, cores = cores))$ros4Work)
    }
    expect_gt(.est("ros4s"), .est("ros4"))
    expect_equal(.est("ros4s", 2L), 2 * .est("ros4s"))
  })
  test_that(".rxMemSummarizeDat counts a subject's observations and doses", {
    .d <- function(id, evid) {
      if (is.null(id)) {
        data.frame(evid = evid, time = seq_along(evid))
      } else {
        data.frame(id = id, evid = evid, time = seq_along(evid))
      }
    }
    .s <- .rxMemSummarizeDat(.d(c(1L, 1L, 2L, 2L, 2L), c(1L, 0L, 1L, 0L, 0L)))
    expect_identical(.s$id, c(1L, 2L))
    expect_identical(.s$nobs, c(1L, 2L))
    expect_identical(.s$ndoses, c(1L, 1L))
    # the ids keep the order they appear in, not a sorted one
    .s <- .rxMemSummarizeDat(.d(c(2L, 1L, 2L, 1L), c(1L, 1L, 0L, 0L)))
    expect_identical(.s$id, c(2L, 1L))
    expect_identical(.s$nobs, c(1L, 1L))
    expect_identical(.s$ndoses, c(1L, 1L))
    # the id column is found whatever its case
    .s <- .rxMemSummarizeDat(data.frame(ID = c(1L, 1L, 2L), evid = c(1L, 0L, 0L)))
    expect_identical(.s$id, c(1L, 2L))
    expect_identical(.s$nobs, c(1L, 1L))
    # a missing evid counts as neither
    .s <- .rxMemSummarizeDat(.d(c(1L, 1L, 2L), c(1L, NA_integer_, 0L)))
    expect_identical(.s$nobs, c(0L, 1L))
    expect_identical(.s$ndoses, c(1L, 0L))
    # an id of any type, and a missing one, is kept as given
    expect_identical(.rxMemSummarizeDat(.d(c("b", "b", "a"), c(1L, 0L, 0L)))$id, c("b", "a"))
    expect_identical(
      .rxMemSummarizeDat(.d(factor(c("b", "b", "a")), c(1L, 0L, 0L)))$id,
      factor(c("b", "a"), levels = c("a", "b"))
    )
    expect_identical(.rxMemSummarizeDat(.d(c(1.5, 1.5, 2.5), c(1L, 0L, 0L)))$id, c(1.5, 2.5))
    expect_identical(.rxMemSummarizeDat(.d(c(1L, NA_integer_, 2L), c(1L, 0L, 0L)))$id, c(1L, NA, 2L))
    # an internal evid is a dose
    expect_identical(.rxMemSummarizeDat(.d(c(1L, 1L), c(101L, 0L)))$ndoses, 1L)
    # with no id column the whole data set is counted once
    .s <- .rxMemSummarizeDat(.d(NULL, c(1L, 0L, 0L)))
    expect_identical(.s$nobs, 2L)
    expect_identical(.s$ndoses, 1L)
    # a data.table comes out the same as the data.frame it was made from
    expect_identical(
      .rxMemSummarizeDat(data.table::as.data.table(.d(c(1L, 1L, 2L), c(1L, 0L, 0L)))),
      .rxMemSummarizeDat(.d(c(1L, 1L, 2L), c(1L, 0L, 0L)))
    )
  })
  test_that("the output walk's per-thread states are counted (#2595)", {
    .est <- rxMemoryEstimate(rxMemSummary(nobs = c(10L, 20L), ndoses = c(5L, 40L)), cores = 4L)
    expect_equal(as.numeric(.est$dfWalk), as.numeric(rxMemoryDfWalkComponents_(4L, 40)))
    expect_gt(
      as.numeric(rxMemoryDfWalkComponents_(4L, 40)),
      as.numeric(rxMemoryDfWalkComponents_(4L, 0))
    )
  })
})
