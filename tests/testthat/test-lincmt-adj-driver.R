rxTest({
  # the sweep entries come with rxode2lincmt's feat/lincmt-adjoint; with an older rxode2lincmt there is nothing to drive
  testthat::skip_if_not(
    exists(".lcAdjEig", envir = asNamespace("rxode2lincmt"), inherits = FALSE),
    "rxode2lincmt without the costate-sweep entries"
  )
  # The linCmt costate-sweep driver (rxode2LinCmtAdjGrad): the gradient of S = sum_o w_o cp(t_o) over the model
  # parameters from one backward sweep, against the forward lanes (linCmtB -2 reads) and central differences.
  .adjMod <- function(ncmt, dirs = integer(0)) {
    args <- sprintf("rx__PTR__, t, 1, %d, 1, %%d, %%d, 1, cl, v, q, vp, q2, vp2, ka", ncmt)
    lines <- c(
      "alag(depot) <- lagd",
      "f(depot) <- fd",
      sprintf("cp=linCmtB(%s)", sprintf(args, -1L, -1L)),
      vapply(dirs, function(k) sprintf("d%d=linCmtB(%s)", k, sprintf(args, -2L, k)), "")
    )
    suppressWarnings(rxode2(paste(lines, collapse = "\n")))
  }
  # records of the translated table: events sorted by time, an infusion's stop record included
  .adjRecs <- function(ev) {
    .off <- ev[ev$rate > 0, , drop = FALSE]
    if (nrow(.off) > 0) {
      .off$time <- .off$time + .off$amt / .off$rate
      .off$evid <- 99L
      ev <- rbind(ev, .off)
    }
    ev[order(ev$time, ev$evid == 0), , drop = FALSE]
  }
  .adjCase <- function(ncmt, par, ev, w, dirsScale = 1) {
    slots <- c("cl", "v", if (ncmt >= 2) c("q", "vp"), if (ncmt >= 3) c("q2", "vp2"), "ka")
    nSlot <- length(slots)
    ncs <- nSlot + 2L # + F and lag of the depot
    rec <- .adjRecs(ev)
    doses <- which(rec$evid == 1L)
    dose <- rec[doses, ]
    nd <- nrow(dose)
    dA <- matrix(0, nd, ncs)
    dL <- matrix(0, nd, ncs)
    dD <- matrix(0, nd, ncs)
    dep <- dose$cmt == 1L # F and lag act on the depot doses
    dL[, ncs] <- as.numeric(dep)
    dA[, nSlot + 1L] <- ifelse(dose$rate > 0 | !dep, 0, dose$amt)
    dD[, nSlot + 1L] <- ifelse(dose$rate > 0 & dep, dose$amt / dose$rate, 0)
    dslot <- cbind(diag(nSlot), 0, 0)
    spec <- list(
      th = unname(par[slots]),
      geo = c(ncmt, 1, 1, ncs, 0),
      wPred = w,
      dslot = as.vector(t(dslot)),
      dA = as.vector(t(dA)),
      dLag = as.vector(t(dL)),
      dDur = as.vector(t(dD)),
      lane = integer(0),
      wLane = numeric(0)
    )
    spec
  }
  .adjPar <- function(ncmt) {
    c(cl = 2.1, v = 21, q = 3.3, vp = 43, q2 = 0.9, vp2 = 61, ka = 1.3, fd = 0.8, lagd = 0.45)[
      c("cl", "v", if (ncmt >= 2) c("q", "vp"), if (ncmt >= 3) c("q2", "vp2"), "ka", "fd", "lagd")
    ]
  }
  .adjFull <- function(ncmt, p) {
    f <- c(cl = 2.1, v = 21, q = 0, vp = 1, q2 = 0, vp2 = 1, ka = 1.3, fd = 1, lagd = 0)
    f[names(p)] <- p
    f
  }
  .adjEv <- data.frame(
    id = 1L,
    time = c(0, 1.7, 3.1, 6, 7.2, 9.3, 11.9, 14.1, 30, 31.3, 36.2),
    evid = c(1L, 0L, 0L, 1L, 0L, 0L, 0L, 0L, 1L, 0L, 0L),
    cmt = c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 2L, 1L, 1L),
    amt = c(100, 0, 0, 50, 0, 0, 0, 0, 70, 0, 0),
    rate = c(0, 0, 0, 20, 0, 0, 0, 0, 0, 0, 0)
  )
  for (ncmt in 1:3) {
    test_that(
      paste0("linCmt adjoint driver, ", ncmt, " compartment(s) oral: bolus, infusion, F, lag, bolus into central"),
      {
        p <- .adjPar(ncmt)
        nSlot <- length(p) - 2L
        mAd <- .adjMod(ncmt)
        w <- c(0.7, -1.1, 0.4, 1.3, -0.6, 0.9, 1.7, -0.3)
        spec <- .adjCase(ncmt, p, .adjEv, w)
        r <- .rxLinCmtAdjGrad(mAd, .adjFull(ncmt, p), .adjEv, spec)
        expect_identical(r$why, 0L)
        expect_identical(r$nCalls, 1L)
        obs <- .adjEv[.adjEv$evid == 0, ]
        val <- function(pp) {
          o <- rxSolve(
            mAd,
            .adjFull(ncmt, pp),
            .adjEv,
            cores = 1L,
            returnType = "data.frame",
            atol = 1e-14,
            rtol = 1e-13
          )
          sum(w * o$cp[o$time %in% obs$time])
        }
        # forward lanes (slots): linCmtB -2 reads
        dirs <- seq_len(nSlot) - 1L # 0-based slot directions
        mF <- .adjMod(ncmt, dirs)
        oF <- rxSolve(mF, .adjFull(ncmt, p), .adjEv, cores = 1L, returnType = "data.frame", atol = 1e-14, rtol = 1e-13)
        oF <- oF[oF$time %in% obs$time, ]
        fwd <- vapply(seq_along(dirs), function(i) sum(w * oF[[paste0("d", dirs[i])]]), 0)
        expect_equal(r$grad[seq_len(nSlot)], fwd, tolerance = 1e-10)
        # central differences (Richardson) over every parameter including F and lag
        fd <- vapply(
          seq_along(p),
          function(i) {
            h <- 1e-3 * max(abs(p[i]), 0.1)
            d <- function(h) {
              up <- dn <- p
              up[i] <- up[i] + h
              dn[i] <- dn[i] - h
              (val(up) - val(dn)) / (2 * h)
            }
            (4 * d(h / 2) - d(h)) / 3
          },
          0
        )
        expect_equal(unname(r$grad), unname(fd), tolerance = 1e-7)
      }
    )
  }
  # steady-state doses: the closed-form steady state (linCmtSens = "linCmtB" with a plain linCmt() call), swept through
  # the implicit function of the steady state (I - Phi') v = u, against central differences
  .adjSsMod <- function(ncmt, lag = FALSE) {
    a <- c("cl", "v", if (ncmt >= 2) c("q", "vp"), if (ncmt >= 3) c("q2", "vp2"), "ka")
    suppressWarnings(rxode2(
      paste(
        c(if (lag) "alag(depot) <- lagd", "f(depot) <- fd", sprintf("cp=linCmt(%s)", paste(a, collapse = ", "))),
        collapse = "\n"
      ),
      linCmtSens = "linCmtB"
    ))
  }
  .adjSsEv <- function(cmt, amt, rate, ii, ss, ssRec = 4L) {
    n <- 7L
    ev <- data.frame(
      id = 1L,
      time = c(0, 2.3, 5.1, 9, 11.5, 14.2, 19),
      evid = c(1L, 0L, 0L, 1L, 0L, 0L, 0L),
      cmt = c(cmt[1], 1L, 1L, cmt[2], 1L, 1L, 1L),
      amt = c(amt[1], 0, 0, amt[2], 0, 0, 0),
      rate = c(rate[1], 0, 0, rate[2], 0, 0, 0),
      ii = 0,
      ss = 0L
    )
    ev$ii[ssRec] <- ii
    ev$ss[ssRec] <- ss
    ev
  }
  .adjSsCases <- list(
    "ss = 1 bolus into central, first record" = .adjSsEv(c(2L, 2L), c(100, 40), c(0, 0), 24, 1L, 1L),
    "ss = 1 bolus into the depot (F), after other doses" = .adjSsEv(c(2L, 1L), c(60, 100), c(0, 0), 24, 1L),
    "ss = 2 bolus into central, after other doses" = .adjSsEv(c(2L, 2L), c(60, 100), c(0, 0), 24, 2L),
    "ss = 2 bolus into the depot (F)" = .adjSsEv(c(1L, 1L), c(60, 100), c(0, 0), 24, 2L),
    "ss = 1 infusion into central, first record" = .adjSsEv(c(2L, 2L), c(100, 40), c(20, 0), 24, 1L, 1L),
    "ss = 1 infusion into the depot (F), after other doses" = .adjSsEv(c(2L, 1L), c(60, 100), c(0, 20), 24, 1L),
    "ss = 2 infusion into central, after other doses" = .adjSsEv(c(2L, 2L), c(60, 100), c(0, 20), 24, 2L),
    "ss = 2 infusion into the depot (F), after other doses" = .adjSsEv(c(2L, 1L), c(60, 100), c(0, 20), 24, 2L)
  )
  for (ncmt in 1:3) {
    test_that(
      paste0("linCmt adjoint driver, ", ncmt, " compartment(s) oral: steady-state doses against central differences"),
      {
        m <- .adjSsMod(ncmt)
        p <- .adjPar(ncmt)
        p[c("fd", "lagd")] <- c(0.8, 0)
        for (nm in names(.adjSsCases)) {
          ev <- .adjSsCases[[nm]]
          obs <- ev[ev$evid == 0L, ]
          w <- seq(0.7, by = -0.35, length.out = nrow(obs)) * rep(c(1, -1), length.out = nrow(obs))
          spec <- .adjCase(ncmt, p, ev[, c("id", "time", "evid", "cmt", "amt", "rate")], w)
          spec$dLag <- numeric(0)
          r <- .rxLinCmtAdjGrad(m, .adjFull(ncmt, p), ev, spec)
          expect_identical(r$why, 0L, label = nm)
          val <- function(pp) {
            o <- rxSolve(m, .adjFull(ncmt, pp), ev, cores = 1L, returnType = "data.frame", atol = 1e-14, rtol = 1e-13)
            sum(w * o$cp[o$time %in% obs$time])
          }
          k <- seq_len(length(p) - 1L) # every parameter but the lag (no lag derivative is asked for)
          fd <- vapply(
            k,
            function(i) {
              h <- 1e-3 * max(abs(p[i]), 0.1)
              d <- function(h) {
                up <- dn <- p
                up[i] <- up[i] + h
                dn[i] <- dn[i] - h
                (val(up) - val(dn)) / (2 * h)
              }
              (4 * d(h / 2) - d(h)) / 3
            },
            0
          )
          expect_equal(unname(r$grad[k]), unname(fd), tolerance = 1e-7, label = nm)
        }
      }
    )
  }
  test_that("linCmt adjoint driver refuses a lag derivative on a steady-state dose, not a wrong gradient", {
    p <- .adjPar(2L)
    p["lagd"] <- 0
    ev <- data.frame(
      id = 1L,
      time = c(0, 2.3, 5.1),
      evid = c(1L, 0L, 0L),
      cmt = c(1L, 1L, 1L),
      amt = c(100, 0, 0),
      rate = 0,
      ii = c(24, 0, 0),
      ss = c(1L, 0L, 0L)
    )
    # the request asks for the lag derivative of the depot dose (a model without alag(): a lagged steady state is not
    # taped at all)
    spec <- .adjCase(2L, p, ev[, c("id", "time", "evid", "cmt", "amt", "rate")], c(1.1, -0.7))
    r <- .rxLinCmtAdjGrad(.adjSsMod(2L), .adjFull(2L, p), ev, spec)
    expect_identical(r$why, 23L)
    expect_match(r$msg, "lag time on a steady-state dose")
  })
  # the driver's gradient of one event table (2 compartments, oral) against central differences over every parameter
  .adjSsAgree <- function(ev, lag = FALSE, label = "") {
    m <- .adjSsMod(2L, lag = lag)
    p <- .adjPar(2L)
    if (!lag) {
      p["lagd"] <- 0
    }
    obs <- ev[ev$evid == 0L, ]
    w <- seq(0.7, by = -0.35, length.out = nrow(obs)) * rep(c(1, -1), length.out = nrow(obs))
    spec <- .adjCase(2L, p, ev[, c("id", "time", "evid", "cmt", "amt", "rate")], w)
    if (!lag) {
      spec$dLag <- numeric(0)
    } # no alag(): no lag derivative is asked for
    r <- .rxLinCmtAdjGrad(m, .adjFull(2L, p), ev, spec)
    expect_identical(r$why, 0L, label = label)
    val <- function(pp) {
      o <- rxSolve(m, .adjFull(2L, pp), ev, cores = 1L, returnType = "data.frame", atol = 1e-14, rtol = 1e-13)
      sum(w * o$cp[o$time %in% obs$time])
    }
    fd <- vapply(
      seq_along(p),
      function(i) {
        h <- 1e-3 * max(abs(p[i]), 0.1)
        d <- function(h) {
          up <- dn <- p
          up[i] <- up[i] + h
          dn[i] <- dn[i] - h
          (val(up) - val(dn)) / (2 * h)
        }
        (4 * d(h / 2) - d(h)) / 3
      },
      0
    )
    expect_equal(unname(r$grad), unname(fd), tolerance = 1e-7, label = label)
  }
  # a dose at 0, a steady-state dose at 9 (ii = 24), observations after it (and at its time with obsAt9)
  .adjSsPair <- function(cmt, ss = 1L, obsAt9 = FALSE) {
    tObs <- c(if (obsAt9) 9, 11.5, 14.2, 19)
    data.frame(
      id = 1L,
      time = c(0, 9, tObs),
      evid = c(1L, 1L, rep(0L, length(tObs))),
      cmt = c(cmt, rep(1L, length(tObs))),
      amt = c(60, 100, rep(0, length(tObs))),
      rate = 0,
      ii = c(0, 24, rep(0, length(tObs))),
      ss = c(0L, ss, rep(0L, length(tObs)))
    )
  }
  test_that("linCmt adjoint driver: a steady-state dose without a lag of its own is covered in a model with a lag", {
    # lagged depot bolus, then ss = 1 bolus into central
    .adjSsAgree(.adjSsEv(c(1L, 2L), c(60, 100), c(0, 0), 24, 1L), lag = TRUE)
  })
  test_that("linCmt adjoint driver: a dose that a later steady-state reset wipes adds nothing", {
    # no observation between the dose and the ss = 1 record: the reset's row replaces the row the dose entered
    .adjSsAgree(.adjSsPair(c(1L, 2L)), label = "depot bolus, then ss = 1 into central")
    # a carried steady state (ss = 2) keeps the dose
    .adjSsAgree(.adjSsPair(c(1L, 2L), ss = 2L), label = "depot bolus, then ss = 2 into central")
    # an observation at the steady-state dose's time reads its zero-length row
    .adjSsAgree(.adjSsPair(c(1L, 2L), obsAt9 = TRUE), label = "ss = 1, observation at its time")
    .adjSsAgree(.adjSsPair(c(1L, 2L), ss = 2L, obsAt9 = TRUE), label = "ss = 2, observation at its time")
  })
  test_that("linCmt adjoint driver: an infinite steady-state infusion (ss = 1, ii = 0)", {
    p <- .adjPar(2L)
    p["lagd"] <- 0
    m <- .adjSsMod(2L)
    for (cmt in 1:2) {
      ev <- .adjSsPair(c(2L, cmt))
      ev$rate[2] <- 10
      ev$ii[2] <- 0
      ev$amt[2] <- 0
      .adjSsAgree(ev, label = paste("into compartment", cmt))
      # the infusion's rate bar: a unit rate input on the first parameter, against a central difference over the rate
      obs <- ev[ev$evid == 0L, ]
      w <- seq(0.7, by = -0.35, length.out = nrow(obs)) * rep(c(1, -1), length.out = nrow(obs))
      spec <- .adjCase(2L, p, ev[, c("id", "time", "evid", "cmt", "amt", "rate")], w)
      ncs <- spec$geo[4]
      spec$dslot <- spec$dslot * 0
      spec$dA <- spec$dLag <- spec$dDur <- numeric(0)
      spec$dRate <- c(rep(0, ncs), 1, rep(0, ncs - 1)) # dose 2 (the infusion)
      r <- .rxLinCmtAdjGrad(m, .adjFull(2L, p), ev, spec)
      expect_identical(r$why, 0L)
      val <- function(rate) {
        e <- ev
        e$rate[2] <- rate
        o <- rxSolve(m, .adjFull(2L, p), e, cores = 1L, returnType = "data.frame", atol = 1e-14, rtol = 1e-13)
        sum(w * o$cp[o$time %in% obs$time])
      }
      d <- function(h) (val(10 + h) - val(10 - h)) / (2 * h)
      expect_equal(
        r$grad[1],
        (4 * d(0.005) - d(0.01)) / 3,
        tolerance = 1e-7,
        label = paste("rate bar, compartment", cmt)
      )
    }
  })
  test_that("linCmt adjoint driver refuses an infusion running into a steady-state reset", {
    p <- .adjPar(2L)
    p["lagd"] <- 0
    ev <- .adjSsPair(c(2L, 2L))
    ev$rate[1] <- 5 # 60 over 12: still running at the ss = 1 dose at 9
    spec <- .adjCase(2L, p, ev[, c("id", "time", "evid", "cmt", "amt", "rate")], c(0.7, -0.35, 0.2))
    r <- .rxLinCmtAdjGrad(.adjSsMod(2L), .adjFull(2L, p), ev, spec)
    expect_identical(r$why, 25L)
    expect_match(r$msg, "infusion running into a steady-state reset")
  })
  test_that("linCmt adjoint driver reports what it does not cover", {
    p <- .adjPar(2)
    mAd <- .adjMod(2)
    spec <- .adjCase(2, p, .adjEv, rep(1, 8))
    spec$geo[5] <- 1
    r <- .rxLinCmtAdjGrad(mAd, .adjFull(2, p), .adjEv, spec)
    expect_identical(r$why, 20L)
    expect_match(r$msg, "time-varying")
    spec$geo[c(2, 5)] <- c(-1, 0) # oral is 0 or 1
    r <- .rxLinCmtAdjGrad(mAd, .adjFull(2, p), .adjEv, spec)
    expect_identical(r$why, 1L)
  })
  # observations at an infusion stop, a bolus, an infusion start or another observation have no tape row of their
  # own (dt = 0); their seed and the direct 1/v1 term go on the row before (the first record time: the direct term
  # of the amount the first row starts with)
  test_that("costate sweep seeds observations that coincide with other records", {
    drv <- .rxLinCmtAdjGrad
    mod <- suppressWarnings(rxode2(
      "cp=linCmtB(rx__PTR__, t, 1, 1, 0, -1, -1, 1, cl, v, q, vp, q2, vp2, ka)"))
    full <- function(p) {
      f <- c(cl = 2.1, v = 21, q = 0, vp = 1, q2 = 0, vp2 = 1, ka = 1.3)
      f[names(p)] <- p
      f
    }
    p <- c(cl = 2.1, v = 21)
    ev <- function(t, evid, amt, rate) data.frame(id = 1L, time = t, evid = evid, cmt = 1L, amt = amt, rate = rate)
    cases <- list(
      stop = ev(c(0, 1, 3, 5, 8, 10), c(1L, 0L, 0L, 0L, 0L, 0L), c(100, 0, 0, 0, 0, 0), c(20, 0, 0, 0, 0, 0)),
      bolus = ev(c(0, 1, 4, 4, 8, 10), c(1L, 0L, 1L, 0L, 0L, 0L), c(100, 0, 50, 0, 0, 0), 0),
      start = ev(c(0, 1, 4, 4, 8, 10), c(1L, 0L, 1L, 0L, 0L, 0L), c(100, 0, 60, 0, 0, 0), c(0, 0, 20, 0, 0, 0)),
      first = ev(c(0, 0, 1, 4, 8, 10), c(1L, 0L, 0L, 0L, 0L, 0L), c(100, 0, 0, 0, 0, 0), 0),
      twoObs = ev(c(0, 1, 3, 3, 8, 10), c(1L, 0L, 0L, 0L, 0L, 0L), c(100, 0, 0, 0, 0, 0), 0),
      stopTwoObs = ev(c(0, 1, 5, 5, 8, 10), c(1L, 0L, 0L, 0L, 0L, 0L), c(100, 0, 0, 0, 0, 0), c(20, 0, 0, 0, 0, 0))
    )
    for (nm in names(cases)) {
      e <- cases[[nm]]
      e <- e[order(e$time, e$evid == 0), ]
      isObs <- e$evid == 0L
      w <- seq(1, by = 0.7, length.out = sum(isObs)) * rep(c(1, -1), length.out = sum(isObs))
      spec <- list(
        th = unname(p),
        geo = c(1, 0, 1, 2, 0),
        wPred = w,
        dslot = as.vector(diag(2)),
        lane = integer(0),
        wLane = numeric(0)
      )
      r <- drv(mod, full(p), e, spec)
      # what callers require of the driver (nlmixr2est declines one without them)
      expect_true(all(c("mainBind", "firstObs") %in% r$caps), info = nm)
      fof <- function(pp) {
        o <- rxSolve(mod, full(pp), e, cores = 1L, returnType = "data.frame", atol = 1e-14, rtol = 1e-13)
        sum(w * o$cp)
      }
      fd <- vapply(
        1:2,
        function(i) {
          h <- 1e-4 * p[i]
          up <- dn <- p
          up[i] <- up[i] + h
          dn[i] <- dn[i] - h
          (fof(up) - fof(dn)) / (2 * h)
        },
        0
      )
      expect_equal(r$why, 0L, info = nm)
      expect_equal(unname(r$grad), fd, tolerance = 1e-6, info = nm)
    }
    # a dose parameter (here a zero dA) with an observation behind a dose at the dose's time: refused, not wrong
    e <- cases$bolus
    spec <- list(
      th = unname(p),
      geo = c(1, 0, 1, 2, 0),
      wPred = c(1, -0.7, 1.4, -2.1),
      dslot = as.vector(diag(2)),
      dA = rep(0, 4),
      lane = integer(0),
      wLane = numeric(0)
    )
    r <- drv(mod, full(p), e, spec)
    expect_identical(r$why, 24L)
    expect_match(r$msg, "time of a dose")
  })
  # an infusion that stops where the next one starts (the total rate changes at one time) is served: every infusion owns
  # the rows up to its own stop record. Two infusions on at once add their rates in the rows, which the chain does not
  # separate: refused, not wrong
  test_that("costate sweep serves back-to-back infusions and refuses concurrent ones", {
    ncmt <- 2
    mAd <- .adjMod(ncmt)
    p <- .adjPar(ncmt)
    p[c("fd", "lagd")] <- c(1, 0)
    ev <- function(t, evid, amt, rate) {
      data.frame(id = 1L, time = t, evid = evid, cmt = 1L, amt = amt, rate = rate)
    }
    # stop of the first at 2, second starts at 2 (same rate, other rate, a shorter second, an observation at the switch)
    cases <- list(
      same = ev(c(0, 1, 2, 3, 5, 8, 12), c(1, 0, 1, 0, 0, 0, 0), c(100, 0, 100, 0, 0, 0, 0), c(50, 0, 50, 0, 0, 0, 0)),
      other = ev(c(0, 1, 2, 3, 5, 8, 12), c(1, 0, 1, 0, 0, 0, 0), c(100, 0, 100, 0, 0, 0, 0), c(50, 0, 25, 0, 0, 0, 0)),
      shorter = ev(
        c(0, 1, 2, 3, 5, 8, 12),
        c(1, 0, 1, 0, 0, 0, 0),
        c(100, 0, 40, 0, 0, 0, 0),
        c(50, 0, 80, 0, 0, 0, 0)
      ),
      atSwitch = ev(
        c(0, 1, 2, 2, 3, 5, 8, 12),
        c(1, 0, 1, 0, 0, 0, 0, 0),
        c(100, 0, 100, 0, 0, 0, 0, 0),
        c(50, 0, 50, 0, 0, 0, 0, 0)
      ),
      three = ev(
        c(0, 1, 2, 3, 6, 7, 9, 12),
        c(1, 0, 1, 0, 1, 0, 0, 0),
        c(100, 0, 100, 0, 50, 0, 0, 0),
        c(50, 0, 25, 0, 25, 0, 0, 0)
      )
    )
    for (nm in names(cases)) {
      e <- cases[[nm]]
      e <- e[order(e$time, e$evid == 0), ]
      nObs <- sum(e$evid == 0)
      w <- seq(1, by = 0.7, length.out = nObs) * rep(c(1, -1), length.out = nObs)
      spec <- .adjCase(ncmt, p, e, w)
      r <- .rxLinCmtAdjGrad(mAd, .adjFull(ncmt, p), e, spec)
      expect_identical(r$why, 0L, info = nm)
      obs <- e[e$evid == 0, ]
      val <- function(pp) {
        o <- rxSolve(mAd, .adjFull(ncmt, pp), e, cores = 1L, returnType = "data.frame", atol = 1e-14, rtol = 1e-13)
        sum(w * o$cp[o$time %in% obs$time])
      }
      fd <- vapply(
        seq_along(p),
        function(i) {
          h <- 1e-3 * max(abs(p[i]), 0.1)
          d <- function(h) {
            up <- dn <- p
            up[i] <- up[i] + h
            dn[i] <- dn[i] - h
            (val(up) - val(dn)) / (2 * h)
          }
          (4 * d(h / 2) - d(h)) / 3
        },
        0
      )
      names(fd) <- names(p)
      if (nm == "atSwitch") {
        # an observation exactly where the first infusion stops: the response has a kink in F (the stop moves across the
        # observation), the sweep gives the right-hand derivative of the record as it stands; compare with that one
        .d <- function(h) {
          up <- p
          up["fd"] <- up["fd"] + h
          (val(up) - val(p)) / h
        }
        fd["fd"] <- 2 * .d(5e-4) - .d(1e-3)
      }
      expect_equal(unname(r$grad), unname(fd), tolerance = 1e-6, info = nm)
    }
    # the central compartment (no depot), slots only
    mod <- suppressWarnings(rxode2("cp=linCmtB(rx__PTR__, t, 1, 1, 0, -1, -1, 1, cl, v, q, vp, q2, vp2, ka)"))
    full <- function(p) {
      f <- c(cl = 2.1, v = 21, q = 0, vp = 1, q2 = 0, vp2 = 1, ka = 1.3)
      f[names(p)] <- p
      f
    }
    pc <- c(cl = 2.1, v = 21)
    cc <- list(
      same = ev(
        c(0, 1, 2, 2, 3, 5, 8, 10),
        c(1, 0, 1, 0, 0, 0, 0, 0),
        c(100, 0, 100, 0, 0, 0, 0, 0),
        c(50, 0, 50, 0, 0, 0, 0, 0)
      ),
      other = ev(
        c(0, 1, 2, 2, 3, 5, 8, 10),
        c(1, 0, 1, 0, 0, 0, 0, 0),
        c(100, 0, 100, 0, 0, 0, 0, 0),
        c(50, 0, 25, 0, 0, 0, 0, 0)
      ),
      shorter = ev(
        c(0, 1, 2, 2, 3, 5, 8, 10),
        c(1, 0, 1, 0, 0, 0, 0, 0),
        c(100, 0, 40, 0, 0, 0, 0, 0),
        c(50, 0, 80, 0, 0, 0, 0, 0)
      ),
      overlap = ev(
        c(0, 1, 1.5, 2, 3, 5, 8, 10),
        c(1, 0, 1, 0, 0, 0, 0, 0),
        c(100, 0, 100, 0, 0, 0, 0, 0),
        c(50, 0, 50, 0, 0, 0, 0, 0)
      )
    )
    for (nm in names(cc)) {
      e <- cc[[nm]]
      e <- e[order(e$time, e$evid == 0), ]
      nObs <- sum(e$evid == 0)
      w <- seq(1, by = 0.7, length.out = nObs) * rep(c(1, -1), length.out = nObs)
      spec <- list(
        th = unname(pc),
        geo = c(1, 0, 1, 2, 0),
        wPred = w,
        dslot = as.vector(diag(2)),
        lane = integer(0),
        wLane = numeric(0)
      )
      r <- .rxLinCmtAdjGrad(mod, full(pc), e, spec)
      if (nm == "overlap") {
        expect_identical(r$why, 22L)
        expect_match(r$msg, "overlapping")
        next
      }
      fof <- function(pp) {
        o <- rxSolve(mod, full(pp), e, cores = 1L, returnType = "data.frame", atol = 1e-14, rtol = 1e-13)
        sum(w * o$cp)
      }
      fd <- vapply(
        1:2,
        function(i) {
          h <- 1e-4 * pc[i]
          up <- dn <- pc
          up[i] <- up[i] + h
          dn[i] <- dn[i] - h
          (fof(up) - fof(dn)) / (2 * h)
        },
        0
      )
      expect_identical(r$why, 0L, info = nm)
      expect_equal(unname(r$grad), fd, tolerance = 1e-6, info = nm)
    }
  })
  # 1-compartment IV helpers for the cases below
  .ivMod <- function(dirs = integer(0)) {
    lines <- c(
      "cp=linCmtB(rx__PTR__, t, 1, 1, 0, -1, -1, 1, cl, v, q, vp, q2, vp2, ka)",
      vapply(
        dirs,
        function(k) {
          sprintf("d%d=linCmtB(rx__PTR__, t, 1, 1, 0, -2, %d, 1, cl, v, q, vp, q2, vp2, ka)", k, k)
        },
        ""
      )
    )
    suppressWarnings(rxode2(paste(lines, collapse = "\n")))
  }
  .ivFull <- function(p) {
    f <- c(cl = 2.1, v = 21, q = 0, vp = 1, q2 = 0, vp2 = 1, ka = 1.3)
    f[names(p)] <- p
    f
  }
  .ivSpec <- function(p, w, ...) {
    c(
      list(th = unname(p[1:2]), geo = c(1, 0, 1, 2, 0), wPred = w, dslot = as.vector(diag(2))),
      list(...)
    )
  }
  .cfd <- function(f, p, i, rel = 1e-4) {
    h <- rel * p[i]
    up <- dn <- p
    up[i] <- up[i] + h
    dn[i] <- dn[i] - h
    (f(up) - f(dn)) / (2 * h)
  }
  .ivEv <- function(t, evid, amt, rate = 0) {
    data.frame(id = 1L, time = t, evid = evid, cmt = 1L, amt = amt, rate = rate)
  }
  test_that("costate sweep places same-time observations against the boluses that precede them", {
    mod <- .ivMod()
    p <- c(cl = 2.1, v = 21)
    # tieOrder = "data": two observations, then a bolus, at one time; the bolus follows them
    e <- .ivEv(c(0, 1, 4, 4, 4, 5), c(1L, 0L, 0L, 0L, 1L, 0L), c(100, 0, 0, 0, 50, 0))
    w <- c(1, 1, -0.5, 0.7)
    r <- .rxLinCmtAdjGrad(mod, .ivFull(p), e, .ivSpec(p, w, lane = integer(0), wLane = numeric(0)), tieOrder = "data")
    f <- function(pp) {
      o <- rxSolve(
        mod,
        .ivFull(pp),
        e,
        cores = 1L,
        returnType = "data.frame",
        atol = 1e-14,
        rtol = 1e-13,
        tieOrder = "data"
      )
      sum(w * o$cp)
    }
    expect_identical(r$why, 0L)
    expect_equal(unname(r$grad), vapply(1:2, function(i) .cfd(f, p, i), 0), tolerance = 1e-6)
    # the bolus follows both observations: its amount derivative (dA) reaches only the last one
    pa <- c(p, amt = 50)
    spec <- .ivSpec(p, w, lane = integer(0), wLane = numeric(0))
    spec$geo[4] <- 3
    spec$dslot <- as.vector(t(cbind(diag(2), 0)))
    spec$dA <- c(0, 0, 0, 0, 0, 1)
    r <- .rxLinCmtAdjGrad(mod, .ivFull(p), e, spec, tieOrder = "data")
    fa <- function(pp) {
      e1 <- e
      e1$amt[5] <- pp[["amt"]]
      o <- rxSolve(
        mod,
        .ivFull(pp[1:2]),
        e1,
        cores = 1L,
        returnType = "data.frame",
        atol = 1e-14,
        rtol = 1e-13,
        tieOrder = "data"
      )
      sum(w * o$cp)
    }
    expect_identical(r$why, 0L)
    expect_equal(unname(r$grad), vapply(1:3, function(i) .cfd(fa, pa, i), 0), tolerance = 1e-6)
    # what callers require of the driver (nlmixr2est declines one without them)
    expect_true(all(c("mainBind", "firstObs") %in% r$caps))
    # a pre-dose observation at the first record time (listed before the dose): the initial amount, not the dose
    e0 <- .ivEv(c(0, 0, 1, 4, 8), c(0L, 1L, 0L, 0L, 0L), c(0, 100, 0, 0, 0))
    w0 <- c(0.9, 1, -0.5, 0.7)
    r <- .rxLinCmtAdjGrad(
      mod,
      .ivFull(p),
      e0,
      .ivSpec(p, w0, lane = integer(0), wLane = numeric(0)),
      tieOrder = "data"
    )
    f0 <- function(pp) {
      o <- rxSolve(
        mod,
        .ivFull(pp),
        e0,
        cores = 1L,
        returnType = "data.frame",
        atol = 1e-14,
        rtol = 1e-13,
        tieOrder = "data"
      )
      sum(w0 * o$cp)
    }
    expect_identical(r$why, 0L)
    expect_equal(unname(r$grad), vapply(1:2, function(i) .cfd(f0, p, i), 0), tolerance = 1e-6)
    # an observation behind a bolus on the last record time has no row after the bolus: refused, not wrong
    e <- .ivEv(c(0, 1, 4, 4), c(1L, 0L, 1L, 0L), c(100, 0, 50, 0))
    r <- .rxLinCmtAdjGrad(mod, .ivFull(p), e, .ivSpec(p, c(1, 1), lane = integer(0), wLane = numeric(0)))
    expect_identical(r$why, 25L)
    expect_match(r$msg, "last tape row")
  })
  test_that("costate sweep splits the lag bar of boluses that land together by their amounts", {
    mod <- suppressWarnings(rxode2(paste(
      "alag(depot) <- lagd",
      "cp=linCmtB(rx__PTR__, t, 1, 1, 1, -1, -1, 1, cl, v, q, vp, q2, vp2, ka)",
      sep = "\n"
    )))
    p <- c(cl = 2.1, v = 21, ka = 1.3, lagd = 0.45)
    full <- function(pp) c(.ivFull(pp[1:3]), lagd = pp[[4]])
    e <- data.frame(id = 1L, time = c(0, 0, 2, 5), evid = c(1L, 1L, 0L, 0L), cmt = 1L, amt = c(100, 50, 0, 0), rate = 0)
    w <- c(1, -0.6)
    spec <- list(
      th = unname(p[1:3]),
      geo = c(1, 1, 1, 4, 0),
      wPred = w,
      dslot = as.vector(t(cbind(diag(3), 0))),
      dLag = c(0, 0, 0, 1, 0, 0, 0, 1),
      lane = integer(0),
      wLane = numeric(0)
    )
    r <- .rxLinCmtAdjGrad(mod, full(p), e, spec)
    f <- function(pp) {
      o <- rxSolve(mod, full(pp), e, cores = 1L, returnType = "data.frame", atol = 1e-14, rtol = 1e-13)
      sum(w * o$cp)
    }
    expect_identical(r$why, 0L)
    expect_equal(unname(r$grad), vapply(1:4, function(i) .cfd(f, p, i), 0), tolerance = 1e-6)
    # only the first bolus moves (a lag of its own): two thirds of the row's lag bar
    e$time[1:2] <- 1
    spec$dLag <- c(0, 0, 0, 1, 0, 0, 0, 0)
    r <- .rxLinCmtAdjGrad(mod, full(p), e, spec)
    f1 <- function(t1) {
      e1 <- e
      e1$time[1] <- t1
      o <- rxSolve(
        mod,
        full(p),
        e1[order(e1$time), ],
        cores = 1L,
        returnType = "data.frame",
        atol = 1e-14,
        rtol = 1e-13
      )
      sum(w * o$cp)
    }
    expect_identical(r$why, 0L)
    expect_equal(r$grad[4], (f1(1 + 1e-4) - f1(1 - 1e-4)) / 2e-4, tolerance = 1e-6)
  })
  test_that("costate sweep chains lane seeds and infusion rates", {
    p <- c(cl = 2.1, v = 21)
    # S = sum_o wLane_o dA(t_o)/dcl = sum_o wLane_o v dcp(t_o)/dcl (lane 0 = cl)
    modF <- .ivMod(0L)
    e <- .ivEv(c(0, 1, 3, 6, 10), c(1L, 0L, 0L, 0L, 0L), c(100, 0, 0, 0, 0))
    wl <- c(0.8, -1.2, 0.5, 1.1)
    r <- .rxLinCmtAdjGrad(.ivMod(), .ivFull(p), e, .ivSpec(p, rep(0, 4), lane = 0L, wLane = wl))
    f <- function(pp) {
      o <- rxSolve(modF, .ivFull(pp), e, cores = 1L, returnType = "data.frame", atol = 1e-14, rtol = 1e-13)
      sum(wl * pp[["v"]] * o$d0)
    }
    expect_identical(r$why, 0L)
    expect_equal(unname(r$grad), vapply(1:2, function(i) .cfd(f, p, i), 0), tolerance = 1e-6)
    # an infusion of fixed duration 5: d rate / d amt = 1 / 5 (dRate), the duration does not move
    mod <- .ivMod()
    pa <- c(p, amt = 100)
    ev <- function(pp) {
      .ivEv(c(0, 1, 3, 5, 8, 10), c(1L, 0L, 0L, 0L, 0L, 0L), c(pp[["amt"]], rep(0, 5)), c(pp[["amt"]] / 5, rep(0, 5)))
    }
    w <- c(0.7, -1.1, 0.4, 1.3, -0.6)
    spec <- list(
      th = unname(p),
      geo = c(1, 0, 1, 3, 0),
      wPred = w,
      dslot = as.vector(t(cbind(diag(2), 0))),
      dRate = c(0, 0, 1 / 5),
      lane = integer(0),
      wLane = numeric(0)
    )
    r <- .rxLinCmtAdjGrad(mod, .ivFull(p), ev(pa), spec)
    f <- function(pp) {
      o <- rxSolve(mod, .ivFull(pp[1:2]), ev(pp), cores = 1L, returnType = "data.frame", atol = 1e-14, rtol = 1e-13)
      sum(w * o$cp)
    }
    expect_identical(r$why, 0L)
    expect_equal(unname(r$grad), vapply(1:3, function(i) .cfd(f, pa, i), 0), tolerance = 1e-6)
  })
  # S = sum(w * cp) of a one-compartment model and its driver spec (slots, then `k` dose parameters)
  .poMod <- function(...) {
    lines <- c(..., "cp=linCmtB(rx__PTR__, t, 1, 1, 1, -1, -1, 1, cl, v, q, vp, q2, vp2, ka)")
    suppressWarnings(rxode2(paste(lines, collapse = "\n")))
  }
  .poSpec <- function(w, k, ...) {
    c(
      list(
        th = c(2.1, 21, 1.3),
        geo = c(1, 1, 1, 3 + k, 0),
        wPred = w,
        dslot = as.vector(t(cbind(diag(3), matrix(0, 3, k))))
      ),
      list(...)
    )
  }
  .e <- function(time, evid, amt, cmt = 1L) {
    data.frame(id = 1L, time = time, evid = evid, cmt = cmt, amt = amt, rate = 0)
  }
  test_that("costate sweep refuses a reset, replace or multiply record that follows a dose", {
    mod <- .ivMod()
    p <- c(cl = 2.1, v = 21)
    spec3 <- function(w, nd) {
      s <- .ivSpec(p, w)
      s$geo[4] <- 3
      s$dslot <- as.vector(t(cbind(diag(2), 0)))
      s$dA <- rep(c(0, 0, 1), nd)
      s
    }
    # a reset before the first tape row, a reset between rows, a reset with a new dose
    for (e in list(
      .e(c(0, 0.5, 1, 3), c(1L, 3L, 0L, 0L), c(100, 0, 0, 0)),
      .e(c(0, 1, 2, 3), c(1L, 0L, 3L, 0L), c(100, 0, 0, 0))
    )) {
      r <- .rxLinCmtAdjGrad(mod, .ivFull(p), e, spec3(c(1, 1), 1))
      expect_identical(r$why, 26L)
    }
    e <- .e(c(0, 2, 4, 6), c(1L, 0L, 4L, 0L), c(10, 0, 50, 0))
    expect_identical(.rxLinCmtAdjGrad(mod, .ivFull(p), e, spec3(c(1, 1), 2))$why, 26L)
    # a subject that starts with a reset has nothing to wipe: served
    e <- .e(c(0, 2, 4), c(4L, 0L, 0L), c(100, 0, 0))
    r <- .rxLinCmtAdjGrad(mod, .ivFull(p), e, .ivSpec(p, c(1, -0.5)))
    expect_identical(r$why, 0L)
    f <- function(pp) {
      sum(
        c(1, -0.5) * rxSolve(mod, .ivFull(pp), e, returnType = "data.frame", atol = 1e-14, rtol = 1e-13, cores = 1L)$cp
      )
    }
    expect_equal(unname(r$grad), vapply(1:2, function(i) .cfd(f, p, i), 0), tolerance = 1e-6)
  })
  test_that("costate sweep refuses a bolus that adds nothing into a model with a depot", {
    mod <- .poMod("f(central) <- fc")
    p <- c(.ivFull(c(cl = 2.1, v = 21)), fc = 0)
    e <- .e(c(0, 1), c(1L, 0L), c(100, 0), cmt = c(2L, 1L))
    r <- .rxLinCmtAdjGrad(mod, p, e, .poSpec(1, 1, dA = c(0, 0, 0, 100)))
    expect_identical(r$why, 25L)
    expect_match(r$msg, "compartment")
  })
  test_that("costate sweep refuses the parameterizations in which the second slot is not the volume", {
    mod <- suppressWarnings(rxode2("cp=linCmtB(rx__PTR__, t, 1, 1, 0, -1, -1, 10, al, a, q, vp, q2, vp2, ka)"))
    p <- c(al = 0.1, a = 0.05, q = 0, vp = 0, q2 = 0, vp2 = 0, ka = 0)
    spec <- .ivSpec(c(cl = 0.1, v = 0.05), c(1, -0.5))
    spec$geo[3] <- 10
    r <- .rxLinCmtAdjGrad(mod, p, .e(c(0, 1, 3), c(1L, 0L, 0L), c(100, 0, 0)), spec)
    expect_identical(r$why, 21L)
  })
  # an observation at a central infusion's stop is a kink in F: the sweep returns the derivative with the observation
  # after the stop (from the left in F), not the zero of the other side
  test_that("costate sweep takes one side of the kink at an observed infusion stop", {
    mod <- .poMod("f(central) <- fc")
    p <- c(.ivFull(c(cl = 2.1, v = 21)), fc = 1)
    e <- data.frame(id = 1L, time = c(0, 2), evid = c(1L, 0L), cmt = 2L, amt = c(100, 0), rate = c(50, 0))
    r <- .rxLinCmtAdjGrad(mod, p, e, .poSpec(1, 1, dDur = c(0, 0, 0, 2)))
    expect_identical(r$why, 0L)
    f <- function(fc) {
      rxSolve(
        mod,
        c(.ivFull(c(cl = 2.1, v = 21)), fc = fc),
        e,
        returnType = "data.frame",
        atol = 1e-14,
        rtol = 1e-13,
        cores = 1L
      )$cp
    }
    expect_equal(r$grad[4], (f(1) - f(1 - 1e-5)) / 1e-5, tolerance = 1e-4)
  })
})
