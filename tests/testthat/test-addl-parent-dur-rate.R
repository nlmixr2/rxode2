# Under nocb, an addl repeat that does not keep its covariates
# (addlKeepsCov = FALSE) reads its alag() at the dose record it repeats, which
# schedules it (NONMEM's ALAG1), and its modeled dur()/rate() where it is given,
# as f() reads them (F1, D1, R1), so the two can read different records
# (#2335).  depot only, ka 1; 100 q12h (addl 2) from t = 0 (X = 1) with
# records inside each repeat's zero-order input.

.prdRecT <- c(6, 13, 14, 25, 26, 30)
.prdRecX <- c(2, 3, 4, 5, 6, 7)

.prdEv <- function(rateCode) {
  d <- data.frame(
    ID = 1,
    TIME = c(0, .prdRecT),
    DV = 0,
    EVID = c(1, rep(0, 6)),
    AMT = c(100, rep(0, 6)),
    CMT = 1,
    ADDL = c(2, rep(0, 6)),
    II = c(12, rep(0, 6)),
    RATE = c(rateCode, rep(0, 6)),
    X = c(1, .prdRecX)
  )
  d$MDV <- ifelse(d$EVID == 0, 0, 1)
  d
}

# depot (ka = 1) from zero-order inputs of 100 over dur[j] from start[j]
.prdDepot <- function(t, start, dur) {
  out <- numeric(length(t))
  for (j in seq_along(start)) {
    r <- 100 / dur[j]
    s <- t - start[j]
    out <- out +
      ifelse(
        s < 0,
        0,
        ifelse(s <= dur[j], r * (1 - exp(-s)), r * (1 - exp(-dur[j])) * exp(-(s - dur[j])))
      )
  }
  out
}

.prdMods <- list(
  dur = rxode2({
    ka <- 1
    alag(depot) <- 0.4 * X
    dur(depot) <- 2 * X
    d/dt(depot) <- -ka * depot
  }),
  rate = rxode2({
    ka <- 1
    alag(depot) <- 0.4 * X
    rate(depot) <- 50 * X
    d/dt(depot) <- -ka * depot
  })
)

.prdSolve <- function(kind, interp, keep, nonmem) {
  s <- rxSolve(
    .prdMods[[kind]],
    .prdEv(if (kind == "dur") -2 else -1),
    covsInterpolation = interp,
    addlKeepsCov = keep,
    nonmem = nonmem,
    durAtDoseTime = TRUE,
    rateAtDoseTime = TRUE,
    atol = 1e-12,
    rtol = 1e-12,
    returnType = "data.frame"
  )
  s$depot[match(.prdRecT, s$time)]
}

rxTest({
  test_that("under nocb an addl repeat's alag() reads the dose record it repeats, its dur()/rate() where it is given", {
    # lag 0.4 from the dose record (X = 1); the repeats land at 12.4 and 24.4,
    # so dur()/rate() read the records at 13 (X = 3) and 25 (X = 5), the first
    # dose its own record (X = 1)
    x <- c(1, 3, 5)
    for (kind in names(.prdMods)) {
      e <- .prdDepot(.prdRecT, c(0, 12, 24) + 0.4, if (kind == "dur") 2 * x else 2 / x)
      for (nonmem in c(FALSE, TRUE)) {
        expect_equal(
          .prdSolve(kind, "nocb", FALSE, nonmem),
          e,
          tolerance = 1e-7,
          label = paste(kind, nonmem)
        )
      }
    }
  })

  test_that("an addl repeat that keeps its covariates reads them for alag() and dur()/rate()", {
    e <- .prdDepot(.prdRecT, c(0, 12, 24) + 0.4, rep(2, 3))
    for (kind in names(.prdMods)) {
      for (interp in c("nocb", "locf")) {
        for (nonmem in c(FALSE, TRUE)) {
          expect_equal(
            .prdSolve(kind, interp, TRUE, nonmem),
            e,
            tolerance = 1e-7,
            label = paste(kind, interp, nonmem)
          )
        }
      }
    }
  })

  test_that("under locf an addl repeat's alag() reads the record before it, and so do dur()/rate() with nonmem", {
    # the repeats at 12 and 24 follow the records at 6 (X = 2) and 14 (X = 4)
    xLag <- c(1, 2, 4)
    # nonmem = TRUE: dur()/rate() read where alag() does; otherwise where the
    # dose lands, as f() does (the repeat at 24 lands at 25.6, after X = 5)
    xIn <- list(`TRUE` = xLag, `FALSE` = c(1, 2, 5))
    for (kind in names(.prdMods)) {
      for (nonmem in c(FALSE, TRUE)) {
        x <- xIn[[as.character(nonmem)]]
        e <- .prdDepot(.prdRecT, c(0, 12, 24) + 0.4 * xLag, if (kind == "dur") 2 * x else 2 / x)
        expect_equal(
          .prdSolve(kind, "locf", FALSE, nonmem),
          e,
          tolerance = 1e-7,
          label = paste(kind, nonmem)
        )
      }
    }
  })

  test_that("the event sensitivities of an addl repeat's dur()/rate() read the record they read", {
    mods <- list(
      dur = "
        ka <- 1
        alag(depot) <- 0.4 * X
        dur(depot) <- exp(tq + eta_q) * X
        d/dt(depot) <- -ka * depot
      ",
      rate = "
        ka <- 1
        alag(depot) <- 0.4 * X
        rate(depot) <- exp(tq + eta_q) * X
        d/dt(depot) <- -ka * depot
      "
    )
    tq <- c(dur = log(2), rate = log(50))
    h <- 1e-5
    for (kind in names(mods)) {
      m <- rxode2(mods[[kind]], calcSens = "eta_q", eventSens = "jump")
      m0 <- rxode2(mods[[kind]])
      d <- .prdEv(if (kind == "dur") -2 else -1)
      sol <- function(mod, eta, interp, keep) {
        rxSolve(
          mod,
          d,
          params = c(tq = tq[[kind]], eta_q = eta),
          covsInterpolation = interp,
          addlKeepsCov = keep,
          nonmem = TRUE,
          durAtDoseTime = TRUE,
          rateAtDoseTime = TRUE,
          atol = 1e-12,
          rtol = 1e-12,
          returnType = "data.frame"
        )
      }
      for (interp in c("nocb", "locf")) {
        for (keep in c(FALSE, TRUE)) {
          lab <- paste(kind, interp, keep)
          s <- sol(m, 0, interp, keep)
          fd <- (sol(m0, h, interp, keep)$depot - sol(m0, -h, interp, keep)$depot) / (2 * h)
          expect_equal(s$rx__sens_depot_BY_eta_q__, fd, tolerance = 1e-5, label = lab)
        }
      }
    }
  })
})
