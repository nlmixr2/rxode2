# an alag() that reads a state or the dose history and is 0 when the records are
# first sorted is read again at the dose's time, like any other
rxTest({
  .ode <- "ka=1.5; ke=0.1; d/dt(depot) = -ka*depot; d/dt(center) = ka*depot - ke*center; "
  .times <- seq(0, 30, by = 0.5)
  .doses <- c(2.8, 8, 20)
  .ev <- data.frame(
    time = c(0, .doses, .times),
    amt = c(300, 100, 100, 100, rep(0, length(.times))),
    cmt = c("depot", rep("center", 3 + length(.times))),
    evid = c(rep(1, 4), rep(0, length(.times)))
  )
  .ev <- .ev[order(.ev$time, -.ev$evid), ]
  .solve <- function(model, data, ...) {
    rxSolve(model, data, atol = 1e-12, rtol = 1e-12, addDosing = FALSE, returnType = "data.frame", ...)
  }
  # the same doses with the lags given in the data
  .fixed <- function(lags, ...) {
    m <- rxode2(paste0(.ode, "alag(center) = lg"))
    d <- data.frame(.ev, lg = 0)
    d$lg[d$evid == 1 & d$cmt == "center"] <- lags
    .solve(m, d, ...)$center
  }
  # depot at the three dose times, from the dose of 300 at time 0
  .depot <- 300 * exp(-1.5 * .doses)

  .cases <- list(
    "a state" = list("0.02*depot", 0.02 * .depot),
    "a state, 0 at the first dose only" = list("0.02*depot*(t > 5)", 0.02 * .depot * (.doses > 5)),
    "a state, back to 0" = list("0.02*depot*(t < 5)", 0.02 * .depot * (.doses < 5)),
    "the dose history" = list("0.4*tad0(depot)", 0.4 * .doses)
  )

  for (.nm in names(.cases)) {
    test_that(paste("an alag() that is 0 at first reads", .nm), {
      m <- rxode2(paste0(.ode, "alag(center) = ", .cases[[.nm]][[1]]))
      want <- .fixed(.cases[[.nm]][[2]])
      for (meth in c("liblsoda", "dop853", "lsoda")) {
        expect_equal(.solve(m, .ev, method = meth)$center, want, tolerance = 1e-7)
      }
      expect_equal(.solve(m, .ev, tieOrder = "data")$center, want, tolerance = 1e-7)
    })
  }

  test_that("addl repeats of such a dose are read again too", {
    m <- rxode2(paste0(.ode, "alag(center) = 0.02*depot"))
    base <- et(amt = 300, cmt = "depot") |> et(.times)
    a <- base |> et(amt = 100, cmt = "center", time = 2.8, ii = 6, addl = 2)
    want <- .fixed(0.02 * 300 * exp(-1.5 * c(2.8, 8.8, 14.8)))
    .want <- rxode2(paste0(.ode, "alag(center) = (t > 2 && t < 3)*", 0.02 * 300 * exp(-1.5 * 2.8),
      " + (t > 8 && t < 9)*", 0.02 * 300 * exp(-1.5 * 8.8), " + (t > 14 && t < 15)*", 0.02 * 300 * exp(-1.5 * 14.8)))
    expect_equal(.solve(m, a)$center, .solve(.want, a)$center, tolerance = 1e-7)
  })

  test_that("a linCmt() model with an alag() of the dose history is lagged", {
    m <- rxode2("ka=1.5; cl=1; v=10; alag(central) = 0.4*tad0(); cp = linCmt()")
    m0 <- rxode2("ka=1.5; cl=1; v=10; alag(central) = lg; cp = linCmt()")
    d <- data.frame(
      time = c(0, 2.8, .times),
      amt = c(300, 100, rep(0, length(.times))),
      cmt = c("depot", rep("central", length(.times) + 1)),
      evid = c(1, 1, rep(0, length(.times))),
      lg = c(0, 0.4 * 2.8, rep(0, length(.times)))
    )
    d <- d[order(d$time, -d$evid), ]
    expect_equal(.solve(m, d)$cp, .solve(m0, d)$cp, tolerance = 1e-7)
  })

  test_that("the sensitivity to another lag is right when this one starts at 0", {
    m <- rxode2(paste0(.ode, "alag(depot) = exp(tlag); alag(center) = 0.4*tad0(depot)"), calcSens = "tlag")
    e <- et(amt = 300, cmt = "depot") |> et(amt = 100, cmt = "center", time = 2.8) |> et(c(1, 2.5, 3.9, 4.5, 6, 9))
    s <- function(p) {
      rxSolve(
        m,
        c(tlag = p),
        e,
        atol = 1e-12,
        rtol = 1e-12,
        atolSens = 1e-12,
        rtolSens = 1e-12,
        addDosing = FALSE,
        returnType = "data.frame"
      )
    }
    p <- log(0.437)
    h <- 1e-5
    expect_equal(s(p)$rx__sens_center_BY_tlag__, (s(p + h)$center - s(p - h)$center) / (2 * h), tolerance = 1e-5)
  })

  test_that("the example of #3271 and a lag that starts from a(0) are lagged", {
    ode <- "d/dt(depot) = -0.5*depot; d/dt(center) = -0.1*center; "
    m <- rxode2(paste0(ode, "alag(center) = 0.02*depot"))
    e <- et(amt = 100, cmt = "depot") |> et(amt = 100, cmt = "center", time = 2) |> et(c(3, 4, 8))
    lag <- 0.02 * 100 * exp(-1)
    expect_equal(
      .solve(m, e)$center,
      ifelse(c(3, 4, 8) < 2 + lag, 0, 100 * exp(-0.1 * (c(3, 4, 8) - 2 - lag))),
      tolerance = 1e-7
    )
    m <- rxode2(paste0(ode, "depot(0) = 100; alag(center) = 0.02*depot"))
    e <- et(amt = 100, cmt = "center", time = 0) |> et(c(1, 3, 6))
    expect_equal(.solve(m, e)$center, ifelse(c(1, 3, 6) < 2, 0, 100 * exp(-0.1 * (c(1, 3, 6) - 2))), tolerance = 1e-7)
  })

  test_that("a lag that is negative when it is read at its dose's time stops, naming it", {
    e <- et(amt = 100, cmt = "depot") |> et(amt = 100, cmt = "center", time = 2) |> et(c(1, 3))
    for (lag in c("-0.02*depot", "0.05 - 0.02*depot")) {
      m <- rxode2(paste0(.ode, "alag(center) = ", lag))
      for (meth in c("liblsoda", "dop853", "lsoda")) {
        expect_error(.solve(m, e, method = meth), "alag\\(center\\)' is negative")
      }
    }
    # whatever the size of the times
    far <- et(amt = 100, cmt = "depot", time = 1e9) |>
      et(amt = 100, cmt = "center", time = 1e9 + 2) |>
      et(1e9 + c(1, 3))
    m <- rxode2("d/dt(depot) = 0; d/dt(center) = -0.1*center; alag(center) = -0.01*depot")
    expect_error(rxSolve(m, far), "alag\\(center\\)' is negative")
    # a rounding error below 0 is 0
    expect_equal(
      .solve(rxode2(paste0(.ode, "alag(center) = -1e-12*depot")), e)$center,
      .solve(rxode2(paste0(.ode, "alag(center) = 0")), e)$center
    )
  })
})
