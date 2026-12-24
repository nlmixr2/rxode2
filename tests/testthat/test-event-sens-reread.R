rxTest({
  tol <- list(atol = 1e-12, rtol = 1e-12)
  .solve <- function(model, p, d, ...) do.call(rxSolve, c(list(model, p, d, ...), tol))
  .ev <- function(TIME, EVID, AMT, RATE, X) {
    data.frame(ID = 1, TIME = TIME, EVID = EVID, AMT = AMT, RATE = RATE, X = X)
  }
  .check <- function(txt, p, d, ...) {
    m <- rxode2(txt)
    s <- rxode2(txt, calcSens = names(p))
    plain <- .solve(m, p, d, ...)
    sens <- .solve(s, p, d, ...)
    expect_equal(sens$central, plain$central, tolerance = 1e-8)
    for (n in names(p)) {
      h <- 1e-5
      up <- dn <- p
      up[n] <- p[n] + h
      dn[n] <- p[n] - h
      fd <- (.solve(m, up, d, ...)$central - .solve(m, dn, d, ...)$central) / (2 * h)
      expect_equal(sens[[paste0("rx__sens_central_BY_", n, "__")]], fd, tolerance = 1e-5)
    }
  }
  kel <- "cp <- central/10; d/dt(central) <- -0.05*central;"
  rate <- paste("rate(central) <- tr*50/X;", kel)
  dur <- paste("dur(central) <- td*X;", kel)
  fl <- "f(central) <- exp(tf); alag(central) <- tl;"
  d1 <- .ev(c(0, 1, 2, 3, 6), c(1, 0, 0, 0, 0), c(100, 0, 0, 0, 0), c(-1, 0, 0, 0, 0), c(4, 2, 1, 1.5, 1))
  d2 <- d1
  d2$RATE <- c(-2, 0, 0, 0, 0)
  two <- .ev(
    c(0, 0.7, 1, 2, 3, 4.2, 8),
    c(1, 1, 0, 0, 0, 0, 0),
    c(100, 80, 0, 0, 0, 0, 0),
    c(-1, -1, 0, 0, 0, 0, 0),
    c(4, 3, 2, 1.5, 2.9, 1, 1)
  )
  two2 <- two
  two2$RATE <- c(-2, -2, 0, 0, 0, 0, 0)
  cut <- d2
  cut$X <- c(4, 4, 1, 1, 1)

  for (nonmem in c(FALSE, TRUE)) {
    test_that(paste("event sensitivities follow a re-read modeled rate() / dur(), nonmem =", nonmem), {
      .check(rate, c(tr = 1), d1, nonmem = nonmem)
      .check(dur, c(td = 1.3), d2, nonmem = nonmem)
      .check(paste(rate, fl), c(tr = 1, tf = 0.1, tl = 0.4), d1, nonmem = nonmem)
      .check(paste(dur, fl), c(td = 1.3, tf = 0.1, tl = 0.4), d2, nonmem = nonmem)
      # several running infusions
      .check(rate, c(tr = 0.8), two, nonmem = nonmem)
      .check(dur, c(td = 1.1), two2, nonmem = nonmem)
      # a new duration that ends the infusion now
      .check(dur, c(td = 1.3), cut, nonmem = nonmem)
      # a rate that reads the state, or the time
      .check(paste("rate(central) <- tr*(30+0.2*central);", kel), c(tr = 1), d1, nonmem = nonmem)
      .check(paste("rate(central) <- tr*(30+5*t);", kel), c(tr = 1), d1, nonmem = nonmem)
    })
  }

  test_that("an order or dose that cannot follow a re-read rate stops the solve", {
    s <- rxode2(rate, calcSens = "tr", calcSens2 = "tr")
    expect_error(rxSolve(s, c(tr = 1), d1))
    # nothing changes: still solved
    d <- d1
    d$X <- 2
    expect_error(rxSolve(s, c(tr = 1), d), NA)
  })
})
