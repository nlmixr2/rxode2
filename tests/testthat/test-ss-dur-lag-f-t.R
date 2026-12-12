rxTest({
  # A steady-state infusion with a duration from the data (dur column) into a
  # compartment with alag() and an f() that reads t: the stop of the infusion
  # took f() at its own time, the start's at the lagged start, so a rate was
  # left running (central about -1e5 and no steady state)
  .mod <- function(f, ...) {
    rxode2(paste0(
      "f(depot) <- ", f, "\nalag(depot) <- lg\n",
      "d/dt(depot) <- -ka*depot\nd/dt(central) <- ka*depot - ke*central"
    ), ...)
  }
  .p <- c(ka = 1.3, ke = 0.2, lg = 0.7)
  .obs <- c(0.31, 1.7, 3.3, 5.2, 8.9, 10.4, 13.1)
  .ev <- function(ss, ii, dur, t0 = 24, n = 0, p = .p) {
    .n <- length(.obs)
    data.frame(
      id = 1,
      time = c(t0 - n * ii, t0 + .obs + 0.01),
      evid = c(1, rep(0, .n)),
      amt = c(100, rep(0, .n)),
      ii = c(ii, rep(0, .n)),
      ss = c(ss, rep(0, .n)),
      addl = c(n, rep(0, .n)),
      dur = c(dur, rep(0, .n)),
      cmt = "depot",
      WT = c(70, rep(c(70, 80), c(2, 5)))
    )
  }
  .sv <- function(m, e, p = .p, ...) {
    suppressWarnings(as.data.frame(rxSolve(m, p, e, atol = 1e-12, rtol = 1e-12, ...)))
  }
  test_that("ss with dur from the data, alag() and f() reading t equals many repeated doses", {
    for (.ss in 1:2) {
      for (.c in list(c(6, 2, 0.7), c(6, 8, 0.7), c(6, 2, 7), c(12, 8, 7))) {
        .q <- .p
        .q["lg"] <- .c[3]
        # f() is read once, at the lagged start
        .ref <- .mod(paste0("exp(0.1 + 0.02*", 24 + .c[3], ")"))
        .a <- .sv(.mod("exp(0.1 + 0.02*t)"), .ev(.ss, .c[1], .c[2]), .q)
        .b <- .sv(.ref, .ev(0, .c[1], .c[2], n = 60), .q)
        expect_equal(.a$central, .b$central, tolerance = 1e-8)
        .s <- .sv(.mod("exp(0.1 + 0.02*t)", calcSens = "lg"), .ev(.ss, .c[1], .c[2]), .q)
        expect_equal(.s[, c("depot", "central")], .a[, c("depot", "central")], tolerance = 1e-8)
      }
    }
  })
  test_that("ss with dur from the data, alag() and f() reading a covariate", {
    .a <- .sv(.mod("exp(0.1 + 0.02*WT)"), .ev(1, 6, 2), covsInterpolation = "nocb")
    .b <- .sv(.mod("exp(0.1 + 0.02*70)"), .ev(0, 6, 2, n = 60), covsInterpolation = "nocb")
    expect_equal(.a$central, .b$central, tolerance = 1e-8)
  })
})
