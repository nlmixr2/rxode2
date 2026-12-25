rxTest({
  # The pushed stop of an unlagged steady-state modeled infusion read the second- and third-order tables of rate(),
  # dur() and f() at the stop an earlier steady-state dose pushed, with that dose's covariates (nlmixr2/nlmixr2est#2590)
  .cs <- c("tf", "td")
  .mod <- function(dose) {
    rxode2(
      paste0(
        "d/dt(depot) = -0.9*depot\n",
        "d/dt(central) = 0.9*depot - 0.13*central\n",
        "f(depot) = exp(tf*WT/70)\n",
        dose
      ),
      calcSens = .cs,
      calcSens2 = .cs,
      calcSens3 = .cs
    )
  }
  .p <- c(tf = 0.1, td = 0.05)
  .obs <- c(0.7, 3.1, 6.3, 10.3, 12.9, 15.1, 19.3, 23.6)
  .ev <- function(rate, ss) {
    .d <- rbind(
      data.frame(time = c(0, 12), amt = 100, rate = rate, ii = c(12, 24), ss = ss, evid = 1, cmt = 1),
      data.frame(time = .obs, amt = 0, rate = 0, ii = 0, ss = 0, evid = 0, cmt = 2)
    )
    .d <- .d[order(.d$time, .d$evid == 0), ]
    # differs between the two doses, not while an infusion runs
    .d$WT <- ifelse(.d$time > 6, 71, 60)
    .d
  }
  .sens <- function(...) paste0("rx__sens_central_BY_", paste(c(...), collapse = "_BY_"), "__")
  .check <- function(mod, rate, ss) {
    .d <- .ev(rate, ss)
    .sol <- function(p) {
      as.data.frame(rxSolve(
        mod,
        p,
        .d,
        cores = 1,
        atol = 1e-12,
        rtol = 1e-12,
        ssAtol = 1e-12,
        ssRtol = 1e-12,
        maxSS = 5000L
      ))
    }
    .s <- .sol(.p)
    expect_true(all(c(.sens("td"), .sens("td", "tf"), .sens("td", "tf", "td")) %in% names(.s)))
    for (.q in .cs) {
      .up <- .dn <- .p
      .up[.q] <- .up[.q] + 1e-4
      .dn[.q] <- .dn[.q] - 1e-4
      .fd <- (.sol(.up) - .sol(.dn)) / 2e-4
      # each order against the difference of the order below it
      expect_equal(.s[[.sens(.q)]], .fd$central, tolerance = 1e-5)
      for (.a in .cs) {
        expect_equal(.s[[.sens(.a, .q)]], .fd[[.sens(.a)]], tolerance = 1e-5)
        for (.b in .cs) {
          expect_equal(.s[[.sens(.a, .b, .q)]], .fd[[.sens(.a, .b)]], tolerance = 1e-5)
        }
      }
    }
  }
  .dose <- c(rate = "rate(depot) = 33*exp(td)*WT/70\n", dur = "dur(depot) = 3*exp(td)*70/WT\n")
  for (.n in names(.dose)) {
    test_that(paste0("a second steady-state modeled ", .n, "() dose reads its own covariates at every order"), {
      .m <- .mod(.dose[[.n]])
      .rate <- if (.n == "rate") -1 else -2
      .check(.m, .rate, c(1, 2))
      .check(.m, .rate, c(1, 1))
    })
  }
})
