rxTest({
  # second and third order of f() reading a covariate for a lagged infusion
  # with an addl repeat: a data duration (f() at the arrival; its stop's window
  # reads f() as the start did), a data rate and a modeled rate() (f() at the
  # dose record), for each addlKeepsCov
  .mk <- function(kind) {
    .ev <- data.frame(
      time = c(0, 1, 2, 2.5, 4.5, 6.5, 8, 9.5, 12.5, 14),
      evid = c(1, rep(0, 9)),
      amt = c(320, rep(0, 9)),
      ii = c(4, rep(0, 9)),
      addl = c(1, rep(0, 9)),
      rate = c(switch(kind, ddur = 0, drate = 160, mrate = -1), rep(0, 9)),
      cmt = c("depot", rep(NA, 9)),
      id = 1L
    )
    if (kind == "ddur") {
      .ev$dur <- c(2, rep(0, 9))
    }
    .ev$WT <- .esCovWt(.ev$time)
    .ev
  }
  .p <- c(lka = log(1.2), lcl = log(3), lv = log(30), tf = 0.1, b = 1, tl = log(3))

  for (.k in c("ddur", "drate", "mrate")) {
    test_that(paste("second and third order, a lagged addl infusion:", .k), {
      .txt <- paste0(
        "d/dt(depot) = -exp(lka)*depot
d/dt(central) = exp(lka)*depot - exp(lcl-lv)*central
f(depot) = exp(tf + b*WT/100)
alag(depot) = exp(tl)\n",
        if (.k == "mrate") "rate(depot) = exp(td)" else ""
      )
      .pk <- if (.k == "mrate") c(.p, td = log(160)) else .p
      .ev <- .mk(.k)
      for (.akc in c(FALSE, TRUE)) {
        for (.ci in c("locf", "linear", "spline")) {
          .w <- .esCovHigher(
            .txt,
            .ev,
            .pk,
            c("tf", "b", "tl"),
            .ev$time[.ev$evid == 0],
            covsInterpolation = .ci,
            addlKeepsCov = .akc
          )
          .lab <- paste(.k, .ci, "addlKeepsCov", .akc)
          expect_gt(.w[["n3"]], 0)
          expect_lt(.w[["second"]], 1e-6, label = paste(.lab, "second order"))
          expect_lt(.w[["third"]], 1e-6, label = paste(.lab, "third order"))
        }
      }
    })
  }
})
