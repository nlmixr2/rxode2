rxTest({
  # f() of a lagged infusion with an addl repeat: a data duration reads it at
  # the arrival (the dose record with doseAtRecord), a data rate and a modeled
  # rate()/dur() at the dose record's time; addlKeepsCov keeps the record's
  # covariates for the repeat as for a bolus
  .mk <- function(kind) {
    .ev <- data.frame(
      time = c(0, 1, 2, 2.5, 4.5, 6.5, 8, 9.5, 12.5, 14),
      evid = c(1, rep(0, 9)),
      amt = c(320, rep(0, 9)),
      ii = c(4, rep(0, 9)),
      addl = c(1, rep(0, 9)),
      rate = c(switch(kind, ddur = 0, drate = 160, mdur = -2, mrate = -1), rep(0, 9)),
      cmt = c("depot", rep(NA, 9)),
      id = 1L
    )
    if (kind == "ddur") {
      .ev$dur <- c(2, rep(0, 9))
    }
    .ev$WT <- .esCovWt(.ev$time)
    .ev
  }
  .txt <- function(kind) {
    paste0(
      "d/dt(depot) = -exp(lka)*depot
d/dt(central) = exp(lka)*depot - exp(lcl-lv)*central
f(depot) = exp(tf + b*WT)
alag(depot) = exp(tl)\n",
      switch(kind, mdur = "dur(depot) = exp(td)", mrate = "rate(depot) = exp(td)", "")
    )
  }
  .p <- c(lka = log(1.2), lcl = log(3), lv = log(30), tf = 0.1, b = 0.01, tl = log(3))

  for (.k in c("ddur", "drate", "mdur", "mrate")) {
    test_that(paste("a lagged addl infusion:", .k), {
      .ev <- .mk(.k)
      .pk <- if (.k %in% c("mdur", "mrate")) c(.p, td = if (.k == "mdur") log(2) else log(160)) else .p
      # no observation at a start or stop (3, 7, ...): the state has a kink there
      .ob <- setdiff(.ev$time[.ev$evid == 0], c(5, 9))
      # a rate infusion's stop moves with f(): a smaller step keeps the
      # difference's truncation error below the tolerance for b
      .h <- if (.k %in% c("drate", "mrate")) 5e-5 else 1e-3
      for (.akc in c(FALSE, TRUE)) {
        for (.ci in .esCovInterp) {
          for (.dar in c(FALSE, TRUE)) {
            # a data duration reads f() at its arrival: the lag column carries
            # the covariate's slope there
            .cs <- if (.k == "ddur") c("tf", "b", "tl") else c("tf", "b")
            .e <- .esCovFirst(
              .txt(.k),
              .ev,
              .pk,
              .cs,
              .ob,
              h = .h,
              addlKeepsCov = .akc,
              covsInterpolation = .ci,
              doseAtRecord = .dar
            )
            expect_lt(max(.e), 1e-5, label = paste(.k, "addlKeepsCov", .akc, .ci, "doseAtRecord", .dar))
          }
        }
      }
    })
  }

  test_that("addlKeepsCov: an infusion and its addl repeat read the dose record's covariates", {
    # f*amt of each dose, read off a compartment that only collects it
    for (.k in c("bolus", "drate", "mdur")) {
      .m <- rxode2(paste0(
        "d/dt(depot) = 0
f(depot) = exp(tf + b*WT)
alag(depot) = exp(tl)\n",
        if (.k == "mdur") "dur(depot) = exp(td)" else ""
      ))
      .ev <- data.frame(
        time = c(0, 1, 2, 4.5, 9.5, 12.5, 30),
        evid = c(1, rep(0, 6)),
        amt = c(320, rep(0, 6)),
        ii = c(10, rep(0, 6)),
        addl = c(1, rep(0, 6)),
        rate = c(switch(.k, bolus = 0, drate = 160, mdur = -2), rep(0, 6)),
        cmt = c("depot", rep(NA, 6)),
        id = 1L
      )
      .ev$WT <- .esCovWt(.ev$time)
      .s <- as.data.frame(rxSolve(
        .m,
        c(tf = 0.1, b = 0.01, tl = log(3), td = log(2)),
        .ev,
        addlKeepsCov = TRUE,
        atol = 1e-12,
        rtol = 1e-12
      ))
      .a1 <- .s$depot[.s$time == 12.5]
      .a2 <- .s$depot[.s$time == 30] - .a1
      expect_equal(c(.a1, .a2), rep(320 * exp(0.1 + 0.01 * 70), 2), tolerance = 1e-8, label = .k)
    }
  })
})
