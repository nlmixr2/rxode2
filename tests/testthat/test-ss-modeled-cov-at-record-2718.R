rxTest({
  # With doseAtRecord, a modeled rate()/dur() is read with its dose record's
  # covariates, also when a lagged steady state reads its start again: co-timed
  # regimens with their own covariate solve as the same regimens given with
  # the rate or duration in the data (#2718).  durAtDoseTime/rateAtDoseTime
  # keep the observations (D = R = 0) from re-reading them.
  .mod <- function(kind) {
    .extra <- switch(kind, mdur = "dur(central) <- D;", mrate = "rate(central) <- R;", "")
    eval(parse(
      text = sprintf(
        "function() { ini({ cl <- 1; v <- 10 }); model({ alag(central) <- 2; %s d/dt(central) <- -cl/v*central }) }",
        .extra
      )
    ))
  }
  .obs <- data.frame(
    id = 1,
    time = seq(0.5, 30, by = 0.5),
    amt = 0,
    ss = 0,
    ii = 0,
    evid = 0,
    cmt = "central",
    rate = 0,
    D = 0,
    R = 0
  )
  .solve <- function(m, d, tie) {
    suppressMessages(suppressWarnings(
      rxSolve(
        m,
        rbind(d, .obs),
        returnType = "data.frame",
        doseAtRecord = TRUE,
        durAtDoseTime = TRUE,
        rateAtDoseTime = TRUE,
        tieOrder = tie
      )$central
    ))
  }
  .dose <- function(amt, ii, ss, D) {
    data.frame(
      id = 1,
      time = 0,
      amt = amt,
      ss = ss,
      ii = ii,
      evid = 1,
      cmt = "central",
      rate = 0,
      D = D,
      R = amt / D
    )
  }
  .mw <- suppressMessages(.mod("data"))
  for (.kind in c("mdur", "mrate")) {
    .m <- suppressMessages(.mod(.kind))
    .regs <- list(
      "ss = 2 twins" = list(c(100, 24, 2, 2), c(40, 12, 2, 3)),
      "ss = 2 twins, equal amounts" = list(c(100, 24, 2, 2), c(100, 12, 2, 3)),
      "ss = 1 then ss = 2" = list(c(100, 24, 1, 2), c(40, 12, 2, 3)),
      "ss = 2 then ss = 1" = list(c(100, 24, 2, 2), c(40, 12, 1, 3)),
      "plain doses" = list(c(100, 0, 0, 2), c(40, 0, 0, 3))
    )
    for (.n in names(.regs)) {
      test_that(paste0("co-timed ", .kind, " doses read their own covariates: ", .n), {
        .d <- do.call(rbind, lapply(.regs[[.n]], function(r) .dose(r[1], r[2], r[3], r[4])))
        .w <- .d
        .w$rate <- .w$amt / .w$D
        .d$rate <- if (.kind == "mdur") -2 else -1
        for (.tie in c("evid", "data")) {
          .r <- .solve(.m, .d, .tie)
          expect_false(anyNA(.r))
          expect_equal(.r, .solve(.mw, .w, .tie), tolerance = 1e-5)
        }
      })
    }
  }
})
