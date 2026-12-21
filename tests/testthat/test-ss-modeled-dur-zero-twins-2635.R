rxTest({
  # Co-timed lagged steady-state doses with a modeled dur() of 0 into one
  # compartment are each read as a bolus from their own start/stop records,
  # not the other regimen's (#2635).
  .mod <- function(lag, dur) {
    .d <- if (dur) "dur(central) <- 0\n" else ""
    rxode2(paste0(
      "cl <- 1\nv <- 10\nalag(central) <- ", lag, "\n", .d,
      "d/dt(central) <- -cl/v*central"
    ))
  }
  .dose <- function(amt, ii, ss, rate) {
    data.frame(
      id = 1,
      time = 0,
      amt = amt,
      ss = ss,
      ii = ii,
      evid = 1,
      cmt = "central",
      rate = rate
    )
  }
  .obs <- data.frame(
    id = 1,
    time = seq(0.5, 40, 0.5),
    amt = 0,
    ss = 0,
    ii = 0,
    evid = 0,
    cmt = "central",
    rate = 0
  )
  .ev <- function(regs, rate) {
    do.call(rbind, c(lapply(regs, function(r) .dose(r[1], r[2], r[3], rate)), list(.obs)))
  }
  .regs <- list(
    "equal amounts and ii" = list(c(100, 24, 2), c(100, 24, 2)),
    "different amounts" = list(c(100, 24, 2), c(40, 24, 2)),
    "different ii" = list(c(100, 24, 2), c(40, 12, 2)),
    "three regimens" = list(c(100, 24, 2), c(40, 12, 2), c(10, 6, 2)),
    "ss = 1 then ss = 2" = list(c(100, 24, 1), c(40, 12, 2)),
    "ss = 2 then ss = 1" = list(c(100, 24, 2), c(40, 12, 1)),
    "a plain dose between" = list(c(100, 24, 2), c(30, 24, 0), c(40, 12, 2)),
    "a plain dose of the same amount first" = list(c(100, 0, 0), c(100, 24, 2), c(100, 12, 2))
  )
  for (.lag in c(0, 2, 30)) {
    .md <- .mod(.lag, TRUE)
    .mb <- .mod(.lag, FALSE)
    for (.n in names(.regs)) {
      test_that(paste0("co-timed lagged ss doses with dur() = 0 solve as boluses: ", .n, ", alag ", .lag), {
        for (.tie in c("evid", "data")) {
          .w <- rxSolve(.mb, .ev(.regs[[.n]], 0), tieOrder = .tie)
          .r <- rxSolve(.md, .ev(.regs[[.n]], -2), tieOrder = .tie)
          expect_false(anyNA(.r$central))
          expect_equal(.r$central, .w$central, tolerance = 1e-6)
        }
      })
    }
  }
})
