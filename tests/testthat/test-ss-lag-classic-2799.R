rxTest({
  # a plain start of the same rate written after a repeating stop can take
  # the stop that, in time order, is the ss start's: the table then solves as
  # it does written out row by row (rxode2#2799)
  .m <- suppressMessages(.ssLagMod("drate"))
  .o <- transform(.ssLagHandObs, addl = 0, time = .ssLagHandObs$time * 3)
  .h <- transform(.ssLagHand(.m, .ssLagDose("drate", 100, 1)), addl = 0)
  .st <- .h[.h$evid %% 100 == 1 & .h$amt > 0, ]
  .sp <- .h[.h$evid %% 100 == 1 & .h$amt < 0, ]
  .h <- .h[.h$evid %% 100 != 1, ]
  .at <- function(r, t, ...) transform(r, time = r$time + t, ...)
  # each row with addl written out as its repeats, in place
  .expand <- function(d) {
    do.call(
      rbind,
      lapply(seq_len(nrow(d)), function(i) {
        .r <- d[i, ]
        if (.r$addl == 0) {
          return(.r)
        }
        .ii <- if (.r$evid %% 100 == 1) 0 else .r$ii
        do.call(rbind, lapply(0:.r$addl, function(k) transform(.r, time = .r$time + k * .r$ii, ii = .ii, addl = 0)))
      })
    )
  }
  .s <- transform(.st, ii = 24, addl = 2)
  .late <- .at(.sp, 24, ii = 24, addl = 2)
  test_that("a same-rate start written after a repeating stop does not keep its pairing", {
    for (.extra in list(
      rbind(.at(.st, 1), .sp),
      rbind(.at(.st, 1), .at(.sp, 2)),
      rbind(.at(.st, 3), .at(.sp, -1)),
      # the plain stop is past the ss start's first repeat
      rbind(.at(.st, 1), .at(.sp, 20)),
      # the plain starts and stops repeat by addl
      rbind(.at(.st, 1, ii = 2, addl = 1), .at(.sp, -3, ii = 2, addl = 1))
    )) {
      .d <- rbind(.h, .s, .late, .extra)
      expect_equal(.ssLagSolve(.m, .d, .o), .ssLagSolve(.m, .expand(.d), .o), tolerance = 1e-5)
    }
  })
  test_that("an infusion longer than ii with a plain infusion in its first interval", {
    # either start could own either stop: the table reads as written out
    .a <- .ssLagAddl(.m, .ssLagDose("drate", 600, 1))
    .d <- rbind(.a, .at(.st, 1), .at(.sp, -2))
    expect_equal(.ssLagSolve(.m, .d, .o), .ssLagSolve(.m, .expand(.d), .o), tolerance = 1e-5)
  })
  test_that("a twin series' own stop repeat does not withdraw the pairing", {
    # the twin repeats every 12: its stop at 14 closes its own start at 12
    .oData <- transform(.ssLagObs, addl = 0, time = .ssLagObs$time * 3)
    .a <- .ssLagDose("drate", 600, 1)
    .b <- transform(.ssLagDose("drate", 40, 2), ii = 12)
    .hb <- transform(.ssLagHand(.m, .b), addl = 0)
    .rep <- .hb$ii == 0 & .hb$evid %% 100 == 1
    .hb$ii[.rep] <- 12
    .hb$addl[.rep] <- 2
    .want <- .ssLagSolve(.m, transform(rbind(.a, .b), addl = 2), .oData)
    expect_equal(.ssLagSolve(.m, rbind(.ssLagAddl(.m, .a), .hb), .o), .want, tolerance = 1e-5)
  })
})
