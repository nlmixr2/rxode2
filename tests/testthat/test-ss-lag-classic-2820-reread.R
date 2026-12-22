rxTest({
  # hand-encoded classic ss tables whose stops repeat by addl solve as they do
  # written out row by row when another start of the rate is open (rxode2#2820)
  .m <- suppressMessages(.ssLagMod("drate"))
  .o <- transform(.ssLagHandObs, addl = 0, time = .ssLagHandObs$time * 3)
  .h <- transform(.ssLagHand(.m, .ssLagDose("drate", 100, 1)), addl = 0)
  .st <- .h[.h$evid %% 100 == 1 & .h$amt > 0, ]
  .sp <- .h[.h$evid %% 100 == 1 & .h$amt < 0, ]
  .start <- function(at, ...) transform(.st, time = at, ...)
  .stop <- function(at, ...) transform(.sp, time = at, ...)
  .ss <- function(...) .ssLagSeries(.m, ...)
  test_that("an ss record after a provisional pairing keeps its own stop", {
    .a <- .ss(580, 24, 0, 2, 29, 2)
    .stopRow <- nrow(.a)
    .d <- rbind(.a[-.stopRow, ], .start(35), .a[.stopRow, ], .ss(60, 24, 40, 0, 43), .stop(60))
    .ssLagExpectWritten(.m, .d, .o)
  })
  test_that("a plain stop's addl repeat leaves a waiting ss record unpaired, as written out", {
    .b <- .ss(120, 24, 14, 0, 20)
    .stopRow <- nrow(.b)
    .d <- rbind(
      .start(1, ii = 12, addl = 1),
      .b[-.stopRow, ],
      .stop(3, ii = 12, addl = 1),
      .b[.stopRow, ],
      .ss(600, 24, 10, 2, 40, 2),
      .start(5),
      .start(7),
      .stop(45)
    )
    .ssLagExpectWritten(.m, .d, .o)
  })
})
