rxTest({
  # a stop repeating with the start's ii and addl is read as closing the
  # start's occurrences in order only while there are as many stops as starts
  # (rxode2#2787)
  .mod <- .ssLagMod
  .obs <- .ssLagObs
  .dose <- .ssLagDose
  .hand <- .ssLagHand
  .solve <- .ssLagSolve
  .addl <- .ssLagAddl
  test_that("a stop left over withdraws a repeating stop's pairing", {
    .o <- transform(.ssLagHandObs, addl = 0, time = .ssLagHandObs$time * 2.5)
    .oData <- transform(.obs, addl = 0, time = .obs$time * 2.5)
    .m <- suppressMessages(.mod("drate"))
    .h <- transform(.hand(.m, .dose("drate", 100, 1)), addl = 0)
    .st <- .h[.h$evid %% 100 == 1 & .h$amt > 0, ]
    .sp <- .h[.h$evid %% 100 == 1 & .h$amt < 0, ]
    .h <- .h[.h$evid %% 100 != 1, ]
    # a stop repeating with the start's ii and addl that begins one interval
    # late, an extra stop for the first dose after it, and a fourth start:
    # the repeating stop is not the first dose's (rxode2#2787)
    .late <- transform(.sp, time = .sp$time + 24, ii = 24, addl = 2)
    .fourth <- transform(.st, time = .st$time + 72)
    .written <- rbind(
      .h,
      .st,
      transform(.st, time = .st$time + 24),
      transform(.st, time = .st$time + 48),
      .fourth,
      transform(.sp, time = .sp$time + 24),
      transform(.sp, time = .sp$time + 48),
      transform(.sp, time = .sp$time + 72),
      .sp
    )
    .o3 <- transform(.o, time = .o$time * 1.2)
    .want <- .solve(.m, .written, .o3)
    for (.order in list(c(1, 2), c(2, 1))) {
      .viaAddl <- rbind(.h, transform(.st, ii = 24, addl = 2), .fourth, rbind(.late, .sp)[.order, ])
      expect_equal(.solve(.m, .viaAddl, .o3), .want, tolerance = 1e-5, label = paste(.order, collapse = "/"))
    }
    # the stop left over is an addl repeat of another stop, or follows a plain
    # start written after the repeating stop
    .at <- function(r, t, ...) transform(r, time = r$time + t, ...)
    .viaAddl <- rbind(.h, transform(.st, ii = 24, addl = 2), .fourth, .late)
    .written <- .written[seq_len(nrow(.written) - 1), ]
    for (.extra in list(
      list(rbind(.at(.st, 1), .at(.sp, -2, ii = 2, addl = 1)), rbind(.at(.st, 1), .at(.sp, -2), .sp)),
      list(rbind(.at(.st, 2), .sp, .at(.sp, 35)), rbind(.at(.st, 2), .sp, .at(.sp, 35)))
    )) {
      expect_equal(
        .solve(.m, rbind(.viaAddl, .extra[[1]]), .o3),
        .solve(.m, rbind(.written, .extra[[2]]), .o3),
        tolerance = 1e-5
      )
    }
    # an infusion longer than ii keeps its stop when a later stop follows it
    .a <- .dose("drate", 600, 1)
    .plain <- data.frame(id = 1, time = 70, amt = 20, ii = 0, evid = 10101, cmt = "central", addl = 0)
    .got <- .solve(.m, rbind(.addl(.m, .a), .plain, transform(.plain, time = 72, amt = -20)), .o3)
    .want <- .solve(
      .m,
      rbind(transform(.a, addl = 2), transform(.a, time = 70, ss = 0, ii = 0, addl = 0, amt = 40)),
      transform(.oData, time = .oData$time * 1.2)
    )
    expect_equal(.got, .want, tolerance = 1e-5)
    # nor when a plain start between its repeats is written before its stop:
    # the stop's repeats close the start's own repeats, not that start
    .r <- .addl(.m, .a)
    .stop <- .r$amt < 0 & .r$evid %% 100 == 1
    .got <- .solve(
      .m,
      rbind(
        .r[!.stop, ],
        transform(.plain, time = 35),
        .r[.stop, ],
        transform(.plain, time = 37, amt = -20),
        transform(.plain, time = 0),
        transform(.plain, time = 2, amt = -20)
      ),
      .o3
    )
    .want <- .solve(
      .m,
      rbind(
        transform(.a, addl = 2),
        transform(.a, time = 35, ss = 0, ii = 0, addl = 0, amt = 40),
        transform(.a, time = 0, ss = 0, ii = 0, addl = 0, amt = 40)
      ),
      transform(.oData, time = .oData$time * 1.2)
    )
    expect_equal(.got, .want, tolerance = 1e-5)
    # nor when a later series without an ss record has a stop left over
    .tw <- .dose("drate", 40, 2)
    .b <- transform(.plain, time = 100, ii = 24, addl = 2)
    .got <- .solve(
      .m,
      rbind(
        .r,
        .addl(.m, .tw),
        .b,
        transform(.plain, time = 172),
        transform(.b, time = 126, amt = -20),
        transform(.plain, time = 102, amt = -20)
      ),
      .o3
    )
    .want <- .solve(
      .m,
      rbind(transform(rbind(.a, .tw), addl = 2), transform(.a, time = 100, ss = 0, addl = 3, amt = 40)),
      transform(.oData, time = .oData$time * 1.2)
    )
    expect_equal(.got, .want, tolerance = 1e-5)
  })
})
