# A dose's modeled duration and F are read at its own record when the
# records it sits among are reordered: by an earlier input still running
# (no lag) or by alag() (#1916), under both addlKeepsCov settings.
rxTest({
  test_that("a modeled duration reads its own OCC when an earlier input overlaps it, without a lag (#1916)", {
    .m <- function() {
      model({
        d <- 0.8
        if (OCC == 1) d <- 10.4
        dur(depot) <- d
        d / dt(depot) <- -depot
        d / dt(central) <- depot - 0.2 * central
      })
    }
    .t <- c(3, 6.5, 8, 12, 20)
    .ev <- data.frame(
      id = 1,
      time = c(0, 6, .t),
      amt = c(100, 100, rep(0, 5)),
      evid = c(1, 1, rep(0, 5)),
      cmt = c("depot", "depot", rep("central", 5)),
      rate = c(-2, -2, rep(0, 5)),
      OCC = c(1L, 2L, ifelse(.t < 6, 1L, 2L))
    )
    .ev <- .ev[order(.ev$time, -.ev$evid), ]
    for (.keeps in c(TRUE, FALSE)) {
      .s <- as.data.frame(rxSolve(
        .m,
        .ev,
        addDosing = FALSE,
        covsInterpolation = "locf",
        addlKeepsCov = .keeps,
        durAtDoseTime = TRUE
      ))
      expect_equal(
        .s$depot,
        .depotExact(.s$time, c(0, 6), c(10.4, 0.8)),
        tolerance = 1e-4
      )
    }
  })

  test_that("a lagged fixed-rate infusion stops after its own record's F (#1916)", {
    .m <- function() {
      model({
        alag(depot) <- 2.7
        fd <- 0.5
        if (OCC == 1) fd <- 1.5
        f(depot) <- fd
        d / dt(depot) <- -depot
        d / dt(central) <- depot - 0.2 * central
      })
    }
    .t <- c(5, 14, 16, 20, 30, 36)
    .ev <- data.frame(
      id = 1,
      time = c(12, 24, .t),
      amt = c(100, 100, rep(0, 6)),
      evid = c(1, 1, rep(0, 6)),
      cmt = c("depot", "depot", rep("central", 6)),
      rate = c(10, 10, rep(0, 6)),
      OCC = c(1L, 2L, ifelse(.t < 24, 1L, 2L))
    )
    .ev <- .ev[order(.ev$time, -.ev$evid), ]
    for (.keeps in c(TRUE, FALSE)) {
      for (.dar in c(FALSE, TRUE)) {
        .s <- as.data.frame(rxSolve(
          .m,
          .ev,
          addDosing = FALSE,
          covsInterpolation = "locf",
          addlKeepsCov = .keeps,
          doseAtRecord = .dar
        ))
        # F scales the duration at the fixed rate 10
        expect_equal(
          .s$depot,
          .depotExact(.s$time, c(12, 24) + 2.7, c(15, 5), c(150, 50)),
          tolerance = 1e-4
        )
      }
    }
  })
})
