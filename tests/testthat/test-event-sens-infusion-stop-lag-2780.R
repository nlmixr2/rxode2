rxTest({
  test_that("an infusion stop reads d(alag) at its start's record (#2780)", {
    .p <- c(k = 0.2, l = 0.7, tau = 2)
    .solve <- function(.m, .p, .ev, .rec) {
      as.data.frame(rxSolve(
        .m,
        .p,
        .ev,
        method = "dop853",
        atol = 1e-11,
        rtol = 1e-11,
        cores = 1L,
        doseAtRecord = .rec
      ))
    }
    .dose <- list(
      rate = et(amt = 3, time = 5, cmt = "y2", rate = 2),
      dur = et(amt = 3, time = 5, cmt = "y2", dur = 2),
      addl = et(amt = 3, time = 5, cmt = "y2", rate = 2, ii = 6, addl = 1),
      late = et(amt = 3, time = 1000.1, cmt = "y2", dur = 2.3)
    )
    # during and after each infusion
    .obs <- c(6, 8, 9, 14, 20, 1001.5, 1004)
    for (.lag in c("l*delay(y, tau)/10", "l*t/1000+tau*k")) {
      .m <- rxode2(
        paste0("y(0)<-10\nd/dt(y) <- 0.5-k*y\nd/dt(y2) <- -0.1*y2\nalag(y2) <- ", .lag),
        calcSens = names(.p),
        calcJac = TRUE
      )
      expect_equal(.m$eventSens, "jump")
      .cases <- expand.grid(n = names(.dose), rec = c(TRUE, FALSE), stringsAsFactors = FALSE)
      for (.i in seq_len(nrow(.cases))) {
        .n <- .cases$n[.i]
        .rec <- .cases$rec[.i]
        # a fixed-duration stop without doseAtRecord does not follow a delayed lag yet
        if (!.rec && .n %in% c("dur", "late") && grepl("delay", .lag, fixed = TRUE)) {
          next
        }
        .ev <- .dose[[.n]] |> et(.obs)
        .s <- .solve(.m, .p, .ev, .rec)
        for (.q in names(.p)) {
          .up <- .dn <- .p
          .up[.q] <- .up[.q] + 1e-4
          .dn[.q] <- .dn[.q] - 1e-4
          expect_equal(
            .s[[paste0("rx__sens_y2_BY_", .q, "__")]],
            (.solve(.m, .up, .ev, .rec)$y2 - .solve(.m, .dn, .ev, .rec)$y2) / 2e-4,
            tolerance = 1e-5,
            info = paste(.lag, .n, .rec, .q)
          )
        }
      }
    }
  })
})
