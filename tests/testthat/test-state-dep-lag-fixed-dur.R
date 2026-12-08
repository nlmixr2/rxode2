rxTest({
  # Fixed-duration infusions whose alag() reads a state: the start and the stop
  # move together and the whole amount is infused
  test_that("a fixed-duration infusion's start and stop move with its state-dependent alag()", {
    # s decays from 4, so s(2) = 4 * exp(-1); the infusion into b runs 2 at rate 5
    .m <- rxode2({
      s(0) <- 4
      d/dt(s) <- -0.5 * s
      d/dt(a) <- 0
      d/dt(b) <- 0
      alag(a) <- s
      alag(b) <- s
    })
    .obs <- c(1, 3, 4, 5, 6, 7, 8, 20)
    .inf <- data.frame(id = 1, time = 2, evid = 1, cmt = "b", amt = 10, dur = 2)
    .bol <- data.frame(id = 1, time = 2, evid = 1, cmt = "a", amt = 10, dur = 0)
    .at2 <- data.frame(id = 1, time = 2, evid = 0, cmt = "a", amt = 0, dur = 0)
    .o <- data.frame(id = 1, time = .obs, evid = 0, cmt = "a", amt = 0, dur = 0)
    .cases <- list(
      "infusion" = rbind(.o, .inf),
      "infusion and bolus" = rbind(.o, .inf, .bol),
      "infusion and record" = rbind(.o, .inf, .at2)
    )
    for (.cn in names(.cases)) {
      for (.keep in c(FALSE, TRUE)) {
        for (.dar in c(FALSE, TRUE)) {
          .lab <- paste(.cn, "addlKeepsCov", .keep, "doseAtRecord", .dar)
          .s <- rxSolve(
            .m,
            .cases[[.cn]],
            addlKeepsCov = .keep,
            doseAtRecord = .dar,
            atol = 1e-10,
            rtol = 1e-10,
            returnType = "data.frame"
          )
          .s <- .s[.s$time %in% .obs, ]
          # the lag is read at the dose's data time, s(2)
          .start <- 2 + 4 * exp(-1)
          # the infusion keeps its duration, so it delivers its whole amount
          expect_equal(.s$b, pmin(pmax(.obs - .start, 0) * 5, 10), tolerance = 1e-7, label = .lab)
        }
      }
    }
  })

  test_that("a fixed-duration infusion solves as the same fixed-rate infusion under a state-dependent alag()", {
    .m <- rxode2({
      s(0) <- 4
      d/dt(s) <- -0.5 * s
      d/dt(a) <- -0.1 * a
      alag(a) <- s
    })
    .obs <- c(1, 3, 4, 5, 6, 7, 8, 10, 14, 20)
    .mk <- function(.rate, .dur, .evid = 1, .addl = 1, .ss = 0, .at2 = FALSE) {
      .z <- data.frame(id = 1, time = .obs, evid = 0, cmt = "a", amt = 0, rate = 0, dur = 0, ii = 0, addl = 0, ss = 0)
      .d <- rbind(
        data.frame(
          id = 1,
          time = 2,
          evid = .evid,
          cmt = "a",
          amt = 10,
          rate = .rate,
          dur = .dur,
          ii = 3,
          addl = .addl,
          ss = .ss
        ),
        .z
      )
      if (.at2) {
        .d <- rbind(.d, transform(.z[1, ], time = 2))
      }
      .d
    }
    .cases <- list(
      "addl" = list(),
      "ss" = list(.addl = 0, .ss = 1),
      "evid 4" = list(.evid = 4),
      "record at the dose" = list(.at2 = TRUE)
    )
    for (.cn in names(.cases)) {
      for (.keep in c(FALSE, TRUE)) {
        for (.dar in c(FALSE, TRUE)) {
          .sv <- function(.rate, .dur) {
            .s <- rxSolve(
              .m,
              do.call(.mk, c(list(.rate, .dur), .cases[[.cn]])),
              addlKeepsCov = .keep,
              doseAtRecord = .dar,
              atol = 1e-10,
              rtol = 1e-10,
              returnType = "data.frame"
            )
            .s$a[.s$time %in% .obs & !duplicated(.s$time)]
          }
          expect_equal(
            .sv(0, 2),
            .sv(5, 0),
            tolerance = 1e-10,
            label = paste(.cn, "addlKeepsCov", .keep, "doseAtRecord", .dar)
          )
        }
      }
    }
  })

  test_that("a fixed-duration infusion's stop is its state-dependent start plus the duration", {
    # the lag also reads a covariate that changes at the stop's data time (4)
    .m <- rxode2({
      s(0) <- 4
      d/dt(s) <- -0.5 * s
      d/dt(b) <- 0
      alag(b) <- s * wt
    })
    .obs <- c(1, 3, 4, 5, 6, 7, 8, 20)
    .d <- rbind(
      data.frame(id = 1, time = 2, evid = 1, cmt = "b", amt = 10, dur = 2, wt = 1),
      data.frame(id = 1, time = .obs, evid = 0, cmt = "b", amt = 0, dur = 0, wt = ifelse(.obs < 4, 1, 2))
    )
    .start <- 2 + 4 * exp(-1)
    for (.keep in c(FALSE, TRUE)) {
      for (.dar in c(FALSE, TRUE)) {
        .s <- rxSolve(
          .m,
          .d,
          addlKeepsCov = .keep,
          doseAtRecord = .dar,
          atol = 1e-10,
          rtol = 1e-10,
          returnType = "data.frame"
        )
        .s <- .s[.s$time %in% .obs, ]
        expect_equal(
          .s$b,
          pmin(pmax(.obs - .start, 0) * 5, 10),
          tolerance = 1e-7,
          label = paste("addlKeepsCov", .keep, "doseAtRecord", .dar)
        )
      }
    }
  })

  test_that("a state-lagged fixed-duration infusion reads f() covariates by addlKeepsCov", {
    # wt is 1 before 3, 2 from 3 and 4 from 5; the infusion's data time is 2
    # and its lagged start 2 + s(2) = 3.47
    .m <- rxode2({
      s(0) <- 4
      d/dt(s) <- -0.5 * s
      d/dt(b) <- 0
      alag(b) <- s
      f(b) <- wt
    })
    .d <- rbind(
      data.frame(id = 1, time = c(0, 3, 5), evid = 2, cmt = "b", amt = 0, dur = 0, wt = c(1, 2, 4)),
      data.frame(id = 1, time = 2, evid = 1, cmt = "b", amt = 10, dur = 2, wt = 1),
      data.frame(id = 1, time = c(3.6, 5.3, 6, 8), evid = 0, cmt = "b", amt = 0, dur = 0, wt = c(2, 4, 4, 4))
    )
    for (.keep in c(TRUE, FALSE)) {
      .s <- rxSolve(.m, .d, addlKeepsCov = .keep, atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
      .s <- .s[!duplicated(.s$time), ]
      .b <- setNames(.s$b, .s$time)
      # addlKeepsCov = TRUE reads wt at the data time (1), FALSE at the lagged
      # start (2)
      expect_equal(unname((.b["5.3"] - .b["3.6"]) / 1.7), if (.keep) 5 else 10, tolerance = 1e-7)
      # the stop removes the rate its start added
      expect_equal(unname(.b["8"] - .b["6"]), 0, tolerance = 1e-7)
    }
  })
})
