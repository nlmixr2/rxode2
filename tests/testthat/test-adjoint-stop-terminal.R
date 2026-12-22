rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # An observation at the time of an infusion stop that moves with the
  # parameters reads the state after it, as the forward event sensitivities do.
  # No step follows a stop at the last record time, so liblsodaadj has no
  # segment there and has to transpose the stop at the observation itself.
  .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\n"
  .cases <- list(
    f = list(
      txt = paste0(.base, "f(depot) <- fd"),
      p = c(ka = 1.2, k = 0.2, fd = 0.5),
      e = et(amt = 144, cmt = "depot", rate = 12),
      stop = 6
    ),
    rate = list(
      txt = paste0(.base, "rate(depot) <- exp(lr)"),
      p = c(ka = 1.2, k = 0.2, lr = log(24)),
      e = et(amt = 96, cmt = "depot", rate = -1),
      stop = 96 / exp(log(24))
    ),
    dur = list(
      txt = paste0(.base, "dur(depot) <- exp(ld)"),
      p = c(ka = 1.2, k = 0.2, ld = log(4)),
      e = et(amt = 96, cmt = "depot", rate = -2),
      stop = exp(log(4))
    ),
    lag = list(
      txt = paste0(.base, "alag(depot) <- tl"),
      p = c(ka = 1.2, k = 0.2, tl = 1),
      e = et(amt = 96, cmt = "depot", rate = 24),
      stop = 5
    )
  )
  for (.cn in names(.cases)) {
    test_that(paste("an observation at a moving infusion stop that ends the data:", .cn), {
      .cs <- .cases[[.cn]]
      .m <- rxode2(.cs$txt, calcSens = names(.cs$p), eventSens = "jump")
      # at the stop, a rounding error before and after it, and with a later record
      for (.t in list(.cs$stop, .cs$stop * (1 - 4e-16), .cs$stop * (1 + 4e-16), c(.cs$stop, 11))) {
        .e <- et(.cs$e, c(1, .t))
        .ref <- as.data.frame(rxSolve(.m, .e, params = .cs$p, atol = 1e-12, rtol = 1e-12))
        .a <- as.data.frame(rxSolveAdjointRk4(
          .cs$txt,
          .e,
          params = .cs$p,
          calcSens = names(.cs$p),
          method = "liblsodaadj",
          atol = 1e-12,
          rtol = 1e-12
        ))
        .sn <- grep("^rx__sens_", names(.ref), value = TRUE)
        expect_equal(.a[, .sn], .ref[, .sn], tolerance = 1e-6)
      }
    })
  }
})
