rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # An observation at the time of an infusion stop that moves with the
  # parameters (a fixed rate stretched by f(), a modeled rate()) reads the state
  # after the stop, as the forward event sensitivities do (#2388).  The state has
  # a kink there, so a finite difference is no reference: the forward jump
  # sensitivities are.
  .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\n"
  .fwd <- function(txt, e, p) {
    .m <- rxode2(txt, calcSens = names(p), eventSens = "jump")
    as.data.frame(rxSolve(
      .m,
      e,
      params = p,
      atol = 1e-12,
      rtol = 1e-12,
      ssAtol = 1e-12,
      ssRtol = 1e-12,
      ssAtolSens = 1e-12,
      ssRtolSens = 1e-12
    ))
  }
  .txtF <- paste0(.base, "f(depot) <- fd")
  .pF <- c(ka = 1.2, k = 0.2, fd = 0.5)
  .txtR <- paste0(.base, "rate(depot) <- exp(lr)")
  .pR <- c(ka = 1.2, k = 0.2, lr = log(24))
  # f() = 0.5 ends a rate-12 infusion of amt at amt / 24, an observation time
  .cases <- list(
    single = list(txt = .txtF, p = .pF, e = et(amt = 144, cmt = "depot", rate = 12) |> et(c(1, 3, 6, 11))),
    addl = list(
      txt = .txtF,
      p = .pF,
      e = et(amt = 144, cmt = "depot", rate = 12, ii = 12, addl = 1) |> et(c(1, 3, 6, 11, 18, 20))
    ),
    ssEqIi = list(
      txt = .txtF,
      p = .pF,
      e = et(amt = 144, cmt = "depot", ss = 1, ii = 12, rate = 12) |> et(c(1, 3, 6, 11, 13, 18, 23))
    ),
    ssLong = list(
      txt = .txtF,
      p = .pF,
      e = et(amt = 192, cmt = "depot", ss = 1, ii = 12, rate = 12) |> et(c(1, 3, 8, 11))
    ),
    ssShort = list(
      txt = .txtF,
      p = .pF,
      e = et(amt = 96, cmt = "depot", ss = 1, ii = 12, rate = 12) |> et(c(1, 3, 4, 11))
    ),
    modeledRate = list(txt = .txtR, p = .pR, e = et(amt = 96, cmt = "depot", rate = -1) |> et(c(1, 3, 4, 11))),
    # a multiply, replace or reset at the time of the stop
    multiply = list(
      txt = .txtF,
      p = .pF,
      e = et(amt = 144, cmt = "depot", rate = 12) |> et(time = 6, evid = 6, amt = 0.5, cmt = "depot") |> et(c(1, 6, 11))
    ),
    replace = list(
      txt = .txtF,
      p = .pF,
      e = et(amt = 144, cmt = "depot", rate = 12) |> et(time = 6, evid = 5, amt = 3, cmt = "depot") |> et(c(1, 6, 11))
    ),
    reset = list(
      txt = .txtF,
      p = .pF,
      e = et(amt = 144, cmt = "depot", rate = 12) |>
        et(time = 6, evid = 3) |>
        et(amt = 20, time = 6, cmt = "depot") |>
        et(c(1, 6, 11))
    ),
    resetModeled = list(
      txt = .txtR,
      p = .pR,
      e = et(amt = 96, cmt = "depot", rate = -1) |>
        et(time = 4, evid = 3) |>
        et(amt = 20, time = 4, cmt = "depot") |>
        et(c(1, 4, 11))
    )
  )
  for (.cn in names(.cases)) {
    test_that(paste("an observation at a moving infusion stop reads the state after it:", .cn), {
      .cs <- .cases[[.cn]]
      .ref <- .fwd(.cs$txt, .cs$e, .cs$p)
      .sn <- grep("^rx__sens_", names(.ref), value = TRUE)
      for (.m in c("dop853s", "ros4s", "radauiia5s", "dop853s+ros4s", "liblsodaadj")) {
        .a <- rxSolveAdjointRk4(
          .cs$txt,
          .cs$e,
          params = .cs$p,
          calcSens = names(.cs$p),
          method = .m,
          atol = 1e-10,
          rtol = 1e-10,
          hmax = 0.1
        )
        for (.n in .sn) {
          expect_lt(max(abs(.a[[.n]] - .ref[[.n]])), 1e-5, label = paste(.cn, .m, .n))
        }
      }
    })
  }
})
