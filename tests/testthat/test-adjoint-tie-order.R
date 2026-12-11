rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # Under tieOrder = "data" an observation listed before a co-timed event reads the
  # state before that event, so its sensitivities must not carry the event's jump
  # (issue #2311: abs applied every event at the observation's time).
  .txt <- paste0(
    "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\n",
    "center(0) <- c0\nf(depot) <- bio"
  )
  .p <- c(ka = 1.2, k = 0.2, c0 = 5, bio = 0.8)
  .ev <- function(time, evid, amt, cmt) {
    data.frame(id = 1, time = time, evid = evid, amt = amt, cmt = cmt)
  }
  .scen <- list(
    obsDose = .ev(c(0, 1, 2, 2, 3), c(1, 0, 0, 1, 0), c(100, 0, 0, 50, 0), c(1, 2, 2, 1, 2)),
    obsMultiply = .ev(c(0, 1, 2, 2, 3), c(1, 0, 0, 6, 0), c(100, 0, 0, 0.5, 0), c(1, 2, 2, 2, 2)),
    obsReplace = .ev(c(0, 1, 2, 2, 3), c(1, 0, 0, 5, 0), c(100, 0, 0, 7, 0), c(1, 2, 2, 2, 2)),
    obsDoseObs = .ev(c(0, 1, 2, 2, 2, 3), c(1, 0, 0, 1, 0, 0), c(100, 0, 0, 50, 0, 0), c(1, 2, 2, 1, 2, 2)),
    obsDoseT0 = .ev(c(0, 0, 1, 2), c(0, 1, 0, 0), c(0, 100, 0, 0), c(2, 1, 2, 2)),
    obsDoseLast = .ev(c(0, 1, 2, 2), c(1, 0, 0, 1), c(100, 0, 0, 50), c(1, 2, 2, 1))
  )
  .meths <- c("rk4s", "ros4s", "radauiia5s", "dop853s+ros4s", "cvodesadj", "abs")

  test_that("an observation before a co-timed event does not see it (tieOrder = 'data')", {
    for (.nm in names(.scen)) {
      .e <- .scen[[.nm]]
      .ref <- .adjFd(.txt, .e, .p, tieOrder = "data")
      for (.m in .meths) {
        .a <- rxSolveAdjointRk4(
          .txt,
          .e,
          params = .p,
          calcSens = names(.p),
          method = .m,
          atol = 1e-10,
          rtol = 1e-10,
          hmin = if (.m %in% c("rk4s", "abs")) 0.001 else 0,
          tieOrder = "data"
        )
        expect_equal(nrow(.a), length(.ref[[1]]), label = paste(.nm, .m, "rows"))
        for (.cn in names(.ref)) {
          expect_lt(max(abs(.a[[.cn]] - .ref[[.cn]])), 1e-6, label = paste(.nm, .m, .cn))
        }
      }
    }
  })
})
