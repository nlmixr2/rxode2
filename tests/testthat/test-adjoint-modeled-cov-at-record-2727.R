rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # With doseAtRecord or addlKeepsCov the one-step adjoint's dR/dtheta of a modeled rate()/dur()
  # reads its dose record's covariates, as the forward rate()/dur() does: two
  # co-timed lagged doses with their own covariate keep their own (#2727).
  test_that("one-step adjoint: co-timed lagged modeled rate()/dur() doses read their own covariates", {
    .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\nalag(depot) <- 2\n"
    .obs <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 30, 40)
    .ev <- data.frame(
      id = 1,
      time = c(6, 6, .obs),
      amt = c(100, 40, rep(0, 8)),
      rate = c(-1, -1, rep(0, 8)),
      evid = c(1, 1, rep(0, 8)),
      cmt = "depot",
      WT = c(70, 90, rep(80, 8))
    )
    .evDur <- .ev
    .evDur$rate[.evDur$evid == 1] <- -2
    .cases <- list(
      rate = list(m = "rate(depot) <- r*WT/70", ev = .ev),
      dur = list(m = "dur(depot) <- 50/r*WT/70", ev = .evDur),
      rateF = list(m = "rate(depot) <- r*WT/70\nf(depot) <- fb*WT/70", ev = .ev),
      durF = list(m = "dur(depot) <- 50/r*WT/70\nf(depot) <- fb*WT/70", ev = .evDur)
    )
    for (.nm in names(.cases)) {
      .txt <- paste0(.base, .cases[[.nm]]$m)
      .p <- c(ka = 1.2, k = 0.2, r = 20)
      if (grepl("fb", .txt)) {
        .p <- c(.p, fb = 0.8)
      }
      for (.opt in c("doseAtRecord", "addlKeepsCov")) {
        for (.tie in c("evid", "data")) {
          .fd <- .adjFd(
            .txt,
            .cases[[.nm]]$ev,
            .p,
            rateAtDoseTime = TRUE,
            durAtDoseTime = TRUE,
            doseAtRecord = .opt == "doseAtRecord",
            addlKeepsCov = .opt == "addlKeepsCov",
            tieOrder = .tie
          )
          for (.m in c("rk4s", "dop853s")) {
            .a <- as.data.frame(rxSolveAdjointRk4(
              .txt,
              .cases[[.nm]]$ev,
              params = .p,
              calcSens = names(.p),
              method = .m,
              atol = 1e-10,
              rtol = 1e-10,
              rateAtDoseTime = TRUE,
              durAtDoseTime = TRUE,
              doseAtRecord = .opt == "doseAtRecord",
              addlKeepsCov = .opt == "addlKeepsCov",
              tieOrder = .tie
            ))
            for (.n in names(.fd)) {
              expect_equal(.a[[.n]], .fd[[.n]], tolerance = 1e-6, label = paste(.nm, .opt, .tie, .m, .n))
            }
          }
        }
      }
    }
  })
})
