rxTest({
  # The windows a lagged steady state pushes read the event-sensitivity rows of
  # a modeled rate()/dur() at the dose record, where handleSS() read the
  # forward ones, also without doseAtRecord; they read the covariates at the
  # pushed time (here the observations' 0) (#2727).
  .obs <- data.frame(
    id = 1,
    time = seq(0.5, 30, by = 0.5),
    amt = 0,
    ss = 0,
    ii = 0,
    evid = 0,
    cmt = "central",
    rate = 0,
    D = 0,
    R = 0
  )
  for (.kind in c("dur", "rate")) {
    .txt <- paste0(
      "alag(central) = 2\n",
      if (.kind == "dur") "dur(central) = exp(tq)*D\n" else "rate(central) = exp(tq)*R\n",
      "d/dt(central) = -exp(lcl-lv)*central\n"
    )
    .ms <- suppressMessages(rxode2(.txt, calcSens = "tq", eventSens = "jump"))
    .m0 <- suppressMessages(rxode2(.txt))
    .p <- c(lcl = log(1), lv = log(10), tq = 0.1)
    for (.ss in 1:2) {
      test_that(paste0("a lagged ss = ", .ss, " modeled ", .kind, "() window reads its dose record's covariates"), {
        .d <- rbind(
          data.frame(
            id = 1,
            time = 0,
            amt = 100,
            ss = .ss,
            ii = 24,
            evid = 1,
            cmt = "central",
            rate = if (.kind == "dur") -2 else -1,
            D = 2,
            R = 50
          ),
          .obs
        )
        for (.akc in c(FALSE, TRUE)) {
          .sol <- function(m, p) {
            suppressMessages(suppressWarnings(rxSolve(
              m,
              p,
              .d,
              returnType = "data.frame",
              addlKeepsCov = .akc,
              durAtDoseTime = TRUE,
              rateAtDoseTime = TRUE,
              atol = 1e-12,
              rtol = 1e-12,
              ssAtol = 1e-12,
              ssRtol = 1e-12,
              ssAtolSens = 1e-12,
              ssRtolSens = 1e-12,
              cores = 1,
              method = "liblsoda"
            )))
          }
          .fd <- function(h) {
            .up <- .dn <- .p
            .up["tq"] <- .p[["tq"]] + h
            .dn["tq"] <- .p[["tq"]] - h
            (.sol(.m0, .up)$central - .sol(.m0, .dn)$central) / (2 * h)
          }
          .rich <- (4 * .fd(1e-3) - .fd(2e-3)) / 3
          expect_equal(.sol(.ms, .p)$rx__sens_central_BY_tq__, .rich, tolerance = 1e-6)
        }
      })
    }
  }
})
