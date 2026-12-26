rxTest({
  # With doseAtRecord, or addlKeepsCov alone, the event-sensitivity rows of a
  # modeled rate()/dur() read the dose record's covariates, as the forward
  # rate()/dur() does (#2718), also in the windows a lagged steady state
  # pushes (#2727).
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
  .dose <- function(r, kind) {
    data.frame(
      id = 1,
      time = 0,
      amt = r[1],
      ss = r[3],
      ii = r[2],
      evid = 1,
      cmt = "central",
      rate = if (kind == "dur") -2 else -1,
      D = r[4],
      R = r[1] / r[4]
    )
  }
  .regs <- list(
    "ss = 1" = list(c(100, 24, 1, 2)),
    "ss = 2" = list(c(100, 24, 2, 2)),
    "ss = 2 twins" = list(c(100, 24, 2, 2), c(40, 12, 2, 3)),
    "ss = 1 then ss = 2" = list(c(100, 24, 1, 2), c(40, 12, 2, 3)),
    "plain doses" = list(c(100, 0, 0, 2), c(40, 0, 0, 3))
  )
  # co-timed modeled rate() ss twins disagree with central differences even
  # without a covariate (#2738): only its single regimens and plain doses
  .rateRegs <- c("ss = 1", "ss = 2", "plain doses")
  for (.kind in c("dur", "rate")) {
    .txt <- paste0(
      "alag(central) = 2\n",
      if (.kind == "dur") "dur(central) = exp(tq)*D\n" else "rate(central) = exp(tq)*R\n",
      "d/dt(central) = -exp(lcl-lv)*central\n"
    )
    .ms <- suppressMessages(rxode2(.txt, calcSens = "tq", eventSens = "jump"))
    .m0 <- suppressMessages(rxode2(.txt))
    .p <- c(lcl = log(1), lv = log(10), tq = 0.1)
    for (.n in names(.regs)) {
      if (.kind == "rate" && !(.n %in% .rateRegs)) {
        next
      }
      test_that(
        paste0("event sensitivities of a lagged modeled ", .kind, "() read the dose record's covariates: ", .n),
        {
          .d <- rbind(do.call(rbind, lapply(.regs[[.n]], .dose, kind = .kind)), .obs)
          for (.opt in c("doseAtRecord", "addlKeepsCov")) {
            for (.tie in c("evid", "data")) {
              .sol <- function(m, p) {
                suppressMessages(suppressWarnings(rxSolve(
                  m,
                  p,
                  .d,
                  returnType = "data.frame",
                  doseAtRecord = .opt == "doseAtRecord",
                  addlKeepsCov = .opt == "addlKeepsCov",
                  durAtDoseTime = TRUE,
                  rateAtDoseTime = TRUE,
                  tieOrder = .tie,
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
              .s <- .sol(.ms, .p)
              .fd <- function(h) {
                .up <- .dn <- .p
                .up["tq"] <- .p[["tq"]] + h
                .dn["tq"] <- .p[["tq"]] - h
                (.sol(.m0, .up)$central - .sol(.m0, .dn)$central) / (2 * h)
              }
              .rich <- (4 * .fd(1e-3) - .fd(2e-3)) / 3
              expect_equal(.s$rx__sens_central_BY_tq__, .rich, tolerance = 1e-6)
            }
          }
        }
      )
    }
  }
})
