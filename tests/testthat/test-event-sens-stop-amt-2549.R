rxTest({
  # A dose into the same compartment while a modeled rate()/dur() infusion runs: the stop's jump sensitivities read
  # the infusion's own amount, not curDoseS[cmt], which the later dose changed (rxode2#2549).  Data and evid_()
  # starts sit right before their stop; a steady-state window stops as a fixed-rate record.  Central differences.
  .p <- c("eta_f", "tka")
  .th <- c(tka = log(0.5), eta_f = 0.2)
  .obs <- c(0, seq(0.13, 30, 0.21))
  .ctl <- list(
    durAtDoseTime = TRUE,
    rateAtDoseTime = TRUE,
    checkModeledRateDur = FALSE,
    atol = 1e-12,
    rtol = 1e-12,
    ssAtol = 1e-12,
    ssRtol = 1e-12
  )
  .modText <- function(line, rate) {
    paste0(
      "ka <- exp(tka)\n",
      line,
      "\n",
      "d/dt(depot) <- -ka * depot\n",
      "d/dt(central) <- ka * depot - central / 10\n",
      "if (t < 1e-8 && push > 0) {\n",
      "  evid_(1, 1, 100, 1, ",
      rate,
      ", 0, 0, 0)\n",
      "  evid_(1.5, 1, 30, 1, 0, 0, 0, 0)\n",
      "}\n"
    )
  }
  .expectFd <- function(m, ev, push, info) {
    .th0 <- c(.th, push = push)
    .sv <- function(pr) do.call(rxSolve, c(list(m, ev, pr), .ctl))
    sj <- .sv(.th0)
    h <- 1e-5
    for (.sp in .p) {
      pp <- .th0
      pp[.sp] <- pp[.sp] + h
      pm <- .th0
      pm[.sp] <- pm[.sp] - h
      sp <- .sv(pp)
      sm <- .sv(pm)
      for (.st in c("depot", "central")) {
        expect_equal(
          sj[[paste0("rx__sens_", .st, "_BY_", .sp, "__")]],
          (sp[[.st]] - sm[[.st]]) / (2 * h),
          tolerance = 1e-5,
          info = paste(info, .st, .sp)
        )
      }
    }
  }
  .cases <- list(
    list("rate(depot) <- 50*exp(eta_f)", -1),
    list("dur(depot) <- exp(eta_f + 1)", -2),
    list("f(depot) <- exp(eta_f)\nrate(depot) <- 50*exp(tka)", -1),
    list("f(depot) <- exp(eta_f)\ndur(depot) <- exp(tka) + 2", -2)
  )
  test_that("a bolus during a modeled infusion leaves the stop's amount alone (rxode2#2549)", {
    for (.c in .cases) {
      .r <- .c[[2]]
      .m <- rxode2(.modText(.c[[1]], .r), calcSens = .p)
      .expectFd(
        .m,
        et(time = 1, amt = 100, rate = .r, cmt = "depot") |> et(time = 1.5, amt = 30, cmt = "depot") |> et(.obs),
        0,
        paste("data", .c[[1]])
      )
      # the modeled start and the bolus pushed with evid_()
      .expectFd(.m, et(.obs), 1, paste("evid_", .c[[1]]))
      # a steady-state modeled start, and its addl repeat, with a bolus while each runs
      .expectFd(
        .m,
        et(time = 0, amt = 100, rate = .r, cmt = "depot", ii = 12, ss = 1, addl = 1) |>
          et(time = 0.5, amt = 30, cmt = "depot") |>
          et(time = 12.5, amt = 30, cmt = "depot") |>
          et(.obs),
        0,
        paste("ss", .c[[1]])
      )
    }
  })
})
