rxTest({
  # A modeled rate()/dur() that reads the dose history: the stop's jump
  # sensitivities read it as the infusion's start left it, not with a dose given
  # while the infusion ran (rxode2#2530).
  .p <- c("eta_f", "tka")
  .th <- c(tka = log(0.5), eta_f = 0.2)
  .modText <- function(line) {
    paste0(
      "ka <- exp(tka)\n",
      line,
      "\n",
      "d/dt(depot) <- -ka * depot\n",
      "d/dt(central) <- ka * depot - central / 10\n"
    )
  }
  # two infusions into depot, the second starting while the first runs
  .ev <- function(rate) {
    et(time = 1, amt = 100, rate = rate, cmt = "depot") |>
      et(time = 1.5, amt = 50, rate = rate, cmt = "depot") |>
      et(seq(0.13, 12, 0.21))
  }

  # two subjects; the second gets a bolus into central while its infusion runs
  .ev2 <- function(rate) {
    .a <- as.data.frame(.ev(rate))
    .b <- as.data.frame(.ev(rate) |> et(time = 1.7, amt = 20, cmt = "central"))
    .a$id <- 1L
    .b$id <- 2L
    rbind(.a, .b)
  }
  # the jump sensitivities of `line` against central differences of `fdModel`
  # (the jump model itself when NULL)
  .expectFd <- function(line, rate, ctl, fdModel = NULL, ev = .ev) {
    .mj <- rxode2(.modText(line), calcSens = .p)
    .mfd <- if (is.null(fdModel)) .mj else rxode2(.modText(line), calcSens = .p, eventSens = fdModel)
    .e <- ev(rate)
    # tight: the differences of a re-read infusion's end are lost in the default tolerances
    .sv <- function(m, pr) do.call(rxSolve, c(list(m, .e, pr, atol = 1e-12, rtol = 1e-12), ctl))
    sj <- .sv(.mj, .th)
    h <- 1e-5
    for (.sp in .p) {
      pp <- .th
      pp[.sp] <- pp[.sp] + h
      pm <- .th
      pm[.sp] <- pm[.sp] - h
      sp <- .sv(.mfd, pp)
      sm <- .sv(.mfd, pm)
      for (.st in c("depot", "central")) {
        fd <- (sp[[.st]] - sm[[.st]]) / (2 * h)
        expect_equal(
          sj[[paste0("rx__sens_", .st, "_BY_", .sp, "__")]],
          fd,
          tolerance = 1e-4,
          info = paste(line, .st, .sp)
        )
      }
    }
  }

  .cases <- list(
    list("dur(depot) <- exp(eta_f + 0.004*podo0())", -2),
    list("rate(depot) <- 50*exp(eta_f + 0.004*podo0())", -1),
    list("dur(depot) <- exp(eta_f + 0.1*tlast0())", -2),
    list("rate(depot) <- 50*exp(eta_f + 0.1*tlast0())", -1),
    # f() of the infusion read at its stop
    list("f(depot) <- exp(eta_f + 0.004*podo0())\nrate(depot) <- 50*exp(tka)", -1),
    list("f(depot) <- exp(eta_f + 0.004*podo0())\ndur(depot) <- exp(tka) + 1", -2)
  )

  test_that("a modeled rate()/dur() reading the dose history keeps it to the stop (rxode2#2530)", {
    for (.c in .cases) {
      .expectFd(.c[[1]], .c[[2]], list(durAtDoseTime = TRUE, rateAtDoseTime = TRUE), "fd")
    }
  })

  test_that("the same with the default re-read controls, against the jump model's own solve (rxode2#2530)", {
    for (.c in .cases) {
      .expectFd(.c[[1]], .c[[2]], list())
    }
  })

  test_that("two subjects, a per-compartment dose history and a bolus into another compartment (rxode2#2530)", {
    .ctl <- list(durAtDoseTime = TRUE, rateAtDoseTime = TRUE)
    .expectFd("dur(depot) <- exp(eta_f + 0.1*tlast0(depot))", -2, .ctl, "fd", .ev2)
    .expectFd("rate(depot) <- 50*exp(eta_f + 0.004*podo0(depot))", -1, .ctl, "fd", .ev2)
    .expectFd("dur(depot) <- exp(eta_f + 0.004*podo0())", -2, .ctl, "fd", .ev2)
  })

  test_that("second order: the stop's terms read the start's dose history (rxode2#2530)", {
    .ctl <- list(durAtDoseTime = TRUE, rateAtDoseTime = TRUE)
    for (.c in .cases) {
      .m1 <- rxode2(.modText(.c[[1]]), calcSens = .p)
      .m2 <- rxode2(.modText(.c[[1]]), calcSens = .p, calcSens2 = .p)
      .e <- .ev(.c[[2]])
      .sv <- function(m, pr) do.call(rxSolve, c(list(m, .e, pr), .ctl))
      .s2 <- .sv(.m2, .th)
      h <- 1e-5
      for (.q in .p) {
        pp <- .th
        pp[.q] <- pp[.q] + h
        pm <- .th
        pm[.q] <- pm[.q] - h
        sp <- .sv(.m1, pp)
        sm <- .sv(.m1, pm)
        for (.sp in .p) {
          .col <- paste0("rx__sens_central_BY_", .sp, "_BY_", .q, "__")
          if (!.col %in% names(.s2)) {
            next
          }
          .c1 <- paste0("rx__sens_central_BY_", .sp, "__")
          fd <- (sp[[.c1]] - sm[[.c1]]) / (2 * h)
          expect_equal(.s2[[.col]], fd, tolerance = 1e-4, info = paste(.c[[1]], .col))
        }
      }
    }
  })
})
