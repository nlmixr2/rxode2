rxTest({
  # A modeled rate()/dur()/f() reading the dose history on an infusion pushed
  # with evid_() or given at steady state, with another dose arriving before
  # its stop: the stop's jump sensitivities read the history as the start left
  # it (rxode2#2530, rxode2#2550).
  .p <- c("eta_f", "tka")
  .th <- c(tka = log(0.5), eta_f = 0.2)
  .modText <- function(line, push = "") {
    paste0(
      "ka <- exp(tka)\n",
      line,
      "\n",
      "d/dt(depot) <- -ka * depot\n",
      "d/dt(central) <- ka * depot - central / 10\n",
      push
    )
  }
  .obs <- function() et(c(0, seq(0.13, 12, 0.21)))
  # two infusions into depot pushed from the model, the second starting while
  # the first runs
  .push <- function(rate) {
    sprintf(
      "if (t < 1e-8) {\n evid_(1, 1, 100, 1, %d, 0, 0, 0)\n evid_(1.5, 1, 50, 1, %d, 0, 0, 0)\n}\n",
      rate,
      rate
    )
  }
  # a steady-state infusion into depot, then a dose while it runs; ss = 2 adds
  # its steady state to a bolus given before it
  .evSs <- function(ss, ii = 12) {
    function(rate) {
      .e <- et(time = 1, amt = 100, rate = rate, cmt = "depot", ss = ss, ii = ii) |>
        et(time = 1.5, amt = 50, rate = rate, cmt = "depot") |>
        et(seq(0.13, 12, 0.21))
      if (ss == 2) {
        .e <- .e |> et(time = 0.3, amt = 30, cmt = "central")
      }
      .e
    }
  }
  .solver <- function(ev, rate, ctl, pushed) {
    .e <- if (pushed) .obs() else ev(rate)
    function(m, pr) do.call(rxSolve, c(list(m, .e, pr), ctl))
  }
  .model <- function(line, rate, pushed, ...) {
    rxode2(.modText(line, if (pushed) .push(rate) else ""), calcSens = .p, ...)
  }
  .bump <- function(sp, h) {
    .r <- .th
    .r[sp] <- .r[sp] + h
    .r
  }
  # first order: the jump sensitivities against central differences of the
  # "fd" model (the jump model itself when fdModel is NULL)
  .expectFd <- function(line, rate, ctl, fdModel = NULL, ev = NULL) {
    .pushed <- is.null(ev)
    .mj <- .model(line, rate, .pushed)
    .mfd <- if (is.null(fdModel)) .mj else .model(line, rate, .pushed, eventSens = fdModel)
    .sv <- .solver(ev, rate, ctl, .pushed)
    sj <- .sv(.mj, .th)
    h <- 1e-5
    for (.sp in .p) {
      sp <- .sv(.mfd, .bump(.sp, h))
      sm <- .sv(.mfd, .bump(.sp, -h))
      for (.st in c("depot", "central")) {
        expect_equal(
          sj[[paste0("rx__sens_", .st, "_BY_", .sp, "__")]],
          (sp[[.st]] - sm[[.st]]) / (2 * h),
          tolerance = 1e-4,
          info = paste(line, .st, .sp)
        )
      }
    }
  }
  # second order: against central differences of the first-order sensitivities
  .expectFd2 <- function(line, rate, ctl, ev = NULL) {
    .pushed <- is.null(ev)
    .m1 <- .model(line, rate, .pushed)
    .m2 <- .model(line, rate, .pushed, calcSens2 = .p)
    .sv <- .solver(ev, rate, ctl, .pushed)
    .s2 <- .sv(.m2, .th)
    h <- 1e-5
    .n <- 0L
    for (.q in .p) {
      sp <- .sv(.m1, .bump(.q, h))
      sm <- .sv(.m1, .bump(.q, -h))
      for (.sp in .p) {
        .col <- paste0("rx__sens_central_BY_", .sp, "_BY_", .q, "__")
        if (!.col %in% names(.s2)) {
          next
        }
        .n <- .n + 1L
        .c1 <- paste0("rx__sens_central_BY_", .sp, "__")
        expect_equal(
          .s2[[.col]],
          (sp[[.c1]] - sm[[.c1]]) / (2 * h),
          tolerance = 1e-4,
          info = paste(line, .col)
        )
      }
    }
    expect_gt(.n, 0L)
  }

  .cases <- list(
    list("dur(depot) <- exp(eta_f + 0.004*podo0())", -2),
    list("rate(depot) <- 50*exp(eta_f + 0.004*podo0())", -1),
    list("dur(depot) <- exp(eta_f + 0.1*tlast0())", -2),
    list("rate(depot) <- 50*exp(eta_f + 0.1*tlast0())", -1),
    list("f(depot) <- exp(eta_f + 0.004*podo0())\nrate(depot) <- 50*exp(tka)", -1),
    list("f(depot) <- exp(eta_f + 0.004*podo0())\ndur(depot) <- exp(tka) + 1", -2)
  )
  .atDose <- list(durAtDoseTime = TRUE, rateAtDoseTime = TRUE)
  .scenarios <- list(
    "pushed with evid_()" = NULL,
    "ss = 1" = .evSs(1),
    "ss = 2" = .evSs(2),
    # the infusions last longer than ii: several pushed stops of one ss dose
    "ss = 1 longer than ii" = .evSs(1, 1)
  )

  for (.nm in names(.scenarios)) {
    .ev <- .scenarios[[.nm]]
    # f() with a dur() longer than ii and a dose during it is rxode2#2577
    .cs <- if (.nm == "ss = 1 longer than ii") .cases[-6] else .cases

    test_that(paste0("a modeled infusion ", .nm, " keeps its start's dose history to the stop (rxode2#2550)"), {
      for (.c in .cs) {
        .expectFd(.c[[1]], .c[[2]], .atDose, "fd", .ev)
      }
    })

    test_that(paste0("the same, ", .nm, ", with the default re-read controls (rxode2#2550)"), {
      for (.c in .cs) {
        .expectFd(.c[[1]], .c[[2]], list(), NULL, .ev)
      }
    })

    test_that(paste0("second order, ", .nm, ", under both sets of controls (rxode2#2550)"), {
      for (.c in .cs) {
        .expectFd2(.c[[1]], .c[[2]], .atDose, .ev)
        .expectFd2(.c[[1]], .c[[2]], list(), .ev)
      }
    })
  }
})
