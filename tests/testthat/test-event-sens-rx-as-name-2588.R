rxTest({
  # A user state whose name starts with rx_as_ (like an adjoint tangent copy) but is not rx_as_<state>_<suffix> for
  # another state of the model is a plain compartment: its jump event sensitivities match central differences
  # (rxode2#2588).
  .p <- c("eta_f", "tka")
  .th <- c(tka = log(0.5), eta_f = 0.2)
  .obs <- c(0, seq(0.13, 30, 0.21))
  .ctl <- list(
    durAtDoseTime = TRUE,
    rateAtDoseTime = TRUE,
    checkModeledRateDur = FALSE,
    atol = 1e-12,
    rtol = 1e-12
  )
  .expectFd <- function(m, ev, sts, info) {
    .sv <- function(pr) do.call(rxSolve, c(list(m, ev, pr), .ctl))
    sj <- .sv(.th)
    h <- 1e-5
    for (.sp in .p) {
      pp <- .th
      pp[.sp] <- pp[.sp] + h
      pm <- .th
      pm[.sp] <- pm[.sp] - h
      sp <- .sv(pp)
      sm <- .sv(pm)
      for (.st in sts) {
        expect_equal(
          sj[[paste0("rx__sens_", .st, "_BY_", .sp, "__")]],
          (sp[[.st]] - sm[[.st]]) / (2 * h),
          tolerance = 1e-5,
          info = paste(info, .st, .sp)
        )
      }
    }
    sj
  }
  # the rx_as_ state's solve is the plain one's (FD alone cannot see a wrong dose)
  .expectSame <- function(sj, ref, nm, info) {
    expect_equal(sj[[nm]], ref[["depot"]], tolerance = 1e-8, info = paste(info, nm))
    expect_equal(sj[["central"]], ref[["central"]], tolerance = 1e-8, info = paste(info, "central"))
  }
  .modText <- function(nm, lines) {
    gsub(
      "DEP",
      nm,
      paste0(
        "ka <- exp(tka)\n",
        lines,
        "\nd/dt(DEP) <- -ka * DEP\n",
        "d/dt(central) <- ka * DEP - central / 10\n"
      )
    )
  }
  test_that("a rx_as_ state with rate() and dur() is not a tangent copy (rxode2#2588)", {
    .lines <- "rate(DEP) <- 50*exp(eta_f)\ndur(DEP) <- exp(eta_f + 1)"
    .ref <- list()
    for (.nm in c("depot", "rx_as_depot", "rx_as_depot+")) {
      # rx_as_depot+: a state named depot too (rx_as_depot is still not rx_as_depot_<suffix>)
      .both <- .nm == "rx_as_depot+"
      .nm <- sub("+", "", .nm, fixed = TRUE)
      .txt <- .modText(.nm, .lines)
      if (.both) {
        .txt <- paste0(.txt, "d/dt(depot) <- -depot/3\n")
      }
      .m <- rxode2(.txt, calcSens = .p)
      for (.r in c(-1, -2)) {
        .sj <- .expectFd(
          .m,
          et(time = 1, amt = 100, rate = .r, cmt = .nm) |> et(.obs),
          c(.nm, "central"),
          paste(.nm, .r)
        )
        if (.nm == "depot" && !.both) {
          .ref[[as.character(.r)]] <- .sj
        } else {
          .expectSame(.sj, .ref[[as.character(.r)]], .nm, .r)
        }
      }
    }
  })
  test_that("a rx_as_ state with alag() and f() keeps its fixed infusion (rxode2#2588)", {
    .lines <- "alag(DEP) <- exp(eta_f)\nf(DEP) <- exp(tka)"
    for (.nm in c("depot", "rx_as_depot")) {
      .m <- rxode2(.modText(.nm, .lines), calcSens = .p)
      .sj <- .expectFd(.m, et(time = 1, amt = 100, rate = 40, cmt = .nm) |> et(.obs), c(.nm, "central"), .nm)
      if (.nm == "depot") {
        .ref <- .sj
      } else {
        .expectSame(.sj, .ref, .nm, "alag")
      }
    }
  })
  test_that("a rx_as_ target of splitInfusion() keeps its infusion copy (rxode2#2588)", {
    .solve <- function(nm, extra, rate) {
      .m <- rxode2(gsub(
        "PER",
        nm,
        paste0(
          "splitInfusion(depot, depot, PER)\nf(PER) <- exp(eta_f)\n",
          extra,
          "d/dt(depot) <- -ka*depot\nd/dt(PER) <- -PER/5\n"
        )
      ))
      .s <- rxSolve(
        .m,
        et(time = 1, amt = 100, rate = rate, cmt = "depot") |> et(seq(0, 10, 0.5)),
        c(ka = 1, eta_f = 0.2),
        checkModeledRateDur = FALSE
      )
      .s[[nm]]
    }
    # f() only (fixed-rate copy) and f() with rate() (modeled-rate copy)
    for (.c in list(list("", 40), list("rate(PER) <- 30\nrate(depot) <- 20\n", -1))) {
      expect_equal(.solve("rx_as_peri", .c[[1]], .c[[2]]), .solve("peri", .c[[1]], .c[[2]]), info = .c[[1]])
    }
  })
})
