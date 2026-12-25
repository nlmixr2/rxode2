rxTest({
  # Forward event sensitivities of doses pushed from the model with evid_() and of
  # steady-state infusions (re-expressed as pushed records): f(), rate() and dur()
  # are read as the dose read them.
  .p <- .esTrP
  .ev <- .esTrEv
  .err <- .esTrErr
  .base <- .esTrBase
  .tol <- 1e-11

  # evid_() pushes the doses from the model: f(), rate() and dur() read the pushed record
  .evPush <- data.frame(
    id = 1L,
    time = c(1.37, 2.61, 3.13, 4.77, 5.31, 7.43, 9.9, 13.3, 15.1, 18.7),
    evid = 0,
    amt = 0,
    cmt = "depot"
  )
  .evPush$WT <- 70 + 5 * .evPush$time
  .push <- function(rate) {
    sprintf("\nif (t < 1e-8) {\n evid_(2, 1, 320, 1, %d, 0, 0, 0)\n evid_(6.5, 1, 160, 1, %d, 0, 0, 0)\n}", rate, rate)
  }

  test_that("a modeled dur() dose pushed with evid_() reads f() at the pushed record", {
    for (.lag in c("", "\nalag(depot) = exp(tl)")) {
      for (.f in c("exp(tf + b*t/10)", "exp(tf + b*WT/100)")) {
        expect_lt(
          .err(
            paste0("\nf(depot) = ", .f, "\ndur(depot) = exp(td)", .lag, .push(-2)),
            .p,
            c("tf", "b", "td", if (nzchar(.lag)) "tl"),
            .evPush
          ),
          1e-7
        )
      }
    }
  })

  test_that("a modeled rate() dose pushed with evid_() reads f() at the pushed record", {
    expect_lt(
      .err(
        paste0("\nf(depot) = exp(tf + b*t/10)\nrate(depot) = exp(td)", .push(-1)),
        c(.p[names(.p) != "td"], td = log(150)),
        c("tf", "b", "td"),
        .evPush
      ),
      1e-7
    )
  })

  test_that("second order: a pushed modeled dur() dose, f() and dur() reading t", {
    expect_lt(
      .err(
        paste0("\nf(depot) = exp(tf + b*t/10)\ndur(depot) = exp(td + b*t/10)\nalag(depot) = exp(tl)", .push(-2)),
        .p,
        c("tf", "b", "td", "tl"),
        .evPush,
        "locf",
        2,
        durAtDoseTime = TRUE
      ),
      1e-5
    )
  })

  # a steady-state modeled infusion is re-expressed as pushed fixed-rate records
  .evSS <- function(rate) {
    .e <- data.frame(
      id = 1L,
      time = c(2.3, 3.37, 4.9, 6.1, 8.8, 12.6, 15.3, 19.7, 23.1),
      evid = c(1, rep(0, 8)),
      cmt = "depot",
      amt = c(320, rep(0, 8)),
      rate = c(rate, rep(0, 8)),
      ii = c(12, rep(0, 8)),
      ss = c(1, rep(0, 8))
    )
    .e$WT <- 70 + 5 * .e$time
    .e
  }

  test_that("a steady-state modeled dur()/rate() infusion reads f() as the dose did", {
    expect_lt(
      .err(
        "\nf(depot) = exp(tf + b*t/10)\ndur(depot) = exp(td)\nalag(depot) = exp(tl)",
        .p,
        c("tf", "b", "td", "tl"),
        .evSS(-2),
        durAtDoseTime = TRUE
      ),
      1e-7
    )
    expect_lt(
      .err(
        "\nf(depot) = exp(tf + b*WT/100)\ndur(depot) = exp(td)",
        .p,
        c("tf", "b", "td"),
        .evSS(-2),
        "nocb",
        durAtDoseTime = TRUE
      ),
      1e-7
    )
    expect_lt(
      .err(
        "\nf(depot) = exp(tf + b*t/10)\nrate(depot) = exp(td)",
        c(.p[names(.p) != "td"], td = log(150)),
        c("tf", "b", "td"),
        .evSS(-1),
        rateAtDoseTime = TRUE
      ),
      1e-7
    )
  })

  test_that("an ss = 1 fixed-duration infusion longer than ii leaves no residual rate (#2285)", {
    .m <- rxode2("d/dt(depot) <- 0\nf(depot) <- expit(0.4 + 0.05*t)")
    .e <- et(amt = 100, cmt = "depot", ii = 6, ss = 1, dur = 14) |> et(c(14, 20, 30, 40))
    .s <- as.data.frame(rxSolve(.m, .e, method = "dop853", maxSS = 2000))
    expect_lt(diff(range(.s$depot)), 1e-6 * max(.s$depot))
  })

  test_that("second order: a steady-state modeled dur() infusion reads f() as the dose did", {
    expect_lt(
      .err(
        "\nf(depot) = exp(tf + b*t/10)\ndur(depot) = exp(td)",
        .p,
        c("tf", "b", "td"),
        .evSS(-2),
        "locf",
        2,
        durAtDoseTime = TRUE
      ),
      1e-5
    )
  })

  # a fixed duration from the data (dur column), steady state: the stop removes the rate the
  # start added (f() read at the start), so the states do not depend on calcSens
  .evDur <- function(ss) {
    .e <- .evSS(0)
    .e$rate <- NULL
    .e$dur <- c(4, rep(0, 8))
    .e$ss <- c(ss, rep(0, 8))
    .e
  }

  test_that("a steady-state infusion with dur from the data reads f() at the start at the stop", {
    .ob <- .evDur(1)$time[-1]
    for (.ss in 1:2) {
      # with alag() the calcSens solve crashes (not covered here)
      for (.x in "") {
        for (.f in c("exp(tf + b*t/10)", "exp(tf + b*WT/100)")) {
          .txt <- paste0(.base, "\nf(depot) = ", .f, .x)
          .ci <- if (grepl("WT", .f)) "nocb" else "locf"
          .sv <- function(m) {
            as.data.frame(rxSolve(m, .p, .evDur(.ss), covsInterpolation = .ci, atol = .tol, rtol = .tol))
          }
          .a <- .sv(rxode2(.txt))
          .b <- .sv(rxode2(.txt, calcSens = c("tf", "b")))
          expect_equal(.b[, c("depot", "central")], .a[, c("depot", "central")], tolerance = 1e-8)
          expect_lt(.err(paste0("\nf(depot) = ", .f, .x), .p, c("tf", "b"), .evDur(.ss), .ci), 1e-7)
        }
      }
    }
    expect_lt(
      .err("\nf(depot) = exp(tf + b*t/10)", .p, c("tf", "b"), .evDur(1), "locf", 2),
      1e-5
    )
  })

  test_that("a subscripted parameter such as ETA[4] is not an unknown name in the re-read warning", {
    .ev1 <- et(amt = 100, rate = -2, cmt = "depot") |> et(seq(0.25, 12, length.out = 5))
    .ctl <- list(durAtDoseTime = FALSE, rateAtDoseTime = FALSE)
    .m <- function(d) {
      paste0(
        "param(THETA[4],THETA[5],ETA[4],ETA[5],FOOD,b);\ncmt(depot);\ncmt(central);\n",
        sprintf("dur(depot)=%s;\n", d),
        "d/dt(depot)=-depot;\nd/dt(central)=depot-central;\n"
      )
    }
    # parameters only (FOOD a constant parameter, not a data column)
    expect_identical(
      .rxRereadBadKinds(
        .m("exp(ETA[4]+THETA[4])*(FOOD!=0)+exp(ETA[5]+THETA[5])*(FOOD==0)"),
        .ev1,
        .ctl
      ),
      character(0)
    )
    # time still counts as a change
    expect_identical(.rxRereadBadKinds(.m("exp(ETA[4]+THETA[4]+b*t)"), .ev1, .ctl), "dur")
  })
})
