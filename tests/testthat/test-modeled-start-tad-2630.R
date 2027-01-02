rxTest({
  # A lagged modeled rate()/dur() read at its start sees its own dose in the
  # history at its data time, so tad0() is 0 there as without a lag (#2630)

  test_that("a lagged modeled start reads tad0() as the unlagged one does", {
    for (.c in .mstLines) {
      .r <- as.numeric(.c[2])
      for (.sens in c(FALSE, TRUE)) {
        .mk <- function(lag) {
          if (.sens) {
            rxode2(.mstTxt(.c[1], lag), calcSens = names(.mstP0))
          } else {
            rxode2(.mstTxt(.c[1], lag))
          }
        }
        .a <- .mstSolve(.mk(0), .mstEv(.r))
        .b <- .mstSolve(.mk(0.3), .mstEv(.r, 0.3))
        expect_false(anyNA(.b$central), label = .c[1])
        for (.n in setdiff(names(.a), c("time", "ka"))) {
          expect_equal(.b[[.n]], .a[[.n]], tolerance = 1e-6, label = paste(.c[1], .sens, .n))
        }
      }
    }
  })

  # central of `line` (alag() `lag`) given `evM`, against the same model
  # without `line` given `evR`
  .vsData <- function(line, lag, evM, evR, ...) {
    .l <- paste0("alag(depot) <- ", lag, "\n")
    .a <- .mstSolve(rxode2(.mstFixed(paste0(.l, line, "\n"))), evM, c(), durAtDoseTime = TRUE, ...)
    .r <- .mstSolve(rxode2(.mstFixed(.l)), evR, c(), durAtDoseTime = TRUE, ...)
    expect_equal(.a$central, .r$central, tolerance = 1e-8, label = paste(line, lag))
  }

  test_that("a dose into another compartment inside the lag window leaves the start's own tad0() at 0", {
    .ev <- function(...) {
      et(time = 0, amt = 100, cmt = "depot", ...) |>
        et(time = 0.1, amt = 10, cmt = "central") |>
        et(seq(0.05, 12, 0.05))
    }
    for (.line in c("dur(depot) <- 1 + tad0()", "dur(depot) <- 1 + tafd0(depot)", "dur(depot) <- 1 + tad0(depot)")) {
      .vsData(.line, 0.3, .ev(rate = -2), .ev(dur = 1))
    }
  })

  test_that("a lagged first dose reads tafd0() as 0 at its start", {
    .ev <- function(...) et(time = 1, amt = 100, cmt = "depot", ...) |> et(seq(0.05, 12, 0.05))
    .vsData("dur(depot) <- 1 + tafd0()", 0.3, .ev(rate = -2), .ev(dur = 1))
  })

  test_that("a lagged start whose lag rounds still reads tad0() as exactly 0", {
    .obs <- seq(1.25, 12, 0.05)
    .vsData(
      "dur(depot) <- 2*tad0()/12",
      0.9,
      et(time = 0.3, amt = 100, rate = -2, cmt = "depot") |> et(.obs),
      et(time = 0.3, amt = 100, cmt = "depot") |> et(.obs)
    )
  })

  test_that("the history is restored after the start reads, for either lag sign", {
    # the right-hand side reads tad0()/tafd0() after the start
    .ode <- paste0(
      "ka <- 0.8\nd/dt(depot) <- -ka * depot\n",
      "d/dt(central) <- ka * depot - central / 10 + 0.01*tad0() + 0.001*tafd0() +",
      " 0.01*tad0(depot) + 0.001*tafd0(depot)\n"
    )
    .ev <- function(...) {
      et(time = 1, amt = 100, cmt = "depot", addl = 2, ii = 12, ...) |> et(seq(0.05, 40, 0.05))
    }
    for (.lag in c("0.3", "-0.3")) {
      .l <- paste0("alag(depot) <- ", .lag, "\n")
      for (.dar in c(FALSE, TRUE)) {
        .a <- .mstSolve(
          rxode2(paste0(.l, "dur(depot) <- 1 + 0.1*tad0()\n", .ode)),
          .ev(rate = -2),
          c(),
          durAtDoseTime = TRUE,
          doseAtRecord = .dar
        )
        .r <- .mstSolve(rxode2(paste0(.l, .ode)), .ev(dur = 1), c(), durAtDoseTime = TRUE, doseAtRecord = .dar)
        expect_equal(.a$central, .r$central, tolerance = 1e-8, label = paste(.lag, .dar))
      }
    }
  })

  test_that("a lag longer than ii: each start reads its own dose's tad0() as 0", {
    .ev <- function(...) {
      et(time = 0, amt = 100, cmt = "depot", ii = 12, addl = 2, ...) |> et(seq(0.05, 60, 0.05))
    }
    .vsData("dur(depot) <- 1 + tad0()", 15, .ev(rate = -2), .ev(dur = 1))
  })

  test_that("a lagged modeled start after a reset reads tad0() as 0", {
    .ev <- function(...) {
      et(time = 0, amt = 100, cmt = "depot") |>
        et(time = 5, evid = 3) |>
        et(time = 6, amt = 100, cmt = "depot", ii = 12, addl = 1, ...) |>
        et(seq(0.05, 30, 0.05))
    }
    .vsData("dur(depot) <- 1 + tad0()", 0.3, .ev(rate = -2), .ev(dur = 1))
  })
})
