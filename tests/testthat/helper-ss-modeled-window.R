# A steady-state modeled infusion against the same regimen given as repeated
# doses (test-ss-modeled-window-*.R, #2638)
.ssWinT0 <- 721
.ssWinIi <- 24

.ssWinMod <- function(window, lag = NULL, ...) {
  rxode2(
    paste0(
      "ka <- 0.8\n",
      window,
      "\n",
      if (!is.null(lag)) paste0("alag(depot) <- ", lag, "\n"),
      "d/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
    ),
    ...
  )
}

.ssWinSolve <- function(m, ev, ...) {
  .args <- utils::modifyList(
    list(
      rateAtDoseTime = TRUE,
      durAtDoseTime = TRUE,
      atol = 1e-10,
      rtol = 1e-10,
      ssAtol = 1e-10,
      ssRtol = 1e-10,
      maxSS = 5000L
    ),
    list(...)
  )
  as.data.frame(do.call(rxSolve, c(list(m, et(ev, .ssWinT0 + c(0, 1, 5, 12, 23, 30, 47, 240))), .args)))
}

.ssWinDose <- function(rate = -1, ss = 1) {
  et(time = .ssWinT0, amt = 100, rate = rate, cmt = "depot", ss = ss, ii = .ssWinIi)
}

.ssWinRepeated <- function(rate = -1, n = 80) {
  et(time = .ssWinT0 - n * .ssWinIi, amt = 100, rate = rate, cmt = "depot", addl = n, ii = .ssWinIi)
}

.ssWinExpect <- function(m, label, rate = -1, ss = 1, n = 80, ...) {
  .s <- .ssWinSolve(m, .ssWinDose(rate, ss), ...)
  .p <- .ssWinSolve(m, .ssWinRepeated(rate, n), ...)
  for (.c in setdiff(names(.s), "time")) {
    expect_equal(.s[[.c]], .p[[.c]], tolerance = 1e-6, label = paste(label, .c))
  }
}
