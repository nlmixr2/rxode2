rxTest({
  # hand-encoded classic infusions of one rate around an evid=3 reset: a start
  # the reset ends gives its stop to a later start, unless a stop would then
  # have no start (rxode2#2820)
  .m <- suppressMessages(rxode2({
    d/dt(central) <- -0.1 * central
  }))
  .row <- function(time, amt, evid) data.frame(id = 1, time = time, amt = amt, evid = evid)
  .start <- function(time) .row(time, 20, 10101)
  .stop <- function(time) .row(time, -20, 10101)
  .reset <- function(time) .row(time, 0, 3)
  # c(start time, stop time) of each start, NA for one without a stop
  .pairs <- function(...) {
    .d <- rbind(..., .row(200, 0, 0))
    .e <- suppressWarnings(etTrans(.d, .m, keepDosingOnly = TRUE))
    .p <- matrix(as.integer(attr(.e, "rxInfPair")), nrow = 2)
    .t <- .e$TIME
    lapply(seq_len(ncol(.p)), function(i) c(.t[.p[1, i]], if (.p[2, i] == 0) NA else .t[.p[2, i]]))
  }
  .solve <- function(...) {
    .o <- .row(seq(0.5, 90, by = 0.5), 0, 0)
    suppressWarnings(rxSolve(.m, rbind(..., .o), returnType = "data.frame"))$central
  }
  test_that("a start left open by a reset does not take a later start's stop", {
    # a reset that does not restart time
    expect_equal(.pairs(.start(5), .reset(8), .start(10), .stop(40)), list(c(5, NA), c(10, 40)))
    expect_equal(
      .solve(.start(5), .reset(8), .start(10), .stop(40)),
      .solve(.start(5), .stop(8), .reset(8), .start(10), .stop(40)),
      tolerance = 1e-5
    )
    # two left open, and a second reset
    expect_equal(
      .pairs(.start(2), .start(5), .reset(8), .start(10), .stop(12), .start(14), .reset(16), .start(20), .stop(30)),
      list(c(2, NA), c(5, NA), c(10, 12), c(14, NA), c(20, 30))
    )
  })
  test_that("a reset that restarts time ends the starts before it too", {
    .occ2 <- rbind(
      .start(10),
      .start(34),
      .stop(40),
      .start(58),
      .stop(64),
      .stop(88),
      .row(seq(0.5, 90, by = 0.5), 0, 0)
    )
    .occ2 <- .occ2[order(.occ2$time), ]
    .sorted <- function(d) rxSolve(.m, rbind(d, .row(50, 0, 0), .reset(0), .occ2), returnType = "data.frame")$central
    .got <- .sorted(.start(20))
    expect_true(all(is.finite(.got)))
    expect_equal(.got, .sorted(rbind(.start(20), .stop(50))), tolerance = 1e-5)
  })
  test_that("a stop after the reset keeps its start when no other is open", {
    .d <- list(.start(5), .reset(8), .start(10), .stop(12), .stop(20))
    expect_equal(do.call(.pairs, .d), list(c(5, 12), c(10, 20)))
    .got <- do.call(.solve, .d)
    expect_true(all(.got >= 0))
    expect_equal(.got, .solve(.start(5), .stop(8), .reset(8), .start(10), .stop(20)), tolerance = 1e-5)
    # of two left open only one has a stop
    expect_equal(
      .pairs(.start(2), .start(5), .reset(8), .start(10), .stop(12), .stop(20)),
      list(c(2, NA), c(5, 12), c(10, 20))
    )
  })
})
