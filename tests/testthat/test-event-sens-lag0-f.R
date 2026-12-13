rxTest({
  # Forward sensitivities of a dose into a compartment with alag() exactly 0 and an f()
  # that reads t or a linearly interpolated covariate (rxode2#2356): the arrival sits
  # on the dose record, a kink, and the lag column is the one-sided (right) derivative.
  .mod <- .esSsLagFMod
  .fs <- .esSsLagFFs
  .p <- .esSsLagFP
  .ev <- .esSsLagFEv
  .sv <- .esSsLagFSv
  test_that("a lag of 0: the lag column carries f()'s time slope from the right (rxode2#2356)", {
    # the arrival sits on the dose record, a kink: the lag moves it into the interval
    # after the record, so the reference is a one-sided (right) Richardson difference
    .m <- list(t = .mod(.fs[["t"]], 0), cov = .mod(.fs[["cov"]], 0))
    .m1 <- list(t = .mod(.fs[["t"]], 1), cov = .mod(.fs[["cov"]], 1))
    .q <- .p
    .q["lg"] <- 0
    # ss = 0: a bolus and a data-duration infusion outside steady state
    .cs <- list(c(0, 0), c(0, 2), c(1, 2), c(1, 8), c(2, 2), c(2, 8))
    for (.f in names(.fs)) {
      for (.c in .cs) {
        .ss <- .c[1]
        .dur <- .c[2]
        .e <- .ev(.ss, 6, .dur)
        .c0 <- .sv(.m[[.f]], .e, .q)$central
        .d <- function(h) {
          .a <- .q
          .a["lg"] <- h
          (.sv(.m[[.f]], .e, .a)$central - .c0) / h
        }
        .r <- 2 * .d(5e-5) - .d(1e-4)
        .s <- .sv(.m1[[.f]], .e, .q)$rx__sens_central_BY_lg__
        expect_lt(max(abs(.s - .r)) / max(abs(.r)), 1e-6, label = paste(.f, "ss", .ss, "dur", .dur))
      }
    }
  })
  test_that("a lag of 0: second order is refused as for a nonzero lag", {
    .q <- .p
    .q["lg"] <- 0
    for (.f in .fs) {
      .m2 <- .mod(.f, 2)
      for (.ss in 1:2) {
        .o <- character()
        .w <- capture_warnings(
          .o <- capture.output(
            expect_error(.sv(.m2, .ev(.ss, 6, 2), .q), "could not solve")
          )
        )
        expect_true(any(grepl("steady-state infusion with a duration from the data", c(.w, .o), fixed = TRUE)))
      }
    }
  })
})
