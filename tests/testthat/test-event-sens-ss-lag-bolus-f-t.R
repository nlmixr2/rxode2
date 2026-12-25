rxTest({
  # Forward sensitivities of a lagged steady-state bolus whose f() reads t (rxode2#2358):
  # the cycles read f() at the ss record's time, so only the dose after the lag moves
  # f() with the lag; the lag column matches a Richardson difference of the solve.
  .mod <- .esSsLagFMod
  .p <- .esSsLagFP
  .ev <- .esSsLagFEv
  .sv <- .esSsLagFSv
  .f <- .esSsLagFFs[["t"]]
  # one-sided (right) Richardson difference in lg of column `col` of model m
  .rich <- function(m, e, q, col) {
    .c0 <- .sv(m, e, q)[[col]]
    .d <- function(h) {
      .a <- q
      .a["lg"] <- q[["lg"]] + h
      (.sv(m, e, .a)[[col]] - .c0) / h
    }
    2 * .d(5e-5) - .d(1e-4)
  }
  test_that("a lagged steady-state bolus whose f() reads t: the lag column (rxode2#2358)", {
    .m0 <- .mod(.f, 0)
    .m1 <- .mod(.f, 1)
    for (.ss in 1:2) {
      .e <- .ev(.ss, 6, 0)
      for (.lg in c(0, 0.7, 8)) {
        .q <- .p
        .q["lg"] <- .lg
        .r <- .rich(.m0, .e, .q, "central")
        .s <- .sv(.m1, .e, .q)$rx__sens_central_BY_lg__
        expect_lt(max(abs(.s - .r)) / max(abs(.r)), 1e-6, label = paste("ss", .ss, "lg", .lg))
      }
    }
  })
  test_that("a lagged steady-state bolus whose f() reads t: the second-order lag column (rxode2#2358)", {
    .m1 <- .mod(.f, 1)
    .m2 <- .mod(.f, 2)
    for (.ss in 1:2) {
      .e <- .ev(.ss, 6, 0)
      .r <- .rich(.m1, .e, .p, "rx__sens_central_BY_lg__")
      .s <- .sv(.m2, .e, .p)$rx__sens_central_BY_lg_BY_lg__
      expect_lt(max(abs(.s - .r)) / max(abs(.r)), 1e-6, label = paste("ss", .ss))
    }
  })
  test_that("a lagged steady-state data-duration infusion keeps f()'s lag term at third order (rxode2#2358)", {
    # its cycles read f() at the lagged start (ssFLag), also at a lag of 0 or of the duration
    .m2 <- .mod(.f, 2)
    .m3 <- .mod(.f, 3)
    .e <- .ev(1, 6, 2)
    for (.lg in c(0, 2)) {
      .q <- .p
      .q["lg"] <- .lg
      .s <- .sv(.m3, .e, .q)
      for (.pr in c("lg", "tf")) {
        .r <- .rich(.m2, .e, .q, paste0("rx__sens_central_BY_", .pr, "_BY_lg__"))
        .c <- .s[[paste0("rx__sens_central_BY_", .pr, "_BY_lg_BY_lg__")]]
        expect_lt(max(abs(.c - .r)) / max(abs(.r)), 1e-6, label = paste("lg", .lg, .pr))
      }
    }
  })
})
