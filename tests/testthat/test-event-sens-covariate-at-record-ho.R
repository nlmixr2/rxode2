rxTest({
  # Higher-order forward event sensitivities of f() read the covariates as f()
  # does; the first-order checks are in test-event-sens-covariate-at-record.R.
  .tol <- 1e-13

  # second and third order against central differences of the order below: f() reads
  # the covariates at the arrival (dF, d2F and d3F, read as f() reads) while the rows
  # of a lag that reads a covariate keep the dose record's (d3F read as alag() reads)
  .base2 <- "d/dt(depot) = -exp(tka)*depot
d/dt(central) = exp(tka)*depot - exp(tcl-tv)*central"
  .ho <- function(extra, cs, p, ci = "locf") {
    .ev <- as.data.frame(
      et(amt = 320, cmt = "depot") |>
        et(time = 6, amt = 160, cmt = "depot") |>
        et(c(1, 2, 2.5, 4, 6.5, 8, 12))
    )
    .ev$WT <- 70 + 5 * .ev$time
    .ev$id <- 1L
    .ob <- .ev$time[.ev$evid == 0]
    .txt <- paste0(.base2, extra)
    .m1 <- rxode2(.txt, calcSens = cs)
    .m2 <- rxode2(.txt, calcSens = cs, calcSens2 = cs)
    .m3 <- rxode2(.txt, calcSens = cs, calcSens2 = cs, calcSens3 = cs)
    .sl <- function(m, pp) {
      .s <- as.data.frame(rxSolve(
        m,
        pp,
        .ev,
        covsInterpolation = ci,
        atol = .tol,
        rtol = .tol,
        atolSens = .tol,
        rtolSens = .tol
      ))
      .s[.s$time %in% .ob, ]
    }
    .nm <- function(...) {
      .a <- c(...)
      paste0("rx__sens_", .a[1], "_BY_", paste(.a[-1], collapse = "_BY_"), "__")
    }
    .fd <- function(m, col, q) {
      .d <- function(h) {
        .a <- p
        .b <- p
        .a[q] <- .a[q] + h
        .b[q] <- .b[q] - h
        (.sl(m, .a)[[col]] - .sl(m, .b)[[col]]) / (2 * h)
      }
      (4 * .d(5e-4) - .d(1e-3)) / 3
    }
    .s2 <- .sl(.m2, p)
    .s3 <- .sl(.m3, p)
    .n2 <- 0L
    .n3 <- 0L
    for (.st in c("depot", "central")) {
      for (.p in cs) {
        for (.q in cs) {
          .col <- .nm(.st, .p, .q)
          if (!.col %in% names(.s2)) {
            next
          }
          .n2 <- .n2 + 1L
          .r <- .fd(.m1, .nm(.st, .p), .q)
          expect_lt(max(abs(.s2[[.col]] - .r)) / max(abs(.r), 1e-8), 1e-6, label = .col)
        }
      }
    }
    for (.p in cs) {
      for (.q in cs) {
        for (.r3 in cs) {
          .col <- .nm("central", .p, .q, .r3)
          if (!.col %in% names(.s3)) {
            next
          }
          .n3 <- .n3 + 1L
          .r <- .fd(.m2, .nm("central", .p, .q), .r3)
          expect_lt(max(abs(.s3[[.col]] - .r)) / max(abs(.r), 1e-8), 1e-6, label = .col)
        }
      }
    }
    # the column names matched: a mismatch would compare nothing
    expect_gt(.n2, 0L)
    expect_gt(.n3, 0L)
  }
  .p2 <- c(tka = log(1.2), tcl = log(3), tv = log(30), tf = 0.1, b = 1, tl = log(3), tw = 0.5)

  test_that("second and third order: f() reading a changing covariate with a lag", {
    for (.ci in c("locf", "nocb")) {
      .ho("\nf(depot) = exp(tf + b*WT/100)\nalag(depot) = exp(tl)", c("tka", "tf", "b", "tl"), .p2, .ci)
    }
  })

  test_that("second and third order: a lag reading a changing covariate stays right", {
    for (.ci in c("locf", "nocb")) {
      .ho("\nalag(depot) = exp(tl + tw*WT/100)", c("tka", "tl", "tw"), .p2, .ci)
      .ho("\nf(depot) = exp(tf)\nalag(depot) = exp(tl + tw*WT/100)", c("tka", "tf", "tl", "tw"), .p2, .ci)
    }
  })

  test_that("third order: the rate() rows of d3F keep the dose record's covariates with a modeled f()", {
    # f(depot) = exp(tf) at tf = 0 is the model without f(): the rate() columns must agree
    .b3 <- "d/dt(depot) = -exp(tka)*depot
d/dt(central) = exp(tka)*depot - exp(tcl-tv)*central
alag(depot) = exp(tl)
rate(depot) = exp(tr + c*WT/100)"
    .ev3 <- as.data.frame(
      et(amt = 320, cmt = "depot", rate = -1) |>
        et(time = 6, amt = 160, cmt = "depot", rate = -1) |>
        et(c(1, 2, 2.5, 4, 6.5, 8, 12))
    )
    .ev3$WT <- 70 + 5 * .ev3$time
    .ev3$id <- 1L
    .pp <- c(tka = log(1.2), tcl = log(3), tv = log(30), tf = 0, tl = log(3), tr = log(100), c = 0.5)
    .cs <- c("tl", "tr", "c")
    .sv <- function(txt, cs) {
      .m <- rxode2(txt, calcSens = cs, calcSens2 = cs, calcSens3 = cs)
      as.data.frame(rxSolve(.m, .pp, .ev3, atol = 1e-12, rtol = 1e-12, atolSens = 1e-12, rtolSens = 1e-12))
    }
    .s0 <- .sv(.b3, .cs)
    .s1 <- .sv(paste0(.b3, "\nf(depot) = exp(tf)"), c(.cs, "tf"))
    .cols <- grep("^rx__sens_.*_BY_.*_BY_.*_BY_", names(.s0), value = TRUE)
    expect_true(length(.cols) > 0)
    for (.col in .cols) {
      expect_equal(.s1[[.col]], .s0[[.col]], tolerance = 1e-8, label = .col)
    }
  })
})
