rxTest({
  # the solve re-reads a modeled dur()/rate() at each later data record
  # (durAtDoseTime = FALSE, rateAtDoseTime = FALSE); the adjoint reads it at the
  # dose, so it refuses a dur()/rate() that can change instead of returning the
  # gradient of another model
  .b <- "d/dt(depot)=-ka*depot\nd/dt(center)=ka*depot-(cl/v)*center\n"
  .p <- c(ka = 1.2, cl = 3.5, v = 25, D1 = 1.5, D2 = 2.5, R1 = 60)
  .evDur <- et(et(amt = 100, cmt = "depot", rate = -2), c(1, 2.2, 5, 7))
  .evRate <- et(et(amt = 100, cmt = "depot", rate = -1), c(1, 2.2, 5, 7))

  .adj <- function(.m, .cs, .ev, .meth = "rk4s", ...) {
    as.data.frame(rxSolve(
      rxode2(.rxAdjointExpand(.m, .cs)$text),
      .ev,
      params = .p,
      method = .meth,
      cores = 1,
      atol = 1e-10,
      rtol = 1e-10,
      ...
    ))
  }

  # central Richardson difference of the forward solve
  .rich <- function(.m, .ev, .pn, ...) {
    .mf <- rxode2(.m)
    .f <- function(.h) {
      .a <- .p
      .b2 <- .p
      .a[.pn] <- .a[.pn] + .h
      .b2[.pn] <- .b2[.pn] - .h
      .c <- function(.q) as.data.frame(rxSolve(.mf, .ev, params = .q, atol = 1e-13, rtol = 1e-13, ...))$center
      (.c(.a) - .c(.b2)) / (2 * .h)
    }
    (4 * .f(5e-4) - .f(1e-3)) / 3
  }

  test_that("adjoint refuses a modeled dur()/rate() that changes while the solve re-reads it", {
    skip_on_cran()
    .md <- paste0(.b, "dur(depot)=D1*(newind <= 1) + D2*(newind > 1)")
    for (.meth in c("rk4s", "dop853s", "liblsodaadj")) {
      expect_error(
        .adj(.md, c("ka", "cl", "D1", "D2"), .evDur, .meth),
        "modeled dur\\(\\) that can change during an infusion"
      )
    }
    # time, a covariate column, or a statement reading them
    expect_error(.adj(paste0(.b, "dur(depot)=D1+0.1*t"), c("ka", "D1"), .evDur), "durAtDoseTime")
    expect_error(.adj(paste0(.b, "x=D1+t\ndur(depot)=x"), c("ka", "D1"), .evDur), "durAtDoseTime")
    expect_error(.adj(paste0(.b, "rate(depot)=R1+t"), c("ka", "R1"), .evRate), "modeled rate\\(\\) that can change")
    # the forward solve is not touched
    expect_error(rxSolve(rxode2(.md), .evDur, params = .p), NA)
  })

  test_that("adjoint still solves with durAtDoseTime/rateAtDoseTime = TRUE, and matches the forward solve", {
    skip_on_cran()
    .md <- paste0(.b, "dur(depot)=D1*(t >= 0)")
    .s <- .adj(.md, c("ka", "cl", "D1"), .evDur, durAtDoseTime = TRUE)
    for (.pn in c("ka", "cl", "D1")) {
      expect_equal(
        .s[[sprintf("rx__sens_center_BY_%s__", .pn)]],
        .rich(.md, .evDur, .pn, durAtDoseTime = TRUE),
        tolerance = 1e-6,
        label = .pn
      )
    }
    .mr <- paste0(.b, "rate(depot)=R1+t")
    expect_error(.adj(.mr, c("ka", "R1"), .evRate, rateAtDoseTime = TRUE), NA)
  })

  test_that("a parameter-only modeled dur()/rate() is not refused and follows the forward solve", {
    skip_on_cran()
    .md <- paste0(.b, "x=D1*2\ndur(depot)=x")
    .s <- .adj(.md, c("ka", "cl", "D1"), .evDur)
    expect_identical(.s, .adj(.md, c("ka", "cl", "D1"), .evDur, durAtDoseTime = TRUE))
    for (.pn in c("ka", "cl", "D1")) {
      expect_equal(
        .s[[sprintf("rx__sens_center_BY_%s__", .pn)]],
        .rich(.md, .evDur, .pn),
        tolerance = 1e-6,
        label = .pn
      )
    }
    .mr <- paste0(.b, "rate(depot)=R1")
    expect_error(.adj(.mr, c("ka", "R1"), .evRate), NA)
    # data with no modeled infusion: nothing to re-read
    expect_error(
      .adj(
        paste0(.b, "dur(depot)=D1*(newind <= 1) + D2*(newind > 1)"),
        c("ka", "D1"),
        et(et(amt = 100, cmt = "depot", rate = 50), c(1, 3, 5))
      ),
      NA
    )
  })

  test_that("a data column with one value per subject is not refused, a time-varying one is", {
    skip_on_cran()
    .md <- paste0(.b, "dur(depot)=D1*WT")
    .d <- as.data.frame(.evDur)
    .d$WT <- 1
    expect_error(.adj(.md, c("ka", "D1"), .d), NA)
    .d$WT <- 1 + 0.1 * seq_len(nrow(.d))
    expect_error(.adj(.md, c("ka", "D1"), .d), "modeled dur\\(\\) that can change")
  })

  test_that("the reread check sees time functions, overridden defaults, case and addl repeats", {
    skip_on_cran()
    .msg <- "modeled dur\\(\\) that can change"
    # a zero-argument time function reads the clock
    expect_error(
      .adj(paste0(.b, "rate(depot)=R1*(1+tad0())"), c("ka", "R1"), .evRate),
      "modeled rate\\(\\) that can change"
    )
    # a time-varying data column overrides a numeric model default
    .d <- as.data.frame(.evDur)
    .d$WT <- 1 + 0.1 * seq_len(nrow(.d))
    expect_error(.adj(paste0(.b, "WT=1\ndur(depot)=D1*WT"), c("ka", "D1"), .d), .msg)
    # a missing value is filled from its neighbors, so it is not a change
    .d$WT <- 1
    .d$WT[nrow(.d)] <- NA
    expect_error(.adj(paste0(.b, "dur(depot)=D1*WT"), c("ka", "D1"), .d), NA)
    # upper-case event columns
    .d <- as.data.frame(.evDur)
    names(.d) <- toupper(names(.d))
    expect_error(.adj(paste0(.b, "dur(depot)=D1+0.1*t"), c("ka", "D1"), .d), .msg)
    # the addl repeats of a steady-state dose are plain doses that are re-read
    .ss <- et(amt = 100, cmt = "depot", rate = -2, ss = 1, ii = 12, addl = 1) |>
      et(c(13, 14, 16))
    expect_error(.adj(paste0(.b, "dur(depot)=D1+0.1*t"), c("ka", "D1"), .ss), .msg)
    # a covariate an imported event table hides is still read
    .d <- as.data.frame(.evDur)
    .d$WT <- 1 + 0.1 * seq_len(nrow(.d))
    expect_error(.adj(paste0(.b, "dur(depot)=D1*WT"), c("ka", "D1"), et(.d)), .msg)
  })
})
