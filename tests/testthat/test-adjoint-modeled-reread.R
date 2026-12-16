rxTest({
  # the solve re-reads a modeled dur()/rate() at each later data record
  # (durAtDoseTime = FALSE, rateAtDoseTime = FALSE); the rk4s-family adjoint
  # differentiates each re-read (rxode2#2085), the other adjoint drivers refuse
  # a dur()/rate() that can change instead of returning the gradient of another
  # model
  .b <- "d/dt(depot)=-ka*depot\nd/dt(center)=ka*depot-(cl/v)*center\n"
  .p <- c(ka = 1.2, cl = 3.5, v = 25, D1 = 1.5, D2 = 2.5, R1 = 60, b = 0.2, fd = 0.8, lg = 0.3)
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

  # the adjoint gradient of center matches the forward solve's differences
  .expectRich <- function(.m, .cs, .ev, .meth = c("rk4s", "dop853s"), ...) {
    for (.me in .meth) {
      .s <- .adj(.m, .cs, .ev, .me, ...)
      for (.pn in .cs) {
        expect_equal(
          .s[[sprintf("rx__sens_center_BY_%s__", .pn)]],
          .rich(.m, .ev, .pn, ...),
          tolerance = 1e-6,
          label = paste(.me, .pn)
        )
      }
    }
  }

  test_that("the rk4s-family adjoint differentiates a re-read modeled dur()", {
    skip_on_cran()
    .md <- paste0(.b, "dur(depot)=D1*(newind <= 1) + D2*(newind > 1)")
    .expectRich(.md, c("ka", "cl", "D1", "D2"), .evDur)
    # a duration that moves with time, read at an observation inside the infusion
    .ev <- et(et(amt = 100, cmt = "depot", rate = -2), c(0.5, 1, 1.5, 2, 5, 7))
    .mt <- paste0(.b, "dur(depot)=D1*exp(-b*t)")
    .expectRich(.mt, c("ka", "cl", "D1", "b"), .ev)
    # with a modeled bioavailability
    .expectRich(paste0(.mt, "\nf(depot)=fd"), c("ka", "D1", "b", "fd"), .ev)
    # a new duration that ends the infusion before the record stops it there
    .expectRich(paste0(.b, "dur(depot)=D1*exp(-3*b*t)"), c("ka", "D1", "b"), .ev, "dop853s")
    # read from the next data record (nonmem = TRUE)
    .expectRich(.mt, c("ka", "D1", "b"), .ev, "dop853s", nonmem = TRUE, durAtDoseTime = FALSE)
    # two infusions
    .ev2 <- et(amt = 100, cmt = "depot", rate = -2) |>
      et(time = 1, amt = 50, cmt = "depot", rate = -2) |>
      et(c(0.5, 1.5, 2, 4.5, 7))
    .expectRich(.mt, c("ka", "D1", "b"), .ev2, "dop853s")
  })

  test_that("a re-read that keeps the value but not its derivative is differentiated", {
    skip_on_cran()
    .ev <- et(et(amt = 100, cmt = "depot", rate = -2), c(0.5, 1, 1.5, 2, 5, 7))
    # b = 0.2: the duration is D1 at every record, its b derivative is not 0 after the dose
    .expectRich(paste0(.b, "dur(depot)=(D1-0.1)*exp(-(b-0.2)*t)"), c("ka", "D1", "b"), .ev)
    # D2 = 2.5: the duration read later equals the dose's but moves with D2
    .expectRich(paste0(.b, "dur(depot)=D1*(newind <= 1) + (D1 + D2 - 2.5)*(newind > 1)"), c("ka", "D1", "D2"), .evDur)
    .ev <- et(et(amt = 100, cmt = "depot", rate = -1), c(0.5, 1, 1.5, 2, 5, 7))
    .expectRich(paste0(.b, "rate(depot)=R1*exp(-(b-0.2)*t)"), c("ka", "R1", "b"), .ev)
    # a lagged window is not differentiated through its re-reads: refused, as the derivative read there differs
    .ml <- paste0(.b, "alag(depot)=lg\ndur(depot)=(D1-0.1)*exp(-(b-0.2)*t)")
    expect_error(suppressWarnings(.adj(.ml, c("ka", "b", "lg"), .evDur, "dop853s")))
    # a parameter-only one reads the same derivative and still solves
    .ml <- paste0(.b, "alag(depot)=lg\ndur(depot)=D1")
    expect_error(.adj(.ml, c("ka", "D1", "lg"), .evDur, "dop853s"), NA)
  })

  test_that("the rk4s-family adjoint differentiates a re-read modeled rate()", {
    skip_on_cran()
    .ev <- et(et(amt = 100, cmt = "depot", rate = -1), c(0.5, 1, 1.5, 2, 5, 7))
    .mr <- paste0(.b, "rate(depot)=R1*exp(-b*t)")
    .expectRich(.mr, c("ka", "cl", "R1", "b"), .ev)
    .expectRich(paste0(.mr, "\nf(depot)=fd"), c("ka", "R1", "b", "fd"), .ev, "dop853s")
  })

  test_that("the rk4s-family adjoint differentiates a dur() read from a time-varying covariate", {
    skip_on_cran()
    .m <- "d/dt(center)=-(cl/v)*center\ndur(center)=D1*(1+0.2*WT)"
    .d <- data.frame(
      id = 1,
      time = c(0, 0.5, 1, 1.5, 2, 5),
      amt = c(100, 0, 0, 0, 0, 0),
      rate = c(-2, 0, 0, 0, 0, 0),
      evid = c(1, 0, 0, 0, 0, 0),
      cmt = 1,
      WT = c(1, 2, 3, 1, 1, 1)
    )
    .expectRich(.m, c("cl", "D1"), .d, "dop853s")
  })

  test_that("adjoint refuses a re-read modeled dur()/rate() it does not differentiate", {
    skip_on_cran()
    .md <- paste0(.b, "dur(depot)=D1*(newind <= 1) + D2*(newind > 1)")
    expect_error(
      .adj(.md, c("ka", "cl", "D1", "D2"), .evDur, "liblsodaadj"),
      "modeled dur\\(\\) that can change during an infusion"
    )
    expect_error(
      .adj(paste0(.b, "rate(depot)=R1+t"), c("ka", "R1"), .evRate, "liblsodaadj"),
      "modeled rate\\(\\) that can change"
    )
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
    expect_equal(.s, .adj(.md, c("ka", "cl", "D1"), .evDur, durAtDoseTime = TRUE), tolerance = 1e-10)
    for (.pn in c("ka", "cl", "D1")) {
      expect_equal(
        .s[[sprintf("rx__sens_center_BY_%s__", .pn)]],
        .rich(.md, .evDur, .pn),
        tolerance = 1e-6,
        label = .pn
      )
    }
    .mr <- paste0(.b, "rate(depot)=R1")
    expect_error(.adj(.mr, c("ka", "R1"), .evRate, "liblsodaadj"), NA)
    # data with no modeled infusion: nothing to re-read
    expect_error(
      .adj(
        paste0(.b, "dur(depot)=D1*(newind <= 1) + D2*(newind > 1)"),
        c("ka", "D1"),
        et(et(amt = 100, cmt = "depot", rate = 50), c(1, 3, 5)),
        "liblsodaadj"
      ),
      NA
    )
  })

  test_that("a data column with one value per subject is not refused, a time-varying one is", {
    skip_on_cran()
    .md <- paste0(.b, "dur(depot)=D1*WT")
    .d <- as.data.frame(.evDur)
    .d$WT <- 1
    expect_error(.adj(.md, c("ka", "D1"), .d, "liblsodaadj"), NA)
    .d$WT <- 1 + 0.1 * seq_len(nrow(.d))
    expect_error(.adj(.md, c("ka", "D1"), .d, "liblsodaadj"), "modeled dur\\(\\) that can change")
  })

  test_that("the reread check sees time functions, overridden defaults, case and addl repeats", {
    skip_on_cran()
    .ctl <- list(durAtDoseTime = FALSE, rateAtDoseTime = FALSE)
    .bad <- function(.m, .ev) .rxRereadBadKinds(rxode2(.m), .ev, .ctl)
    # a zero-argument time function reads the clock
    expect_identical(.bad(paste0(.b, "rate(depot)=R1*(1+tad0())"), .evRate), "rate")
    # a time-varying data column overrides a numeric model default
    .d <- as.data.frame(.evDur)
    .d$WT <- 1 + 0.1 * seq_len(nrow(.d))
    expect_identical(.bad(paste0(.b, "WT=1\ndur(depot)=D1*WT"), .d), "dur")
    # a missing value is filled from its neighbors, so it is not a change
    .d$WT <- 1
    .d$WT[nrow(.d)] <- NA
    expect_identical(.bad(paste0(.b, "dur(depot)=D1*WT"), .d), character(0))
    # upper-case event columns
    .d <- as.data.frame(.evDur)
    names(.d) <- toupper(names(.d))
    expect_identical(.bad(paste0(.b, "dur(depot)=D1+0.1*t"), .d), "dur")
    # the addl repeats of a steady-state dose are plain doses that are re-read
    .ss <- et(amt = 100, cmt = "depot", rate = -2, ss = 1, ii = 12, addl = 1) |>
      et(c(13, 14, 16))
    expect_identical(.bad(paste0(.b, "dur(depot)=D1+0.1*t"), .ss), "dur")
    # a covariate an imported event table hides is still read
    .d <- as.data.frame(.evDur)
    .d$WT <- 1 + 0.1 * seq_len(nrow(.d))
    expect_identical(.bad(paste0(.b, "dur(depot)=D1*WT"), et(.d)), "dur")
  })
})
