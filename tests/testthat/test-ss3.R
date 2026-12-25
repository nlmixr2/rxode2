rxTest({
  # NONMEM ss = 3: an ss = 1 steady state whose search starts from the current
  # compartment amounts rather than the initial conditions (#1728).  rxode2's
  # ss = 1 starts from the initial conditions only with ssReset = TRUE.
  # x' = -k x (x - 1) (x - 2) is bistable (stable at 0 and 2), so a small
  # repeated dose settles near 0 from a zero start and near 2 from x = 2.5.
  .bi <- rxode2({
    d/dt(x) <- -0.5 * x * (x - 1) * (x - 2)
  })
  .lin <- rxode2({
    d/dt(x) <- -0.1 * x
  })
  .ssDat <- function(ss, ii = 12, amt = 0.1, rate = 0, pre = 2.5) {
    data.frame(
      id = 1,
      time = c(0, 10, 10, 11),
      evid = c(1, 0, 1, 0),
      amt = c(pre, 0, amt, 0),
      rate = c(0, 0, rate, 0),
      cmt = 1,
      ss = c(0, 0, ss, 0),
      ii = c(0, 0, ii, 0)
    )
  }
  .x11 <- function(m, d, ..., ssReset = TRUE) {
    .s <- rxSolve(m, d, returnType = "data.frame", ssReset = ssReset, ...)
    .s$x[.s$time == 11]
  }
  # the same regimen given explicitly, 60 doses from the current state
  .explicit <- function(m, start) {
    .d <- data.frame(
      id = 1,
      time = c(0, 10, 10, 10 + 59 * 12 + 1),
      evid = c(1, 0, 1, 0),
      amt = c(start, 0, 0.1, 0),
      cmt = 1,
      ii = c(0, 0, 12, 0),
      addl = c(0, 0, 59, 0)
    )
    .s <- rxSolve(m, .d, returnType = "data.frame")
    .s$x[nrow(.s)]
  }

  test_that("ss = 3 starts from the current state, ss = 1 from the initial conditions", {
    .x1 <- .x11(.bi, .ssDat(1))
    .x3 <- expect_no_warning(.x11(.bi, .ssDat(3)))
    expect_equal(.x1, .explicit(.bi, 0), tolerance = 1e-4)
    expect_equal(.x3, .explicit(.bi, 2.5), tolerance = 1e-4)
    expect_lt(.x1, 0.2)
    expect_gt(.x3, 1.9)
  })

  test_that("without ssReset, ss = 1 also starts from the current state", {
    expect_equal(.x11(.bi, .ssDat(1), ssReset = FALSE), .x11(.bi, .ssDat(3)), tolerance = 1e-6)
    expect_equal(.x11(.bi, .ssDat(3), ssReset = FALSE), .x11(.bi, .ssDat(3)), tolerance = 1e-6)
    expect_lt(.x11(.bi, .ssDat(1, pre = 0), ssReset = FALSE), 0.2)
  })

  test_that("a linear model gives the same steady state for ss = 1 and ss = 3", {
    expect_equal(.x11(.lin, .ssDat(3)), .x11(.lin, .ssDat(1)), tolerance = 1e-6)
    expect_equal(
      .x11(.lin, .ssDat(3, ii = 0, amt = 0, rate = 1)),
      .x11(.lin, .ssDat(1, ii = 0, amt = 0, rate = 1)),
      tolerance = 1e-6
    )
  })

  test_that("an ss = 3 constant infusion starts from the current state", {
    # a rate of 0.05 has steady states near 0.05 and near 2
    .x1 <- .x11(.bi, .ssDat(1, ii = 0, amt = 0, rate = 0.05))
    .x3 <- .x11(.bi, .ssDat(3, ii = 0, amt = 0, rate = 0.05))
    expect_lt(.x1, 0.2)
    expect_gt(.x3, 1.9)
  })

  test_that("an ss = 3 infusion and a lagged ss = 3 dose start from the current state", {
    expect_gt(.x11(.bi, .ssDat(3, rate = 0.1)), 1.9)
    expect_lt(.x11(.bi, .ssDat(1, rate = 0.1)), 0.2)
    .lag <- rxode2({
      alag(x) <- 0.5
      d/dt(x) <- -0.5 * x * (x - 1) * (x - 2)
    })
    .d1 <- .ssDat(1)
    .d3 <- .d1
    .d3$ss[3] <- 3
    expect_gt(.x11(.lag, .d3), 1.9)
    expect_lt(.x11(.lag, .d1), 0.2)
  })

  test_that("the output keeps ss = 3 on the dose record", {
    .s <- rxSolve(.bi, .ssDat(3), addDosing = TRUE, returnType = "data.frame")
    expect_equal(.s$ss[.s$evid == 1 & .s$time == 10], 3)
    .s <- rxSolve(.bi, .ssDat(1), addDosing = TRUE, returnType = "data.frame")
    expect_equal(.s$ss[.s$evid == 1 & .s$time == 10], 1)
  })

  test_that("evid_() pushes ss = 3 the way the event table gives it", {
    .push <- function(ss) {
      rxode2(sprintf(paste0(
        "d/dt(x) <- -0.5 * x * (x - 1) * (x - 2)\n",
        "if (t < 1e-8) evid_(10, 1, 0.1, 1, 0, 12, 0, %d)"
      ), ss))
    }
    .ev <- .ssDat(0)[c(1, 2, 4), ]
    expect_equal(.x11(.push(3), .ev), .x11(.bi, .ssDat(3)), tolerance = 1e-5)
    expect_equal(.x11(.push(1), .ev), .x11(.bi, .ssDat(1)), tolerance = 1e-5)
    expect_gt(.x11(.push(3), .ev), 1.9)
    expect_lt(.x11(.push(1), .ev), 0.2)
  })

  test_that("linCmt() solves ss = 3 as ss = 1, warning beside ODEs under ssReset", {
    .pk <- rxode2({
      cl <- 1
      v <- 10
      ka <- 1
      cp <- linCmt()
    })
    .d <- .ssDat(3)
    .d$amt <- c(100, 0, 100, 0)
    .d$cmt <- "depot"
    .d1 <- .d
    .d1$ss[3] <- 1
    .s3 <- expect_no_warning(rxSolve(.pk, .d, returnType = "data.frame", ssReset = TRUE))
    .s1 <- rxSolve(.pk, .d1, returnType = "data.frame", ssReset = TRUE)
    expect_equal(.s3$cp, .s1$cp)
    .mix <- rxode2({
      cl <- 1
      v <- 10
      ka <- 1
      cp <- linCmt()
      d/dt(eff) <- -0.5 * eff * (eff - 1) * (eff - 2) + 0.001 * cp
    })
    expect_warning(
      rxSolve(.mix, .d, returnType = "data.frame", ssReset = TRUE),
      "'ss' 3 in a linCmt\\(\\) model with ODEs is solved as 'ss' 1"
    )
    expect_no_warning(rxSolve(.mix, .d, returnType = "data.frame"))
  })
})
