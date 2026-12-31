rxTest({
  # a model rebuilt from its symengine expressions (calcSens =, calcJac =, the adjoint expansion) keeps the
  # interpolation and dose-splitting directives (#2932)
  withr::local_options(rxode2.useLinCmt = FALSE)
  .ode <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*WT*center"
  .p <- c(ka = 1.2, k = 0.2)
  .ev <- data.frame(
    id = 1,
    time = c(0, 1, 3, 4, 6, 8),
    evid = c(1, 0, 0, 0, 0, 0),
    amt = c(20, 0, 0, 0, 0, 0),
    cmt = 1,
    WT = c(1, 1.5, 2, 4, 3, 1)
  )
  .solve <- function(m) {
    as.data.frame(rxSolve(m, .ev, params = .p, method = "dop853", atol = 1e-10, rtol = 1e-10))
  }
  .line <- c(
    paste0(c("locf", "linear", "nocb", "midpoint", "spline", "pchip"), "(WT)"),
    "splitBolus(depot, depot, center)",
    "splitBolusInfusion(depot, depot, center)\ndur(center) <- 2"
  )

  test_that("calcSens and calcJac models solve as the model they come from", {
    for (.l in .line) {
      .txt <- paste(.ode, .l, sep = "\n")
      .ref <- .solve(rxode2(.txt))$center
      .m <- list(
        first = rxode2(.txt, calcSens = "k"),
        second = rxode2(.txt, calcSens = "k", calcSens2 = "k"),
        jacobian = rxode2(.txt, calcSens = "k", calcJac = TRUE),
        onlyJacobian = rxode2(.txt, calcJac = TRUE),
        noJacobian = rxode2(.txt, calcJac = FALSE),
        noSens = rxode2(.txt, calcSens = FALSE)
      )
      for (.n in names(.m)) {
        expect_equal(.solve(.m[[.n]])$center, .ref, tolerance = 1e-7, label = paste(.l, .n))
      }
      expect_equal(
        .solve(.m$first)$rx__sens_center_BY_k__,
        .adjFd(.txt, .ev, .p, "k")$rx__sens_center_BY_k__,
        tolerance = 1e-5,
        label = paste(.l, "sensitivity")
      )
    }
  })

  test_that("the adjoint keeps spline() and pchip()", {
    for (.l in c("spline(WT)", "pchip(WT)")) {
      .txt <- paste(.ode, .l, sep = "\n")
      .a <- rxSolveAdjointRk4(.txt, .ev, .p, names(.p), method = "dop853s", atol = 1e-10, rtol = 1e-10)
      .ref <- .adjFd(.txt, .ev, .p)
      expect_equal(.a$center, .solve(rxode2(.txt))$center, tolerance = 1e-6, label = .l)
      expect_equal(.a$rx__sens_center_BY_k__, .ref$rx__sens_center_BY_k__, tolerance = 1e-5, label = .l)
    }
  })
})
