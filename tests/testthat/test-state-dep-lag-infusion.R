rxTest({
  # Fixed-rate infusions of 10 at rate 5 into a and b, which lose nothing: each
  # rises linearly over its two lagged hours, then holds all 10.  alag() reads
  # s at the dose's data time; the initial value of s, 4, would delay every
  # dose by 4 (a by s, b by s / 2).
  .sdlModel <- rxode2({
    s(0) <- 4
    d/dt(s) <- -0.5 * s
    d/dt(a) <- 0
    d/dt(b) <- 0
    alag(a) <- s
    alag(b) <- s / 2
  })
  .sdlInf <- function(t, on) pmin(pmax(t - on, 0) * 5, 10)
  .sdlDose <- function(time, cmt, amt = 10, rate = 5, ii = 0, addl = 0) {
    data.frame(id = 1, time = time, evid = 1, cmt = cmt, amt = amt, rate = rate, ii = ii, addl = addl)
  }
  .sdlObs <- function(obs) {
    data.frame(id = 1, time = obs, evid = 0, cmt = "a", amt = 0, rate = 0, ii = 0, addl = 0)
  }
  .sdlMethods <- list(
    list(method = "liblsoda"),
    list(method = "lsoda"),
    list(method = "lsode"),
    list(method = "dop853"),
    list(method = "dop853", dense = TRUE),
    list(method = "cvode"),
    list(method = "cvode", dense = TRUE),
    list(method = "rk4"),
    list(method = "ros4"),
    list(method = "dop5")
  )
  # solves d with every method and both doseAtRecord settings and checks a and
  # b against their closed forms, and that all of each dose is infused
  .sdlCheck <- function(.d, .obs, .a, .b, .lab, .methods = .sdlMethods, ...) {
    for (.m1 in .methods) {
      for (.dar in c(FALSE, TRUE)) {
        .l <- paste(.lab, .m1$method, if (isTRUE(.m1$dense)) "dense", "doseAtRecord", .dar)
        .s <- do.call(
          rxSolve,
          c(
            list(.sdlModel, .d, doseAtRecord = .dar, atol = 1e-10, rtol = 1e-10, returnType = "data.frame", ...),
            .m1
          )
        )
        expect_equal(.s$a, .a, tolerance = 1e-7, label = paste(.l, "a"))
        expect_equal(.s$b, .b, tolerance = 1e-7, label = paste(.l, "b"))
        expect_equal(
          c(.s$a[length(.obs)], .s$b[length(.obs)]),
          c(.a[length(.obs)], .b[length(.obs)]),
          tolerance = 1e-12,
          label = paste(.l, "infused")
        )
      }
    }
  }

  test_that("a state-dependent alag() moves a fixed-rate infusion's start and stop together", {
    .obs <- c(1, 3, 4, 5, 6, 7, 10)
    .none <- 0 * .obs
    .s <- function(t) 4 * exp(-0.5 * t)
    .sdlCheck(
      rbind(.sdlDose(2, "a"), .sdlObs(.obs)),
      .obs,
      .sdlInf(.obs, 2 + .s(2)),
      .none,
      "one infusion"
    )
    # a bolus of 6 into s at t = 0 makes s(2) differ from both the initial
    # value (4) and the value in the first output row (10)
    .sdlCheck(
      rbind(.sdlDose(0, "s", 6, 0), .sdlDose(2, "a"), .sdlObs(.obs)),
      .obs,
      .sdlInf(.obs, 2 + 10 * exp(-1)),
      .none,
      "after a bolus into s"
    )
    .sdlCheck(
      rbind(.sdlDose(2, "a"), .sdlDose(3, "a"), .sdlObs(.obs)),
      .obs,
      .sdlInf(.obs, 2 + .s(2)) + .sdlInf(.obs, 3 + .s(3)),
      .none,
      "overlapping infusions"
    )
    .sdlCheck(
      rbind(.sdlDose(2, "a"), .sdlDose(3, "b"), .sdlObs(.obs)),
      .obs,
      .sdlInf(.obs, 2 + .s(2)),
      .sdlInf(.obs, 3 + .s(3) / 2),
      "two compartments"
    )
  })

  test_that("a state-dependent alag() of an addl repeat of a fixed-rate infusion", {
    # A model whose alag() reads a state stops at the data time of every dose
    # it lags, addl repeats and addlKeepsCov = TRUE included, and reads the
    # lag there from the state at that time
    .s <- function(t) 4 * exp(-0.5 * t)
    .d <- .sdlDose(2, "a", ii = 3, addl = 1)
    # with and without observations at the dose times; dense dop853 does not
    # stop at an observation, so it is checked without them only
    .noDense <- .sdlMethods[!vapply(.sdlMethods, function(.x) isTRUE(.x$dense) && .x$method == "dop853", logical(1))]
    .grids <- list(
      list(obs = c(1, 2, 3, 4, 5, 6, 7, 8, 10, 14), methods = .noDense, lab = "records at the dose times"),
      list(obs = c(1, 3, 4, 6, 7, 8, 10, 14), methods = .sdlMethods, lab = "no records at the dose times")
    )
    for (.g in .grids) {
      for (.keep in c(FALSE, TRUE)) {
        .sdlCheck(
          rbind(.d, .sdlObs(.g$obs)),
          .g$obs,
          .sdlInf(.g$obs, 2 + .s(2)) + .sdlInf(.g$obs, 5 + .s(5)),
          0 * .g$obs,
          paste(.g$lab, "addlKeepsCov", .keep),
          .methods = .g$methods,
          addlKeepsCov = .keep
        )
      }
    }
  })

  test_that("a state-dependent alag() of a dose with an rxode2 evid stops at its data time", {
    # evid 201: a bolus into a, the second state; no covariates on the record
    .s <- function(t) 4 * exp(-0.5 * t)
    .obs <- c(1, 3, 4, 6, 7, 8, 10, 14)
    .d <- rbind(
      data.frame(id = 1, time = 2, evid = 201L, amt = 10, ii = 3, addl = 1),
      data.frame(id = 1, time = .obs, evid = 0L, amt = 0, ii = 0, addl = 0)
    )
    .on <- c(2 + .s(2), 5 + .s(5))
    .exact <- 10 * ((.obs >= .on[1]) + (.obs >= .on[2]))
    for (.m1 in .sdlMethods) {
      for (.keep in c(FALSE, TRUE)) {
        .s1 <- do.call(
          rxSolve,
          c(list(.sdlModel, .d, addlKeepsCov = .keep, atol = 1e-10, rtol = 1e-10, returnType = "data.frame"), .m1)
        )
        expect_equal(.s1$a, .exact, label = paste(.m1$method, if (isTRUE(.m1$dense)) "dense", "addlKeepsCov", .keep))
      }
    }
  })
})
