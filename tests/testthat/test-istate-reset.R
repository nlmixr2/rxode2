rxTest({
  # The lsoda family continues from its integrator history across records;
  # after an event that changes the state (a dose, a reset, a replace, a
  # multiply) or the right-hand side (an infusion start or stop) it must
  # restart, or the change is ignored.  istateReset = FALSE only lets it keep
  # the history across mtime() records.  Closed forms for y' = -0.3 y.
  isrMod <- rxode2({
    d / dt(central) <- -0.3 * central
  })
  isrK <- 0.3
  isrTimes <- 0:6
  isrCases <- list(
    dose = list(
      ev = et(amt = 100, cmt = "central") |> et(amt = 50, time = 2.5, cmt = "central") |> et(isrTimes),
      f = function(t) 100 * exp(-isrK * t) + ifelse(t >= 2.5, 50 * exp(-isrK * (t - 2.5)), 0)
    ),
    addl = list(
      ev = et(amt = 100, ii = 2.5, addl = 1, cmt = "central") |> et(isrTimes),
      f = function(t) 100 * exp(-isrK * t) + ifelse(t >= 2.5, 100 * exp(-isrK * (t - 2.5)), 0)
    ),
    reset = list(
      ev = et(amt = 100, cmt = "central") |> et(time = 2.5, evid = 3) |> et(isrTimes),
      f = function(t) ifelse(t < 2.5, 100 * exp(-isrK * t), 0)
    ),
    replace = list(
      ev = et(amt = 100, cmt = "central") |> et(time = 2.5, evid = 5, amt = 20, cmt = "central") |> et(isrTimes),
      f = function(t) ifelse(t < 2.5, 100 * exp(-isrK * t), 20 * exp(-isrK * (t - 2.5)))
    ),
    multiply = list(
      ev = et(amt = 100, cmt = "central") |> et(time = 2.5, evid = 6, amt = 2, cmt = "central") |> et(isrTimes),
      f = function(t) ifelse(t < 2.5, 100 * exp(-isrK * t), 200 * exp(-isrK * t))
    ),
    infusion = list(
      # 20 per hour from 1 to 3
      ev = et(amt = 40, rate = 20, time = 1, cmt = "central") |> et(isrTimes),
      f = function(t) {
        ifelse(
          t < 1,
          0,
          ifelse(
            t < 3,
            20 / isrK * (1 - exp(-isrK * (t - 1))),
            20 / isrK * (1 - exp(-isrK * 2)) * exp(-isrK * (t - 3))
          )
        )
      }
    ),
    # reset every state to its initial value, then dose
    resetDose = list(
      ev = et(amt = 100, cmt = "central") |> et(time = 2.5, evid = 4, amt = 50, cmt = "central") |> et(isrTimes),
      f = function(t) ifelse(t < 2.5, 100 * exp(-isrK * t), 50 * exp(-isrK * (t - 2.5)))
    ),
    # the state jumps to the steady state of 100 every 4 time units
    steadyState = list(
      ev = et(amt = 100, cmt = "central") |>
        et(time = 2.5, amt = 100, ii = 4, ss = 1, cmt = "central") |>
        et(isrTimes),
      f = function(t) ifelse(t < 2.5, 100 * exp(-isrK * t), 100 / (1 - exp(-4 * isrK)) * exp(-isrK * (t - 2.5)))
    ),
    # 20 per hour from 1 to 3 again, with the rate from the model
    modeledRate = list(
      mod = rxode2({
        rate(central) <- 20
        d / dt(central) <- -0.3 * central
      }),
      ev = et(amt = 40, rate = -1, time = 1, cmt = "central") |> et(isrTimes),
      f = function(t) {
        ifelse(
          t < 1,
          0,
          ifelse(
            t < 3,
            20 / isrK * (1 - exp(-isrK * (t - 1))),
            20 / isrK * (1 - exp(-isrK * 2)) * exp(-isrK * (t - 3))
          )
        )
      }
    )
  )
  isrSolve <- function(ev, method, reset, mod = NULL, ...) {
    if (is.null(mod)) {
      mod <- isrMod
    }
    .s <- rxSolve(
      mod,
      ev,
      method = method,
      istateReset = reset,
      atol = 1e-10,
      rtol = 1e-10,
      returnType = "data.frame",
      ...
    )
    .s[.s$time %in% isrTimes, ]
  }

  for (.m in c("liblsoda", "lsoda", "lsode", "bdf")) {
    test_that(paste(.m, "restarts after a state change with istateReset = FALSE"), {
      for (.c in names(isrCases)) {
        .s <- isrSolve(isrCases[[.c]]$ev, .m, FALSE, isrCases[[.c]]$mod)
        .exact <- isrCases[[.c]]$f(.s$time)
        expect_identical(.s$time, as.numeric(isrTimes))
        expect_lt(max(abs(.s$central - .exact) / pmax(abs(.exact), 1)), 1e-8)
        # with no mtime() record the two settings now take the same steps
        expect_identical(.s$central, isrSolve(isrCases[[.c]]$ev, .m, TRUE, isrCases[[.c]]$mod)$central)
      }
    })
  }

  test_that("liblsoda restarts after a dose for each subject on two cores with istateReset = FALSE", {
    .ev <- rbind(
      as.data.frame(
        et(amt = 100, cmt = "central") |> et(amt = 50, time = 2.5, cmt = "central") |> et(isrTimes) |> et(id = 1)
      ),
      as.data.frame(
        et(amt = 80, cmt = "central") |> et(amt = 30, time = 1.5, cmt = "central") |> et(isrTimes) |> et(id = 2)
      )
    )
    .s <- rxSolve(
      isrMod,
      .ev,
      method = "liblsoda",
      istateReset = FALSE,
      cores = 2L,
      atol = 1e-10,
      rtol = 1e-10,
      returnType = "data.frame"
    )
    .exact <- ifelse(
      .s$id == 1,
      100 * exp(-isrK * .s$time) + ifelse(.s$time >= 2.5, 50 * exp(-isrK * (.s$time - 2.5)), 0),
      80 * exp(-isrK * .s$time) + ifelse(.s$time >= 1.5, 30 * exp(-isrK * (.s$time - 1.5)), 0)
    )
    expect_identical(as.numeric(table(.s$id)), c(7, 7))
    expect_lt(max(abs(.s$central - .exact) / pmax(abs(.exact), 1)), 1e-8)
  })

  # istateReset = FALSE carries the integrator's step size and order across an
  # mtime() record, while TRUE restarts there, so the two take different steps:
  # both match the closed form, but not each other bit for bit
  isrMtimeMod <- rxode2({
    mtime(t1) <- 2.3
    d / dt(central) <- -0.3 * central
  })
  for (.m in c("liblsoda", "lsoda", "lsode", "bdf")) {
    test_that(paste(.m, "with istateReset = FALSE still keeps its history across an mtime() record"), {
      .ev <- et(amt = 100, cmt = "central") |> et(isrTimes)
      .false <- isrSolve(.ev, .m, FALSE, isrMtimeMod)
      .true <- isrSolve(.ev, .m, TRUE, isrMtimeMod)
      .exact <- 100 * exp(-isrK * .true$time)
      expect_identical(.true$time, as.numeric(isrTimes))
      expect_lt(max(abs(.true$central - .exact) / .exact), 1e-8)
      expect_lt(max(abs(.false$central - .exact) / .exact), 1e-8)
      expect_false(identical(.false$central, .true$central))
    })
  }
})
