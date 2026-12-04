rxTest({
  # Two modeled-rate()/dur() infusions running at once in one compartment: the
  # stop of the earlier-starting one must use its own amount in the
  # moving-boundary sensitivity jump, not that of the latest start.
  .base <- "
    ka <- exp(lka); cl <- exp(lcl); v <- exp(lv)
    d/dt(depot) <- -ka * depot
    d/dt(central) <- ka * depot - cl / v * central
  "
  .p0 <- c(lka = log(1.2), lcl = log(3), lv = log(30), lR = log(40), lD = log(2.5))
  .obs <- c(0.3, 1, 1.9, 2.1, 2.6, 4, 6, 12)

  .chk <- function(extra, par, ev) {
    mod <- rxode2(paste0(.base, extra))
    ms <- rxode2(mod, calcSens = c("lka", "lcl", "lv", par))
    sol <- function(q) {
      rxSolve(
        mod,
        q,
        ev,
        method = "dop853",
        atol = 1e-13,
        rtol = 1e-13,
        returnType = "data.frame",
        addDosing = FALSE
      )$central
    }
    r <- function(h) {
      a <- .p0
      b <- .p0
      a[par] <- a[par] + h
      b[par] <- b[par] - h
      (sol(a) - sol(b)) / (2 * h)
    }
    fd <- (4 * r(5e-4) - r(1e-3)) / 3
    s <- rxSolve(
      ms,
      .p0,
      ev,
      method = "dop853",
      atol = 1e-12,
      rtol = 1e-12,
      returnType = "data.frame",
      addDosing = FALSE
    )
    max(abs(s[[paste0("rx__sens_central_BY_", par, "__")]] - fd)) / max(abs(fd))
  }

  test_that("overlapping modeled-rate infusions: sensitivity matches finite differences", {
    ev1 <- et(amt = 100, cmt = "central", rate = -1) |>
      et(amt = 60, cmt = "central", rate = -1, time = 0.5) |>
      et(.obs)
    ev2 <- et(amt = 100, cmt = "central", rate = -1) |>
      et(amt = 150, cmt = "central", rate = -1, time = 0.5) |>
      et(.obs)
    expect_lt(.chk("\nrate(central) <- exp(lR)", "lR", ev1), 1e-6)
    expect_lt(.chk("\nrate(central) <- exp(lR)", "lR", ev2), 1e-6)
  })

  test_that("overlapping modeled-dur infusions: sensitivity matches finite differences", {
    ev1 <- et(amt = 100, cmt = "central", rate = -2) |>
      et(amt = 60, cmt = "central", rate = -2, time = 0.5) |>
      et(.obs)
    ev2 <- et(amt = 100, cmt = "central", rate = -2) |>
      et(amt = 150, cmt = "central", rate = -2, time = 0.5) |>
      et(.obs)
    expect_lt(.chk("\ndur(central) <- exp(lD)", "lD", ev1), 1e-6)
    expect_lt(.chk("\ndur(central) <- exp(lD)", "lD", ev2), 1e-6)
  })
})
