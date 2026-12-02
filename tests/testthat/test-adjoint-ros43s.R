rxTest({
  # ros43s steps as ros43 itself (#1496): libode's GRK4A under its embedded-error controller
  test_that("plain ros43s takes ros43's steps", {
    skip_on_cran()
    d <- et(amt = 320) |> et(c(0.25, 0.57, 1.12, 2.02, 3.82, 5.1, 7.03, 9.05, 12.12, 24.37))
    p <- c(ka = 1.57, cl = 2.98, v = 31.5)
    mJ <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      df(depot)/dy(depot) <- -ka
      df(center)/dy(depot) <- ka
      df(center)/dy(center) <- -cl / v
    })
    a <- as.data.frame(rxSolve(mJ, p, d, method = "ros43", cores = 1L))
    b <- as.data.frame(rxSolve(mJ, p, d, method = "ros43s", cores = 1L))
    # the same analytic Jacobian: the same accepted steps, the same values
    expect_identical(a$center, b$center)
    expect_identical(a$depot, b$depot)
    m <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
    })
    # without df/dy lines both solve with the generated Jacobian: identical too
    a <- as.data.frame(rxSolve(m, p, d, method = "ros43", cores = 1L))
    b <- as.data.frame(rxSolve(m, p, d, method = "ros43s", cores = 1L))
    expect_identical(a$center, b$center)
    expect_identical(a$depot, b$depot)
    # a nonlinear model (Michaelis-Menten elimination, lag, bioavailability, an infusion)
    mm <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - vm * center / (km + center) - q * center + q2 * periph
      d/dt(periph) <- q * center - q2 * periph
      alag(depot) <- 0.3
      f(depot) <- 0.8
    })
    pm <- c(ka = 1.2, vm = 5, km = 2, q = 0.4, q2 = 0.2)
    dm <- et(amt = 100, cmt = "depot") |>
      et(amt = 50, rate = 20, cmt = "center", time = 6) |>
      et(c(0.5, 1, 2, 4, 6, 7, 8.5, 12, 24))
    a <- as.data.frame(rxSolve(mm, pm, dm, method = "ros43", cores = 1L))
    b <- as.data.frame(rxSolve(mm, pm, dm, method = "ros43s", cores = 1L))
    for (.s in c("depot", "center", "periph")) expect_identical(a[[.s]], b[[.s]])
  })
})
