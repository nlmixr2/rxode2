rxTest({
  # f() of a fixed-rate infusion pushed by the model is read at its start, as
  # that of one in the data (rxode2#2890)
  .f <- function(t) 1 / (1 + t / 5)

  test_that("a pushed fixed-rate infusion reads f() at its start", {
    .mod <- rxode2({
      d/dt(depot) <- 0
      d/dt(center) <- 1
      f(depot) <- 1/(1 + center/5)
      if (t >= 3 && t < 3.5) {
        infuse(100, 40, 1, 0, 0, 0)
      }
    })
    .s <- rxSolve(.mod, et(c(3, 4, 5.5, 8, 10)))
    expect_equal(
      .s$depot,
      c(0, 40, rep(100 * .f(3), 3)),
      tolerance = 1e-6
    )
  })

  test_that("pushed doses do not mix up the stops of data and pushed infusions", {
    for (.fun in c("0.8", "1/(1 + center/5)")) {
      .fv <- if (.fun == "0.8") function(t) rep(0.8, length(t)) else .f
      .mod <- rxode2(paste0(
        "d/dt(depot) <- 0\nd/dt(center) <- 1\nd/dt(other) <- 0\nf(depot) <- ",
        .fun,
        "\nif (t >= 1 && t < 1.1) {\n infuse(20, 10, 1, 0, 0, 0)\n}",
        "\nif (t >= 7 && t < 7.1) {\n infuse(20, 10, 1, 0, 0, 0)\n}"
      ))
      .obs <- c(1, 7, seq(0.25, 19.75, 1), 80)
      for (.data in list(9, c(2, 3), c(5, 8, 9))) {
        .ev <- et(.obs)
        for (.t in .data) {
          .ev <- .ev |> et(amt = 50, rate = 10, time = .t, cmt = "depot") |> et(amt = 1, time = .t + 3.3, cmt = "other")
        }
        .s <- as.data.frame(rxSolve(.mod, .ev))
        .t0 <- c(1, 7, .data)
        .amt <- c(20, 20, rep(50, length(.data)))
        .want <- vapply(.s$time, function(t) sum(pmin(pmax(t - .t0, 0) * 10, .amt * .fv(.t0))), 0)
        expect_equal(.s$depot, .want, tolerance = 1e-5, info = paste(.fun, toString(.data)))
      }
    }
  })

  test_that("a pushed fixed-rate infusion's f() that is NA and reads no state keeps the duration", {
    .mod <- rxode2({
      d/dt(depot) <- 0
      f(depot) <- 1 - 0.1*exp(-tlast(center))
      d/dt(center) <- 0
      if (t >= 3 && t < 3.5) {
        infuse(100, 40, 1, 0, 0, 0)
      }
    })
    expect_equal(rxSolve(.mod, et(c(3, 4, 8)))$depot, c(0, 40, 100), tolerance = 1e-6)
  })

  test_that("a pushed fixed-rate infusion's f() sees its dose in dosenum()", {
    .mod <- rxode2({
      d/dt(depot) <- 0
      f(depot) <- 1 + 0.5*dosenum()
      if (t >= 3 && t < 3.5) {
        infuse(100, 20, 1, 0, 0, 0)
      }
    })
    expect_equal(rxSolve(.mod, et(c(3, 4, 8, 10.5, 12)))$depot, c(0, 20, 100, 150, 150), tolerance = 1e-6)
  })
})
