rxTest({
  # one-compartment oral model with a lag-free bolus and many output times
  .mod <- rxode2({
    ka <- 1.1
    cl <- 2.3
    v <- 20
    d / dt(depot) <- -ka * depot
    d / dt(center) <- ka * depot - cl / v * center
    cp <- center / v
  })
  .ev <- et(amt = 100) |>
    et(seq(0.25, 24, by = 0.25)) |>
    et(amt = 50, time = 12)

  .solveCount <- function(method, ev = .ev, atol = 1e-8, rtol = 1e-6) {
    .s <- rxSolve(.mod, ev, method = method, atol = atol, rtol = rtol, returnType = "rxSolve")
    .e <- attr(class(.s), ".rxode2.env")
    list(sol = as.data.frame(.s), calls = sum(.e$.dadt.counter))
  }

  test_that("dop853s takes about as many model calls as dop853", {
    .a <- .solveCount("dop853")
    .b <- .solveCount("dop853s")
    expect_lte(.b$calls, 1.25 * .a$calls)
  })

  test_that("dop853s agrees with dop853 at a tight tolerance", {
    .a <- .solveCount("dop853", atol = 1e-12, rtol = 1e-10)
    .b <- .solveCount("dop853s", atol = 1e-12, rtol = 1e-10)
    expect_equal(.b$sol$cp, .a$sol$cp, tolerance = 1e-8)
  })

  test_that("dop853s does not restart its step at every output time", {
    # dense outputs: dop853 integrates through them; a step restarted at each output
    # time (span / 100) costs several times as many model calls
    .many <- et(amt = 100) |> et(seq(0.1, 24, by = 0.1))
    .a <- .solveCount("dop853", .many)$calls
    .b <- .solveCount("dop853s", .many)$calls
    expect_lte(.b, 1.5 * .a)
  })

  test_that("adaptive explicit s methods keep their accuracy", {
    .ref <- .solveCount("liblsoda", atol = 1e-12, rtol = 1e-12)$sol
    for (.m in c("dop853s", "dop5s", "ck54s", "rk43s", "bs32s")) {
      .s <- .solveCount(.m, atol = 1e-10, rtol = 1e-9)$sol
      expect_equal(.s$cp, .ref$cp, tolerance = 1e-6, info = .m)
    }
  })
})
