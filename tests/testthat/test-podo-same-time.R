rxTest({
  # Boluses at one time into one compartment add up in podo()/dose() (#2755)
  .m <- function() {
    model({
      d / dt(depot) <- -0.5 * depot
      d / dt(central) <- 0.5 * depot - 0.1 * central
      # the depot amount from the dose history (no depot state read)
      d / dt(hist) <- -0.5 * podo(depot) * exp(-0.5 * tad(depot))
      p <- podo(depot)
      d <- dose(depot)
      p0 <- podo0()
      d0 <- dose0()
    })
  }

  test_that("same-time boluses into one compartment add up in podo()/dose()", {
    .e <- et(amt = 100, time = 0, cmt = "depot") |>
      et(amt = 20, time = 0, cmt = "depot") |>
      et(seq(0.5, 4, by = 0.5))
    .s <- rxSolve(.m, .e)
    .one <- rxSolve(.m, et(amt = 120, time = 0, cmt = "depot") |> et(seq(0.5, 4, by = 0.5)))
    expect_equal(.s$p, rep(120, nrow(.s)))
    expect_equal(.s$d, rep(120, nrow(.s)))
    expect_equal(.s$p0, rep(120, nrow(.s)))
    expect_equal(.s$d0, rep(120, nrow(.s)))
    # the right-hand side reads the sum too
    expect_equal(.s$hist, .one$hist, tolerance = 1e-6)
    expect_equal(.s$hist, .s$depot - 120, tolerance = 1e-4)
  })

  test_that("addDosing rows show the running sum", {
    .e <- et(amt = 100, time = 0, cmt = "depot") |>
      et(amt = 20, time = 0, cmt = "depot") |>
      et(amt = 7, time = 5, cmt = "depot") |>
      et(amt = 3, time = 5, cmt = "depot") |>
      et(c(1, 6))
    .s <- rxSolve(.m, .e, addDosing = TRUE)
    expect_equal(.s$time, c(0, 0, 1, 5, 5, 6))
    expect_equal(.s$p, c(100, 120, 120, 7, 10, 10))
  })

  test_that("same-time doses into other compartments do not add up", {
    .e <- et(amt = 100, time = 0, cmt = "depot") |>
      et(amt = 20, time = 0, cmt = "central") |>
      et(1)
    .s <- rxSolve(.m, .e)
    expect_equal(.s$p, 100)
  })

  test_that("addl repeats of same-time doses add up once per time", {
    .e <- et(amt = 100, time = 0, cmt = "depot", ii = 12, addl = 2) |>
      et(amt = 20, time = 0, cmt = "depot", ii = 12, addl = 2) |>
      et(c(1, 13, 25))
    .s <- rxSolve(.m, .e)
    expect_equal(.s$p, c(120, 120, 120))
    .one <- rxSolve(.m, et(amt = 120, time = 0, cmt = "depot", ii = 12, addl = 2) |> et(c(1, 13, 25)))
    expect_equal(.s$hist, .one$hist, tolerance = 1e-6)
  })

  test_that("transit() reads the summed dose", {
    .t <- function() {
      model({
        d / dt(depot) <- transit(3, 2) - 0.5 * depot
      })
    }
    .e <- et(amt = 100, time = 0, cmt = "depot", evid = 7) |>
      et(amt = 20, time = 0, cmt = "depot", evid = 7) |>
      et(seq(0.5, 6, by = 0.5))
    .one <- et(amt = 120, time = 0, cmt = "depot", evid = 7) |>
      et(seq(0.5, 6, by = 0.5))
    expect_equal(rxSolve(.t, .e)$depot, rxSolve(.t, .one)$depot, tolerance = 1e-6)
  })

  test_that("same-time infusions keep their former podo()", {
    .e <- et(amt = 100, time = 0, cmt = "depot", rate = 50) |>
      et(amt = 20, time = 0, cmt = "depot", rate = 10) |>
      et(1)
    .s <- rxSolve(.m, .e)
    expect_equal(.s$p, 100)
  })
})
