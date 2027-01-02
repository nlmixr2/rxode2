# the sensitivities of an initial condition that reads the time of a dose an alag() moves
rxTest({
  .solve <- function(model, data, ...) {
    rxSolve(model, data, atol = 1e-12, rtol = 1e-12, addDosing = FALSE, returnType = "data.frame", ...)
  }

  test_that("the sensitivities of an x(0) that reads tad0()/tafd0() follow the moved dose", {
    e <- et(amt = 300, cmt = "depot") |>
      et(evid = 3, time = 2.8) |>
      et(amt = 10, cmt = "center", time = 3) |>
      et(c(0.2, 1, 2.9, 3.9, 6))
    par <- c("tlag", "a")
    for (x0 in c("a*tafd0(depot)+5", "a*tad0(depot)+5", "0.3*tafd0(depot)^2+a")) {
      m <- rxode2(paste0("d/dt(depot) = -depot; d/dt(center) = depot - 0.1*center; alag(depot) = exp(tlag); ",
        "center(0) = ", x0), calcSens = par, calcSens2 = par)
      s <- function(p) {
        rxSolve(
          m,
          p,
          e,
          atol = 1e-12,
          rtol = 1e-12,
          atolSens = 1e-12,
          rtolSens = 1e-12,
          addDosing = FALSE,
          returnType = "data.frame"
        )
      }
      p <- c(tlag = log(0.437), a = 2)
      d <- function(col, who, h = 1e-5) {
        up <- down <- p
        up[[who]] <- p[[who]] + h
        down[[who]] <- p[[who]] - h
        (s(up)[[col]] - s(down)[[col]]) / (2 * h)
      }
      got <- s(p)
      for (i in par) {
        expect_equal(got[[paste0("rx__sens_center_BY_", i, "__")]], d("center", i), tolerance = 1e-5)
        for (j in par) {
          expect_equal(
            got[[paste0("rx__sens_center_BY_", i, "_BY_", j, "__")]],
            d(paste0("rx__sens_center_BY_", i, "__"), j),
            tolerance = 1e-5
          )
        }
      }
    }
  })

  test_that("tafd0(cmt) in an x(0) keeps its compartment when cmt(0) is an expression", {
    e <- et(amt = 300, cmt = "depot") |> et(evid = 3, time = 2.8) |> et(c(1, 2.9, 3.9, 6))
    m <- rxode2(
      paste0(
        "d/dt(depot) = -depot; d/dt(center) = -0.1*center; alag(depot) = p; ",
        "depot(0) = a; center(0) = 5 + a*tafd0(depot) + depot"
      ),
      calcSens = c("p", "a"),
      calcSens2 = c("p", "a")
    )
    s <- function(p) .solve(m, p, events = e, atolSens = 1e-12, rtolSens = 1e-12)
    p <- c(p = 0.437, a = 2)
    d <- function(col, who, h = 1e-5) {
      up <- down <- p
      up[[who]] <- p[[who]] + h
      down[[who]] <- p[[who]] - h
      (s(up)[[col]] - s(down)[[col]]) / (2 * h)
    }
    got <- s(p)
    expect_true(all(abs(got$rx__sens_center_BY_p__[got$time > 2.8]) > 1))
    for (i in names(p)) {
      expect_equal(got[[paste0("rx__sens_center_BY_", i, "__")]], d("center", i), tolerance = 1e-5)
      for (j in names(p)) {
        expect_equal(
          got[[paste0("rx__sens_center_BY_", i, "_BY_", j, "__")]],
          d(paste0("rx__sens_center_BY_", i, "__"), j),
          tolerance = 1e-5
        )
      }
    }
  })
})
