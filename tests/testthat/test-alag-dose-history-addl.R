rxTest({
  # an alag() that reads the dose history is timed with the doses before it, for
  # an addl repeat as for a dose written as a row, whatever is observed
  mm <- paste0(
    "d/dt(depot) = -depot\nd/dt(central) = depot - 0.1*central\n",
    "alag(depot) = tw + 0.02*tlast0()\n"
  )
  p <- c(tw = 0.5)
  obs <- c(1, 5, 9, 13)
  addl <- et(amt = 100, cmt = "depot", ii = 4, addl = 3) |> et(obs)
  rows <- et(amt = 100, cmt = "depot") |>
    et(amt = 100, cmt = "depot", time = 4) |>
    et(amt = 100, cmt = "depot", time = 8) |>
    et(amt = 100, cmt = "depot", time = 12) |>
    et(obs)

  test_that("addl repeats and written doses solve alike", {
    m <- rxode2(mm)
    s <- function(e, ...) {
      rxSolve(m, p, e, atol = 1e-10, rtol = 1e-10, returnType = "data.frame", ...)
    }
    a <- s(addl)
    expect_equal(a$depot, s(rows)$depot, tolerance = 1e-7)
    expect_equal(s(rows, addlKeepsCov = TRUE)$depot, a$depot, tolerance = 1e-7)
    # a record at every data time changes nothing
    dense <- s(addl |> et(c(4, 8, 12)))
    expect_equal(dense$depot[dense$time %in% obs], a$depot, tolerance = 1e-7)
  })

  test_that("the sensitivity follows the solve, for addl and for rows", {
    m <- rxode2(mm, calcSens = "tw")
    pl <- rxode2(mm)
    for (e in list(addl, rows)) {
      s <- function(mod, tw) {
        rxSolve(mod, c(tw = tw), e, method = "dop853", atol = 1e-11, rtol = 1e-11, returnType = "data.frame")
      }
      fd <- (s(pl, 0.5 + 1e-5)$depot - s(pl, 0.5 - 1e-5)$depot) / 2e-5
      expect_equal(s(m, 0.5)$rx__sens_depot_BY_tw__, fd, tolerance = 1e-5)
    }
  })

  test_that("the adjoint gradient is the forward one, for addl and for rows", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    cs <- c("ka", "tw")
    ml <- sub("= -depot", "= -ka*depot", sub("= depot", "= ka*depot", mm, fixed = TRUE), fixed = TRUE)
    q <- c(ka = 1, tw = 0.5)
    m <- rxode2(ml, calcSens = cs)
    for (e in list(addl, rows)) {
      f <- rxSolve(m, q, e, method = "dop853", atol = 1e-11, rtol = 1e-11, returnType = "data.frame")
      for (me in c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")) {
        a <- rxSolveAdjointRk4(ml, e, params = q, calcSens = cs, method = me, atol = 1e-10, rtol = 1e-10)
        for (n in grep("^rx__sens_", names(f), value = TRUE)) {
          expect_equal(a[[n]], f[[n]], tolerance = 1e-6, label = paste(me, n))
        }
      }
    }
  })
})
