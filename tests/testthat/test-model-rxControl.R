rxTest({
  test_that("rxControl() reads the options of the solve", {
    .m <- rxode2("d/dt(a) = -0.1*a; b = rxControl(simBounds); s = rxControl(maxsteps); n = rxControl(ssAtol)")
    .r <- rxSolve(.m, et(0:1), maxsteps = 1234L, returnType = "data.frame")
    expect_equal(.r$b, c(1, 1))
    expect_equal(.r$s, c(1234, 1234))
    .r <- rxSolve(.m, et(0:1), simBounds = FALSE)
    expect_equal(.r$b, c(0, 0))
    expect_false(any(grepl("rxControl", names(.r$params))))
    expect_equal(rxToSE("rxControl(simBounds)"), "rxControl(simBounds)")
    expect_equal(rxFromSE("rxControl(simBounds)"), "rxControl(simBounds)")
    expect_error(rxSolve(rxode2("b = rxControl(notAnOption)"), et(0)), "notAnOption")
    expect_error(suppressMessages(rxode2("b = rxControl(1)")))
    expect_error(suppressMessages(rxode2("rxControl.cores = 1; b = rxControl(cores)")))
    .u <- function() {
      model({
        cp <- a0 * rxControl(simBounds)
      })
    }
    expect_equal(.u()$allCovs, "a0")
  })

  test_that("rxControl() is read the same from a model function and a low-level solve", {
    .fun <- function() {
      ini({
        k <- 0.1
        s <- 1
      })
      model({
        d/dt(a) <- -k * a
        b <- rxControl(maxsteps) + rxControl(simBounds)
        a ~ add(s)
      })
    }
    .low <- rxode2({
      d/dt(a) <- -k * a
      b <- rxControl(maxsteps) + rxControl(simBounds)
    })
    .ui <- .fun()
    .p <- c(k = 0.1)
    .ps <- c(k = 0.1, s = 1, rxerr.a = 0)
    .f <- function(mod, ...) {
      unique(rxSolve(mod, ..., events = et(0:3), maxsteps = 321L, simBounds = FALSE, returnType = "data.frame")$b)
    }
    expect_equal(.f(.fun), 321)
    expect_equal(.f(.ui), 321)
    expect_equal(.f(.ui$simulationIniModel), 321)
    expect_equal(.f(.ui$simulationModel, params = .ps), 321)
    expect_equal(.f(.low, params = .p), 321)
    expect_equal(unique(.low$solve(.p, et(0:3), maxsteps = 321L)[, "b"]), 322, ignore_attr = TRUE)
    # several subjects on several threads
    .m <- rxSolve(.low, .p, et(0:3) |> et(id = 1:20), maxsteps = 321L, cores = 2L, returnType = "data.frame")
    expect_equal(unique(.m$b), 322)
  })
})
