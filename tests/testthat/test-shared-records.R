rxTest({
  # The subjects of an et(id=) group, and the simulations of one subject, start
  # on one copy of the dose and time records.  A modeled rate()/dur() writes the
  # infusion's stop into them

  # own rows for every subject, so nothing is shared
  .own <- function(e, ids) {
    do.call(
      rbind,
      lapply(ids, function(i) {
        .e <- as.data.frame(e)
        .e$id <- i
        .e
      })
    )
  }

  test_that("modeled rate() with et(id=) does not depend on the threads (#3059)", {
    .m <- rxode2("d/dt(central) = -0.15 * central
                  rate(central) = R")
    .ev <- et(amt = 100, rate = -1, cmt = "central") |> et(seq(1, 24, 1))
    .p <- data.frame(id = 1:8, R = 10 + 5 * (1:8))
    .shared <- et(.ev, id = 1:8)
    .one <- rxSolve(.m, .p, .shared, cores = 1L)$central
    expect_equal(.one, rxSolve(.m, .p, .own(.ev, 1:8), cores = 1L)$central)
    # a race: repeated, so that it shows
    for (.i in 1:20) {
      expect_equal(rxSolve(.m, .p, .shared, cores = 4L)$central, .one)
    }
  })

  test_that("each subject of an et(id=) group gets its own modeled infusion stops", {
    .p <- data.frame(id = 1:8, R = 30 + 3 * (1:8), Du = 2 + (1:8) / 9)
    .model <- function(x) {
      rxode2(paste0("R=40;Du=3\n", x, "
        d/dt(depot) = -1.1*depot
        d/dt(central) = 1.1*depot - 0.15*central
      "))
    }
    .events <- function(rate) {
      et(amt = 100, rate = rate, cmt = "depot") |>
        et(seq(1, 40, 3)) |>
        et(id = 1:8)
    }
    rxSolve(.model(""), .p, .events(0), cores = 1L)
    expect_equal(rxNTimeCopies_(), 1L) # nothing is written: one copy
    rxSolve(.model("rate(depot)=R"), .p, .events(-1), cores = 1L)
    expect_equal(rxNTimeCopies_(), 8L)
    rxSolve(.model("dur(depot)=Du"), .p, .events(-2), cores = 1L)
    expect_equal(rxNTimeCopies_(), 8L)
  })

  test_that("simulations of several et(id=) groups use each subject's records", {
    .g1 <- et(amt = 100, cmt = "depot") |> et(c(2, 5, 9))
    .g2 <- et(amt = 60, cmt = "depot") |>
      et(amt = 50, time = 7, cmt = "depot") |>
      et(c(1, 4, 8, 11, 13))
    .shared <- rbind(et(.g1, id = 1:3), et(.g2, id = 4:5))
    .rows <- rbind(.own(.g1, 1:3), .own(.g2, 4:5))
    .m <- rxode2("
      alag(depot) = 0.5*exp(eta.a)
      d/dt(depot) = -1.1*depot
      d/dt(central) = 1.1*depot - 0.15*central
    ")
    .solve <- function(e) {
      rxWithSeed(42, {
        rxSolve(.m, e, omega = lotri::lotri(eta.a ~ 0.09), nStud = 3, cores = 1L)$central
      })
    }
    expect_equal(.solve(.shared), .solve(.rows))
  })

  test_that("own copies of each simulation and group hold that subject's modeled stops", {
    .g1 <- et(amt = 100, rate = -1, cmt = "central") |> et(c(1, 3, 6, 9))
    .g2 <- et(amt = 60, rate = -1, cmt = "central") |>
      et(amt = 50, time = 10, rate = -1, cmt = "central") |>
      et(c(2, 5, 8, 11, 13, 15))
    .shared <- rbind(et(.g1, id = 1:3), et(.g2, id = 4:5))
    .rows <- rbind(.own(.g1, 1:3), .own(.g2, 4:5))
    .m <- rxode2("
      rate(central) = 30*exp(eta.r)
      d/dt(central) = -0.15*central
    ")
    .solve <- function(e, cores) {
      rxWithSeed(42, {
        rxSolve(.m, e, omega = lotri::lotri(eta.r ~ 0.09), nStud = 3, cores = cores)
      })
    }
    .ref <- .solve(.rows, 1L)$central
    .s <- .solve(.shared, 1L)
    expect_equal(rxNTimeCopies_(), 15L)
    expect_equal(.s$central, .ref)
    for (.i in 1:5) {
      expect_equal(.solve(.shared, 4L)$central, .ref)
    }
  })

  test_that("a saved state of several simulations is refused", {
    .m <- rxode2("d/dt(central) = -0.15 * central")
    .ev <- et(amt = 100) |> et(1:5)
    rxSolve(.m, data.frame(z = 1:2), .ev, cores = 1L, .setupOnly = 1L)
    .f <- tempfile(fileext = ".rxbin")
    rxSaveState(.f)
    rxSolveFree()
    expect_error(rxLoadState(.f), "several simulations")
    rxSolveFree()
    expect_equal(rxSolve(.m, .ev)$central, 100 * exp(-0.15 * (1:5)), tolerance = 1e-6)
  })
})
