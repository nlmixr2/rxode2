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
    expect_equal(rxode2:::rxNTimeCopies_(), 1L) # nothing is written: one copy
    rxSolve(.model("rate(depot)=R"), .p, .events(-1), cores = 1L)
    expect_equal(rxode2:::rxNTimeCopies_(), 8L)
    rxSolve(.model("dur(depot)=Du"), .p, .events(-2), cores = 1L)
    expect_equal(rxode2:::rxNTimeCopies_(), 8L)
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
    expect_equal(rxode2:::rxNTimeCopies_(), 15L)
    expect_equal(.s$central, .ref)
    for (.i in 1:5) {
      expect_equal(.solve(.shared, 4L)$central, .ref)
    }
  })

  # every simulation of `s` against a solve of its own drawn parameters alone
  .expectEachSim <- function(s, m, ev, ...) {
    .p <- as.data.frame(s$params)
    .s <- as.data.frame(s)
    for (.k in unique(.s$sim.id)) {
      .one <- as.data.frame(rxSolve(m, .p[.p$sim.id == .k, names(.p) != "sim.id", drop = FALSE], ev, ...))
      .got <- .s[.s$sim.id == .k, names(.one)]
      rownames(.got) <- NULL
      expect_equal(.got, .one)
    }
  }

  test_that("each simulation's rows have its own times (#3067)", {
    .m <- rxode2("
      mtime(t1) = 2.5 * exp(eta.t)
      d/dt(x) = -0.1 * x
    ")
    .ev <- et(amt = 100) |> et(c(1, 2, 3, 4))
    .s <- rxWithSeed(1, {
      rxSolve(.m, c(z = 0), .ev, omega = lotri::lotri(eta.t ~ 0.04), nStud = 3, cores = 1L)
    })
    expect_equal(.s$x, 100 * exp(-0.1 * .s$time), tolerance = 1e-4)
    expect_false(isTRUE(all.equal(.s$time[.s$sim.id == 1], .s$time[.s$sim.id == 2])))
  })

  test_that("addDosing rows of each simulation are its own (#3067)", {
    .ev <- et(amt = 100, cmt = "depot", ii = 12, addl = 1) |> et(c(1, 2, 3, 13, 20))
    .evR <- et(amt = 100, rate = -1, cmt = "depot") |> et(c(1, 2, 3, 13, 20))
    .ode <- "
      d/dt(depot) = -1.1*depot
      d/dt(central) = 1.1*depot - 0.15*central
    "
    .cases <- list(
      list(paste0("alag(depot) = 1.5*exp(eta.a)", .ode), .ev),
      list(paste0("rate(depot) = 30*exp(eta.a)", .ode), .evR),
      list(
        paste0("f(depot) = exp(eta.a)\nmtime(t1) = 2.5*exp(eta.a)", .ode),
        et(amt = 100, rate = 20, cmt = "depot") |> et(c(1, 2, 3, 13, 20))
      )
    )
    for (.c in .cases) {
      .m <- rxode2(.c[[1]])
      for (.add in list(NA, TRUE, FALSE, NULL)) {
        .s <- rxWithSeed(3, {
          rxSolve(.m, .c[[2]], omega = lotri::lotri(eta.a ~ 0.09), nStud = 3, addDosing = .add, cores = 1L)
        })
        .expectEachSim(.s, .m, .c[[2]], addDosing = .add, cores = 1L)
      }
    }
  })

  test_that("overlapping modeled infusions keep each simulation's dose rows (#3064, #3067)", {
    .m <- rxode2("
      dur(cen) = 4*exp(eta.a)
      d/dt(cen) = -0.1*cen
    ")
    .d <- data.frame(time = c(0, 2, 4, 12), evid = c(0, 1, 1, 0), amt = c(0, 100, 50, 0), rate = c(0, -2, -2, 0))
    for (.add in list(NA, TRUE, FALSE, NULL)) {
      .s <- rxWithSeed(3, {
        rxSolve(.m, .d, omega = lotri::lotri(eta.a ~ 0.04), nStud = 3, addDosing = .add, cores = 1L)
      })
      .expectEachSim(.s, .m, .d, addDosing = .add, cores = 1L)
      if (isTRUE(.add) || identical(.add, NA)) {
        for (.k in 1:3) {
          expect_equal(.s$amt[.s$sim.id == .k & !is.na(.s$amt) & .s$amt > 0], c(100, 50))
        }
      }
    }
  })

  test_that("a pushed reset has no amount and shifts no other dose (addDosing)", {
    .ode <- "d/dt(a) = -0.1*a\nd/dt(b) = -0.2*b\n"
    .ev <- et(amt = 100, cmt = "a") |> et(time = 3, amt = 70, cmt = "b") |> et(c(0.5, 1, 2.5, 4, 6))
    .d <- as.data.frame(.ev)[, c("time", "evid", "amt", "cmt")]
    .cases <- list(
      list("reset()", data.frame(time = 1, evid = 3, amt = NA, cmt = "a")),
      list("evid_(2, 3, 25, 1, 0, 0, 0, 0)", data.frame(time = 2, evid = 3, amt = NA, cmt = "a")),
      list("evid_(2, 4, 30, 1, 0, 0, 0, 0)", data.frame(time = 2, evid = 4, amt = 30, cmt = "a")),
      list("evid_(2, 1, 30, 1, 0, 0, 0, 0)", data.frame(time = 2, evid = 1, amt = 30, cmt = "a"))
    )
    .m0 <- rxode2(.ode)
    for (.c in .cases) {
      .m <- rxode2(paste0(.ode, "if (t == 1) {\n", .c[[1]], "\n}\n"))
      .dd <- rbind(.d, .c[[2]])
      .dd <- .dd[order(.dd$time), ]
      for (.add in list(TRUE, NA)) {
        .ref <- as.data.frame(rxSolve(.m0, .dd, addDosing = .add))
        for (.cores in c(1L, 4L)) {
          .s <- as.data.frame(rxSolve(.m, data.frame(z = 1:3), .ev, addDosing = .add, cores = .cores))
          for (.k in 1:3) {
            .got <- .s[.s$sim.id == .k, ]
            # a record pushed at a time is after the observation there
            .o <- function(x) x[order(x$time, is.na(x$amt), x$amt), c("time", "amt")]
            expect_equal(.o(.got)$amt, .o(.ref)$amt)
            expect_equal(.o(.got)$time, .o(.ref)$time)
          }
        }
      }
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
