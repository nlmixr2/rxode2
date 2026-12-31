rxTest({
  # the model, the solves and the reference: helper-adjoint-pairs.R (its functions read the model from .harness)
  .harness <- .adjPairsHarness()
  list2env(as.list(.harness, all.names = TRUE), environment())

  # pair rows of a model whose period keeps a combination of its states
  .runKept <- function(f, ini, ev, p = .p3[1, ], ...) {
    .h <- .adjPairsHarness(f, ini)
    suppressWarnings(.h$.run(.h$.mk(), p, ev, ...))
  }

  test_that("steady-state doses (ss = 1 bolus, infusion, continuous infusion): the period's pair quadrature", {
    .M <- .mk()
    .obs <- list(c(0.5, 1, 2, 4, 6, 8, 12, 16), c(0, 0.25, 2, 4, 5, 9, 12, 14), c(1, 3, 4, 7, 10, 13, 20))
    .mkEvO <- function(dose) .mkEv(dose, .obs) # (subject 2 also observed at 0)
    # bolus at the window start, with later doses (addl); subject 2 observes at the dose time
    .evB <- .mkEvO(function(.i) et(amt = 100, cmt = "depot", ii = c(12, 8, 24)[.i], ss = 1, addl = c(1, 2, 0)[.i]))
    .rB <- .run(.M, .p3, .evB)
    .expectPairs(.rB)
    .rB4 <- .run(.M, .p3, .evB, cores = 4L)
    expect_identical(.rB4$pair, .rB$pair)
    # a steady-state dose after a first dose (between observations: the state is replaced there)
    .evI <- .mkEvO(function(.i) {
      et(amt = 50, cmt = "depot") |> et(time = c(3, 4.5, 7)[.i], amt = 100, cmt = "depot", ii = 12, ss = 1)
    })
    .expectPairs(.run(.M, .p3, .evI))
    # infusion with a duration shorter than ii, into the central compartment
    .evF <- .mkEvO(function(.i) et(amt = 100, rate = c(50, 25, 100)[.i], cmt = "central", ii = 12, ss = 1))
    .expectPairs(.run(.M, .p3, .evF))
    # continuous infusion (amt = 0, rate > 0)
    .evC <- .mkEvO(function(.i) et(amt = 0, rate = c(10, 5, 20)[.i], cmt = "central", ss = 1))
    .expectPairs(.run(.M, .p3, .evC))
    # a steady-state dose at the last observation's time
    .evL <- .mkEvO(function(.i) {
      et(amt = 50, cmt = "depot") |> et(time = c(16, 14, 20)[.i], amt = 100, cmt = "depot", ii = 12, ss = 1)
    })
    .expectPairs(.run(.M, .p3, .evL))
    # several steady states in one subject, each with its own regimen: bolus, then infusion, then continuous
    .evM <- .mkEvO(function(.i) {
      et(amt = 100, cmt = "depot", ii = 12, ss = 1) |>
        et(time = c(5, 6, 8)[.i], amt = 60, rate = 30, cmt = "central", ii = 8, ss = 1) |>
        et(time = c(11, 10, 15)[.i], amt = 0, rate = 7, cmt = "central", ss = 1)
    })
    .rM <- .run(.M, .p3, .evM)
    .expectPairs(.rM)
    expect_identical(.run(.M, .p3, .evM, cores = 4L)$pair, .rM$pair)
  })

  test_that("steady-state boluses at two times of a subject: each steady state has its own dose", {
    .M <- .mk()
    .ev <- .mkEv(function(.i) {
      et(amt = 100, cmt = "depot", ii = 24, ss = 1) |>
        et(time = c(9, 10, 11)[.i], amt = 100, cmt = "depot", ii = 12, ss = 1)
    })
    .expectPairs(.run(.M, .p3, .ev))
  })

  test_that("steady-state doses into a lagged compartment: the period from the state before the dose lands", {
    # an infusion into the lagged compartment: it runs on [lag, lag + dur) of the period (and wraps past ii)
    .Mc <- .mk("alag(central) = 0.8")
    .evF <- .mkEv(function(.i) et(amt = 100, rate = c(50, 25, 100)[.i], cmt = "central", ii = 12, ss = 1))
    .rF <- suppressWarnings(.run(.Mc, .p3, .evF))
    .expectPairs(.rF)
    expect_identical(suppressWarnings(.run(.Mc, .p3, .evF, cores = 4L))$pair, .rF$pair)
    .expectPairs(suppressWarnings(.run(
      .Mc,
      .p3,
      .mkEv(function(.i) et(amt = 115, rate = 10, cmt = "central", ii = 12, ss = 1))
    )))
    .expectPairs(suppressWarnings(.run(
      .Mc,
      .p3,
      .mkEv(function(.i) {
        et(amt = 50, cmt = "depot") |>
          et(time = c(3, 4.5, 7)[.i], amt = 100, rate = 40, cmt = "central", ii = 12, ss = 1)
      })
    )))
    .expectPairs(suppressWarnings(.run(
      .Mc,
      .p3,
      .mkEv(function(.i) et(amt = 0, rate = c(10, 5, 20)[.i], cmt = "central", ss = 1))
    )))
    # a bolus into the lagged compartment: flow lag, the dose, flow ii - lag
    .Md <- .mk("alag(depot) = 0.5")
    .expectPairs(suppressWarnings(.run(
      .Md,
      .p3,
      .mkEv(function(.i) {
        et(amt = 100, cmt = "depot", ii = c(12, 8, 24)[.i], ss = 1, addl = c(1, 2, 0)[.i])
      })
    )))
    .expectPairs(suppressWarnings(.run(
      .Md,
      .p3,
      .mkEv(function(.i) {
        et(amt = 50, cmt = "depot") |> et(time = c(3, 4.5, 7)[.i], amt = 100, cmt = "depot", ii = 12, ss = 1)
      })
    )))
    .expectPairs(suppressWarnings(.run(
      .Md,
      .p3,
      .mkEv(function(.i) et(amt = 100, rate = 50, cmt = "depot", ii = 12, ss = 1))
    )))
    # ss = 3 (`sweepLagSs` of .rxAdjointDoseFixes() covers it too): a bolus and an infusion after a first dose
    .expectPairs(suppressWarnings(.run(
      .Md,
      .p3,
      .mkEv(function(.i) {
        et(amt = 50, cmt = "depot") |> et(time = c(3, 4.5, 7)[.i], amt = 100, cmt = "depot", ii = 12, ss = 3)
      })
    )))
    .expectPairs(suppressWarnings(.run(
      .Mc,
      .p3,
      .mkEv(function(.i) {
        et(amt = 50, cmt = "depot") |>
          et(time = c(3, 4.5, 7)[.i], amt = 100, rate = 40, cmt = "central", ii = 12, ss = 3)
      })
    )))
  })

  test_that("ss = 2 doses: the added regimen's own steady state", {
    .M <- .mk()
    # a bolus regimen added on what a first dose left: between observations, at one, at the last one
    .evB <- .mkEv(function(.i) {
      et(amt = 100, cmt = "depot") |> et(time = c(3, 4, 20)[.i], amt = 50, cmt = "depot", ii = c(12, 8, 24)[.i], ss = 2)
    })
    .rB <- .run(.M, .p3, .evB)
    .expectPairs(.rB)
    expect_identical(.run(.M, .p3, .evB, cores = 4L)$pair, .rB$pair)
    # an infusion regimen added on a steady state (ss = 1, then ss = 2 at the same time, as NONMEM data do)
    .evI <- .mkEv(function(.i) {
      et(amt = 100, cmt = "depot", ii = 12, ss = 1) |>
        et(time = c(0, 0, 5)[.i], amt = 60, rate = 30, cmt = "central", ii = c(12, 8, 12)[.i], ss = 2)
    })
    .expectPairs(.run(.M, .p3, .evI))
  })

  test_that("an ss = 2 dose under a bioavailability that reads the directions", {
    .Mf <- .mk("f(depot) = exp(0.5*eka - 0.3*ecl*ecl)")
    .ev2 <- et(amt = 100, cmt = "depot") |>
      et(time = 6, amt = 50, cmt = "depot", ii = 12, ss = 2) |>
      et(c(1, 4, 8, 12))
    .expectPairs(.run(.Mf, .p3[1, ], .ev2))
  })
  test_that("steady-state infusions whose rate or duration reads the directions: the stop inside the period moves", {
    .ff <- "f(central) = exp(-0.1 + 0.3*eka - 0.2*ecl + 0.1*eka*ecl + 0.2*eka*eka)"
    .mod <- "exp(%s + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .obs <- c(0.5, 1, 2.7, 4, 6.1, 8, 12, 13, 16, 22)
    .M <- .mk(.ff)
    .Mr <- .mk(c(.ff, sprintf("rate(central) = %s", sprintf(.mod, "3"))))
    .Md <- .mk(c(.ff, sprintf("dur(central) = %s", sprintf(.mod, "0.7"))))
    for (.ss in 1:2) {
      # (ss = 2: on the remains of a first bolus)
      .ev <- function(rate = 0, dur = 0, ii = 12) {
        .d <- data.frame(
          time = 3 * (.ss - 1),
          evid = 1,
          amt = 100,
          cmt = "central",
          rate = rate,
          dur = dur,
          ii = ii,
          ss = .ss
        )
        .b <- data.frame(time = 0, evid = 1, amt = 40, cmt = "central", rate = 0, dur = 0, ii = 0, ss = 0)
        .o <- data.frame(time = .obs, evid = 0, amt = 0, cmt = "central", rate = 0, dur = 0, ii = 0, ss = 0)
        .d <- rbind(if (.ss == 2) .b, .d, .o)
        cbind(id = 1, .d[order(.d$time, -.d$evid), ])
      }
      # a fixed rate (the duration scales with f), a fixed duration (the rate does), modeled rate() and dur() with f()
      .r <- .run(.M, .p3[1, ], .ev(rate = 40))
      .expectPairs(.r)
      expect_identical(.run(.M, .p3[1, ], .ev(rate = 40), cores = 4L)$pair, .r$pair)
      .expectPairs(.run(.M, .p3[1, ], .ev(dur = 3)))
      .expectPairs(.run(.Mr, .p3[1, ], .ev(rate = -1)))
      .expectPairs(.run(.Md, .p3[1, ], .ev(rate = -2)))
      # longer than ii: earlier infusions still run at the dose and stop after it
      .expectPairs(.run(.M, .p3[1, ], .ev(rate = 20, ii = 1.9)))
    }
  })
  test_that("lagged steady-state infusions: the start and the stop move inside the period", {
    .ff <- "f(central) = exp(-0.1 + 0.3*eka - 0.2*ecl + 0.1*eka*ecl)"
    .obs <- c(0.5, 1, 2.7, 4, 6.1, 8, 12, 13, 16, 22)
    .ev <- function(ss, ii, rate) {
      .d <- data.frame(time = c(0, 3), evid = 1, amt = c(40, 100), cmt = "central")
      .d <- cbind(.d, rate = c(0, rate), ii = c(0, ii), ss = c(0, ss))
      .o <- data.frame(time = .obs, evid = 0, amt = 0, cmt = "central", rate = 0, ii = 0, ss = 0)
      .d <- rbind(.d, .o)
      cbind(id = 1, .d[order(.d$time, -.d$evid), ])
    }
    .M <- .mk(c(.ff, "alag(central) = exp(-0.4 + 0.2*eka + 0.1*eka*ecl)"))
    # a lag of more than one interval, a modeled duration
    .Md <- .mk(c(.ff, "alag(central) = 4.3*exp(0.2*eka)", "dur(central) = exp(0.7 + 0.4*eka - 0.2*ecl)"))
    # a modeled duration longer than ii
    .Ml <- .mk(c(.ff, "alag(central) = 0.7*exp(0.2*eka)", "dur(central) = exp(1.5 + 0.3*eka - 0.2*ecl)"))
    # a constant lag time
    .Mc <- .mk(c(.ff, "alag(central) = 0.7"))
    for (.ss in 1:3) {
      .expectPairs(.run(.M, .p3[1, ], .ev(.ss, 12, 40)))
      .expectPairs(.run(.Md, .p3[1, ], .ev(.ss, 3.5, -2)))
      .expectPairs(.run(.Mc, .p3[1, ], .ev(.ss, 12, 40)))
      .expectPairs(.run(.Ml, .p3[1, ], .ev(.ss, 3.5, -2)))
    }
  })
  test_that("a steady-state infusion that lasts exactly ii has its pair rows when its duration moves", {
    .M <- .mk("f(central) = exp(0.3*eka)")
    .ev <- et(amt = 100, rate = 100 * exp(-0.03) / 6, cmt = "central", ii = 6, ss = 1) |> et(c(1, 4, 8, 11))
    .p <- .p3[1, ]
    .p$eka <- -0.1
    .expectPairs(.run(.M, .p, .ev), 1e-6)
    .expectPairs(.run(.M, .p, .ev, method = "dop853s"), 1e-7)
  })
  test_that("a multiply record on a lagged compartment whose lag gradient is 0 at the record (no lag rows formed), and one with a bioavailability as well", {
    .evM <- function(cmt, mcmt = cmt, tm = 2.5) {
      .d <- rbind(
        data.frame(time = c(0.5, 1, 2, 4, 6.2, 8, 12, 16), evid = 0, amt = 0, cmt = "central"),
        data.frame(time = 0, evid = 1, amt = 100, cmt = cmt),
        data.frame(time = tm, evid = 6, amt = 0.6, cmt = mcmt)
      )
      cbind(id = 1, .d[order(.d$time, -.d$evid), ])
    }
    # the lag reads eka structurally, but its gradient is 0 at tv = 3 (the correction of the record is nothing, not stale memory)
    .M0 <- .mk("alag(depot) = 0.5 + eka*(tv - 3)")
    .expectPairs(.run(.M0, .p3[1, ], .evM("depot", tm = 1.5)))
    .expectPairs(.run(.M0, .p3[1, ], .evM("depot", tm = 4)))
    # two such records one after the other
    .ev2 <- rbind(.evM("depot", tm = 1.5), data.frame(id = 1, time = 3, evid = 6, amt = 0.8, cmt = "depot"))
    .expectPairs(.run(.M0, .p3[1, ], .ev2[order(.ev2$time, -.ev2$evid), ]))
    # a multiply record whose compartment has both a bioavailability and a lag time that read a direction
    .Mfl <- .mk(c("alag(depot) = exp(-0.7 + 0.4*eka - 0.2*ecl)", "f(depot) = exp(0.3*eka - 0.2*ecl)"))
    .expectPairs(.run(.Mfl, .p3[1, ], .evM("depot", tm = 4)))
    .Ml <- .mk("alag(depot) = exp(-0.7 + 0.4*eka - 0.2*ecl)")
    .expectPairs(.run(.Ml, .p3[1, ], .evM("depot", tm = 4)))
  })

  test_that("a replace record on a compartment whose lag time (and bioavailability) reads a direction moves with it", {
    .evR <- function(cmt, rate = 0, tm = 4, amt = 30) {
      .d <- rbind(
        data.frame(time = c(0.5, 1, 2, 4.1, 6.2, 8, 12, 16), evid = 0, amt = 0, cmt = "central", rate = 0),
        data.frame(time = 0, evid = 1, amt = 100, cmt = cmt, rate = rate),
        data.frame(time = tm, evid = 5, amt = amt, cmt = cmt, rate = 0)
      )
      cbind(id = 1, .d[order(.d$time, -.d$evid), ])
    }
    .lag <- "alag(%s) = exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .bio <- "f(%s) = exp(0.3*eka - 0.2*ecl + 0.1*eka*ecl)"
    for (.c in c("depot", "central")) {
      for (.M in list(.mk(sprintf(.lag, .c)), .mk(c(sprintf(.lag, .c), sprintf(.bio, .c))))) {
        # after a bolus, inside an infusion and after it; a replace with 0
        .expectPairs(.run(.M, .p3[1, ], .evR(.c)))
        .expectPairs(.run(.M, .p3[1, ], .evR(.c, rate = 20)))
        .expectPairs(.run(.M, .p3[1, ], .evR(.c, rate = 60)))
        .expectPairs(.run(.M, .p3[1, ], .evR(.c, amt = 0)))
      }
    }
    # f() reading a covariate interpolated in time: the replaced value is composed along the lag, as a bolus is
    .ev <- .evR("depot")
    .ev$WT <- 60 + 3 * .ev$time
    .Mw <- .mk(c(sprintf(.lag, "depot"), "f(depot) = exp(0.3*eka - 0.2*ecl)*(1+0.05*WT)"))
    .expectPairs(suppressWarnings(.run(.Mw, .p3[1, ], .ev, covsInterpolation = "linear")))
  })

  test_that("a state that keeps its parameter-dependent initial value at a steady state: its second derivatives count", {
    .fb <- c(
      depot = "-exp(tka+eka)*depot",
      central = "exp(tka+eka)*depot*base - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))",
      base = "0"
    )
    .obs <- c(1, 4, 8, 12)
    .evs <- list(
      et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs),
      et(amt = 50, cmt = "depot") |> et(time = 3, amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs),
      et(amt = 50, cmt = "depot") |> et(time = 3, amt = 100, cmt = "depot", ii = 12, ss = 2) |> et(.obs),
      et(amt = 100, rate = 50, cmt = "depot", ii = 12, ss = 1) |> et(.obs)
    )
    for (.ini in c("exp(0.3 + ecl)", "exp(0.3 + ecl*eka + 0.5*eka)")) {
      for (.ev in .evs) {
        .expectPairs(.runKept(.fb, c(base = .ini), .ev))
      }
    }
    # ss = 3 starts from the state it finds: the kept value is the one before the record
    .ev3s <- data.frame(time = c(0, 3, .obs), evid = c(1, 1, 0, 0, 0, 0), amt = c(50, 100, 0, 0, 0, 0))
    .ev3s <- cbind(
      .ev3s,
      cmt = c("depot", "depot", rep("central", 4)),
      ii = c(0, 12, 0, 0, 0, 0),
      ss = c(0, 3, 0, 0, 0, 0)
    )
    .ev3s <- .ev3s[order(.ev3s$time), ]
    .expectPairs(.runKept(.fb, c(base = "exp(0.3 + ecl)"), .ev3s))
    .ev3s <- rbind(.ev3s, data.frame(time = 2, evid = 6, amt = 1.7, cmt = "base", ii = 0, ss = 0))
    .ev3s <- .ev3s[order(.ev3s$time), ]
    .expectPairs(.runKept(.fb, c(base = "exp(0.3 + ecl)"), .ev3s))
    # a constant initial value has no term
    .expectPairs(.runKept(.fb, c(base = "1.3"), .evs[[1]]))
  })

  test_that("a closed pair of states keeps its total at a steady state", {
    # (the total is the initial value of one of them; the period's I - M is singular, with no zero row or column)
    .fr <- c(
      depot = "-exp(tka+eka)*depot",
      central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*central*(1 + 0.02*free)",
      free = "-0.01*exp(0.3*eka)*central*free + 0.2*exp(0.2*ecl)*bound",
      bound = "0.01*exp(0.3*eka)*central*free - 0.2*exp(0.2*ecl)*bound"
    )
    .ev <- et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(c(1, 4, 8, 12))
    .expectPairs(.runKept(.fr, c(free = "exp(1 + ecl + 0.5*eka)"), .ev), 1e-7)
  })

  test_that("a constant state next to a steady-state infusion whose modifiers read the directions", {
    .fb <- c(
      depot = "-exp(tka+eka)*depot",
      central = "exp(tka+eka)*depot*base - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))",
      base = "0"
    )
    .ev <- et(amt = 100, rate = 50, cmt = "depot", ii = 12, ss = 1) |> et(c(1, 4.3, 8, 11))
    .h <- .adjPairsHarness(.fb, c(base = "exp(0.3 + ecl)"))
    for (.x in list(
      "f(depot) = exp(0.3*eka - 0.2*ecl)",
      c("f(depot) = exp(0.3*eka)", "alag(depot) = exp(-0.4 + 0.2*ecl)")
    )) {
      .expectPairs(suppressWarnings(.h$.run(.h$.mk(.x), .p3[1, ], .ev)))
    }
  })

  test_that("a conserved total whose weights read the directions, and states next to it", {
    # free is a concentration, bound an amount: free * V + bound keeps its start, V reads both directions
    .v <- "exp(0.4 + 0.3*eka + 0.2*ecl)"
    .fw <- c(
      depot = "-exp(tka+eka)*depot",
      central = paste0(
        "exp(tka+eka)*depot - exp(tcl+ecl-tv)*central - 0.01*central*free*",
        .v,
        " + 0.2*exp(0.2*ecl)*bound"
      ),
      free = paste0("-0.01*central*free + 0.2*exp(0.2*ecl)*bound/(", .v, ")"),
      bound = paste0("0.01*central*free*", .v, " - 0.2*exp(0.2*ecl)*bound")
    )
    .ini <- c(free = "exp(1 + ecl + 0.5*eka)")
    .obs <- c(1, 4, 8, 12)
    .bolus <- et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs)
    .cont <- et(amt = 0, rate = 5, cmt = "depot", ss = 1) |> et(.obs)
    .expectPairs(.runKept(.fw, .ini, .bolus), 1e-6)
    .expectPairs(.runKept(.fw, .ini, .cont), 1e-6)
    # an infusion whose stop moves inside every period of the search
    .inf <- et(amt = 100, rate = 50, cmt = "depot", ii = 12, ss = 1) |> et(c(1, 4.3, 8, 11))
    .h <- .adjPairsHarness(.fw, .ini)
    .expectPairs(suppressWarnings(.h$.run(.h$.mk("f(depot) = exp(0.3*eka - 0.2*ecl)"), .p3[1, ], .inf)), 1e-6)
    # after a first dose: the bound part starts the search from its value before the record
    for (.ss in 1:2) {
      .later <- et(amt = 50, cmt = "depot") |> et(time = 3, amt = 100, cmt = "depot", ii = 12, ss = .ss) |> et(.obs)
      .expectPairs(.runKept(.fw, .ini, .later), 1e-6)
    }
    # a constant state under a continuous infusion
    .fb <- c(
      depot = "-exp(tka+eka)*depot",
      central = "exp(tka+eka)*depot*base - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))",
      base = "0"
    )
    .expectPairs(.runKept(.fb, c(base = "exp(0.3 + ecl)"), .cont), 1e-6)
  })

  test_that("a conserved total whose weights read a parameter without tangents in the layout", {
    .fw <- c(
      depot = "-exp(tka+eka)*depot",
      central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*central - 0.01*central*free*exp(tv) + 0.2*bound",
      free = "-0.01*central*free + 0.2*bound/exp(tv)",
      bound = "0.01*central*free*exp(tv) - 0.2*bound"
    )
    .h <- .adjPairsHarness(.fw, c(free = "exp(1 + ecl)"), theta = "tv")
    .M <- .h$.mk()
    .obs <- c(1, 4, 8, 12)
    for (.ev in list(
      et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs),
      et(amt = 0, rate = 5, cmt = "depot", ss = 1) |> et(.obs)
    )) {
      .r <- suppressWarnings(.h$.run(.M, .p3[1, ], .ev))
      expect_identical(length(.r$pair[[1]]), 6L)
      .expectPairs(.r, 1e-6)
    }
  })

  test_that("an infusion that is not the steady state's own, in a subject with steady-state infusions", {
    .M <- .mk(c(
      "f(central) = exp(-0.1 + 0.3*eka - 0.2*ecl + 0.1*eka*ecl)",
      "rate(central) = exp(3 + 0.4*eka - 0.2*ecl)"
    ))
    # a plain infusion, a steady-state one, a second steady state, a plain one after it
    .ev <- function(at = c(0, 14, 30, 44), ss = c(0, 1, 1, 0), obs = c(1, 4, 8, 17, 22, 33, 40, 47, 56)) {
      .d <- data.frame(time = at, evid = 1, amt = 100, cmt = "central", rate = -1, ii = 12 * ss, ss = ss)
      .o <- data.frame(time = obs, evid = 0, amt = 0, cmt = "central", rate = 0, ii = 0, ss = 0)
      .d <- rbind(.d, .o)
      cbind(id = 1, .d[order(.d$time, -.d$evid), ])
    }
    .r <- .run(.M, .p3[1, ], .ev())
    .expectPairs(.r)
    expect_identical(.run(.M, .p3[1, ], .ev(), cores = 4L)$pair, .r$pair)
    .expectPairs(.run(.M, .p3[1, ], .ev(ss = c(0, 2, 1, 0))))
    .expectPairs(.run(.M, .p3[1, ], .ev(ss = c(1, 0, 2, 0))))
  })

  test_that("a classic record with a covariate that changes before it lands: NA rows, not the forward solve's error", {
    .h <- .adjPairsHarness(c(
      depot = "-exp(tka+eka)*depot",
      central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*WT*central*(1 + central/(50 + central))"
    ))
    .M <- .h$.mk("alag(central) = exp(-0.7 + 0.4*eka - 0.2*ecl)", third = FALSE)
    .o <- c(1, 4, 6, 8)
    .e <- data.frame(time = c(3, .o), evid = c(210, rep(0, 4)), amt = c(40, rep(0, 4)), ii = c(5, rep(0, 4)))
    .e <- .e[order(.e$time), ]
    .e$cmt <- "central"
    for (.m in c("liblsodaadj", "dop853s")) {
      .e$WT <- 1
      .expectPairs(.h$.run(.M, .p3[1, ], .e, fd = TRUE, method = .m), 1e-7)
      .e$WT <- 0.7 + 0.09 * .e$time
      .r <- suppressWarnings(.h$.run(.M, .p3[1, ], .e, fd = TRUE, method = .m, covsInterpolation = "linear"))
      expect_true(all(is.na(.r$pair[[1]])))
    }
  })

  test_that("a steady-state bolus whose f() reads the time of an earlier dose", {
    .o <- c(1, 4, 6, 8)
    .e <- data.frame(time = c(0, 3, .o), evid = c(1, 1, rep(0, 4)), amt = c(26, 34, rep(0, 4)), cmt = "central")
    .e$ii <- ifelse(.e$amt == 34, 5.9, 0)
    .e$ss <- as.numeric(.e$ii > 0)
    .e <- .e[order(.e$time, .e$evid == 0), ]
    for (.x in c("tfirst()", "tafd()", "tad()")) {
      .M <- .mk(c(
        "alag(central) = exp(-0.7 + 0.4*eka)",
        sprintf("f(central) = exp(0.5*eka)*(1 + 0.03*%s*exp(ecl))", .x)
      ))
      .expectPairs(.run(.M, .p3[1, ], .e))
      .expectPairs(.run(.M, .p3[1, ], .e, method = "dop853s"), 1e-7)
      # (before that dose has landed: the steady state has the first one)
      .e1 <- .e
      .e1$time[.e1$amt == 34] <- 0.4
      .expectPairs(.run(.M, .p3[1, ], .e1))
    }
  })

  test_that("a stop that moves without a lag, under equations that read a covariate in time", {
    .h <- .adjPairsHarness(c(
      depot = "-exp(tka+eka)*depot",
      central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*WT*central*(1 + central/(50 + central))"
    ))
    .M <- .h$.mk("f(central) = exp(0.5*eka)*(0.8 + 0.2*WT*exp(ecl))", third = FALSE)
    .o <- c(0.7, 2.44, 4.71, 6.33, 9.1)
    for (.ss in 0:1) {
      .e <- data.frame(time = c(0.5, .o), evid = c(1, rep(0, 5)), amt = c(99, rep(0, 5)), rate = c(27, rep(0, 5)))
      .e$ii <- c(3.5 * .ss, rep(0, 5))
      .e$ss <- c(.ss, rep(0, 5))
      .e$cmt <- "central"
      .e$WT <- c(0.7, 1.1, 0.8, 1.2, 0.9, 1)
      for (.i in c("linear", "locf")) {
        for (.m in c("liblsodaadj", "dop853s", "radauiia5s")) {
          .r <- suppressWarnings(.h$.run(.M, .p3[1, ], .e, fd = TRUE, method = .m, covsInterpolation = .i))
          .expectPairs(.r, 1e-6)
        }
      }
    }
    # (the row of this stop is after the observation at 4.71 in the data, and before it with this f())
    .e$ii <- .e$ss <- 0
    .e$rate <- c(23.2, rep(0, 5))
    for (.m in c("liblsodaadj", "dop853s")) {
      .r <- suppressWarnings(.h$.run(.M, .p3[1, ], .e, fd = TRUE, method = .m, covsInterpolation = "locf"))
      .expectPairs(.r, 1e-6)
    }
    # a modeled duration: the row of its stop has the covariates of its dose
    .M <- .h$.mk("dur(central) = exp(0.6 + 0.3*eka - 0.2*ecl)", third = FALSE)
    .e$rate <- c(-2, rep(0, 5))
    for (.i in c("linear", "locf", "nocb", "midpoint")) {
      for (.m in c("liblsodaadj", "dop853s")) {
        .r <- suppressWarnings(.h$.run(.M, .p3[1, ], .e, fd = TRUE, method = .m, covsInterpolation = .i))
        .expectPairs(.r, 1e-6)
      }
    }
  })

  test_that("a classic record under equations that read the time", {
    .h <- .adjPairsHarness(c(
      depot = "-exp(tka+eka)*depot",
      central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))*(1 + 0.2*cos(0.5*t)*exp(ecl))"
    ))
    .M <- .h$.mk("alag(central) = exp(-0.7 + 0.4*eka - 0.2*ecl)", third = FALSE)
    .o <- c(1, 4, 6, 8)
    for (.s in c(210, 220)) {
      .e <- data.frame(time = c(3, .o), evid = c(.s, rep(0, 4)), amt = c(40, rep(0, 4)), ii = c(5, rep(0, 4)))
      .e <- .e[order(.e$time), ]
      .e$cmt <- "central"
      .expectPairs(.h$.run(.M, .p3[1, ], .e, fd = TRUE), 1e-7)
      .expectPairs(.h$.run(.M, .p3[1, ], .e, fd = TRUE, method = "dop853s"), 1e-7)
    }
  })

  test_that("an initial value that reads a covariate: the value the solve's search starts from", {
    .fb <- c(
      depot = "-exp(tka+eka)*depot",
      central = "exp(tka+eka)*depot*base - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))",
      base = "0"
    )
    .fr <- c(
      depot = "-exp(tka+eka)*depot",
      central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*central - 0.01*central*free + 0.2*bound",
      free = "-0.01*central*free + 0.2*bound",
      bound = "0.01*central*free - 0.2*bound"
    )
    # (no observation before the record at 3: the initial values at the subject's start are not this rule's; `free`
    # reads both directions: a tangent that starts from zero is not the forward solve's own there, #2977)
    .obs <- c(4, 6, 8, 12)
    for (.t in c(0, 3)) {
      .ev <- et(time = .t, amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs)
      if (.t > 0) {
        .ev <- .ev |> et(amt = 50, cmt = "depot")
      }
      .ev <- as.data.frame(.ev)
      .ev$WT <- 1 + 0.25 * .ev$time
      .expectPairs(.runKept(.fb, c(base = "WT*exp(0.3 + ecl)"), .ev), 1e-6)
      .expectPairs(.runKept(.fr, c(free = "WT*exp(1 + ecl + 0.5*eka)"), .ev), 1e-6)
    }
  })

  test_that("a state without a steady state: the pair rows of the periods that the solve took", {
    .ev <- et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(c(1, 4, 8, 12))
    # inflow from a state, from parameters, from neither; a dose into a state that keeps its value
    for (.in in list(c(auc = "central"), c(clk = "exp(0.1 + ecl)"), c(clk = "0.5"))) {
      .expectPairs(.runKept(c(.f, .in), character(0), .ev, maxSS = 100L), 1e-7)
    }
    .evK <- et(amt = 1, cmt = "base", ii = 12, ss = 1) |> et(c(1, 4, 8, 12))
    .expectPairs(.runKept(c(.f, base = "0"), c(base = "exp(ecl)"), .evK, maxSS = 100L), 1e-7)
  })

  test_that("steady states on a layout that carries each mixed second-order tangent once", {
    .M <- .mk(
      c(
        "alag(central) = exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)",
        "f(central) = exp(0.5*eka - 0.3*ecl*ecl + 0.2*eka*ecl)"
      ),
      sym = TRUE
    )
    for (.a in list(list(rate = 20), list(dur = 2), list())) {
      for (.ss in 1:2) {
        .ev <- do.call(et, c(list(amt = 50, cmt = "central", ii = 8, ss = .ss, time = 3), .a)) |>
          et(amt = 100, cmt = "depot") |>
          et(c(1, 4, 6, 8, 12))
        .expectPairs(.run(.M, .p3[1, ], .ev))
        .expectPairs(.run(.M, .p3[1, ], .ev, method = "dop853s"), 1e-7)
      }
    }
  })

  test_that("a state that keeps its value from before a steady state that lands later as a whole", {
    .f <- c(
      depot = "-exp(tka+eka)*depot",
      central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))"
    )
    .e <- data.frame(time = c(0, 3, 1, 4, 6, 9), evid = c(1, 110, 0, 0, 0, 0), amt = c(100, 60, 0, 0, 0, 0))
    .e$ii <- c(0, 6, 0, 0, 0, 0)
    .e$cmt <- ifelse(.e$evid == 0, "central", "depot")
    .e <- .e[order(.e$time), ]
    .run1 <- function(h, extra, ev, tolerance) {
      .M <- h$.mk(extra, third = FALSE)
      for (.m in c("liblsodaadj", "dop853s", "radauiia5s")) {
        .expectPairs(h$.run(.M, .p3[1, ], ev, fd = TRUE, method = .m), tolerance)
      }
    }
    .lag <- "alag(depot) = exp(-0.7 + 0.4*eka)"
    .run1(.adjPairsHarness(c(.f, base = "0"), c(base = "exp(0.3 + ecl)")), .lag, .e, 1e-6)
    # a pair of states that keeps its total and moves until the record lands
    .f <- c(.f, a = "-exp(ecl)*a + 0.3*exp(eka)*b", b = "exp(ecl)*a - 0.3*exp(eka)*b")
    .run1(.adjPairsHarness(.f, c(a = "exp(1 + ecl + 0.5*eka)", b = "exp(0.5*eka - 0.3*ecl)")), .lag, .e, 1e-6)
    # a compartment that is switched off
    .o <- .e[c(1, 3, 3:6), ]
    .o[2, ] <- list(2, 2, 0, 0, "-depot")
    .o$evid[.o$evid == 110] <- 210
    .o$cmt[.o$evid == 210] <- "central"
    .run1(.harness, "alag(central) = exp(-0.7 + 0.4*eka)", .o[order(.o$time), ], 1e-6)
  })
  test_that("a steady-state infusion whose lag is a whole number of intervals", {
    .e <- .doseObs(data.frame(time = 0, evid = 1, amt = 40, rate = 20, ii = 6, ss = 1, cmt = "central"))
    .p <- transform(.p3[1, ], eka = 0, ecl = 0)
    for (.l in c("6*exp(0.1*eka)", "6 + 0.5*eka^2")) {
      .M <- .mk(sprintf("alag(central) = %s", .l))
      for (.m in c("liblsodaadj", "dop853s")) {
        .expectPairs(.run(.M, .p, .e, method = .m))
      }
    }
  })

  test_that("an observation written before a steady-state dose at the last time", {
    .M <- .mk("f(central) = exp(0.5*eka - 0.3*ecl*ecl)")
    for (.ss in 1:2) {
      .e <- data.frame(
        time = c(0, 1, 4, 6, 6),
        evid = c(1, 0, 0, 0, 1),
        amt = c(40, 0, 0, 0, 40),
        ii = c(0, 0, 0, 0, 8),
        ss = c(0, 0, 0, 0, .ss),
        cmt = c("depot", rep("central", 4))
      )
      for (.m in c("liblsodaadj", "dop853s")) {
        .expectPairs(.run(.M, .p3[1, ], .e, method = .m, tieOrder = "data"))
      }
    }
  })
})
