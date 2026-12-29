rxTest({
  # A steady-state search starts from the initial conditions (ss = 3: from the current state).  A state with d/dt() = 0 keeps
  # that start through every period, and a slow one keeps part of it, so dY_ss/dp has a dx0/dp term.
  .txt <- function(dBase, extra = "") {
    paste0(
      "d/dt(depot) = -ka*depot\n",
      "d/dt(central) = ka*depot*base - k*central*(1 + central/(50 + central))\n",
      "d/dt(base) = ",
      dBase,
      "\nbase(0) = exp(tb)",
      extra
    )
  }
  .const <- .txt("0")
  .p <- c(ka = 1.2, k = 0.3, tb = 0.3)
  .obs <- c(1, 4, 8, 12)
  .meths <- c("liblsodaadj", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s")

  .check <- function(txt, p, evs, meths = .meths, tol = 1e-5, maxSS = 5000) {
    for (.nm in names(evs)) {
      .ref <- .adjFd(txt, evs[[.nm]], p)
      for (.m in meths) {
        .a <- rxSolveAdjointRk4(
          txt,
          evs[[.nm]],
          params = p,
          calcSens = names(p),
          method = .m,
          atol = 1e-10,
          rtol = 1e-10,
          ssAtol = 1e-12,
          ssRtol = 1e-12,
          maxSS = maxSS
        )
        for (.cn in names(.ref)) {
          expect_lt(max(abs(.a[[.cn]] - .ref[[.cn]])) / max(1, abs(.ref[[.cn]])), tol, label = paste(.nm, .m, .cn))
        }
      }
    }
  }
  .dose <- function(...) et(amt = 50, cmt = "depot") |> et(time = 3, cmt = "depot", ...) |> et(.obs)

  test_that("a constant state with an estimated initial value: bolus and infusion steady states", {
    .check(
      .const,
      .p,
      list(
        ss1 = et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs),
        interior = .dose(amt = 100, ii = 12, ss = 1),
        ss2 = .dose(amt = 100, ii = 12, ss = 2),
        infusion = et(amt = 100, rate = 50, cmt = "depot", ii = 12, ss = 1) |> et(.obs)
      )
    )
  })

  test_that("a constant state with an estimated initial value: ss = 3 hands it to the state before the dose", {
    .check(.const, .p, list(ss3 = .dose(amt = 100, ii = 12, ss = 3), ss3cont = .dose(amt = 0, rate = 5, ss = 3)))
  })

  test_that("a constant state with an estimated initial value: continuous infusion", {
    .check(
      .const,
      .p,
      list(
        start = et(amt = 0, rate = 5, cmt = "depot", ss = 1) |> et(.obs),
        interior = .dose(amt = 0, rate = 5, ss = 1)
      )
    )
  })

  test_that("a constant state with an estimated initial value: a lagged steady-state dose", {
    .check(
      paste0(.const, "\nalag(depot) = exp(tl)"),
      c(.p, tl = -0.5),
      list(ss1 = et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs))
    )
  })

  test_that("a conserved sum keeps its start, a slowly decaying state does not", {
    .bind <- paste0(
      "d/dt(depot) = -ka*depot\n",
      "d/dt(central) = ka*depot - k*central - kon*central*r + koff*rc\n",
      "d/dt(r) = -kon*central*r + koff*rc\n",
      "d/dt(rc) = kon*central*r - koff*rc\n",
      "r(0) = exp(tb)"
    )
    .ev <- list(ss1 = et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs))
    .check(
      .bind,
      c(ka = 1.2, k = 0.3, tb = 2, kon = 0.02, koff = 0.5),
      .ev,
      meths = c("liblsodaadj", "dop853s", "ros4s")
    )
    # (slow, but at the steady state within maxSS doses even without the accelerator, which round-off can stop)
    .check(.txt("-ks*base"), c(.p, ks = 0.01), .ev, meths = c("liblsodaadj", "dop853s"), maxSS = 400)
  })

  test_that("continuous infusion: a constant or an unread state does not spoil the other sensitivities", {
    .ev <- list(cont = et(amt = 0, rate = 5, cmt = "depot", ss = 1) |> et(.obs))
    .check(sub("exp(tb)", "1.35", .const, fixed = TRUE), .p[c("ka", "k")], .ev)
    .auc <- "d/dt(depot) = -ka*depot\nd/dt(central) = ka*depot - k*central\nd/dt(auc) = central"
    .p2 <- .p[c("ka", "k")]
    .ref <- .adjFd("d/dt(depot) = -ka*depot\nd/dt(central) = ka*depot - k*central", .ev[[1]], .p2)
    for (.m in .meths) {
      .a <- suppressWarnings(rxSolveAdjointRk4(.auc, .ev[[1]], .p2, names(.p2), .m, atol = 1e-10, rtol = 1e-10))
      for (.cn in names(.ref)) {
        expect_lt(max(abs(.a[[.cn]] - .ref[[.cn]])), 1e-5, label = paste(.m, .cn))
      }
      # auc never settles; its derivative is that of the search (test-adjoint-ss-replay.R)
      expect_true(all(is.finite(.a[["rx__sens_auc_BY_k__"]])), label = .m)
    }
  })

  .rcpt <- paste0(
    "d/dt(depot) = -ka*depot\n",
    "d/dt(central) = ka*depot - k*central - kon*central*r*V + koff*rc\n",
    "d/dt(r) = -kon*central*r + koff*rc/V\n",
    "d/dt(rc) = kon*central*r*V - koff*rc\n",
    "r(0) = exp(tb)"
  )
  .pRcpt <- c(ka = 1.2, k = 0.3, tb = 2, kon = 0.02, koff = 0.5, V = 3)
  .short <- c("liblsodaadj", "dop853s", "ros4s")

  test_that("a conserved total with a parameter in its weights (r*V + rc), at the start and later", {
    .check(
      .rcpt,
      .pRcpt,
      list(
        ss1 = et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs),
        infusion = et(amt = 100, rate = 50, cmt = "depot", ii = 12, ss = 1) |> et(.obs),
        cont = et(amt = 0, rate = 5, cmt = "depot", ss = 1) |> et(.obs),
        # the bound receptor has no initial condition: the search starts from its value before the dose
        interior = .dose(amt = 100, ii = 12, ss = 1),
        contInterior = .dose(amt = 0, rate = 5, ss = 1),
        ss2 = .dose(amt = 100, ii = 12, ss = 2),
        ss3 = .dose(amt = 100, ii = 12, ss = 3)
      ),
      meths = .short,
      tol = 1e-4
    )
  })

  test_that("a nonlinear conserved quantity, and a singular Jacobian that rounding hides", {
    .nl <- paste0(
      "d/dt(depot) = -ka*depot\nd/dt(central) = ka*depot - k*central*x\n",
      "d/dt(x) = -kx*x*y\nd/dt(y) = -ky*y\nx(0) = exp(tb)\ny(0) = 1"
    )
    .check(
      .nl,
      c(ka = 1.2, k = 0.3, tb = 0.3, kx = 0.3, ky = 0.5),
      list(ss1 = et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs)),
      meths = .short
    )
    .two <- paste0(
      "d/dt(depot) = -ka*depot\n",
      "d/dt(central) = ka*depot - k*central - kon*central*r + koff*rc - kon2*central*r + koff2*rd\n",
      "d/dt(r) = -kon*central*r + koff*rc - kon2*central*r + koff2*rd\n",
      "d/dt(rc) = kon*central*r - koff*rc\nd/dt(rd) = kon2*central*r - koff2*rd\nr(0) = exp(tb)"
    )
    .check(
      .two,
      c(ka = 1.2, k = 0.3, tb = 2, kon = 0.02, koff = 0.5, kon2 = 0.01, koff2 = 0.3),
      list(cont = et(amt = 0, rate = 5, cmt = "depot", ss = 1) |> et(.obs)),
      meths = .short,
      tol = 1e-4
    )
  })

  test_that("a state slower than maxSS periods is not cut off", {
    .slow <- paste0(
      "d/dt(depot) = -ka*depot\nd/dt(central) = ka*depot - k*central*base\n",
      "d/dt(base) = 0.01*(kin - ks*base)\nbase(0) = 1"
    )
    .check(
      .slow,
      c(ka = 1.2, k = 0.3, kin = 0.1, ks = 0.1),
      list(ss1 = et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs)),
      meths = c("liblsodaadj", "dop853s"),
      maxSS = 200
    )
  })

  # differences of the solve with the same options as the adjoint: a steady state that is not reached depends on them
  .checkAs <- function(txt, p, ev, ..., meths = c("liblsodaadj", "dop853s"), tol = 1e-4) {
    .m <- rxode2(txt)
    .s <- function(q) {
      suppressWarnings(as.data.frame(rxSolve(
        .m,
        ev,
        params = q,
        method = "dop853",
        atol = 1e-11,
        rtol = 1e-11,
        ...
      )))$central
    }
    for (.i in meths) {
      .a <- suppressWarnings(rxSolveAdjointRk4(txt, ev, p, names(p), .i, atol = 1e-11, rtol = 1e-11, ...))
      for (.n in names(p)) {
        .at <- function(h) .s(base::replace(p, .n, p[[.n]] + h))
        .h <- 1e-4 * abs(p[[.n]])
        # (a lag of 0 only moves up)
        .fd <- if (.h > 0) (.at(.h) - .at(-.h)) / (2 * .h) else (4 * .at(1e-4) - .at(2e-4) - 3 * .at(0)) / 2e-4
        .g <- .a[[paste0("rx__sens_central_BY_", .n, "__")]]
        expect_lt(max(abs(.g - .fd)) / max(1, abs(.fd)), tol, label = paste(.i, .n))
      }
    }
  }
  .turn <- paste0(
    "d/dt(depot) = -ka*depot\n",
    "d/dt(central) = ka*depot - k*central - kon*central*r + koff*rc\n",
    "d/dt(r) = ksyn - kdeg*r - kon*central*r + koff*rc\n",
    "d/dt(rc) = kon*central*r - koff*rc - kdeg*rc\n",
    "r(0) = exp(tb)"
  )

  test_that("a solve that stops before the steady state is reversed over the periods it ran", {
    .p <- c(ka = 1.2, k = 0.3, tb = 2, kon = 0.02, koff = 0.5, kdeg = 1e-7, ksyn = 5e-7)
    .checkAs(.turn, .p, et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs))
    .checkAs(.turn, .p, et(amt = 0, rate = 5, cmt = "depot", ss = 1) |> et(.obs))
    # cut off at maxSS
    .p[c("kdeg", "ksyn")] <- c(1e-5, 5e-5)
    .checkAs(.turn, .p, et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs), ssMethod = "iterate", maxSS = 60)
  })

  test_that("a classic steady-state record that a modeled lag moves", {
    .txt <- paste0(.rcpt, "\nalag(depot) = exp(tl)")
    .p <- base::replace(c(.pRcpt, tl = -0.7), "kon", 0.1)
    for (.evid in c(110, 120)) {
      .ev <- data.frame(
        time = c(0, 3, .obs),
        evid = c(101, .evid, 0, 0, 0, 0),
        amt = c(50, 100, 0, 0, 0, 0),
        ii = c(0, 12, 0, 0, 0, 0),
        cmt = 1
      )
      .checkAs(.txt, .p, .ev, ssAtol = 1e-11, ssRtol = 1e-11, meths = .short)
    }
  })

  test_that("two ss = 1 doses at one time: each has its own regimen", {
    .ev <- et(amt = 50, cmt = "depot") |>
      et(time = 3, amt = 100, cmt = "depot", ii = 12, ss = 1) |>
      et(time = 3, amt = 40, cmt = "central", ii = 24, ss = 1) |>
      et(.obs)
    .checkAs(.rcpt, .pRcpt, .ev, ssAtol = 1e-11, ssRtol = 1e-11, meths = .short)
  })

  test_that("a consumed state next to a bolus settles", {
    .nl <- paste0(
      "d/dt(depot) = -ka*depot\nd/dt(central) = ka*depot - k*central*x\n",
      "d/dt(x) = -kx*x*y*central\nd/dt(y) = -ky*y\nx(0) = exp(tb)\ny(0) = 1"
    )
    .p <- c(ka = 1.2, k = 0.3, tb = 0.3, kx = 0.01, ky = 0.2)
    .ev <- et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs)
    .checkAs(.nl, .p, .ev, ssAtol = 1e-11, ssRtol = 1e-11, meths = .short)
  })

  test_that("a continuous infusion whose state settles long after the start of the search", {
    .nl <- paste0(
      "d/dt(depot) = -ka*depot\nd/dt(central) = ka*depot - k*central*x\n",
      "d/dt(x) = -kx*x*y\nd/dt(y) = -ky*y\nx(0) = exp(tb)\ny(0) = 1"
    )
    .p <- c(ka = 1.2, k = 0.3, tb = 0.3, kx = 0.3, ky = 0.05)
    .ev <- et(amt = 0, rate = 5, cmt = "depot", ss = 1) |> et(.obs)
    .checkAs(.nl, .p, .ev, ssAtol = 1e-11, ssRtol = 1e-11)
  })

  test_that("a slow state whose search the tolerance stopped: the number of periods is not fixed", {
    .txt <- paste0(
      "d/dt(depot) = -ka*depot\nd/dt(central) = ka*depot - k*central*base\n",
      "d/dt(base) = kin - ks*base\nbase(0) = exp(tb)"
    )
    .m <- rxode2(.txt)
    # the start of base is d above its steady state
    .p <- function(ks, d) c(ka = 1.2, k = 0.3, kin = ks * exp(0.3) / (1 + d), ks = ks, tb = 0.3)
    # against the differences of the steady state itself: the solve stops a small distance short of it
    .cmp <- function(ev, p, ..., meths = c("liblsodaadj", "dop853s"), tol = 0.02) {
      .s <- function(q) {
        suppressWarnings(as.data.frame(rxSolve(
          .m,
          ev,
          params = q,
          ssAtol = 1e-13,
          ssRtol = 1e-13,
          maxSS = 60000,
          ssMethod = "iterate"
        )))$central
      }
      .ref <- lapply(c(kin = "kin", ks = "ks"), function(n) {
        .h <- 1e-3 * p[[n]]
        (.s(base::replace(p, n, p[[n]] + .h)) - .s(base::replace(p, n, p[[n]] - .h))) / (2 * .h)
      })
      for (.i in meths) {
        .a <- rxSolveAdjointRk4(.txt, ev, p, names(p), .i, ...)
        for (.n in names(.ref)) {
          .g <- .a[[paste0("rx__sens_central_BY_", .n, "__")]]
          expect_lt(max(abs(.g - .ref[[.n]])) / max(abs(.ref[[.n]])), tol, label = paste(.i, .n))
        }
      }
    }
    .cont <- et(amt = 0, rate = 5, cmt = "depot", ss = 1) |> et(.obs)
    .bolus <- et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs)
    .cmp(.cont, .p(1e-5, 0.01))
    .cmp(.bolus, .p(3e-4, 0.001), ssMethod = "iterate", ssRtol = 1e-5, ssAtol = 1e-7)
    # the accelerated search (the default)
    .cmp(.bolus, .p(1e-4, 0.01), ssRtol = 1e-5, ssAtol = 1e-7)
  })

  test_that("ss = 3 with ssReset = TRUE still starts from the state before the dose", {
    .ev <- et(amt = 50, cmt = "depot") |>
      et(time = 2, amt = 1.7, cmt = "base", evid = 6) |>
      et(time = 3, amt = 100, cmt = "depot", ii = 12, ss = 3) |>
      et(.obs + 3)
    .checkAs(.const, .p, .ev, ssReset = TRUE, ssAtol = 1e-11, ssRtol = 1e-11, meths = .meths)
  })

  test_that("an ss = 1 and an ss = 2 infusion at one time: each is reversed with its own regimen", {
    .ev <- data.frame(
      time = c(2.5, 2.5, .obs + 3),
      evid = c(1, 1, 0, 0, 0, 0),
      amt = c(40, 40, 0, 0, 0, 0),
      rate = c(40 / 3, 40 / 3, 0, 0, 0, 0),
      ii = c(12, 8, 0, 0, 0, 0),
      ss = c(1, 2, 0, 0, 0, 0),
      cmt = c("central", "depot", "depot", "depot", "depot", "depot")
    )
    .checkAs(.rcpt, .pRcpt, .ev, ssAtol = 1e-11, ssRtol = 1e-11)
  })

  # A state at its baseline has the same value in every period and a derivative that still moves; the periods of the search
  # are left out only once the costates say what they add (and an accumulator has its default 10000)
  .base <- paste0("d/dt(depot) = -5*depot\nd/dt(r) = kin - kout*r\nr(0) = 20\nd/dt(central) = r")
  .pBase <- c(kin = 1, kout = 0.05)

  test_that("an accumulator of a state at its baseline, with the default and a fixed number of periods", {
    .ev <- et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs)
    .checkAs(.base, .pBase, .ev)
    .checkAs(.base, .pBase, .ev, ssMethod = "iterate", minSS = 39, maxSS = 40)
    # an infusion whose trough is all but 0
    .checkAs(.base, .pBase, et(amt = 100, rate = 50, cmt = "depot", ii = 12, ss = 1) |> et(.obs))
  })

  test_that("a dose with a modeled f() into an accumulating state keeps its dF term", {
    .checkAs(
      "d/dt(central) = kk\nf(central) = fd\nd/dt(x) = -5*x",
      c(fd = 0.7, kk = 1),
      et(amt = 10, cmt = "central", ii = 12, ss = 1) |> et(.obs),
      ssMethod = "iterate",
      minSS = 39,
      maxSS = 40
    )
  })

  test_that("a lagged steady-state infusion longer than ii with a modeled f() follows its interval", {
    .txt <- function(f) {
      paste0(
        "d/dt(depot) = -ka*depot\nf(depot) = ",
        f,
        "\nalag(depot) = al\nd/dt(central) = ka*depot*base - 0.3*central\nd/dt(base) = 0\nbase(0) = exp(tb)"
      )
    }
    .ev <- et(amt = 100, rate = 6.25, cmt = "depot", ii = 12, ss = 1) |> et(.obs + 0.03)
    # an f() that reads nothing too; a lag of 0 and a multiple of ii
    for (f in c("fd", "0.8")) {
      for (al in c(0, 0.7, 12)) {
        .p <- c(ka = 1.2, fd = 0.8, al = al, tb = 0.2)
        if (f == "0.8") {
          .p <- .p[-2]
        }
        .checkAs(.txt(f), .p, .ev, meths = c("liblsodaadj", "dop853s", "ros4s"), ssAtol = 1e-12, ssRtol = 1e-12)
      }
    }
  })

  test_that("a lagged steady-state infusion longer than ii with a modeled rate, at a lag of ii", {
    .txt <- "d/dt(depot) = -ka*depot\nrate(depot) = rt\nalag(depot) = al\nd/dt(central) = ka*depot - 0.3*central"
    .ev <- et(amt = 100, rate = -1, cmt = "depot", ii = 12, ss = 1) |> et(.obs + 0.03)
    .checkAs(.txt, c(ka = 1.2, rt = 6.25, al = 12), .ev, meths = c("liblsodaadj", "dop853s", "ros4s"))
  })

  test_that("a lagged steady-state infusion whose f() reads the time, with a lag longer than ii", {
    # (the starts that the solve pushes have the one rate it read where the regimen lands)
    .txt <- "d/dt(depot) = -ka*depot\nf(depot) = 1 + 0.3*fd*sin(t)\nalag(depot) = al\nd/dt(central) = ka*depot - 0.3*central"
    .p <- c(ka = 1.2, fd = 0.7, al = 9.6)
    for (.dur in c(1.6, 10.4)) {
      .ev <- et(amt = 100, dur = .dur, cmt = "depot", ii = 8, ss = 1) |> et(c(.obs, 20) + 0.03)
      .checkAs(.txt, .p, .ev, meths = c("liblsodaadj", "dop853s", "ros4s"))
    }
  })

  test_that("a steady-state infusion as long as ii with an estimated lag of 0", {
    # (the infusion before it ends as it starts: the lag moves both)
    .txt <- "d/dt(depot) = -ka*depot\nf(depot) = fd\nalag(depot) = al\nd/dt(central) = ka*depot - 0.3*central"
    .p <- c(ka = 1.2, fd = 0.8, al = 0)
    for (ss in 1:2) {
      .ev <- et(amt = 50, cmt = "depot") |> et(time = 3, amt = 100, dur = 8, cmt = "depot", ii = 8, ss = ss)
      .checkAs(.txt, .p, .ev |> et(c(4, 7, 9, 13, 20) + 0.03), meths = c("liblsodaadj", "dop853s", "ros4s"))
    }
  })

  test_that("an accumulator of an accumulator: every period of the search is reversed", {
    # the large constant hides what a linear extrapolation of the periods left out loses
    .txt <- "d/dt(x) = -5*x\nd/dt(a2) = kin\nd/dt(central) = 1e9 + a2*a2"
    .ev <- et(amt = 100, cmt = "x", ii = 12, ss = 1) |> et(.obs)
    .checkAs(.txt, c(kin = 1), .ev, ssMethod = "iterate", minSS = 39, maxSS = 40, ssAtol = 1e-12, ssRtol = 1e-12)
  })

  test_that("a search that maxSS cut near the steady state is reversed over its periods", {
    .txt <- "d/dt(x) = -5*x\nd/dt(central) = kin - kout*central\ncentral(0) = 19.999"
    .p <- c(kin = 1, kout = 0.05)
    .ev <- et(amt = 100, cmt = "x", ii = 12, ss = 1) |> et(.obs)
    .checkAs(.txt, .p, .ev, ssMethod = "iterate", maxSS = 13, ssAtol = 1e-12, ssRtol = 1e-12)
    # next to an accumulator, with a start at the steady state itself
    .txt <- "d/dt(x) = -5*x\nd/dt(r) = kin - kout*r\nr(0) = 20\nd/dt(central) = r"
    .checkAs(.txt, .p, .ev, ssMethod = "iterate", minSS = 2, maxSS = 3, ssAtol = 1e-12, ssRtol = 1e-12)
  })

  test_that("the first dose of a lagged steady-state bolus's search keeps its f() term", {
    .txt <- "d/dt(depot) = -ka*depot\nf(depot) = fd\nalag(depot) = al\nd/dt(central) = ka*depot - k*central"
    .p <- c(ka = 1.2, k = 0.1, fd = 0.74, al = 0.9)
    .ev <- et(amt = 60, cmt = "depot", ii = 12, ss = 1) |> et(.obs)
    # stopped early, and next to an accumulator
    .checkAs(.txt, .p, .ev, ssMethod = "iterate", minSS = 2, maxSS = 3)
    .checkAs(paste0(.txt, "\nd/dt(auc) = central"), .p, .ev, ssMethod = "iterate", minSS = 2, maxSS = 3)
  })
})
