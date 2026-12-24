rxTest({
  # A steady-state search that stops before the fixed point (minSS / maxSS, ss = 3, the tolerance) is reversed as it
  # ran.  References: the analytic value, a finite difference or forward sensitivities.
  .meths <- c("liblsodaadj", "dop853s", "ros4s")

  # sens: list of c(state, parameter); returns the sensitivities at `time`, one value per element
  .cols <- function(s, sens, time) {
    vapply(
      sens,
      function(z) s[[paste0("rx__sens_", z[1], "_BY_", z[2], "__")]][s$time == time][1],
      numeric(1)
    )
  }
  .adj <- function(txt, ev, p, sens, time, method, ...) {
    .a <- list(atol = 1e-10, rtol = 1e-10, ssAtol = 1e-12, ssRtol = 1e-12)
    .a[names(list(...))] <- list(...)
    .s <- suppressWarnings(do.call(
      rxSolveAdjointRk4,
      c(list(txt, ev, params = p, calcSens = names(p), method = method), .a)
    ))
    .cols(as.data.frame(.s), sens, time)
  }
  .fwd <- function(txt, ev, p, sens, time, ...) {
    .a <- list(atol = 1e-10, rtol = 1e-10, ssAtol = 1e-12, ssRtol = 1e-12)
    .a[names(list(...))] <- list(...)
    .m <- rxode2(txt, calcSens = unique(vapply(sens, `[`, "", 2)))
    .s <- suppressWarnings(do.call(rxSolve, c(list(.m, p, ev, returnType = "data.frame", method = "dop853"), .a)))
    .cols(.s, sens, time)
  }
  .same <- function(txt, ev, p, sens, time, ref, tol = 1e-5, meths = .meths, ...) {
    for (.m in meths) {
      .v <- .adj(txt, ev, p, sens, time, .m, ...)
      expect_lt(max(abs(.v - ref) / pmax(1, abs(ref))), tol, label = paste(.m, paste(signif(.v, 6), collapse = " ")))
    }
  }

  .const <- "d/dt(x)=-k*x\nd/dt(b)=0\nb(0)=exp(tb)"

  test_that("continuous infusion: a constant state keeps the derivative of its initial value", {
    .ev <- et(amt = 0, rate = 5, cmt = "x", ss = 1) |> et(1)
    .sens <- list(c("b", "tb"), c("x", "k"))
    .p <- c(k = 0.2, tb = 0.3)
    .ref <- .fwd(.const, .ev, .p, .sens, 1)
    expect_equal(.ref[1], exp(0.3), tolerance = 1e-8)
    .same(.const, .ev, .p, .sens, 1, .ref)
  })

  test_that("an accumulating state has the forward sensitivity of the search", {
    .txt <- "d/dt(x)=-k*x\nd/dt(auc)=x"
    .sens <- list(c("auc", "k"), c("x", "k"))
    .p <- c(k = 0.2)
    .ev <- et(amt = 0, rate = 5, cmt = "x", ss = 1) |> et(1)
    .same(.txt, .ev, .p, .sens, 1, .fwd(.txt, .ev, .p, .sens, 1))
    .ev <- et(amt = 100, cmt = "x", ss = 1, ii = 12) |> et(1)
    .same(.txt, .ev, .p, .sens, 1, .fwd(.txt, .ev, .p, .sens, 1, maxSS = 100), maxSS = 100)
  })

  test_that("the first dose of a search that keeps it has its bioavailability term", {
    .r <- exp(-0.1)
    .same(
      "d/dt(x)=-k*x\nf(x)=fd",
      et(amt = 1, ii = 1, ss = 1) |> et(1),
      c(k = 0.1, fd = 1),
      list(c("x", "fd")),
      1,
      .r * (1 + .r + .r^2 + .r^3),
      ssReset = FALSE,
      ssMethod = "iterate",
      minSS = 2,
      maxSS = 3,
      ssAtol = 1e-30,
      ssRtol = 1e-30
    )
  })

  test_that("the recorded number of periods is reversed when the values settle earlier", {
    .same(
      "d/dt(x)=-5*x\nd/dt(b)=th\nb(0)=1",
      et(amt = 1, ii = 1, ss = 1) |> et(1),
      c(th = 0),
      list(c("b", "th")),
      1,
      21,
      ssMethod = "iterate",
      minSS = 20,
      maxSS = 30
    )
  })

  test_that("the sum over the period is used only when the search reached the fixed point", {
    .same(
      "d/dt(x)=-5*x\nx(0)=exp(p)",
      et(amt = 1, ii = 1, ss = 3) |> et(0.1),
      c(p = log(1e6)),
      list(c("x", "p")),
      0.1,
      1e6 * exp(-10.5),
      ssMethod = "iterate",
      minSS = 1,
      maxSS = 2
    )
  })

  test_that("ss = 2 and a start from an initial value, both stopped early", {
    .txt <- "d/dt(x)=-k*x\nf(x)=fd"
    .p <- c(k = 0.1, fd = 1)
    .sens <- list(c("x", "fd"), c("x", "k"))
    .ev <- et(amt = 1, cmt = "x") |> et(time = 1, amt = 1, ii = 1, ss = 2) |> et(2)
    .o <- list(ssMethod = "iterate", minSS = 2, maxSS = 3, ssAtol = 1e-30, ssRtol = 1e-30)
    .ref <- do.call(.fwd, c(list(.txt, .ev, .p, .sens, 2), .o))
    do.call(.same, c(list(.txt, .ev, .p, .sens, 2, .ref), .o))
    .txt <- paste0(.txt, "\nx(0)=exp(p)")
    .p <- c(.p, p = 0)
    .sens <- list(c("x", "fd"), c("x", "p"))
    .ev <- et(amt = 1, ii = 1, ss = 3) |> et(1)
    .ref <- do.call(.fwd, c(list(.txt, .ev, .p, .sens, 1), .o))
    do.call(.same, c(list(.txt, .ev, .p, .sens, 1, .ref), .o))
  })

  test_that("a lagged dose: the stretch before the recorded periods", {
    .o <- list(ssMethod = "iterate", ssAtol = 1e-30, ssRtol = 1e-30)
    .txt <- "d/dt(x)=-2*x\nalag(x)=0.5\nd/dt(b)=-ks*b\nb(0)=1"
    .ev <- et(amt = 1, ii = 1, ss = 1) |> et(1)
    .p <- c(ks = 1e-5)
    .ref <- do.call(.fwd, c(list(.txt, .ev, .p, list(c("b", "ks")), 1, minSS = 10, maxSS = 11), .o))
    do.call(.same, c(list(.txt, .ev, .p, list(c("b", "ks")), 1, .ref, minSS = 10, maxSS = 11), .o))
    # the lag moves the end of that stretch: a central difference
    .txt <- "d/dt(x)=-2*x\nalag(x)=al\nd/dt(b)=-ks*b\nb(0)=1"
    .m <- rxode2(.txt)
    .s <- function(al) {
      .d <- suppressWarnings(do.call(
        rxSolve,
        c(list(.m, c(ks = 1e-2, al = al), .ev, minSS = 5, maxSS = 6, atol = 1e-12, rtol = 1e-12), .o)
      ))
      c(.d$x, .d$b)
    }
    .ref <- (.s(0.3 + 1e-6) - .s(0.3 - 1e-6)) / 2e-6
    do.call(
      .same,
      c(
        list(
          .txt,
          .ev,
          c(ks = 1e-2, al = 0.3),
          list(c("x", "al"), c("b", "al")),
          1,
          .ref,
          minSS = 5,
          maxSS = 6
        ),
        .o
      )
    )
  })

  test_that("a tolerance stop gives the steady state's derivative next to a constant or a conserved part", {
    .o <- list(ssMethod = "iterate", minSS = 2, ssRtol = 1e-6, ssAtol = 1e-8)
    .txt <- "d/dt(x)=-bb*x\nd/dt(b)=0\nb(0)=exp(tb)\nd/dt(y)=kin-0.001*y\ny(0)=1"
    .ev <- et(amt = 1, ii = 1, ss = 1, cmt = "x") |> et(1)
    do.call(
      .same,
      c(
        list(.txt, .ev, c(tb = 0, kin = 0.001, bb = 1), list(c("y", "kin"), c("b", "tb")), 1, c(1000, 1), maxSS = 100),
        .o
      )
    )
    .txt <- paste0(
      "d/dt(c)=-k*c-kon*c*r+koff*rc\nd/dt(r)=-kon*c*r+koff*rc\nd/dt(rc)=kon*c*r-koff*rc\nr(0)=exp(tb)\n",
      "d/dt(y)=kin-0.001*y\ny(0)=1"
    )
    .ev <- et(amt = 1, ii = 1, ss = 1, cmt = "c") |> et(1)
    do.call(
      .same,
      c(
        list(
          .txt,
          .ev,
          c(tb = 0, kin = 0.001, k = 1, kon = 0.1, koff = 0.5),
          list(c("y", "kin")),
          1,
          1000,
          maxSS = 200
        ),
        .o
      )
    )
  })

  test_that("a split bolus keeps the steady state's term", {
    .txt <- "splitBolus(depot,depot,central)\nd/dt(depot)=-k*depot\nd/dt(central)=-k*central\nd/dt(b)=0\nb(0)=exp(tb)"
    .ev <- et(time = 3, amt = 100, cmt = "depot", ss = 1, ii = 2) |> et(c(0, 4))
    .d <- 1 - exp(-1)
    .ref <- -100 * exp(-0.5) * (1 / .d + 2 * exp(-1) / .d^2)
    .same(.txt, .ev, c(k = 0.5, tb = 0), list(c("central", "k"), c("depot", "k")), 4, c(.ref, .ref))
  })

  test_that("a steady-state bolus and a rate-only continuous infusion at one time", {
    .txt <- "d/dt(depot)=-ka*depot\nd/dt(central)=ka*depot-k*central\nd/dt(b)=0\nb(0)=exp(tb)"
    .p <- c(ka = 1, k = 0.3, tb = 0.3)
    .sens <- list(c("central", "k"), c("central", "ka"), c("depot", "ka"), c("b", "tb"))
    .ev <- et(time = 3, amt = 100, cmt = "depot", ii = 12, ss = 1) |>
      et(time = 3, amt = 0, rate = 5, cmt = "central", ss = 1) |>
      et(4) |>
      et(time = 0, amt = 1, cmt = "depot")
    .same(.txt, .ev, .p, .sens, 4, .fwd(.txt, .ev, .p, .sens, 4))
  })
})
