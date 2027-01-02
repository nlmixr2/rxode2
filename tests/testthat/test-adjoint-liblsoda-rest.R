rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A state at an equilibrium does not move, so the error control of the forward
  # solve accepts any step for it; the reversal of those steps still has to be
  # accurate for its sensitivities, which do move (#3082)
  .solve <- function(txt, ev, p, tol, ...) {
    rxSolveAdjointRk4(
      txt,
      ev,
      params = p,
      calcSens = names(p),
      method = "liblsodaadj",
      atol = tol,
      rtol = tol,
      ...
    )
  }
  .t <- c(1, 2.5, 6, 12, 30)
  .cent <- "d/dt(cent) <- -exp(tcl)*cent\nf(cent) <- tF"

  test_that("the derivative to f() at f() = 0 is as accurate as at f() = 1", {
    .e <- et(amt = 100, cmt = "cent") |> et(.t)
    .ref <- 100 * exp(-exp(-1) * .t)
    for (.tol in c(1e-8, 1e-12)) {
      for (.f in c(0, 1)) {
        .a <- .solve(.cent, .e, c(tcl = -1, tF = .f), .tol)
        expect_equal(.a$cent, .f * .ref, tolerance = 100 * .tol)
        expect_lt(max(abs(.a$rx__sens_cent_BY_tF__ - .ref)), 1000 * .tol, label = paste(.tol, .f))
      }
    }
  })

  test_that("a resting dose after a reset that restarts the time", {
    .e <- rbind(
      data.frame(time = 0, amt = 50, evid = 1, cmt = "o"),
      data.frame(time = c(5, 20), amt = 0, evid = 0, cmt = "o"),
      data.frame(time = 0, amt = 0, evid = 3, cmt = "o"),
      data.frame(time = 0, amt = 100, evid = 1, cmt = "cent"),
      data.frame(time = .t, amt = 0, evid = 0, cmt = "o")
    )
    .txt <- paste0("d/dt(o) <- -ko*o\n", .cent)
    .a <- .solve(.txt, .e, c(ko = 0.05, tcl = -1, tF = 0), 1e-10)
    expect_equal(tail(.a$rx__sens_cent_BY_tF__, 5), 100 * exp(-exp(-1) * .t), tolerance = 1e-7)
  })

  test_that("a resting dose with records after the time a later reset restarts at", {
    .e <- rbind(
      data.frame(time = 0, amt = 0, evid = 0),
      data.frame(time = 400, amt = 100, evid = 1),
      data.frame(time = c(401, 402, 410, 422, 440), amt = 0, evid = 0),
      data.frame(time = 402, amt = 0, evid = 3),
      data.frame(time = c(403, 405), amt = 0, evid = 0)
    )
    .e$cmt <- "cent"
    .txt <- "cent(0) <- 0\nd/dt(cent) <- kin - kel*cent\nf(cent) <- tF"
    .a <- .solve(.txt, .e, c(kin = 5, kel = 0.1, tF = 0), 1e-10)
    .ref <- c(0, 100 * exp(-0.1 * c(1, 2, 10, 22, 40)), 0, 0)
    expect_lt(max(abs(.a$rx__sens_cent_BY_tF__ - .ref)), 1e-6)
  })

  test_that("a resting dose after an mtime() that reads a state", {
    # the event has not quite the same time in the forward that the resting states are displaced in
    .e <- et(amt = 100, cmt = "g") |>
      et(amt = 100, cmt = "h", time = 120) |>
      et(c(10, 50, 100, 121, 122, 125, 130))
    .txt <- paste(
      "d/dt(g) <- -0.02*g",
      "f(g) <- tF",
      "d/dt(h) <- -k*h",
      "f(h) <- tF",
      "a(0) <- 1",
      "d/dt(a) <- 0.01*a",
      "mtime(mt) <- 40 + 10*a",
      "d/dt(o) <- (t > mt) - 0.01*o",
      sep = "\n"
    )
    .a <- .solve(.txt, .e, c(tF = 0, k = 1), 1e-8)
    .a <- .a[.a$time > 120, ]
    expect_equal(.a$time, c(121, 122, 125, 130))
    expect_lt(max(abs(.a$rx__sens_h_BY_tF__ - 100 * exp(-(.a$time - 120)))), 1e-4)
  })

  test_that("a turnover state at its baseline has accurate sensitivities", {
    .a <- .solve("R(0) <- 10\nd/dt(R) <- kin - kout*R", et(.t), c(kin = 5, kout = 0.5), 1e-10)
    .ref <- (1 - exp(-0.5 * .t)) / 0.5
    expect_equal(.a$R, rep(10, length(.t)))
    expect_lt(max(abs(.a$rx__sens_R_BY_kin__ - .ref)), 1e-7)
    expect_lt(max(abs(.a$rx__sens_R_BY_kout__ + 10 * .ref)), 1e-6)
  })

  test_that("a resting absorption path next to a moving state", {
    .txt <- paste(
      "d/dt(d) <- -ka*d",
      "d/dt(c1) <- ka*d - vm*c1/(km + c1) - k12*c1 + k21*p",
      "d/dt(p) <- k12*c1 - k21*p",
      "d/dt(o) <- -ko*o",
      "f(d) <- tF",
      sep = "\n"
    )
    .p <- c(ka = 2, vm = 3, km = 2, k12 = 0.4, k21 = 0.4, ko = 0.05, tF = 0)
    .e <- et(amt = 100, cmt = "d") |>
      et(amt = 50, cmt = "o") |>
      et(amt = 100, cmt = "d", time = 24) |>
      et(c(.t, 25, 30.5, 48))
    # no subject goes to dop853s: the steps are stable for the resting states
    expect_no_warning(.a <- .solve(.txt, .e, .p, 1e-8))
    # one-sided differences: f() >= 0
    .m <- rxode2(.txt)
    .at <- function(f) {
      .q <- .p
      .q["tF"] <- f
      as.matrix(as.data.frame(
        rxSolve(.m, .e, params = .q, method = "dop853", atol = 1e-13, rtol = 1e-13)
      )[, c("d", "c1", "p")])
    }
    .h <- 1e-5
    .ref <- (4 * .at(.h) - .at(2 * .h)) / (2 * .h)
    .got <- cbind(.a$rx__sens_d_BY_tF__, .a$rx__sens_c1_BY_tF__, .a$rx__sens_p_BY_tF__)
    expect_lt(max(abs(.got - .ref)), 1e-5)
  })

  test_that("a stiff system fed by a resting dose", {
    .txt <- "d/dt(d) <- -ka*d\nd/dt(c) <- ka*d - ke*c - kf*c + kr*b\nd/dt(b) <- kf*c - kr*b\nf(d) <- tF"
    .p <- c(ka = 1, ke = 0.1, kf = 600, kr = 1000, tF = 0)
    .tt <- c(0.5, 2, 8, 24, 72, 200)
    .k <- eigen(matrix(c(-1, 0, 0, 1, -600.1, 1000, 0, 600, -1000), 3, byrow = TRUE))
    .c0 <- solve(.k$vectors, c(100, 0, 0))
    .ref <- t(vapply(.tt, function(u) drop(.k$vectors %*% (exp(.k$values * u) * .c0)), numeric(3)))
    .a <- .solve(.txt, et(amt = 100, cmt = "d") |> et(.tt), .p, 1e-8)
    .got <- cbind(.a$rx__sens_d_BY_tF__, .a$rx__sens_c_BY_tF__, .a$rx__sens_b_BY_tF__)
    expect_lt(max(abs(.got - .ref)), 1e-4)
  })

  test_that("a steady state at rest needs no hmax", {
    .txt <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\nf(depot) <- fd"
    .p <- c(ka = 1.2, k = 0.2, fd = 0.5)
    .ev <- list(
      start = et(amt = 192, rate = 4, ii = 12, ss = 1, cmt = "depot") |> et(c(1, 3, 6, 11, 13, 18, 23)),
      interior = et(amt = 50, cmt = "depot") |>
        et(time = 5, amt = 192, rate = 4, ii = 12, ss = 1, cmt = "depot") |>
        et(c(1, 4, 6, 8, 11, 16, 18, 23, 28)),
      bolus = et(amt = 100, ii = 12, ss = 1, cmt = "depot") |> et(c(1, 3, 6, 11, 13, 18, 23))
    )
    .f <- c(start = 0.5, interior = 0.5, bolus = 0)
    for (.n in names(.ev)) {
      .p[["fd"]] <- .f[[.n]]
      .ref <- .adjFd(.txt, .ev[[.n]], .p, maxsteps = 1e6)
      .a <- .solve(.txt, .ev[[.n]], .p, 1e-10, ssAtol = 1e-13, ssRtol = 1e-13, maxSS = 50000)
      for (.cn in names(.ref)) {
        expect_lt(max(abs(.a[[.cn]] - .ref[[.cn]])), 1e-6, label = paste(.n, .cn))
      }
    }
  })

  # a rest that ends within the segment, or is not quite one, hides from the
  # error control as well as one over the whole segment
  .turn <- "R(0) <- 10*(1 + off)\nd/dt(R) <- kin - kout*(%s)*R"
  .rest <- function(txt, e, p, tol, ...) {
    .ref <- .adjFd(txt, e, p, ...)
    .a <- .solve(txt, e, p, tol, ...)
    for (.n in names(.ref)) {
      expect_lt(max(abs(.a[[.n]] - .ref[[.n]])) / max(abs(.ref[[.n]])), 1e3 * tol, label = paste(txt, .n))
    }
  }

  test_that("a turnover state at its baseline until a covariate or a switch in time moves it", {
    .e <- data.frame(time = c(0, 1, 2.5, 6, 12, 18, 30), evid = 0, CR = rep(c(1, 0.7), c(5, 2)))
    .p <- c(kin = 5, kout = 0.5, off = 0)
    for (.tol in c(1e-6, 1e-8)) {
      .rest(sprintf(.turn, "CR"), .e, .p, .tol, covsInterpolation = "locf")
      .rest(sprintf(.turn, "1 - 0.3*(t > 13)"), .e, .p, .tol)
    }
  })

  test_that("a turnover state a little off its baseline", {
    for (.off in 10^-c(2, 4, 6, 8)) {
      .rest(sprintf(.turn, "1"), et(.t), c(kin = 5, kout = 0.5, off = .off), 1e-8)
    }
  })

  test_that("an infusion of exactly ii at steady state until a covariate changes", {
    .txt <- "cl <- exp(tcl)*CR\nv <- exp(tv)\nd/dt(cent) <- -cl/v*cent\nf(cent) <- exp(tf)"
    .e <- data.frame(
      time = c(0, 6, 12, 20, 30),
      evid = c(1, 0, 0, 0, 0),
      amt = c(240, 0, 0, 0, 0),
      rate = c(10, 0, 0, 0, 0),
      ii = c(24, 0, 0, 0, 0),
      ss = c(1, 0, 0, 0, 0),
      cmt = 1,
      CR = c(1, 1, 1, 0.8, 0.8)
    )
    for (.cov in c("locf", "nocb", "linear")) {
      .rest(.txt, .e, c(tcl = 1, tv = 3, tf = 0), 1e-8, covsInterpolation = .cov)
    }
  })

  test_that("a resting state next to an absorption whose Adams steps are unstable for the adjoint", {
    # (without the resting state the subject goes to dop853s; dop853s itself has a sensitivity in its error test, #3110)
    .txt <- "d/dt(d) <- -ka*d\nd/dt(c) <- ka*d - 0.1*c\nR(0) <- 10\nd/dt(R) <- kin - kout*R"
    .e <- et(amt = 320, cmt = "d", ii = 6, addl = 1) |> et(.t)
    .p <- c(ka = 2000, kin = 5, kout = 0.5)
    for (.me in c("liblsodaadj", "dop853s")) {
      .a <- rxSolveAdjointRk4(.txt, .e, params = .p, calcSens = names(.p), method = .me, atol = 1e-8, rtol = 1e-8)
      expect_equal(.a$rx__sens_R_BY_kin__, (1 - exp(-0.5 * .t)) / 0.5, tolerance = 1e-6, label = .me)
    }
  })

  test_that("the seeded adjoint is accurate for a resting state", {
    .e <- et(amt = 100, cmt = "cent") |> et(.t)
    .r <- rxSolveAdjointSeeded(
      .cent,
      .e,
      c(tcl = -1, tF = 0),
      calcSens = c("tcl", "tF"),
      sets = list(list(matrix(1, length(.t), 1))),
      atol = 1e-10,
      rtol = 1e-10
    )
    expect_equal(.r$ok, 1L)
    expect_equal(unname(.r$grad[[1]][1, ]), c(0, sum(100 * exp(-exp(-1) * .t))), tolerance = 1e-8)
  })

  test_that("a subject at rest does not change the others", {
    .p <- data.frame(id = 1:4, tcl = -1, tF = c(1, 0, 0.5, 0))
    .e <- et(amt = 100, cmt = "cent") |> et(.t) |> et(id = 1:4)
    .s <- function(cores) {
      as.data.frame(rxSolveAdjointRk4(
        .cent,
        .e,
        params = .p,
        calcSens = c("tcl", "tF"),
        method = "liblsodaadj",
        atol = 1e-10,
        rtol = 1e-10,
        cores = cores
      ))
    }
    .a <- .s(1L)
    expect_identical(.s(2L), .a)
    .one <- .solve(.cent, et(amt = 100, cmt = "cent") |> et(.t), c(tcl = -1, tF = 1), 1e-10)
    expect_identical(.a$rx__sens_cent_BY_tF__[.a$id == 1], .one$rx__sens_cent_BY_tF__)
    .ref <- 100 * exp(-exp(-1) * .t)
    expect_lt(max(abs(.a$rx__sens_cent_BY_tF__ - rep(.ref, 4))), 1e-7)
  })

  test_that("a start before time 0: the second forward reads x(0) as the first does", {
    # (the constant state is at rest, so the subject is solved twice)
    .txt <- "d/dt(d) <- -ka*d\nd/dt(c) <- ka*d*b - k*c\nd/dt(b) <- 0\nb(0) <- exp(tb)*WT"
    .d <- data.frame(
      time = c(-3, -1, 3, 9),
      amt = c(20, 0, 0, 0),
      evid = c(1, 0, 0, 0),
      cmt = "d",
      WT = c(1, 1.2, 1.6, 2)
    )
    .p <- c(ka = 1.2, k = 0.2, tb = 0.3)
    .ref <- .adjFd(.txt, .d, .p)
    .a <- rxSolveAdjointRk4(
      .txt,
      .d,
      params = .p,
      calcSens = names(.p),
      method = "liblsodaadj",
      atol = 1e-10,
      rtol = 1e-10
    )
    for (.n in names(.ref)) {
      expect_equal(.a[[.n]], .ref[[.n]], tolerance = 1e-6, label = .n)
    }
  })
})
