rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # Events in the continuous seeded adjoint (.rxContAdj): the gradient of sum_o cover_o . z(t_o) of a seeded
  # solve for every event kind, against the forward sensitivities of the same solver at the same tolerance and
  # against Richardson finite differences of the solve.
  .base <- paste(
    "ka <- exp(lka); cl <- exp(lcl); v <- exp(lv)",
    "d/dt(depot) <- -ka * depot",
    "d/dt(central) <- ka * depot - cl / v * central",
    sep = "\n"
  )
  .p0 <- c(lka = log(1.2), lcl = log(3), lv = log(30), lF = log(0.8), llag = log(0.7), lR = log(40), lD = log(2.5))
  .obs <- c(0.5, 1, 2, 4, 6, 8, 11, 13, 16, 24)
  .cs3 <- c("lka", "lcl", "lv")
  .mk <- function(extra = NULL, cs, ev) list(txt = paste(c(.base, extra), collapse = "\n"), cs = cs, ev = ev)
  .e1 <- et(amt = 100, cmt = "depot") |> et(amt = 50, cmt = "depot", time = 12) |> et(.obs)
  .ec <- function(...) et(amt = 100, cmt = "central", ...) |> et(amt = 60, cmt = "central", time = 12, ...) |> et(.obs)
  .cases <- list(
    bolusF = .mk("f(depot) <- exp(lF)", c(.cs3, "lF"), .e1),
    alag = .mk("alag(depot) <- exp(llag)", c(.cs3, "llag"), .e1),
    FplusAlag = .mk(c("f(depot) <- exp(lF)", "alag(depot) <- exp(llag)"), c(.cs3, "lF", "llag"), .e1),
    addl = .mk(
      c("f(depot) <- exp(lF)", "alag(depot) <- exp(llag)"),
      c(.cs3, "lF", "llag"),
      et(amt = 100, cmt = "depot", addl = 3, ii = 6) |> et(.obs)
    ),
    rate = .mk("rate(central) <- exp(lR)", c(.cs3, "lR"), .ec(rate = -1)),
    dur = .mk(c("f(central) <- exp(lF)", "dur(central) <- exp(lD)"), c(.cs3, "lD", "lF"), .ec(rate = -2)),
    dataRateF = .mk(
      "f(central) <- exp(lF)",
      c(.cs3, "lF"),
      et(amt = 100, cmt = "central", rate = 50) |> et(amt = 60, cmt = "central", rate = 30, time = 12) |> et(.obs)
    ),
    dataDurF = .mk("f(central) <- exp(lF)", c(.cs3, "lF"), et(amt = 100, cmt = "central", dur = 2) |> et(.obs)),
    rateAlag = .mk(
      c("rate(central) <- exp(lR)", "alag(central) <- exp(llag)"),
      c(.cs3, "lR", "llag"),
      et(amt = 100, cmt = "central", rate = -1) |> et(.obs)
    ),
    replace = .mk(
      NULL,
      .cs3,
      et(amt = 100, cmt = "depot") |> et(amt = 30, cmt = "central", evid = 5, time = 6) |> et(.obs)
    ),
    multiply = .mk(
      NULL,
      .cs3,
      et(amt = 100, cmt = "depot") |> et(amt = 0.5, cmt = "central", evid = 6, time = 6) |> et(.obs)
    ),
    replaceF = .mk(
      "f(central) <- exp(lF)",
      c(.cs3, "lF"),
      et(amt = 100, cmt = "depot") |> et(amt = 30, cmt = "central", evid = 5, time = 6) |> et(.obs)
    ),
    multiplyF = .mk(
      "f(central) <- exp(lF)",
      c(.cs3, "lF"),
      et(amt = 100, cmt = "depot") |> et(amt = 0.5, cmt = "central", evid = 6, time = 6) |> et(.obs)
    ),
    sameTime = .mk(
      "f(depot) <- exp(lF)",
      c(.cs3, "lF"),
      et(amt = 100, cmt = "depot") |>
        et(amt = 40, cmt = "depot", time = 4) |>
        et(amt = 25, cmt = "central", time = 4) |>
        et(c(0.5, 2, 4, 4, 8, 12))
    ),
    obsAtReset = .mk(
      NULL,
      .cs3,
      et(amt = 100, cmt = "depot") |>
        et(time = 8, evid = 3) |>
        et(amt = 100, cmt = "depot", time = 8) |>
        et(c(0.5, 2, 4, 8, 8, 11, 14))
    ),
    resetIC = .mk(
      "central(0) <- exp(lF)",
      c(.cs3, "lF"),
      et(amt = 100, cmt = "depot") |>
        et(time = 8, evid = 3) |>
        et(amt = 100, cmt = "depot", time = 8) |>
        et(c(0, 0.5, 2, 4, 8, 8, 11, 14))
    ),
    infAndBolus = .mk(
      c("f(central) <- exp(lF)", "dur(central) <- exp(lD)"),
      c(.cs3, "lD", "lF"),
      et(amt = 100, cmt = "central", rate = -2) |>
        et(amt = 50, cmt = "depot", time = 1) |>
        et(amt = 20, cmt = "central", time = 2) |>
        et(c(0.5, 1, 3, 4, 6, 8, 12))
    ),
    # overlapping modeled-rate / -duration infusions into one compartment; no observation at a stop
    # time (2.5 and 2.0 / 4.0 and 2.5 / 2.5 and 3.5 / 5.5)
    overlapInf = .mk(
      "rate(central) <- exp(lR)",
      c(.cs3, "lR"),
      et(amt = 100, cmt = "central", rate = -1) |>
        et(amt = 60, cmt = "central", rate = -1, time = 0.5) |>
        et(c(0.3, 0.7, 1, 2.2, 4, 6, 8, 12))
    ),
    overlapNest = .mk(
      "rate(central) <- exp(lR)",
      c(.cs3, "lR"),
      et(amt = 100, cmt = "central", rate = -1) |>
        et(amt = 20, cmt = "central", rate = -1, time = 0.5) |>
        et(c(0.3, 0.7, 1.2, 2.2, 4, 6, 8, 12))
    ),
    overlapSeq = .mk(
      "rate(central) <- exp(lR)",
      c(.cs3, "lR"),
      et(amt = 100, cmt = "central", rate = -1) |>
        et(amt = 60, cmt = "central", rate = -1, time = 2) |>
        et(c(0.3, 0.7, 1, 2.2, 4, 6, 8, 12))
    ),
    overlapDur = .mk(
      c("f(central) <- exp(lF)", "dur(central) <- exp(lD)"),
      c(.cs3, "lD", "lF"),
      et(amt = 100, cmt = "central", rate = -2) |>
        et(amt = 60, cmt = "central", rate = -2, time = 0.5) |>
        et(c(0.3, 0.7, 1, 2.2, 4, 6, 8, 12))
    )
  )
  .rel <- function(a, b) max(abs(a - b)) / max(abs(b))
  .prepCache <- new.env()
  .prep <- function(k) {
    .key <- paste(c(k$txt, k$cs), collapse = "|")
    if (is.null(.prepCache[[.key]])) {
      .prepCache[[.key]] <- .prep0(k)
    }
    .prepCache[[.key]]
  }
  .prep0 <- function(k) {
    .x <- .rxAdjointExpand(k$txt, k$cs, slots = FALSE, vjp = TRUE, jac = FALSE)
    .mod <- rxode2(.x$text)
    list(
      x = .x,
      mod = .mod,
      states = rxStateOde(rxode2(k$txt)),
      vjp = .rxAdjointVjpModel(.mod, .x$vjpText),
      fwd = rxode2(k$txt, calcSens = k$cs)
    )
  }
  .cover <- function(k, nb) {
    set.seed(3)
    matrix(rnorm(sum(as.data.frame(k$ev)$evid == 0) * nb), ncol = nb)
  }
  .seeded <- function(k, pp, method, tol, cover = .cover(k, length(pp$states)), cores = 1L, ...) {
    .rxContAdj(1)
    on.exit(.rxContAdj(0))
    .rxAdjointSeeded(
      pp$mod,
      .p0[k$cs],
      k$ev,
      list(cover),
      pp$x$np,
      method = method,
      vjp = pp$vjp,
      atol = tol,
      rtol = tol,
      cores = cores,
      ...
    )
  }
  # gradient of sum cover . z(t_o) from the forward sensitivity states
  .fwdGrad <- function(k, pp, method, tol) {
    .cv <- .cover(k, length(pp$states))
    .s <- as.data.frame(rxSolve(
      pp$fwd,
      .p0[k$cs],
      k$ev,
      method = method,
      atol = tol,
      rtol = tol,
      atolSens = tol,
      rtolSens = tol,
      addDosing = FALSE
    ))
    vapply(
      k$cs,
      function(p) {
        sum(vapply(
          seq_along(pp$states),
          function(j) sum(.cv[, j] * .s[[paste0("rx__sens_", pp$states[j], "_BY_", p, "__")]]),
          0
        ))
      },
      0
    )
  }
  .fdCache <- new.env()
  .fdGrad <- function(k, pp) {
    .key <- paste(c(deparse(as.data.frame(k$ev)), k$txt, k$cs), collapse = "|")
    if (is.null(.fdCache[[.key]])) {
      .fdCache[[.key]] <- .fdGrad0(k, pp)
    }
    .fdCache[[.key]]
  }
  .fdGrad0 <- function(k, pp) {
    .cv <- .cover(k, length(pp$states))
    .f <- .adjFd(k$txt, k$ev, .p0[k$cs], k$cs)
    vapply(
      k$cs,
      function(p) {
        sum(vapply(
          seq_along(pp$states),
          function(j) sum(.cv[, j] * .f[[paste0("rx__sens_", pp$states[j], "_BY_", p, "__")]]),
          0
        ))
      },
      0
    )
  }
  # (liblsoda, sdirk43 and rk4 run a subset of the tables)
  .few <- c("bolusF", "FplusAlag", "rate", "dataRateF", "replaceF", "obsAtReset", "infAndBolus", "overlapDur")
  for (.meth in c("dop853", "liblsoda", "sdirk43")) {
    test_that(
      paste0("continuous adjoint events on ", .meth, ": gradients match forward sensitivities and finite differences"),
      {
        skip_if_not_installed("symengine")
        .tol <- 1e-10
        for (.nm in if (.meth != "dop853") .few else names(.cases)) {
          .k <- .cases[[.nm]]
          .pp <- .prep(.k)
          .r <- suppressWarnings(.seeded(.k, .pp, .meth, .tol))
          expect_equal(.r$ok, 1L, label = paste(.nm, "ok"))
          .g <- as.vector(.r$grad)
          .fd <- suppressWarnings(.fdGrad(.k, .pp))
          expect_lt(.rel(.g, .fd), 2e-7, label = paste(.nm, "vs finite differences"))
          # (the forward sensitivities of a replace / multiply into a state with a modeled F ignore dF/dp)
          if (!.nm %in% c("replaceF", "multiplyF")) {
            .fw <- suppressWarnings(.fwdGrad(.k, .pp, .meth, .tol))
            expect_lt(.rel(.g, .fw), 2e-6, label = paste(.nm, "vs forward sensitivities"))
          }
        }
      }
    )
  }

  test_that("continuous adjoint events: 1 and 4 threads give identical gradients", {
    skip_if_not_installed("symengine")
    .k <- .cases$FplusAlag
    .pp <- .prep(.k)
    .ev8 <- do.call(
      rbind,
      lapply(1:8, function(i) {
        .d <- as.data.frame(et(amt = 100 * (1 + 0.1 * i), cmt = "depot", addl = 2, ii = 6) |> et(.obs))
        .d$id <- i
        .d
      })
    )
    .cv <- lapply(1:8, function(i) {
      set.seed(i)
      matrix(rnorm(length(.obs) * 2), length(.obs), 2)
    })
    .run <- function(cores, method) {
      .rxContAdj(1)
      on.exit(.rxContAdj(0))
      .rxAdjointSeeded(
        .pp$mod,
        .p0[.k$cs],
        .ev8,
        .cv,
        .pp$x$np,
        method = method,
        vjp = .pp$vjp,
        atol = 1e-10,
        rtol = 1e-10,
        cores = cores
      )
    }
    for (.meth in c("dop853", "liblsoda")) {
      .r1 <- .run(1L, .meth)
      .r4 <- .run(4L, .meth)
      expect_equal(.r1$ok, rep(1L, 8L))
      expect_true(all(is.finite(.r1$grad)))
      expect_identical(.r1$grad, .r4$grad)
    }
  })

  # rk4 (a fixed step: hmin) takes the same events, against dop853's gradient; 1 and 4 threads identical
  test_that("continuous adjoint events on rk4: gradients match dop853 and are identical for 1 and 4 threads", {
    skip_if_not_installed("symengine")
    for (.nm in .few) {
      .k <- .cases[[.nm]]
      .pp <- .prep(.k)
      .a <- suppressWarnings(.seeded(.k, .pp, "rk4", 1e-8, hmin = 0.005))
      .d <- suppressWarnings(.seeded(.k, .pp, "dop853", 1e-10))
      expect_equal(c(.a$ok, .d$ok), c(1L, 1L), label = paste(.nm, "ok"))
      expect_lt(.rel(as.vector(.a$grad), as.vector(.d$grad)), 1e-5, label = paste(.nm, "rk4 vs dop853"))
    }
    .k <- .cases$infAndBolus
    .pp <- .prep(.k)
    .ev8 <- do.call(
      rbind,
      lapply(1:8, function(i) {
        .d <- as.data.frame(
          et(amt = 100 * (1 + 0.1 * i), cmt = "central", rate = -2) |> et(amt = 50, cmt = "depot", time = 1) |> et(.obs)
        )
        .d$id <- i
        .d
      })
    )
    .cv <- lapply(1:8, function(i) {
      set.seed(i)
      matrix(rnorm(length(.obs) * 2), length(.obs), 2)
    })
    .run <- function(cores) {
      .rxContAdj(1)
      on.exit(.rxContAdj(0))
      .rxAdjointSeeded(
        .pp$mod,
        .p0[.k$cs],
        .ev8,
        .cv,
        .pp$x$np,
        method = "rk4",
        vjp = .pp$vjp,
        atol = 1e-8,
        rtol = 1e-8,
        hmin = 0.005,
        cores = cores
      )
    }
    .r1 <- .run(1L)
    .r4 <- .run(4L)
    expect_equal(.r1$ok, rep(1L, 8L))
    expect_identical(.r1$grad, .r4$grad)
  })

  test_that("continuous adjoint events: unsupported records decline with one message", {
    skip_if_not_installed("symengine")
    # turning a compartment off is not a jump the engine differentiates
    .k <- .mk(NULL, .cs3, et(amt = 100, cmt = "depot") |> et(time = 3, cmt = "-depot") |> et(.obs))
    .pp <- .prep(.k)
    .msgs <- character(0)
    .o1 <- capture.output(
      .o2 <- capture.output(
        .r <- withCallingHandlers(
          .seeded(.k, .pp, "dop853", 1e-10),
          warning = function(w) {
            .msgs <<- c(.msgs, conditionMessage(w))
            invokeRestart("muffleWarning")
          }
        ),
        type = "output"
      ),
      type = "message"
    )
    .msgs <- c(.msgs, .o1, .o2)
    expect_equal(.r$ok, 0L)
    expect_equal(sum(grepl("continuous adjoint", .msgs)), 1L)
  })

  # a stiff liblsoda forward with events: the BDF steps are mirrored by the backward
  test_that("continuous adjoint events: a stiff liblsoda forward (BDF steps) matches finite differences", {
    skip_if_not_installed("symengine")
    .k <- .mk("d/dt(eff) <- 2000 * (central / v - eff)", .cs3, .e1)
    .pp <- .prep(.k)
    .r <- suppressWarnings(.seeded(.k, .pp, "liblsoda", 1e-9))
    expect_equal(.r$ok, 1L)
    expect_lt(.rel(as.vector(.r$grad), suppressWarnings(.fdGrad(.k, .pp))), 1e-4)
  })
})
