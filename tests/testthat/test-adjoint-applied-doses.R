rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The reversal reads the doses the solve applied, in that order: a dose that a reset, a steady-state dose or a
  # switched-off compartment cancelled has no term, and what was applied before keeps its terms.  Against Richardson
  # differences of the plain solve.
  .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center - vm*center/(5 + center)"
  .txtF <- paste0(.base, "\nf(center) <- exp(tf)")
  .txtL <- paste0(.base, "\nalag(center) <- exp(tl)")
  .pF <- c(ka = 1.2, k = 0.2, vm = 0.4, tf = -0.3)
  .pL <- c(ka = 1.2, k = 0.25, vm = 0.4, tl = log(0.5))
  .obs <- c(0.43, 3.03, 4.73, 5.33, 6.63, 8.93, 10.33, 12.73, 14.13, 17.53, 24.63)
  .ctl <- list(ssAtol = 1e-13, ssRtol = 1e-13, maxSS = 50000, rateAtDoseTime = TRUE, durAtDoseTime = TRUE)

  .states <- c("depot", "center")
  .solve <- function(m, ev, p) {
    as.data.frame(do.call(rxSolve, c(list(m, ev, params = p, method = "dop853", atol = 1e-13, rtol = 1e-13), .ctl)))
  }
  .diffs <- function(txt, ev, p) {
    .m <- rxode2(txt)
    .one <- function(n, h) {
      .u <- .d <- p
      .u[n] <- p[n] + h
      .d[n] <- p[n] - h
      as.matrix(.solve(.m, ev, .u)[.states] - .solve(.m, ev, .d)[.states]) / (2 * h)
    }
    lapply(setNames(names(p), names(p)), function(n) (4 * .one(n, 5e-5) - .one(n, 1e-4)) / 3)
  }
  .methods <- c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")
  # the largest relative error of the per-observation and of the seeded sweep, over the methods
  .err <- function(txt, ev, p) {
    .f <- .diffs(txt, ev, p)
    .ev <- as.data.frame(ev)
    .ev$id <- 1L
    .w <- cbind(sin(seq_len(sum(.ev$evid == 0))), cos(seq_len(sum(.ev$evid == 0))))
    .fs <- vapply(.f, function(x) sum(x * .w), 0)
    max(vapply(
      .methods,
      function(m) {
        .arg <- c(list(method = m, atol = 1e-10, rtol = 1e-10), .ctl)
        .a <- as.data.frame(do.call(rxSolveAdjointRk4, c(list(txt, ev, params = p, calcSens = names(p)), .arg)))
        .g <- do.call(rxSolveAdjointSeeded, c(list(txt, .ev, p, names(p), list(list(.w))), .arg))
        .e <- vapply(
          names(p),
          function(n) {
            .s <- as.matrix(.a[paste0("rx__sens_", .states, "_BY_", n, "__")])
            max(abs(.s - .f[[n]])) / max(abs(.f[[n]]), 1)
          },
          0
        )
        max(.e, if (.g$ok[1]) abs(.g$grad[[1]][1, ] - .fs) / max(abs(.fs)) else Inf)
      },
      0
    ))
  }

  # an infusion into center from t on, for d after its f(): given by its duration, or by its rate
  .inf <- list(
    dur = function(ev, t, d, ...) et(ev, amt = 60, time = t, cmt = "center", dur = d, ...),
    rate = function(ev, t, d, ...) et(ev, amt = 60, time = t, cmt = "center", rate = 60 * exp(-0.3) / d, ...)
  )
  .depot <- function(ev, t, ...) et(ev, amt = 50, time = t, cmt = "depot", ...)
  .reset <- function(ev, t) et(ev, time = t, evid = 3)

  for (.k in names(.inf)) {
    local({
      .i <- .inf[[.k]]
      .cases <- list(
        "the ignored stop leaves the next infusion alone" = et() |> .i(0, 6) |> .reset(4) |> .i(4.5, 4) |> .depot(6),
        "an infusion that starts at the ignored stop" = et() |> .i(0, 6) |> .reset(4) |> .i(6, 4),
        "a steady-state dose cancels" = et() |> .i(0, 6) |> .depot(4, ii = 12, ss = 1) |> .i(4.5, 4) |> .depot(6),
        "two cancelled infusions" = et() |> .i(0, 6) |> .i(1, 6) |> .reset(4) |> .i(4.5, 4) |> .depot(6) |> .depot(7),
        "an infusion at the time of an ss = 1 dose" = et() |> .i(2, 3) |> .depot(2, ii = 12, ss = 1),
        "an infusion at the time of an ss = 2 dose" = et() |> .i(2, 3) |> .depot(2, ii = 12, ss = 2),
        "a reset cuts every period of a long ss infusion" = et() |>
          .i(2, 9, ii = 6, ss = 1) |>
          .reset(3.5) |>
          .depot(3.6)
      )
      for (.n in names(.cases)) {
        test_that(paste0(.n, " (", .k, ")"), {
          expect_lt(.err(.txtF, .cases[[.n]] |> et(.obs), .pF), 1e-6)
        })
      }
    })
  }

  .ssL <- function(d, ss = 1) et(amt = 10 * d, rate = 10, time = 1, ii = 4, ss = ss, cmt = "center")
  for (.l in c(0.5, 2.7)) {
    for (.d in c(2, 4, 6, 8, 10.4)) {
      for (.r in c(7, 40)) {
        test_that(paste("a later reset keeps the lag terms of applied doses: lag", .l, "duration", .d, "reset", .r), {
          .p <- .pL
          .p[["tl"]] <- log(.l)
          .ev <- .ssL(.d) |> .reset(.r) |> et(amt = 20, time = .r + 0.2, cmt = "depot") |> et(.obs)
          expect_lt(.err(.txtL, .ev, .p), 1e-6)
        })
      }
    }
  }

  # rate() and dur() are read at each dose's own record: a covariate that differs between the doses
  .covEv <- function(rate, ii, ss) {
    .d <- data.frame(id = 1, time = c(0, 9.5, .obs), amt = 0, evid = 0, rate = 0, ii = 0, ss = 0, cmt = "center")
    .d[1:2, c("amt", "evid", "rate")] <- cbind(c(40, 30), 1, rate)
    .d[2, c("ii", "ss")] <- c(ii, ss)
    .d$wt <- ifelse(.d$time < 9, 1, 1.7)
    .d[order(.d$time), ]
  }
  .cov <- c(rate = "\nrate(center) <- 20*exp(-tm)*wt", dur = "\ndur(center) <- exp(tm)*wt")
  for (.k in names(.cov)) {
    for (.s in 0:2) {
      test_that(paste("a covariate in", .k, "that differs between the doses, ss", .s), {
        .p <- c(ka = 1.2, k = 0.25, vm = 0.4, tm = log(2))
        .ev <- .covEv(if (.k == "rate") -1 else -2, if (.s > 0) 6 else 0, .s)
        expect_lt(.err(paste0(.base, .cov[[.k]]), .ev, .p), 1e-6)
      })
    }
  }

  # Each ss = 2 dose adds the steady state of its own regimen, also next to another one at the same time
  .two <- function(t, s1, s2) {
    et(amt = 50, time = t, ii = 6, ss = s1, cmt = "depot") |> et(amt = 40, time = t, ii = 6, ss = s2, cmt = "center")
  }
  .twoInf <- function(t) {
    et(amt = 50, time = t, ii = 6, ss = 2, cmt = "depot") |>
      et(amt = 40, dur = 2, time = t, ii = 6, ss = 2, cmt = "center")
  }
  .same <- list(
    "two boluses" = .two(1, 2, 2),
    "two boluses at the first time" = .two(0, 2, 2),
    "a bolus and an infusion" = .twoInf(1),
    "an ss = 1 and an ss = 2 bolus" = .two(1, 1, 2),
    "an ss = 2 and an ss = 1 bolus" = .two(1, 2, 1),
    "an ss = 2 and an ss = 1 bolus at the first time" = .two(0, 2, 1),
    "three doses after an earlier one" = et(amt = 33, time = 0.3, cmt = "depot") |>
      et(amt = 50, time = 1, ii = 6, ss = 2, cmt = "depot") |>
      et(amt = 40, time = 1, ii = 6, ss = 2, cmt = "center") |>
      et(amt = 30, time = 1, ii = 4, ss = 2, cmt = "center")
  )
  for (.n in names(.same)) {
    test_that(paste("ss = 2 doses at one time:", .n), {
      .ev <- .same[[.n]] |> et(.obs)
      expect_lt(.err(.txtF, .ev, .pF), 1e-6)
      expect_lt(.err(.base, .ev, .pF[c("ka", "k", "vm")]), 1e-6)
    })
  }

  # (rows in the order of the data: time starts again at a reset)
  .rows <- function(...) {
    .r <- lapply(list(...), function(x) {
      utils::modifyList(list(time = 0, evid = 0, amt = 0, rate = 0, dur = 0, cmt = "center"), x)
    })
    do.call(rbind, lapply(.r, as.data.frame))
  }
  local({
    .o <- function(t) list(time = t)
    .r <- function(t) list(time = t, evid = 3)
    .a <- list(evid = 1, amt = 95, dur = 4)
    .b <- function(t) list(time = t, evid = 1, amt = 80, rate = 13)
    .restart <- list(
      "an infusion before a reset that restarts time" = .rows(.a, .o(5), .r(0), .b(2), .o(12.3)),
      "a dose at the time of the reset" = .rows(.a, .o(5), .r(0), .b(0), .o(3), .o(12.3)),
      "two resets in a row" = .rows(.a, .o(1), .r(5), .r(0), .b(2), .o(12.3)),
      "a bolus at the second reset" = .rows(.a, .o(1), .r(5), .r(0), list(evid = 1, amt = 80), .o(12.3)),
      "two restarts" = .rows(.a, .o(5), .r(0), .b(0), .o(3), .r(0), .b(2), .o(6))
    )
    for (.n in names(.restart)) {
      test_that(.n, {
        expect_lt(.err(.txtF, .restart[[.n]], .pF), 1e-6)
        expect_lt(.err(paste0(.txtF, "\ncenter(0) <- exp(tf)"), .restart[[.n]], .pF), 1e-6)
      })
    }
  })

  test_that("two records of one time with different values of a linear covariate", {
    .txt <- "linear(wt)\nd/dt(depot) <- -ka*wt*depot\nd/dt(center) <- ka*wt*depot - k*center"
    .ev <- .rows(list(evid = 1, amt = 100, cmt = "depot"), list(time = 1), list(time = 1), list(time = 3))
    .ev$wt <- c(1, 1.2, 1.5, 1.6)
    expect_lt(.err(.txt, .ev, c(ka = 0.4, k = 0.2)), 1e-6)
  })

  test_that("a constant infusion is one of the applied doses", {
    .ev <- et(amt = 0, rate = 3, ii = 0, ss = 1, time = 1, cmt = "center") |> .reset(5) |> .inf$dur(6, 2) |> et(.obs)
    expect_lt(.err(.txtF, .ev, .pF), 1e-6)
  })

  .cancelled <- et() |> .inf$dur(0, 6) |> .reset(4) |> .inf$dur(4.5, 4) |> .depot(6)
  test_that("a dose into a compartment the model does not have changes nothing", {
    .ev <- as.data.frame(.cancelled |> et(amt = 30, dur = 1, time = 0.5, cmt = 5) |> et(.obs))
    expect_lt(suppressWarnings(.err(.txtF, .ev, .pF)), 1e-6)
  })

  test_that("the gradients do not depend on the number of threads", {
    .evs <- list(.cancelled, .two(1, 2, 2), et() |> .depot(0), et() |> .inf$dur(2, 9, ii = 6, ss = 1) |> .reset(3.5))
    .ev <- do.call(
      rbind,
      lapply(seq_len(12), function(i) {
        .d <- etTrans(.evs[[(i - 1) %% 4 + 1]] |> et(.obs), rxode2(.txtF))
        data.frame(ID = i, as.data.frame(.d)[, c("TIME", "EVID", "AMT", "II", "DV")])
      })
    )
    .g <- function(cores) {
      as.data.frame(do.call(
        rxSolveAdjointRk4,
        c(list(.txtF, .ev, params = .pF, calcSens = names(.pF), method = "liblsodaadj", cores = cores), .ctl)
      ))
    }
    .g1 <- .g(1)
    expect_false(anyNA(.g1$rx__sens_center_BY_tf__))
    expect_identical(.g1, .g(4))
  })

  test_that("an interval-long steady-state infusion whose rate or end moves with f()", {
    .ev <- function(i) et() |> .inf[[i]](1, 4, ii = 4, ss = 1) |> et(.obs)
    expect_lt(.err(.txtF, .ev("dur"), .pF), 1e-6)
    # an end that moves: the state is at an equilibrium, and liblsodaadj's steps do not see the sensitivity
    .run <- function(me) {
      suppressWarnings(rxSolveAdjointRk4(
        .txtF,
        .ev("rate"),
        params = .pF,
        calcSens = names(.pF),
        method = me,
        atol = 1e-10,
        rtol = 1e-10,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 50000
      ))$rx__sens_center_BY_tf__
    }
    .fd <- .diffs(.txtF, .ev("rate"), .pF)[["tf"]]
    for (.me in c("dop853s", "ros4s", "radauiia5s")) {
      expect_lt(max(abs(.run(.me) - .fd[, "center"])) / max(abs(.fd)), 1e-6, label = .me)
    }
    expect_true(anyNA(.run("liblsodaadj")))
  })
})
