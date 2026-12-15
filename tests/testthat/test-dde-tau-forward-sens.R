rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A dose into a state read by delay(y, tau(p)) makes the forward sensitivity
  # jump by -(d f/d delay) * [y] * d tau/dp at t_dose + tau.  The jump must be
  # applied once, also when the solve recurses (here: after generating the
  # Jacobian the default method needs).
  .txt <- "d/dt(central) <- -k * delay(central, tau)"
  .p <- c(k = 0.3, tau = 2)
  # observations off the breaking points (t_dose + n*tau), where a central
  # difference straddles a kink
  .scen <- list(
    doseT0 = et(amt = 10, cmt = "central") |> et(c(0.7, 2.4, 4.1, 5.8, 7.5)),
    doseLater = et(amt = 10, cmt = "central", time = 1) |> et(c(1.7, 3.4, 5.1, 6.8, 8.5)),
    twoDoses = et(amt = 10, cmt = "central") |>
      et(amt = 5, cmt = "central", time = 3) |>
      et(c(0.7, 2.4, 4.1, 5.8, 7.5, 9.6, 11.6))
  )
  .fd <- function(ev) {
    .m <- rxode2(.txt)
    .h <- 1e-5
    .pu <- .p
    .pd <- .p
    .pu["tau"] <- .pu["tau"] + .h
    .pd["tau"] <- .pd["tau"] - .h
    (rxSolve(.m, ev, params = .pu, atol = 1e-12, rtol = 1e-12)$central -
      rxSolve(.m, ev, params = .pd, atol = 1e-12, rtol = 1e-12)$central) /
      (2 * .h)
  }

  test_that("the forward tau sensitivity applies the dose-induced jump once", {
    for (.nm in names(.scen)) {
      .ev <- .scen[[.nm]]
      .ref <- .fd(.ev)
      expect_gt(max(abs(.ref)), 2)
      for (.es in list(NULL, "fd", "jump")) {
        .m <- if (is.null(.es)) {
          rxode2(.txt, calcSens = c("k", "tau"))
        } else {
          rxode2(.txt, calcSens = c("k", "tau"), eventSens = .es)
        }
        .s <- as.data.frame(rxSolve(.m, .ev, params = .p, atol = 1e-10, rtol = 1e-10))
        # the finite difference itself is accurate to about 1e-5 here
        expect_lt(
          max(abs(.s$rx__sens_central_BY_tau__ - .ref)),
          1e-4,
          label = paste(.nm, if (is.null(.es)) "default" else .es)
        )
      }
    }
  })

  test_that("the forward tau sensitivity of a steady-state bolus applies its jumps (#2403)", {
    .txt2 <- "d/dt(a) <- -k*a\nd/dt(b) <- k*delay(a, tau) - kb*b"
    .p2 <- c(k = 0.5, kb = 0.3, tau = 1.2)
    .fd2 <- function(ev, p, txt = .txt2) {
      .m <- rxode2(txt)
      vapply(
        names(p),
        function(.n) {
          .h <- 1e-4 * p[[.n]]
          .pu <- .pd <- p
          .pu[.n] <- p[[.n]] + .h
          .pd[.n] <- p[[.n]] - .h
          (rxSolve(.m, ev, params = .pu, atol = 1e-13, rtol = 1e-13, method = "dop853")$b -
            rxSolve(.m, ev, params = .pd, atol = 1e-13, rtol = 1e-13, method = "dop853")$b) /
            (2 * .h)
        },
        numeric(nrow(as.data.frame(ev)[as.data.frame(ev)$evid == 0, ]))
      )
    }
    .tt <- c(0.3, 0.7, 1.4, 2.2, 3.1, 4.4, 5.5, 6.6, 8.3)
    # observations off the jump times (dose + tau + n*ii)
    .scen <- list(
      ss1 = list(et(amt = 10, cmt = "a", ss = 1, ii = 4) |> et(.tt), .p2),
      ss1Later = list(et(amt = 10, cmt = "a", time = 3, ss = 1, ii = 4) |> et(.tt + 3), .p2),
      tauOverIi = list(et(amt = 10, cmt = "a", ss = 1, ii = 4) |> et(.tt + 0.05), c(k = 0.5, kb = 0.3, tau = 5.3)),
      tauIsIi = list(et(amt = 10, cmt = "a", ss = 1, ii = 4) |> et(.tt), c(k = 0.5, kb = 0.3, tau = 4)),
      ssAddl = list(et(amt = 10, cmt = "a", ss = 1, ii = 4, addl = 2) |> et(c(.tt, 9.1, 10.5, 13.4)), .p2),
      ss2 = list(
        et(amt = 10, cmt = "a", time = 2) |>
          et(amt = 5, cmt = "a", time = 6, ss = 2, ii = 4) |>
          et(c(.tt, 9.1, 10.5, 13.4)),
        .p2
      )
    )
    .m2 <- rxode2(.txt2, calcSens = names(.p2))
    for (.nm in names(.scen)) {
      .ev <- .scen[[.nm]][[1L]]
      .p <- .scen[[.nm]][[2L]]
      .ref <- .fd2(.ev, .p)
      .s <- as.data.frame(rxSolve(.m2, .ev, params = .p, atol = 1e-10, rtol = 1e-10))
      for (.n in names(.p)) {
        .r <- .ref[, .n]
        expect_lt(
          max(abs(.s[[paste0("rx__sens_b_BY_", .n, "__")]] - .r)) / max(abs(.r)),
          1e-5,
          label = paste(.nm, .n)
        )
      }
    }
    # one steady-state dose (minSS = maxSS = 1): no cycle doses, only the record's jump
    .ev <- et(amt = 10, cmt = "a", ss = 1, ii = 4) |> et(.tt)
    .m0 <- rxode2(.txt2)
    .h <- 1e-4
    .pu <- .pd <- .p2
    .pu["tau"] <- .pu["tau"] + .h
    .pd["tau"] <- .pd["tau"] - .h
    .ref <- (rxSolve(.m0, .ev, params = .pu, minSS = 1, maxSS = 1, atol = 1e-13, rtol = 1e-13)$b -
      rxSolve(.m0, .ev, params = .pd, minSS = 1, maxSS = 1, atol = 1e-13, rtol = 1e-13)$b) /
      (2 * .h)
    .s <- as.data.frame(rxSolve(.m2, .ev, params = .p2, minSS = 1, maxSS = 1, atol = 1e-10, rtol = 1e-10))
    expect_lt(max(abs(.s$rx__sens_b_BY_tau__ - .ref)) / max(abs(.ref)), 1e-5, label = "minSS = maxSS = 1")
    # a lagged steady-state dose
    .txt3 <- paste0(.txt2, "\nalag(a) <- 0.7")
    .m3 <- rxode2(.txt3, calcSens = names(.p2))
    .ev <- et(amt = 10, cmt = "a", ss = 1, ii = 4) |> et(.tt)
    .ref <- .fd2(.ev, .p2, .txt3)
    .s <- as.data.frame(rxSolve(.m3, .ev, params = .p2, atol = 1e-10, rtol = 1e-10))
    expect_lt(max(abs(.s$rx__sens_b_BY_tau__ - .ref[, "tau"])) / max(abs(.ref[, "tau"])), 1e-5, label = "alag")
    # the dense odeint solvers, whose pushed jump must not refill earlier outputs
    .ref <- .fd2(.ev, .p2)
    for (.meth in c("ros4", "dop5", "bs")) {
      .s <- as.data.frame(rxSolve(.m2, .ev, params = .p2, atol = 1e-10, rtol = 1e-10, method = .meth))
      expect_lt(max(abs(.s$rx__sens_b_BY_tau__ - .ref[, "tau"])) / max(abs(.ref[, "tau"])), 1e-4, label = .meth)
    }
  })
})
