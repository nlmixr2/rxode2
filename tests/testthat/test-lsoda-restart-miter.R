rxTest({
  # A dose restarts liblsoda with the Adams method.  When the segment before it ended in the stiff method, the restart
  # keeps that method's chord iteration, which hides the stiffness from the method switch: Adams steps far past their
  # stability limit, whose reversal liblsodaadj cannot trust.  The forward solve liblsodaadj records restarts with the
  # method and its own corrector; every other liblsoda solve is as before.
  .lrm <- list(
    tmdd = list(
      text = "
        d/dt(depot) <- -ka*depot
        d/dt(L) <- ka*depot/v - cl/v*L - kon*L*R + koff*C
        d/dt(R) <- ksyn - kdeg*R - kon*L*R + koff*C
        d/dt(C) <- kon*L*R - koff*C - kint*C
        R(0) <- ksyn/kdeg",
      p = c(ka = 1.2, cl = 0.3, v = 3, kon = 400, koff = 0.8, ksyn = 0.6, kdeg = 0.3, kint = 0.1)
    ),
    effect = list(
      text = "
        d/dt(depot) <- -ka*depot
        d/dt(center) <- ka*depot - cl/v*center
        d/dt(ce) <- ke0*(center/v - ce)",
      p = c(ka = 1.5, cl = 2.7, v = 31, ke0 = 2000)
    )
  )

  test_that("liblsodaadj reverses a stiff model with a second dose at every tolerance", {
    skip_if_not_installed("symengine")
    withr::local_options(rxode2.useLinCmt = FALSE)
    .t <- c(0.4, 1.1, 2.3, 4.2, 8.1, 11.3, 13.7, 16.4, 23.9)
    .ev <- as.data.frame(et(amt = 10, cmt = "depot", ii = 12, addl = 1) |> et(.t))
    .n <- 4L
    .evn <- do.call(rbind, lapply(seq_len(.n), function(i) cbind(id = i, .ev)))
    for (.nm in names(.lrm)) {
      .s <- .lrm[[.nm]]
      .cs <- names(.s$p)
      .p <- do.call(rbind, lapply(seq_len(.n), function(i) data.frame(id = i, t(.s$p * (1 + 0.02 * i)))))
      .x <- .rxAdjointExpand(.s$text, .cs, stiff = FALSE, slots = FALSE)
      .m <- rxode2(.x$text)
      .cv <- lapply(seq_len(.n), function(i) matrix(1, length(.t), length(.x$st)))
      .f <- rxSolve(
        rxode2(.s$text, calcSens = .cs),
        .p,
        .evn,
        method = "liblsoda",
        atol = 1e-12,
        rtol = 1e-12,
        atolSens = 1e-12,
        rtolSens = 1e-12,
        returnType = "data.frame"
      )
      .ref <- vapply(
        .cs,
        function(q) {
          .r <- rowSums(.f[, sprintf("rx__sens_%s_BY_%s__", .x$st, q)])
          as.vector(tapply(.r, .f$id, sum))
        },
        numeric(.n)
      )
      .sc <- rep(pmax(apply(abs(.ref), 2, max), 1e-3), each = .n)
      for (.tol in c(1e-6, 1e-8, 1e-10)) {
        .lab <- paste(.nm, .tol)
        .r <- expect_no_warning(.rxAdjointSeeded(
          .m,
          .p,
          .evn,
          NULL,
          .x$np,
          passes = list(list(.cv)),
          method = "liblsodaadj",
          atol = .tol,
          rtol = .tol,
          cores = 1L
        ))
        expect_equal(.r$ok, rep(1L, .n), label = .lab)
        # steps past the stability limit of the Adams formula: only a few right before a switch to the stiff method
        expect_true(all(.r$info[, 3] < 0.01 * .r$info[, 1]), label = paste("steps past the limit,", .lab))
        expect_lt(max(abs(.r$grad[[1]][[1]] - .ref) / .sc), 100 * .tol)
      }
    }
  })

  # the states of the forward solve liblsodaadj records
  .recorded <- function(text, p, ev, ...) {
    .m <- rxode2(.rxAdjointExpand(text, names(p), stiff = FALSE, slots = FALSE)$text)
    rxSolve(.m, p, ev, method = "liblsodaadj", cores = 1L, ...)
  }

  test_that("the recorded solve of a very stiff model passes a restart that follows a stiff stretch", {
    # with functional iteration alone after such a dose (ODEPACK) the Adams corrector converges at once with its error
    # estimate at roundoff: the method switch then never sees the stiffness and the solve runs into maxsteps
    skip_if_not_installed("symengine")
    withr::local_options(rxode2.useLinCmt = FALSE)
    .txt <- "
      d/dt(S) <- -kon*S*E + koff*C
      d/dt(E) <- -kon*S*E + (koff + kcat)*C
      d/dt(C) <- kon*S*E - (koff + kcat)*C
      E(0) <- 0.5"
    .e <- et(amt = 500, rate = 250, ii = 12, addl = 6) |> et(seq(1, 84, 4))
    for (.kon in c(30, 100, 1e5)) {
      .p <- c(kon = .kon, koff = 1, kcat = 20)
      .r <- .recorded(.txt, .p, .e, atol = 1e-8, rtol = 1e-8)
      .ref <- rxSolve(rxode2(.txt), .p, .e, method = "bdf", atol = 1e-12, rtol = 1e-12, maxsteps = 500000L)
      expect_equal(.r$S, .ref$S, tolerance = 1e-6, label = paste("kon", .kon))
    }
  })

  test_that("the recorded solve's iterated steady state settles when an interval switches to the stiff method", {
    # restarting each interval in the method of its last step alternated between Adams and BDF, so the steady state
    # iteration never settled
    skip_if_not_installed("symengine")
    withr::local_options(rxode2.useLinCmt = FALSE)
    .txt <- "
      d/dt(depot) <- -ka*depot
      d/dt(center) <- ka*depot - (k10 + k12)*center + k21*peri
      d/dt(peri) <- k12*center - k21*peri"
    .p <- c(ka = 2.083, k10 = 0.4905, k12 = 0.07189, k21 = 0.09532)
    .e <- et(amt = 1.8, ii = 24, ss = 1) |> et(c(1, 6, 12, 30))
    .r <- .recorded(.txt, .p, .e, atol = 1e-4, rtol = 1e-4)
    expect_lt(sum(.r$counts$dadt), 20000)
  })
})
