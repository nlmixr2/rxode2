rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The adjoint's delayed-state term is the exact transpose of the steps'
  # history lookups, so the error does not depend on the step size: the
  # default adaptive steps and a small step cap agree with the exact
  # derivative.  With no history before the dose, the method of steps gives
  # central(t) = 10 * sum_{n tau <= t} (-k (t - n tau))^n / n!; a finite
  # difference of solves is not exact enough to check against (its error
  # changes with the compiler).
  .txt <- "d/dt(central) <- -k * delay(central, tau)"
  .p <- c(k = 0.3, tau = 2)
  .obs <- seq(0.7, 15, by = 1.7)
  .ev <- et(amt = 10, cmt = "central") |> et(.obs)
  .truth <- vapply(
    .obs,
    function(.t) {
      .n <- seq_len(floor(.t / .p[["tau"]]))
      sum(10 * .n * (-1)^.n * .p[["k"]]^(.n - 1) * (.t - .n * .p[["tau"]])^.n / factorial(.n))
    },
    numeric(1)
  )
  .adj <- rxode2(.rxAdjointExpand(.txt, "k")$text)
  .errAt <- function(meth, hmax) {
    .s <- as.data.frame(rxSolve(
      .adj,
      .ev,
      params = .p,
      method = meth,
      atol = 1e-10,
      rtol = 1e-10,
      hmax = hmax,
      hmin = if (meth == "rk4s" && hmax == 0) 0.01 else 0,
      cores = 1
    ))
    max(abs(.s$rx__sens_central_BY_k__ - .truth))
  }

  test_that("the one-step delay() adjoint is exact at every step size", {
    for (.meth in c("dop853s", "rk4s", "ros4s", "radauiia5s")) {
      for (.hmax in c(0, 0.1, 0.0125)) {
        expect_lt(.errAt(.meth, .hmax), 1e-6, label = paste(.meth, .hmax))
      }
    }
  })

  # A stage at a step's end reads the history's slope from the left of a kink,
  # also with a Butcher node that is summed from the A row (dop853s).  The
  # system is linear, so doses inside the delay window superpose.
  .dose <- data.frame(time = c(0, 1.3, 6.1), amt = c(10, 5, 5))
  .truthAt <- function(t, tau) {
    .r <- vapply(
      seq_len(nrow(.dose)),
      function(.d) {
        .s <- t - .dose$time[.d]
        if (.s < 0) {
          return(c(0, 0))
        }
        .n <- seq_len(floor(.s / tau))
        .a <- .dose$amt[.d] * (-.p[["k"]])^.n
        c(
          sum(.a * .n / .p[["k"]] * (.s - .n * tau)^.n / factorial(.n)),
          sum(-.a * .n * (.s - .n * tau)^(.n - 1) / factorial(.n - 1))
        )
      },
      numeric(2)
    )
    rowSums(.r)
  }
  .adj2 <- rxode2(.rxAdjointExpand(.txt, c("k", "tau"))$text)

  test_that("the one-step delay() adjoint of the delay is exact with doses inside the delay window", {
    for (.meth in c("dop853s", "rk4s", "ros4s", "radauiia5s")) {
      for (.tau in c(0.3, 2, 4.7)) {
        for (.t in list(.obs, 5.8)) {
          .e <- et(amt = 10, cmt = "central") |>
            et(amt = 5, cmt = "central", time = 1.3) |>
            et(amt = 5, cmt = "central", time = 6.1) |>
            et(.t)
          .s <- as.data.frame(rxSolve(
            .adj2,
            .e,
            params = c(k = 0.3, tau = .tau),
            method = .meth,
            atol = 1e-12,
            rtol = 1e-12,
            hmin = if (.meth == "rk4s") 0.01 else 0,
            cores = 1
          ))
          .tr <- vapply(.t, .truthAt, numeric(2), tau = .tau)
          .err <- max(abs(rbind(.s$rx__sens_central_BY_k__, .s$rx__sens_central_BY_tau__) - .tr))
          expect_lt(.err, 1e-6, label = paste(.meth, .tau, length(.t)))
        }
      }
    }
  })
  test_that("the delay() adjoint of the delay is exact for steps equal to the delay", {
    # hini = hmax = tau: every step is one delay long, so the end stage reads the history at a dose's jump
    for (.g in list(
      list("dop853s", 0.5),
      list("dop853s", 1),
      list("dop853s", 2),
      list("k87s", 0.5),
      list("k87s", 1),
      list("k87s", 2)
    )) {
      .meth <- .g[[1]]
      .tau <- .g[[2]]
      .t <- 2.9 * .tau
      .s <- as.data.frame(rxSolve(
        .adj2,
        et(amt = 10, cmt = "central") |> et(.t),
        params = c(k = 0.3, tau = .tau),
        method = .meth,
        atol = 1e-8,
        rtol = 1e-8,
        hini = .tau,
        hmax = .tau,
        cores = 1
      ))
      .n <- seq_len(floor(.t / .tau))
      .a <- 10 * (-0.3)^.n
      .tr <- c(
        sum(.a * .n / 0.3 * (.t - .n * .tau)^.n / factorial(.n)),
        sum(-.a * .n * (.t - .n * .tau)^(.n - 1) / factorial(.n - 1))
      )
      .err <- max(abs(c(.s$rx__sens_central_BY_k__, .s$rx__sens_central_BY_tau__) - .tr))
      expect_lt(.err, 1e-6, label = paste(.meth, .tau))
    }
  })
  test_that("the f78s delay() adjoint of an f() reads a step's start from the right", {
    # f78s' stage 11 node is 2.8e-17, not 0; the step starting one delay after the second dose reads its jump
    .m <- rxode2(.rxAdjointExpand(paste0(.txt, "f(central) = fc\n"), c("k", "tau", "fc"))$text)
    .e <- et(amt = 10, cmt = "central") |>
      et(amt = 5, cmt = "central", time = 1.3) |>
      et(5.8)
    for (.tau in c(0.5, 1, 2)) {
      .s <- as.data.frame(rxSolve(
        .m,
        .e,
        params = c(k = 0.3, tau = .tau, fc = 1),
        method = "f78s",
        atol = 1e-10,
        rtol = 1e-10,
        hini = .tau,
        hmax = .tau,
        cores = 1
      ))
      # linear in fc, so d/dfc at fc = 1 is the solution itself
      .tr <- sum(vapply(
        seq_len(2),
        function(.d) {
          .u <- 5.8 - .dose$time[.d]
          .n <- 0:floor(.u / .tau)
          .dose$amt[.d] * sum((-0.3)^.n * (.u - .n * .tau)^.n / factorial(.n))
        },
        numeric(1)
      ))
      expect_lt(abs(.s$rx__sens_central_BY_fc__ - .tr), 1e-6, label = paste(.tau))
    }
  })
})
