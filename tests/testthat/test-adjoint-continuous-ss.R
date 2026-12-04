rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # Steady-state doses in the continuous seeded adjoint (.rxContAdj): ss = 1 / 2 bolus and infusion, an infusion that
  # fills the interval and a continuous infusion.  The gradient of sum_o cover_o . z(t_o) against the forward
  # sensitivities of the same ss solve (tight steady-state tolerances) and Richardson finite differences.  It carries
  # the tolerance of the steady-state solve, so the comparison is to 1e-6, not to roundoff.
  .models <- list(
    oral = list(
      txt = paste(
        "ka <- exp(lka); cl <- exp(lcl); v <- exp(lv)",
        "d/dt(depot) <- -ka * depot",
        "d/dt(central) <- ka * depot - cl / v * central",
        sep = "\n"
      ),
      prm = c(lka = log(1.2), lcl = log(3), lv = log(30))
    ),
    # Michaelis-Menten elimination with a peripheral compartment
    mm = list(
      txt = paste(
        "ka <- exp(lka); vm <- exp(lvm); km <- exp(lkm); v <- exp(lv); q <- exp(lq); v2 <- exp(lv2)",
        "d/dt(depot) <- -ka * depot",
        "d/dt(central) <- ka * depot - vm * central / v / (km + central / v) - q / v * central + q / v2 * periph",
        "d/dt(periph) <- q / v * central - q / v2 * periph",
        sep = "\n"
      ),
      prm = c(lka = log(1.2), lvm = log(25), lkm = log(2), lv = log(30), lq = log(4), lv2 = log(40))
    )
  )
  .obs <- c(0.5, 1, 2, 4, 6, 8, 11, 13, 16, 24)
  .obs9 <- c(0.5, 1, 4, 6, 8, 11, 13, 16, 24)
  .obs8 <- c(0.5, 1, 2, 3, 4, 5, 6, 8, 12)
  .cases <- list(
    ss1bolus = list("oral", et(amt = 100, ii = 12, ss = 1, cmt = "depot") |> et(.obs)),
    ss1bolusLater = list(
      "oral",
      et(amt = 100, ii = 12, ss = 1, cmt = "depot") |> et(amt = 50, cmt = "depot", time = 12) |> et(.obs)
    ),
    ss1inf = list("oral", et(amt = 100, rate = 50, ii = 12, ss = 1, cmt = "depot") |> et(.obs)),
    ss1infLong = list("oral", et(amt = 100, rate = 20, ii = 4, ss = 1, cmt = "depot") |> et(.obs8)),
    ss1infFills = list("oral", et(amt = 100, rate = 25, ii = 4, ss = 1, cmt = "depot") |> et(.obs8)),
    ss1cont = list("oral", et(amt = 0, rate = 20, ii = 0, ss = 1, cmt = "central") |> et(.obs)),
    ss2bolus = list(
      "oral",
      et(amt = 70, cmt = "depot") |> et(amt = 100, ii = 12, ss = 2, cmt = "depot", time = 3) |> et(.obs9)
    ),
    ss2inf = list(
      "oral",
      et(amt = 70, cmt = "depot") |> et(amt = 100, rate = 50, ii = 12, ss = 2, cmt = "depot", time = 3) |> et(.obs9)
    ),
    ss1late = list(
      "oral",
      et(amt = 60, cmt = "depot") |>
        et(amt = 100, ii = 8, ss = 1, cmt = "depot", time = 5) |>
        et(c(0.5, 1, 2, 6, 7, 9, 13, 16, 24))
    ),
    ssTwo = list(
      "oral",
      et(amt = 100, ii = 12, ss = 1, cmt = "depot") |>
        et(amt = 60, ii = 8, ss = 1, cmt = "depot", time = 24) |>
        et(c(0.5, 2, 6, 11, 25, 26, 30, 36, 44))
    ),
    ssObsAtDose = list("oral", et(amt = 100, ii = 12, ss = 1, cmt = "depot") |> et(c(0, 0.5, 1, 2, 4, 8, 12, 24))),
    ssLast = list(
      "oral",
      et(amt = 100, cmt = "depot") |>
        et(c(0.5, 1, 2, 4, 8, 12)) |>
        et(amt = 100, ii = 12, ss = 1, cmt = "depot", time = 12)
    ),
    mm1bolus = list(
      "mm",
      et(amt = 100, ii = 12, ss = 1, cmt = "depot") |> et(amt = 50, cmt = "depot", time = 12) |> et(.obs)
    ),
    mm1inf = list("mm", et(amt = 100, rate = 50, ii = 12, ss = 1, cmt = "depot") |> et(.obs)),
    mm1cont = list("mm", et(amt = 0, rate = 10, ii = 0, ss = 1, cmt = "central") |> et(.obs)),
    mm2bolus = list(
      "mm",
      et(amt = 30, cmt = "depot") |> et(amt = 100, ii = 12, ss = 2, cmt = "depot", time = 3) |> et(.obs9)
    )
  )
  .rel <- function(a, b) max(abs(a - b)) / max(abs(b))
  .ssTol <- list(ssAtol = 1e-12, ssRtol = 1e-12, maxSS = 5000, minSS = 10)
  .prep <- local({
    .cache <- list()
    function(nm) {
      if (is.null(.cache[[nm]])) {
        .m <- .models[[nm]]
        .cs <- names(.m$prm)
        .x <- .rxAdjointExpand(.m$txt, .cs, slots = FALSE, vjp = TRUE, jac = FALSE)
        .mod <- rxode2(.x$text)
        .cache[[nm]] <<- list(
          cs = .cs,
          x = .x,
          mod = .mod,
          states = rxStateOde(rxode2(.m$txt)),
          vjp = .rxAdjointVjpModel(.mod, .x$vjpText),
          fwd = rxode2(.m$txt, calcSens = .cs)
        )
      }
      .cache[[nm]]
    }
  })
  .cover <- function(ev, nb) {
    set.seed(3)
    matrix(rnorm(sum(as.data.frame(ev)$evid == 0) * nb), ncol = nb)
  }
  .seeded <- function(nm, ev, method, tol, cores = 1L) {
    .pp <- .prep(nm)
    .rxContAdj(1)
    on.exit(.rxContAdj(0))
    .rxAdjointSeeded(
      .pp$mod,
      .models[[nm]]$prm,
      ev,
      list(.cover(ev, length(.pp$states))),
      .pp$x$np,
      method = method,
      vjp = .pp$vjp,
      atol = tol,
      rtol = tol,
      cores = cores
    )
  }
  .gradOf <- function(.pp, nm, ev, s) {
    .cv <- .cover(ev, length(.pp$states))
    vapply(
      .pp$cs,
      function(p) {
        sum(vapply(
          seq_along(.pp$states),
          function(j) sum(.cv[, j] * s[[paste0("rx__sens_", .pp$states[j], "_BY_", p, "__")]]),
          0
        ))
      },
      0
    )
  }
  .fwdGrad <- function(nm, ev) {
    .pp <- .prep(nm)
    .s <- as.data.frame(do.call(
      rxSolve,
      c(
        list(
          .pp$fwd,
          .models[[nm]]$prm,
          ev,
          atol = 1e-12,
          rtol = 1e-12,
          addDosing = FALSE,
          atolSens = 1e-12,
          rtolSens = 1e-12,
          ssAtolSens = 1e-12,
          ssRtolSens = 1e-12
        ),
        .ssTol
      )
    ))
    .gradOf(.pp, nm, ev, .s)
  }
  .fdGrad <- function(nm, ev) {
    .pp <- .prep(nm)
    .gradOf(.pp, nm, ev, .adjFd(.models[[nm]]$txt, ev, .models[[nm]]$prm, .pp$cs))
  }
  for (.meth in c("dop853", "liblsoda", "sdirk43")) {
    test_that(
      paste0(
        "continuous adjoint steady state on ",
        .meth,
        ": gradients match forward sensitivities and finite differences"
      ),
      {
        skip_if_not_installed("symengine")
        for (.nm in names(.cases)) {
          .ev <- .cases[[.nm]][[2]]
          .mn <- .cases[[.nm]][[1]]
          .r <- suppressWarnings(.seeded(.mn, .ev, .meth, 1e-8))
          expect_equal(.r$ok, 1L, label = paste(.nm, "ok"))
          .g <- as.vector(.r$grad)
          expect_lt(.rel(.g, .fwdGrad(.mn, .ev)), 5e-6, label = paste(.nm, "vs forward sensitivities"))
          expect_lt(.rel(.g, .fdGrad(.mn, .ev)), 5e-6, label = paste(.nm, "vs finite differences"))
        }
      }
    )
  }

  test_that("continuous adjoint steady state: 1 and 4 threads give identical gradients", {
    skip_if_not_installed("symengine")
    .pp <- .prep("oral")
    .ev8 <- do.call(
      rbind,
      lapply(1:8, function(i) {
        .d <- as.data.frame(
          et(amt = 100 * (1 + 0.1 * i), ii = 12, ss = 1, cmt = "depot") |>
            et(amt = 50, rate = 25 + i, ii = 8, ss = 1, cmt = "central", time = 24) |>
            et(c(0.5, 2, 6, 12, 25, 30, 40))
        )
        .d$id <- i
        .d
      })
    )
    .cv <- lapply(1:8, function(i) {
      set.seed(i)
      matrix(rnorm(7 * 2), 7, 2)
    })
    .run <- function(cores, method) {
      .rxContAdj(1)
      on.exit(.rxContAdj(0))
      .rxAdjointSeeded(
        .pp$mod,
        .models$oral$prm,
        .ev8,
        .cv,
        .pp$x$np,
        method = method,
        vjp = .pp$vjp,
        atol = 1e-8,
        rtol = 1e-8,
        cores = cores
      )
    }
    for (.meth in c("dop853", "liblsoda", "sdirk43")) {
      .r1 <- .run(1L, .meth)
      .r4 <- .run(4L, .meth)
      expect_equal(.r1$ok, rep(1L, 8L))
      expect_true(all(is.finite(.r1$grad)))
      expect_identical(.r1$grad, .r4$grad)
    }
  })

  test_that("continuous adjoint steady state: declined cases give one message", {
    skip_if_not_installed("symengine")
    .oneMsg <- function(txt, ev, cs, p) {
      .x <- .rxAdjointExpand(txt, cs, slots = FALSE, vjp = TRUE, jac = FALSE)
      .m <- rxode2(.x$text)
      .msgs <- character(0)
      .rxContAdj(1)
      on.exit(.rxContAdj(0))
      .o1 <- capture.output(
        .o2 <- capture.output(
          .r <- withCallingHandlers(
            .rxAdjointSeeded(
              .m,
              p,
              ev,
              list(.cover(ev, 2L)),
              .x$np,
              method = "dop853",
              vjp = .rxAdjointVjpModel(.m, .x$vjpText),
              atol = 1e-8,
              rtol = 1e-8
            ),
            warning = function(w) {
              .msgs <<- c(.msgs, conditionMessage(w))
              invokeRestart("muffleWarning")
            }
          ),
          type = "output"
        ),
        type = "message"
      )
      list(ok = .r$ok, n = sum(grepl("continuous adjoint", c(.msgs, .o1, .o2))))
    }
    .p <- c(.models$oral$prm, lF = log(0.8), llag = log(0.7))
    # a steady state with a lag time, and with a modeled F that depends on a parameter
    .a <- .oneMsg(
      paste(.models$oral$txt, "alag(depot) <- exp(llag)", sep = "\n"),
      et(amt = 100, ii = 12, ss = 1, cmt = "depot") |> et(.obs),
      c(names(.models$oral$prm), "llag"),
      .p
    )
    expect_equal(.a$ok, 0L)
    expect_equal(.a$n, 1L)
    .b <- .oneMsg(
      paste(.models$oral$txt, "f(depot) <- exp(lF)", sep = "\n"),
      et(amt = 100, ii = 12, ss = 1, cmt = "depot") |> et(.obs),
      c(names(.models$oral$prm), "lF"),
      .p
    )
    expect_equal(.b$ok, 0L)
    expect_equal(.b$n, 1L)
    # a model that reads time: the forward's ss cycles run on their own clock
    .lateSs <- et(amt = 60, cmt = "depot") |>
      et(amt = 100, ii = 8, ss = 1, cmt = "depot", time = 5) |>
      et(c(1, 6, 9, 13, 24))
    .c <- .oneMsg(
      sub("cl / v * central", "cl / v * central + pt * t", .models$oral$txt, fixed = TRUE),
      .lateSs,
      c(names(.models$oral$prm), "pt"),
      c(.p, pt = 0)
    )
    expect_equal(.c$ok, 0L)
    expect_equal(.c$n, 1L)
    # an F that moves with a parameter only at the ss dose's own record (a covariate)
    .evF <- as.data.frame(.lateSs)
    .evF$FLAG <- as.integer(.evF$time == 5)
    .evF$id <- 1L
    .d <- .oneMsg(
      paste(.models$oral$txt, "f(depot) <- exp(lF * FLAG)", sep = "\n"),
      .evF,
      c(names(.models$oral$prm), "lF"),
      c(.models$oral$prm, lF = 0)
    )
    expect_equal(.d$ok, 0L)
    expect_equal(.d$n, 1L)
  })

  test_that("continuous adjoint steady state: cover sets swept together match separate sweeps", {
    skip_if_not_installed("symengine")
    .pp <- .prep("oral")
    .rxContAdj(1)
    on.exit(.rxContAdj(0))
    for (.nm in c("ss2bolus", "ss1late")) {
      .ev <- .cases[[.nm]][[2]]
      .c1 <- .cover(.ev, 2L)
      .c2 <- -2 * .c1[rev(seq_len(nrow(.c1))), ]
      .run <- function(cv, ...) {
        .rxAdjointSeeded(
          .pp$mod,
          .models$oral$prm,
          .ev,
          list(cv),
          .pp$x$np,
          method = "dop853",
          vjp = .pp$vjp,
          atol = 1e-8,
          rtol = 1e-8,
          ...
        )
      }
      .rb <- .run(.c1, passes = list(list(list(.c1), list(.c2))), vjpLean = .pp$vjp)
      expect_equal(as.vector(.rb$grad[[1]][[1]]), as.vector(.run(.c1)$grad), tolerance = 1e-8)
      expect_equal(as.vector(.rb$grad[[1]][[2]]), as.vector(.run(.c2)$grad), tolerance = 1e-8)
    }
  })

  # the retrace backward carries steady-state doses exactly like the generic walk (the period histories take the generic row)
  test_that("continuous adjoint steady state: the retrace backward equals the generic walk (dop853, rk4, dop54)", {
    skip_if_not_installed("symengine")
    on.exit(.rxContAdj(backward = "retrace"))
    for (.meth in c("dop853", "rk4", "dop54")) {
      for (.nm in names(.cases)) {
        .ev <- .cases[[.nm]][[2]]
        .mn <- .cases[[.nm]][[1]]
        .g <- lapply(c("generic", "retrace"), function(b) {
          .rxContAdj(backward = b)
          suppressWarnings(.seeded(.mn, .ev, .meth, 1e-8))
        })
        expect_equal(c(.g[[1]]$ok, .g[[2]]$ok), c(1L, 1L), label = paste(.meth, .nm, "ok"))
        expect_lt(
          .rel(as.vector(.g[[2]]$grad), as.vector(.g[[1]]$grad)),
          5e-6,
          label = paste(.meth, .nm, "retrace vs generic")
        )
      }
    }
  })

  # the cover sets of one pass share one march; an interior ss dose marches its period history in between, and the
  # shared march over the earlier intervals walks the forward history again
  test_that("continuous adjoint steady state: cover sets sharing one march equal their own sweeps", {
    skip_if_not_installed("symengine")
    on.exit(.rxContAdj(backward = "retrace"))
    .rxContAdj(backward = "generic")
    for (.nm in c("ss2bolus", "ss2inf", "ss1late")) {
      .ev <- .cases[[.nm]][[2]]
      .mn <- .cases[[.nm]][[1]]
      .pp <- .prep(.mn)
      .nb <- length(.pp$states)
      .sets <- lapply(1:3, function(k) {
        set.seed(20 + k)
        matrix(rnorm(sum(as.data.frame(.ev)$evid == 0) * .nb), ncol = .nb)
      })
      .run <- function(passes) {
        .rxContAdj(1)
        on.exit(.rxContAdj(0))
        suppressWarnings(.rxAdjointSeeded(
          .pp$mod,
          .models[[.mn]]$prm,
          .ev,
          NULL,
          .pp$x$np,
          method = "dop853",
          vjp = .pp$vjp,
          atol = 1e-10,
          rtol = 1e-10,
          passes = passes
        ))$grad[[1]]
      }
      .one <- lapply(.sets, function(s) .run(list(list(s)))[[1]])
      .all <- .run(list(.sets))
      for (.k in 1:3) {
        expect_lt(.rel(as.vector(.all[[.k]]), as.vector(.one[[.k]])), 1e-6, label = paste(.nm, "set", .k))
      }
    }
  })

  # a stiff liblsoda forward with steady-state doses: the mirror march
  test_that("continuous adjoint steady state: a stiff liblsoda forward matches finite differences", {
    skip_if_not_installed("symengine")
    .models$stiff <<- list(
      txt = paste(.models$oral$txt, "d/dt(eff) <- 2000 * (central / v - eff)", sep = "\n"),
      prm = .models$oral$prm
    )
    .ev <- .cases$ss1bolusLater[[2]]
    .r <- suppressWarnings(.seeded("stiff", .ev, "liblsoda", 1e-9))
    expect_equal(.r$ok, 1L)
    expect_lt(.rel(as.vector(.r$grad), .fdGrad("stiff", .ev)), 1e-4)
  })

  # a replayed seeded solve with steady-state doses is identical to a solved one
  .kp <- function(what, m = NULL, n = 0L) {
    .Call(`_rxode2_rxAdjKeepR`, as.integer(what), if (is.null(m)) NULL else rxModelVars(m)$trans, as.integer(n))
  }
  test_that("continuous adjoint steady state: a replayed seeded solve is identical to a solved one", {
    skip_if_not_installed("symengine")
    on.exit({
      .kp(0L)
      .rxContAdj(0)
    })
    for (.meth in c("dop853", "liblsoda")) {
      for (.nm in c("ss1bolus", "ss1inf", "ss2bolus", "ss1cont")) {
        .ev <- .cases[[.nm]][[2]]
        .mn <- .cases[[.nm]][[1]]
        .pp <- .prep(.mn)
        .ref <- suppressWarnings(.seeded(.mn, .ev, .meth, 1e-8))
        .kp(1L, .pp$mod, 1L)
        .kp(2L)
        .rxContAdj(1)
        suppressWarnings(rxSolve(
          .pp$mod,
          .models[[.mn]]$prm,
          .ev,
          method = .meth,
          atol = 1e-8,
          rtol = 1e-8,
          cores = 1L
        ))
        .rxContAdj(0)
        .r <- suppressWarnings(.seeded(.mn, .ev, .meth, 1e-8))
        expect_equal(.kp(2L)[2], 1, label = paste(.meth, .nm, "replayed"))
        expect_identical(.r$grad, .ref$grad, label = paste(.meth, .nm, "replay identical"))
        .kp(0L)
      }
    }
  })
})
