rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # Compartment-off records (a negative compartment, evid = 2) and EVID 7 (transit / podo) records in the liblsodaadj
  # reversal (nlmixr2/rxode2#2191): first order against central finite differences of the plain solve, pair rows
  # against the forward third-order sensitivities.  A switched-off compartment has d/dt = 0 and reads as 0 until a
  # dose or an evid = 2 record switches it on; the reversal evaluates each recorded interval with its own on flags
  # and its own dose history (tlast, podo, ...).
  .two <- "
d/dt(central) <- -(cl/v)*central - (q/v)*central + (q/vp)*periph
d/dt(periph) <- (q/v)*central - (q/vp)*periph"
  .p2 <- c(cl = 1.1, v = 5, q = 0.8, vp = 7)
  .obs <- c(0.5, 1, 2, 3, 4, 5, 6, 8, 10, 12)
  .rec <- function(e, t, cmt) e |> et(time = t, amt = 0, evid = 2, cmt = cmt)
  # the adjoint columns against central differences, relative to the largest derivative
  .expectFo <- function(txt, ev, p, tol = 1e-7, ...) {
    .ref <- .adjFd(txt, ev, p, ...)
    .a <- rxSolveAdjointRk4(
      txt,
      ev,
      params = p,
      calcSens = names(p),
      method = "liblsodaadj",
      atol = 1e-10,
      rtol = 1e-10,
      ...
    )
    expect_equal(nrow(.a), length(.ref[[1]]))
    .sc <- max(vapply(.ref, function(x) max(abs(x)), 0))
    for (.n in names(.ref)) {
      expect_lt(max(abs(.a[[.n]] - .ref[[.n]])) / .sc, tol, label = .n)
    }
  }

  test_that("a compartment switched off and on again: first order", {
    .c <- list(
      offPeriph = et(amt = 100, cmt = "central") |> .rec(3, "-periph") |> .rec(6, "periph") |> et(.obs),
      offCentral = et(amt = 100, cmt = "central") |> .rec(3, "-central") |> .rec(6, "central") |> et(.obs),
      atObs = et(amt = 100, cmt = "central") |> .rec(4, "-periph") |> .rec(8, "periph") |> et(.obs),
      atZero = et(amt = 100, cmt = "central") |> .rec(0, "-periph") |> .rec(5, "periph") |> et(.obs),
      neverOn = et(amt = 100, cmt = "central") |> .rec(3, "-periph") |> et(.obs),
      doseOn = et(amt = 100, cmt = "central") |>
        .rec(3, "-periph") |>
        et(time = 7, amt = 50, cmt = "periph") |>
        et(.obs),
      twice = et(amt = 100, cmt = "central") |>
        .rec(1.5, "-periph") |>
        .rec(3.5, "periph") |>
        .rec(5, "-central") |>
        .rec(7, "central") |>
        et(.obs)
    )
    for (.n in names(.c)) {
      .expectFo(.two, .c[[.n]], .p2)
    }
  })

  test_that("a compartment switched off with a modeled bioavailability, lag, rate or duration of an infusion into it", {
    .inf <- function(e, ...) et(e, ...) |> .rec(3, "-central") |> .rec(7, "central") |> et(.obs)
    .expectFo(.two, .inf(et(amt = 100, rate = 20, cmt = "central")), .p2)
    .expectFo(
      paste0(.two, "\nf(central) <- exp(lf)"),
      .inf(et(amt = 100, rate = 20, cmt = "central")),
      c(.p2, lf = -0.2)
    )
    .expectFo(paste0(.two, "\nf(central) <- exp(lf)"), .inf(et(amt = 100, dur = 6, cmt = "central")), c(.p2, lf = -0.2))
    .expectFo(
      paste0(.two, "\nrate(central) <- exp(lr)"),
      .inf(et(amt = 100, rate = -1, cmt = "central")),
      c(.p2, lr = 3)
    )
    .expectFo(
      paste0(.two, "\ndur(central) <- exp(ld)"),
      .inf(et(amt = 100, rate = -2, cmt = "central")),
      c(.p2, ld = 1.8)
    )
  })

  test_that("a lag time moves the doses but not the off and on records (#2275)", {
    .lg <- paste0(.two, "\nalag(central) <- exp(ll)")
    # the dose at 2 lands at 2.37, while central is off (2 to 6): it switches central on
    .expectFo(
      .lg,
      et(amt = 100, cmt = "central") |>
        .rec(2, "-central") |>
        et(time = 2, amt = 50, cmt = "central") |>
        .rec(6, "central") |>
        et(.obs),
      c(.p2, ll = -1)
    )
    .expectFo(
      .lg,
      et(amt = 100, cmt = "central") |> .rec(3, "-central") |> .rec(6, "central") |> et(.obs),
      c(.p2, ll = -1)
    )
    .expectFo(
      .lg,
      et(amt = 100, cmt = "central") |> .rec(3, "-periph") |> .rec(6, "periph") |> et(.obs),
      c(.p2, ll = -1)
    )
    .expectFo(
      .lg,
      et(amt = 100, rate = 20, cmt = "central") |> .rec(3, "-central") |> .rec(7, "central") |> et(.obs),
      c(.p2, ll = -0.5)
    )
  })

  test_that("a lag time moves the dose history that tad() and transit() read", {
    .ot <- c(0.25, 0.5, 1, 2, 3, 4, 6, 8, 10, 12)
    .tx <- "
d/dt(depot) <- transit(n, mtt, bio) - ka*depot
d/dt(cen) <- ka*depot - k*cen
alag(depot) <- exp(ll)"
    .expectFo(
      .tx,
      et(amt = 20, cmt = "depot", evid = 7) |> et(time = 5, amt = 10, cmt = "depot", evid = 7) |> et(.ot),
      c(n = 4.5, mtt = 1.3, bio = 0.8, ka = 0.9, k = 0.25, ll = -0.7)
    )
    .td <- "
d/dt(depot) <- -ka*depot
d/dt(cen) <- ka*depot - k*(1 + 0.05*tad0(depot))*cen
alag(depot) <- exp(ll)"
    .expectFo(
      .td,
      et(amt = 100, cmt = "depot") |> et(time = 4, amt = 60, cmt = "depot") |> et(.ot),
      c(ka = 0.9, k = 0.25, ll = -0.7),
      tol = 1e-6
    )
  })

  test_that("a lag time that reads a covariate changing before the dose lands, with off records and the dose history", {
    skip_on_cran()
    # alag() is read at the dose's own record (its covariates), not where the dose lands: the covariate changes in between
    .lc <- paste0(.two, "\nalag(central) <- exp(ll)*(WT/70)^b")
    .pc <- c(.p2, ll = 0.2, b = 0.6)
    .wt <- function(e, f) {
      .e <- as.data.frame(e)
      .e$WT <- f(.e$time)
      .e
    }
    .offE <- et(amt = 100, cmt = "central") |>
      .rec(3, "-central") |>
      .rec(7, "central") |>
      et(c(0.5, 1, 2, 3.7, 5, 6, 8, 10, 12))
    .tdL <- "
d/dt(depot) <- -ka*depot
d/dt(cen) <- ka*depot - k*(1 + 0.05*tad0(depot))*cen
alag(depot) <- exp(ll)*(WT/70)^b"
    .pt <- c(ka = 0.9, k = 0.25, ll = -0.3, b = 0.6)
    .tdE <- et(amt = 100, cmt = "depot") |>
      et(time = 4, amt = 60, cmt = "depot") |>
      et(c(0.25, 0.5, 1, 2, 3, 3.5, 4.5, 6, 8, 10, 12))
    for (.ip in c("locf", "nocb")) {
      # the off record stays at 3; the dose at 0 lands at 1.1
      .expectFo(.lc, .wt(.offE, function(t) ifelse(t < 3.5, 60, 90)), .pc, covsInterpolation = .ip)
      .expectFo(.lc, .wt(.offE, function(t) 60 + 0 * t), .pc, covsInterpolation = .ip)
      # the dose at 0 lands at 1.1, after the change at 0.5; the covariate changes again while its history is read
      .expectFo(
        .tdL,
        .wt(.tdE, function(t) ifelse(t < 0.5, 60, ifelse(t < 3, 90, 50))),
        .pt,
        tol = 1e-6,
        covsInterpolation = .ip
      )
      .expectFo(.tdL, .wt(.tdE, function(t) 60 + 0 * t), .pt, tol = 1e-6, covsInterpolation = .ip)
    }
    # 1 and 4 threads identical
    .ev <- do.call(
      rbind,
      lapply(1:2, function(i) cbind(id = i, .wt(.offE, function(t) ifelse(t < 3.5, 60, 60 + 15 * i))))
    )
    .pp <- data.frame(id = 1:2, cl = c(1.1, 0.9), v = c(5, 4), q = c(0.8, 0.6), vp = c(7, 9), ll = c(0.2, 0.1), b = 0.6)
    .cs <- names(.pc)
    .a <- lapply(c(1L, 4L), function(.n) {
      rxSolveAdjointRk4(
        .lc,
        .ev,
        params = .pp,
        calcSens = .cs,
        method = "liblsodaadj",
        atol = 1e-10,
        rtol = 1e-10,
        cores = .n
      )
    })
    expect_identical(.a[[1]], .a[[2]])
    for (i in 1:2) {
      .ref <- .adjFd(.lc, .ev[.ev$id == i, ], unlist(.pp[i, .cs]))
      .ai <- .a[[1]][.a[[1]]$id == i, ]
      .sc <- max(vapply(.ref, function(x) max(abs(x)), 0))
      for (.n in names(.ref)) {
        expect_lt(max(abs(.ai[[.n]] - .ref[[.n]])) / .sc, 1e-7, label = .n)
      }
    }
  })

  test_that("a lag time moves the dose history of the dosed compartment itself, for boluses and infusions", {
    skip_on_cran()
    # the elimination of the dosed compartment reads its own tad0(): the jump of the right-hand side at the dose is
    # f(y-, history before) - f(y+, history after), which is not the sum of a state and a history jump at y+
    .td <- "d/dt(cen) <- -k*(1 + 0.05*tad0(cen))*cen\nalag(cen) <- exp(ll)*(WT/70)^b"
    .pt <- c(k = 0.25, ll = -0.3, b = 0.6)
    .ev <- function(f, ...) {
      .e <- et(amt = 100, cmt = "cen", ...) |>
        et(time = 4, amt = 60, cmt = "cen", ...) |>
        et(c(0.25, 0.5, 1.4, 2.2, 3.1, 3.6, 5.3, 6.4, 8.2, 10.1, 12.3)) |>
        as.data.frame()
      .e$WT <- f(.e$time)
      .e
    }
    for (.f in list(function(t) 60 + 0 * t, function(t) ifelse(t < 0.4, 60, ifelse(t < 4.2, 90, 50)))) {
      .expectFo(.td, .ev(.f), .pt)
      .expectFo(.td, .ev(.f, rate = 50), .pt)
      .expectFo(.td, .ev(.f, dur = 1.5), .pt)
      .expectFo(paste0(.td, "\ndur(cen) <- exp(ld)"), .ev(.f, rate = -2), c(.pt, ld = 0.4))
      .expectFo(paste0(.td, "\nrate(cen) <- exp(lr)"), .ev(.f, rate = -1), c(.pt, lr = 3.7))
    }
    # podo() next to tad0(), and two doses landing together
    .tp <- sub("tad0(cen))", "tad0(cen) + 0.002*podo0(cen))", .td, fixed = TRUE)
    .two <- et(amt = 100, cmt = "cen") |>
      et(time = 4, amt = 60, cmt = "cen") |>
      et(time = 4, amt = 25, cmt = "cen") |>
      et(c(0.25, 0.5, 1.4, 2.2, 3.1, 3.6, 5.3, 6.4, 8.2, 10.1, 12.3)) |>
      as.data.frame()
    .two$WT <- ifelse(.two$time < 4.2, 60, 90)
    .expectFo(.tp, .ev(function(t) 60 + 0 * t), .pt)
    .expectFo(.tp, .ev(function(t) 60 + 0 * t, rate = 50), .pt)
    .expectFo(.td, .two, .pt)
    .expectFo(.tp, .two, .pt)
    # a dose that switches its compartment on again
    .off <- et(amt = 100, cmt = "cen") |>
      .rec(3, "-cen") |>
      et(time = 6, amt = 60, cmt = "cen") |>
      et(c(0.25, 0.5, 1.4, 2.2, 3.1, 4.4, 5.3, 7.4, 8.2, 10.1, 12.3)) |>
      as.data.frame()
    .off$WT <- 60
    .expectFo(.td, .off, .pt)
  })

  test_that("several subjects with different patterns, 1 and 4 threads identical", {
    .es <- list(
      et(amt = 100, cmt = "central") |> .rec(3, "-periph") |> .rec(6, "periph") |> et(.obs),
      et(amt = 100, cmt = "central") |> .rec(2, "-central") |> .rec(5, "central") |> .rec(8, "-periph") |> et(.obs),
      et(amt = 100, cmt = "central") |> et(time = 4, amt = 40, cmt = "central") |> et(.obs)
    )
    .ev <- do.call(rbind, lapply(1:3, function(i) cbind(id = i, as.data.frame(.es[[i]]))))
    .pp <- data.frame(id = 1:3, cl = c(1.1, 0.9, 1.4), v = c(5, 4, 6), q = c(0.8, 0.6, 1), vp = c(7, 9, 5))
    .cs <- c("cl", "v", "q", "vp")
    .a1 <- rxSolveAdjointRk4(
      .two,
      .ev,
      params = .pp,
      calcSens = .cs,
      method = "liblsodaadj",
      atol = 1e-10,
      rtol = 1e-10,
      cores = 1L
    )
    .a4 <- rxSolveAdjointRk4(
      .two,
      .ev,
      params = .pp,
      calcSens = .cs,
      method = "liblsodaadj",
      atol = 1e-10,
      rtol = 1e-10,
      cores = 4L
    )
    expect_identical(.a1, .a4)
    for (i in 1:3) {
      .ref <- .adjFd(.two, .es[[i]], unlist(.pp[i, .cs]))
      .ai <- .a1[.a1$id == i, ]
      .sc <- max(vapply(.ref, function(x) max(abs(x)), 0))
      for (.n in names(.ref)) {
        expect_lt(max(abs(.ai[[.n]] - .ref[[.n]])) / .sc, 1e-7, label = .n)
      }
    }
  })

  test_that("EVID 7 records: transit() reads the dose history of each interval; a model without podo() is unchanged", {
    .tx <- "
d/dt(depot) <- transit(n, mtt, bio) - ka*depot
d/dt(cen) <- ka*depot - k*cen"
    .pT <- c(n = 4.5, mtt = 1.3, bio = 0.8, ka = 0.9, k = 0.25)
    .ot <- c(0.25, 0.5, 1, 2, 3, 4, 6, 8, 10, 12)
    .expectFo(.tx, et(amt = 20, cmt = "depot", evid = 7) |> et(.ot), .pT)
    .expectFo(
      .tx,
      et(amt = 20, cmt = "depot", evid = 7) |> et(time = 5, amt = 10, cmt = "depot", evid = 7) |> et(.ot),
      .pT
    )
    .expectFo(
      .tx,
      et(time = 2, amt = 20, cmt = "depot", evid = 7) |> et(time = 6.5, amt = 15, cmt = "depot", evid = 7) |> et(.ot),
      .pT
    )
    .px <- "
d/dt(depot) <- -ka*depot
d/dt(cen) <- ka*depot - k*cen"
    .expectFo(
      .px,
      et(amt = 100, cmt = "depot") |>
        et(time = 3, amt = 50, cmt = "depot", evid = 7) |>
        et(time = 8, amt = 50, cmt = "cen", evid = 7) |>
        et(.ot),
      c(ka = 0.9, k = 0.25)
    )
    # several ordinary doses and tad(): the dose history of each interval
    .td <- "
d/dt(depot) <- -ka*depot
d/dt(cen) <- ka*depot - k*(1 + 0.05*tad(depot))*cen"
    .expectFo(
      .td,
      et(amt = 100, cmt = "depot") |> et(time = 4, amt = 60, cmt = "depot") |> et(.ot),
      c(ka = 0.9, k = 0.25)
    )
  })

  test_that("pair rows with compartment-off records agree with the forward sensitivities", {
    .f <- c(
      central = "-exp(tcl+ecl-tv)*central*(1 + central/(50 + central)) - exp(tq+eq)*central + exp(tq)*periph",
      periph = "exp(tq+eq)*central - exp(tq)*periph"
    )
    .st <- names(.f)
    .eta <- c("ecl", "eq")
    .dp <- function(.e) paste(deparse(.e, width.cutoff = 500L), collapse = "")
    .ex <- lapply(.f, function(.r) parse(text = .r)[[1]])
    .sn <- function(.x, ...) paste0("rx__sens_", .x, "_BY_", paste(c(...), collapse = "_BY_"), "__")
    # extra: lines of the base model after its equations (dosing modifiers)
    .base <- function(extra = character(0)) {
      paste(
        c(
          sprintf("param(%s)", paste(c("tcl", "tv", "tq", .eta), collapse = ", ")),
          sprintf("d/dt(%s) = %s", .st, .f),
          extra
        ),
        collapse = "\n"
      )
    }
    # z as plain states (x, then per eta the tangents of x), the order of the solve's leading states
    .zText <- function(extra = character(0)) {
      .l <- c(
        sprintf("param(%s)", paste(c("tcl", "tv", "tq", .eta), collapse = ", ")),
        sprintf("d/dt(%s) = %s", .st, .f)
      )
      for (.e in .eta) {
        for (.c in .st) {
          .t <- .dp(D(.ex[[.c]], .e))
          for (.j in .st) {
            .t <- sprintf("%s + (%s)*rx_as_%s_%s", .t, .dp(D(.ex[[.c]], .j)), .j, .e)
          }
          .l <- c(.l, sprintf("d/dt(rx_as_%s_%s) = %s", .c, .e, .t))
        }
      }
      paste(c(.l, extra), collapse = "\n")
    }
    .mk <- function(extra = character(0)) {
      .fw <- rxode2(.base(extra), calcSens = .eta, calcSens2 = .eta)
      .fw3 <- rxode2(.base(extra), calcSens = .eta, calcSens2 = .eta, calcSens3 = .eta)
      .x <- .rxAdjointExpand(
        rxModelVars(.zText(extra)),
        character(0),
        slots = FALSE,
        jac = FALSE,
        hvp = .eta,
        outputs = c(o1 = "central"),
        hess = TRUE
      )
      .fs <- rxModelVars(.fw)$state
      .zn <- c(.st, unlist(lapply(.eta, function(.e) .sn(.st, .e))))
      stopifnot(identical(.fs[seq_along(.zn)], .zn))
      # tan[d, c]: the solve's state holding the tangent of z state c along eta d
      .tan <- matrix(-1L, length(.eta), length(.zn))
      for (.d in seq_along(.eta)) {
        .tan[.d, seq_along(.st)] <- match(.sn(.st, .eta[.d]), .fs) - 1L
        for (.l in seq_along(.eta)) {
          .tan[.d, length(.st) * .l + seq_along(.st)] <- match(.sn(.st, .eta[.l], .eta[.d]), .fs) - 1L
        }
      }
      stopifnot(all(.tan >= 0L))
      list(
        fw = .fw,
        fw3 = .fw3,
        x = .x,
        tan = .tan,
        zn = .zn,
        jac = c(list(model = .rxAdjointVjpModel(.fw, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
      )
    }
    # the reference's state of z component c differentiated along (a, b)
    .d2 <- function(c, a, b) {
      .i <- (c - 1L) %/% length(.st)
      .xs <- .st[(c - 1L) %% length(.st) + 1L]
      if (.i == 0L) .sn(.xs, a, b) else .sn(.xs, .eta[.i], a, b)
    }
    .obsRows <- function(ev) {
      .e <- as.data.frame(ev)
      .e$evid == 0
    }
    # pair rows of every subject for K random cover sets; `ref`: the same contraction of the third-order forward solve
    .run <- function(M, p, ev, tol = 1e-11, cores = 1L, K = 2L, seed = 7L) {
      .e <- as.data.frame(ev)
      .ids <- if ("id" %in% names(.e)) .e$id else rep(1L, nrow(.e))
      .ob <- split(.e$evid == 0, .ids)
      .ot <- split(.e$time[.e$evid == 0], .ids[.e$evid == 0])
      .nz <- length(M$zn)
      .ns <- length(rxModelVars(M$fw)$state)
      set.seed(seed)
      .cv <- lapply(seq_len(K), function(k) {
        lapply(.ob, function(.o) cbind(matrix(rnorm(sum(.o) * .nz), sum(.o), .nz), matrix(0, sum(.o), .ns - .nz)))
      })
      .sd <- lapply(seq_len(K), function(k) lapply(.ob, function(.o) matrix(0, sum(.o), 1)))
      .r <- .rxAdjointSeeded(
        M$fw,
        p,
        ev,
        NULL,
        0L,
        method = "liblsodaadj",
        atol = tol,
        rtol = tol,
        atolSens = tol,
        rtolSens = tol,
        ssAtol = tol,
        ssRtol = tol,
        ssAtolSens = tol,
        ssRtolSens = tol,
        maxSS = 100000L,
        cores = cores,
        passes = list(.cv),
        jac = M$jac,
        pairs = list(tan = M$tan, par = seq_along(.eta) - 1L, all = TRUE, outSeed = list(.sd)),
        allBase = TRUE
      )
      .s <- as.data.frame(rxSolve(
        M$fw3,
        p,
        ev,
        method = "liblsoda",
        atol = 1e-13,
        rtol = 1e-13,
        atolSens = 1e-13,
        rtolSens = 1e-13,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        ssAtolSens = 1e-13,
        ssRtolSens = 1e-13,
        maxSS = 100000L
      ))
      .sid <- if ("id" %in% names(.s)) .s$id else rep(1L, nrow(.s))
      .pr <- list(c(1L, 1L), c(1L, 2L), c(2L, 2L))
      .ref <- lapply(seq_len(K), function(k) {
        t(vapply(
          seq_along(.ob),
          function(.i) {
            .si <- .s[.sid == unique(.sid)[.i], , drop = FALSE]
            # (an EVID 2 record is a row of the solve too)
            .si <- .si[match(.ot[[.i]], .si$time), , drop = FALSE]
            stopifnot(!anyNA(.si$time))
            vapply(
              .pr,
              function(.ab) {
                sum(vapply(
                  seq_len(.nz),
                  function(.c) sum(.cv[[k]][[.i]][, .c] * .si[[.d2(.c, .eta[.ab[1]], .eta[.ab[2]])]]),
                  0
                ))
              },
              0
            )
          },
          numeric(3)
        ))
      })
      list(pair = lapply(seq_len(K), function(k) .r$pairK[[1]][[k]]), ref = .ref, ok = .r$ok)
    }
    .expectPairs <- function(r, tolerance = 1e-8) {
      for (k in seq_along(r$pair)) {
        expect_true(all(is.finite(r$pair[[k]])))
        # relative to the largest row entry of the subject
        .sc <- apply(abs(r$ref[[k]]), 1, max)
        expect_lt(max(abs(r$pair[[k]] - r$ref[[k]]) / .sc), tolerance)
      }
    }

    .p3 <- data.frame(
      tcl = c(1, 1.2, 0.8),
      tv = 3,
      tq = c(-0.3, -0.1, -0.5),
      ecl = c(0.1, -0.2, 0.05),
      eq = c(-0.05, 0.15, 0.1)
    )
    .mkev <- function(
      rec,
      at,
      obs = list(c(0.5, 1, 2, 4, 6, 8, 12, 16), c(0.25, 2, 4, 5, 9, 12, 14), c(1, 3, 4, 7, 10, 13, 20)),
      dose = 100
    ) {
      do.call(
        rbind,
        lapply(1:3, function(.i) {
          .d <- data.frame(
            time = c(0, obs[[.i]]),
            evid = c(1, rep(0, length(obs[[.i]]))),
            amt = c(dose, rep(0, length(obs[[.i]]))),
            cmt = "central"
          )
          .r <- do.call(rbind, lapply(at[[.i]], rec))
          .d <- rbind(.d, .r[, names(.d)])
          .d <- .d[order(.d$time, -(.d$evid == 1)), ]
          cbind(id = .i, .d)
        })
      )
    }
    .pair <- function(cmt, tOn) {
      function(t) data.frame(time = t + c(0, tOn), evid = 2, amt = 0, cmt = c(paste0("-", cmt), cmt))
    }
    .M <- .mk()
    .cases <- list(
      periph = .mkev(.pair("periph", 3), list(1.5, 3, 0.5)),
      central = .mkev(.pair("central", 3), list(1.5, 3, 0.5)),
      atObs = .mkev(.pair("periph", 2), list(2, 4, 3)),
      atZero = .mkev(.pair("periph", 3), list(0, 0, 0)),
      neverOn = .mkev(function(t) data.frame(time = t, evid = 2, amt = 0, cmt = "-periph"), list(1.5, 3, 0.5)),
      doseOn = .mkev(
        function(t) data.frame(time = t + c(0, 3), evid = c(2, 1), amt = c(0, 30), cmt = c("-periph", "periph")),
        list(1.5, 3, 0.5)
      )
    )
    for (.n in names(.cases)) {
      .r <- .run(.M, .p3, .cases[[.n]])
      .expectPairs(.r)
    }
    .r1 <- .run(.M, .p3, .cases$periph)
    expect_identical(.run(.M, .p3, .cases$periph, cores = 4L)$pair, .r1$pair)
    # an infusion into the compartment that is switched off: its modeled bioavailability, rate or duration reads a direction
    .obsI <- list(c(0.5, 1, 2, 4, 6, 8, 12, 16), c(0.25, 2, 4, 5, 9, 12, 14), c(1, 3, 4, 7, 10, 13, 20))
    .mkInf <- function(rate, offT, onT) {
      do.call(
        rbind,
        lapply(1:3, function(.i) {
          .n <- length(.obsI[[.i]])
          .d <- data.frame(
            time = c(0, .obsI[[.i]], offT[.i], onT[.i]),
            evid = c(1, rep(0, .n), 2, 2),
            amt = c(100, rep(0, .n + 2)),
            rate = c(rate, rep(0, .n + 2)),
            cmt = c("central", rep("central", .n), "-central", "central")
          )
          .d <- .d[order(.d$time, -(.d$evid == 1)), ]
          cbind(id = .i, .d)
        })
      )
    }
    for (.x in list(
      list("f(central) = exp(0.3*ecl - 0.2*eq*ecl)", 20),
      list("rate(central) = exp(3 + 0.4*ecl - 0.1*eq)", -1)
    )) {
      .MI <- .mk(.x[[1]])
      .expectPairs(.run(.MI, .p3, .mkInf(.x[[2]], c(1.5, 3, 0.5), c(4.5, 6, 3.5))))
    }
  })

  test_that("pair rows with EVID 7 records agree with the forward sensitivities", {
    .f <- c(
      depot = "-exp(tka+eka)*depot + exp(log(0.8*pod) + log(5.5/exp(tmtt+emtt)) + 4.5*log(5.5/exp(tmtt+emtt)) + 4.5*log(tadv) - (5.5/exp(tmtt+emtt))*tadv - lgamma(5.5))",
      central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))"
    )
    .pre <- c("pod = podo(depot)", "tadv = tad(depot)")
    .st <- names(.f)
    .eta <- c("eka", "emtt", "ecl")
    .dp <- function(.e) paste(deparse(.e, width.cutoff = 500L), collapse = "")
    .ex <- lapply(.f, function(.r) parse(text = .r)[[1]])
    .sn <- function(.x, ...) paste0("rx__sens_", .x, "_BY_", paste(c(...), collapse = "_BY_"), "__")
    # extra: lines of the base model after its equations (dosing modifiers)
    .base <- function(extra = character(0)) {
      paste(
        c(
          sprintf("param(%s)", paste(c("tka", "tmtt", "tcl", "tv", .eta), collapse = ", ")),
          .pre,
          sprintf("d/dt(%s) = %s", .st, .f),
          extra
        ),
        collapse = "\n"
      )
    }
    # z as plain states (x, then per eta the tangents of x), the order of the solve's leading states
    .zText <- function(extra = character(0)) {
      .l <- c(
        sprintf("param(%s)", paste(c("tka", "tmtt", "tcl", "tv", .eta), collapse = ", ")),
        .pre,
        sprintf("d/dt(%s) = %s", .st, .f)
      )
      for (.e in .eta) {
        for (.c in .st) {
          .t <- .dp(D(.ex[[.c]], .e))
          for (.j in .st) {
            .t <- sprintf("%s + (%s)*rx_as_%s_%s", .t, .dp(D(.ex[[.c]], .j)), .j, .e)
          }
          .l <- c(.l, sprintf("d/dt(rx_as_%s_%s) = %s", .c, .e, .t))
        }
      }
      paste(c(.l, extra), collapse = "\n")
    }
    .mk <- function(extra = character(0)) {
      .fw <- rxode2(.base(extra), calcSens = .eta, calcSens2 = .eta)
      .fw3 <- rxode2(.base(extra), calcSens = .eta, calcSens2 = .eta, calcSens3 = .eta)
      .x <- .rxAdjointExpand(
        rxModelVars(.zText(extra)),
        character(0),
        slots = FALSE,
        jac = FALSE,
        hvp = .eta,
        outputs = c(o1 = "central"),
        hess = TRUE
      )
      .fs <- rxModelVars(.fw)$state
      .zn <- c(.st, unlist(lapply(.eta, function(.e) .sn(.st, .e))))
      stopifnot(identical(.fs[seq_along(.zn)], .zn))
      # tan[d, c]: the solve's state holding the tangent of z state c along eta d
      .tan <- matrix(-1L, length(.eta), length(.zn))
      for (.d in seq_along(.eta)) {
        .tan[.d, seq_along(.st)] <- match(.sn(.st, .eta[.d]), .fs) - 1L
        for (.l in seq_along(.eta)) {
          .tan[.d, length(.st) * .l + seq_along(.st)] <- match(.sn(.st, .eta[.l], .eta[.d]), .fs) - 1L
        }
      }
      stopifnot(all(.tan >= 0L))
      list(
        fw = .fw,
        fw3 = .fw3,
        x = .x,
        tan = .tan,
        zn = .zn,
        jac = c(list(model = .rxAdjointVjpModel(.fw, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
      )
    }
    # the reference's state of z component c differentiated along (a, b)
    .d2 <- function(c, a, b) {
      .i <- (c - 1L) %/% length(.st)
      .xs <- .st[(c - 1L) %% length(.st) + 1L]
      if (.i == 0L) .sn(.xs, a, b) else .sn(.xs, .eta[.i], a, b)
    }
    .obsRows <- function(ev) {
      .e <- as.data.frame(ev)
      .e$evid == 0
    }
    # pair rows of every subject for K random cover sets; `ref`: the same contraction of the third-order forward solve
    .run <- function(M, p, ev, tol = 1e-11, cores = 1L, K = 2L, seed = 7L) {
      .e <- as.data.frame(ev)
      .ids <- if ("id" %in% names(.e)) .e$id else rep(1L, nrow(.e))
      .ob <- split(.e$evid == 0, .ids)
      .ot <- split(.e$time[.e$evid == 0], .ids[.e$evid == 0])
      .nz <- length(M$zn)
      .ns <- length(rxModelVars(M$fw)$state)
      set.seed(seed)
      .cv <- lapply(seq_len(K), function(k) {
        lapply(.ob, function(.o) cbind(matrix(rnorm(sum(.o) * .nz), sum(.o), .nz), matrix(0, sum(.o), .ns - .nz)))
      })
      .sd <- lapply(seq_len(K), function(k) lapply(.ob, function(.o) matrix(0, sum(.o), 1)))
      .r <- .rxAdjointSeeded(
        M$fw,
        p,
        ev,
        NULL,
        0L,
        method = "liblsodaadj",
        atol = tol,
        rtol = tol,
        atolSens = tol,
        rtolSens = tol,
        ssAtol = tol,
        ssRtol = tol,
        ssAtolSens = tol,
        ssRtolSens = tol,
        maxSS = 100000L,
        cores = cores,
        passes = list(.cv),
        jac = M$jac,
        pairs = list(tan = M$tan, par = seq_along(.eta) - 1L, all = TRUE, outSeed = list(.sd)),
        allBase = TRUE
      )
      .s <- as.data.frame(rxSolve(
        M$fw3,
        p,
        ev,
        method = "liblsoda",
        atol = 1e-13,
        rtol = 1e-13,
        atolSens = 1e-13,
        rtolSens = 1e-13,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        ssAtolSens = 1e-13,
        ssRtolSens = 1e-13,
        maxSS = 100000L
      ))
      .sid <- if ("id" %in% names(.s)) .s$id else rep(1L, nrow(.s))
      .pr <- unlist(lapply(seq_along(.eta), function(a) lapply(a:length(.eta), function(b) c(a, b))), recursive = FALSE)
      .ref <- lapply(seq_len(K), function(k) {
        t(vapply(
          seq_along(.ob),
          function(.i) {
            .si <- .s[.sid == unique(.sid)[.i], , drop = FALSE]
            # (an EVID 2 record is a row of the solve too)
            .si <- .si[match(.ot[[.i]], .si$time), , drop = FALSE]
            stopifnot(!anyNA(.si$time))
            vapply(
              .pr,
              function(.ab) {
                sum(vapply(
                  seq_len(.nz),
                  function(.c) sum(.cv[[k]][[.i]][, .c] * .si[[.d2(.c, .eta[.ab[1]], .eta[.ab[2]])]]),
                  0
                ))
              },
              0
            )
          },
          numeric(length(.pr))
        ))
      })
      list(pair = lapply(seq_len(K), function(k) .r$pairK[[1]][[k]]), ref = .ref, ok = .r$ok)
    }
    .expectPairs <- function(r, tolerance = 1e-8) {
      for (k in seq_along(r$pair)) {
        expect_true(all(is.finite(r$pair[[k]])))
        # relative to the largest row entry of the subject
        .sc <- apply(abs(r$ref[[k]]), 1, max)
        expect_lt(max(abs(r$pair[[k]] - r$ref[[k]]) / .sc), tolerance)
      }
    }

    .p3 <- data.frame(
      tka = c(-0.1, -0.3, 0.1),
      tmtt = c(0.2, 0.0, 0.4),
      tcl = c(1, 1.2, 0.8),
      tv = 3,
      eka = c(0.1, -0.2, 0.05),
      emtt = c(0.05, -0.1, 0.1),
      ecl = c(-0.05, 0.15, 0.1)
    )
    .mkev <- function(
      rec,
      at,
      obs = list(c(0.5, 1, 2, 4, 6, 8, 12, 16), c(0.25, 2, 4, 5, 9, 12, 14), c(1, 3, 4, 7, 10, 13, 20)),
      dose = 20
    ) {
      do.call(
        rbind,
        lapply(1:3, function(.i) {
          .d <- data.frame(
            time = c(0, obs[[.i]]),
            evid = c(7, rep(0, length(obs[[.i]]))),
            amt = c(dose, rep(0, length(obs[[.i]]))),
            cmt = c("depot", rep("central", length(obs[[.i]])))
          )
          .r <- do.call(rbind, lapply(at[[.i]], rec))
          if (!is.null(.r)) {
            .d <- rbind(.d, .r[, names(.d)])
          }
          .d <- .d[order(.d$time, -(.d$evid >= 1)), ]
          cbind(id = .i, .d)
        })
      )
    }
    .M <- .mk()
    .cases <- list(
      single = .mkev(function(t) NULL, list(NULL, NULL, NULL)),
      second = .mkev(function(t) data.frame(time = t, evid = 7, amt = 12, cmt = "depot"), list(3, 5.5, 2)),
      secondAtObs = .mkev(function(t) data.frame(time = t, evid = 7, amt = 12, cmt = "depot"), list(4, 5, 4)),
      withBolus = .mkev(
        function(t) data.frame(time = t + c(0, 1), evid = c(7, 1), amt = c(12, 30), cmt = c("depot", "central")),
        list(3, 5.5, 2)
      )
    )
    for (.n in names(.cases)) {
      .expectPairs(.run(.M, .p3, .cases[[.n]]))
    }
    .r1 <- .run(.M, .p3, .cases$second)
    expect_identical(.run(.M, .p3, .cases$second, cores = 4L)$pair, .r1$pair)
  })
})
