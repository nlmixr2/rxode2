rxTest({
  # A contracted second-order set (nlmixr2est's exact outer Hessian of a Laplace fit): the pair rows of every set
  # against forward sensitivities; helper-adjoint-contract.R has the model, the sweep and the reference
  .same <- function(M, ev, tolerance = 2e-8, cores = 4L) {
    .r <- .conSweep(M, ev)
    expect_equal(.r$ok, rep(1L, length(unique(ev$id))))
    expect_identical(.r$warn, character(0))
    expect_lt(.conErr(.r, .conRef(M, ev)), tolerance)
    if (cores > 1L) {
      expect_identical(.conSweep(M, ev, cores = cores)$pair, .r$pair)
    }
  }
  .bol <- .conEv(time = c(0, 5.5), amt = c(100, 60), cmt = c("depot", "central"))
  .inf <- .conEv(time = c(0, 5.5), amt = c(100, 60), rate = c(30, 25), cmt = "central")
  .mul <- .conEv(
    time = c(0, 5.5, 7.2),
    amt = c(100, 0.6, 1.3),
    evid = c(1, 6, 6),
    cmt = c("depot", "central", "depot")
  )
  .rep <- .conEv(time = c(0, 5.5, 7.2), amt = c(100, 20, 15), evid = c(1, 5, 5), cmt = c("depot", "central", "depot"))
  .ssB <- .conEv(time = 0, amt = 60, ii = 12, ss = 1, cmt = "depot")
  .ssI <- .conEv(time = 0, amt = 60, rate = 20, ii = 12, ss = 1, cmt = "central")
  .ss2 <- .conEv(time = c(0, 5.5), amt = 60, ii = c(0, 12), ss = c(0, 2), cmt = "depot")
  # (a compartment that is switched off, and on again by a dose)
  .off <- .conEv(
    time = c(0, 1.2, 5.3, 7.2),
    amt = c(100, 60, 0, 50),
    rate = c(0, 5, 0, 20),
    evid = c(1, 1, 2, 1),
    cmt = c("depot", "central", "-central", "central")
  )

  test_that("a contracted set: records that no direction reads, and the rows of the companion", {
    .M <- .conModel()
    .nz <- ncol(.M$tan)
    .g <- .M$h2$row %in% (.nz - 2:1)
    # the contracted states' rows: second derivatives over (x, directions), first ones over the directions
    expect_true(all(.M$h2$u[.g] %in% c(0:1, .nz + 0:1)))
    expect_true(any(.M$h2$r[.g] == .nz + 2L))
    expect_false(any(.M$h2$r[!.g & .M$h2$row < .nz] == .nz + 2L))
    for (.ev in list(.bol, .inf, .mul, .rep, .off, .ssB, .ssI, .ss2)) {
      .same(.M, .ev)
    }
  })

  test_that("a contracted set: initial values and resets, also with equations without second derivatives", {
    .res <- .conEv(time = c(0, 5.5, 5.6), amt = c(100, 0, 50), evid = c(1, 3, 1), cmt = "central")
    .same(.conModel(ini = c(central = "exp(1 + eka - ecl)")), .res)
    .lin <- .conModel(f = c(central = "-exp(tcl - tv)*central"), ini = c(central = "exp(eka)*(1 + ecl)"))
    expect_false(any(.lin$h2$row < ncol(.lin$tan)))
    .same(.lin, .res)
    .same(.lin, .conEv(time = 5.5, evid = 3, cmt = "central"))
  })

  # the modifier k of a compartment, as a function of every direction
  .reads <- function(k, cmt, v) sprintf("%s(%s) = exp(%s + 0.4*eka - 0.3*ecl + 0.2*eka*ecl + 0.2*th)", k, cmt, v)

  test_that("a contracted set: f() and alag() that read every direction", {
    .M <- .conModel(
      c(
        .reads("f", "central", "0.2"),
        .reads("alag", "central", "-1.2"),
        .reads("f", "depot", "0.1"),
        .reads("alag", "depot", "-1.4")
      ),
      theta = "th"
    )
    # (the fourth derivatives of the modifiers)
    expect_true(any(.M$h2$row >= 1048576L + 16L + 12L * 262144L))
    for (.ev in list(.bol, .inf, .mul, .rep, .off, .ssB, .ssI, .ss2)) {
      .same(.M, .ev)
    }
  })

  test_that("a contracted set: rate() and dur() that read every direction", {
    .M <- .conModel(
      c(.reads("rate", "central", "3"), .reads("dur", "depot", "1"), .reads("f", "central", "0.2")),
      theta = "th"
    )
    .same(.M, .conEv(time = c(0, 5.5), amt = c(100, 60), rate = c(-1, -2), cmt = c("central", "depot")))
    .same(.M, .conEv(time = 0, amt = 60, rate = -1, ii = 12, ss = 1, cmt = "central"))
    .same(.M, .conEv(time = 0, amt = 60, rate = -2, ii = 12, ss = 1, cmt = "depot"))
  })

  test_that("a contracted set: records whose lower derivatives are zero", {
    .one <- function(...) .conModel(c(...), f = c(central = "-exp(tcl - tv)*central"), eta = "eka")
    .ob <- list(c(0.5, 2, 3))
    # (at a rate of 1 the first and second sensitivities vanish, and the fourth is 3 times the value)
    .M <- .one("alag(central) = 1 + (eka - 0.1)", "f(central) = 1 - (eka - 0.1) + (eka - 0.1)^2/2")
    .ev <- .conEv(time = 0, amt = 100, cmt = "central", n = 1L, obs = .ob)
    .r <- .conSweep(.M, .ev)
    .k <- exp(.conP$tcl[1] - .conP$tv[1])
    .x <- 100 * exp(-.k * (.ob[[1]] - 1)) * (.ob[[1]] > 1)
    .c <- .conSeed(.M, .ev)[[1]][, 1]
    # d4 of (1 - h + h^2/2) exp(k h) at 0
    expect_equal(.r$pair[[3]][1, 1], .conW[[1]][1, 1] * sum(.c * .x) * (.k^4 - 4 * .k^3 + 6 * .k^2), tolerance = 1e-8)
    # a factor whose fourth derivative alone is there, on a dose and on a multiply record
    .M <- .one("f(central) = 1 + (eka - 0.1)^4")
    .ev <- .conEv(time = 0:1, amt = c(100, 1), evid = c(1, 6), cmt = "central", n = 1L, obs = .ob)
    .r <- .conSweep(.M, .ev)
    .x <- 100 * exp(-.k * .ob[[1]]) * ifelse(.ob[[1]] > 1, 48, 24)
    expect_equal(.r$pair[[3]][1, 1], .conW[[1]][1, 1] * sum(.c * .x), tolerance = 1e-8)
  })

  test_that("a contracted set: outputs that read the contracted state, with a direction outside the sum", {
    .M <- .conModel(
      .reads("f", "central", "0.2"),
      theta = "th",
      G = "log(1 + central^2)*exp(ecl + 0.4*th)*(1 + 0.3*eka*th)"
    )
    .same(.M, .bol)
    .same(.M, .inf)
    # the set of dG/dth has no pair row of its own
    expect_true(all(is.na(.conSweep(.M, .bol)$pair[[5]])))
  })

  test_that("a contracted set without usable weights is refused for that subject and that set, with the reason", {
    .M <- .conModel()
    .A <- .conA(.M)
    .r <- .conSweep(.M, .bol)
    expect_error(.conSweep(.M, .bol, A = .A[, 1:2]), "2 columns for 3 subjects")
    for (.bad in c(0, NA, Inf)) {
      .B <- .A
      .B[, 3] <- .bad
      .s <- .conSweep(.M, .bol, A = .B)
      expect_true(any(grepl("weights has no inverse", .s$warn)))
      expect_true(all(is.na(.s$pair[[4]][3, ])))
      expect_identical(.s$pair[[4]][1:2, ], .r$pair[[4]][1:2, ])
      # (their vectors are then swept one by one)
      expect_equal(.s$pair[1:3], .r$pair[1:3], tolerance = 1e-11)
    }
    # an exactly singular matrix whose elimination leaves a rounding error as the last pivot
    .N <- .conModel("f(central) = 1 + eka^4", eta = c("eka", "ecl", "th"), ref = FALSE)
    .S <- matrix(c(2, 1, 3, 1, 1, 2, 3, 2, 5), 3)
    .w <- .conW
    on.exit(assign(".conW", .w, envir = environment(.conSweep)))
    assign(".conW", rep(list(diag(3)), 3), envir = environment(.conSweep))
    .s <- .conSweep(.N, .bol, A = matrix(.S, 9, 3))
    expect_true(any(grepl("weights has no inverse", .s$warn)))
    expect_true(all(is.na(.s$pair[[5]])))
    # ... and one whose directions only differ in their units is not singular
    .s <- .conSweep(.N, .bol, A = matrix(diag(c(1e10, 1, 1e-10)), 9, 3))
    expect_identical(.s$warn, character(0))
    expect_true(all(is.finite(.s$pair[[4]])))
    assign(".conW", .w, envir = environment(.conSweep))
    # an entry whose first variable is past the table is no first derivative
    .N <- .M
    .i <- which(.N$jac$h2$r == ncol(.M$tan) + 2L)[1]
    .N$jac$h2$u[.i] <- .N$jac$h2$r[.i]
    .s <- tryCatch(.conSweep(.N, .bol), error = function(e) NULL)
    expect_true(is.null(.s) || !any(is.finite(unlist(.s$pair))))
    # the refused call leaves nothing behind
    expect_identical(.conSweep(.M, .bol)$pair, .r$pair)
  })

  test_that("a contracted set: steps that are transposed as executed", {
    # (an absorption so fast that the steps grow past the formula's stability limit, in the subjects 2 and 4)
    .M <- .conModel(
      f = c(
        depot = "-exp(7.3 + tka + eka)*depot",
        central = "exp(7.3 + tka + eka)*depot - exp(tcl + ecl - tv)*central"
      )
    )
    .ev <- do.call(
      rbind,
      lapply(1:4, function(.i) {
        .t <- if (.i %% 2 == 0) 3 else 0
        .o <- c(0.5, 1, 2, 3, 4, 6, 8, 10, 12, 16, 24)
        data.frame(
          id = .i,
          time = c(.t, .t + 12, .o),
          amt = c(320, 320, 0 * .o),
          rate = 0,
          ii = 0,
          ss = 0,
          cmt = c("depot", "depot", rep("central", length(.o))),
          evid = c(1, 1, 0 * .o)
        )
      })
    )
    .ev <- .ev[order(.ev$id, .ev$time, .ev$evid == 0), ]
    .w <- .conW
    .p <- .conP
    on.exit({
      assign(".conW", .w, envir = environment(.conSweep))
      assign(".conP", .p, envir = environment(.conSweep))
    })
    assign(".conW", c(.w, .w[1]), envir = environment(.conSweep))
    assign(".conP", rbind(.p, .p[1, ]), envir = environment(.conSweep))
    .r <- .conSweep(.M, .ev, tol = 1e-6, check = FALSE)
    expect_equal(.r$info[, 3] > 0, c(FALSE, TRUE, FALSE, TRUE))
    expect_true(all(is.finite(unlist(.r$pair[1:4]))))
    # a check without a gradient to look at verifies nothing: those subjects have no rows, the others theirs
    .tan <- cbind(.M$tan[, 1:2], matrix(-1L, 2L, length(.M$state) - 2L))
    .s <- .conSweep(.M, .ev, tol = 1e-6, check = list(tan = .tan, par = 0:1))
    for (.k in 1:4) {
      expect_equal(apply(is.finite(.s$pair[[.k]]), 1, all), c(TRUE, FALSE, TRUE, FALSE))
      expect_true(all(is.na(.s$pair[[.k]][c(2, 4), ])))
      expect_identical(.s$pair[[.k]][c(1, 3), ], .r$pair[[.k]][c(1, 3), ])
    }
  })

  test_that("a contracted set: a lag that only the direction without a place in the sum reads, with equations in time", {
    # (no third-order forward model has this: second differences, extrapolated twice, of sum_kl W_kl x_kl)
    .f <- c(
      depot = "-exp(tka+eka)*depot",
      central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*central*(1 + 0.3*sin(t+eka))"
    )
    .lag <- "alag(central) = exp(-1 + 0.7*th)"
    .M <- .conModel(.lag, f = .f, theta = "th", ref = FALSE)
    .fw <- rxode2(
      paste(c("param(tka, tcl, tv, eka, ecl, th)", sprintf("d/dt(%s) = %s", names(.f), .f), .lag), collapse = "\n"),
      calcSens = .M$eta,
      calcSens2 = .M$eta
    )
    for (.ev in list(.bol, .inf)) {
      .r <- .conSweep(.M, .ev)
      expect_identical(.r$warn, character(0))
      .cc <- .conSeed(.M, .ev)
      .k <- function(a, x, b, y) {
        .p <- .conP
        .p[[a]] <- .p[[a]] + x
        .p[[b]] <- .p[[b]] + y
        .s <- as.data.frame(do.call(
          rxSolve,
          c(list(.fw, .p, .ev, method = "liblsoda", addDosing = FALSE), .conCtl(1e-13))
        ))
        vapply(
          1:3,
          function(.i) {
            .z <- .s[.s$id == .i, ]
            .z <- .z[match(.ev$time[.ev$id == .i & .ev$evid == 0], .z$time), ]
            .x <- function(.a, .b) as.matrix(.z[, .conSn(.M$st, .M$eta[.a], .M$eta[.b])])
            .w <- .conW[[.i]]
            sum(.cc[[.i]] * (.w[1, 1] * .x(1, 1) + 2 * .w[1, 2] * .x(1, 2) + .w[2, 2] * .x(2, 2)))
          },
          0
        )
      }
      .d <- function(a, b, h) (.k(a, h, b, h) - .k(a, h, b, -h) - .k(a, -h, b, h) + .k(a, -h, b, -h)) / (4 * h^2)
      .ref <- vapply(
        list(c(1, 1), c(1, 2), c(1, 3), c(2, 2), c(2, 3), c(3, 3)),
        function(.ab) {
          .h <- lapply(c(8e-3, 4e-3, 2e-3), function(.h) .d(.M$dirs[.ab[1]], .M$dirs[.ab[2]], .h))
          .r1 <- (4 * .h[[2]] - .h[[1]]) / 3
          (16 * (4 * .h[[3]] - .h[[2]]) / 3 - .r1) / 15
        },
        numeric(3)
      )
      expect_lt(max(apply(abs(.r$pair[[4]] - .ref), 1, max) / apply(abs(.ref), 1, max)), 1e-6)
    }
  })

  test_that("a contracted set: a time that a contracted direction moves where the equations read the time is refused", {
    .M <- .conModel(
      "alag(central) = exp(-1 + 0.4*eka)",
      ref = FALSE,
      f = c(depot = "-exp(tka+eka)*depot", central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*central*(1 + 0.2*sin(t))")
    )
    .r <- .conSweep(.M, .bol)
    expect_true(any(grepl("a right-hand side reads the time", .r$warn)))
    expect_true(all(is.na(.r$pair[[4]])))
    expect_true(all(is.finite(unlist(.r$pair[1:3]))))
  })

  .oneSub <- function(...) .conEv(..., n = 1L, obs = list(c(0.5, 2, 4, 14, 20)))
  .fc <- c(central = "-exp(tcl - tv)*central")

  test_that("a contracted set: a steady state where only the fourth derivatives of a modifier are there", {
    for (.z in list(
      list("dur(central) = 3 + (eka - 0.1)^4", -2),
      list("rate(central) = 20 + (eka - 0.1)^4", -1),
      list("f(central) = 1 + (eka - 0.1)^4", 20)
    )) {
      .M <- .conModel(.z[[1]], f = .fc, eta = "eka")
      .same(.M, .oneSub(time = 0, amt = 60, rate = .z[[2]], ii = 12, ss = 1, cmt = "central"), cores = 1L)
    }
  })

  test_that("a contracted set: the refusal does not read the value of a time derivative where the dose lands", {
    # the dose lands at t = 1, where the first time derivatives are zero and the second (or fourth) are not
    .ev <- .conEv(time = 0, amt = 100, cmt = "central", n = 1L, obs = list(c(0.5, 2, 3)))
    .lag <- "alag(central) = 1 + 0.4*(eka - 0.1)"
    .M <- .conModel(.lag, f = c(central = "-exp(tcl - tv)*central*(1 + 0.2*(t - 1)^2)"), eta = "eka", ref = FALSE)
    .r <- .conSweep(.M, .ev)
    expect_true(any(grepl("a right-hand side reads the time", .r$warn)))
    expect_true(all(is.na(.r$pair[[3]])))
    .M <- .conModel(c(.lag, "f(central) = 1 + 0.2*(t - 1)^4"), f = .fc, eta = "eka", ref = FALSE)
    .r <- .conSweep(.M, .ev)
    expect_true(any(grepl("with an f() that reads the time", .r$warn, fixed = TRUE)))
    expect_true(all(is.na(.r$pair[[3]])))
  })

  test_that("a contracted set: a mixed fourth derivative of an f() that reads the time is refused by the model", {
    # with every parameter 0 the dose lands at t = 1, where every derivative that the rows have is 0, and
    # d4 / dth2 deka2 is not
    .p <- .conP
    on.exit(assign(".conP", .p, envir = environment(.conSweep)))
    assign(".conP", .p * 0 + rep(c(0.3, 1, 3, 0, 0, 0), each = 3), envir = environment(.conSweep))
    .refused <- function(M, ev) {
      .r <- .conSweep(M, ev)
      expect_true(any(grepl("with an f() that reads the time", .r$warn, fixed = TRUE)))
      expect_true(all(is.na(.r$pair[[3]])))
      expect_true(all(is.finite(unlist(.r$pair[1:2]))))
    }
    .dirs <- function(...) .conModel(c(...), f = .fc, eta = "eka", theta = c("th", "ecl"), ref = FALSE)
    .M <- .dirs("alag(central) = 1 + th + ecl", "f(central) = 1 + eka^2*(t - 1)^2")
    .refused(.M, .conEv(time = 0, amt = 100, cmt = "central", n = 1L, obs = list(c(0.5, 2, 3))))
    # ... also in the time of another dose, that a lag moves
    .M <- .conModel(
      c("alag(depot) = 0.5 + th", "f(central) = 1 + eka^2*(tad(depot) - 1)^2"),
      f = c(depot = "-depot", central = "depot - exp(tcl - tv)*central"),
      eta = "eka",
      theta = "th",
      ref = FALSE
    )
    .refused(
      .M,
      .conEv(time = c(0, 1.5), amt = 100, cmt = c("depot", "central"), n = 1L, obs = list(c(1, 2, 3)))
    )
  })

  test_that("a contracted set: the time derivatives of the equations next to a pole", {
    # x' = -x / (K + x) from 2 K has K log(x) + x = K log(2 K) + 2 K - t; a bolus of K lands at K (1 + log(2)) + eka,
    # where x = K, and the pole at -K is 2 K / 3 of time away
    .K <- 0.0011
    .x <- function(e) {
      .root <- function(v) {
        .y <- .K
        for (.i in 1:100) {
          .y <- .y - (.K * log(.y) + .y - v) / (.K / .y + 1)
        }
        .y
      }
      .L <- .K * (1 + log(2)) + e
      .b <- .root(.K * log(2 * .K) + 2 * .K - .L) + .K
      .root(.K * log(.b) + .b - (0.004 - .L))
    }
    .d4 <- function(h) sum(c(1, -4, 6, -4, 1) * vapply(-2:2 * h, .x, 0)) / h^4
    .truth <- (4 * .d4(4e-5) - .d4(8e-5)) / 3
    .M <- .conModel(
      sprintf("alag(central) = %.17g + (eka - 0.1)", .K * (1 + log(2))),
      f = c(central = sprintf("-central/(%.17g + central)", .K)),
      ini = c(central = sprintf("%.17g", 2 * .K)),
      eta = "eka",
      ref = FALSE
    )
    .ev <- .conEv(time = 0, amt = .K, cmt = "central", n = 1L, obs = list(0.004))
    .r <- .conSweep(.M, .ev, tol = 1e-12)
    expect_identical(.r$warn, character(0))
    expect_equal(.r$pair[[3]][1, 1], .conW[[1]][1, 1] * .conSeed(.M, .ev)[[1]][1, 1] * .truth, tolerance = 1e-5)
  })

  test_that("a contracted set: f() = 0 with a modeled dur() is an infusion of rate 0, not a bolus", {
    .M <- .conModel(c("f(central) = (eka - 0.1)^4", "dur(central) = 2"), f = .fc, eta = "eka", ref = FALSE)
    .t <- c(1, 1.5, 3)
    .ev <- .conEv(time = 0, amt = 100, rate = -2, cmt = "central", n = 1L, obs = list(.t))
    # (no state is off 0 here, so no error estimate sets the steps)
    .r <- .conSweep(.M, .ev, hmax = 1e-3)
    .k <- exp(.conP$tcl[1] - .conP$tv[1])
    # d4 of the rate f amt / dur is 24 amt / 2
    .x <- 1200 / .k * (1 - exp(-.k * pmin(.t, 2))) * exp(-.k * pmax(.t - 2, 0))
    expect_identical(.r$warn, character(0))
    expect_equal(.r$pair[[3]][1, 1], .conW[[1]][1, 1] * sum(.conSeed(.M, .ev)[[1]][, 1] * .x), tolerance = 1e-8)
  })

  test_that("a contracted set: a covariate in an equation counts as time where it moves", {
    .M <- .conModel(
      "alag(central) = exp(-1 + 0.4*eka)",
      f = c(central = "-exp(tcl - tv)*central*(WT/70)"),
      eta = "eka",
      ref = FALSE
    )
    .ev <- .conEv(time = 0, amt = 100, cmt = "central", n = 1L, obs = list(c(0.5, 2, 3)))
    .run <- function(wt, ...) {
      .ev$WT <- wt
      .conSweep(.M, .ev, ...)
    }
    # constant on the records (and a step covariate, which is constant between them): served
    for (.r in list(.run(70), .run(c(70, 70, 75, 80), covsInterpolation = "locf"))) {
      expect_identical(.r$warn, character(0))
      expect_true(all(is.finite(.r$pair[[3]])))
    }
    .r <- .run(c(70, 70, 75, 80), covsInterpolation = "linear")
    expect_true(any(grepl("a right-hand side reads the time", .r$warn)))
    expect_true(all(is.na(.r$pair[[3]])))
  })

  test_that("a contracted set: a later pass with another number of sets forms no contracted term", {
    .M <- .conModel("rate(central) = exp(3 + 0.4*eka + 0.2*th)", theta = "th", ref = FALSE)
    .ev <- .conEv(time = 0, amt = 100, rate = -1, cmt = "central")
    .cc <- .conSeed(.M, .ev)
    .at <- c(
      lapply(.M$eta, function(.e) .conSn(.M$st, .e)),
      list(.M$st, .conSg(.M$st), .conSn(.M$st, .M$theta))
    )
    .cover <- lapply(.at, function(.a) {
      lapply(unname(.cc), function(.m) {
        .z <- matrix(0, nrow(.m), length(.M$state))
        .z[, match(.a, .M$state)] <- .m
        .z
      })
    })
    .w <- t(vapply(.conW, function(.w) .w[c(1, 3, 4)], numeric(3)))
    colnames(.w) <- c("w11", "w12", "w22")
    .sweep <- function(passes) {
      .args <- list(
        .M$m,
        cbind(.conP, .w),
        .ev,
        NULL,
        0L,
        method = "liblsodaadj",
        allBase = TRUE,
        cores = 1L,
        passes = passes,
        jac = .M$jac,
        pairs = list(tan = .M$tan, par = seq_along(.M$dirs) - 1L, all = TRUE, contract = .conA(.M))
      )
      utils::capture.output(.r <- do.call(.rxAdjointSeeded, c(.args, .conCtl(1e-11))))
      .r
    }
    .r <- .sweep(list(.cover))
    .two <- .sweep(list(.cover, .cover[-length(.cover)]))
    expect_identical(.two$pairK[[1]], .r$pairK[[1]])
    expect_true(all(is.na(unlist(.two$pairK[[2]]))))
    # ... and leaves the pass after it its rows
    .two <- .sweep(list(.cover[-length(.cover)], .cover))
    expect_true(all(is.na(unlist(.two$pairK[[1]]))))
    expect_identical(.two$pairK[[2]], .r$pairK[[1]])
  })

  test_that("a contracted set: fourth derivatives that have no row numbers are refused", {
    # the second state's rows start at the square of the number of directions, past the next kind of row
    .p <- paste0("p", seq_len(520))
    .txt <- paste(
      c(sprintf("param(%s)", paste(.p, collapse = ", ")), "d/dt(s1) = -s1", "d/dt(s2) = -s2", "f(s2) = exp(p1)"),
      collapse = "\n"
    )
    expect_error(
      .rxAdjointExpand(
        rxModelVars(.txt),
        character(0),
        slots = FALSE,
        jac = FALSE,
        hvp = .p,
        outputs = c(o1 = "0"),
        hess = TRUE,
        contract = list(sum = character(0), skip = character(0), over = c("s1", "s2"))
      ),
      "have no row numbers"
    )
  })
})
rxTest({
  test_that("a contracted set: a steady-state infusion whose lag is a whole number of intervals", {
    .p <- .conP
    .p[, c("eka", "ecl")] <- 0
    .old <- .conP
    assign(".conP", .p, envir = environment(.conSweep))
    on.exit(assign(".conP", .old, envir = environment(.conSweep)))
    # (no observation where a dose lands: the derivative is one-sided there)
    .obs <- rep(list(c(1, 2.7, 4, 6.3, 7.7)), 3)
    .ev <- .conEv(time = 0, amt = 40, rate = 20, ii = 6, ss = 1, cmt = "central", obs = .obs)
    for (.l in c("6*exp(0.1*eka)", "6 + 0.5*eka^2")) {
      .M <- .conModel(extra = sprintf("alag(central) = %s", .l))
      .r <- .conSweep(.M, .ev)
      expect_equal(.r$ok, rep(1L, 3L))
      expect_lt(.conErr(.r, .conRef(.M, .ev)), 2e-8)
    }
  })
})
