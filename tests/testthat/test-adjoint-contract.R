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
    # (a steep absorption, past the stability limit of the steps' formula)
    .M <- .conModel(
      f = c(
        depot = "-exp(7 + tka + eka)*depot",
        central = "exp(7 + tka + eka)*depot - exp(tcl + ecl - tv)*central*(1 + central/(50 + central))"
      )
    )
    .ev <- .conEv(time = c(0, 5.5), amt = c(320, 330), cmt = "depot")
    .r <- .conSweep(.M, .ev, tol = 1e-10, check = FALSE)
    expect_equal(.r$ok, rep(1L, 3L))
    expect_lt(.conErr(.r, .conRef(.M, .ev)), 1e-6)
    .r <- .conSweep(.M, .ev, tol = 1e-8, check = FALSE)
    # a check without a gradient to look at verifies nothing: such a subject has no rows, never a wrong one
    .tan <- cbind(.M$tan[, 1:2], matrix(-1L, 2L, length(.M$state) - 2L))
    .s <- .conSweep(.M, .ev, tol = 1e-8, check = list(tan = .tan, par = 0:1))
    for (.k in 1:4) {
      .f <- is.finite(.s$pair[[.k]])
      expect_equal(.s$pair[[.k]][.f], .r$pair[[.k]][.f])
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
})
