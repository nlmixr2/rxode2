rxTest({
  # liblsoda with rxControl(lsodaSensBlock = TRUE): a block iteration matrix for
  # forward-sensitivity models.  Same solution within the tolerance, default off.
  .m <- "k1 <- exp(lk1); k2 <- exp(lk2); k3 <- exp(lk3)
d/dt(a) <- -k1*a
d/dt(b) <- k1*a - k2*b + 0.001*c
d/dt(c) <- k2*b - k3*c
cp <- c"
  # rate constants 1e3 apart: stiff, so liblsoda uses its BDF (chord) branch
  .p <- c(lk1 = log(1e3), lk2 = 0, lk3 = log(1e-3))
  .ev <- et(amt = 100, cmt = 1) |> et(amt = 50, cmt = 1, time = 12) |> et(c(0.01, 0.1, 1, 4, 12, 13, 24, 48))
  .solve <- function(f, ev, blk, tol = 1e-8, cores = 1L, params = .p) {
    as.matrix(as.data.frame(rxSolve(
      f,
      ev,
      params = params,
      method = "liblsoda",
      atol = tol,
      rtol = tol,
      cores = cores,
      lsodaSensBlock = blk
    ))[, -1])
  }
  .f1 <- rxode2(.m, calcSens = names(.p))
  .f2 <- rxode2(.m, calcSens = names(.p), calcSens2 = names(.p))

  test_that("lsodaSensBlock is off by default and is a logical flag", {
    expect_false(rxControl()$lsodaSensBlock)
    expect_error(rxControl(lsodaSensBlock = NA))
    expect_error(rxControl(lsodaSensBlock = "yes"))
    expect_identical(
      as.data.frame(rxSolve(.f1, .ev, params = .p, method = "liblsoda")),
      as.data.frame(rxSolve(.f1, .ev, params = .p, method = "liblsoda", lsodaSensBlock = FALSE))
    )
  })

  test_that("first- and second-order sensitivities match the dense solve", {
    for (.tol in c(1e-6, 1e-10)) {
      for (.f in list(.f1, .f2)) {
        .d <- .solve(.f, .ev, FALSE, .tol)
        .b <- .solve(.f, .ev, TRUE, .tol)
        expect_equal(.b, .d, tolerance = 5e-3 * sqrt(.tol) + 1e-4)
        expect_gt(max(abs(.b[, grep("^rx__sens_", colnames(.b))])), 1)
      }
    }
  })

  test_that("infusions and steady state doses", {
    .e <- et(amt = 100, cmt = 1, rate = 50, ii = 24, addl = 3, ss = 1) |>
      et(amt = 40, cmt = 1, time = 6, dur = 2) |>
      et(c(0.5, 2, 6, 8, 12, 24, 30))
    # the slow 1e-3 state does not reach steady state in maxSS doses: same warning both ways
    suppressWarnings({
      expect_equal(.solve(.f1, .e, TRUE), .solve(.f1, .e, FALSE), tolerance = 1e-4)
      expect_equal(.solve(.f2, .e, TRUE), .solve(.f2, .e, FALSE), tolerance = 1e-4)
    })
  })

  test_that("pruned (ragged) sensitivity blocks use the block solve too", {
    .pr <- "d/dt(a) <- -ka*a
d/dt(b) <- ka*a - k*b + q*c
d/dt(c) <- k*b - q*c - 500*c + 0.5*d
d/dt(d) <- 500*c - 0.5*d
ka <- exp(lka); k <- exp(lk); q <- exp(lq)"
    .pp <- c(lka = 0, lk = -1, lq = -2)
    .e <- et(amt = 10, cmt = 1) |> et(c(0.1, 1, 4, 12, 24, 48))
    withr::with_options(list(rxode2.sensPrune = TRUE), {
      .f <- rxode2(.pr, calcSens = names(.pp))
      .g <- rxode2(.pr, calcSens = names(.pp), calcSens2 = names(.pp))
    })
    expect_lt(length(rxState(.f)), length(rxState(rxode2(.pr, calcSens = names(.pp)))))
    for (.x in list(.f, .g)) {
      expect_equal(.solve(.x, .e, TRUE, params = .pp), .solve(.x, .e, FALSE, params = .pp), tolerance = 1e-4)
    }
  })

  test_that("one thread and four threads give the same block solve", {
    .e <- do.call(
      rbind,
      lapply(1:6, function(i) {
        .d <- as.data.frame(et(amt = 100 * i, cmt = 1) |> et(c(0.5, 2, 8, 24, 48)))
        .d$id <- i
        .d
      })
    )
    expect_identical(.solve(.f2, .e, TRUE, cores = 1L), .solve(.f2, .e, TRUE, cores = 4L))
  })

  test_that("models without the sensitivity layout, and other methods, are untouched", {
    .plain <- rxode2(.m)
    expect_identical(.solve(.plain, .ev, TRUE, params = .p), .solve(.plain, .ev, FALSE, params = .p))
    .r <- function(blk) {
      as.data.frame(rxSolve(
        .f1,
        .ev,
        params = .p,
        method = "dop853",
        atol = 1e-8,
        rtol = 1e-8,
        cores = 1,
        lsodaSensBlock = blk
      ))
    }
    expect_identical(.r(TRUE), .r(FALSE))
  })

  test_that("an unrecognized sensitivity layout falls back to the dense solve", {
    .m2 <- "d/dt(a) <- -1000*a + 0.001*b
d/dt(b) <- 1000*a - 0.001*b
d/dt(rx__sens_a_BY_p__) <- -1000*rx__sens_a_BY_p__
d/dt(rx__sens_q_BY_p__) <- -rx__sens_q_BY_p__"
    .f <- rxode2(.m2)
    .e <- et(amt = 1, cmt = 1) |> et(c(0.1, 1, 10))
    .r <- function(blk) as.data.frame(rxSolve(.f, .e, method = "liblsoda", cores = 1, lsodaSensBlock = blk))
    expect_identical(.r(TRUE), .r(FALSE))
  })

  test_that("the chord matrix of the sensitivity states, solved by blocks, gives the solution of another method", {
    # liblsoda's default: the block lower triangle is factored as f_x and solved block by block; the
    # states, first- and second-order sensitivities are those of dop853 at a tight tolerance
    .e <- et(amt = 100, cmt = 1) |> et(amt = 50, cmt = 1, time = 12) |> et(c(0.01, 0.1, 1, 4, 12, 13, 24, 48))
    .s <- function(f, method) {
      as.matrix(as.data.frame(rxSolve(
        f,
        .e,
        params = .p,
        method = method,
        atol = 1e-10,
        rtol = 1e-10,
        atolSens = 1e-10,
        rtolSens = 1e-10,
        cores = 1L
      ))[, -1])
    }
    for (.f in list(.f1, .f2)) {
      .l <- .s(.f, "liblsoda")
      .d <- .s(.f, "dop853")
      expect_equal(.l, .d, tolerance = 1e-5)
      expect_gt(max(abs(.l[, grep("^rx__sens_", colnames(.l))])), 1)
    }
  })

  test_that("the block solve pivots: off-diagonal couplings larger than the diagonal", {
    # I - h el1 f_x has its largest entries off the diagonal once the steps are long, so the LU of f_x
    # and the block solves through it swap rows
    .mp <- "k1 <- exp(lk1); k2 <- exp(lk2); k3 <- exp(lk3)
d/dt(a) <- -k1*a + 1e5*c
d/dt(b) <- 1e5*a - k2*b
d/dt(c) <- -k3*c
cp <- b"
    .pp <- c(lk1 = log(100), lk2 = log(100), lk3 = log(1000))
    .fp <- rxode2(.mp, calcSens = names(.pp))
    .ep <- et(amt = 1e-3, cmt = 3) |> et(c(0.001, 0.01, 0.1, 0.5, 1, 2))
    .s <- function(method) {
      as.matrix(as.data.frame(rxSolve(
        .fp,
        .ep,
        params = .pp,
        method = method,
        atol = 1e-10,
        rtol = 1e-10,
        atolSens = 1e-10,
        rtolSens = 1e-10,
        cores = 1L
      ))[, -1])
    }
    expect_equal(.s("liblsoda"), .s("dop853"), tolerance = 1e-5)
  })
})
