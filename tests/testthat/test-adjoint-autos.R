rxTest({
  # autos: dop853s / Radau IIA5 per-step switch with an exact discrete adjoint.  The
  # seeded gradient is the derivative of the map the solve computes, so it must equal
  # Richardson central differences of the same solve with the step sequence (and with it
  # the explicit / stiff switch points) frozen (.rxAutoFreeze: 1 records, 2 replays).
  .fz <- function(m) invisible(.Call(`_rxode2_rxAutoFreeze`, as.integer(m), 2L, PACKAGE = "rxode2"))
  .ast <- function() .Call(`_rxode2_rxAutoStats`, TRUE, PACKAGE = "rxode2")
  .txt <- paste(
    "d/dt(depot) = -exp(lka)*depot",
    "d/dt(center) = exp(lka)*depot - exp(lvm)*center/(exp(lkm)+center) - exp(lk12)*center + exp(lk21)*periph",
    "d/dt(periph) = exp(lk12)*center - exp(lk21)*periph",
    sep = "\n"
  )
  .cs <- c("lka", "lvm", "lkm", "lk12", "lk21")
  .st <- c("depot", "center", "periph")
  .tobs <- c(0.5, 1, 2, 4, 6, 8, 12, 24)
  .ev1 <- et(amt = 100, cmt = "depot") |> et(amt = 60, cmt = "depot", time = 6) |> et(.tobs)
  .ev <- rbind(cbind(as.data.frame(.ev1), id = 1L), cbind(as.data.frame(.ev1), id = 2L))
  .prmS <- data.frame(
    lka = c(0.3685, 0.1312),
    lvm = c(2.3241, 1.5626),
    lkm = c(1.5895, 1.676),
    lk12 = c(5.5317, 6.1362),
    lk21 = c(5.2825, 5.3423)
  )
  .prmN <- .prmS
  .prmN$lk12 <- log(c(0.5, 0.3))
  .prmN$lk21 <- log(c(0.2, 0.25))
  set.seed(3)
  .cover <- lapply(1:2, function(i) matrix(rnorm(length(.tobs) * 3), length(.tobs), 3))
  .x <- .rxAdjointExpand(rxode2(.txt), .cs, slots = FALSE)
  .m <- rxode2(.x$text)
  .seed <- function(prm, ...) {
    .rxAdjointSeeded(.m, prm, .ev, .cover, .x$np, method = "autos", atol = 1e-6, rtol = 1e-6, ...)
  }

  # Richardson central differences of the objective in column j of prm
  .rich <- function(obj, prm, j) {
    .D <- function(h) {
      .u <- prm
      .d <- prm
      .u[[j]] <- .u[[j]] + h
      .d[[j]] <- .d[[j]] - h
      (obj(.u) - obj(.d)) / (2 * h)
    }
    .h <- 1e-3 * max(abs(prm[[j]]), 1)
    (4 * .D(.h / 2) - .D(.h)) / 3
  }

  .check <- function(prm, radau, ...) {
    .obj <- function(p) {
      .fz(2L)
      .d <- as.data.frame(rxSolve(
        .m,
        p,
        .ev,
        method = "autos",
        atol = 1e-6,
        rtol = 1e-6,
        returnType = "data.frame",
        addDosing = FALSE,
        ...
      ))
      sum(vapply(1:2, function(i) sum(.cover[[i]] * as.matrix(.d[.d$id == i, .st])), 0))
    }
    .fz(1L)
    invisible(.ast())
    .g1 <- .seed(prm, ...)
    radau(.ast())
    .fz(2L)
    .g <- .seed(prm, ...)
    expect_equal(.g$ok, c(1L, 1L))
    expect_equal(.g$grad, .g1$grad, tolerance = 1e-12)
    .r <- vapply(.cs, function(j) .rich(.obj, prm, j), 0)
    expect_lt(max(abs(colSums(.g$grad) - .r)) / max(abs(.r)), 1e-7)
    .g
  }

  test_that("autos seeded gradient = Richardson differences of the same map (frozen steps)", {
    on.exit(.fz(0L), add = TRUE)
    # stiff: the solve starts explicit and switches to Radau steps
    .check(.prmS, function(c) {
      expect_gt(c[1], 0) # dop853 steps
      expect_gt(c[2], 0) # Radau steps
      expect_gt(c[6], 0) # switches
    })
    # non-stiff: no Radau step, no switch
    .check(.prmN, function(c) {
      expect_gt(c[1], 0)
      expect_equal(c[2], 0)
      expect_equal(c[6], 0)
    })
  })

  test_that("autos seeded gradient: 1 and 4 threads are identical", {
    .one <- .seed(.prmS, cores = 1L)
    .four <- .seed(.prmS, cores = 4L)
    expect_equal(.one$ok, c(1L, 1L))
    expect_identical(.four$grad, .one$grad)
    .p1 <- rxSolve(.m, .prmS, .ev, method = "autos", atol = 1e-6, rtol = 1e-6, cores = 1L, returnType = "data.frame")
    .p4 <- rxSolve(.m, .prmS, .ev, method = "autos", atol = 1e-6, rtol = 1e-6, cores = 4L, returnType = "data.frame")
    expect_identical(.p4, .p1)
  })

  test_that("autos is accurate against finite differences of dop853 at tight tolerance", {
    .p1 <- c(lka = .prmS$lka[1], lvm = .prmS$lvm[1], lkm = .prmS$lkm[1], lk12 = .prmS$lk12[1], lk21 = .prmS$lk21[1])
    .e1 <- as.data.frame(.ev1)
    .fd <- .adjFd(.txt, .e1, .p1, .cs)
    .want <- vapply(
      .cs,
      function(.p) {
        .f <- function(.s) sum(.cover[[1]][, match(.s, .st)] * .fd[[paste0("rx__sens_", .s, "_BY_", .p, "__")]])
        sum(vapply(.st, .f, 0))
      },
      0
    )
    for (.tol in c(1e-6, 1e-10)) {
      .g <- .rxAdjointSeeded(.m, .prmS[1, ], .ev1, .cover[1], .x$np, method = "autos", atol = .tol, rtol = .tol)
      expect_equal(.g$ok, 1L)
      expect_equal(unname(as.vector(.g$grad)), unname(.want), tolerance = 1e-5)
    }
  })

  test_that("plain solves of autos (unexpanded model) track liblsoda", {
    .p <- rxSolve(rxode2(.txt), .prmS, .ev, method = "autos", atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
    .l <- rxSolve(rxode2(.txt), .prmS, .ev, method = "liblsoda", atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    expect_equal(.p$center, .l$center, tolerance = 1e-6)
    .m0 <- rxode2("d/dt(depot) = -ka*depot\nd/dt(center) = ka*depot - k*center")
    .e0 <- et(amt = 100) |> et(c(1, 2, 4, 8))
    .lc <- rxSolve(.m0, c(ka = 1, k = 0.1), .e0, method = "liblsoda", atol = 1e-12, rtol = 1e-12)$center
    expect_equal(rxSolve(.m0, c(ka = 1, k = 0.1), .e0, method = "autos")$center, .lc, tolerance = 1e-5)
  })

  test_that("autos refuses steady-state dosing in the adjoint (no silent wrong gradient)", {
    .ess <- et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(c(1, 4, 12))
    .es <- cbind(as.data.frame(.ess), id = 1L)
    .cv <- list(matrix(1, 3, 3))
    # (the plain solve of the same ss dosing runs)
    expect_equal(nrow(rxSolve(rxode2(.txt), .prmN[1, ], .es, method = "autos")), 3L)
    .g <- suppressWarnings(.rxAdjointSeeded(
      .m,
      .prmN[1, ],
      .es,
      .cv,
      .x$np,
      method = "autos",
      atol = 1e-6,
      rtol = 1e-6
    ))
    expect_equal(.g$ok, 0L)
  })
  test_that("autos declines a modeled alag() in the adjoint (the lag term is not exact on adaptive steps)", {
    .tl <- paste(.txt, "alag(depot) = tlag", sep = "\n")
    .xl <- .rxAdjointExpand(rxode2(.tl), c(.cs, "tlag"), slots = FALSE)
    .ml <- rxode2(.xl$text)
    .pl <- cbind(.prmS[1, ], tlag = 0.7)
    .cl <- list(matrix(1, length(.tobs), 3))
    .e1 <- cbind(as.data.frame(.ev1), id = 1L)
    .g <- suppressWarnings(.rxAdjointSeeded(.ml, .pl, .e1, .cl, .xl$np, method = "autos", atol = 1e-6, rtol = 1e-6))
    expect_equal(.g$ok, 0L)
    # the same model without a lag-moving parameter still solves in plain mode
    expect_equal(nrow(rxSolve(rxode2(.tl), .pl, .e1, method = "autos")), length(.tobs))
  })

  test_that("autos gradient with a locf/nocb step covariate in d/dt = frozen-step Richardson differences", {
    on.exit(.fz(0L), add = TRUE)
    .tc <- paste("d/dt(depot) = -exp(lka)*depot", "d/dt(center) = exp(lka)*depot - wt*exp(lk)*center", sep = "\n")
    .csc <- c("lka", "lk")
    .xc <- .rxAdjointExpand(rxode2(.tc), .csc, slots = FALSE)
    .mc <- rxode2(.xc$text)
    .to <- c(0.5, 1, 2, 4, 6, 8)
    .e <- as.data.frame(et(amt = 100, cmt = "depot") |> et(.to))
    .e$id <- 1L
    .e$wt <- c(1, 1, 1.5, 1.5, 2.5, 2.5, 3)
    .pc <- data.frame(lka = 0.3, lk = -1)
    .cvc <- list(matrix(c(1, 2, 3, 1, 2, 3, 1, 2, 3, 1, 2, 3)[1:12], 6, 2))
    for (.int in c("locf", "nocb")) {
      .obj <- function(p) {
        .fz(2L)
        .d <- as.data.frame(rxSolve(
          .mc,
          p,
          .e,
          method = "autos",
          atol = 1e-6,
          rtol = 1e-6,
          returnType = "data.frame",
          addDosing = FALSE,
          covsInterpolation = .int
        ))
        sum(.cvc[[1]] * as.matrix(.d[, c("depot", "center")]))
      }
      .fz(1L)
      .g1 <- .rxAdjointSeeded(
        .mc,
        .pc,
        .e,
        .cvc,
        .xc$np,
        method = "autos",
        atol = 1e-6,
        rtol = 1e-6,
        covsInterpolation = .int
      )
      .fz(2L)
      .g <- .rxAdjointSeeded(
        .mc,
        .pc,
        .e,
        .cvc,
        .xc$np,
        method = "autos",
        atol = 1e-6,
        rtol = 1e-6,
        covsInterpolation = .int
      )
      expect_equal(.g$ok, 1L)
      .r <- vapply(.csc, function(j) .rich(.obj, .pc, j), 0)
      expect_lt(max(abs(colSums(.g$grad) - .r)) / max(abs(.r)), 1e-7)
    }
  })
})
