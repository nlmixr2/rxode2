rxTest({
  .diffModel <- function(n, extra = character(0)) {
    paste(
      c(
        "d/dt(C1) = D*(C2 - C1) - kel*C1",
        sprintf("d/dt(C%d) = D*(C%d - 2*C%d + C%d)", 2:(n - 1), 1:(n - 2), 2:(n - 1), 3:n),
        sprintf("d/dt(C%d) = D*(C%d - C%d)", n, n - 1, n),
        extra
      ),
      collapse = "\n"
    )
  }
  .ev <- et(amt = 100, cmt = "C1") |>
    et(seq(0, 24, length.out = 25))
  .p <- c(D = 50, kel = 0.1)

  test_that("rxControl(band=) is validated", {
    expect_equal(rxControl()$band, "auto")
    expect_equal(rxControl(band = c(1, 2))$band, c(1L, 2L))
    expect_false(rxControl(band = FALSE)$band)
    expect_error(rxControl(band = "banded"))
    expect_error(rxControl(band = c(-1, 1)))
    expect_error(rxControl(band = 1))
  })

  test_that("band = 'auto' resolves only for large, narrow models", {
    .big <- rxode2(.diffModel(30))
    .small <- rxode2(.diffModel(10))
    .ctl <- rxControl(method = "lsoda")
    expect_equal(.rxBandResolve(.big, .ctl), c(1L, 1L, 30L))
    expect_null(.rxBandResolve(.small, .ctl))
    expect_equal(.rxBandResolve(.small, rxControl(method = "lsoda", band = TRUE)), c(1L, 1L, 10L))
    expect_null(.rxBandResolve(.big, rxControl(method = "lsoda", band = FALSE)))
    expect_equal(.rxBandResolve(.big, rxControl(band = c(2, 3))), c(2L, 3L, 30L))
    # a coupling term (here a feedback from the last state) widens the band
    .wide <- rxode2(.diffModel(30, "d/dt(e) = C1 + C30"))
    expect_equal(.rxStateBandwidth(.wide), c(30L, 1L))
    expect_null(.rxBandResolve(.wide, .ctl))
    # cvode: the band solver takes any narrower band, the Krylov solvers none
    .ctl <- rxControl(method = "cvode", cvodeLinSolver = "band")
    expect_equal(.rxBandResolve(.small, .ctl), c(1L, 1L, 10L))
    expect_null(.rxBandResolve(.big, rxControl(method = "cvode", cvodeLinSolver = "gmres")))
  })

  test_that("banded liblsoda, lsoda, bdf and cvode solves match the dense solves", {
    .m <- rxode2(.diffModel(40))
    for (.method in c("liblsoda", "lsoda", "bdf", "cvode")) {
      .dense <- rxSolve(.m, .p, .ev, method = .method, band = FALSE)
      .band <- rxSolve(.m, .p, .ev, method = .method)
      expect_equal(as.data.frame(.band), as.data.frame(.dense), tolerance = 1e-4)
      # the banded Jacobian takes ml + mu + 1 derivative calls, not one per state
      expect_lt(.band$counts$dadt, .dense$counts$dadt)
    }
    # the band is reset after the solve
    expect_equal(.Call(`_rxode2_setRxBand`, -1L, -1L, -1L), c(-1L, -1L, -1L))
  })

  test_that("a non-symmetric explicit band with several subjects matches dense liblsoda", {
    .adv <- rxode2(paste(
      c(
        "d/dt(C1) = -v*C1",
        sprintf("d/dt(C%d) = v*(C%d - C%d) + D*(C%d - C%d)", 2:30, 1:29, 2:30, c(3:30, 30), 2:30)
      ),
      collapse = "\n"
    ))
    expect_equal(.rxStateBandwidth(.adv), c(1L, 1L))
    .p2 <- data.frame(v = c(5, 20), D = c(1, 30))
    .dense <- rxSolve(.adv, .p2, .ev, band = FALSE, cores = 2)
    .band <- rxSolve(.adv, .p2, .ev, band = c(2L, 1L), cores = 2)
    expect_equal(as.data.frame(.band), as.data.frame(.dense), tolerance = 1e-4)
  })

  test_that("a banded liblsoda solve matches dense on a gridded PDE model", {
    .m <- rxode2("
      grid(x, from = 0, to = 1, n = 60)
      d/dt(C[x]) = D * d2x(C) - v * dx(C) - k * C[x]
      flux(C, x = 0) = kin
    ")
    .e <- et(seq(0, 10, by = 1))
    .pp <- c(D = 0.01, v = 0.05, k = 0.1, kin = 1)
    .dense <- rxSolve(.m, .pp, .e, band = FALSE)
    .band <- rxSolve(.m, .pp, .e)
    expect_equal(.band$C_60, .dense$C_60, tolerance = 1e-5)
    expect_equal(.band$C_1, .dense$C_1, tolerance = 1e-5)
    expect_lt(.band$counts$dadt, .dense$counts$dadt)
  })

  test_that("liblsodaadj reverses the banded steps: its sensitivities match the dense ones (#2239)", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    .txt <- .diffModel(20)
    .cs <- c("D", "kel")
    .dense <- rxSolveAdjointRk4(.txt, .ev, .p, .cs, method = "liblsodaadj", band = FALSE)
    .sc <- grep("^rx__sens_", names(.dense), value = TRUE)
    .fwd <- as.data.frame(rxSolve(
      rxode2(.txt, calcSens = .cs),
      .p,
      .ev,
      method = "liblsoda",
      atol = 1e-10,
      rtol = 1e-10,
      band = FALSE
    ))
    .adj <- rxSolveAdjointRk4(.txt, .ev, .p, .cs, method = "liblsodaadj")
    expect_equal(.adj[, .sc], .dense[, .sc], tolerance = 1e-5)
    expect_equal(.adj[, .sc], .fwd[, .sc], tolerance = 1e-3)
    # a band narrower than J: liblsoda's chord matrix is truncated (more steps)
    # and the transposes fall back to the dense factorization
    .adj <- rxSolveAdjointRk4(.txt, .ev, .p, .cs, method = "liblsodaadj", band = c(0L, 1L))
    expect_equal(.adj[, .sc], .fwd[, .sc], tolerance = 1e-3)
  })

  test_that("a seeded liblsodaadj sweep reverses liblsoda's banded chord matrix as executed (#2239)", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    .x <- .rxAdjointExpand(.diffModel(20), c("D", "kel"), slots = FALSE)
    .m <- rxode2(.x$text)
    .nObs <- sum(as.data.frame(.ev)$evid == 0)
    .cov <- withr::with_seed(1, list(list(matrix(rnorm(.nObs * .x$ns), .nObs, .x$ns))))
    .run <- function(band, tol = 1e-8) {
      suppressWarnings(.rxAdjointSeeded(
        .m,
        .p,
        .ev,
        NULL,
        .x$np,
        method = "liblsodaadj",
        atol = tol,
        rtol = tol,
        passes = list(.cov),
        band = band
      ))$grad[[1]][[1]]
    }
    .ref <- .run(FALSE, 1e-11)
    # every step transposed corrector pass by pass (the debugging switch; its
    # self-check report is dropped)
    withr::local_envvar(RX_LSADJ_SELFCHECK = "executed")
    for (.band in list(TRUE, c(0L, 1L))) {
      utils::capture.output(.g <- .run(.band), type = "message")
      expect_true(all(is.finite(.g)))
      expect_equal(.g, .ref, tolerance = 1e-3)
    }
  })

  test_that("the liblsodaadj small-block sweep factors a banded block as the dense sweep does (#2239)", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    .x <- .rxAdjointExpand(.diffModel(20), c("D", "kel"), slots = FALSE)
    .m <- rxode2(.x$text)
    .jl <- list(
      model = .rxAdjointVjpModel(.m, .x$jacComp$text),
      row = .x$jacComp$row,
      col = .x$jacComp$col,
      val = .x$jacComp$val
    )
    .nObs <- sum(as.data.frame(.ev)$evid == 0)
    .cov <- withr::with_seed(1, list(list(matrix(rnorm(.nObs * .x$ns), .nObs, .x$ns))))
    .run <- function(band, jac = .jl) {
      .r <- suppressWarnings(.rxAdjointSeeded(
        .m,
        .p,
        .ev,
        NULL,
        .x$np,
        method = "liblsodaadj",
        atol = 1e-8,
        rtol = 1e-8,
        passes = list(.cov),
        jac = jac,
        band = band
      ))
      expect_equal(.r$ok, 1L)
      .r$grad[[1]][[1]]
    }
    .band <- .run(TRUE)
    # the same forward pass reversed by the dense transposes
    expect_equal(.band, .run(TRUE, jac = NULL), tolerance = 1e-10)
    expect_equal(.band, .run(FALSE), tolerance = 1e-6)
  })
})
