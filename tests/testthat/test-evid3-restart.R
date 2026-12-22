rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # An evid = 3 record that restarts time starts a new occasion: it solves as the
  # same records do in a subject of their own (rxode2#2821)
  .occ <- list(
    data.frame(
      time = c(0, 0, 1, 3, 24),
      evid = c(1, 0, 0, 1, 0),
      amt = c(10, 0, 0, 20, 0),
      w = c(60, 60, 63, 65, 70)
    ),
    data.frame(
      time = c(0.5, 1, 1.5, 2, 5, 30),
      evid = c(1, 0, 1, 0, 0, 0),
      amt = c(50, 0, 20, 0, 0, 0),
      w = c(60, 63, 65, 66, 75, 80)
    ),
    data.frame(time = c(1, 2, 40), evid = c(1, 0, 0), amt = c(10, 0, 0), w = c(60, 66, 90))
  )
  .reset <- data.frame(time = 0, evid = 3, amt = 0, w = 60)
  .restart <- cbind(id = 1, cmt = 1, rbind(.occ[[1]], .reset, .occ[[2]], .reset, .occ[[3]]))
  .apart <- cbind(id = rep(1:3, vapply(.occ, nrow, 1L)), cmt = 1, do.call(rbind, .occ))

  .expectSame <- function(m, cols, tolerance = 1e-5, ..., info = NULL) {
    .solve <- function(d) {
      as.data.frame(rxSolve(m, d, ..., atol = 1e-9, rtol = 1e-9))[, c("time", cols)]
    }
    expect_equal(.solve(.restart), .solve(.apart), tolerance = tolerance, info = info)
  }

  test_that("the states after a reset that restarts time match the closed form", {
    .m <- rxode2("a(0) <- 100\nd/dt(a) <- -0.2 * a")
    .d <- data.frame(id = 1, time = c(0, 1, 24, 0, 1, 2), evid = c(0, 0, 0, 3, 0, 0), amt = 0)
    for (.meth in c("liblsoda", "dop853")) {
      .r <- rxSolve(.m, .d, method = .meth, atol = 1e-10, rtol = 1e-10)
      expect_equal(.r$time, c(0, 1, 24, 1, 2))
      expect_equal(.r$a, 100 * exp(-0.2 * .r$time), tolerance = 1e-7)
    }
  })

  test_that("every kind of method restarts at the reset", {
    .m <- rxode2(
      "a(0) <- 100\nc(0) <- 5\nd/dt(a) <- -0.2 * a + 0.1 * sin(t)\nd/dt(b) <- 0.2 * a * w / 70 - 0.1 * b\nd/dt(c) <- 1 - 0.3 * c\ntm <- t"
    )
    for (.meth in c("liblsoda", "lsoda", "dop853", "dop853+ros4", "cvode", "bdf", "ab", "rk4s", "ros4", "gauss6")) {
      .expectSame(.m, c("a", "b", "c", "tm"), method = .meth, info = .meth)
    }
    .expectSame(.m, c("a", "b", "c", "tm"), method = "dop853", dense = TRUE, info = "dense")
  })

  test_that("indLin and the GPU methods restart at the reset", {
    skip_on_cran()
    .m <- rxode2("a(0) <- 100\nd/dt(a) <- 1 - 0.2 * a\nd/dt(b) <- 0.2 * a - 0.1 * b")
    .expectSame(.m, c("a", "b"), method = "indLin")
    .expectSame(.m, c("a", "b"), method = "gpuT54", gpuBackend = "cpu")
  })

  test_that("linCmt() mixed with ODEs is advanced over the time since the reset", {
    .m <- rxode2(
      "cl <- w / 60\nv <- 10\nka <- 0.5\nb(0) <- 3\nd/dt(b) <- 1 - 0.1 * b + 0.01 * central\ncp <- linCmt()"
    )
    for (.meth in c("liblsoda", "dop853", "cvode")) {
      for (.ci in c("locf", "nocb", "midpoint")) {
        .expectSame(.m, c("b", "cp"), method = .meth, covsInterpolation = .ci, info = paste(.meth, .ci))
      }
    }
  })

  test_that("forward and adjoint sensitivities restart at the reset", {
    .txt <- "a(0) <- a0\nd/dt(a) <- -k * a\nd/dt(b) <- k * a - kb * b"
    .p <- c(k = 0.2, kb = 0.1, a0 = 100)
    .sens <- paste0("rx__sens_", rep(c("a", "b"), 3), "_BY_", rep(names(.p), each = 2), "__")
    .ref <- as.data.frame(
      rxSolve(rxode2(.txt, calcSens = names(.p)), .apart, .p, atol = 1e-10, rtol = 1e-10)
    )[, .sens]
    .fwd <- as.data.frame(
      rxSolve(rxode2(.txt, calcSens = names(.p)), .restart, .p, atol = 1e-10, rtol = 1e-10)
    )[, .sens]
    expect_equal(.fwd, .ref, tolerance = 1e-6)
    for (.meth in c("rk4s", "dop853s", "ros4s", "abs", "cvodesadj", "liblsodaadj")) {
      .r <- as.data.frame(rxSolveAdjointRk4(
        .txt,
        .restart,
        params = .p,
        calcSens = names(.p),
        method = .meth,
        atol = 1e-9,
        rtol = 1e-9,
        hmin = if (.meth %in% c("rk4s", "abs")) 0.01 else 0
      ))
      expect_equal(.r[, .sens], .ref, tolerance = 1e-5, info = .meth)
    }
  })
})
