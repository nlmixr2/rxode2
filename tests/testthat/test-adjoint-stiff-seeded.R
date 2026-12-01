rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The seeded adjoint of the fixed-step stiff methods (ros4s, radauiia5s) is the
  # exact derivative of the discrete map they compute: it must equal Richardson
  # central differences of the SAME fixed-step solve (the expanded model's own
  # forward pass, steps held), contracted with the same covectors.
  .rel <- function(a, b) max(abs(a - b)) / max(abs(b))
  .cover <- function(n, ns, seed) {
    set.seed(seed)
    matrix(rnorm(n * ns), n, ns)
  }
  # the seeded gradient of one subject and the Richardson differences of the map
  .pair <- function(txt, params, ev, cs, method, hmin, seed = 7) {
    .x <- .rxAdjointExpand(txt, cs, stiff = .rxAdjointMethodStiff(method))
    .old <- .rxSetErrNeq(.x$ns)
    on.exit(.rxSetErrNeq(.old))
    .m <- rxode2(.x$text)
    .f <- function(p) {
      as.data.frame(rxSolve(.m, p, ev, method = method, hmin = hmin, returnType = "data.frame", addDosing = FALSE))
    }
    .d0 <- .f(params)
    .cov <- .cover(nrow(.d0), .x$ns, seed)
    .obj <- function(p) sum(.cov * as.matrix(.f(p)[, .x$st]))
    .fd <- vapply(cs, function(.p) {
      .D <- function(h) {
        .pu <- params
        .pd <- params
        .pu[.p] <- .pu[.p] + h
        .pd[.p] <- .pd[.p] - h
        (.obj(.pu) - .obj(.pd)) / (2 * h)
      }
      .h <- 5e-3 * max(abs(params[[.p]]), 1)
      (4 * .D(.h / 2) - .D(.h)) / 3
    }, numeric(1))
    .xs <- .rxAdjointExpand(txt, cs, stiff = .rxAdjointMethodStiff(method), slots = FALSE)
    .g <- .rxAdjointSeeded(rxode2(.xs$text), params, ev, .cov, .xs$np, method = method, hmin = hmin)
    expect_equal(.g$ok, 1L)
    list(got = as.vector(.g$grad), fd = .fd)
  }

  # 1-compartment oral, two doses
  .oral <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl - lv)*central"
  .pOral <- c(lka = log(1.2), lcl = log(3), lv = log(30))
  .evOral <- et(amt = 100, cmt = "depot") |>
    et(amt = 50, time = 6, cmt = "depot") |>
    et(c(0.5, 1, 2, 4, 6, 8, 12, 24))
  # stiff 2-state (k12 = 40, k21 = 20) with a modeled lag and bioavailability of the bolus
  .stiff <- paste(
    "d/dt(central) = -exp(lk12)*central + exp(lk21)*periph - exp(lke)*central",
    "d/dt(periph) = exp(lk12)*central - exp(lk21)*periph",
    "alag(central) = exp(llag)",
    "f(central) = 1/(1 + exp(-lf))",
    sep = "\n"
  )
  .pStiff <- c(lk12 = log(40), lk21 = log(20), lke = log(0.3), llag = log(0.33), lf = 0.4)
  .evStiff <- et(amt = 100, cmt = "central") |>
    et(amt = 60, time = 3, cmt = "central") |>
    et(c(0.2, 0.5, 1, 2, 3.5, 5, 8))
  # Michaelis-Menten elimination with a dose
  .mm <- "d/dt(central) = -exp(lvm)*central/(exp(lkm) + central)"
  .pMm <- c(lvm = log(8), lkm = log(20))
  .evMm <- et(amt = 100, cmt = "central") |>
    et(amt = 80, time = 7, cmt = "central") |>
    et(c(0.5, 1, 2, 4, 6, 9, 12))
  .cases <- list(
    oral = list(.oral, .pOral, .evOral, names(.pOral)),
    stiff = list(.stiff, .pStiff, .evStiff, names(.pStiff)),
    mm = list(.mm, .pMm, .evMm, names(.pMm))
  )

  # (ros4s steps adaptively as ros4: its frozen-step checks are in test-adjoint-adaptive-stiff.R)
  test_that("the seeded gradient of radauiia5s is the derivative of its own fixed-step map", {
    for (.n in names(.cases)) {
      .c <- .cases[[.n]]
      for (.m in c("radauiia5s")) {
        .r <- .pair(.c[[1]], .c[[2]], .c[[3]], .c[[4]], .m, hmin = 0.05)
        expect_lt(.rel(.r$got, .r$fd), 1e-7, label = paste(.n, .m))
      }
    }
  })

  test_that("a modeled lag moves the fixed steps: radauiia5s matches at every step size", {
    # the continuous f(x-) - f(x+) lag term is right only up to the discretization error
    # (it fell as h^p); the discrete step weights are exact at any h
    .c <- .cases$stiff
    for (.m in c("radauiia5s")) {
      for (.h in c(0.1, 0.05, 0.0125)) {
        .r <- .pair(.c[[1]], .c[[2]], .c[[3]], .c[[4]], .m, hmin = .h)
        expect_lt(.rel(.r$got, .r$fd), 1e-7, label = paste(.m, "h =", .h))
      }
    }
  })

  test_that("1 and 4 threads give identical seeded gradients", {
    .ns <- 6L
    .x <- .rxAdjointExpand(.stiff, names(.pStiff), stiff = TRUE, slots = FALSE)
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 60, time = 3, cmt = "central") |>
      et(c(0.2, 0.5, 1, 2, 3.5, 5, 8)) |>
      et(id = seq_len(.ns))
    set.seed(11)
    .par <- data.frame(
      lk12 = log(40) + rnorm(.ns, 0, 0.1), lk21 = log(20) + rnorm(.ns, 0, 0.1),
      lke = log(0.3) + rnorm(.ns, 0, 0.1), llag = log(0.33) + rnorm(.ns, 0, 0.02),
      lf = 0.4 + rnorm(.ns, 0, 0.1)
    )
    .cov <- lapply(seq_len(.ns), function(i) .cover(7L, 2L, 100L + i))
    for (.m in c("ros4s", "radauiia5s")) {
      .g1 <- .rxAdjointSeeded(rxode2(.x$text), .par, .ev, .cov, .x$np, method = .m, hmin = 0.05, cores = 1L)
      .g4 <- .rxAdjointSeeded(rxode2(.x$text), .par, .ev, .cov, .x$np, method = .m, hmin = 0.05, cores = 4L)
      expect_equal(.g1$ok, rep(1L, .ns))
      expect_identical(.g4, .g1)
    }
  })
})
