rxTest({
  .base <- "
  ka <- exp(tka + etaKa); cl <- exp(tcl + etaCl); v <- exp(tv)
  d/dt(depot) <- -ka*depot
  d/dt(center) <- ka*depot - cl/v*center/(1 + center/200)
  cp <- center/v\n"
  .pp <- c(
    tka = 0.4,
    tcl = -2,
    tv = 2,
    tf = 0.3,
    talag = -1,
    tdr = 0.2,
    trt = 3,
    etaKa = 0.05,
    etaCl = 0.05,
    etaX = 0.05
  )
  .obs <- seq(0.7, 30, length.out = 14)
  .ev <- function(rate) et(amt = 100, cmt = "depot", rate = rate) |> et(.obs)
  .multi <- et(amt = 100, cmt = "depot") |>
    et(amt = 30, cmt = "center", time = 5, evid = 5) |>
    et(amt = 0.5, cmt = "center", time = 9, evid = 6) |>
    et(amt = 50, cmt = "depot", time = 12) |>
    et(cmt = "-center", time = 20, evid = 2) |>
    et(.obs)
  .build <- function(m, e, e2, e3, sym) {
    withr::with_options(
      list(rxode2.sensSymmetric = sym, rxode2.sensPrune = FALSE),
      rxode2(m, calcSens = e, calcSens2 = e2, calcSens3 = e3)
    )
  }
  .solve <- function(m, d, p = .pp, tol = 1e-12) {
    rxSolve(m, p, d, atol = tol, rtol = tol, returnType = "data.frame")
  }
  .sens <- function(x, n) grep(paste0("^rx__sens_.*", strrep("_BY_.*", n)), x, value = TRUE)
  ## every sensitivity the symmetric build keeps equals the full grid's
  .expectSymFull <- function(m, d, e, e2, nState, p = .pp, tol = 1e-12, tolerance = 1e-8) {
    .full <- .build(m, e, e2, e2, FALSE)
    .sym <- .build(m, e, e2, e2, TRUE)
    expect_equal(c(length(rxModelVars(.full)$state), length(rxModelVars(.sym)$state)), nState)
    .a <- .solve(.full, d, p, tol = tol)
    .b <- .solve(.sym, d, p, tol = tol)
    for (.n in .sens(names(.b), 1)) {
      expect_equal(.b[[.n]], .a[[.n]], tolerance = tolerance, info = .n)
    }
    list(sym = .sym, sol = .b)
  }
  .e <- c("etaKa", "etaCl", "etaX")
  .cases <- list(
    list("f(depot) <- 1/(1+exp(-(tf+etaX)))\nf(center) <- exp(etaX)", .multi),
    list("alag(depot) <- exp(talag+etaX)", .multi),
    list("f(depot) <- exp(etaX*etaCl)\nalag(depot) <- exp(talag+etaX+etaKa)\ndur(depot) <- exp(tdr+etaX)", .ev(-2)),
    list("rate(depot) <- exp(trt+etaX)", .ev(-1))
  )

  test_that("symmetric third order dose jumps equal the full grid and finite differences", {
    skip_if_not_installed("symengine")
    for (.c in .cases) {
      .m <- paste0(.base, .c[[1]], "\n")
      .r <- .expectSymFull(.m, .c[[2]], .e, .e, c(80L, 40L))
      ## central difference of the second order in the last parameter
      .h <- 1e-4
      .p1 <- .p2 <- .pp
      .p1["etaX"] <- .p1["etaX"] + .h
      .p2["etaX"] <- .p2["etaX"] - .h
      .u <- .solve(.r$sym, .c[[2]], .p1)
      .w <- .solve(.r$sym, .c[[2]], .p2)
      .s3 <- .sens(names(.r$sol), 3)
      .s3 <- .s3[endsWith(.s3, "_BY_etaX__")]
      expect_length(.s3, 12L)
      for (.n in .s3) {
        .k <- sub("_BY_etaX__$", "__", .n)
        .fd <- (.u[[.k]] - .w[[.k]]) / (2 * .h)
        expect_lt(max(abs(.r$sol[[.n]] - .fd)) / max(abs(.fd), 1e-3), 1e-4)
      }
    }
  })

  test_that("subset symmetric third order dose jumps equal the full grid", {
    skip_if_not_installed("symengine")
    .m <- paste0(.base, .cases[[3]][[1]], "\n")
    ## the dose parameter outside and inside calcSens2
    .expectSymFull(.m, .ev(-2), .e, c("etaKa", "etaCl"), c(44L, 32L))
    .expectSymFull(.m, .ev(-2), .e, c("etaCl", "etaX"), c(44L, 32L))
  })

  test_that("symmetric third order reads a state-dependent f() through the kept mirrors", {
    skip_if_not_installed("symengine")
    .m <- paste0(.base, "f(depot) <- exp(etaX)/(1+center/100+depot/300)\n")
    .expectSymFull(.m, .multi, c("etaX", "etaKa", "etaCl"), c("etaCl", "etaX"), c(44L, 32L))
  })

  test_that("symmetric third order steady-state and mtime() models equal the full grid", {
    skip_if_not_installed("symengine")
    .m <- paste0(.base, "f(depot) <- 1/(1+exp(-(tf+etaX)))\n")
    .d <- et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs)
    ## fast elimination, so the steady state converges
    .p <- .pp
    .p["tcl"] <- 1
    .expectSymFull(.m, .d, .e, .e, c(80L, 40L), p = .p, tol = 1e-8, tolerance = 1e-5)
    .m <- sub("-ka*depot\n", "-ka*depot*(1 + (t >= tsw))\n", .m, fixed = TRUE)
    .expectSymFull(paste0("mtime(tsw) <- 4\n", .m), .ev(0), .e, .e, c(80L, 40L))
  })

  test_that("second and third order dose jumps of an ODE and linCmt() model solve on either layout", {
    skip_if_not_installed("symengine")
    .m <- "ka <- exp(tka + etaKa); cl <- exp(tcl + etaCl); v <- exp(tv)
    d/dt(gut) <- -ka*gut
    d/dt(cen) <- ka*gut - cl/v*cen/(1 + cen/200)
    f(gut) <- exp(etaX)
    alag(gut) <- exp(talag + etaX)
    cp <- cen/v + linCmt(cl, v)"
    .d <- et(amt = 100, cmt = "gut") |>
      et(amt = 0.5, cmt = "cen", time = 9, evid = 6) |>
      et(amt = 50, cmt = "gut", time = 12) |>
      et(.obs)
    ## the same ODE part without linCmt()
    .ode <- .solve(.build(sub(" + linCmt(cl, v)", "", .m, fixed = TRUE), .e, .e, .e, FALSE), .d)
    for (.s3 in list(NULL, .e)) {
      for (.sym in c(FALSE, TRUE)) {
        .b <- .solve(.build(.m, .e, .e, .s3, .sym), .d)
        .n <- grep("^rx__sens_(gut|cen)_BY_", names(.b), value = TRUE)
        expect_length(.n, 2L * (3L + if (.sym) 6L + 10L * !is.null(.s3) else 9L + 27L * !is.null(.s3)))
        for (.i in .n) {
          expect_equal(.b[[.i]], .ode[[.i]], tolerance = 1e-8, info = .i)
        }
      }
    }
    ## a modeled f() on a linCmt() compartment turns the analytic jumps off: still refused
    .m <- sub("f(gut) <- exp(etaX)", "f(gut) <- exp(etaX)\nf(central) <- exp(etaX)", .m, fixed = TRUE)
    for (.sym in c(FALSE, TRUE)) {
      expect_error(.solve(.build(.m, .e, .e, NULL, .sym), .d), "second-order sensitivity layout")
    }
  })

  test_that(".rxEventSensSymLayout() needs whole strided third-order slots", {
    .st <- c("x", "y")
    .m2 <- data.frame(
      state = .st,
      p = rep(c("a", "a", "b"), each = 2),
      q = rep(c("a", "b", "b"), each = 2),
      sensCmt = 7:12
    )
    .m3 <- data.frame(state = .st, p = "a", q = "a", r = rep(c("a", "b"), each = 2), sensCmt = 13:16)
    .lay <- function(m3) .rxEventSensSymLayout(list(map2 = .m2, map3 = m3), .st, c("a", "b"))
    expect_equal(.lay(.m3), c(3L, 0L, 1L, -1L, 2L))
    expect_null(.lay(.m3[-4, ]))
    .m3$sensCmt <- c(13L, 16L, 15L, 14L)
    expect_null(.lay(.m3))
  })
})
