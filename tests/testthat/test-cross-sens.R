rxTest({
  # forward sensitivities of an lhs built the way nlmixr2est builds them:
  # D(lhs, p) + sum_j d(state_j)/dp * D(lhs, state_j)
  .crossSensModel <- function(txt, lhs, p) {
    s <- rxS(txt)
    st <- rxStateOde(s)
    .ex <- lapply(lhs, function(.l) {
      lapply(p, function(.p) {
        str2lang(paste0(
          "assign('rxCrossDtmp', with(s, D(",
          .l,
          ", ",
          .p,
          ")",
          paste0("+rx__sens_", st, "_BY_", .p, "__*D(", .l, ",", .rxSEres(st), ")", collapse = ""),
          "), envir=s)"
        ))
      })
    })
    .rxJacobian(s, c(st, p))
    .rxSens(s, p)
    .d <- character(0)
    for (.i in seq_along(lhs)) {
      for (.j in seq_along(p)) {
        .b <- eval(.ex[[.i]][[.j]])
        .d <- c(.d, paste0("d", lhs[.i], "_", p[.j], "=", rxFromSE(.b)))
      }
    }
    rxode2(paste(c(s$..ddt, s$..sens, s$..lhs, .d), collapse = "\n"))
  }
  .fd <- function(m, par, ev, p, col, row) {
    vapply(
      p,
      function(.p) {
        h <- 1e-5 * par[[.p]]
        a <- par
        b <- par
        a[.p] <- a[.p] + h
        b[.p] <- b[.p] - h
        (rxSolve(m, a, ev, atol = 1e-12, rtol = 1e-12)[[col]][row] -
          rxSolve(m, b, ev, atol = 1e-12, rtol = 1e-12)[[col]][row]) /
          (2 * h)
      },
      numeric(1)
    )
  }
  .txt <- "d/dt(depot) = -ka*depot; d/dt(center) = ka*depot - cl/v*center; cp = center/v; tc = crossTime(cp - 2, 1); rv = crossValue(cp - 2, -1)"
  .p <- c("ka", "cl", "v")
  .par <- c(ka = 1, cl = 1, v = 10)

  test_that("rxS() gives a crossing model frozen states and g on them", {
    s <- rxS(.txt)
    expect_true(all(c("rx_crossW1_depot", "rx_crossW1_center") %in% rxStateOde(s)))
    .tc <- s$tc
    expect_match(rxFromSE(.tc), "crossTime(-2+center/v,1,1,-2+rx_crossW1_center/v)", fixed = TRUE)
  })

  test_that("crossTime() sensitivities follow the implicit-function rule", {
    m <- .crossSensModel(.txt, c("tc", "rv"), .p)
    ev <- et(amt = 100) |> et(c(0.1, 1, 30))
    s <- as.data.frame(rxSolve(m, .par, ev, atol = 1e-12, rtol = 1e-12))
    # the crossing at 0.226 lies between the records at 0.1 and 1
    expect_equal(
      s$tc[2],
      uniroot(function(t) 100 / 10 / 0.9 * (exp(-0.1 * t) - exp(-t)) - 2, c(0, 1), tol = 1e-12)$root,
      tolerance = 1e-8
    )
    expect_true(is.na(s$dtc_ka[1]))
    expect_equal(
      unlist(s[3, paste0("dtc_", .p)], use.names = FALSE),
      unname(.fd(m, .par, ev, .p, "tc", 3)),
      tolerance = 1e-5
    )
    # crossValue(): d(g)/dp before the (falling) crossing, 0 after it
    expect_equal(
      unlist(s[2, paste0("drv_", .p)], use.names = FALSE),
      unname(.fd(m, .par, ev, .p, "rv", 2)),
      tolerance = 1e-5
    )
    expect_equal(unlist(s[3, paste0("drv_", .p)], use.names = FALSE), c(0, 0, 0))
  })

  test_that("a crossing that depends on an earlier one differentiates through it", {
    txt <- "d/dt(x) = k; a = crossTime(x - 1, 1); b = crossTime(x - a - 1, 1)"
    m <- .crossSensModel(txt, "b", "k")
    ev <- et(c(0, 5))
    s <- as.data.frame(rxSolve(m, c(k = 1), ev, atol = 1e-12, rtol = 1e-12))
    # a = 1/k, b = 1/k + ... : x = k t crosses a + 1 at t = (1/k + 1)/k
    expect_equal(s$b[2], 2, tolerance = 1e-6)
    expect_equal(s$db_k[2], unname(.fd(m, c(k = 1), ev, "k", "b", 2)), tolerance = 1e-5)
  })

  test_that("a chain of three crossings differentiates through each", {
    txt <- "d/dt(x) = k; a = crossTime(x - 1, 1); b = crossTime(x - a - 1, 1); c = crossTime(x - b - 1, 1)"
    m <- .crossSensModel(txt, "c", "k")
    ev <- et(c(0, 5))
    s <- as.data.frame(rxSolve(m, c(k = 1), ev, atol = 1e-12, rtol = 1e-12))
    expect_equal(s$c[2], 3, tolerance = 1e-6)
    expect_equal(s$dc_k[2], unname(.fd(m, c(k = 1), ev, "k", "c", 2)), tolerance = 1e-5)
  })

  test_that("a state with a reserved symengine name is frozen too", {
    s <- rxS("d/dt(E) = -k*E; E(0) = 10; tc = crossTime(E - 2, -1)")
    .tc <- s$tc
    expect_match(rxFromSE(.tc), "crossTime(-2+E,-1,1,-2+rx_crossW1_E)", fixed = TRUE)
  })

  test_that("a crossing at a dose has a fixed time", {
    txt <- "d/dt(center) = -cl/v*center; cp = center/v; tc = crossTime(cp - 5, 1)"
    m <- .crossSensModel(txt, "tc", c("cl", "v"))
    ev <- et(amt = 10) |> et(time = 4, amt = 100) |> et(c(1, 8))
    s <- as.data.frame(rxSolve(m, c(cl = 1, v = 10), ev))
    expect_equal(s$tc[s$time == 8], 4)
    expect_equal(c(s$dtc_cl[s$time == 8], s$dtc_v[s$time == 8]), c(0, 0))
  })

  test_that("a 1e30-scaled guard inside crossTime() does not hide the state it freezes", {
    # x - p crosses 0 at t = p (x < 4 there, so the guard is 0): d tc/dp = 1, also at t = 5
    txt <- "d/dt(x) = 1; x(0) = 0; tc = crossTime(x - p*(1 + (x*1e30 > 4e30)), 1)"
    m <- .crossSensModel(txt, "tc", "p")
    s <- as.data.frame(rxSolve(m, c(p = 1), et(c(0.5, 5)), atol = 1e-12, rtol = 1e-12))
    expect_equal(s$tc[s$time == 5], 1)
    expect_equal(s$dtc_p[s$time == 5], 1)
  })
})
