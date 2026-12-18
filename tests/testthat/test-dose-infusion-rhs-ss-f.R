rxTest({
  # A lagged steady-state infusion's pushed starts read the record's own amount,
  # not their f()-scaled rate or duration (#2620)
  .modF <- function(extra = "") {
    rxode2(paste0(
      "f(depot) <- fd\nalag(depot) <- lag\n",
      extra,
      "
      d/dt(depot) <- -0.5 * depot
      d/dt(cdd) <- dose0()
      dd <- dose0()
      "
    ))
  }
  .chk <- function(m, e, pars, h, lbl, amt) {
    s <- suppressWarnings(rxSolve(m, e, pars, atol = 1e-12, rtol = 1e-12, maxSS = 200, minSS = 100))
    n <- nrow(s)
    rd <- diff(s$cdd) / h
    expect_equal(rd, s$dd[-n], tolerance = 1e-6, label = lbl)
    expect_equal(rd[n - 1], amt, tolerance = 1e-6, label = lbl)
  }

  test_that("a lagged steady-state infusion with f() reads its unscaled amount (#2620)", {
    h <- 0.05
    ms <- list(
      par = .modF(),
      rate = .modF("rate(depot) <- 30\n"),
      dur = .modF("dur(depot) <- 2\n")
    )
    .cases <- list(
      list(lbl = "duration", m = "par", args = list(dur = 2)),
      list(lbl = "rate", m = "par", args = list(rate = 30)),
      list(lbl = "duration over ii", m = "par", args = list(dur = 20)),
      list(lbl = "rate over ii", m = "par", args = list(rate = 2)),
      list(lbl = "modeled rate", m = "rate", args = list(rate = -1)),
      list(lbl = "modeled duration", m = "dur", args = list(rate = -2))
    )
    for (ss in 1:2) {
      for (.c in .cases) {
        .lbl <- paste(.c$lbl, "ss", ss)
        e <- do.call(et, c(list(amt = 60, cmt = "depot", ss = ss, ii = 12, time = 0), .c$args)) |>
          et(seq(1, 15, by = h))
        .chk(ms[[.c$m]], e, c(fd = 0.5, lag = 1), h, .lbl, 60)
      }
    }
  })

  test_that("every lag position of a steady-state infusion with f() reads its amount (#2620)", {
    h <- 0.05
    m <- .modF()
    # lag ending at ii, inside the infusion, a multiple of ii, after a long infusion's stop
    for (.c in list(c(10, 2), c(11, 2), c(12, 2), c(6, 20))) {
      e <- et(amt = 60, dur = .c[2], ss = 1, ii = 12, cmt = "depot", time = 0) |>
        et(seq(0.5, 30, by = h))
      .chk(m, e, c(fd = 0.5, lag = .c[1]), h, paste("lag", .c[1], "dur", .c[2]), 60)
    }
  })

  test_that("an ss = 2 regimen after a kept one reads each amount (#2620)", {
    h <- 0.05
    m <- .modF()
    for (.a in list(list(dur = 2), list(rate = 30))) {
      e <- do.call(et, c(list(amt = 60, ss = 1, ii = 12, time = 0, cmt = "depot"), .a)) |>
        (\(x) do.call(et, c(list(x, amt = 90, ss = 2, ii = 12, time = 24, cmt = "depot"), .a)))() |>
        et(seq(1, 40, by = h))
      s <- suppressWarnings(rxSolve(m, e, c(fd = 0.5, lag = 1), atol = 1e-12, rtol = 1e-12))
      n <- nrow(s)
      rd <- diff(s$cdd) / h
      # the ss = 2 solve at time 24 also moves the integrated cdd
      .k <- abs(s$time[-1] - 24) > 1e-8
      expect_equal(rd[.k], s$dd[-n][.k], tolerance = 1e-6, label = names(.a))
      expect_equal(rd[n - 1], 90, tolerance = 1e-6, label = names(.a))
    }
  })

  test_that("pushed steady-state starts read their amount with every solver (#2620)", {
    h <- 0.05
    m <- .modF()
    e <- et(amt = 60, dur = 2, ss = 1, ii = 12, cmt = "depot", time = 0) |> et(seq(1, 10, by = h))
    for (.meth in c("liblsoda", "lsoda", "dop853", "dop5", "rk4", "bs", "cvode", "ros4")) {
      s <- suppressWarnings(rxSolve(m, e, c(fd = 0.5, lag = 1), method = .meth, atol = 1e-10, rtol = 1e-10))
      n <- nrow(s)
      rd <- diff(s$cdd) / h
      expect_equal(rd, s$dd[-n], tolerance = 1e-4, label = .meth)
      expect_equal(rd[n - 1], 60, tolerance = 1e-4, label = .meth)
    }
  })

  test_that("lagged steady-state infusions into two compartments read their own amounts (#2620)", {
    h <- 0.05
    m <- rxode2("
      f(depot) <- 0.5
      alag(depot) <- 1
      f(central) <- 0.25
      alag(central) <- 2
      d/dt(depot) <- -0.5 * depot
      d/dt(central) <- 0.5 * depot - 0.1 * central
      d/dt(cdd) <- podo0(depot)
      d/dt(cdc) <- podo0(central)
      dd <- podo0(depot)
      dc <- podo0(central)
    ")
    e <- et(amt = 60, dur = 2, ss = 1, ii = 12, cmt = "depot", time = 0) |>
      et(amt = 90, rate = 30, ss = 2, ii = 12, cmt = "central", time = 0) |>
      et(seq(2.5, 10, by = h))
    s <- suppressWarnings(rxSolve(m, e, atol = 1e-12, rtol = 1e-12))
    n <- nrow(s)
    expect_equal(diff(s$cdd) / h, s$dd[-n], tolerance = 1e-6)
    expect_equal(diff(s$cdc) / h, s$dc[-n], tolerance = 1e-6)
    expect_equal(s$dd[n], 60)
    expect_equal(s$dc[n], 90)
  })

  test_that("pushed steady-state starts read each subject's own amount (#2620)", {
    h <- 0.05
    m <- .modF()
    e <- rbind(
      data.frame(id = 1, time = 0, amt = 60, dur = 2, ss = 1, ii = 12, evid = 1, cmt = "depot"),
      data.frame(id = 1, time = seq(1, 10, by = h), amt = 0, dur = 0, ss = 0, ii = 0, evid = 0, cmt = "depot"),
      data.frame(id = 2, time = 0, amt = 90, dur = 2, ss = 1, ii = 12, evid = 1, cmt = "depot"),
      data.frame(id = 2, time = seq(1, 10, by = h), amt = 0, dur = 0, ss = 0, ii = 0, evid = 0, cmt = "depot")
    )
    s <- suppressWarnings(rxSolve(m, e, c(fd = 0.5, lag = 1), atol = 1e-12, rtol = 1e-12, cores = 2))
    for (.id in 1:2) {
      .s <- s[s$id == .id, ]
      n <- nrow(.s)
      rd <- diff(.s$cdd) / h
      expect_equal(rd, .s$dd[-n], tolerance = 1e-6)
      expect_equal(rd[n - 1], c(60, 90)[.id], tolerance = 1e-6)
    }
  })
})
