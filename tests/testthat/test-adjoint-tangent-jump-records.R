# The jumps of the eta tangents at the dosing records (helper-adjoint-tangent-jump.R): replace, multiply, compartment off, resets, zero derivatives and ties
rxTest({
  .t0 <- c("tcl", "tvm")
  .E <- c("eta.cl", "eta.F")
  .EL <- c(.E, "eta.lag")
  .FL <- c(.t0, "tF", "tlag", .EL)
  .m <- paste0(.tjOne, .tjF, .tjL)

  test_that("replace, multiply, compartment off, resets and EVID 7", {
    .b0 <- et(amt = 100, cmt = "cent")
    .i0 <- .b0 |> et(amt = 100, time = 2, cmt = "cent", rate = 20)
    .off <- function(e, t, c = "cent") et(e, amt = 0, time = t, cmt = paste0("-", c), evid = 2)
    .x <- list(
      replace = et(.i0, amt = 4, time = 4, cmt = "cent", evid = 5),
      multiply = et(.i0, amt = 0.3, time = 4, cmt = "cent", evid = 6),
      `replace, lagged dose under way` = et(.b0, amt = 50, time = 0.3, cmt = "cent", evid = 5),
      `multiply, lagged dose under way` = et(.b0, amt = 0.5, time = 0.3, cmt = "cent", evid = 6),
      off = .off(.i0, 4) |> et(amt = 60, time = 8, cmt = "cent"),
      `off, two lagged doses at one time` = .off(.b0, 2) |>
        et(amt = 60, time = 3, cmt = "cent") |>
        et(amt = 20, time = 3, cmt = "cent"),
      reset = et(.i0, time = 3.5, evid = 3) |> et(amt = 60, time = 5, cmt = "cent"),
      `reset and dose` = et(.i0, amt = 60, time = 5, cmt = "cent", evid = 4),
      `wiped stop, then an infusion` = et(amt = 100, cmt = "cent", rate = 20) |>
        et(time = 3, evid = 3) |>
        et(amt = 50, time = 3, cmt = "cent", rate = 20),
      `evid 7` = et(.b0, amt = 50, time = 3, cmt = "cent", evid = 7)
    )
    for (.n in names(.x)) {
      .tjExpect(.n, .m, .EL, .FL, .tjEv(.x[[.n]]))
    }
    # a lagged dose that switches its compartment on while drug flows in
    .tjExpect(
      "off with inflow",
      paste0(.tjOral, .tjFd, .tjL),
      .EL,
      c("tka", .FL),
      .tjEv(.off(et(amt = 100, cmt = "depot"), 0.5) |> et(amt = 60, time = 3, cmt = "cent"))
    )
  })

  test_that("an eta whose derivatives are all zero at the current parameters is seen", {
    .p <- c(.tjP, th = 0)
    .p[c("eta.F", "eta.lag")] <- 0
    .f <- paste0(.tjOne, "\nf(cent) <- exp(tF + th * eta.F)")
    .l <- paste0(.tjOne, "\nalag(cent) <- 0.5 + th * eta.lag")
    .cs <- c(.t0, "tF", "th", .E)
    .bol <- .tjEv(et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent"))
    .ss <- .tjEv(et(amt = 100, cmt = "cent", ii = 12, ss = 1))
    .tjExpect("f()", .f, .E, .cs, .bol, p = .p, fd = TRUE)
    # d2 alag / dth deta is 1 while both first derivatives are 0
    .csL <- c(.t0, "th", "eta.cl", "eta.lag")
    # (against differences: the forward second-order sensitivities to alag() are 0 there)
    .r <- .tjBoth(.l, c("eta.cl", "eta.lag"), .csL, .bol, p = .p, fd = TRUE, fwd2 = FALSE)
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
    .inf <- .tjEv(et(amt = 100, cmt = "cent", rate = 40) |> et(amt = 60, time = 5, cmt = "cent", rate = 35))
    .tjExpect("alag() of an infusion", .l, c("eta.cl", "eta.lag"), .csL, .inf, p = .p, fd = TRUE)
    # a steady state too
    for (.th in c(0, 0.3)) {
      .p["th"] <- .th
      .r <- .tjBoth(.f, .E, .cs, .ss, p = .p, fd = TRUE, fwd2 = FALSE)
      expect_equal(as.integer(.r$ok), 1L)
      expect_lt(.tjErr(.r$grad, .r$fd), 1e-6)
    }
    .tjExpect(
      "steady state, no eta in f()",
      paste0(.tjOne, "\nf(cent) <- exp(tF)"),
      "eta.cl",
      c(.t0, "tF", "eta.cl"),
      .ss
    )
  })

  test_that("a lagged record that switches on a compartment with inflow", {
    .ev <- function(...) {
      et(amt = 100, cmt = "depot") |>
        et(amt = 80, cmt = "cent") |>
        et(amt = 0, time = 0.5, cmt = "-cent", evid = 2) |>
        et(time = 3, cmt = "cent", ...) |>
        .tjEv()
    }
    .b <- paste0(.tjOral, .tjL)
    .cs <- c("tka", .t0, "tlag", "eta.lag")
    .L <- list(
      infusion = .ev(amt = 60, rate = 20),
      bolus = .ev(amt = 60),
      replace = .ev(amt = 60, evid = 5),
      multiply = .ev(amt = 1.3, evid = 6),
      `evid 7` = .ev(amt = 60, evid = 7)
    )
    for (.n in names(.L)) {
      .tjExpect(.n, .b, "eta.lag", .cs, .L[[.n]])
    }
  })

  test_that("ties: stops, doses and resets at one time and at the first and last observation", {
    .p <- .tjP
    .p[c("tF", "eta.F")] <- 0 # (an infusion of 100 at rate 25 stops at 4)
    .t <- c(0.5, 1.2, 4)
    .s <- et(amt = 100, cmt = "cent", rate = 25)
    .x <- list(
      stop = .s,
      `two stops` = et(.s, amt = 60, time = 2, cmt = "cent", rate = 30),
      `stop and replace` = et(.s, amt = 30, time = 4, cmt = "cent", evid = 5),
      `stop and bolus` = et(.s, amt = 30, time = 4, cmt = "cent"),
      `stop and reset` = et(.s, time = 4, evid = 3),
      `stop and start` = et(.s, amt = 50, time = 4, cmt = "cent", rate = 25),
      `cancelled stop` = et(.s, time = 2, evid = 3) |> et(amt = 10, time = 2.5, cmt = "cent"),
      `bolus at the last observation` = et(amt = 100, cmt = "cent") |> et(amt = 40, time = 4, cmt = "cent")
    )
    .f <- paste0(.tjOne, .tjF)
    .cs <- c(.t0, "tF", .E)
    for (.n in names(.x)) {
      .tjExpect(.n, .f, .E, .cs, et(.x[[.n]], .t), tobs = .t, p = .p)
    }
    .tjExpect("stop between observations' records", .f, .E, .cs, et(.s, c(0, .t, 6)), tobs = c(0, .t, 6), p = .p)
    .tjExpect(
      "two starts and a bolus at one time",
      .m,
      .EL,
      .FL,
      .tjEv(
        et(amt = 100, cmt = "cent", rate = 40) |>
          et(amt = 50, time = 0, cmt = "cent", dur = 3) |>
          et(amt = 20, time = 0, cmt = "cent")
      )
    )
    .tjExpect(
      "start and multiply at one time",
      .m,
      .EL,
      .FL,
      .tjEv(
        et(amt = 60, cmt = "cent") |>
          et(amt = 100, time = 5, cmt = "cent", rate = 40) |>
          et(amt = 0.5, time = 5, cmt = "cent", evid = 6)
      )
    )
  })

  test_that("states that keep their total from before a lagged classic steady state, whose lag has an eta", {
    .x <- paste(
      "ka <- exp(tka)\n cl <- exp(tcl+eta)\n d/dt(depot) <- -ka*depot\n d/dt(cent) <- ka*depot - cl*cent",
      "d/dt(a) <- -exp(eta)*a + 0.3*b\n d/dt(b) <- exp(eta)*a - 0.3*b",
      "a(0) <- exp(1+tka+0.5*eta)\n b(0) <- 2*exp(-0.3*eta)\n",
      sep = "\n"
    )
    .s <- paste(
      "d/dt(rx_as_depot_eta) <- -ka*rx_as_depot_eta",
      "d/dt(rx_as_cent_eta) <- ka*rx_as_depot_eta - cl*rx_as_cent_eta - cl*cent",
      "d/dt(rx_as_a_eta) <- -exp(eta)*rx_as_a_eta - exp(eta)*a + 0.3*rx_as_b_eta",
      "d/dt(rx_as_b_eta) <- exp(eta)*rx_as_a_eta + exp(eta)*a - 0.3*rx_as_b_eta",
      "rx_as_a_eta(0) <- 0.5*exp(1+tka+0.5*eta)\n rx_as_b_eta(0) <- -0.6*exp(-0.3*eta)\n",
      sep = "\n"
    )
    .lag <- "alag(depot) <- exp(tl+eta)"
    .m <- rxode2(paste0(.x, .lag), calcSens = "eta")
    .z <- c("depot", "cent", "a", "b")
    .z <- c(.z, paste0("rx__sens_", .z, "_BY_eta__"))
    .p <- c(tka = 0.2, tcl = -1.5, tl = -0.7, eta = 0.2)
    .o <- c(1, 2, 4, 6, 9)
    .e <- data.frame(id = 1, time = c(0, 3, .o), evid = c(1, 110, rep(0, 5)), amt = c(100, 60, rep(0, 5)))
    .e$ii <- ifelse(.e$evid == 110, 6, 0)
    .e$cmt <- ifelse(.e$evid > 0, "depot", "cent")
    .e <- .e[order(.e$time, .e$evid == 0), ]
    .w <- matrix(cos(seq_len(40)), 5)
    .tol <- c("atol", "rtol", "atolSens", "rtolSens", "ssAtol", "ssRtol", "ssAtolSens", "ssRtolSens")
    .tol <- stats::setNames(as.list(rep(1e-13, 8)), .tol)
    .y <- function(p) {
      .r <- do.call(rxSolve, c(list(.m, .e, params = p, method = "liblsoda", maxSS = 50000L), .tol))
      sum(.w * as.matrix(as.data.frame(.r)[, .z]))
    }
    .f <- .adjFdOf(.y, .p)
    for (.me in c("liblsodaadj", "dop853s", "ros4s")) {
      .g <- rxSolveAdjointSeeded(
        paste0(.x, .s, .lag),
        .e,
        .p,
        names(.p),
        list(list(.w)),
        method = .me,
        atol = 1e-11,
        rtol = 1e-11,
        maxSS = 50000L
      )$grad[[1]][1, ]
      expect_equal(unname(.g), unname(.f), tolerance = 1e-7)
    }
  })
})
