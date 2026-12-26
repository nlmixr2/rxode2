rxTest({
  # A lagged record into a switched-off compartment switches its right-hand side
  # on at the lagged time, at the state the compartment has: drug flows in from
  # the depot, and the periphery starts to see the central compartment
  .ode <- "ka <- exp(tka); d/dt(depot) <- -ka*depot
    d/dt(cent) <- ka*depot - 0.5*cent - 0.02*cent^2 + 0.3*periph
    d/dt(periph) <- 0.5*cent - 0.3*periph
    alag(cent) <- exp(tlag); f(cent) <- exp(tf)"
  .pn <- c("tka", "tlag", "tf")
  .p <- c(tka = 0.2, tlag = -0.7, tf = -0.1)
  .tb <- c(2.4, 4.7, 6.3, 9.1)
  .ev <- function(...) {
    et(amt = 100, cmt = "depot") |>
      et(amt = 0, time = 0.5, cmt = "-cent", evid = 2) |>
      et(time = 3, cmt = "cent", ...) |>
      et(.tb)
  }

  .solve <- function(mod, q, ev, ...) {
    .s <- as.data.frame(rxSolve(
      mod,
      q,
      ev,
      ...,
      atol = 1e-12,
      rtol = 1e-12,
      ssAtol = 1e-13,
      ssRtol = 1e-13,
      maxsteps = 100000
    ))
    .s[.s$time %in% .tb, ]
  }

  # every order against central differences of the order below it
  .check <- function(j, m, p, ev, ..., states = c("cent", "periph"), orders = 3) {
    .h <- 1e-3
    .near <- lapply(setNames(names(p), names(p)), function(k) {
      lapply(c(-2, -1, 1, 2), function(i) {
        .q <- p
        .q[k] <- .q[k] + i * .h
        list(j = .solve(j, .q, ev, ...), m = .solve(m, .q, ev, ...))
      })
    })
    .fd <- function(k, col, w) {
      .v <- lapply(.near[[k]], function(x) x[[w]][[col]])
      (.v[[1]] - 8 * .v[[2]] + 8 * .v[[3]] - .v[[4]]) / (12 * .h)
    }
    .s <- .solve(j, p, ev, ...)
    .s0 <- .solve(m, p, ev, ...)
    .walk <- function(col, of, w, order) {
      if (order > orders || is.null(.s[[col]])) {
        return(invisible())
      }
      if (order > 0) {
        expect_equal(.s[[col]], .fd(of$k, of$col, w), tolerance = 10^(order - 7), info = col)
      }
      for (.k in names(p)) {
        .next <- if (order == 0) {
          paste0("rx__sens_", col, "_BY_", .k, "__")
        } else {
          sub("__$", paste0("_BY_", .k, "__"), col)
        }
        .walk(.next, list(k = .k, col = col), if (order == 0) "m" else "j", order + 1)
      }
    }
    for (.y in states) {
      expect_equal(.s[[.y]], .s0[[.y]], tolerance = 1e-9)
      .walk(.y, NULL, NULL, 0)
    }
  }

  .j <- rxode2(.ode, calcSens = .pn, calcSens2 = .pn, calcSens3 = .pn, eventSens = "jump")
  .m <- rxode2(.ode)
  .cases <- list(
    bolus = .ev(amt = 60),
    rate = .ev(amt = 60, rate = 20),
    dur = .ev(amt = 60, dur = 2.5),
    replace = .ev(amt = 6, evid = 5),
    multiply = .ev(amt = 1.7, evid = 6),
    phantom = .ev(amt = 60, evid = 7)
  )

  for (.meth in c("liblsoda", "dop853")) {
    for (.n in names(.cases)) {
      test_that(paste("sensitivities when a lagged record switches a compartment on:", .n, .meth), {
        .check(.j, .m, .p, .cases[[.n]], method = .meth)
        # off, the compartment keeps a nonzero initial value nobody reads
        .check(.j, .m, .p, .cases[[.n]], method = .meth, inits = c(cent = 10))
      })
    }
  }

  test_that("a right-hand side that is zero at the switch still has higher-order jumps", {
    .o <- "d/dt(cent) <- th - 0.3*cent; alag(cent) <- exp(tlag)"
    .q <- c(th = 0, tlag = -0.7)
    .n <- names(.q)
    .j0 <- rxode2(.o, calcSens = .n, calcSens2 = .n, calcSens3 = .n, eventSens = "jump")
    .m0 <- rxode2(.o)
    .e0 <- function(...) {
      et(amt = 1, cmt = "cent") |>
        et(amt = 0, time = 0.5, cmt = "-cent", evid = 2) |>
        et(time = 3, cmt = "cent", ...) |>
        et(.tb)
    }
    .check(.j0, .m0, .q, .e0(amt = 5), states = "cent")
    .check(.j0, .m0, .q, .e0(amt = 5, rate = 2), states = "cent")
  })

  test_that("an ss = 2 record switches the compartment on where the record is", {
    .e <- .ev(amt = 60, ss = 2, ii = 8)
    .ini <- c(cent = 10)
    # at its data time
    .check(.j, .m, .p, .e, ssAtDoseTime = TRUE, inits = .ini)
    # at the lagged time (an ss = 2 record has no third-order lag term there)
    .check(.j, .m, .p, .e, ssAtDoseTime = FALSE, orders = 2)
    .check(.j, .m, .p, .e, ssAtDoseTime = FALSE, inits = .ini, orders = 2)
  })

  test_that("a state-dependent rate() reads the compartment as off, with or without sensitivities", {
    .o <- sub("f(cent) <- exp(tf)", "rate(cent) <- 20*(1 + 0.1*cent)", .ode, fixed = TRUE)
    .js <- rxode2(.o, calcSens = c("tka", "tlag"), eventSens = "jump")
    # just after the start (3 + exp(-0.7)), where only the rate read at it counts
    .e <- .ev(amt = 60, rate = -1) |> et(3.6)
    .cent <- function(mod) {
      .s <- rxSolve(mod, .p[1:2], .e, inits = c(cent = 10), atol = 1e-12, rtol = 1e-12)
      .s$cent[.s$time == 3.6]
    }
    expect_equal(.cent(.js), .cent(rxode2(.o)), tolerance = 1e-9)
  })

  test_that("a matExp() right-hand side does not switch, so it has no jump", {
    .lin <- function(lag) {
      paste0(
        "ka <- exp(tka); d/dt(depot) <- -ka*depot; d/dt(cent) <- ka*depot - 0.2*cent; alag(cent) <- ",
        lag,
        "; f(cent) <- exp(tf)"
      )
    }
    .m2 <- .lin("exp(tlag)")
    .j2 <- rxode2(rxSensMatExp(.m2, calcSens = .pn, calcSens2 = .pn), eventSens = "jump")
    # third order needs an alag() without parameters
    .m3 <- .lin("0.5")
    .pn3 <- c("tka", "tf")
    .j3 <- rxode2(rxSensMatExp(.m3, calcSens = .pn3, calcSens2 = .pn3, calcSens3 = .pn3), eventSens = "jump")
    for (.n in c("bolus", "rate", "multiply")) {
      .check(.j2, rxode2(.m2, indLin = TRUE), .p, .cases[[.n]], method = "indLin", states = "cent")
    }
    .check(.j3, rxode2(.m3, indLin = TRUE), .p[.pn3], .cases$bolus, method = "indLin", states = "cent")
  })
})
