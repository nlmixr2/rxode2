rxTest({
  # A lagged record into a switched-off compartment starts its right-hand side
  # at the lagged time, while drug flows in from the depot
  .ode <- "ka <- exp(tka); d/dt(depot) <- -ka*depot
    d/dt(cent) <- ka*depot - 0.2*cent - 0.01*cent^2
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
  .cases <- list(
    bolus = .ev(amt = 60),
    rate = .ev(amt = 60, rate = 20),
    dur = .ev(amt = 60, dur = 2.5),
    replace = .ev(amt = 6, evid = 5),
    multiply = .ev(amt = 1.7, evid = 6),
    ss2 = .ev(amt = 60, ss = 2, ii = 8)
  )

  .j <- rxode2(.ode, calcSens = .pn, calcSens2 = .pn, eventSens = "jump")
  .m <- rxode2(.ode)

  for (.meth in c("liblsoda", "dop853")) {
    for (.n in names(.cases)) {
      test_that(paste("lag sensitivities when a record switches a compartment on:", .n, .meth), {
        .solve <- function(mod, q) {
          .s <- rxSolve(
            mod,
            q,
            .cases[[.n]],
            method = .meth,
            atol = 1e-12,
            rtol = 1e-12,
            ssAtol = 1e-13,
            ssRtol = 1e-13,
            maxsteps = 100000
          )
          .s <- as.data.frame(.s)
          .s[.s$time %in% .tb, ]
        }
        .fd <- function(mod, k, col) {
          .h <- 1e-3
          .w <- function(d) {
            .q <- .p
            .q[k] <- .q[k] + d
            .solve(mod, .q)[[col]]
          }
          (-.w(2 * .h) + 8 * .w(.h) - 8 * .w(-.h) + .w(-2 * .h)) / (12 * .h)
        }
        .s <- .solve(.j, .p)
        for (.a in .pn) {
          .col <- paste0("rx__sens_cent_BY_", .a, "__")
          expect_equal(.s[[.col]], .fd(.m, .a, "cent"), tolerance = 1e-6)
          for (.b in .pn) {
            .col2 <- paste0("rx__sens_cent_BY_", .a, "_BY_", .b, "__")
            expect_equal(.s[[.col2]], .fd(.j, .b, .col), tolerance = 1e-5)
          }
        }
      })
    }
  }
})
