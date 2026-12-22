rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A steady-state infusion whose rate() or dur() is modeled and that lasts as
  # long as ii or longer: the infusions of the earlier periods are still running
  # at the dose, so its period has (n + 1) infusions running, then n, each with
  # its dR/dp forcing, and the oldest one's stop moves with the parameters.  The
  # earlier infusions also run into the window and end by the stops the
  # steady-state solve pushed.  An infusion exactly as long as ii (or a multiple
  # of it) is the edge where the oldest one ends at the dose (#2371).
  .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\n"
  .dur <- paste0(.base, "dur(depot) <- exp(ld)")
  .rate <- paste0(.base, "rate(depot) <- exp(lr)")
  .f <- "\nf(depot) <- expit(tf)"
  .p <- c(ka = 1.2, k = 0.2)
  .cases <- list(
    dur15 = list(txt = .dur, p = c(.p, ld = log(15)), rate = -2),
    dur30 = list(txt = .dur, p = c(.p, ld = log(30)), rate = -2),
    durEqIi = list(txt = .dur, p = c(.p, ld = log(12)), rate = -2),
    dur2Ii = list(txt = .dur, p = c(.p, ld = log(24)), rate = -2),
    rate = list(txt = .rate, p = c(.p, lr = log(6)), rate = -1),
    rateEqIi = list(txt = .rate, p = c(.p, lr = log(100 / 12)), rate = -1),
    durF = list(txt = paste0(.dur, .f), p = c(.p, ld = log(15), tf = 0.4), rate = -2),
    rateF = list(txt = paste0(.rate, .f), p = c(.p, lr = log(4), tf = 0.4), rate = -1)
  )
  # observations avoid the stop times (kinks)
  .obs <- c(2.2, 5.3, 6.5, 7.4, 9.2, 12.3, 20.1, 27, 33, 40)
  .evs <- list(
    ss1 = function(r) {
      et(amt = 100, cmt = "depot", ss = 1, ii = 12, rate = r) |>
        et(c(0.5, 2.2, 5.3, 6.5, 9.2, 11.3, 13.1, 17, 20.1, 26, 33))
    },
    interior = function(r) {
      et(amt = 50, cmt = "depot", rate = r) |>
        et(amt = 100, cmt = "depot", time = 6, ss = 1, ii = 12, rate = r) |>
        et(.obs)
    },
    ss2 = function(r) {
      et(amt = 50, cmt = "depot", rate = r) |>
        et(amt = 100, cmt = "depot", time = 6, ss = 2, ii = 12, rate = r) |>
        et(.obs)
    }
  )
  .methods <- c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s", "liblsodaadj")
  for (.cn in names(.cases)) {
    test_that(paste("a modeled ss infusion as long as ii or longer:", .cn), {
      .cs <- .cases[[.cn]]
      # the equilibrium of an infusion lasting a multiple of ii: an adaptive step
      # grows past the transient a parameter change starts, hmax resolves it
      # (liblsodaadj reverses the forward's own steps, so it needs smaller ones)
      .mult <- .cn %in% c("durEqIi", "dur2Ii", "rateEqIi")
      # (the first infusion of the modeled rate as long as ii ends at the later dose: the reference has a kink there)
      .evn <- if (.cn == "rateEqIi") "ss1" else names(.evs)
      for (.en in .evn) {
        .e <- .evs[[.en]](.cs$rate)
        .ref <- .adjFd(.cs$txt, .e, .cs$p, maxsteps = 1e6)
        for (.m in .methods) {
          .ls <- .m == "liblsodaadj"
          .hmax <- if (!.mult || .m == "rk4s") {
            NULL
          } else if (.ls) {
            0.001
          } else {
            0.1
          }
          .a <- rxSolveAdjointRk4(
            .cs$txt,
            .e,
            params = .cs$p,
            calcSens = names(.cs$p),
            method = .m,
            atol = 1e-10,
            rtol = 1e-10,
            hmin = if (.m == "rk4s") 0.001 else 0,
            hmax = .hmax,
            ssAtol = 1e-13,
            ssRtol = 1e-13,
            maxSS = 50000
          )
          for (.n in names(.ref)) {
            expect_lt(
              max(abs(.a[[.n]] - .ref[[.n]])),
              if (.ls && .mult) 1e-5 else 1e-6,
              label = paste(.cn, .en, .m, .n)
            )
          }
        }
      }
    })
  }

  test_that("a regular modeled infusion at the time of a long ss one keeps its own window", {
    .cs <- .cases$dur15
    .e <- et(amt = 100, cmt = "depot", time = 6, ss = 1, ii = 12, rate = -2) |>
      et(amt = 30, cmt = "depot", time = 6, rate = -2) |>
      et(.obs)
    .ref <- .adjFd(.cs$txt, .e, .cs$p, maxsteps = 1e6)
    for (.m in c("rk4s", "dop853s")) {
      .a <- rxSolveAdjointRk4(
        .cs$txt,
        .e,
        params = .cs$p,
        calcSens = names(.cs$p),
        method = .m,
        atol = 1e-10,
        rtol = 1e-10,
        hmin = if (.m == "rk4s") 0.001 else 0,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 50000
      )
      for (.n in names(.ref)) {
        expect_lt(max(abs(.a[[.n]] - .ref[[.n]])), 1e-6, label = paste(.m, .n))
      }
    }
  })

  test_that("liblsodaadj ends a modeled ss infusion's window at a later reset", {
    .cs <- .cases$dur15
    for (.ld in c(15, 8)) {
      .cs$p["ld"] <- log(.ld)
      .e <- et(amt = 100, cmt = "depot", ss = 1, ii = 12, rate = -2) |>
        et(time = 6, evid = 3) |>
        et(amt = 50, time = 6, cmt = "center") |>
        et(.obs)
      .ref <- .adjFd(.cs$txt, .e, .cs$p, maxsteps = 1e6)
      .a <- rxSolveAdjointRk4(
        .cs$txt,
        .e,
        params = .cs$p,
        calcSens = names(.cs$p),
        method = "liblsodaadj",
        atol = 1e-10,
        rtol = 1e-10,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 50000
      )
      for (.n in names(.ref)) {
        expect_lt(max(abs(.a[[.n]] - .ref[[.n]])), 1e-6, label = paste(.ld, .n))
      }
    }
  })

  test_that("a long modeled ss infusion with dosed copies of the tangents is declined", {
    # the steady-state solve does not carry the copies of an infusion as long as ii or longer, so their tangents are wrong
    .b <- "cl <- exp(tcl)\nd/dt(center) <- -cl/10*center\ndur(center) <- exp(td + ed)"
    .z <- .adjDoseZText(.b, "ed", "infusion")
    .tobs <- c(6.7, 9, 13.3, 17, 21)
    .ok <- function(d, ss, m) {
      .e <- et(amt = 60, cmt = "center", rate = -2) |>
        et(amt = 100, time = 6, cmt = "center", rate = -2, ii = 12, ss = ss) |>
        et(.tobs)
      .e$id <- 1L
      suppressWarnings(rxSolveAdjointSeeded(
        .z$txt,
        .e,
        c(tcl = 0.7, td = log(d), ed = 0),
        c("tcl", "td"),
        list(list(matrix(1, length(.tobs), 2))),
        method = m
      ))$ok
    }
    for (.ss in 1:2) {
      expect_equal(.ok(5, .ss, "liblsodaadj"), 1L)
      for (.d in c(12, 15)) {
        expect_equal(.ok(.d, .ss, "liblsodaadj"), 0L, label = paste(.d, .ss))
        # (the one-step methods decline a steady state by failing the solve)
        expect_error(.ok(.d, .ss, "dop853s"), "could not solve")
      }
    }
  })

  test_that("liblsodaadj declines a modeled ss infusion near a multiple of ii unless hmax resolves it", {
    # it starts at an equilibrium, where lsoda's own steps grow past the transient a parameter change starts
    .solve <- function(.cs, m, ...) {
      suppressWarnings(rxSolveAdjointRk4(
        .cs$txt,
        .evs$ss1(.cs$rate),
        params = .cs$p,
        calcSens = names(.cs$p),
        method = m,
        ...
      ))
    }
    .n <- "rx__sens_center_BY_ld__"
    .cs <- .cases$durEqIi
    for (.d in c(12, 24, 12 + 1e-6, 12 - 1e-6)) {
      .cs$p["ld"] <- log(.d)
      expect_true(all(is.na(.solve(.cs, "liblsodaadj")[[.n]])), label = paste("declined", .d))
      .ref <- .solve(.cs, "radauiia5s", atol = 1e-11, rtol = 1e-11)[[.n]]
      expect_equal(.solve(.cs, "liblsodaadj", hmax = 0.001)[[.n]], .ref, tolerance = 1e-3)
    }
    # away from a multiple the default step control resolves it
    for (.d in c(12.01, 11.99, 15, 8)) {
      .cs$p["ld"] <- log(.d)
      .ref <- .solve(.cs, "radauiia5s", atol = 1e-11, rtol = 1e-11)[[.n]]
      expect_equal(.solve(.cs, "liblsodaadj")[[.n]], .ref, tolerance = 1e-3)
    }
    .cs <- .cases$rateEqIi
    expect_true(all(is.na(.solve(.cs, "liblsodaadj")$rx__sens_center_BY_lr__)))
  })
})
