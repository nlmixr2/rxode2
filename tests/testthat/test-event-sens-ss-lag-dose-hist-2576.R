rxTest({
  # A lagged steady-state modeled infusion whose rate()/dur()/f() reads the
  # dose history (podo0(), tlast0()): the solve reads it with the dose in the
  # history (#2576)
  .tol <- 1e-12
  .p0 <- c(eta_f = 0.1, tka = log(0.8))

  .txt <- function(line, lag) {
    paste0(
      "ka <- exp(tka)\n",
      if (!is.null(lag)) paste0("alag(depot) <- ", lag, "\n"),
      line,
      "\nd/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
    )
  }

  .solve <- function(m, ev, p, ...) {
    as.data.frame(rxSolve(
      m,
      p,
      ev,
      atol = .tol,
      rtol = .tol,
      atolSens = .tol,
      rtolSens = .tol,
      ssAtol = .tol,
      ssRtol = .tol,
      maxSS = 10000L,
      ...
    ))
  }

  .ssEv <- function(rate, ii = 12, ss = 1) {
    et(time = 1, amt = 100, rate = rate, cmt = "depot", ss = ss, ii = ii) |>
      et(seq(0.13, 12, 0.37))
  }

  .states <- c("depot", "central")

  # central differences (Richardson) of fn(p), a matrix with one column per state
  .cd <- function(fn, p, n) {
    .d <- function(h) {
      .a <- p
      .b <- p
      .a[n] <- .a[n] + h
      .b[n] <- .b[n] - h
      (fn(.a) - fn(.b)) / (2 * h)
    }
    (4 * .d(5e-5) - .d(1e-4)) / 3
  }

  .cols <- function(s, nm) {
    vapply(nm, function(.n) s[[.n]], numeric(nrow(s)))
  }

  # sensitivities up to `order` against central differences of the order below
  .check <- function(line, ev, lag = "0.3", order = 1, ...) {
    .t <- .txt(line, lag)
    .cs <- names(.p0)
    .mods <- list(
      rxode2(.t),
      rxode2(.t, calcSens = .cs),
      if (order >= 2) rxode2(.t, calcSens = .cs, calcSens2 = .cs),
      if (order >= 3) rxode2(.t, calcSens = .cs, calcSens2 = .cs, calcSens3 = .cs)
    )
    .s <- .solve(.mods[[order + 1]], ev, .p0, ...)
    .nm <- function(by) {
      if (length(by) == 0) {
        return(.states)
      }
      paste0("rx__sens_", .states, "_BY_", paste(by, collapse = "_BY_"), "__")
    }
    .by <- as.matrix(expand.grid(rep(list(.cs), order), stringsAsFactors = FALSE))
    for (.i in seq_len(nrow(.by))) {
      .b <- .by[.i, ]
      .lo <- .b[-order]
      .ref <- .cd(
        function(p) .cols(.solve(.mods[[order]], ev, p, ...), .nm(.lo)),
        .p0,
        .b[order]
      )
      .fw <- .cols(.s, .nm(.b))
      expect_lt(
        max(abs(.fw - .ref)) / max(abs(.ref)),
        1e-6,
        label = paste(line, paste(.b, collapse = ","))
      )
    }
  }

  .durPodo <- "dur(depot) <- exp(eta_f + 0.004*podo0())"
  .ratePodo <- "rate(depot) <- 50*exp(eta_f + 0.004*podo0())"

  test_that("lagged steady state reads rate()/dur() with its dose, as repeated doses do", {
    for (.lag in c("0", "0.3")) {
      for (.c in list(
        c(.durPodo, -2),
        c(.ratePodo, -1),
        # 0 only while sorting, before any dose: still an infusion
        c("dur(depot) <- 2*podo0()/100", -2),
        # and 0 only once the dose is in the history: a bolus
        c("dur(depot) <- 2*(1 - podo0()/100)", -2)
      )) {
        .m <- rxode2(.txt(.c[1], .lag))
        .r <- as.numeric(.c[2])
        .ss <- .solve(.m, .ssEv(.r), .p0)
        .rep <- suppressWarnings(.solve(
          .m,
          et(time = 1 - 12 * 60, amt = 100, rate = .r, cmt = "depot", addl = 60, ii = 12) |>
            et(seq(0.13, 12, 0.37)),
          .p0
        ))
        # the steady state starts at its record
        .w <- .ss$time > 1
        expect_equal(.ss$central[.w], .rep$central[.w], tolerance = 1e-6, label = paste(.c[1], .lag))
      }
    }
  })

  test_that("lagged steady-state f() reading the dose history: first order", {
    .check("f(depot) <- exp(eta_f + 0.004*podo0())\nrate(depot) <- 50*exp(tka)", .ssEv(-1))
    .check("f(depot) <- exp(eta_f + 0.004*podo0())\ndur(depot) <- exp(tka) + 1", .ssEv(-2))
  })
})
