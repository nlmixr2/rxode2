# The s adjoint methods and liblsodaadj: a steady-state record that lands at its lagged time as a whole, and an observation
# of its time
rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  test_that("a record that lands later as a whole (ssAtDoseTime = FALSE), its infusion as long as ii and not", {
    .fo <- function(ev, p, base = "d/dt(cen) <- -kel*cen - vm*cen/(5 + cen)\nalag(cen) <- tlag") {
      .m <- rxode2(base)
      .y <- function(p) {
        as.data.frame(rxSolve(
          .m,
          ev,
          params = p,
          ssAtDoseTime = FALSE,
          atol = 1e-12,
          rtol = 1e-12,
          ssAtol = 1e-13,
          ssRtol = 1e-13,
          maxSS = 500
        ))$cen
      }
      for (.me in c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")) {
        # (the lower orders take very many steps below this; the state is steady well before 500 doses)
        .tol <- if (.me %in% c("ros4s", "radauiia5s")) 1e-8 else 1e-11
        .a <- rxSolveAdjointRk4(
          base,
          ev,
          params = p,
          calcSens = names(p),
          method = .me,
          ssAtDoseTime = FALSE,
          atol = .tol,
          rtol = .tol,
          ssAtol = 1e-12,
          ssRtol = 1e-12,
          maxSS = 500
        )
        for (.n in names(p)) {
          .d <- function(h) {
            p[.n] <- p[.n] + h
            p
          }
          .fd <- (8 * (.y(.d(1e-3)) - .y(.d(-1e-3))) - (.y(.d(2e-3)) - .y(.d(-2e-3)))) / 12e-3
          expect_lt(max(abs(.a[[paste0("rx__sens_cen_BY_", .n, "__")]] - .fd)), 1e-5, label = paste(.me, .n))
        }
      }
      .a
    }
    .t <- c(1, 3, 5, 9, 13, 14.5, 17, 25)
    .p <- c(kel = 0.2, tlag = 2, vm = 0.4)
    for (.s in 1:2) {
      for (.r in c(10, 30, 7)) {
        # as long as ii, shorter and longer
        .e <- if (.s == 2) et(amt = 40, cmt = "cen", time = 0.5) else et()
        .fo(.e |> et(amt = 120, rate = .r, ii = 12, ss = .s, cmt = "cen") |> et(.t), .p)
      }
    }
    # a bolus with an f(): its dose is in the steady state, once
    .b <- "d/dt(cen) <- -kel*cen - vm*cen/(5 + cen)\nalag(cen) <- tlag\nf(cen) <- fd"
    for (.s in 1:2) {
      .fo(
        et(amt = 40, cmt = "cen", time = 0.5) |> et(amt = 120, ii = 12, ss = .s, cmt = "cen") |> et(.t),
        c(.p, fd = 0.7),
        .b
      )
    }
    # a constant infusion, which ends at its record
    .fo(et(amt = 0, rate = 20, ss = 1, cmt = "cen") |> et(.t), .p)
    .fo(
      et(amt = 0, rate = -1, ss = 1, cmt = "cen") |> et(.t),
      c(.p, rr = 15),
      "d/dt(cen) <- -kel*cen - vm*cen/(5 + cen)\nalag(cen) <- tlag\nrate(cen) <- rr"
    )
    # the state is constant until the infusion ends: it does not know the lag
    .a <- .fo(
      et(amt = 120, rate = 10, ii = 12, ss = 1, cmt = "cen") |> et(5),
      c(kel = 0.2, tlag = 2),
      "d/dt(cen) <- -kel*cen\nalag(cen) <- tlag"
    )
    expect_lt(abs(.a$rx__sens_cen_BY_tlag__), 1e-6)
  })

  test_that("an observation before a lagged steady-state infusion of its time (tieOrder = \"data\") does not see it", {
    .m <- "d/dt(cen) <- -kel*cen\nalag(cen) <- tlag"
    .p <- c(kel = 0.2, tlag = 12) # (a lag of whole intervals: an infusion starts at the record)
    for (.r in c(10, 30, 7)) {
      .ev <- data.frame(
        time = c(0, 1, 1, 4, 9),
        evid = c(1, 0, 1, 0, 0),
        amt = c(50, 0, 120, 0, 0),
        rate = c(0, 0, .r, 0, 0),
        ii = c(0, 0, 12, 0, 0),
        ss = c(0, 0, 1, 0, 0),
        cmt = "cen"
      )
      .ref <- NULL
      for (.me in c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")) {
        .a <- rxSolveAdjointRk4(
          .m,
          .ev,
          params = .p,
          calcSens = names(.p),
          method = .me,
          tieOrder = "data",
          atol = 1e-11,
          rtol = 1e-11,
          ssAtol = 1e-12,
          ssRtol = 1e-12,
          maxSS = 50000
        )
        # the bolus at 0 lands at 12: nothing is there before the steady state
        expect_equal(.a$rx__sens_cen_BY_tlag__[1], 0, tolerance = 1e-8, label = paste(.me, .r))
        expect_equal(.a$rx__sens_cen_BY_kel__[1], 0, tolerance = 1e-8, label = paste(.me, .r))
      }
    }
    # against differences, in both forms of the record; as long as ii (rate 10) and not; a lag next to a whole interval
    .mr <- rxode2(.m)
    .p <- c(kel = 0.2, tlag = 4.0001)
    for (.r in c(10, 16, 7)) {
      for (.at in c(TRUE, FALSE)) {
        .ev <- data.frame(
          time = c(1, 1, 3, 7, 9),
          evid = c(0, 1, 0, 0, 0),
          amt = c(0, 40, 0, 0, 0),
          rate = c(0, .r, 0, 0, 0),
          ii = c(0, 4, 0, 0, 0),
          ss = c(0, 1, 0, 0, 0),
          cmt = "cen"
        )
        .y <- function(p) {
          as.data.frame(rxSolve(
            .mr,
            .ev,
            params = p,
            tieOrder = "data",
            ssAtDoseTime = .at,
            atol = 1e-13,
            rtol = 1e-13,
            ssAtol = 1e-13,
            ssRtol = 1e-13,
            maxSS = 50000
          ))$cen
        }
        for (.me in c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")) {
          .a <- rxSolveAdjointRk4(
            .m,
            .ev,
            params = .p,
            calcSens = names(.p),
            method = .me,
            tieOrder = "data",
            ssAtDoseTime = .at,
            atol = 1e-11,
            rtol = 1e-11,
            ssAtol = 1e-12,
            ssRtol = 1e-12,
            maxSS = 50000
          )
          for (.n in names(.p)) {
            .d <- function(h) {
              .p[.n] <- .p[.n] + h
              .p
            }
            .fd <- (.y(.d(1e-5)) - .y(.d(-1e-5))) / 2e-5
            expect_lt(max(abs(.a[[paste0("rx__sens_cen_BY_", .n, "__")]] - .fd)), 1e-4, label = paste(.me, .n, .r, .at))
          }
        }
      }
    }
  })
})
