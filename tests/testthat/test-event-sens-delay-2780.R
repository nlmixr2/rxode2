rxTest({
  test_that("f() carries the delayed state's sensitivity and the delay time's (#2780)", {
    .mod <- "y(0)<-10\nd/dt(y) <- -k*y\nd/dt(y2) <- 0\nf(y2) <- p*delay(y, 2)"
    .m <- rxode2(.mod, calcSens = c("p", "k"), calcJac = TRUE)
    .s <- .esDlSolve(.m, .esDlPars[c("k", "p")], .esDlBolus())
    # f = p * 10 * exp(-k * 3)
    expect_equal(
      .s$rx__sens_y2_BY_k__,
      c(0, rep(3 * 0.5 * 10 * -3 * exp(-0.2 * 3), 4)),
      tolerance = 1e-8
    )
    .esDlExpectFirst(paste0(.esDlBase, "f(y2) <- p*delay(y, tau)"), .esDlBolus())
    # nonlinear, several delays, a nested delay and a delay time reading a state
    .esDlExpectFirst(
      paste0(.esDlBase, "f(y2) <- p*sqrt(delay(y, tau*k*5)) + 0.1*delay(y, 1+0.1*delay(y, tau))*delay(y, 1+0.1*y)"),
      .esDlBolus()
    )
  })

  test_that("delay() terms of dotted and reserved state names (#2780)", {
    .txt <- "E(0)<-10\nd/dt(E) <- -k.el*E\nd/dt(c.2) <- 0\nf(c.2) <- p*delay(E, t.d)"
    .m <- rxode2(.txt, calcSens = c("k.el", "t.d"), calcJac = TRUE)
    .s <- .esDlSolve(.m, c(k.el = 0.2, p = 0.5, t.d = 2), et(amt = 3, time = 5, cmt = "c.2") |> et(8))
    .v <- 3 * 0.5 * 10 * exp(-0.2 * 3)
    expect_equal(.s$rx__sens_c.2_BY_k.el__, -3 * .v, tolerance = 1e-8)
    expect_equal(.s$rx__sens_c.2_BY_t.d__, 0.2 * .v, tolerance = 1e-8)
  })

  test_that("a derivative past rxDelayD3() is refused (#2780)", {
    expect_error(
      rxode2(paste0(.esDlBase, "f(y2) <- p*rxDelayD3(y, tau)"), calcSens = "tau", calcJac = TRUE),
      "beyond the third"
    )
  })

  test_that("rate() and dur() carry the delay() terms (#2780)", {
    .esDlExpectFirst(paste0(.esDlBase, "rate(y2) <- p*delay(y, tau)\nalag(y2) <- l"), .esDlInf(-1))
    .esDlExpectFirst(paste0(.esDlBase, "f(y2) <- delay(y, 1)\ndur(y2) <- p*delay(y, tau)\nalag(y2) <- l"), .esDlInf(-2))
  })

  test_that("a state that delays only itself in f() keeps its history (#2780)", {
    .mod <- "d/dt(y2) <- -k*y2\nf(y2) <- p + 0.1*delay(y2, tau)"
    .esDlExpectFirst(.mod, et(amt = 3, time = 0, cmt = "y2", ii = 3, addl = 3) |> et(c(1, 4, 8, 11)))
  })

  test_that("second and third order carry the delay() terms (#2780)", {
    .mod <- paste0(.esDlBase, "f(y2) <- 0.5*delay(y, tau)\nalag(y2) <- l*k")
    .nm <- c("k", "tau")
    .p <- .esDlPars[c("k", "l", "tau")]
    .m <- rxode2(.mod, calcSens = .nm, calcSens2 = .nm, calcSens3 = .nm, calcJac = TRUE)
    .s <- .esDlSolve(.m, .p, .esDlBolus())
    .sens <- function(...) paste0("rx__sens_y2_BY_", paste(c(...), collapse = "_BY_"), "__")
    for (.a in .nm) {
      for (.b in .nm) {
        .fd <- .esDlCd(function(.x) .esDlSolve(.m, .x, .esDlBolus())[[.sens(.a)]], .p, .b)
        expect_equal(.s[[.sens(.a, .b)]], .fd, tolerance = 1e-6, info = paste(.a, .b))
        for (.c in .nm) {
          .fd <- .esDlCd(function(.x) .esDlSolve(.m, .x, .esDlBolus())[[.sens(.a, .b)]], .p, .c)
          expect_equal(.s[[.sens(.a, .b, .c)]], .fd, tolerance = 1e-6, info = paste(.a, .b, .c))
        }
      }
    }
  })

  test_that("only the delayed sensitivity states are added to the history (#2780)", {
    .m <- rxode2(paste0(.esDlBase, "f(y2) <- p*delay(y, 2)"), calcSens = "k", calcJac = TRUE)
    .prop <- rxModelVars(.m)$stateProp
    expect_setequal(names(.prop)[bitwAnd(.prop, 262144L) != 0L], c("y", "rx__sens_y_BY_k__"))
  })
})
