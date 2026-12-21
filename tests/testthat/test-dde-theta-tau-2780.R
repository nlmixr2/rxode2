rxTest({
  # THETA[n]/ETA[n] delay times give the sensitivities the plain names give
  .par <- c(a = 0.6, b = 0.5, e = 0.1)
  .theta <- function(.x) gsub("\\be\\b", "ETA[1]", gsub("\\bb\\b", "THETA[2]", gsub("\\ba\\b", "THETA[1]", .x)))
  .expectSame <- function(.mod, .ev, .second = FALSE) {
    .run <- function(.txt, .p) {
      .args <- list(.txt, calcSens = names(.p), calcJac = TRUE)
      if (.second) {
        .args$calcSens2 <- names(.p)
      }
      .s <- as.data.frame(rxSolve(do.call(rxode2, .args), .p, .ev, method = "dop853", cores = 1L))
      .s <- .s[grepl("^y|rx__sens_y2_BY", names(.s))]
      names(.s) <- gsub("ETA_1_", "e", gsub("THETA_2_", "b", gsub("THETA_1_", "a", names(.s))))
      .s[order(names(.s))]
    }
    .plain <- .run(.mod, .par)
    expect_true(all(abs(.plain$rx__sens_y2_BY_a__[-1]) > 0))
    expect_equal(.run(.theta(.mod), stats::setNames(.par, .theta(names(.par)))), .plain, tolerance = 1e-6)
  }
  .rhs <- "d/dt(y) <- -0.2*y\nd/dt(y2) <- -0.3*y2+0.1*b*delay(y,exp(a+e))"

  test_that("a THETA/ETA delay time carries the jump of a dose (#2780)", {
    .ev <- et(amt = 100, time = 0, cmt = "y") |> et(c(1, 4, 8))
    .expectSame(.rhs, .ev)
    .expectSame(paste0("tau <- exp(a+e)\n", sub("exp(a+e)", "tau", .rhs, fixed = TRUE)), .ev)
  })

  test_that("a THETA/ETA delay time reads the slope of past() to second order (#2780)", {
    .mod <- paste0("y(0) <- 10\n", .rhs, "\npast(y,exp(a+e)) <- 10*exp(-b*t)")
    .expectSame(.mod, et(c(0, 0.5, 1, 1.7)), .second = TRUE)
  })

  test_that("a dose modifier reads a THETA/ETA delay time (#2780)", {
    .mod <- "y(0) <- 10\nd/dt(y) <- -0.2*y\nd/dt(y2) <- -0.1*y2\nf(y2) <- b*delay(y,exp(a+e))"
    .expectSame(.mod, et(amt = 3, time = 5, cmt = "y2") |> et(c(4, 6, 8)))
  })

  test_that("a THETA delay time is refused where a plain name is (#2780)", {
    .nm <- c("THETA[1]", "THETA[2]")
    .y <- "y(0)<-10\nd/dt(y) <- -0.2*y\n"
    expect_error(
      rxode2(
        paste0(.y, "d/dt(y2) <- -0.3*y2+0.1*THETA[2]*delay(y,exp(THETA[1]))"),
        calcSens = .nm,
        calcSens2 = .nm,
        calcSens3 = .nm
      ),
      "not yet supported for analytic third-order"
    )
    # two moving delays, and a history whose initial slope moves
    for (.mod in c(
      paste0(.y, "x(0)<-5\nd/dt(x) <- -0.3*x\nd/dt(y2) <- -0.3*y2+delay(y,exp(THETA[1]))+delay(x,2*exp(THETA[1]))"),
      "y(0)<-10\nd/dt(y) <- -THETA[2]*y\nd/dt(y2) <- -0.3*y2+0.1*delay(y,exp(THETA[1]))"
    )) {
      expect_error(rxode2(gsub("THETA\\[([12])\\]", "th\\1", .mod), calcSens = c("th1", "th2"), calcSens2 = c("th1", "th2")))
      expect_error(rxode2(.mod, calcSens = .nm, calcSens2 = .nm))
    }
  })
})
