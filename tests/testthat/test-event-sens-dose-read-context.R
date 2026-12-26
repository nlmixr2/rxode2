# A derivative is read where the solve read the value (record, time, history)
rxTest({
  .ctl <- list(method = "dop853", atol = 1e-12, rtol = 1e-12)
  .obs <- c(0.4, 1.13, 2.21, 3.33, 4.71, 6.17, 8.23, 10.41, 13.7)
  # first-order sensitivity of `out` against central differences of the plain solve
  .check <- function(txt, p, ev, out, tol = 1e-6, h = 1e-5, ...) {
    .n <- rxode2(txt)
    .s <- rxode2(txt, calcSens = names(p), eventSens = "jump")
    .sv <- function(m, v) do.call(rxSolve, c(list(m, v, ev, returnType = "data.frame", ...), .ctl))
    .a <- .sv(.s, p)
    expect_equal(.a[[out]], .sv(.n, p)[[out]], tolerance = 1e-9)
    for (.p in names(p)) {
      .h <- p * 0
      .h[.p] <- h
      .fd <- (.sv(.n, p + .h)[[out]] - .sv(.n, p - .h)[[out]]) / (2 * h)
      expect_equal(.a[[paste0("rx__sens_", out, "_BY_", .p, "__")]], .fd, tolerance = tol)
    }
  }
  .dde <- "y(0) <- 10\nd/dt(y) <- -exp(k)*y\nd/dt(y2) <- -0.1*y2\n"

  test_that("the dose times f() reads move with an alag() that depends on a parameter through delay()", {
    .check(
      paste0(.dde, "alag(y2) <- 0.2*delay(y,1)\nf(y2) <- 1+0.05*tlast()\n"),
      c(k = -1.5),
      et(amt = 100, time = 5, cmt = "y2") |> et(amt = 50, time = 9, cmt = "y2") |> et(.obs),
      "y2"
    )
  })

  test_that("the stop of a data duration reads an alag() with delay() where its start did", {
    .check(
      paste0(.dde, "alag(y2) <- exp(l)*delay(y,1)/10\n"),
      c(k = -1.5, l = 0),
      et(amt = 3, time = 5, cmt = "y2", dur = 2) |> et(c(.obs, 5.5, 6.5, 7.5)),
      "y2"
    )
  })

  test_that("an infusion the model pushes reads alag() at the time it was pushed", {
    for (.rec in c(FALSE, TRUE)) {
      .check(
        "d/dt(x) <- -0.2*x\nf(x) <- 0.8\nalag(x) <- p*(1+t/10)\nif (t == 2) evid_(t, 1, 100, 1, 20, 0, 0, 0)\n",
        c(p = 0.5),
        et(c(1, 2, 2.3, 3, 4, 5, 6, 7, 8.5, 10)),
        "x",
        doseAtRecord = .rec,
        addDosing = FALSE
      )
    }
  })

  test_that("delay() in the right-hand side with an f() that reads a state", {
    .check(
      "y(0) <- 10\nd/dt(y) <- -exp(k)*y + delay(y,1)*0.3\nalag(y) <- exp(tl)\nf(y) <- 1+0.01*y\n",
      c(k = -0.7, tl = -0.5),
      et(amt = 10, time = 2, cmt = "y") |> et(.obs),
      "y",
      # (the history is read with the accuracy of the steps, which a difference over 2e-5 shows)
      tol = 1e-4,
      h = 1e-4
    )
  })

  test_that("third order of an f() that reads tfirst()/tlast() of a lagged dose", {
    for (.f in c("tfirst()", "tlast()", "tad0()")) {
      .s <- rxode2(
        paste0(
          "d/dt(depot) <- -depot\nd/dt(cent) <- depot - 0.1*cent\n",
          "alag(depot) <- exp(p)\nf(depot) <- exp(-0.05*", .f, ")\n"
        ),
        calcSens = "p", calcSens2 = "p", calcSens3 = "p", eventSens = "jump"
      )
      .e <- et(amt = 100, time = 1, cmt = "depot") |> et(amt = 100, time = 9, cmt = "depot") |> et(.obs)
      .sv <- function(v) do.call(rxSolve, c(list(.s, c(p = v), .e, returnType = "data.frame"), .ctl))
      .fd <- (.sv(-0.7 + 1e-4)$rx__sens_cent_BY_p_BY_p__ - .sv(-0.7 - 1e-4)$rx__sens_cent_BY_p_BY_p__) / 2e-4
      expect_equal(.sv(-0.7)$rx__sens_cent_BY_p_BY_p_BY_p__, .fd, tolerance = 1e-5)
    }
  })

  test_that("third order of a steady-state dose with an f() that reads tfirst()", {
    .s <- rxode2(
      "d/dt(depot) <- -depot\nd/dt(cent) <- depot - 0.1*cent\nalag(depot) <- exp(p)\nf(depot) <- exp(-0.05*tfirst())\n",
      calcSens = "p", calcSens2 = "p", calcSens3 = "p", eventSens = "jump"
    )
    .e <- et(amt = 100, time = 1, ss = 1, ii = 8, cmt = "depot") |> et(c(2, 5, 9))
    .sv <- function(v) do.call(rxSolve, c(list(.s, c(p = v), .e, returnType = "data.frame"), .ctl))
    .fd <- (.sv(-0.7 + 1e-4)$rx__sens_cent_BY_p_BY_p__ - .sv(-0.7 - 1e-4)$rx__sens_cent_BY_p_BY_p__) / 2e-4
    expect_equal(.sv(-0.7)$rx__sens_cent_BY_p_BY_p_BY_p__, .fd, tolerance = 1e-5)
  })

  test_that("a calcSens2 parameter that is not in calcSens is named", {
    expect_error(
      rxode2("d/dt(y) <- -a*y\nd/dt(y2) <- -b*y2\n", calcSens = "a", calcSens2 = "b"),
      "must be a subset of 'calcSens'"
    )
  })
})
