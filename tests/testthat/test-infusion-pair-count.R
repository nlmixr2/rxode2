rxTest({
  # The stop of an overlapping infusion says in its ii how many starts back its
  # own start is, so the pairing survives losing the rxInfPair attribute.
  .ode <- rxode2({
    d/dt(a) <- -0.1 * a
    f(a) <- 0.5
    cp <- a
  })
  .lag <- rxode2({
    d/dt(a) <- -0.1 * a
    f(a) <- 0.5
    alag(a) <- 0.7
    cp <- a
  })
  .lin <- rxode2({
    cl <- 1
    v <- 10
    f(central) <- 0.5
    cp <- linCmt()
  })
  .models <- list(ode = .ode, lag = .lag, lin = .lin)

  .inf <- function(amt, time = 0, cmt = "a", ii = 0, addl = 0, ss = 0) {
    data.frame(
      id = 1,
      time = time,
      amt = amt,
      rate = 10,
      ii = ii,
      addl = addl,
      ss = ss,
      evid = 1,
      cmt = cmt,
      dv = NA_real_
    )
  }
  # rows of doses, and observation times (without a dv, a second translation
  # makes them evid=2)
  .rows <- function(...) {
    do.call(
      rbind,
      lapply(list(...), function(x) {
        if (is.data.frame(x)) {
          return(x)
        }
        data.frame(id = 1, time = x, amt = 0, rate = 0, ii = 0, addl = 0, ss = 0, evid = 0, cmt = 1, dv = 0)
      })
    )
  }
  .obs <- seq(0, 60, by = 0.5)

  # the translated table as a plain data frame, without attributes
  .plain <- function(ev, m) {
    .t <- etTrans(ev, m)
    as.data.frame(lapply(as.data.frame(.t), as.vector))
  }
  .cp <- function(m, ev) {
    as.data.frame(rxSolve(m, ev, atol = 1e-10, rtol = 1e-10))$cp
  }
  .stops <- function(d) d[d$EVID > 100 & d$AMT < 0, ]

  .events <- function(cmt) {
    list(
      nested = .rows(.inf(100, 0, cmt), .inf(30, 2, cmt)),
      three = .rows(.rows(.inf(200, 0, cmt), .inf(100, 2, cmt)), .inf(50, 4, cmt)),
      sameStart = .rows(.inf(100, 0, cmt), .inf(30, 0, cmt)),
      addl = .rows(.inf(100, 0, cmt, ii = 7, addl = 3), .inf(30, 2, cmt)),
      ss = .rows(.inf(100, 0, cmt, ii = 24, ss = 1), .inf(30, 2, cmt)),
      ss2 = .rows(.inf(100, 0, cmt, ii = 24, ss = 2), .inf(30, 2, cmt, ii = 24, ss = 2)),
      ss12 = .rows(.inf(100, 0, cmt, ii = 24, ss = 1), .inf(30, 2, cmt, ii = 12, ss = 2))
    )
  }

  test_that("each stop counts back to its own start", {
    .d <- .plain(.rows(.events("a")$nested, .obs), .ode)
    expect_equal(.stops(.d)$TIME, c(5, 10))
    expect_equal(.stops(.d)$II, c(1, 2))
    .d <- .plain(.rows(.events("a")$three, .obs), .ode)
    expect_equal(.stops(.d)$TIME, c(9, 12, 20))
    expect_equal(.stops(.d)$II, c(1, 2, 3))
    # nothing is written where the solver's own scans are right
    .d <- .plain(.rows(.inf(100, 0, ii = 24, addl = 2), .obs), .ode)
    expect_true(all(.stops(.d)$II == 0))
  })

  test_that("translated data solves the same without the rxInfPair attribute", {
    for (.n in names(.models)) {
      .m <- .models[[.n]]
      .evs <- .events(if (.n == "lin") "central" else "a")
      for (.e in names(.evs)) {
        .ev <- .rows(.evs[[.e]], .obs)
        .d <- .plain(.ev, .m)
        .ref <- .cp(.m, .ev)
        expect_equal(.cp(.m, .d), .ref, tolerance = 1e-6, info = paste(.n, .e))
        # and it can be translated any number of times
        .d2 <- .plain(.d, .m)
        expect_equal(.d2$II, .d$II, info = paste(.n, .e))
        expect_equal(.cp(.m, .d2), .ref, tolerance = 1e-6, info = paste(.n, .e))
      }
    }
  })

  test_that("the counts survive dropped records, dropped subjects and new times", {
    .ev <- do.call(
      rbind,
      lapply(1:3, function(i) {
        data.frame(
          id = i,
          time = c(0, 2, .obs),
          amt = c(100, 10 * i, rep(NA, length(.obs))),
          rate = c(10, 10, rep(NA, length(.obs))),
          evid = c(1, 1, rep(0, length(.obs))),
          cmt = "a"
        )
      })
    )
    .ref <- as.data.frame(rxSolve(.ode, .ev, atol = 1e-10, rtol = 1e-10))
    .d <- .plain(.ev, .ode)
    .d <- .d[.d$ID != 2 & !(.d$EVID == 0 & .d$TIME > 30), ]
    .s <- as.data.frame(rxSolve(.ode, .d, atol = 1e-10, rtol = 1e-10))
    expect_equal(.s$cp, .ref$cp[.ref$id != 2 & .ref$time <= 30], tolerance = 1e-6)
    # the long infusion now ends before the short one
    .ev <- .rows(.events("a")$nested, .obs)
    .d <- .plain(.ev, .ode)
    .w <- which(.d$EVID > 100 & .d$TIME == 10)
    .d$TIME[.w] <- 4
    .d <- .d[order(.d$TIME), ]
    expect_equal(.cp(.ode, .d), .cp(.ode, .rows(.rows(.inf(40), .inf(30, 2)), .obs)), tolerance = 1e-6)
  })

  test_that("counts that do not fit warn and pair in time order", {
    .d <- .plain(.rows(.events("a")$three, .obs), .ode)
    .rm <- .d$EVID > 100 & .d$TIME %in% c(2, 12)
    .d <- .d[!.rm, ]
    expect_warning(.t <- etTrans(.d, .ode), "removed or moved")
    .d$II <- 0
    expect_equal(as.data.frame(.t)$AMT, as.data.frame(etTrans(.d, .ode))$AMT)
    expect_equal(attr(.t, "rxInfPair"), attr(etTrans(.d, .ode), "rxInfPair"))
  })

  test_that("an interval on a hand-written stop is not a count", {
    .d <- data.frame(
      id = 1,
      time = c(0, 2, 5, 10, 20),
      amt = c(10, 10, -10, -10, NA),
      evid = c(10120, 10120, 10120, 10120, 0),
      ii = c(24, 24, 24, 24, 0)
    )
    expect_silent(.t <- etTrans(.d, .ode))
    .d$ii[3:4] <- 0
    expect_equal(attr(.t, "rxInfPair"), attr(etTrans(.d, .ode), "rxInfPair"))
  })

  test_that("an interval that would fit as a count is not one", {
    .d <- data.frame(
      id = 1,
      time = c(0, 1, 1.5, 2, 2.5, 3),
      amt = c(10, 10, -10, 10, -10, NA),
      evid = c(10101, 10101, 10101, 10101, 10101, 0),
      ii = c(1, 1, 1, 1, 1, 0)
    )
    .d0 <- .d
    .d0$ii <- 0
    expect_silent(.t <- etTrans(.d, .ode))
    expect_equal(attr(.t, "rxInfPair"), attr(etTrans(.d0, .ode), "rxInfPair"))
    expect_equal(.cp(.ode, .d), .cp(.ode, .d0))
  })

  test_that("one stop that matches another dose's interval does not hide the warning", {
    .m <- rxode2({
      d/dt(a) <- -0.1 * a
      d/dt(b) <- -0.1 * b
      f(a) <- 0.5
      cp <- a
    })
    .bolus <- .inf(5, 0, "b", ii = 1, ss = 1)
    .bolus$rate <- 0
    .d <- .plain(.rows(.bolus, .inf(200, 0), .inf(100, 2), .inf(50, 4), .obs), .m)
    expect_equal(.stops(.d)$II, c(1, 2, 3))
    .d <- .d[!(.d$EVID == 10101 & .d$TIME %in% c(2, 12)), ]
    expect_warning(etTrans(.d, .m), "removed or moved")
  })

  test_that("a count that is no longer needed is cleared", {
    .d <- .plain(.rows(.events("a")$nested, .obs), .ode)
    .inner <- .d[!(.d$EVID > 100 & .d$TIME %in% c(0, 10)), ]
    expect_equal(.stops(.inner)$II, 1)
    expect_equal(.stops(.plain(.inner, .ode))$II, 0)
    expect_equal(.cp(.ode, .inner), .cp(.ode, .rows(.inf(30, 2), .obs)), tolerance = 1e-6)
    .outer <- .d[!(.d$EVID > 100 & .d$TIME %in% c(2, 5)), ]
    expect_warning(.t <- .plain(.outer, .ode), "removed or moved")
    expect_equal(.stops(.t)$II, 0)
  })

  test_that("the counts do not reach the solve's output", {
    .ev <- .rows(.events("a")$nested, .obs)
    .s <- as.data.frame(rxSolve(.ode, .plain(.ev, .ode), addDosing = TRUE))
    .r <- as.data.frame(rxSolve(.ode, .ev, addDosing = TRUE))
    expect_equal(.s$amt, .r$amt)
    expect_true(is.null(.s$ii) || all(is.na(.s$ii) | .s$ii == 0))
  })

  test_that("trailing doses that are ignored leave the other counts alone", {
    .ev <- .rows(.rows(.events("a")$nested, .inf(50, 70)), .obs)
    .d <- .plain(.ev, .ode)
    expect_equal(.cp(.ode, .d), .cp(.ode, .ev), tolerance = 1e-6)
    # an infusion still running after the last observation
    .ev <- .rows(.events("a")$three, seq(0, 11, by = 0.5))
    expect_equal(.cp(.ode, .plain(.ev, .ode)), .cp(.ode, .ev), tolerance = 1e-6)
  })

  test_that("infusions pushed by the model leave the counts alone", {
    .m <- rxode2({
      d/dt(a) <- -0.1 * a
      f(a) <- 0.5
      cp <- a
      if (t < 1e-8) {
        evid_(3.25, 1, 40, 1, 10, 0, 0, 0)
      }
    })
    .ev <- .rows(.events("a")$nested, .obs)
    .ref <- .cp(.m, .ev)
    expect_false(isTRUE(all.equal(.ref, .cp(.ode, .ev))))
    expect_equal(.cp(.m, .plain(.ev, .m)), .ref, tolerance = 1e-6)
  })

  test_that("split infusions keep their pairs", {
    .m <- rxode2({
      splitInfusion(a, a, b)
      d/dt(a) <- -0.1 * a
      d/dt(b) <- -0.2 * b
      f(a) <- 0.5
      f(b) <- 0.7
      cp <- a + 3 * b
    })
    .plainModel <- rxode2({
      d/dt(a) <- -0.1 * a
      d/dt(b) <- -0.2 * b
      f(a) <- 0.5
      f(b) <- 0.7
      cp <- a + 3 * b
    })
    .ev <- .rows(.events("a")$three, .obs)
    .d <- .plain(.ev, .m)
    expect_equal(.cp(.plainModel, .d), .cp(.m, .ev), tolerance = 1e-6)
  })
  test_that("the tangent copies of overlapping infusions keep their pairs", {
    # the stop of an adjoint tangent copy holds a mark in ii, not a count
    .base <- "cl <- exp(tcl); v <- exp(tv)\nd/dt(cent) <- -cl / v * cent\nf(cent) <- exp(tF + eta.F)"
    .h <- .rxAdjointDoseTangents(
      .base,
      "eta.F",
      function(j, k) paste0("rx_as_", j, "_", k),
      "infusion"
    )
    expect_null(.h$why)
    .m <- rxode2(paste(
      c(.h$lines, .base, "d/dt(rx_as_cent_eta.F) <- -cl / v * rx_as_cent_eta.F"),
      collapse = "\n"
    ))
    .p <- c(tcl = -1, tv = 1, tF = -0.7, eta.F = 0.1)
    .ev <- .rows(.rows(.inf(100, 0, "cent"), .inf(30, 2, "cent")), .obs)
    .d <- .plain(.ev, .m)
    expect_true(any(.d$II < 0))
    .sol <- function(ev) as.data.frame(rxSolve(.m, .p, ev, atol = 1e-10, rtol = 1e-10))[["rx_as_cent_eta.F"]]
    .ref <- .sol(.ev)
    expect_gt(max(abs(.ref)), 1)
    expect_equal(.sol(.d), .ref, tolerance = 1e-6)
  })
})
