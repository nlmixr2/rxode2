# The stop record of a modeled rate()/dur() infusion only ends the infusion; a
# steady-state flag or ii on it does not make it a steady-state dose.
rxTest({
  .tobs <- c(0.4, 1.3, 2.9, 5.2, 8.3, 11.1, 13, 20)
  .obs <- data.frame(time = .tobs, evid = 0, amt = 0, ii = 0)

  # ncmt 1 to 3 as linCmt() and as an ODE model, with the lines in `extra`
  .models <- function(ncmt, extra = "") {
    .par <- c("cl <- 2; v <- 20", "q <- 3; vp <- 40", "q2 <- 1; vp2 <- 80")[seq_len(ncmt)]
    .ode <- c("-cl/v*central", "-q/v*central + q/vp*p1", "-q2/v*central + q2/vp2*p2")[seq_len(ncmt)]
    .per <- c("d/dt(p1) <- q/v*central - q/vp*p1", "d/dt(p2) <- q2/v*central - q2/vp2*p2")[seq_len(ncmt - 1L)]
    list(
      lin = rxode2(paste(c(.par, extra, "cp <- linCmt()"), collapse = "\n")),
      ode = rxode2(paste(
        c(.par, paste("d/dt(central) <-", paste(.ode, collapse = " ")), .per, extra, "cp <- central/v"),
        collapse = "\n"
      ))
    )
  }
  .solve <- function(m, ev, ...) {
    rxSolve(
      m,
      ev,
      ...,
      atol = 1e-11,
      rtol = 1e-11,
      ssAtol = 1e-11,
      ssRtol = 1e-11,
      maxSS = 100000L,
      returnType = "data.frame"
    )$cp
  }
  .doses <- function(...) rbind(data.frame(...), .obs)
  .column <- function(ss, rate) {
    .ev <- .doses(time = 0, evid = 1, amt = 60, ii = 12)
    .ev$ss <- c(ss, 0 * .tobs)
    .ev$rate <- c(rate, 0 * .tobs)
    .ev$cmt <- 1
    .ev
  }

  test_that("a modeled stop with its start's steady-state flag and ii ends the infusion", {
    for (.ncmt in 1:3) {
      for (.k in c("rate", "dur")) {
        .m <- .models(.ncmt, if (.k == "rate") "rate(central) <- 30" else "dur(central) <- 2")
        .on <- if (.k == "rate") 90100 else 80100
        for (.ss in 1:2) {
          .ref <- .solve(.m$ode, .column(.ss, if (.k == "rate") -1 else -2))
          expect_true(all(.ref > 0))
          for (.stop in list(c(1, 0), c(1, 12), c(10 * .ss, 0), c(10 * .ss, 12), c(11, 12), c(40, 12))) {
            .ev <- .doses(
              time = 0,
              evid = c(.on + 10 * .ss, .on - 20000 + .stop[1]),
              amt = 60,
              ii = c(12, .stop[2])
            )
            .lab <- paste("ncmt", .ncmt, .k, "ss", .ss, "stop flag", .stop[1], "ii", .stop[2])
            expect_equal(.solve(.m$ode, .ev), .ref, tolerance = 1e-7, label = paste("ode", .lab))
            expect_equal(.solve(.m$lin, .ev), .ref, tolerance = 1e-7, label = paste("linCmt", .lab))
          }
        }
      }
    }
  })

  test_that("fixed infusions and boluses in classic coding agree with the SS column", {
    for (.ncmt in 1:3) {
      .m <- .models(.ncmt)
      .bol <- .solve(.m$ode, .column(1, 0))
      .inf <- .solve(.m$ode, .column(1, 30))
      for (.mod in .m) {
        expect_equal(.solve(.mod, .doses(time = 0, evid = 110, amt = 60, ii = 12)), .bol, tolerance = 1e-7)
        for (.ii in c(0, 12)) {
          .ev <- .doses(time = c(0, 2), evid = 10110, amt = c(30, -30), ii = c(12, .ii))
          expect_equal(.solve(.mod, .ev[order(.ev$time), ]), .inf, tolerance = 1e-7)
        }
      }
    }
  })

  test_that("a lagged modeled steady-state infusion ignores the flag and ii of its stop", {
    .m <- .models(1L, "rate(central) <- 30\nalag(central) <- 1.5")
    .ref <- .solve(.m$ode, .column(1, -1))
    for (.stop in list(c(70101, 0), c(70101, 12), c(70109, 12), c(70110, 12))) {
      .ev <- .doses(time = 0, evid = c(90109, 90101, .stop[1]), amt = 60, ii = c(12, 0, .stop[2]))
      for (.mod in .m) {
        expect_equal(.solve(.mod, .ev), .ref, tolerance = 1e-7, label = paste(.stop, collapse = " "))
      }
    }
  })

  test_that("the translated stop has flag 1 and no ii, and translating again changes nothing", {
    .m <- .models(1L, "rate(central) <- 30")$ode
    .ev <- .doses(time = 0, evid = c(90110, 70110), amt = 60, ii = 12)
    .t <- as.data.frame(etTrans(.ev, .m))
    expect_equal(.t$EVID[1:2], c(90110L, 70101L))
    expect_equal(.t$II[1:2], c(12, 0))
    .again <- as.data.frame(etTrans(stats::setNames(.t, tolower(names(.t))), .m))
    expect_equal(.again$EVID[1:2], .t$EVID[1:2])
    expect_equal(.again$II[1:2], .t$II[1:2])
  })

  test_that("a constant infusion's stop with flag 40 is ignored too", {
    .m <- .models(2L, "rate(central) <- 30")
    .ev <- .doses(time = 0, evid = 90140, amt = 0, ii = 0)
    .ref <- .solve(.m$ode, .ev)
    expect_true(all(.ref > 0))
    .ev <- .doses(time = 0, evid = c(90140, 70140), amt = 0, ii = 0)
    for (.mod in .m) {
      expect_equal(.solve(.mod, .ev), .ref, tolerance = 1e-7)
    }
  })

  test_that("a steady-state flag on the stop only is reported", {
    .m <- .models(1L, "rate(central) <- 30")$ode
    .ev <- function(on, off, ii = 0) .doses(time = 0, evid = c(on, off), amt = 60, ii = c(ii, 12))
    expect_warning(.cp <- .solve(.m, .ev(90101, 70110)), "start has not")
    expect_equal(.cp, .solve(.m, .column(0, -1)), tolerance = 1e-7)
    expect_no_warning(etTrans(.ev(90110, 70110, 12), .m))
    expect_no_warning(etTrans(.ev(90110, 70101, 12), .m))
  })

  test_that("classic steady-state doses with addl agree with the SS and ADDL columns", {
    .late <- data.frame(time = c(.tobs, 25.5, 37.1), evid = 0, amt = 0, ii = 0, addl = 0)
    .rows <- function(...) {
      .d <- rbind(data.frame(...), .late)
      .d[order(.d$time), ]
    }
    .kinds <- list(
      bolus = list(extra = "", rate = 0, dose = function(f) {
        .rows(time = 0, evid = 100 + f, amt = 60, ii = 12, addl = 2)
      }),
      fixed = list(extra = "", rate = 30, dose = function(f) {
        .rows(time = c(0, 2), evid = 10100 + f, amt = c(30, -30), ii = 12, addl = 2)
      }),
      rate = list(extra = "rate(central) <- 30", rate = -1, dose = function(f) {
        .rows(time = 0, evid = c(90100, 70100) + f, amt = 60, ii = 12, addl = 2)
      }),
      dur = list(extra = "dur(central) <- 2", rate = -2, dose = function(f) {
        .rows(time = 0, evid = c(80100 + f, 60101), amt = 60, ii = 12, addl = 2)
      })
    )
    for (.k in names(.kinds)) {
      .kind <- .kinds[[.k]]
      .m <- .models(2L, .kind$extra)
      for (.ss in 1:2) {
        .ref <- .rows(time = 0, evid = 1, amt = 60, ii = 12, addl = 2)
        .ref$ss <- .ss * (.ref$evid == 1)
        .ref$rate <- .kind$rate * (.ref$evid == 1)
        .ref$cmt <- 1
        for (.drop in c(TRUE, FALSE)) {
          .want <- .solve(.m$ode, .ref, addlDropSs = .drop)
          for (.n in names(.m)) {
            expect_equal(
              .solve(.m[[.n]], .kind$dose(10 * .ss), addlDropSs = .drop),
              .want,
              tolerance = 1e-7,
              label = paste(.n, .k, "ss", .ss, "addlDropSs", .drop)
            )
          }
        }
      }
    }
  })

  test_that("lagged classic steady-state doses with addl agree with the SS and ADDL columns", {
    .late <- data.frame(time = c(.tobs, 25.5, 37.1), evid = 0, amt = 0, ii = 0, addl = 0)
    .rows <- function(...) {
      .d <- rbind(data.frame(...), .late)
      .d[order(.d$time), ]
    }
    .kinds <- list(
      bolus = list("", 0, .rows(time = 0, evid = c(109, 101), amt = 60, ii = 12, addl = 2)),
      rate = list(
        "\nrate(central) <- 30",
        -1,
        .rows(time = 0, evid = c(90109, 90101, 70101), amt = 60, ii = 12, addl = 2)
      ),
      flagged = list(
        "\nrate(central) <- 30",
        -1,
        .rows(time = 0, evid = c(90109, 90101, 70109), amt = 60, ii = 12, addl = 2)
      ),
      fixed = list(
        "",
        30,
        .rows(time = c(0, 0, 0, 2), evid = c(10109, 10108, 10101, 10101), amt = c(30, -30, 30, -30), ii = 12, addl = 2)
      )
    )
    for (.k in names(.kinds)) {
      .kind <- .kinds[[.k]]
      .m <- .models(1L, paste0("alag(central) <- 1.5", .kind[[1]]))
      .ref <- .rows(time = 0, evid = 1, amt = 60, ii = 12, addl = 2)
      .ref$ss <- 1 * (.ref$evid == 1)
      .ref$rate <- .kind[[2]] * (.ref$evid == 1)
      .ref$cmt <- 1
      for (.drop in c(TRUE, FALSE)) {
        .want <- .solve(.m$ode, .ref, addlDropSs = .drop)
        for (.n in names(.m)) {
          expect_equal(
            .solve(.m[[.n]], .kind[[3]], addlDropSs = .drop),
            .want,
            tolerance = 1e-6,
            label = paste(.n, .k, "addlDropSs", .drop)
          )
        }
      }
    }
  })

  test_that("the marks of split copies survive a second translation", {
    # nlmixr2est translates with the split directive once and solves the table
    # with models that do not have it: the copy's infusion must stay the same
    .mod <- function(w, split) {
      rxode2(paste0(
        "cl <- 2\nv <- 20\nd/dt(a) <- -cl/v*a\nd/dt(rx_as_a_ETA_1_) <- -cl/v*rx_as_a_ETA_1_\nf(a) <- 0.7\nrate(a) <- 30\n",
        w,
        if (split) "\nsplitInfusion(a, a, rx_as_a_ETA_1_)"
      ))
    }
    .ev <- data.frame(
      time = c(0, .tobs),
      evid = c(1, 0 * .tobs),
      amt = c(60, 0 * .tobs),
      rate = c(-1, 0 * .tobs),
      cmt = 1
    )
    for (.w in c("f(rx_as_a_ETA_1_) <- 0.3", "f(rx_as_a_ETA_1_) <- 0.3\nrate(rx_as_a_ETA_1_) <- 5")) {
      .split <- .mod(.w, TRUE)
      .t <- as.data.frame(etTrans(.ev, .split, addCmt = TRUE))
      expect_true(any(.t$II < 0))
      .want <- rxSolve(.split, .ev, returnType = "data.frame")
      .got <- rxSolve(.mod(.w, FALSE), .t, returnType = "data.frame")
      expect_true(max(abs(.want$rx_as_a_ETA_1_)) > 1)
      expect_equal(.got$a, .want$a, tolerance = 1e-6)
      expect_equal(.got$rx_as_a_ETA_1_, .want$rx_as_a_ETA_1_, tolerance = 1e-6)
    }
  })
})
