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
  .solve <- function(m, ev) {
    rxSolve(
      m,
      ev,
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
          for (.stop in list(c(1, 0), c(1, 12), c(10 * .ss, 0), c(10 * .ss, 12), c(11, 12))) {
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
})
