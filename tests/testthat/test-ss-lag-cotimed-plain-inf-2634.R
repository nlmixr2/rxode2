rxTest({
  # A co-timed plain lagged infusion at the same rate into the same
  # compartment is not a lagged steady-state infusion's own start, whichever
  # row comes first in the data (rxode2#2634)
  test_that("lagged ss infusion ignores a co-timed plain infusion's start (#2634)", {
    m <- function() {
      ini({
        cl <- 1
        v <- 10
      })
      model({
        alag(central) <- 2
        d / dt(central) <- -cl / v * central
      })
    }
    obs <- data.frame(
      id = 1,
      time = seq(0.5, 30, 0.5),
      amt = 0,
      ss = 0,
      ii = 0,
      evid = 0,
      cmt = "central",
      rate = 0,
      dur = 0
    )
    .s <- function(d) {
      rxSolve(m, rbind(d, obs), returnType = "data.frame")$central
    }
    for (.ss in 1:2) {
      for (.byDur in c(FALSE, TRUE)) {
        .p <- data.frame(id = 1, time = 0, amt = 200, ss = 0, ii = 0, evid = 1, cmt = "central", rate = 20, dur = 0)
        .q <- data.frame(id = 1, time = 0, amt = 100, ss = .ss, ii = 24, evid = 1, cmt = "central", rate = 20, dur = 0)
        if (.byDur) {
          .p$rate <- 0
          .p$dur <- 10
          .q$rate <- 0
          .q$dur <- 5
        }
        .ref <- .s(.p) + .s(.q)
        .lab <- paste0("ss=", .ss, if (.byDur) " dur" else " rate")
        expect_equal(.s(rbind(.p, .q)), .ref, tolerance = 1e-5, label = paste(.lab, "plain first"))
        expect_equal(.s(rbind(.q, .p)), .ref, tolerance = 1e-5, label = paste(.lab, "ss first"))
      }
    }
  })

  # Two co-timed lagged ss = 2 infusions at the same rate: each takes its own
  # start, not the other's.  Only the steady state before the lag is checked;
  # the profile after it is #2716
  test_that("co-timed lagged ss infusions each take their own start (#2634)", {
    m <- function() {
      ini({
        cl <- 1
        v <- 10
      })
      model({
        alag(central) <- 2
        d / dt(central) <- -cl / v * central
      })
    }
    obs <- data.frame(
      id = 1,
      time = c(0.5, 1, 1.5),
      amt = 0,
      ss = 0,
      ii = 0,
      evid = 0,
      cmt = "central",
      rate = 0
    )
    .s <- function(d) {
      rxSolve(m, rbind(d, obs), returnType = "data.frame")$central
    }
    .a <- data.frame(id = 1, time = 0, amt = 200, ss = 2, ii = 24, evid = 1, cmt = "central", rate = 20)
    .b <- transform(.a, amt = 100)
    .ref <- .s(.a) + .s(.b)
    expect_equal(.s(rbind(.a, .b)), .ref, tolerance = 1e-5)
    expect_equal(.s(rbind(.b, .a)), .ref, tolerance = 1e-5)
  })
})
