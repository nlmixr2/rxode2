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

  # each splitInfusion() copy's records link (rxDoseRow) to the ss record in
  # their own compartment, and each copy takes its own start
  test_that("a split lagged ss infusion solves as its copies dosed directly (#2634)", {
    ms <- rxode2({
      splitInfusion(depot, depot, central)
      alag(depot) <- 2
      alag(central) <- 2
      d / dt(depot) <- -ka * depot
      d / dt(central) <- ka * depot - cl / v * central
    })
    mb <- rxode2({
      alag(depot) <- 2
      alag(central) <- 2
      d / dt(depot) <- -ka * depot
      d / dt(central) <- ka * depot - cl / v * central
    })
    p <- c(ka = 0.5, cl = 1, v = 10)
    obs <- data.frame(id = 1, time = seq(0.5, 30, 0.5), amt = 0, ss = 0, ii = 0, evid = 0, cmt = "central", rate = 0)
    for (.ss in 1:2) {
      .d <- data.frame(id = 1, time = 0, amt = 100, ss = .ss, ii = 24, evid = 1, cmt = "depot", rate = 20)
      .a <- rxSolve(ms, p, rbind(.d, obs), returnType = "data.frame")
      .b <- rxSolve(mb, p, rbind(.d, transform(.d, cmt = "central"), obs), returnType = "data.frame")
      expect_equal(.a$central, .b$central, tolerance = 1e-6)
      expect_equal(.a$depot, .b$depot, tolerance = 1e-6)
      .e <- etTrans(rbind(.d, obs), ms)
      .lnk <- matrix(attr(.e, "rxDoseRow"), ncol = 2, byrow = TRUE)
      .ev <- as.data.frame(.e)$EVID
      .cmt <- (.ev %% 10000) %/% 100
      expect_true(nrow(.lnk) > 0)
      expect_equal(.cmt[.lnk[, 1]], .cmt[.lnk[, 2]])
      expect_true(all(.ev[.lnk[, 2]] %% 100 %in% c(9, 19)))
    }
  })

  # each split copy's start links to the copy in its own compartment, so a
  # co-timed ss dose into one of those compartments does not take it.  Only
  # the steady state before the lag is checked; the profile after it is #2716
  test_that("a co-timed ss dose does not take a split copy's start (#2634)", {
    ms <- rxode2({
      splitInfusion(depot, depot, central)
      alag(depot) <- 2
      alag(central) <- 2
      d / dt(central) <- ka * depot - cl / v * central
      d / dt(depot) <- -ka * depot
    })
    p <- c(ka = 0.5, cl = 1, v = 10)
    obs <- data.frame(id = 1, time = c(0.5, 1, 1.5), amt = 0, ss = 0, ii = 0, evid = 0, cmt = "central", rate = 0)
    .s <- function(d) {
      rxSolve(ms, p, rbind(d, obs), returnType = "data.frame")[, c("central", "depot")]
    }
    .a <- data.frame(id = 1, time = 0, amt = 200, ss = 2, ii = 24, evid = 1, cmt = "depot", rate = 20)
    .b <- transform(.a, amt = 100, cmt = "central")
    .ref <- .s(.a) + .s(.b)
    expect_equal(.s(rbind(.a, .b)), .ref, tolerance = 1e-6)
    expect_equal(.s(rbind(.b, .a)), .ref, tolerance = 1e-6)
  })
})
