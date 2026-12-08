rxTest({
  # tend(): the largest time among the current subject's records (#2136)
  .mod <- function() {
    model({
      d / dt(depot) <- -ka * depot
      d / dt(cen) <- ka * depot - cl / v * cen
      te <- tend()
      frac <- t / tend()
    })
  }
  .p <- c(ka = 1, cl = 1, v = 10)
  .teById <- function(s) {
    .s <- as.data.frame(s)
    if (!"id" %in% names(.s)) {
      .s$id <- 1L
    }
    vapply(
      split(.s$te, .s$id),
      function(x) {
        expect_equal(length(unique(x)), 1L)
        x[1]
      },
      numeric(1)
    )
  }

  test_that("tend() is the last record time of a single subject", {
    s <- rxSolve(.mod, et(amt = 100) |> et(seq(0, 24, 4)), .p)
    expect_true(all(s$te == 24))
    expect_equal(s$frac, s$time / 24)
  })

  test_that("tend() skips the hidden start record of a negative timeline", {
    s <- suppressWarnings(rxSolve(.mod, et(c(-4, -1)), .p))
    expect_true(all(s$te == -1))
  })

  test_that("tend() is per subject with unequal final times", {
    .ev <- rbind(
      data.frame(id = 1, time = c(0, 0, 4, 12), amt = c(100, 0, 0, 0), evid = c(1, 0, 0, 0)),
      data.frame(id = 2, time = c(0, 0, 8, 36), amt = c(100, 0, 0, 0), evid = c(1, 0, 0, 0)),
      data.frame(id = 3, time = c(0, 0, 2), amt = c(100, 0, 0), evid = c(1, 0, 0))
    )
    .ev$cmt <- ifelse(.ev$evid == 1, "depot", "cen")
    s1 <- rxSolve(.mod, .ev, .p, cores = 1)
    expect_equal(unname(.teById(s1)), c(12, 36, 2))
    s2 <- rxSolve(.mod, .ev, .p, cores = 2)
    expect_equal(.teById(s2), .teById(s1))
  })

  test_that("tend() counts addl repeats, infusion stops and evid=2/3 records", {
    # addl repeats past the last observation are records
    s <- rxSolve(.mod, et(amt = 100, ii = 12, addl = 3) |> et(0:24), .p)
    expect_true(all(s$te == 36))
    # a fixed-rate infusion ends at 30
    s <- rxSolve(.mod, et(amt = 100, rate = 10, time = 20) |> et(0:24), .p)
    expect_true(all(s$te == 30))
    # an evid=2 record
    s <- rxSolve(.mod, et(amt = 100) |> et(0:24) |> et(time = 40, evid = 2), .p)
    expect_true(all(s$te == 40))
    # an evid=3 reset
    s <- rxSolve(.mod, et(amt = 100) |> et(0:24) |> et(time = 30, evid = 3, cmt = "depot"), .p)
    expect_true(all(s$te == 30))
  })

  test_that("tend() ignores the stop time of a modeled duration", {
    .modDur <- function() {
      model({
        d / dt(depot) <- -ka * depot
        d / dt(cen) <- ka * depot - cl / v * cen
        dur(depot) <- 100
        te <- tend()
      })
    }
    s <- rxSolve(.modDur, et(amt = 100, rate = -2) |> et(0:24), .p)
    expect_true(all(s$te == 24))
  })

  test_that("a variable named tend still works beside tend()", {
    .m <- rxode2({
      tend <- 3
      te <- tend()
      x <- tend + te
    })
    s <- rxSolve(.m, et(0:5))
    expect_equal(s$x, rep(8, 6))
  })

  test_that("tend() is set before initial conditions and model times", {
    .m <- rxode2({
      d / dt(a) <- 0
      a(0) <- tend()
      mtime(tm) <- tend() / 2
      te <- tend()
    })
    s <- rxSolve(.m, et(c(0, 24)))
    expect_true(all(s$a == 24))
    expect_true(all(s$tm == 12))
  })

  test_that("tend() keeps the solve-pass value when tte() re-times records", {
    .f <- function() {
      ini({
        lambda <- 0.5
      })
      model({
        haz <- lambda
        te <- tend()
        ev ~ tte(haz, maxEventNumber = 1)
      })
    }
    .s <- withr::with_seed(1, as.data.frame(rxSolve(.f(), et(c(0, 30)) |> et(id = 1:20))))
    expect_true(any(.s$time < 30 & .s$sim == 1))
    expect_true(all(.s$te == 30))
  })

  test_that("a plain variable named tend still loads into symengine", {
    expect_error(rxS("tend <- 3\nx <- tend*k", TRUE), NA)
    expect_error(rxS("d/dt(tend) = -k*tend\ntend(0) = exp(li)", TRUE), NA)
  })

  test_that("tend() rejects arguments", {
    expect_error(rxode2("a <- tend(1)"))
  })

  test_that("tend() round-trips symengine and has zero derivative", {
    expect_equal(rxToSE("tend()"), "tend()")
    expect_equal(rxFromSE("tend()"), "tend()")
    expect_equal(rxFromSE("Derivative(tend(NaN), k)"), "0")
    .txt <- "d/dt(center) = -k*center*(1 + t/tend())\ncenter(0) = 10"
    .s <- rxS(rxGetModel(.txt), TRUE, promoteLinSens = FALSE)
    invisible(.rxJacobian(.s, c("center", "k")))
    .sens <- .rxSens(.s, "k")
    expect_false(any(grepl("Derivative|Subs", .sens)))
    .m <- rxode2(paste(c(.txt, .sens), collapse = "\n"))
    .ev <- et(seq(0, 10, 0.5))
    .f <- function(k) rxSolve(.m, .ev, c(k = k))
    s <- .f(0.1)
    .sn <- "rx__sens_center_BY_k__"
    expect_true(all(is.finite(s[[.sn]])))
    .h <- 1e-6
    .fd <- (.f(0.1 + .h)$center - .f(0.1 - .h)$center) / (2 * .h)
    expect_equal(s[[.sn]], .fd, tolerance = 1e-5)
  })
})
