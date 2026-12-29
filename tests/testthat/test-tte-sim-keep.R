rxTest({
  # the data value in effect at each output time of a subject
  .inEffect <- function(s, d, col, nocb = FALSE) {
    vapply(
      seq_len(nrow(s)),
      function(i) {
        .d <- d[d$id == s$id[i], ]
        .w <- if (nocb) which(.d$time >= s$time[i])[1] else utils::tail(which(.d$time <= s$time[i]), 1)
        .d[[col]][.w]
      },
      d[[col]][1]
    )
  }

  .one <- function() {
    ini({
      tlam <- log(0.05)
    })
    model({
      lam <- exp(tlam)
      ev ~ tte(lam, maxEventNumber = 1)
    })
  }

  .many <- function() {
    ini({
      tlam <- log(0.3)
    })
    model({
      lam <- exp(tlam)
      ev ~ tte(lam)
    })
  }

  .tv <- data.frame(id = rep(1:20, each = 4), time = c(0, 5, 10, 20), evid = 0)
  .tv$per <- seq_len(nrow(.tv)) + 0.5

  test_that("tte() simulations return the keep columns with their types (#3106)", {
    .d <- data.frame(id = rep(1:3, each = 2), time = c(0, 30), evid = 0)
    .d$group <- .d$id * 10
    .d$lab <- c("a", "b", "c")[.d$id]
    .d$fac <- factor(.d$lab, levels = c("c", "b", "a"))
    .d$int <- .d$id * 2L
    .d$lgl <- .d$id == 2
    .keep <- c("group", "lab", "fac", "int", "lgl")
    .s <- withr::with_seed(1, rxSolve(.one(), .d, keep = .keep, returnType = "data.frame"))
    expect_equal(nrow(.s), 6L)
    for (.k in .keep) {
      expect_identical(.s[[.k]], .d[[.k]][match(.s$id, .d$id)])
    }
  })

  test_that("a time-varying keep column follows the simulated event times (#3106)", {
    for (.i in c("na", "locf", "nocb")) {
      .s <- withr::with_seed(2, rxSolve(.many(), .tv, keep = "per", keepInterpolation = .i, returnType = "data.frame"))
      expect_true(sum(.s$sim) > 20)
      expect_equal(.s$per, .inEffect(.s, .tv, "per", nocb = .i == "nocb"))
    }
  })

  test_that("a missing keep value is filled from the subject's other records only (#3106)", {
    .d <- .tv[.tv$id <= 3, ]
    .d$per[.d$id == 1 & .d$time < 10] <- NA
    .d$per[.d$id == 2] <- NA
    .s <- withr::with_seed(2, rxSolve(.many(), .d, keep = "per", returnType = "data.frame"))
    expect_equal(unique(.s$per[.s$id == 1 & .s$time < 20]), 3.5)
    expect_true(all(is.na(.s$per[.s$id == 2])))
    expect_false(anyNA(.s$per[.s$id == 3]))
  })

  test_that("interval-censored rows keep the value at the interval end (#3106)", {
    f <- function() {
      ini({
        tlam <- log(0.3)
      })
      model({
        lam <- exp(tlam)
        ev ~ tte(lam, eventType = "intervalCensored", intervalLength = 4)
      })
    }
    .s <- withr::with_seed(3, rxSolve(f(), .tv, keep = "per", returnType = "data.frame"))
    expect_setequal(.s$time, seq(0, 20, by = 4))
    expect_equal(.s$per, .inEffect(.s, .tv, "per"))
  })

  test_that("the other endpoint's records and the tte() records keep their values (#3106)", {
    f <- function() {
      ini({
        tcl <- log(4)
        tv <- log(40)
        eta.cl ~ 0.1
        add.sd <- 0.1
        lambda <- 0.05
      })
      model({
        cl <- exp(tcl + eta.cl)
        v <- exp(tv)
        d/dt(central) <- -cl / v * central
        cp <- central / v
        haz <- lambda * exp(0.1 * cp)
        cp ~ add(add.sd)
        ev ~ tte(haz, maxEventNumber = 2)
      })
    }
    .d <- do.call(
      rbind,
      lapply(1:20, function(i) {
        data.frame(
          id = i,
          time = c(0, seq(0, 48, by = 6), 0, 48),
          evid = c(1, rep(0, 11)),
          amt = c(100, rep(0, 11)),
          cmt = c("central", rep("cp", 9), "ev", "ev")
        )
      })
    )
    .d$wt <- .d$id * 100 + .d$time
    .d$arm <- c("a", "b")[.d$id %% 2 + 1]
    .sim <- function(cores) {
      withr::with_seed(4, rxSolve(f(), .d, keep = c("wt", "arm"), cores = cores, nStud = 2, returnType = "data.frame"))
    }
    .s <- .sim(1)
    expect_true(sum(.s$CMT == max(.s$CMT) & .s$sim == 1) > 10)
    expect_equal(.s$arm, c("a", "b")[.s$id %% 2 + 1])
    expect_equal(.s$wt, .s$id * 100 + 6 * (.s$time %/% 6))
    expect_identical(.sim(2)$wt, .s$wt)
  })
})
