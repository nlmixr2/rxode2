rxTest({
  # f() reading a covariate, with a modeled alag(), for the other ways a dose
  # arrives: steady state, replace/multiply (evid 5/6), a dose the model pushes
  # with evid_(), a model with mtime(), and several subjects solved in parallel
  .ev0 <- function(...) {
    .ev <- data.frame(
      time = c(0, 1, 2, 2.5, 4.5, 6.5, 8, 9.5, 12.5, 14),
      evid = c(1, rep(0, 9)),
      amt = c(320, rep(0, 9)),
      ii = c(4, rep(0, 9)),
      addl = c(1, rep(0, 9)),
      ss = 0,
      cmt = c("depot", rep(NA, 9)),
      id = 1L
    )
    .a <- list(...)
    for (.n in names(.a)) {
      .ev[[.n]][1] <- .a[[.n]]
    }
    .ev$WT <- .esCovWt(.ev$time)
    .ev
  }
  .ob <- c(1, 2, 2.5, 4.5, 6.5, 8, 9.5, 12.5, 14)
  .base <- "d/dt(depot) = -exp(lka)*depot
d/dt(central) = exp(lka)*depot - exp(lcl-lv)*central
f(depot) = exp(tf + b*WT/100)
alag(depot) = exp(tl)\n"
  .p <- c(lka = log(1.2), lcl = log(3), lv = log(30), tf = 0.1, b = 1, tl = log(3))
  .cs <- c("tf", "b", "tl")
  .chk <- function(txt, ev, p, lab, ...) {
    for (.ci in c("locf", "linear")) {
      .e <- .esCovFirst(txt, ev, p, .cs, .ob, covsInterpolation = .ci, ...)
      expect_lt(max(.e), 1e-6, label = paste(lab, .ci))
    }
  }

  test_that("a steady-state bolus", {
    .chk(.base, .ev0(ss = 1, addl = 0, ii = 6), .p, "ss")
  })

  test_that("replace and multiply doses (evid 5, 6)", {
    for (.evid in c(5, 6)) {
      .ev <- .ev0(addl = 0)
      .r <- .ev[1, ]
      .r$time <- 0.5
      .r$evid <- .evid
      .r$amt <- if (.evid == 5) 100 else 1.5
      .r$WT <- .esCovWt(0.5)
      .ev <- rbind(.ev, .r)
      .chk(.base, .ev[order(.ev$time), ], .p, paste("evid", .evid))
    }
  })

  test_that("a dose pushed by the model with evid_()", {
    .ev <- .ev0(addl = 0)
    .r <- .ev[2, ]
    .r$time <- 4.1
    .r$WT <- .esCovWt(4.1)
    .ev <- rbind(.ev, .r)
    .chk(
      paste0(.base, "if (t >= 4 && t < 4.4) evid_(5.2, 1, 200, 1, 0, 0, 0, 0)\n"),
      .ev[order(.ev$time), ],
      .p,
      "pushed"
    )
  })

  test_that("a model with mtime()", {
    .txt <- paste0(.base, "mtime(t1) = exp(tm)\n")
    .pm <- c(.p, tm = log(5.5))
    .chk(.txt, .ev0(), .pm, "mtime")
    # mtime() moves only its own row: at the data times its column is 0
    .s <- as.data.frame(rxSolve(rxode2(.txt, calcSens = "tm"), .pm, .ev0()))
    expect_true(all(.s$rx__sens_central_BY_tm__[.s$time %in% .ob] == 0))
  })

  test_that("two subjects with different covariates, one and two threads", {
    .ev2 <- .ev0()
    .ev2$id <- 2L
    .ev2$WT <- 50 + 5 * .ev2$time
    for (.cores in 1:2) {
      .chk(.base, rbind(.ev0(), .ev2), .p, paste("cores", .cores), cores = .cores)
    }
  })
})
