rxTest({
  test_that("lag0() in a steady-state infusion counts from the dose record (#3063)", {
    a <- "cl <- 2*(lag0(wt)/70 + 0.2)\nv <- 10\n"
    ode <- rxode2(paste0(a, "d/dt(dep) <- -1.1*dep\nd/dt(cen) <- 1.1*dep - cl/v*cen\ncp <- cen/v"))
    lin <- rxode2(paste0(a, "ka <- 1.1\ncp <- linCmt()"))
    d <- data.frame(
      time = c(0, 0.5, 0.9, 2.2),
      evid = c(0, 1, 0, 0),
      amt = c(0, 100, 0, 0),
      rate = c(0, 45, 0, 0),
      ii = c(0, 7, 0, 0),
      ss = c(0, 1, 0, 0),
      wt = c(60, 67, 82, 92)
    )
    # without and with a record before the dose; the stop (at 2.72) sorts last
    for (dat in list(d[-1, ], d)) {
      for (meth in c("liblsoda", "dop853")) {
        s <- rxSolve(ode, NULL, dat, method = meth, atol = 1e-11, rtol = 1e-11, returnType = "data.frame")
        r <- rxSolve(lin, NULL, dat, returnType = "data.frame")
        i <- which(s$time == 0.9)
        expect_equal(s$cp[i], r$cp[i], tolerance = 1e-6, info = paste(meth, nrow(dat)))
      }
    }
  })

  test_that("lag() and lag0() in a lagged steady-state infusion count from the dose record (#3063)", {
    d <- data.frame(
      time = c(0, 3, 6, 6.000001, 8, 30),
      evid = c(0, 0, 1, 0, 0, 0),
      amt = c(0, 0, 100, 0, 0, 0),
      ii = c(0, 0, 12, 0, 0, 0),
      ss = c(0, 0, 1, 0, 0, 0),
      cmt = 1,
      wt = c(40, 30, 90, 55, 65, 75)
    )
    # the value at the dose record, as a column of its own
    d$x_lag0 <- d$x_lag <- c(0, d$wt[-6])
    mk <- function(read, mod, lin) {
      a <- paste0(
        "lw <- ",
        read,
        "\nif (is.na(lw)) lw <- 0\ncl <- 0.2 + lw/50\nv <- 10\n",
        mod,
        "(central) <- p\nalag(central) <- 1\n"
      )
      rxode2(paste0(a, if (lin) "cp <- linCmt()" else "d/dt(central) <- -cl/v*central\ncp <- central/v"))
    }
    cp <- function(m, dat, p, rate) {
      dat$rate <- rate
      s <- rxSolve(m, c(p = p), dat, covsInterpolation = "nocb", atol = 1e-11, rtol = 1e-11, returnType = "data.frame")
      s$cp[abs(s$time - 6.000001) < 1e-8]
    }
    for (mod in c("dur", "rate")) {
      for (lin in c(FALSE, TRUE)) {
        for (f in c("lag0", "lag")) {
          m <- mk(paste0(f, "(wt)"), mod, lin)
          ref <- mk(paste0("x_", f), mod, lin)
          # shorter than, equal to and longer than the dosing interval
          for (len in c(3, 12, 17)) {
            p <- if (mod == "dur") len else 100 / len
            rate <- if (mod == "dur") -2 else -1
            for (ss in 1:2) {
              d$ss[3] <- ss
              expect_equal(cp(m, d, p, rate), cp(ref, d, p, rate), tolerance = 1e-6, info = paste(mod, lin, f, len, ss))
            }
          }
        }
      }
    }
  })
})
