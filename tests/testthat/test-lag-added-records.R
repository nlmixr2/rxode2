rxTest({
  test_that("lag()/lead()/first()/last() count data records, not records rxode2 adds", {
    obs <- c(0.5, 1.3, 2.5, 6, 6.3, 7.7, 9)
    body <- "
      l1 <- lag(wt, 1)
      l2 <- lag(wt, 2)
      n1 <- lead(wt, 1)
      n2 <- lead(wt, 2)
      fi <- first(wt)
      la <- last(wt)
      tl <- lag(t, 1)
      s <- diff(wt) / diff(t)
      d/dt(central) <- -0.1 * central
    "
    run <- function(extra = "", rate = 0, addl = 0, turnOn = FALSE, ...) {
      d <- data.frame(
        id = 1,
        time = c(obs[1], 1, obs[-1]),
        evid = c(0, 1, rep(0, 6)),
        amt = c(0, 10, rep(0, 6)),
        rate = c(0, rate, rep(0, 6)),
        addl = c(0, addl, rep(0, 6)),
        ii = c(0, 3.2 * (addl > 0), rep(0, 6)),
        cmt = "central"
      )
      if (turnOn) {
        d$evid[2] <- 2
        d$amt[2] <- 0
      }
      d$wt <- 100 + d$time
      d2 <- d
      d2$id <- 2
      d2$wt <- d2$wt + 100
      m <- rxode2(paste(extra, body))
      r <- as.data.frame(rxSolve(m, NULL, rbind(d, d2), returnType = "data.frame", ...))
      r <- r[r$time %in% obs, c("l1", "l2", "n1", "n2", "fi", "la", "tl", "s")] # mtime() adds a row
      rownames(r) <- NULL
      r
    }
    one <- data.frame(
      l1 = c(NA, 101, 101.3, 102.5, 106, 106.3, 107.7),
      l2 = c(NA, 100.5, 101, 101.3, 102.5, 106, 106.3),
      n1 = c(101, 102.5, 106, 106.3, 107.7, 109, NA),
      n2 = c(101.3, 106, 106.3, 107.7, 109, NA, NA),
      fi = 100.5,
      la = 109,
      tl = c(NA, 1, 1.3, 2.5, 6, 6.3, 7.7),
      s = c(NA, 1, 1, 1, 1, 1, 1)
    )
    two <- one
    for (v in c("l1", "l2", "n1", "n2", "fi", "la")) {
      two[[v]] <- two[[v]] + 100
    }
    ref <- rbind(one, two)
    expect_equal(run(), ref) # bolus: no added record
    expect_equal(run(rate = 10 / 3.212), ref) # infusion stop at 4.212
    expect_equal(run("rate(central) <- 10 / 3.212", rate = -1), ref)
    expect_equal(run("dur(central) <- 3.212", rate = -2), ref)
    expect_equal(run(addl = 1), ref) # addl repeat at 4.2
    expect_equal(run(addl = 1, addlKeepsCov = TRUE), ref)
    expect_equal(run("mtime(mt) <- 4.5"), ref)
    expect_equal(run("alag(central) <- 0.8"), ref)
    expect_equal(run(turnOn = TRUE), ref)
  })

  test_that("a data record with a missing covariate still counts", {
    d <- data.frame(time = 0:5, evid = 0, wt = c(70, 71, NA, 73, 74, 75))
    m <- rxode2("
      l2 <- lag(wt, 2)
      l3 <- lag(wt, 3)
      n2 <- lead(wt, 2)
      d/dt(central) <- -0.1 * central
    ")
    r <- as.data.frame(rxSolve(m, NULL, d))
    expect_equal(r$l2, c(NA, NA, 70, 71, NA, 73))
    expect_equal(r$l3, c(NA, NA, NA, 70, 71, NA))
    expect_equal(r$n2, c(NA, 73, 74, 75, NA, NA))
  })

  test_that("lead() in d/dt() reads the record that ends the interval", {
    m <- rxode2("
      n1 <- lead(wt, 1)
      d/dt(central) <- -0.1 * central
      d/dt(auc) <- lead0(wt, 1)
    ")
    d <- data.frame(time = c(0, 1, 2.5, 6, 7), evid = c(0, 1, 0, 0, 0), amt = c(0, 10, 0, 0, 0))
    d$wt <- 100 + d$time
    bolus <- rxSolve(m, NULL, d, method = "dop853", returnType = "data.frame")
    d$rate <- c(0, 10 / 3.212, 0, 0, 0)
    inf <- rxSolve(m, NULL, d, method = "dop853", returnType = "data.frame")
    expect_equal(inf$auc, bolus$auc, tolerance = 1e-6)
  })
})
