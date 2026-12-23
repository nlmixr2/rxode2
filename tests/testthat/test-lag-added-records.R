rxTest({
  test_that("lag()/lead()/first()/last() of a covariate skip records rxode2 adds", {
    obs <- c(0.5, 1.3, 2.5, 6, 6.3, 7.7, 9)
    body <- "
      l1 <- lag(wt, 1)
      l2 <- lag(wt, 2)
      n1 <- lead(wt, 1)
      fi <- first(wt)
      la <- last(wt)
      d/dt(central) <- -0.1 * central
    "
    run <- function(extra = "", rate = 0, addl = 0) {
      d <- data.frame(
        time = c(obs[1], 1, obs[-1]),
        evid = c(0, 1, rep(0, 6)),
        amt = c(0, 10, rep(0, 6)),
        rate = c(0, rate, rep(0, 6)),
        addl = c(0, addl, rep(0, 6)),
        ii = c(0, 3.2 * (addl > 0), rep(0, 6))
      )
      d$wt <- 100 + d$time
      m <- rxode2(paste(extra, body))
      r <- as.data.frame(rxSolve(m, NULL, d))
      r <- r[r$time %in% obs, c("l1", "l2", "n1", "fi", "la")] # mtime() adds a row
      rownames(r) <- NULL
      r
    }
    ref <- data.frame(
      l1 = c(NA, 101, 101.3, 102.5, 106, 106.3, 107.7),
      l2 = c(NA, 100.5, 101, 101.3, 102.5, 106, 106.3),
      n1 = c(101, 102.5, 106, 106.3, 107.7, 109, NA),
      fi = 100.5,
      la = 109
    )
    expect_equal(run(), ref) # bolus: no added record
    expect_equal(run(rate = 10 / 3.212), ref) # infusion stop at 4.212
    expect_equal(run("rate(central) <- 10 / 3.212", rate = -1), ref)
    expect_equal(run("dur(central) <- 3.212", rate = -2), ref)
    expect_equal(run(addl = 1), ref) # addl repeat at 4.2
    expect_equal(run("mtime(mt) <- 4.5"), ref)
  })
})
