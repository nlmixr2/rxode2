rxTest({
  test_that("an addl repeat's infusion stop has no covariates, as a written out dose's (#3062)", {
    base <- "d/dt(dep)=-1.1*dep\nd/dt(cen)=1.1*dep-0.2*(wt/70)*cen\nf(dep)=exp(p1+0.5*wt/70)\n"
    d <- data.frame(
      time = c(0, 5, 8, 11),
      evid = c(1, 0, 0, 0),
      amt = c(100, 0, 0, 0),
      rate = c(55, 0, 0, 0),
      addl = c(1, 0, 0, 0),
      ii = c(4.17, 0, 0, 0),
      cmt = 1,
      wt = c(50, 70, 70, 60)
    )
    h <- data.frame(
      time = c(0, 4.17, 5, 8, 11),
      evid = c(1, 1, 0, 0, 0),
      amt = c(100, 100, 0, 0, 0),
      rate = c(55, 55, 0, 0, 0),
      cmt = 1,
      wt = c(50, 50, 70, 70, 60)
    )
    for (case in list(list("", 55), list("rate(dep)=55", -1), list("alag(dep)=0.3", 55))) {
      m <- rxode2(paste0(base, case[[1]]), calcSens = "p1")
      d$rate[1] <- case[[2]]
      h$rate[1:2] <- case[[2]]
      for (ci in c("locf", "nocb", "linear")) {
        s <- function(p, x = d) {
          rxSolve(m, c(p1 = p), x, addlKeepsCov = TRUE, covsInterpolation = ci, atol = 1e-12, rtol = 1e-12)
        }
        a <- s(0.1)
        info <- paste(case[[1]], ci)
        expect_equal(a$cen, s(0.1, h)$cen, tolerance = 1e-8, info = info)
        fd <- (s(0.1001)$cen - s(0.0999)$cen) / 2e-4
        expect_equal(a$rx__sens_cen_BY_p1__, fd, tolerance = 1e-6, info = info)
      }
    }
  })
})
