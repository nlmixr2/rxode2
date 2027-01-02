rxTest({
  # Co-timed lagged ss = 2 regimens into one compartment with a modeled rate()
  # or dur() and alag() longer than ii: the later record cancels the infusions
  # that started before its own record, not before its lagged start, so the
  # earlier regimen's pushed starts of the earlier intervals are kept (#2725).
  .mod <- function(lag, extra) {
    eval(parse(
      text = sprintf(
        "function() { ini({ cl <- 1; v <- 10 }); model({ alag(central) <- %s; %s d/dt(central) <- -cl/v*central }) }",
        lag,
        extra
      )
    ))
  }
  .obs <- data.frame(
    id = 1,
    time = seq(0.5, 60, by = 0.5),
    amt = 0,
    ss = 0,
    ii = 0,
    evid = 0,
    cmt = "central",
    rate = 0
  )
  .dose <- function(amt, ii, rate) {
    data.frame(
      id = 1,
      time = 0,
      amt = amt,
      ss = 2,
      ii = ii,
      evid = 1,
      cmt = "central",
      rate = rate
    )
  }
  .solve <- function(m, d, tie) {
    suppressMessages(suppressWarnings(
      rxSolve(m, rbind(d, .obs), returnType = "data.frame", tieOrder = tie)$central
    ))
  }
  .cases <- list(
    "dur()" = list(extra = "dur(central) <- 3;", rate = -2),
    "rate()" = list(extra = "rate(central) <- 20;", rate = -1),
    "data rate" = list(extra = "", rate = 20)
  )
  for (.lag in c(2, 30, 50)) {
    for (.n in names(.cases)) {
      test_that(paste0("co-timed lagged ss = 2 twins with ", .n, " add up, alag ", .lag), {
        .m <- suppressMessages(.mod(.lag, .cases[[.n]]$extra))
        for (.amt in list(c(100, 40), c(100, 100))) {
          .a <- .dose(.amt[1], 24, .cases[[.n]]$rate)
          .b <- .dose(.amt[2], 12, .cases[[.n]]$rate)
          for (.tie in c("evid", "data")) {
            .alone <- .solve(.m, transform(.a, ss = 1), .tie) +
              .solve(.m, transform(.b, ss = 1), .tie)
            for (.d in list(rbind(.a, .b), rbind(.b, .a))) {
              .r <- .solve(.m, .d, .tie)
              expect_false(anyNA(.r))
              expect_equal(.r, .alone, tolerance = 1e-5)
            }
          }
        }
      })
    }
  }
})
