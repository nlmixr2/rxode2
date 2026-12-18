rxTest({
  # Co-timed lagged ss = 2 infusions into one compartment: each ss record pairs
  # with its own start and stop companions, so the profile is the sum of each
  # regimen solved on its own (rxode2#2619).  No infusion is running at the dose
  # time (lag + duration < ii), so no running infusion is cancelled.
  .mod <- function(kind) {
    .extra <- switch(kind, mrate = "rate(central) <- 20;", mdur = "dur(central) <- 3;", "")
    eval(parse(
      text = sprintf(
        "function() { ini({ cl <- 1; v <- 10 }); model({ alag(central) <- 2; %s d/dt(central) <- -cl/v*central }) }",
        .extra
      )
    ))
  }
  .rate <- function(kind, amt) {
    switch(kind, drate = 20, ddur = amt / 3, mrate = -1, mdur = -2)
  }
  .obs <- data.frame(
    id = 1,
    time = seq(0.5, 30, by = 0.5),
    amt = 0,
    ss = 0,
    ii = 0,
    evid = 0,
    cmt = "central",
    rate = 0
  )
  .solve <- function(m, d) {
    suppressMessages(suppressWarnings(
      rxSolve(m, rbind(d, .obs), returnType = "data.frame")$central
    ))
  }
  for (.kind in c("drate", "ddur", "mrate", "mdur")) {
    .m <- suppressMessages(.mod(.kind))
    .dose <- function(amt, ss, ii = 24) {
      data.frame(
        id = 1,
        time = 0,
        amt = amt,
        ss = ss,
        ii = ii,
        evid = 1,
        cmt = "central",
        rate = .rate(.kind, amt)
      )
    }
    .regimens <- list(
      list(c(100, 24), c(40, 24)),
      list(c(40, 24), c(100, 24)),
      list(c(100, 24), c(40, 12)),
      list(c(40, 12), c(100, 24)),
      list(c(100, 24), c(100, 24)),
      list(c(100, 24), c(40, 24), c(60, 24)),
      list(c(60, 12), c(100, 24), c(40, 24), c(100, 24))
    )
    for (.r in .regimens) {
      .lab <- paste(.kind, paste(vapply(.r, paste, character(1), collapse = "q"), collapse = "+"))
      test_that(paste("co-timed lagged ss = 2 regimens add up:", .lab), {
        .alone <- Reduce(`+`, lapply(.r, function(x) .solve(.m, .dose(x[1], 1, x[2]))))
        .all <- .solve(.m, do.call(rbind, lapply(.r, function(x) .dose(x[1], 2, x[2]))))
        expect_equal(.all, .alone, tolerance = 1e-5)
      })
    }
  }
})
