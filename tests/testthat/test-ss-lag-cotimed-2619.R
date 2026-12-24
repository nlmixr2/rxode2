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
  .solve <- function(m, d, ...) {
    suppressMessages(suppressWarnings(
      rxSolve(m, rbind(d, .obs), returnType = "data.frame", ...)$central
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
      list(c(100, 24), c(100, 12)),
      list(c(100, 24), c(40, 24), c(60, 24)),
      list(c(60, 12), c(100, 24), c(40, 24), c(100, 24))
    )
    for (.r in .regimens) {
      .lab <- paste(.kind, paste(vapply(.r, paste, character(1), collapse = "q"), collapse = "+"))
      test_that(paste("co-timed lagged ss = 2 regimens add up:", .lab), {
        .alone <- Reduce(`+`, lapply(.r, function(x) .solve(.m, .dose(x[1], 1, x[2]))))
        .all <- .solve(.m, do.call(rbind, lapply(.r, function(x) .dose(x[1], 2, x[2]))))
        expect_equal(.all, .alone, tolerance = 1e-5)
        # with tieOrder = "data" each record's companions follow it
        .data <- .solve(
          .m,
          do.call(rbind, lapply(.r, function(x) .dose(x[1], 2, x[2]))),
          tieOrder = "data"
        )
        expect_equal(.data, .alone, tolerance = 1e-5)
      })
    }
    # A co-timed ss = 1 or ss = 3 record resets the system and cancels the
    # pending lagged arrivals; its records sort after an ss = 2 record's, while
    # the companions keep the data order, so each must still find its own
    test_that(paste("co-timed lagged ss = 1/2/3 regimens keep their own records:", .kind), {
      .a <- .solve(.m, .dose(100, 1))
      .b <- .solve(.m, .dose(40, 1))
      expect_equal(.solve(.m, rbind(.dose(100, 1), .dose(40, 2))), .a, tolerance = 1e-5)
      expect_equal(.solve(.m, rbind(.dose(40, 2), .dose(100, 1))), .a, tolerance = 1e-5)
      expect_equal(.solve(.m, rbind(.dose(100, 3), .dose(40, 2))), .a, tolerance = 1e-5)
      expect_equal(.solve(.m, rbind(.dose(40, 2), .dose(100, 3))), .a, tolerance = 1e-5)
      expect_equal(.solve(.m, rbind(.dose(100, 1), .dose(40, 1))), .b, tolerance = 1e-5)
      expect_equal(.solve(.m, rbind(.dose(40, 1), .dose(100, 1))), .a, tolerance = 1e-5)
      expect_equal(
        .solve(.m, rbind(.dose(100, 1), .dose(40, 2)), tieOrder = "data"),
        .a + .b,
        tolerance = 1e-5
      )
    })
  }
  # a lagged ss record next to records with no link (hand-encoded classic
  # evids) or to a plain lagged infusion at the same rate keeps its own records
  # (#2619, #2634)
  test_that("lagged ss records keep their own records next to unlinked or plain records", {
    .m <- function() {
      ini({
        cl <- 1
        v <- 10
      })
      model({
        alag(central) <- 2
        d / dt(central) <- -cl / v * central
      })
    }
    .row <- function(time, evid, amt, ss = 0, ii = 0, rate = 0) {
      data.frame(
        id = 1,
        time = time,
        amt = amt,
        ss = ss,
        ii = ii,
        evid = evid,
        cmt = "central",
        rate = rate
      )
    }
    .y <- rbind(
      .row(0, 10109, 20, ii = 24),
      .row(0, 10108, -20, ii = 24),
      .row(0, 10101, 20),
      .row(5, 10101, -20)
    )
    .yAlone <- .solve(.m, .row(0, 1, 100, 1, 24, 20))
    expect_equal(.solve(.m, .y), .yAlone, tolerance = 1e-5)
    expect_equal(.solve(.m, rbind(.y, .row(0, 1, 40, 2, 24, 20))), .yAlone, tolerance = 1e-5)
    .a <- .row(0, 1, 100, 2, 24, 20)
    .p <- .row(0, 1, 60, 0, 0, 20)
    .b <- .row(0, 1, 40, 2, 24, 20)
    .sum <- .solve(.m, transform(.a, ss = 1)) + .solve(.m, .p) + .solve(.m, transform(.b, ss = 1))
    expect_equal(.solve(.m, rbind(.a, .p, .b)), .sum, tolerance = 1e-5)
    expect_equal(.solve(.m, rbind(.p, .a, .b)), .sum, tolerance = 1e-5)
    expect_equal(.solve(.m, rbind(.p, .a)), .solve(.m, transform(.a, ss = 1)) + .solve(.m, .p), tolerance = 1e-5)
    # hand-encoded twins around a plain infusion, in data order
    .h <- function(stopTime) {
      rbind(
        .row(0, 10119, 20, ii = 24),
        .row(0, 10108, -20, ii = 24),
        .row(0, 10101, 20),
        .row(stopTime, 10101, -20)
      )
    }
    expect_equal(
      .solve(.m, rbind(.h(5), .p, .h(2)), tieOrder = "data"),
      .solve(.m, .h(5)) + .solve(.m, .p) + .solve(.m, .h(2)),
      tolerance = 1e-5
    )
  })
  # splitInfusion() copies a lagged ss row into each compartment; each copy
  # keeps its own records, as separate doses into each compartment do
  for (.kind in c("drate", "mrate")) {
    .rl <- if (.kind == "mrate") "rate(depot) <- 20; rate(central) <- 20;" else ""
    .split <- function(split) {
      eval(parse(
        text = sprintf(
          "function() { ini({ ka <- 0.5; cl <- 1; v <- 10 }); model({ %s alag(depot) <- 2; alag(central) <- 2; %s d/dt(depot) <- -ka*depot; d/dt(central) <- ka*depot - cl/v*central }) }",
          if (split) "splitInfusion(depot, depot, central);" else "",
          .rl
        )
      ))
    }
    .dd <- function(cmt) {
      data.frame(
        id = 1,
        time = 0,
        amt = 100,
        ss = 2,
        ii = 24,
        evid = 1,
        cmt = cmt,
        rate = if (.kind == "mrate") -1 else 20
      )
    }
    .o <- data.frame(
      id = 1,
      time = seq(1, 30, 1),
      amt = 0,
      ss = 0,
      ii = 0,
      evid = 0,
      cmt = "central",
      rate = 0
    )
    test_that(paste("splitInfusion() copies of a lagged ss record keep their own records:", .kind), {
      .ms <- suppressMessages(.split(TRUE))
      .m <- suppressMessages(.split(FALSE))
      for (.n in 1:2) {
        .x <- suppressMessages(rxSolve(
          .ms,
          rbind(do.call(rbind, rep(list(.dd("depot")), .n)), .o),
          returnType = "data.frame"
        ))
        .y <- suppressMessages(rxSolve(
          .m,
          rbind(do.call(rbind, rep(list(.dd("depot"), .dd("central")), .n)), .o),
          returnType = "data.frame"
        ))
        expect_equal(.x$depot, .y$depot, tolerance = 1e-6)
        expect_equal(.x$central, .y$central, tolerance = 1e-6)
      }
      # with a co-timed ss dose into one of the copies' compartments, in both
      # tie orders
      for (.to in c("evid", "data")) {
        .x <- suppressMessages(rxSolve(
          .ms,
          rbind(.dd("central"), .dd("depot"), .dd("depot"), .o),
          returnType = "data.frame",
          tieOrder = .to
        ))
        .y <- suppressMessages(rxSolve(
          .m,
          rbind(.dd("central"), .dd("depot"), .dd("central"), .dd("depot"), .dd("central"), .o),
          returnType = "data.frame",
          tieOrder = .to
        ))
        expect_equal(.x$depot, .y$depot, tolerance = 1e-6)
        expect_equal(.x$central, .y$central, tolerance = 1e-6)
      }
    })
    test_that(paste("splitInfusion() copies with mixed ss flags keep their own records:", .kind), {
      .ms <- suppressMessages(.split(TRUE))
      .m <- suppressMessages(.split(FALSE))
      .d <- function(cmt, amt, ss) transform(.dd(cmt), amt = amt, ss = ss)
      .cases <- list(
        list(
          rbind(.d("depot", 100, 1), .d("depot", 40, 2)),
          rbind(.d("depot", 100, 1), .d("central", 100, 1), .d("depot", 40, 2), .d("central", 40, 2))
        ),
        list(
          rbind(.d("depot", 40, 2), .d("depot", 100, 1)),
          rbind(.d("depot", 40, 2), .d("central", 40, 2), .d("depot", 100, 1), .d("central", 100, 1))
        ),
        list(
          rbind(.d("depot", 100, 1), .d("central", 40, 2)),
          rbind(.d("depot", 100, 1), .d("central", 100, 1), .d("central", 40, 2))
        ),
        list(
          rbind(.d("depot", 100, 2), .d("depot", 100, 1)),
          rbind(.d("depot", 100, 2), .d("central", 100, 2), .d("depot", 100, 1), .d("central", 100, 1))
        )
      )
      for (.c in .cases) {
        for (.to in c("evid", "data")) {
          .x <- suppressMessages(suppressWarnings(rxSolve(
            .ms,
            rbind(.c[[1]], .o),
            returnType = "data.frame",
            tieOrder = .to
          )))
          .y <- suppressMessages(suppressWarnings(rxSolve(
            .m,
            rbind(.c[[2]], .o),
            returnType = "data.frame",
            tieOrder = .to
          )))
          expect_equal(.x$depot, .y$depot, tolerance = 1e-6)
          expect_equal(.x$central, .y$central, tolerance = 1e-6)
        }
      }
    })
  }
})
