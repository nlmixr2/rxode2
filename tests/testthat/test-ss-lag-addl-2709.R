rxTest({
  # With addlDropSs = FALSE an addl repeat of a lagged ss dose keeps its ss
  # flag; its companions link to the repeat's own ss record, so co-timed
  # repeats with different ss flags solve as the same regimen written as
  # explicit rows (rxode2#2709)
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
    time = seq(0.5, 60, by = 0.5),
    amt = 0,
    ss = 0,
    ii = 0,
    evid = 0,
    cmt = "central",
    rate = 0,
    addl = 0
  )
  .solve <- function(m, d, ...) {
    suppressMessages(suppressWarnings(
      rxSolve(m, rbind(d, .obs), returnType = "data.frame", addlDropSs = FALSE, ...)$central
    ))
  }
  .explicit <- function(d) {
    do.call(
      rbind,
      lapply(seq_len(nrow(d)), function(i) {
        .r <- d[i, ]
        rbind(transform(.r, addl = 0), transform(.r, time = time + ii, addl = 0))
      })
    )
  }
  .flags <- list(c(1, 2), c(2, 1), c(3, 2), c(2, 3), c(2, 2))
  for (.kind in c("drate", "ddur", "mrate", "mdur")) {
    .m <- suppressMessages(.mod(.kind))
    .dose <- function(amt, ss) {
      data.frame(
        id = 1,
        time = 0,
        amt = amt,
        ss = ss,
        ii = 24,
        evid = 1,
        cmt = "central",
        rate = .rate(.kind, amt),
        addl = 1
      )
    }
    for (.f in .flags) {
      test_that(
        paste0("co-timed lagged ss addl repeats keep their own records: ", .kind, " ss=", paste(.f, collapse = "/")),
        {
          .d <- rbind(.dose(40, .f[1]), .dose(100, .f[2]))
          .ref <- .solve(.m, .explicit(.d))
          expect_equal(.solve(.m, .d), .ref, tolerance = 1e-5)
          expect_equal(
            .solve(.m, .d, tieOrder = "data"),
            .solve(.m, .explicit(.d), tieOrder = "data"),
            tolerance = 1e-5
          )
        }
      )
    }
  }

  test_that("each addl repeat's ss companions link to the repeat's own ss record", {
    .m <- suppressMessages(.mod("drate"))
    .d <- rbind(
      data.frame(id = 1, time = 0, amt = 40, ss = 1, ii = 24, evid = 1, cmt = "central", rate = 20, addl = 2),
      data.frame(id = 1, time = 0, amt = 100, ss = 2, ii = 24, evid = 1, cmt = "central", rate = 20, addl = 2),
      .obs
    )
    .link <- function(drop) {
      .t <- etTrans(.d, .m, addlDropSs = drop)
      .l <- matrix(attr(.t, "rxDoseRow"), ncol = 2, byrow = TRUE)
      list(t = as.data.frame(.t), l = .l)
    }
    .x <- .link(FALSE)
    .ssRec <- function(r) {
      .e <- .x$t$EVID[r] %% 100
      .e == 9 || .e == 19 || .e == 10 || .e == 20
    }
    # every linked record is an ss record of the companion's own occurrence
    expect_true(all(vapply(.x$l[, 2], .ssRec, logical(1))))
    .dt <- .x$t$TIME[.x$l[, 1]] - .x$t$TIME[.x$l[, 2]]
    expect_true(all(.dt >= 0 & .dt < 24))
    # the ss records (3 occurrences each of 2 rows) all have companions
    expect_equal(length(unique(.x$l[, 2])), 6L)
    # repeats that drop their ss flag carry no new link
    .y <- .link(TRUE)
    expect_equal(length(unique(.y$l[, 2])), 2L)
  })
})
