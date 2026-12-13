# addl repeats of a lagged modeled duration (or rate) dose whose OCC changes
# from 1 to 2 at 11 h (#1916): with addlKeepsCov the repeats carry their
# record's OCC 1, otherwise they read the OCC where they land (2).  The addl
# regimen equals the same doses written out with those OCC values.
rxTest({
  .addlModel <- function(kind) {
    if (kind == "dur") {
      function() {
        model({
          alag(depot) <- 2.7
          d <- 0.8
          if (OCC == 1) d <- 10.4
          dur(depot) <- d
          d / dt(depot) <- -depot
          d / dt(central) <- depot - 0.2 * central
        })
      }
    } else {
      function() {
        model({
          alag(depot) <- 2.7
          r <- 100 / 0.8
          if (OCC == 1) r <- 100 / 10.4
          rate(depot) <- r
          d / dt(depot) <- -depot
          d / dt(central) <- depot - 0.2 * central
        })
      }
    }
  }
  .obsT <- c(5, 11, 13, 14.5, 20, 26, 27.5, 30, 36)
  # doses at `time` with `OCC`, plus observations whose OCC is 2 from 11 h
  .addlEv <- function(rate, time, OCC, addl = 0) {
    .d <- data.frame(
      id = 1,
      time = c(time, .obsT),
      amt = c(rep(100, length(time)), rep(0, length(.obsT))),
      evid = c(rep(1, length(time)), rep(0, length(.obsT))),
      cmt = c(rep("depot", length(time)), rep("central", length(.obsT))),
      rate = c(rep(rate, length(time)), rep(0, length(.obsT))),
      addl = c(rep(addl, length(time)), rep(0, length(.obsT))),
      ii = c(rep(if (addl > 0) 12 else 0, length(time)), rep(0, length(.obsT))),
      OCC = c(OCC, ifelse(.obsT < 11, 1L, 2L))
    )
    .d[order(.d$time, -.d$evid), ]
  }
  .addlDepot <- function(m, ev, keeps, ...) {
    .s <- as.data.frame(rxSolve(
      m,
      ev,
      addDosing = FALSE,
      covsInterpolation = "locf",
      addlKeepsCov = keeps,
      ...
    ))
    .s$depot[match(.obsT, .s$time)]
  }

  for (.kind in c("dur", "rate")) {
    .m <- .addlModel(.kind)
    .rate <- if (.kind == "dur") -2 else -1
    .addl <- .addlEv(.rate, 0, 1L, addl = 2)
    for (.ctl in list(
      list(),
      list(doseAtRecord = TRUE),
      list(durAtDoseTime = TRUE, rateAtDoseTime = TRUE)
    )) {
      for (.keeps in c(TRUE, FALSE)) {
        test_that(
          paste0(
            "lagged modeled ",
            .kind,
            " addl repeats, addlKeepsCov=",
            .keeps,
            if (length(.ctl)) paste0(" ", names(.ctl)[1]) else ""
          ),
          {
            .occ <- if (.keeps) c(1L, 1L, 1L) else c(1L, 2L, 2L)
            .a <- do.call(.addlDepot, c(list(.m, .addl, .keeps), .ctl))
            .e <- do.call(
              .addlDepot,
              c(list(.m, .addlEv(.rate, c(0, 12, 24), .occ), .keeps), .ctl)
            )
            expect_equal(.a, .e, tolerance = 1e-4)
            if (length(.ctl) == 2) {
              # the input is fixed at the dose: an exact profile
              .d <- ifelse(.occ == 1L, 10.4, 0.8)
              expect_equal(
                .a,
                .depotExact(.obsT, c(0, 12, 24) + 2.7, .d),
                tolerance = 1e-4
              )
            }
          }
        )
      }
    }
  }
})
