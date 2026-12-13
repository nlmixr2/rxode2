# A lagged dose with a modeled duration (or rate) reads its own record's
# covariates during the solve, even when its record falls inside the previous
# dose's zero-order input and the lag has moved the records (#1916).  The
# model is linear, so the profile equals the sum of each dose solved alone.
rxTest({
  .occModel <- function(kind) {
    if (kind == "dur") {
      function() {
        ini({
          tlag <- 2.7
          d1 <- 10.4
          d2 <- 0.8
        })
        model({
          alag(depot) <- tlag
          d <- d2
          if (OCC == 1) d <- d1
          dur(depot) <- d
          d / dt(depot) <- -depot
          d / dt(central) <- depot - 0.2 * central
        })
      }
    } else {
      function() {
        ini({
          tlag <- 2.7
          r1 <- 100 / 10.4
          r2 <- 100 / 0.8
        })
        model({
          alag(depot) <- tlag
          r <- r2
          if (OCC == 1) r <- r1
          rate(depot) <- r
          d / dt(depot) <- -depot
          d / dt(central) <- depot - 0.2 * central
        })
      }
    }
  }

  # doses at 12 h (OCC 1) and 24 h (OCC 2) plus the observations `extra`; a
  # dose left out stays as an observation record, so the modeled inputs are
  # re-read at the same records
  .occEv <- function(rate, extra = NULL, doses = c(TRUE, TRUE)) {
    d <- data.frame(
      id = 1,
      time = c(12, 24, 36),
      amt = c(100, 100, 0),
      evid = c(1, 1, 0),
      cmt = c("depot", "depot", "central"),
      rate = c(rate, rate, 0),
      OCC = c(1L, 2L, 2L)
    )
    if (!is.null(extra)) {
      d <- rbind(
        d,
        data.frame(
          id = 1,
          time = extra$time,
          amt = 0,
          evid = 0,
          cmt = "central",
          rate = 0,
          OCC = extra$OCC
        )
      )
    }
    .off <- which(!doses)
    d$amt[.off] <- 0
    d$evid[.off] <- 0
    d$rate[.off] <- 0
    d$cmt[.off] <- "central"
    d[order(d$time, -d$evid), ]
  }

  .occDepot <- function(m, ev, ...) {
    .s <- as.data.frame(rxSolve(
      m,
      ev,
      addDosing = FALSE,
      covsInterpolation = "locf",
      ...
    ))
    .s$depot[.s$time == 36]
  }

  .extras <- list(
    none = NULL,
    occ2At24 = list(time = 24, OCC = 2L),
    occ2At24.5 = list(time = 24.5, OCC = 2L),
    occ1At20 = list(time = 20, OCC = 1L),
    occ2At26 = list(time = 26, OCC = 2L)
  )

  for (.kind in c("dur", "rate")) {
    .m <- .occModel(.kind)
    .rate <- if (.kind == "dur") -2 else -1
    for (.ctl in list(list(), list(durAtDoseTime = TRUE, rateAtDoseTime = TRUE))) {
      for (.nm in names(.extras)) {
        test_that(
          paste0(
            "a lagged modeled ",
            .kind,
            " dose reads its own OCC (#1916): ",
            .nm,
            if (length(.ctl)) " at dose time" else ""
          ),
          {
            .x <- .extras[[.nm]]
            .both <- do.call(.occDepot, c(list(.m, .occEv(.rate, .x)), .ctl))
            .first <- do.call(
              .occDepot,
              c(list(.m, .occEv(.rate, .x, c(TRUE, FALSE))), .ctl)
            )
            .second <- do.call(
              .occDepot,
              c(list(.m, .occEv(.rate, .x, c(FALSE, TRUE))), .ctl)
            )
            expect_equal(.both, .first + .second, tolerance = 1e-4)
            # the 24 h dose (0.8 h input) is long finished at 36 h
            expect_lt(.both, 0.1)
          }
        )
      }
    }
  }
})
