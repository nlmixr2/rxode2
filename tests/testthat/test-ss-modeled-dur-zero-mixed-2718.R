rxTest({
  # Co-timed lagged steady-state doses into one compartment whose modeled dur()
  # is 0 for one regimen and not for the other: the zero-duration check reads
  # the stop of the record's own start, found through the rxDoseRow link, so
  # equal amounts with different ss flags no longer take the other regimen's
  # (#2718).  Each solves as the regimens solved alone: an ss = 1 record resets
  # the records before it (with tieOrder = "evid" it sorts after an ss = 2 one),
  # and a regimen with dur() = 0 is a bolus, whose own lagged arrival a co-timed
  # ss = 1 record leaves with tieOrder = "evid" (#2726).
  .mod <- function(lag) {
    eval(parse(
      text = sprintf(
        "function() { ini({ cl <- 1; v <- 10 }); model({ alag(central) <- %s; dur(central) <- D; d/dt(central) <- -cl/v*central }) }",
        lag
      )
    ))
  }
  .obs <- data.frame(
    id = 1,
    time = seq(0.5, 30, by = 0.5),
    amt = 0,
    ss = 0,
    ii = 0,
    evid = 0,
    cmt = "central",
    rate = 0,
    D = 0
  )
  .solve <- function(m, d, tie) {
    suppressMessages(suppressWarnings(
      rxSolve(
        m,
        rbind(d, .obs),
        returnType = "data.frame",
        doseAtRecord = TRUE,
        durAtDoseTime = TRUE,
        tieOrder = tie
      )$central
    ))
  }
  .dose <- function(amt, ii, ss, D) {
    data.frame(
      id = 1,
      time = 0,
      amt = amt,
      ss = ss,
      ii = ii,
      evid = 1,
      cmt = "central",
      rate = -2,
      D = D
    )
  }
  # the regimens a solve keeps whole: the ss = 1 one with tieOrder = "evid",
  # and those from the last ss = 1 one on with tieOrder = "data"
  .kept <- function(ss, tie) {
    .one <- which(ss == 1)
    if (length(.one) == 0) {
      return(seq_along(ss))
    }
    if (tie == "evid") .one else seq(max(.one), length(ss))
  }
  # and the bolus regimens whose lagged arrival is left (#2726)
  .arrives <- function(ss, D, tie) {
    if (tie == "data" || all(ss == 2)) {
      return(integer(0))
    }
    which(ss == 2 & D == 0)
  }
  .durs <- list(
    "zero/nonzero" = c(0, 2),
    "nonzero/zero" = c(2, 0),
    "nonzero/nonzero" = c(2, 3),
    "zero/zero" = c(0, 0)
  )
  .flags <- list(c(2, 2), c(1, 2), c(2, 1))
  for (.lag in c(2, 30)) {
    .m <- suppressMessages(.mod(.lag))
    for (.n in names(.durs)) {
      # alag() > ii with two nonzero modeled durations is #2725
      if (.lag > 12 && all(.durs[[.n]] > 0)) {
        next
      }
      test_that(paste0("co-timed lagged ss doses with dur() ", .n, " solve as each alone, alag ", .lag), {
        .D <- .durs[[.n]]
        for (.amt in list(c(100, 100), c(100, 40))) {
          for (.ss in .flags) {
            .regs <- lapply(1:2, function(k) {
              .dose(.amt[k], c(24, 12)[k], .ss[k], .D[k])
            })
            for (.tie in c("evid", "data")) {
              .alone <- c(
                lapply(.kept(.ss, .tie), function(k) {
                  .solve(.m, transform(.regs[[k]], ss = 1), .tie)
                }),
                lapply(.arrives(.ss, .D, .tie), function(k) {
                  .solve(.m, transform(.regs[[k]], ss = 0, ii = 0), .tie)
                })
              )
              .r <- .solve(.m, do.call(rbind, .regs), .tie)
              expect_false(anyNA(.r))
              expect_equal(.r, Reduce(`+`, .alone), tolerance = 1e-5)
            }
          }
        }
      })
    }
  }
  test_that("etTrans() links the companions of co-timed lagged ss records (#2730)", {
    # the no-link rank fallback of the companion search is not reachable from an
    # event table: every shape of these regimens carries the rxDoseRow link
    for (.ss in list(c(1, 1), c(2, 2), c(1, 2), c(2, 1))) {
      for (.durs2 in list(c(0, 2), c(2, 0), c(2, 3), c(0, 0))) {
        .d <- rbind(
          .dose(100, 24, .ss[1], .durs2[1]),
          .dose(100, 12, .ss[2], .durs2[2]),
          .obs
        )
        .et <- suppressMessages(suppressWarnings(
          etTrans(.d, .mod(2))
        ))
        # each ss record links its start and its stop back to its own record
        .lk <- matrix(attr(.et, "rxDoseRow"), ncol = 2, byrow = TRUE)
        expect_equal(sort(.lk[, 2]), c(1L, 1L, 2L, 2L))
      }
    }
  })
})
