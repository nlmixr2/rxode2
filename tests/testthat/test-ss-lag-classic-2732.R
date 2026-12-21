rxTest({
  # Co-timed lagged ss infusions written as hand-encoded classic evids (each
  # group: ss record, INFRM, start, stop in data order) keep their own
  # companions, whatever their ss flags, as the same doses written as data
  # rows do (rxode2#2732)
  .mod <- function(kind) {
    .extra <- switch(kind, mrate = "rate(central) <- 20;", mdur = "dur(central) <- 3;", "")
    eval(parse(
      text = sprintf(
        "function() { ini({ cl <- 1; v <- 10 }); model({ alag(central) <- 2; %s d/dt(central) <- -cl/v*central }) }",
        .extra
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
    rate = 0
  )
  .dose <- function(kind, amt, ss) {
    data.frame(
      id = 1,
      time = 0,
      amt = amt,
      ss = ss,
      ii = 24,
      evid = 1,
      cmt = "central",
      rate = switch(kind, drate = 20, ddur = amt / 3, mrate = -1, mdur = -2)
    )
  }
  # the classic records etTrans() makes of one dose row
  .hand <- function(m, d) {
    .x <- as.data.frame(etTrans(rbind(d, .obs[1, ]), m))
    .x <- .x[.x$EVID >= 100, ]
    data.frame(id = 1, time = .x$TIME, amt = .x$AMT, ii = .x$II, evid = .x$EVID, cmt = "central")
  }
  .solve <- function(m, d, obs, ...) {
    suppressMessages(suppressWarnings(
      rxSolve(m, rbind(d, obs), returnType = "data.frame", ...)$central
    ))
  }
  .handObs <- .obs[, c("id", "time", "amt", "ii", "evid", "cmt")]
  for (.kind in c("drate", "ddur", "mrate", "mdur")) {
    .m <- suppressMessages(.mod(.kind))
    test_that(paste("hand-encoded co-timed lagged ss twins keep their own records:", .kind), {
      for (.f in list(c(1, 2), c(2, 1), c(2, 2), c(1, 1), c(3, 2), c(2, 3))) {
        for (.tie in c("evid", "data")) {
          .a <- .dose(.kind, 100, .f[1])
          .b <- .dose(.kind, 40, .f[2])
          .want <- .solve(.m, rbind(.a, .b), .obs, tieOrder = .tie)
          .got <- .solve(.m, rbind(.hand(.m, .a), .hand(.m, .b)), .handObs, tieOrder = .tie)
          expect_equal(.got, .want, tolerance = 1e-5, label = paste(.f, collapse = "/"))
        }
      }
      # two subjects, each with its own twins, their rows interleaved
      .a <- .dose(.kind, 100, 1)
      .b <- .dose(.kind, 40, 2)
      .two <- function(d1, d2, obs) {
        d2$id <- 2
        .o2 <- obs
        .o2$id <- 2
        .d <- rbind(d1, d2)
        .d <- .d[order(c(seq_len(nrow(d1)), seq_len(nrow(d2)) + 0.5)), ]
        rbind(.d, obs, .o2)
      }
      .want <- suppressMessages(suppressWarnings(
        rxSolve(.m, .two(rbind(.a, .b), rbind(.b, .a), .obs), returnType = "data.frame")$central
      ))
      .got <- suppressMessages(suppressWarnings(
        rxSolve(
          .m,
          .two(rbind(.hand(.m, .a), .hand(.m, .b)), rbind(.hand(.m, .b), .hand(.m, .a)), .handObs),
          returnType = "data.frame"
        )$central
      ))
      expect_equal(.got, .want, tolerance = 1e-5)
    })
  }
  # a time-sorted table: a plain infusion's stop between the ss start and its
  # stop is not the ss record's; it solves as when the plain infusion is a
  # data row, which the translator pairs itself
  test_that("hand-encoded lagged ss stop is not taken from a plain infusion", {
    .m <- suppressMessages(.mod("drate"))
    .row <- function(time, evid, amt, ii = 0, rate = 0) {
      data.frame(id = 1, time = time, amt = amt, ii = ii, evid = evid, cmt = "central", rate = rate)
    }
    .o <- transform(.handObs, rate = 0)
    for (.f in c(10119, 10109)) {
      .ss <- rbind(.row(4, .f, 20, 24), .row(4, 10108, -20, 24), .row(4, 10101, 20))
      .hand <- rbind(.row(0, 10101, 20), .ss, .row(6, 10101, -20), .row(7, 10101, -20))
      .data <- rbind(.row(0, 1, 120, rate = 20), .ss, .row(7, 10101, -20))
      expect_equal(.solve(.m, .hand, .o), .solve(.m, .data, .o), tolerance = 1e-5)
    }
    # a plain start repeated by addl, or carrying an ii, is still open
    .o$addl <- 0
    .rowA <- function(...) transform(.row(...), addl = 0)
    .ss <- rbind(.rowA(10, 10109, 20, 24), .rowA(10, 10108, -20, 24), .rowA(10, 10101, 20))
    .stops <- rbind(.rowA(13, 10101, -20), .rowA(16, 10101, -20))
    .hand <- rbind(transform(.rowA(0, 10101, 20, 8), addl = 1), .rowA(5, 10101, -20), .ss, .stops)
    .data <- rbind(transform(.rowA(0, 1, 100, 8, rate = 20), addl = 1), .ss, .stops[2, ])
    expect_equal(.solve(.m, .hand, .o), .solve(.m, .data, .o), tolerance = 1e-5)
    .hand <- rbind(.rowA(8, 10101, 20, 24), .ss, .stops)
    .data <- rbind(.rowA(8, 1, 100, rate = 20), .ss, .stops[2, ])
    expect_equal(.solve(.m, .hand, .o), .solve(.m, .data, .o), tolerance = 1e-5)
    # an ss stop carrying an ii still closes its start
    .ssStop <- .rowA(16, 10101, -20, 24)
    .later <- rbind(.rowA(50, 10101, 20), .rowA(55, 10101, -20))
    .hand <- rbind(.ss, .ssStop, .later)
    .data <- rbind(.ss, .ssStop, .rowA(50, 1, 100, rate = 20))
    expect_equal(.solve(.m, .hand, .o), .solve(.m, .data, .o), tolerance = 1e-5)
  })
  # a hand-encoded start and stop that carry addl (their ii is zeroed): the
  # start links to its ss record and its stop is its own, the repeats not
  # being open yet, as when the repeats are written out (rxode2#2750)
  test_that("hand-encoded lagged ss start repeated by addl keeps its records", {
    .o <- transform(.handObs, addl = 0, time = .handObs$time * 2.5)
    .oData <- transform(.obs, addl = 0, time = .obs$time * 2.5)
    .addl <- function(m, d) {
      .h <- transform(.hand(m, d), addl = 0)
      .rep <- .h$ii == 0 & .h$evid %% 100 == 1
      .h$ii[.rep] <- 24
      .h$addl[.rep] <- 2
      .h
    }
    for (.kind in c("drate", "ddur", "mrate", "mdur")) {
      .m <- suppressMessages(.mod(.kind))
      for (.f in list(c(1, 2), c(2, 1), c(1, 1))) {
        for (.tie in c("evid", "data")) {
          .a <- .dose(.kind, 100, .f[1])
          .b <- .dose(.kind, 40, .f[2])
          .want <- .solve(.m, transform(rbind(.a, .b), addl = 2), .oData, tieOrder = .tie)
          .got <- .solve(.m, rbind(.addl(.m, .a), .addl(.m, .b)), .o, tieOrder = .tie)
          expect_equal(.got, .want, tolerance = 1e-5, label = paste(.kind, .tie, paste(.f, collapse = "/")))
        }
      }
    }
    # an infusion as long as ii, or longer: its own repeat starts before its
    # stop, which is still its own
    .m <- suppressMessages(.mod("drate"))
    for (.amt in c(480, 600)) {
      for (.f in list(c(1, 2), c(2, 1))) {
        .a <- .dose("drate", .amt, .f[1])
        .b <- .dose("drate", 40, .f[2])
        .want <- .solve(.m, transform(rbind(.a, .b), addl = 2), .oData)
        .got <- .solve(.m, rbind(.addl(.m, .a), .addl(.m, .b)), .o)
        expect_equal(.got, .want, tolerance = 1e-5, label = paste(.amt, paste(.f, collapse = "/")))
      }
    }
    # a later plain start written before the twins is not open at their stops
    .plain <- data.frame(id = 1, time = 50, amt = 20, ii = 0, evid = 10101, cmt = "central", addl = 0)
    .a <- .dose("drate", 100, 1)
    .b <- .dose("drate", 40, 2)
    .hand2 <- rbind(.plain, transform(.hand(.m, .a), addl = 0), transform(.hand(.m, .b), addl = 0))
    .got <- .solve(.m, rbind(.hand2, transform(.plain, time = 55, amt = -20)), .o)
    .want <- .solve(
      .m,
      rbind(transform(rbind(.a, .b), addl = 0), transform(.a, time = 50, ss = 0, ii = 0, addl = 0)),
      .oData
    )
    expect_equal(.got, .want, tolerance = 1e-5)
    # stops that do not repeat, out of time order: the start's repeats are open
    # at them, as when the repeats are written out
    .h <- transform(.hand(.m, .a), addl = 0)
    .st <- .h[.h$evid %% 100 == 1 & .h$amt > 0, ]
    .sp <- .h[.h$evid %% 100 == 1 & .h$amt < 0, ]
    .stops <- rbind(transform(.sp, time = 53), transform(.sp, time = 29), .sp)
    .h <- .h[.h$evid %% 100 != 1, ]
    .viaAddl <- rbind(.h, transform(.st, ii = 24, addl = 2), .stops)
    .written <- rbind(.h, .st, transform(.st, time = 24), transform(.st, time = 48), .stops)
    expect_equal(.solve(.m, .viaAddl, .o), .solve(.m, .written, .o), tolerance = 1e-5)
    # nor are they when the stop repeats with another ii or addl
    .stops <- rbind(transform(.sp, time = 26, ii = 24, addl = 1), .sp)
    .viaAddl <- rbind(.h, transform(.st, ii = 24, addl = 2), .stops)
    .written <- rbind(.h, .st, transform(.st, time = 24), transform(.st, time = 48), .stops)
    expect_equal(.solve(.m, .viaAddl, .o), .solve(.m, .written, .o), tolerance = 1e-5)
    # a stop repeating with the start's ii and addl that begins one interval
    # late, an extra stop for the first dose after it, and a fourth start:
    # the repeating stop is not the first dose's (rxode2#2787)
    .late <- transform(.sp, time = .sp$time + 24, ii = 24, addl = 2)
    .fourth <- transform(.st, time = .st$time + 72)
    .written <- rbind(
      .h,
      .st,
      transform(.st, time = .st$time + 24),
      transform(.st, time = .st$time + 48),
      .fourth,
      transform(.sp, time = .sp$time + 24),
      transform(.sp, time = .sp$time + 48),
      transform(.sp, time = .sp$time + 72),
      .sp
    )
    .o3 <- transform(.o, time = .o$time * 1.2)
    .want <- .solve(.m, .written, .o3)
    for (.order in list(c(1, 2), c(2, 1))) {
      .viaAddl <- rbind(.h, transform(.st, ii = 24, addl = 2), .fourth, rbind(.late, .sp)[.order, ])
      expect_equal(.solve(.m, .viaAddl, .o3), .want, tolerance = 1e-5, label = paste(.order, collapse = "/"))
    }
    # the stop left over is an addl repeat of another stop, or follows a plain
    # start written after the repeating stop
    .at <- function(r, t, ...) transform(r, time = r$time + t, ...)
    .viaAddl <- rbind(.h, transform(.st, ii = 24, addl = 2), .fourth, .late)
    .written <- .written[seq_len(nrow(.written) - 1), ]
    for (.extra in list(
      list(rbind(.at(.st, 1), .at(.sp, -2, ii = 2, addl = 1)), rbind(.at(.st, 1), .at(.sp, -2), .sp)),
      list(rbind(.at(.st, 2), .sp, .at(.sp, 35)), rbind(.at(.st, 2), .sp, .at(.sp, 35)))
    )) {
      expect_equal(
        .solve(.m, rbind(.viaAddl, .extra[[1]]), .o3),
        .solve(.m, rbind(.written, .extra[[2]]), .o3),
        tolerance = 1e-5
      )
    }
    # an infusion longer than ii keeps its stop when a later stop follows it
    .a <- .dose("drate", 600, 1)
    .plain <- data.frame(id = 1, time = 70, amt = 20, ii = 0, evid = 10101, cmt = "central", addl = 0)
    .got <- .solve(.m, rbind(.addl(.m, .a), .plain, transform(.plain, time = 72, amt = -20)), .o3)
    .want <- .solve(
      .m,
      rbind(transform(.a, addl = 2), transform(.a, time = 70, ss = 0, ii = 0, addl = 0, amt = 40)),
      transform(.oData, time = .oData$time * 1.2)
    )
    expect_equal(.got, .want, tolerance = 1e-5)
    # nor when a plain start between its repeats is written before its stop:
    # the stop's repeats close the start's own repeats, not that start
    .r <- .addl(.m, .a)
    .stop <- .r$amt < 0 & .r$evid %% 100 == 1
    .got <- .solve(
      .m,
      rbind(
        .r[!.stop, ],
        transform(.plain, time = 35),
        .r[.stop, ],
        transform(.plain, time = 37, amt = -20),
        transform(.plain, time = 0),
        transform(.plain, time = 2, amt = -20)
      ),
      .o3
    )
    .want <- .solve(
      .m,
      rbind(
        transform(.a, addl = 2),
        transform(.a, time = 35, ss = 0, ii = 0, addl = 0, amt = 40),
        transform(.a, time = 0, ss = 0, ii = 0, addl = 0, amt = 40)
      ),
      transform(.oData, time = .oData$time * 1.2)
    )
    expect_equal(.got, .want, tolerance = 1e-5)
    # nor when a later series without an ss record has a stop left over
    .tw <- .dose("drate", 40, 2)
    .b <- transform(.plain, time = 100, ii = 24, addl = 2)
    .got <- .solve(
      .m,
      rbind(
        .r,
        .addl(.m, .tw),
        .b,
        transform(.plain, time = 172),
        transform(.b, time = 126, amt = -20),
        transform(.plain, time = 102, amt = -20)
      ),
      .o3
    )
    .want <- .solve(
      .m,
      rbind(transform(rbind(.a, .tw), addl = 2), transform(.a, time = 100, ss = 0, addl = 3, amt = 40)),
      transform(.oData, time = .oData$time * 1.2)
    )
    expect_equal(.got, .want, tolerance = 1e-5)
    # an INFRM that carries addl keeps its ii, and its link
    .h <- .addl(.m, .dose("drate", 100, 1))
    .h$addl[.h$evid %% 100 == 8] <- 2
    .x <- etTrans(rbind(.h, .o[1, ]), .m)
    expect_equal(sum(attr(.x, "rxDoseRow")[c(FALSE, TRUE)] == 1L), 2L)
  })
  # twins with different ii whose companions follow both ss records, in the
  # other order: each start goes with the INFRM before it
  test_that("hand-encoded lagged ss start goes to the ss record of its INFRM", {
    .m <- suppressMessages(.mod("drate"))
    .row <- function(time, evid, amt, ii = 0, rate = 0, ss = 0) {
      data.frame(id = 1, time = time, amt = amt, ii = ii, evid = evid, cmt = "central", rate = rate, ss = ss)
    }
    .o <- .row(seq(0.5, 30, by = 0.5), 0, NA)
    .hand <- rbind(
      .row(0, 10119, 20, 24),
      .row(0, 10119, 20, 12),
      .row(0, 10108, -20, 12),
      .row(0, 10101, 20),
      .row(5, 10101, -20),
      .row(0, 10108, -20, 24),
      .row(0, 10101, 20),
      .row(2, 10101, -20)
    )
    .data <- rbind(.row(0, 1, 40, 24, rate = 20, ss = 2), .row(0, 1, 100, 12, rate = 20, ss = 2))
    for (.tie in c("evid", "data")) {
      expect_equal(.solve(.m, .hand, .o, tieOrder = .tie), .solve(.m, .data, .o, tieOrder = .tie), tolerance = 1e-5)
    }
  })
  # with doseAtRecord = TRUE a linked INFRM and start read the ss record's
  # covariates, as a data row's companions do
  test_that("hand-encoded lagged ss companions read the ss record's covariates", {
    .m <- function() {
      ini({
        cl <- 1
        v <- 10
      })
      model({
        alag(central) <- 2
        f(central) <- wt / 70
        d / dt(central) <- -cl / v * central
      })
    }
    .row <- function(time, evid, amt, ii = 0, wt = 70, rate = 0, ss = 0) {
      data.frame(id = 1, time = time, amt = amt, ii = ii, evid = evid, cmt = "central", wt = wt, rate = rate, ss = ss)
    }
    .o <- .row(seq(0.5, 30, by = 0.5), 0, NA)
    .hand <- rbind(
      .row(0, 10109, 20, 24),
      .row(0, 10108, -20, 24, wt = 80),
      .row(0, 10101, 20, wt = 80),
      .row(5, 10101, -20)
    )
    .data <- .row(0, 1, 100, 24, rate = 20, ss = 1)
    expect_equal(
      .solve(.m, .hand, .o, doseAtRecord = TRUE),
      .solve(.m, .data, .o, doseAtRecord = TRUE),
      tolerance = 1e-5
    )
  })
})
