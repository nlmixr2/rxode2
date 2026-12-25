rxTest({
  # The steady-state markers of a modeled rate() or dur() infusion in the forward sensitivity model (calcSens) were
  # process globals: subjects solved on different threads overwrote each other's armed stops, so the sensitivity states
  # depended on the thread count and on the run.
  withr::local_options(rxode2.useLinCmt = FALSE)
  for (.kind in c("rate", "dur")) {
    test_that(
      paste("a steady-state modeled", .kind, "infusion in a sensitivity model solves the same on 1 and 4 threads"),
      {
        .eta <- if (.kind == "rate") "eta.r" else "eta.d"
        .m <- rxode2(paste(
        "cl <- exp(tcl); v <- exp(tv)",
        "d/dt(cent) <- -cl / v * cent",
        if (.kind == "rate") "rate(cent) <- exp(trate + eta.r)" else "dur(cent) <- exp(tdur + eta.d)",
        sep = "\n"
      ))
        .z <- rxode2(.m, calcSens = .eta)
        .ev <- et(amt = 100, cmt = "cent", rate = if (.kind == "rate") -1 else -2, ii = 12, ss = 1) |>
          et(c(0.5, 1, 2, 4, 8, 11, 13, 20, 26, 30))
        .n <- 8L
        .p <- withr::with_seed(
          1,
          data.frame(
            id = seq_len(.n),
            tcl = -1 + rnorm(.n, 0, 0.2),
            tv = 1.5 + rnorm(.n, 0, 0.2),
            trate = log(40),
            tdur = log(2.3),
            eta.r = rnorm(.n, 0, 0.3),
            eta.d = rnorm(.n, 0, 0.3)
          )
        )
        .e <- do.call(
          rbind,
          lapply(seq_len(.n), function(i) {
            .d <- as.data.frame(.ev)
            .d$id <- i
            .d
          })
        )
        .sv <- function(cores, p = .p[, -1], e = .e) {
          as.data.frame(rxSolve(
            .z,
            p,
            e,
            cores = cores,
            atol = 1e-10,
            rtol = 1e-10,
            ssAtol = 1e-10,
            ssRtol = 1e-10,
            maxSS = 100000L
          ))
        }
        .a <- .sv(1L)
        for (.i in 1:6) {
          expect_identical(.sv(4L), .a)
        }
        # each subject alone equals the same subject in the group
        for (.i in c(1L, 3L, 5L)) {
          .s <- .sv(1L, .p[.i, -1], as.data.frame(.ev))
          .g <- .a[.a$id == .i, names(.s), drop = FALSE]
          expect_identical(unname(as.matrix(.s)), unname(as.matrix(.g)))
        }
      }
    )
  }
})
