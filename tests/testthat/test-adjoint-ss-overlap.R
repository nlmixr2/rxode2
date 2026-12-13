rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # A second infusion that starts while a steady-state infusion with an eta in dur() is still running: the net-zero stop of the
  # steady-state copy took back the second infusion's amount (curDoseS holds only the latest start).  The seeded gradient equals
  # the central differences of the expanded model (dur = 6 exp(eta.R) = 6.97 h, so a second start before 6.97 overlaps).
  .p0 <- c(tcl = -1, tv = 1, tF = -0.3, tdur = log(6), eta.F = 0.2, eta.R = 0.15, eta.cl = 0.1)
  .obs <- c(0.35, 3.1, 7.7, 13.1, 21.3, 26.9, 33, 41)
  .grad <- function(base, dirs, cs, ev, method) {
    .h <- .rxAdjointDoseTangents(base, dirs, function(j, k) paste0("rx_as_", j, "_", k), "infusion")
    .mj <- rxode2(base, calcSens = dirs)
    .l <- strsplit(rxNorm(.mj), "\n", fixed = TRUE)[[1]]
    .l <- .l[startsWith(.l, "d/dt(rx__sens_")]
    .l <- gsub("rx__sens_(.+?)_BY_(.+?)__", "rx_as_\\1_\\2", .l, perl = TRUE)
    .txt <- paste(c(.h$lines, base, .l), collapse = "\n")
    .nst <- length(rxModelVars(rxode2(.txt))$state)
    set.seed(11)
    .cv <- matrix(stats::rnorm(length(.obs) * .nst), length(.obs), .nst)
    .ev <- as.data.frame(ev)
    .ev$id <- 1L
    .r <- rxSolveAdjointSeeded(
      .txt,
      .ev,
      .p0,
      cs,
      list(.cv),
      method = method,
      atol = 1e-11,
      rtol = 1e-11,
      ssAtol = 1e-11,
      ssRtol = 1e-11,
      maxSS = 100000L
    )
    .x <- .rxAdjointExpand(.txt, cs, slots = FALSE)
    .m <- rxode2(.x$text)
    .s0 <- rxModelVars(.m)$state[seq_len(.nst)]
    .f <- function(q) {
      .s <- as.data.frame(rxSolve(
        .m,
        q,
        .ev,
        atol = 1e-13,
        rtol = 1e-13,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 100000L
      ))
      sum(.cv * as.matrix(.s[.s$time %in% .obs, .s0]))
    }
    .fd <- vapply(
      cs,
      function(.n) {
        .w <- function(d) {
          .q <- .p0
          .q[.n] <- .q[.n] + d
          .f(.q)
        }
        (-.w(2e-3) + 8 * .w(1e-3) - 8 * .w(-1e-3) + .w(-2e-3)) / 1.2e-2
      },
      numeric(1)
    )
    list(ok = .r$ok, adj = unname(.r$grad[[1]][1, ]), fd = unname(.fd))
  }
  .base <- function(f) {
    paste0(
      "cl <- exp(tcl+eta.cl); v <- exp(tv)\nd/dt(cent) <- -cl/v*cent\nf(cent) <- ",
      f,
      "\ndur(cent) <- exp(tdur+eta.R)"
    )
  }
  .ss <- et(amt = 100, cmt = "cent", dur = -2, ii = 12, ss = 1)
  .run <- function(tt, second, f, dirs, cs, method = "liblsodaadj") {
    .ev <- (if (second == "modeled") {
      .ss |> et(amt = 60, time = tt, cmt = "cent", rate = -2)
    } else {
      .ss |> et(amt = 60, time = tt, cmt = "cent", dur = 8)
    }) |>
      et(.obs)
    .grad(.base(f), dirs, cs, .ev, method)
  }
  .chk <- function(r) {
    expect_true(as.logical(r$ok))
    expect_equal(r$adj, r$fd, tolerance = 1e-6)
  }
  for (.tt in c(3, 6.5, 8)) {
    for (.sec in c("modeled", "fixed")) {
      test_that(paste("ss infusion with eta in dur(), second", .sec, "infusion at", .tt), {
        .chk(.run(.tt, .sec, "exp(tF+eta.F)", c("eta.F", "eta.R"), c("tcl", "tF", "tdur", "eta.F", "eta.R")))
        .chk(.run(.tt, .sec, "exp(tF)", "eta.R", c("tcl", "tF", "tdur", "eta.R")))
      })
    }
  }
  test_that("the same on the one-step solver dop853s", {
    .r <- .run(3, "modeled", "exp(tF+eta.F)", c("eta.F", "eta.R"), c("tcl", "tF", "tdur", "eta.F", "eta.R"), "dop853s")
    # (a solver that declines the case says so: ok is FALSE and no number is given)
    if (as.logical(.r$ok)) .chk(.r) else expect_true(all(is.na(.r$adj)))
  })
})
