# abs and cvodesadj reverse no jump of the eta tangents rx_as_<state>_<eta>: with an eta in alag(), f(), rate() or
# dur() they refuse the subject, also in a model whose solve does not move the tangents at the doses
rxTest({
  .base <- "
    cl <- exp(tcl + eta.cl); v <- exp(tv)
    d/dt(cent) <- -cl / v * cent
  "
  .p <- c(tcl = -1, tv = 1, tF = -0.3, tlag = -0.7, trate = log(40), tdur = 0.6, eta.cl = 0.1, eta.d = 0.2)
  .obs <- c(0.9, 2.45, 4.7, 7.6)
  .ev <- function(rate) {
    data.frame(
      id = 1L,
      time = c(0, .obs),
      evid = c(1, 0, 0, 0, 0),
      amt = c(100, 0, 0, 0, 0),
      rate = c(rate, 0, 0, 0, 0)
    )
  }
  .txt <- function(line, dirs) {
    .m <- paste0(.base, line)
    .l <- strsplit(rxNorm(rxode2(.m, calcSens = dirs)), "\n", fixed = TRUE)[[1]]
    .l <- .l[startsWith(.l, "d/dt(rx__sens_")]
    paste(c(.m, gsub("rx__sens_(.+?)_BY_(.+?)__", "rx_as_\\1_\\2", .l, perl = TRUE)), collapse = "\n")
  }
  .states <- function(txt) rxModelVars(rxode2(txt))$state
  # d sum(states at the observations) / d cs
  .differences <- function(txt, ev, cs) {
    .m <- rxode2(txt)
    .st <- .states(txt)
    .f <- function(q) {
      sum(as.matrix(rxSolve(.m, q, ev, method = "dop853", atol = 1e-13, rtol = 1e-13, returnType = "data.frame")[,
        .st
      ]))
    }
    vapply(
      cs,
      function(n) {
        .g <- function(d) {
          .q <- .p
          .q[n] <- .q[n] + d
          .f(.q)
        }
        (8 * (.g(1e-4) - .g(-1e-4)) - (.g(2e-4) - .g(-2e-4))) / 12e-4
      },
      double(1)
    )
  }
  .seeded <- function(txt, ev, cs, method) {
    .w <- matrix(1, length(.obs), length(.states(txt)))
    rxSolveAdjointSeeded(txt, ev, .p, cs, list(list(.w)), method = method, atol = 1e-12, rtol = 1e-12)
  }
  # abs has no seeded sweep: the same sum from its rows (NaN: refused), in a solve that moves no tangent at the doses
  .abs <- function(txt, ev, cs) {
    .st <- .states(txt)
    .x <- .rxAdjointExpand(txt, cs, slots = TRUE)
    .m <- rxode2(.x$text, eventSens = "fd")
    .a <- as.data.frame(rxSolve(.m, .p, ev, method = "abs", atol = 1e-12, rtol = 1e-12))
    vapply(cs, function(n) sum(as.matrix(.a[, paste0("rx__sens_", .st, "_BY_", n, "__")])), double(1))
  }

  for (.c in list(
    list(line = "alag(cent) <- exp(tlag + eta.d)", rate = 0, par = "tlag"),
    list(line = "f(cent) <- exp(tF + eta.d)", rate = 0, par = "tF"),
    list(line = "rate(cent) <- exp(trate + eta.d)", rate = -1, par = "trate"),
    list(line = "dur(cent) <- exp(tdur + eta.d)", rate = -2, par = "tdur")
  )) {
    test_that(paste("abs and cvodesadj refuse the tangents of", .c$line), {
      .cs <- c("tcl", .c$par, "eta.cl", "eta.d")
      .t <- .txt(.c$line, c("eta.cl", "eta.d"))
      .e <- .ev(.c$rate)
      .g <- .seeded(.t, .e, .cs, "cvodesadj")
      expect_equal(.g$ok, 0L)
      if (.c$rate == 0) {
        expect_true(all(is.nan(.abs(.t, .e, .cs))))
      } else {
        # abs takes no rate() or dur() that moves with a parameter
        expect_error(.abs(.t, .e, .cs), "cannot calculate sensitivities through")
      }
      .g <- .seeded(.t, .e, .cs, "liblsodaadj")
      expect_equal(.g$ok, 1L)
      expect_equal(unname(.g$grad[[1]][1, ]), unname(.differences(.t, .e, .cs)), tolerance = 1e-6)
    })
  }

  test_that("cvodesadj serves an eta in rate() or dur() when no record has a modeled rate or duration", {
    for (.c in list(c("rate(cent) <- exp(trate + eta.d)", "trate"), c("dur(cent) <- exp(tdur + eta.d)", "tdur"))) {
      .cs <- c("tcl", .c[2], "eta.cl", "eta.d")
      .t <- .txt(.c[1], c("eta.cl", "eta.d"))
      .e <- .ev(0)
      .g <- .seeded(.t, .e, .cs, "cvodesadj")
      expect_equal(.g$ok, 1L)
      expect_equal(unname(.g$grad[[1]][1, ]), unname(.differences(.t, .e, .cs)), tolerance = 1e-4)
    }
  })

  test_that("abs and cvodesadj serve tangents that no dose moves: the modifiers have no eta", {
    .cs <- c("tcl", "tF", "eta.cl")
    .t <- .txt("f(cent) <- exp(tF)", "eta.cl")
    .e <- .ev(0)
    .d <- unname(.differences(.t, .e, .cs))
    .g <- .seeded(.t, .e, .cs, "cvodesadj")
    expect_equal(.g$ok, 1L)
    expect_equal(unname(.g$grad[[1]][1, ]), .d, tolerance = 1e-4)
    expect_equal(unname(.abs(.t, .e, .cs)), .d, tolerance = 1e-2)
  })
})
