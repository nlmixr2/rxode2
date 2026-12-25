# The eta tangents rx_as_<state>_<eta> of a seeded solve (liblsodaadj, one-step methods) are moved at the dosing records by the event
# sensitivities (eventSens = "jump"), without dosed copies, and the sweep transposes those jumps.
# Shared by the test-adjoint-tangent-jump-*.R files.
.tjM <- c("liblsodaadj", "dop853s")
.tjCtl <- list(atol = 1e-12, rtol = 1e-12, maxsteps = 500000L)

.tjOne <- "
  cl <- exp(tcl + eta.cl); v <- exp(tv)
  d/dt(cent) <- -cl / v * cent - exp(tvm) * cent / (exp(tkm) + cent)
"
.tjOral <- "
  ka <- exp(tka); cl <- exp(tcl + eta.cl); v <- exp(tv)
  d/dt(depot) <- -ka * depot
  d/dt(cent) <- ka * depot - cl / v * cent - exp(tvm) * cent / (exp(tkm) + cent)
"
.tjF <- "\nf(cent) <- exp(tF + eta.F)"
.tjL <- "\nalag(cent) <- exp(tlag + eta.lag)"
.tjR <- "\nrate(cent) <- exp(trate + eta.r)"
.tjD <- "\ndur(cent) <- exp(tdur + eta.d)"
.tjFd <- "\nf(depot) <- exp(tF + eta.F)"
.tjLd <- "\nalag(depot) <- exp(tlag + eta.lag)"
.tjP <- c(
  tka = 0.2,
  tcl = -1,
  tv = 1,
  tvm = 0.5,
  tkm = 2,
  tF = -0.3,
  tlag = -0.7,
  trate = log(40),
  tdur = 0.6,
  eta.cl = 0.1,
  eta.F = 0.2,
  eta.lag = 0.1,
  eta.r = 0.2,
  eta.d = -0.1
)
.tjObs <- c(0.25, 0.9, 1.3, 2.45, 3.1, 4.7, 6.3, 7.6, 9.1, 12.3)

.tjSolve <- function(m, p, ev, ...) as.data.frame(do.call(rxSolve, c(list(m, p, ev, ...), .tjCtl)))

# `base` with the tangents of `dirs` as ordinary states
.tjText <- function(base, dirs) {
  .l <- strsplit(rxNorm(rxode2(base, calcSens = dirs)), "\n", fixed = TRUE)[[1]]
  .l <- .l[startsWith(.l, "d/dt(rx__sens_")]
  .l <- gsub("rx__sens_(.+?)_BY_(.+?)__", "rx_as_\\1_\\2", .l, perl = TRUE)
  paste(c(base, .l), collapse = "\n")
}

# the adjoint gradient of sum(C * (states, tangents)) and the forward second-order sensitivities' one;
# `fd`: also central differences (not at an observation tied with a stop: a kink)
.tjBoth <- function(base, dirs, cs, ev, tobs = .tjObs, p = .tjP, fd = FALSE, fwd2 = TRUE, me = .tjM, ...) {
  .txt <- .tjText(base, dirs)
  .st <- rxModelVars(rxode2(.txt))$state
  withr::with_seed(11, .C <- matrix(rnorm(length(tobs) * length(.st)), length(tobs)))
  .ev <- ev
  .ev$id <- 1L
  .g <- lapply(me, function(.m) {
    do.call(rxSolveAdjointSeeded, c(list(.txt, .ev, p, cs, list(list(.C)), method = .m, ...), .tjCtl))
  })
  # one row of grad per method
  .r <- list(
    ok = min(vapply(.g, function(x) as.integer(x$ok), 0L)),
    grad = do.call(rbind, lapply(.g, function(x) x$grad[[1]][1, ]))
  )
  if (fwd2) {
    .s2 <- .tjSolve(rxode2(base, calcSens = cs, calcSens2 = cs), p, ev)
    .s2 <- .s2[.s2$time %in% tobs, ]
    .col <- function(x, n) {
      if (!startsWith(x, "rx_as_")) {
        return(sprintf("rx__sens_%s_BY_%s__", x, n))
      }
      .k <- dirs[vapply(dirs, function(d) endsWith(x, paste0("_", d)), NA)]
      .j <- substr(x, 7L, nchar(x) - nchar(.k) - 1L)
      .n <- c(sprintf("rx__sens_%s_BY_%s_BY_%s__", .j, .k, n), sprintf("rx__sens_%s_BY_%s_BY_%s__", .j, n, .k))
      .n[.n %in% names(.s2)][1]
    }
    .ref <- vapply(
      cs,
      function(n) {
        sum(vapply(seq_along(.st), function(i) sum(.C[, i] * .s2[[.col(.st[i], n)]]), 0))
      },
      0
    )
    .r$ref <- unname(.ref)
  }
  if (fd) {
    .m <- rxode2(.rxAdjointExpand(.txt, cs, slots = FALSE)$text)
    .y <- function(n, d) {
      p[n] <- p[n] + d
      .s <- .tjSolve(.m, p, ev, ...)
      # (after a reset that restarts time the times come back with a rounding error)
      sum(.C * as.matrix(.s[round(.s$time, 8) %in% tobs, .st]))
    }
    .h <- 2e-3
    .r$fd <- vapply(
      cs,
      function(n) {
        (.y(n, -2 * .h) - 8 * .y(n, -.h) + 8 * .y(n, .h) - .y(n, 2 * .h)) / (12 * .h)
      },
      0,
      USE.NAMES = FALSE
    )
  }
  .r
}
.tjErr <- function(a, b) max(abs(sweep(rbind(a), 2, b))) / max(abs(b))
.tjExpect <- function(nm, ..., fd = FALSE) {
  .r <- .tjBoth(..., fd = fd)
  expect_equal(as.integer(.r$ok), 1L, info = nm)
  expect_lt(.tjErr(.r$grad, .r$ref), 1e-8, label = nm)
  if (fd) expect_lt(.tjErr(.r$grad, .r$fd), 1e-7, label = paste(nm, "(differences)"))
}
# ok = 0 and the reason is printed, never a value
.tjDeclined <- function(..., why) {
  rxSetSilentErr(0L)
  on.exit(rxSetSilentErr(1L))
  .o <- utils::capture.output(.r <- .tjBoth(...))
  expect_equal(as.integer(.r$ok), 0L)
  expect_true(all(is.na(.r$grad)))
  expect_true(any(grepl(why, .o, fixed = TRUE)), label = why)
}
.tjEv <- function(e, tobs = .tjObs) et(e, tobs)
