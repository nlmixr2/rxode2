# Shared by the adjoint dose-tangent tests (test-adjoint-dose-eta.R, -rest.R, -onestep.R): the tangent model z = (x, dx/deta)
# of a model with an eta in a dose modifier, its check against central differences, and the infusion models they share.

# (kind = "jump": the event sensitivities move the tangents, no dosed copies: the only way at a steady state)
.adjDoseTan <- function(j, k) paste0("rx_as_", j, "_", k)
.adjDoseZText <- function(base, dirs, kind = "bolus") {
  .mj <- rxode2(base, calcSens = dirs)
  .l <- strsplit(rxNorm(.mj), "\n", fixed = TRUE)[[1]]
  .l <- .l[startsWith(.l, "d/dt(rx__sens_")]
  .l <- gsub("rx__sens_(.+?)_BY_(.+?)__", "rx_as_\\1_\\2", .l, perl = TRUE)
  if (kind == "jump") {
    return(list(txt = paste(c(base, .l), collapse = "\n"), mj = .mj))
  }
  .h <- .rxAdjointDoseTangents(base, dirs, .adjDoseTan, kind)
  expect_null(.h$why)
  list(txt = paste(c(.h$lines, base, .l), collapse = "\n"), mj = .mj)
}

# forward tangents == rxode2's own sensitivities; the seeded gradient == 4th order central differences
.adjDoseCheck <- function(
  base,
  dirs,
  ev,
  p,
  cs,
  tobs,
  kind = "bolus",
  multi = FALSE,
  ftol = 1e-9,
  fwdTan = TRUE,
  method = "liblsodaadj",
  ...
) {
  if (any(as.data.frame(ev)$ss %in% 1:3)) {
    kind <- "jump"
  }
  .z <- .adjDoseZText(base, dirs, kind)
  .st <- rxModelVars(rxode2(.z$txt))$state
  .sz <- as.data.frame(rxSolve(
    rxode2(.z$txt),
    p,
    ev,
    atol = 1e-13,
    rtol = 1e-13,
    ssAtol = 1e-13,
    ssRtol = 1e-13,
    maxSS = 100000L,
    ...
  ))
  .sj <- as.data.frame(rxSolve(
    .z$mj,
    p,
    ev,
    atol = 1e-13,
    rtol = 1e-13,
    ssAtol = 1e-13,
    ssRtol = 1e-13,
    maxSS = 100000L,
    ...
  ))
  for (.k in if (fwdTan) dirs else character(0)) {
    for (.j in rxModelVars(.z$mj)$state[!startsWith(rxModelVars(.z$mj)$state, "rx__sens_")]) {
      expect_equal(
        .sz[[.adjDoseTan(.j, .k)]],
        .sj[[sprintf("rx__sens_%s_BY_%s__", .j, .k)]],
        tolerance = ftol,
        info = paste(.j, .k)
      )
    }
  }
  .ev <- ev
  .ev$id <- 1L
  set.seed(11)
  .no <- length(tobs)
  .cov <- list(list(matrix(stats::rnorm(.no * length(.st)), .no, length(.st))))
  .r <- rxSolveAdjointSeeded(
    .z$txt,
    .ev,
    p,
    cs,
    .cov,
    method = method,
    atol = 1e-11,
    rtol = 1e-11,
    ssAtol = 1e-11,
    ssRtol = 1e-11,
    maxSS = 100000L,
    ...
  )
  expect_equal(.r$ok, 1L)
  .x <- .rxAdjointExpand(.z$txt, cs, slots = FALSE)
  .m <- rxode2(.x$text)
  .st <- rxModelVars(.m)$state[seq_along(.st)]
  .Y <- function(q) {
    .s <- as.data.frame(rxSolve(
      .m,
      q,
      ev,
      atol = 1e-13,
      rtol = 1e-13,
      ssAtol = 1e-13,
      ssRtol = 1e-13,
      maxSS = 100000L,
      ...
    ))
    as.matrix(.s[.s$time %in% tobs, .st])
  }
  .fd <- vapply(
    cs,
    function(.n) {
      .h <- 1e-3
      .w <- function(d) {
        .q <- p
        .q[.n] <- .q[.n] + d
        sum(.cov[[1]][[1]] * .Y(.q))
      }
      (-.w(2 * .h) + 8 * .w(.h) - 8 * .w(-.h) + .w(-2 * .h)) / (12 * .h)
    },
    numeric(1)
  )
  expect_equal(unname(.r$grad[[1]][1, ]), unname(.fd), tolerance = 1e-7)
  if (multi) {
    # one and four threads, several subjects
    .n <- 6L
    .e <- do.call(
      rbind,
      lapply(seq_len(.n), function(i) {
        .d <- as.data.frame(ev)
        .d$id <- i
        .d$amt <- .d$amt * (1 + 0.1 * i)
        .d
      })
    )
    .cv <- lapply(seq_len(.n), function(i) matrix(stats::rnorm(.no * length(.st)), .no, length(.st)))
    .a <- rxSolveAdjointSeeded(
      .z$txt,
      .e,
      p,
      cs,
      list(.cv),
      method = method,
      cores = 1L,
      atol = 1e-11,
      rtol = 1e-11
    )
    .b <- rxSolveAdjointSeeded(
      .z$txt,
      .e,
      p,
      cs,
      list(.cv),
      method = method,
      cores = 4L,
      atol = 1e-11,
      rtol = 1e-11
    )
    expect_identical(.a$grad, .b$grad)
    expect_equal(.a$ok, rep(1L, .n))
  }
  invisible(.r)
}
# an oral model with a peripheral compartment, for an eta in its f() or alag()
.adjDoseOral <- "
  ka <- exp(tka); cl <- exp(tcl); v <- exp(tv); q <- exp(tq)
  d/dt(depot) <- -ka * depot
  d/dt(cent) <- ka * depot - cl / v * cent - q / v * cent + q / 3 * peri
  d/dt(peri) <- q / v * cent - q / 3 * peri
"

# an eta in a modeled rate() or dur()
.adjDoseInfR <- "
  cl <- exp(tcl); v <- exp(tv)
  d/dt(cent) <- -cl / v * cent
  rate(cent) <- exp(trate + eta.r)
"
.adjDoseInfD <- "
  cl <- exp(tcl); v <- exp(tv)
  d/dt(cent) <- -cl / v * cent
  dur(cent) <- exp(tdur + eta.d)
"
.adjDosePR <- c(tcl = -1, tv = 1, trate = log(40), tdur = 0.2, eta.r = 0.2, eta.d = -0.1)

# an eta in the bioavailability of an infusion, alone and with an eta in a modeled rate()
.adjDoseInfF <- "
  cl <- exp(tcl); v <- exp(tv)
  d/dt(cent) <- -cl / v * cent
  f(cent) <- exp(tF + eta.F)
"
.adjDosePF <- c(tcl = -1, tv = 1, tF = -0.3, eta.F = 0.2)
.adjDoseInfFR <- paste0(.adjDoseInfF, "\nrate(cent) <- exp(trate + eta.r)")
.adjDosePFR <- c(.adjDosePF, trate = log(40), eta.r = 0.2)
