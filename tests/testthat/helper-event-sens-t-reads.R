# Forward event sensitivities against Richardson differences of the plain solve,
# for what a modeled f(), alag(), rate() and dur() read at a dose
# (test-event-sens-t-reads*.R)
.esTrBase <- "d/dt(depot) = -exp(lka)*depot
d/dt(central) = exp(lka)*depot - exp(lcl-lv)*central"
.esTrP <- c(lka = log(1.2), lcl = log(3), lv = log(30), tf = 0.1, b = 1, tl = log(3), tw = 0.5, td = log(2.2))
# dosing records (time dt) and observations (obs), with a covariate WT that changes in time
.esTrEv <- function(dt = c(0, 6), obs = c(1, 2.5, 4, 5, 7, 8.5, 11, 12.5, 14), rate = NULL, addl = NULL, ii = 0) {
  .e <- data.frame(time = c(dt, obs), evid = c(rep(1, length(dt)), rep(0, length(obs))), cmt = "depot", id = 1L)
  .e$amt <- ifelse(.e$evid == 1, 320, 0)
  if (!is.null(rate)) {
    .e$rate <- ifelse(.e$evid == 1, rate, 0)
  }
  if (!is.null(addl)) {
    .e$addl <- ifelse(.e$evid == 1, addl, 0)
    .e$ii <- ifelse(.e$evid == 1, ii, 0)
  }
  .e <- .e[order(.e$time, -.e$evid), ]
  .e$WT <- 70 + 5 * .e$time + 3 * sin(.e$time)
  .e
}
# the largest relative error of the sensitivities of `central` and `depot`
.esTrErr <- function(extra, p, cs, ev, ci = "locf", order = 1, ..., base = .esTrBase, tol = 1e-11) {
  .txt <- paste0(base, extra)
  .m <- c(
    list(rxode2(.txt, calcSens = cs)),
    if (order > 1) list(rxode2(.txt, calcSens = cs, calcSens2 = cs)),
    if (order > 2) list(rxode2(.txt, calcSens = cs, calcSens2 = cs, calcSens3 = cs))
  )
  .plain <- rxode2(.txt)
  .ob <- ev$time[ev$evid == 0]
  .sl <- function(m, pp, ...) {
    .s <- as.data.frame(rxSolve(
      m,
      pp,
      ev,
      covsInterpolation = ci,
      atol = tol,
      rtol = tol,
      atolSens = tol,
      rtolSens = tol,
      ...
    ))
    .s[.s$time %in% .ob, ]
  }
  .nm <- function(...) paste0("rx__sens_", c(...)[1], "_BY_", paste(c(...)[-1], collapse = "_BY_"), "__")
  .fd <- function(m, col, q) {
    .d <- function(h) {
      .a <- p
      .b <- p
      .a[q] <- .a[q] + h
      .b[q] <- .b[q] - h
      (.sl(m, .a, ...)[[col]] - .sl(m, .b, ...)[[col]]) / (2 * h)
    }
    (4 * .d(5e-4) - .d(1e-3)) / 3
  }
  .s <- .sl(.m[[length(.m)]], p, ...)
  .e <- 0
  for (.q in cs) {
    for (.st in c("depot", "central")) {
      # the derivative of order `order` wrt q, against differences of the order below
      if (order == 1) {
        .r <- .fd(.plain, .st, .q)
        .col <- .nm(.st, .q)
      } else {
        .col <- do.call(.nm, as.list(c(.st, rep(.q, order))))
        .r <- .fd(.m[[order - 1]], do.call(.nm, as.list(c(.st, rep(.q, order - 1)))), .q)
      }
      .e <- max(.e, max(abs(.s[[.col]] - .r)) / max(abs(.r), 1e-8))
    }
  }
  .e
}
