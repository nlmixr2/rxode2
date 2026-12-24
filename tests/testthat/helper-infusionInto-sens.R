## Used by test-infusionInto-sens.R: doses into an infusionInto() port of a nonlinear compartment,
## and the comparisons of their sensitivities.
.iiPar <- c(tl = log(0.7), td = log(3), tf = log(0.8), vm = 9, km = 20, q = 0.3, q2 = 0.2)
.iiCs <- c("tl", "td", "tf", "vm")
# off every dose, infusion start and infusion stop: the sensitivities jump there
.iiObs <- c(0.31, 1.7, 3.3, 5.2, 8.83, 10.4, 13.1, 17.3, 26.2, 31.7)
.iiOde <- "
  d/dt(central) <- -vm * central / (km + central) - q * central + q2 * per
  d/dt(per) <- q * central - q2 * per"
.iiPort <- "\ninfusionInto(port, central)\nd/dt(port) <- 0"

.iiMod <- function(txt, order, cs = .iiCs) {
  .args <- list(txt)
  if (order >= 1) {
    .args$calcSens <- cs
  }
  if (order >= 2) {
    .args$calcSens2 <- cs
  }
  if (order >= 3) {
    .args$calcSens3 <- cs
  }
  suppressMessages(do.call(rxode2, .args))
}
.iiSolve <- function(m, e, p = .iiPar) {
  .tol <- 1e-11
  suppressWarnings(as.data.frame(rxSolve(
    m,
    p,
    e,
    atol = .tol,
    rtol = .tol,
    atolSens = .tol,
    rtolSens = .tol,
    ssAtol = .tol,
    ssRtol = .tol,
    ssAtolSens = .tol,
    ssRtolSens = .tol,
    cores = 1
  )))
}
.iiNames <- function(d) grep("^(rx__sens_)?(central|per)(_BY_|$)", names(d), value = TRUE)
.iiRel <- function(x, y) max(abs(x - y)) / max(1e-2, max(abs(y)))

# every state the port owns, sensitivities included, stays at zero
.iiExpectPortZero <- function(d, label) {
  .n <- grep("^(rx__sens_)?port", names(d), value = TRUE)
  expect_gt(length(.n), 1)
  expect_true(all(as.matrix(d[, .n]) == 0), label = paste(label, "port states are 0"))
}
# the highest order of `hi` against central differences of `lo`, one order lower
.iiExpectFd <- function(hi, lo, e, label, cs = .iiCs, p = .iiPar, tolerance = 1e-4) {
  .s <- .iiSolve(hi, e, p)
  .h <- 1e-4
  .n <- 0L
  for (.q in cs) {
    .pp <- .pm <- p
    .pp[.q] <- p[.q] + .h
    .pm[.q] <- p[.q] - .h
    .up <- .iiSolve(lo, e, .pp)
    .dn <- .iiSolve(lo, e, .pm)
    for (.i in .iiNames(.up)) {
      .nm <- paste0(if (!startsWith(.i, "rx__sens_")) "rx__sens_", sub("__$", "", .i), "_BY_", .q, "__")
      if (is.null(.s[[.nm]])) {
        next
      }
      .n <- .n + 1L
      expect_lt(.iiRel(.s[[.nm]], (.up[[.i]] - .dn[[.i]]) / (2 * .h)), tolerance, label = paste(label, .nm))
    }
  }
  expect_gte(.n, 2 * length(cs))
  .iiExpectPortZero(.s, label)
}

# one dose record per kind; td is in every model so the parameters do not change
.iiProps <- list(
  none = "f(@) <- exp(tf) * exp(0 * td)",
  dur = "f(@) <- exp(tf)\ndur(@) <- exp(td)",
  rate = "f(@) <- exp(tf)\nrate(@) <- 10 * exp(td)"
)
.iiKind <- list(
  bolus = list(prop = "none"),
  "fixed rate" = list(prop = "none", rate = 25),
  "fixed duration" = list(prop = "none", dur = 2.5),
  "modeled duration" = list(prop = "dur", rate = -2),
  "modeled rate" = list(prop = "rate", rate = -1)
)
.iiSched <- list(
  single = list(),
  addl = list(ii = 12, addl = 2),
  "ss=1" = list(ii = 12, ss = 1),
  "ss=2" = list(ii = 24, ss = 1, second = list(time = 5, ii = 24, ss = 2)),
  "evid=4" = list(second = list(time = 9.5, evid = 4))
)
.iiTxt <- function(prop, port) {
  .cmt <- if (port) "port" else "central"
  paste0(gsub("@", .cmt, paste0("alag(@) <- exp(tl)\n", .iiProps[[prop]])), if (port) .iiPort, .iiOde)
}
.iiEv <- function(kind, sched, cmt) {
  .dose <- c(list(amt = 100, cmt = cmt), .iiKind[[kind]][setdiff(names(.iiKind[[kind]]), "prop")])
  .second <- sched$second
  .e <- do.call(et, c(.dose, sched[setdiff(names(sched), "second")]))
  if (!is.null(.second)) {
    .e <- do.call(et, c(list(.e), .dose, .second))
  }
  et(.e, .iiObs)
}

# two modeled durations into one compartment, which no direct dosing reproduces
.iiBoth <- "
  alag(port) <- exp(tl)
  f(central) <- 1 - expit(tf)
  f(port) <- expit(tf)
  dur(central) <- exp(d1)
  dur(port) <- exp(d2)"
.iiBothPar <- c(.iiPar[c("tl", "tf", "vm", "km", "q", "q2")], d1 = log(2), d2 = log(5))
.iiBothCs <- c("tl", "d1", "d2", "tf")
.iiBothEv <- function(cmt, ...) {
  .e <- et(amt = 100, cmt = cmt[1], rate = -2, ...)
  if (length(cmt) > 1) {
    .e <- et(.e, amt = 100, cmt = cmt[2], rate = -2, ...)
  }
  et(.e, .iiObs)
}
