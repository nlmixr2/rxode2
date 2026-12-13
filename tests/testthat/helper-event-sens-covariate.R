## Shared by test-event-sens-covariate-*.R: forward event sensitivities of a
## modeled f() reading a time-varying covariate, against central differences.
## Building a model's symbolic sensitivities costs seconds, so every file draws
## on the few models below, built once per session at the highest order any
## file checks; the differences are taken of the model's own lower-order
## columns, so no plain or lower-order model is built.

# every interpolation a covariate can have
.esCovInterp <- c("locf", "nocb", "linear", "spline", "pchip")

# a WT that changes at every record, curved so spline/pchip differ from linear
.esCovWt <- function(time) 70 + 3 * time + 0.2 * time^2

.esCovBase <- "d/dt(depot) = -exp(lka)*depot
d/dt(central) = exp(lka)*depot - exp(lcl-lv)*central
f(depot) = exp(tf + b*WT/100)
alag(depot) = exp(tl)
"

# the models: text, sensitivity directions and order
.esCovDefs <- list(
  # f() reads the covariate through a lagged arrival
  base = list(txt = .esCovBase, cs = c("tf", "b", "tl"), ord = 3L),
  # base at first order: doseAtRecord refuses higher orders of a lagged data
  # infusion whose f() differs at the lagged time
  base1 = list(txt = .esCovBase, cs = c("tf", "b", "tl"), ord = 1L),
  # alag() reads it too (tw moves the lag as tl does: tl with tw at third order
  # costs a 20 s build)
  tw = list(
    txt = sub("exp(tl)", "exp(tl + tw*WT/100)", .esCovBase, fixed = TRUE),
    cs = c("b", "tw"),
    ord = 3L
  ),
  # a modeled rate() that reads the covariate too, and a modeled dur()
  mrate = list(txt = paste0(.esCovBase, "rate(depot) = exp(td)\n"), cs = c("b", "tl", "td"), ord = 3L),
  # rate() reading the covariate as well (the rate() rows of d3F)
  mrateWT = list(txt = paste0(.esCovBase, "rate(depot) = exp(td + c*WT/100)\n"), cs = c("b", "tl", "td"), ord = 3L),
  mdur = list(txt = paste0(.esCovBase, "dur(depot) = exp(tdd)\n"), cs = c("b", "tl", "tdd"), ord = 3L),
  nolag = list(txt = sub("alag(depot) = exp(tl)\n", "", .esCovBase, fixed = TRUE), cs = c("tf", "b"), ord = 1L),
  # THETA[n] and a dotted name in alag() that are not directions, a dotted
  # direction in each, and a covariate named like a symengine constant (E)
  names = list(
    txt = "d/dt(depot) = -exp(lka)*depot
d/dt(central) = exp(lka)*depot - exp(lcl-lv)*central
f(depot) = exp(tf + b*E/100 + eta.f)
alag(depot) = exp(THETA[1] + t.l + a.x)
",
    cs = c("eta.f", "t.l"),
    ord = 1L
  ),
  # mtime() and a dose pushed with evid_() (only when a record falls in [4, 4.4))
  misc = list(
    txt = paste0(.esCovBase, "mtime(t1) = exp(tm)\nif (t >= 4 && t < 4.4) evid_(5.2, 1, 200, 1, 0, 0, 0, 0)\n"),
    cs = c("tf", "b", "tl", "tm"),
    ord = 1L
  )
)

# the parameters every model reads
.esCovP <- c(
  lka = log(1.2),
  lcl = log(3),
  lv = log(30),
  tf = 0.1,
  b = 1,
  tl = log(3),
  tw = 0.1,
  td = log(160),
  c = 0.5,
  tdd = log(2),
  eta.f = 0.05,
  `THETA[1]` = log(3),
  t.l = 0,
  a.x = 0,
  tm = log(5.5)
)

.esCovModels <- new.env(parent = emptyenv())
# model `name` of .esCovDefs, built once per session
.esCovModel <- function(name) {
  .m <- .esCovModels[[name]]
  if (is.null(.m)) {
    .d <- .esCovDefs[[name]]
    .m <- switch(
      .d$ord,
      rxode2(.d$txt, calcSens = .d$cs),
      rxode2(.d$txt, calcSens = .d$cs, calcSens2 = .d$cs),
      rxode2(.d$txt, calcSens = .d$cs, calcSens2 = .d$cs, calcSens3 = .d$cs)
    )
    assign(name, .m, envir = .esCovModels)
  }
  .m
}

# sensitivity column name rx__sens_<state>_BY_<p>_BY_..__
.esCovNm <- function(...) {
  .a <- c(...)
  paste0("rx__sens_", .a[1], "_BY_", paste(.a[-1], collapse = "_BY_"), "__")
}

# solve of model `name` at the observation times `obs`; `...` goes to rxSolve()
.esCovSolver <- function(name, ev, obs, ...) {
  .m <- .esCovModel(name)
  function(pp) {
    .s <- as.data.frame(rxSolve(.m, pp, ev, atol = 1e-12, rtol = 1e-12, atolSens = 1e-12, rtolSens = 1e-12, ...))
    .s[.s$time %in% obs, ]
  }
}

# central difference of every column of solve(pp) in parameter q: each
# perturbed solve serves all of its columns
.esCovFdAll <- function(solve, p, q, h = 3e-5) {
  .a <- p
  .b <- p
  .a[q] <- .a[q] + h
  .b[q] <- .b[q] - h
  .u <- solve(.a)
  .l <- solve(.b)
  .n <- names(.u)[vapply(.u, is.numeric, logical(1))]
  lapply(stats::setNames(.n, .n), function(.c) (.u[[.c]] - .l[[.c]]) / (2 * h))
}

# max relative error of the first-order sensitivities of depot and central to
# `cs` (default: the model's directions) of model `name`, against differences
# of its states; `...` goes to rxSolve()
.esCovFirst <- function(name, ev, obs, cs = .esCovDefs[[name]]$cs, p = .esCovP, h = 3e-5, ...) {
  .sl <- .esCovSolver(name, ev, obs, ...)
  .s <- .sl(p)
  vapply(
    cs,
    function(.q) {
      .r <- .esCovFdAll(.sl, p, .q, h)
      .den <- max(abs(c(.r$depot, .r$central)))
      max(abs(c(.s[[.esCovNm("depot", .q)]] - .r$depot, .s[[.esCovNm("central", .q)]] - .r$central))) / .den
    },
    numeric(1)
  )
}

# max relative error of the second (third) order sensitivities of depot and
# central (central) of model `name` against differences of its first (second)
# order ones, with the number of columns compared; `...` goes to rxSolve()
.esCovHigher <- function(name, ev, obs, p = .esCovP, ...) {
  .cs <- .esCovDefs[[name]]$cs
  .sl <- .esCovSolver(name, ev, obs, ...)
  .s <- .sl(p)
  .w <- c(second = 0, third = 0, n2 = 0, n3 = 0)
  .err <- function(a, r) max(abs(a - r)) / max(abs(r), 1e-8)
  for (.q in .cs) {
    .d <- .esCovFdAll(.sl, p, .q)
    for (.p in .cs) {
      for (.st in c("depot", "central")) {
        .col <- .esCovNm(.st, .p, .q)
        if (.col %in% names(.s)) {
          .w["second"] <- max(.w["second"], .err(.s[[.col]], .d[[.esCovNm(.st, .p)]]))
          .w["n2"] <- .w["n2"] + 1
        }
      }
      for (.r in .cs) {
        .col <- .esCovNm("central", .r, .p, .q)
        if (.col %in% names(.s)) {
          .w["third"] <- max(.w["third"], .err(.s[[.col]], .d[[.esCovNm("central", .r, .p)]]))
          .w["n3"] <- .w["n3"] + 1
        }
      }
    }
  }
  .w
}

# a dose of 320 into depot at 0 (`...` sets columns of the dose row: rate, dur,
# ii, addl, ss, evid) with observations at `obs`, WT at every record
.esCovEv <- function(obs = c(1, 2, 2.5, 4, 5, 6.5, 8, 9.5, 12, 14), ...) {
  .ev <- data.frame(
    time = c(0, obs),
    evid = c(1, rep(0, length(obs))),
    amt = c(320, rep(0, length(obs))),
    cmt = c("depot", rep(NA, length(obs))),
    id = 1L
  )
  .a <- list(...)
  for (.n in names(.a)) {
    .ev[[.n]] <- c(.a[[.n]], rep(0, length(obs)))
  }
  .ev$WT <- .esCovWt(.ev$time)
  .ev
}
