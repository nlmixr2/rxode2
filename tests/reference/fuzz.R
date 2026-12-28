# Fuzzer: random models x dose histories x solver settings, rxode2 against the
# independent reference in reference.R.  See README.md.

# ---- model families --------------------------------------------------------

# each family: spec for reference.R plus `draw()`, the random parameter values
.fzFamilies <- function() {
  .u <- function(a, b) exp(runif(1, log(a), log(b)))
  list(
    iv1 = list(
      states = "central",
      ode = list(central = "-cl/v*central"),
      out = list(cp = "central/v"),
      draw = function() c(cl = .u(0.5, 10), v = .u(5, 80))
    ),
    oral1 = list(
      states = c("depot", "central"),
      ode = list(depot = "-ka*depot", central = "ka*depot - cl/v*central"),
      out = list(cp = "central/v"),
      draw = function() c(ka = .u(0.2, 3), cl = .u(0.5, 10), v = .u(5, 80))
    ),
    oral1p = list(
      # every dosing property modeled
      states = c("depot", "central"),
      ode = list(depot = "-ka*depot", central = "ka*depot - cl/v*central"),
      f = list(depot = "fd", central = "fc"),
      alag = list(depot = "lgd", central = "lgc"),
      dur = list(depot = "dd", central = "dc"),
      rate = list(depot = "rd", central = "rc"),
      out = list(cp = "central/v"),
      draw = function() {
        c(
          ka = .u(0.2, 3),
          cl = .u(0.5, 10),
          v = .u(5, 80),
          fd = .u(0.2, 1.5),
          fc = .u(0.2, 1.5),
          lgd = round(.u(0.1, 3), 3),
          lgc = round(.u(0.1, 3), 3),
          dd = round(.u(0.5, 6), 3),
          dc = round(.u(0.5, 6), 3),
          rd = .u(10, 100),
          rc = .u(10, 100)
        )
      }
    ),
    oral2 = list(
      states = c("depot", "central", "peri"),
      ode = list(
        depot = "-ka*depot",
        central = "ka*depot - (cl + q)/v*central + q/v2*peri",
        peri = "q/v*central - q/v2*peri"
      ),
      f = list(depot = "fd"),
      alag = list(depot = "lgd"),
      out = list(cp = "central/v"),
      draw = function() {
        c(
          ka = .u(0.2, 3),
          cl = .u(0.5, 10),
          v = .u(5, 80),
          q = .u(0.5, 10),
          v2 = .u(5, 100),
          fd = .u(0.2, 1.5),
          lgd = round(.u(0.1, 3), 3)
        )
      }
    ),
    cov1 = list(
      # time-varying covariate on clearance and in the output
      states = c("depot", "central"),
      covs = "wt",
      pre = list(cl = "tcl*(wt/70)^0.75"),
      ode = list(depot = "-ka*depot", central = "ka*depot - cl/v*central"),
      out = list(cp = "central/v", wtOut = "wt"),
      draw = function() c(ka = .u(0.2, 3), tcl = .u(0.5, 10), v = .u(5, 80))
    ),
    mm = list(
      # Michaelis-Menten elimination
      states = c("depot", "central"),
      ode = list(depot = "-ka*depot", central = "ka*depot - vm*central/(km*v + central) - cl/v*central"),
      out = list(cp = "central/v"),
      draw = function() c(ka = .u(0.2, 3), vm = .u(1, 20), km = .u(0.2, 5), cl = .u(0.5, 5), v = .u(5, 80))
    ),
    idr = list(
      # indirect response with a nonzero baseline
      states = c("depot", "central", "eff"),
      ode = list(
        depot = "-ka*depot",
        central = "ka*depot - cl/v*central",
        eff = "kin*(1 - central/v/(ic50 + central/v)) - kout*eff"
      ),
      init = list(eff = "kin/kout"),
      out = list(cp = "central/v"),
      draw = function() {
        c(ka = .u(0.2, 3), cl = .u(0.5, 10), v = .u(5, 80), kin = .u(0.5, 10), kout = .u(0.05, 1), ic50 = .u(0.1, 5))
      }
    ),
    mtime = list(
      # clearance changes at a modeled time
      noSs = TRUE, # what `t` is during a steady-state advance is not documented
      states = c("depot", "central"),
      mtime = list(mt = "tm"),
      ode = list(depot = "-ka*depot", central = "ka*depot - cl/v*(1 + step(mt))*central"),
      out = list(cp = "central/v"),
      draw = function() c(ka = .u(0.2, 3), cl = .u(0.5, 10), v = .u(5, 80), tm = round(runif(1, 3, 40), 3))
    ),
    tvode = list(
      # time in the right-hand side
      states = c("a", "b"),
      ode = list(a = "-k1*a*(1 + amp*sin(0.2618*t))", b = "k1*a - k2*b"),
      out = list(s = "a + b"),
      noSs = TRUE,
      draw = function() c(k1 = .u(0.05, 1), k2 = .u(0.05, 1), amp = runif(1, 0, 0.9))
    ),
    tmdd = list(
      # stiff target-mediated disposition
      states = c("central", "tar", "cplx"),
      stiff = TRUE,
      ode = list(
        central = "-cl/v*central - kon*central/v*tar*v + koff*cplx*v",
        tar = "ksyn - kdeg*tar - kon*central/v*tar + koff*cplx",
        cplx = "kon*central/v*tar - (koff + kint)*cplx"
      ),
      init = list(tar = "ksyn/kdeg"),
      noSs2 = TRUE,
      out = list(cp = "central/v"),
      draw = function() {
        c(
          cl = .u(0.2, 2),
          v = .u(3, 20),
          kon = .u(0.5, 20),
          koff = .u(0.01, 1),
          ksyn = .u(0.1, 2),
          kdeg = .u(0.05, 0.5),
          kint = .u(0.02, 0.5)
        )
      }
    )
  )
}

# rxode2 mini-language text of a spec
.fzRx <- function(spec) {
  .tr <- function(x) gsub("\\bstep\\(([^()]*)\\)", "(t >= \\1)", x, perl = TRUE)
  .p <- function(fmt, x) if (length(x)) sprintf(fmt, names(x), .tr(unlist(x)))
  paste(
    c(
      sprintf("cmt(%s);", spec$states),
      .p("mtime(%s) = %s;", spec$mtime),
      .p("%s = %s;", spec$pre),
      .p("%s(0) = %s;", spec$init),
      .p("d/dt(%s) = %s;", spec$ode[spec$states]),
      .p("f(%s) = %s;", spec$f),
      .p("alag(%s) = %s;", spec$alag),
      .p("dur(%s) = %s;", spec$dur),
      .p("rate(%s) = %s;", spec$rate),
      .p("%s = %s;", spec$out)
    ),
    collapse = "\n"
  )
}

# ---- dose histories --------------------------------------------------------

.fzFeatures <- c(
  "bolus",
  "rate",
  "dur",
  "modRate",
  "modDur",
  "addl",
  "ss1",
  "ss2",
  "ssInf",
  "reset",
  "resetDose",
  "replace",
  "multiply",
  "off"
)

# one random dose history; attribute "features" lists what it contains
.fzEvents <- function(spec, nObs = 12L, features = .fzFeatures) {
  .st <- spec$states
  .cmts <- if ("central" %in% .st) intersect(.st, c("depot", "central")) else .st[1L]
  .used <- character()
  .has <- function(x) x %in% features
  .rows <- list()
  .add <- function(...) .rows[[length(.rows) + 1L]] <<- data.frame(..., stringsAsFactors = FALSE)
  .t <- 0
  for (.i in seq_len(sample(1:4, 1L))) {
    .cmt <- sample(.cmts, 1L)
    .evid <- 1
    .rate <- .dur <- .ii <- .addl <- .ss <- 0
    .amt <- round(exp(runif(1, log(10), log(500))), 1)
    .kinds <- intersect(
      c("bolus", "rate", "dur", if (!is.null(spec$rate[[.cmt]])) "modRate", if (!is.null(spec$dur[[.cmt]])) "modDur"),
      features
    )
    .kind <- sample(.kinds, 1L)
    .used <- c(.used, .kind)
    if (.kind == "rate") {
      .rate <- round(.amt / runif(1, 0.5, 8), 2)
    }
    if (.kind == "dur") {
      .dur <- round(runif(1, 0.5, 8), 2)
    }
    if (.kind == "modRate") {
      .rate <- -1
    }
    if (.kind == "modDur") {
      .rate <- -2
    }
    .z <- runif(1)
    if (.has("ss1") && !isTRUE(spec$noSs) && .z < 0.25) {
      .ss <- 1
      .used <- c(.used, "ss1")
    } else if (.has("ss2") && !isTRUE(spec$noSs) && !isTRUE(spec$noSs2) && is.null(spec$init) && .i > 1L && .z < 0.35) {
      .ss <- 2
      .used <- c(.used, "ss2")
    }
    if (.ss > 0) {
      .ii <- sample(c(8, 12, 24), 1L)
    }
    if (.has("addl") && runif(1) < 0.4) {
      .addl <- sample(1:4, 1L)
      if (.ii == 0) {
        .ii <- sample(c(6, 8, 12, 24), 1L)
      }
      .used <- c(.used, "addl")
    }
    if (.has("resetDose") && .i > 1L && .ss == 0 && runif(1) < 0.12) {
      .evid <- 4
      .used <- c(.used, "resetDose")
    }
    if (.has("ssInf") && !isTRUE(spec$noSs) && runif(1) < 0.06) {
      .used <- c(.used, "ssInf")
      .add(
        time = .t,
        evid = 1,
        cmt = .cmt,
        amt = 0,
        rate = round(runif(1, 1, 20), 2),
        dur = 0,
        ii = 0,
        addl = 0,
        ss = 1
      )
    } else {
      .add(time = .t, evid = .evid, cmt = .cmt, amt = .amt, rate = .rate, dur = .dur, ii = .ii, addl = .addl, ss = .ss)
    }
    .t <- .t + round(runif(1, 1, 30), 2)
  }
  .one <- function(what, p, evid, amt = 0, neg = FALSE) {
    if (.has(what) && runif(1) < p) {
      .used <<- c(.used, what)
      .c <- sample(.cmts, 1L)
      .add(
        time = round(runif(1, 2, .t + 10), 2) + 0.003,
        evid = evid,
        cmt = paste0(if (neg) "-", .c),
        amt = amt,
        rate = 0,
        dur = 0,
        ii = 0,
        addl = 0,
        ss = 0
      )
    }
  }
  .one("reset", 0.12, 3)
  .one("replace", 0.12, 5, round(runif(1, 5, 100), 1))
  .one("multiply", 0.12, 6, round(runif(1, 0.1, 2), 2))
  .one("off", 0.1, 2, neg = TRUE)
  .ev <- do.call(rbind, .rows)
  .obs <- sort(unique(c(
    if (runif(1) < 0.5) .ev$time[1:min(2L, nrow(.ev))],
    round(runif(nObs, 0, .t + 24), 1) + 0.007
  )))
  .ev <- rbind(
    .ev,
    data.frame(time = .obs, evid = 0, cmt = .st[1L], amt = 0, rate = 0, dur = 0, ii = 0, addl = 0, ss = 0)
  )
  .ev <- .ev[order(.ev$time, .ev$evid == 0), ]
  for (.c in spec$covs) {
    .ut <- unique(.ev$time)
    .lv <- round(
      cumsum(c(
        70,
        sample(c(0, 0, 1), length(.ut) - 1L, TRUE) *
          runif(length(.ut) - 1L, -20, 20)
      )),
      1
    )
    .ev[[.c]] <- pmax(.lv, 20)[match(.ev$time, .ut)]
  }
  rownames(.ev) <- NULL
  attr(.ev, "features") <- unique(.used)
  .ev
}

# ---- run and compare -------------------------------------------------------

# n cases of one family from one seed
fzCases <- function(family, seed, n = 20L, ...) {
  .spec <- .fzFamilies()[[family]]
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  lapply(seq_len(n), function(i) {
    .par <- .spec$draw()
    .ev <- .fzEvents(.spec, ...)
    list(
      id = sprintf("%s-%d-%d", family, seed, i),
      family = family,
      params = .par,
      ev = .ev,
      features = attr(.ev, "features")
    )
  })
}

# solve all cases with rxode2 in one call: list of data frames
fzRxSolve <- function(mod, cases, ...) {
  .ev <- do.call(rbind, lapply(seq_along(cases), function(i) cbind(id = i, cases[[i]]$ev)))
  .par <- do.call(rbind, lapply(cases, function(x) as.data.frame(as.list(x$params))))
  .arg <- list(object = mod, params = .par, events = .ev, returnType = "data.frame", addDosing = NULL, ...)
  .def <- list(atol = 1e-11, rtol = 1e-10, ssAtol = 1e-10, ssRtol = 1e-10, maxSS = 5000L, maxsteps = 500000L)
  .arg <- c(.arg, .def[setdiff(names(.def), names(.arg))])
  .s <- suppressWarnings(do.call(rxode2::rxSolve, .arg))
  if (is.null(.s$id)) {
    .s$id <- 1L
  }
  split(.s, factor(.s$id, levels = seq_along(cases)))
}

# largest difference relative to the size of each output in that subject
fzDiff <- function(rx, ref, cols) {
  if (nrow(rx) != nrow(ref) || !isTRUE(all.equal(rx$time, ref$time))) {
    return(Inf)
  }
  .d <- vapply(
    cols,
    function(.c) {
      .sc <- max(abs(ref[[.c]]), 1e-6)
      .x <- abs(rx[[.c]] - ref[[.c]]) / .sc
      if (anyNA(.x)) Inf else max(.x)
    },
    0
  )
  max(.d)
}

# one family, one seed: data frame of disagreements plus coverage
fzRun <- function(family, seed, n = 20L, methods = "liblsoda", tol = 1e-6, covMethod = "locf", ...) {
  .spec <- .fzFamilies()[[family]]
  .mod <- rxode2::rxode2(.fzRx(.spec))
  .cases <- fzCases(family, seed, n, ...)
  .ref <- lapply(.cases, function(x) {
    tryCatch(
      refSolve(.spec, x$ev, x$params, covMethod = covMethod, modAsDose = TRUE, ssInfWaits = TRUE),
      error = function(e) {
        conditionMessage(e)
      }
    )
  })
  .cols <- c(.spec$states, names(.spec$out))
  do.call(
    rbind,
    lapply(methods, function(.me) {
      .rx <- tryCatch(fzRxSolve(.mod, .cases, method = .me, covsInterpolation = covMethod), error = function(e) {
        conditionMessage(e)
      })
      do.call(
        rbind,
        lapply(seq_along(.cases), function(i) {
          .d <- if (is.character(.ref[[i]])) {
            NA_real_
          } else if (is.character(.rx)) {
            Inf
          } else {
            fzDiff(.rx[[i]], .ref[[i]], .cols)
          }
          data.frame(
            id = .cases[[i]]$id,
            family = family,
            method = .me,
            covMethod = covMethod,
            diff = .d,
            ok = !is.na(.d) && .d <= tol,
            features = paste(sort(.cases[[i]]$features), collapse = "+"),
            msg = if (is.character(.ref[[i]])) {
              .ref[[i]]
            } else if (is.character(.rx)) {
              .rx
            } else {
              ""
            }
          )
        })
      )
    })
  )
}

# reduce a failing case to a minimal one: drop records and simplify doses while
# rxode2 and the reference still disagree
fzShrink <- function(case, tol = 1e-6, covMethod = "locf", mod = NULL, ...) {
  .spec <- .fzFamilies()[[case$family]]
  if (is.null(mod)) {
    mod <- rxode2::rxode2(.fzRx(.spec))
  }
  .cols <- c(.spec$states, names(.spec$out))
  .bad <- function(ev) {
    if (!any(ev$evid == 0)) {
      return(FALSE)
    }
    .ref <- try(
      refSolve(.spec, ev, case$params, covMethod = covMethod, modAsDose = TRUE, ssInfWaits = TRUE),
      silent = TRUE
    )
    if (inherits(.ref, "try-error")) {
      return(FALSE)
    }
    .x <- case
    .x$ev <- ev
    .rx <- try(fzRxSolve(mod, list(.x), covsInterpolation = covMethod, ...)[[1L]], silent = TRUE)
    if (inherits(.rx, "try-error")) {
      return(FALSE)
    }
    fzDiff(.rx, .ref, .cols) > tol
  }
  .ev <- case$ev
  if (!.bad(.ev)) {
    return(NULL)
  }
  repeat {
    .n <- nrow(.ev)
    for (.i in rev(seq_len(nrow(.ev)))) {
      .e <- .ev[-.i, ]
      if (nrow(.e) && .bad(.e)) .ev <- .e
    }
    .chg <- FALSE
    for (.i in which(.ev$evid != 0)) {
      for (.s in list(
        c(addl = 0),
        c(ss = 0, ii = 0, addl = 0),
        c(ss = 0),
        c(rate = 0, dur = 0),
        c(addl = 1),
        c(evid = 1)
      )) {
        .e <- .ev
        for (.v in names(.s)) {
          .e[[.v]][.i] <- .s[[.v]]
        }
        if (.e$addl[.i] == 0 && .e$ss[.i] == 0) {
          .e$ii[.i] <- 0
        }
        if (identical(names(.s), "addl") && .s[["addl"]] >= .ev$addl[.i]) {
          next
        }
        if (.ev$evid[.i] == 4 || !"evid" %in% names(.s)) {
          if (!identical(.e, .ev) && .bad(.e)) {
            .ev <- .e
            .chg <- TRUE
          }
        }
      }
    }
    if (nrow(.ev) == .n && !.chg) break
  }
  case$ev <- .ev
  case$rx <- fzRxSolve(mod, list(case), covsInterpolation = covMethod, ...)[[1L]]
  case$ref <- refSolve(.spec, .ev, case$params, covMethod = covMethod, modAsDose = TRUE, ssInfWaits = TRUE)
  case
}
