# Independent reference solver for rxode2.
#
# Written from the published documentation only (dataset columns, dosing event
# types, classic evid, covariates, rxSolve() help) and NONMEM's documented EVID
# 0-4 behavior.  Do NOT consult rxode2's src/ or inst/include/ when changing
# this file: see README.md.  Base R only; rxode2 is never loaded here.
#
# Everything is written so that it also works in complex arithmetic: a parameter
# perturbed by 1i*h gives the exact derivative of the whole solve, moving event
# times included (complex-step differentiation).

.refCs <- 1e-30 # complex-step size

# ---- integrators -----------------------------------------------------------

# scaled error norm; an imaginary part is judged on its own scale (value/.refCs)
.refNorm <- function(e, y, rtol, atol) {
  .r <- max(abs(Re(e)) / (atol + rtol * abs(Re(y))))
  if (is.complex(e) || is.complex(y)) {
    .r <- max(.r, abs(Im(e)) / .refCs / (atol + rtol * abs(Im(y)) / .refCs))
  }
  .r
}

# Gragg-Bulirsch-Stoer extrapolation with step control; `s` runs over [0, 1] so
# the end points may be complex
.refGbs <- function(f, y, t0, t1, rtol, atol) {
  .len <- t1 - t0
  if (Re(.len) <= 0) {
    if (.len == 0) {
      return(y)
    }
    # moving event times that tie in value: a first-order step is exact here
    return(y + .len * f(t0, y))
  }
  .n <- 2L * (1:9)
  .s <- 0
  .ds <- min(1, 0.5 / Re(.len))
  .it <- 0L
  while (.s < 1) {
    .it <- .it + 1L
    if (.it > 20000L) {
      stop("reference: too many steps")
    }
    .last <- .s + .ds >= 1 - 1e-13
    if (.last) {
      .ds <- 1 - .s
    }
    .H <- .ds * .len
    .ta <- t0 + .s * .len
    .f0 <- f(.ta, y)
    .prev <- vector("list", 9L)
    .ok <- FALSE
    for (.k in 1:9) {
      .m <- .n[.k]
      .h <- .H / .m
      .z0 <- y
      .z1 <- y + .h * .f0
      for (.j in seq_len(.m - 1L)) {
        .z2 <- .z0 + 2 * .h * f(.ta + .j * .h, .z1)
        .z0 <- .z1
        .z1 <- .z2
      }
      .cur <- vector("list", 9L)
      .cur[[1L]] <- 0.5 * (.z1 + .z0 + .h * f(.ta + .H, .z1))
      if (.k > 1L) {
        for (.j in 2:.k) {
          .cur[[.j]] <- .cur[[.j - 1L]] +
            (.cur[[.j - 1L]] - .prev[[.j - 1L]]) / ((.m / .n[.k - .j + 1L])^2 - 1)
        }
      }
      if (anyNA(.cur[[.k]]) || !all(is.finite(Re(.cur[[.k]])))) {
        break
      }
      if (.k >= 3L) {
        .err <- .refNorm(.cur[[.k]] - .cur[[.k - 1L]], .cur[[.k]], rtol, atol)
        if (.err <= 1) {
          .ok <- TRUE
          break
        }
      }
      .prev <- .cur
    }
    if (.ok) {
      y <- .cur[[.k]]
      .s <- if (.last) 1 else .s + .ds
      .ds <- .ds *
        (if (.k <= 5L) {
          2
        } else if (.k <= 7L) {
          1.3
        } else {
          0.9
        })
    } else {
      .ds <- .ds / 3
      if (.ds < 1e-14) stop("reference: step size underflow")
    }
  }
  y
}

# extrapolated linearly implicit Euler, for stiff models
.refSeulex <- function(f, y, t0, t1, rtol, atol) {
  .len <- t1 - t0
  if (Re(.len) <= 0) {
    if (.len == 0) {
      return(y)
    }
    return(y + .len * f(t0, y))
  }
  .nn <- length(y)
  .n <- 1:12
  .s <- 0
  .ds <- min(1, 1e-2 / Re(.len))
  .it <- 0L
  .jac <- function(t, y) {
    .y <- Re(y)
    .t <- Re(t)
    .J <- matrix(0, .nn, .nn)
    for (.i in seq_len(.nn)) {
      .d <- 1e-6 * max(1e-3, abs(.y[.i]))
      .u <- .l <- .y
      .u[.i] <- .u[.i] + .d
      .l[.i] <- .l[.i] - .d
      .J[, .i] <- Re(f(.t, .u) - f(.t, .l)) / (2 * .d)
    }
    .J
  }
  .I <- diag(.nn)
  while (.s < 1) {
    .it <- .it + 1L
    if (.it > 50000L) {
      stop("reference: too many steps (stiff)")
    }
    .last <- .s + .ds >= 1 - 1e-13
    if (.last) {
      .ds <- 1 - .s
    }
    .H <- .ds * .len
    .ta <- t0 + .s * .len
    .J <- .jac(.ta, y)
    .prev <- vector("list", 12L)
    .ok <- FALSE
    for (.k in 1:12) {
      .m <- .n[.k]
      .h <- .H / .m
      .W <- solve(.I - .h * .J)
      .z <- y
      for (.j in seq_len(.m)) {
        .z <- .z + as.vector(.W %*% (.h * f(.ta + .j * .h, .z)))
      }
      .cur <- vector("list", 12L)
      .cur[[1L]] <- .z
      if (.k > 1L) {
        for (.j in 2:.k) {
          .cur[[.j]] <- .cur[[.j - 1L]] +
            (.cur[[.j - 1L]] - .prev[[.j - 1L]]) / (.m / .n[.k - .j + 1L] - 1)
        }
      }
      if (anyNA(.cur[[.k]]) || !all(is.finite(Re(.cur[[.k]])))) {
        break
      }
      if (.k >= 4L) {
        .err <- .refNorm(.cur[[.k]] - .cur[[.k - 1L]], .cur[[.k]], rtol, atol)
        if (.err <= 1) {
          .ok <- TRUE
          break
        }
      }
      .prev <- .cur
    }
    if (.ok) {
      y <- .cur[[.k]]
      .s <- if (.last) 1 else .s + .ds
      .ds <- .ds *
        (if (.k <= 7L) {
          2.5
        } else if (.k <= 10L) {
          1.4
        } else {
          0.9
        })
    } else {
      .ds <- .ds / 3
      if (.ds < 1e-14) stop("reference: step size underflow (stiff)")
    }
  }
  y
}

# ---- covariates ------------------------------------------------------------

# value of covariate `x` recorded at `tt` (increasing) at time `t`.  Strictly
# inside an interval the method decides; on a record the record's value is used
.refCov <- function(t, tt, x, method) {
  .ok <- !is.na(x)
  .n <- length(tt)
  .t <- Re(t)
  .on <- which(tt == .t & .ok)
  if (length(.on)) {
    return(x[.on[length(.on)]])
  }
  .lo <- which(tt <= .t & .ok)
  .hi <- which(tt >= .t & .ok)
  if (!length(.lo) && !length(.hi)) {
    return(NA_real_)
  }
  if (!length(.lo)) {
    return(x[.hi[1L]])
  }
  if (!length(.hi)) {
    return(x[.lo[length(.lo)]])
  }
  .a <- .lo[length(.lo)]
  .b <- .hi[1L]
  switch(
    method,
    locf = x[.a],
    nocb = x[.b],
    midpoint = 0.5 * (x[.a] + x[.b]),
    linear = x[.a] + (x[.b] - x[.a]) * (t - tt[.a]) / (tt[.b] - tt[.a]),
    stop("reference: covariate method ", method)
  )
}

# ---- model -----------------------------------------------------------------

# spec: list(states, ode, params, pre, out, init, f, alag, dur, rate, mtime,
#            covs, stiff); expressions are strings in the common R/rxode2 subset.
# `step(x)` is 1 from time x onward (rxode2 text: (t >= x)).
.refCompile <- function(spec, params) {
  .env <- new.env(parent = baseenv())
  for (.n in names(params)) {
    assign(.n, params[[.n]], envir = .env)
  }
  .tr <- function(x) gsub("\\bstep\\(", ".step(", x, perl = TRUE)
  .st <- spec$states
  .ln <- c(sprintf("%s <- .y[%d]", .st, seq_along(.st)))
  .pre <- if (length(spec$pre)) sprintf("%s <- %s", names(spec$pre), .tr(unlist(spec$pre)))
  .cov <- if (length(spec$covs)) sprintf("%s <- .c[[%d]]", spec$covs, seq_along(spec$covs))
  .mt <- if (length(spec$mtime)) sprintf("%s <- %s", names(spec$mtime), unlist(spec$mtime))
  .hd <- c("function(t, .y, .c, .ts) {", ".step <- function(x) as.numeric(.ts >= Re(x))", .cov, .mt, .ln, .pre)
  .mk <- function(body) eval(parse(text = c(.hd, body, "}")), envir = .env)
  .vec <- function(x) paste0("c(", paste(.tr(unlist(x)), collapse = ", "), ")")
  .prop <- function(x) {
    lapply(x, function(e) .mk(.tr(e)))
  }
  list(
    states = .st,
    rhs = .mk(.vec(spec$ode[.st])),
    out = if (length(spec$out)) .mk(.vec(spec$out)),
    init = vapply(
      .st,
      function(s) {
        if (is.null(spec$init[[s]])) {
          return(0i)
        }
        as.complex(eval(parse(text = spec$init[[s]]), .env))
      },
      0i,
      USE.NAMES = FALSE
    ),
    f = .prop(spec$f),
    alag = .prop(spec$alag),
    dur = .prop(spec$dur),
    rate = .prop(spec$rate),
    mtime = lapply(spec$mtime, function(e) eval(parse(text = e), .env))
  )
}

# ---- solve one subject -----------------------------------------------------

# ev: data.frame(time, evid, cmt, amt, rate, dur, ii, addl, ss, <covs>); cmt is
#     a state name ("-name" with evid 2 turns it off).  rate -1/-2 are modeled.
# modAsDose: apply f() and alag() to replace/multiply (evid 5/6) records, which
#     rxode2 does and its documentation does not say (README.md, open decisions)
# ssInfWaits: a constant-infusion steady state (ss, ii = 0) into a compartment
#     with alag() starts only once the lag has passed, which rxode2 does and its
#     documentation does not say (README.md)
# returns one row per observation (evid 0) in time order
refSolve <- function(
  spec,
  ev,
  params = spec$params,
  covMethod = "locf",
  rtol = 1e-11,
  atol = 1e-13,
  ssReset = FALSE,
  resetCancelsPending = TRUE,
  modAsDose = FALSE,
  ssInfWaits = FALSE
) {
  .cplx <- any(vapply(params, is.complex, NA))
  .m <- .refCompile(spec, params)
  .st <- .m$states
  .ns <- length(.st)
  .y0 <- if (.cplx) .m$init else Re(.m$init)
  .int <- if (isTRUE(spec$stiff)) .refSeulex else .refGbs
  ev <- .refDefaults(ev, .st)
  ev <- ev[order(ev$time), ]
  # covariate table: one value per distinct record time
  .ct <- ev$time
  .covAt <- function(t) {
    lapply(spec$covs, function(.v) .refCov(t, .ct, ev[[.v]], covMethod))
  }
  .linCov <- length(spec$covs) && covMethod == "linear"
  y <- .y0
  .off <- rep(FALSE, .ns)
  # active infusions: list of list(cmt, rate, end, id)
  .inf <- list()
  .rateVec <- function(inf) {
    .r <- rep(0, .ns)
    for (.i in inf) {
      .r[.i$cmt] <- .r[.i$cmt] + .i$rate
    }
    .r
  }
  # integrate from a to b with constant input r; covariates of `covT` if given
  .go <- function(y, a, b, r, covT = NULL) {
    if (Re(b) < Re(a)) {
      return(y)
    }
    .ts <- (Re(a) + Re(b)) / 2
    .on <- as.numeric(!.off)
    if (is.null(covT) && .linCov) {
      .f <- function(t, x) (.m$rhs(t, x, .covAt(t), .ts) + r) * .on
    } else {
      .c <- if (is.null(covT)) .covAt(.ts) else .covAt(covT)
      .f <- function(t, x) (.m$rhs(t, x, .c, .ts) + r) * .on
    }
    .int(.f, y, a, b, rtol, atol)
  }
  .prop <- function(what, cmt, t, default) {
    .e <- .m[[what]][[.st[cmt]]]
    if (is.null(.e)) {
      return(default)
    }
    .e(t, y, .covAt(t), Re(t))
  }
  # amount, rate and duration of a dose given at t
  .dose <- function(rec, t) {
    .F <- .prop("f", rec$cmt, t, 1)
    if (rec$rate > 0) {
      return(list(rate = rec$rate, dur = .F * rec$amt / rec$rate))
    }
    if (rec$dur > 0) {
      return(list(rate = .F * rec$amt / rec$dur, dur = rec$dur))
    }
    if (rec$rate == -1) {
      .R <- .prop("rate", rec$cmt, t, stop("rate() missing"))
      return(list(rate = .R, dur = .F * rec$amt / .R))
    }
    if (rec$rate == -2) {
      .D <- .prop("dur", rec$cmt, t, stop("dur() missing"))
      return(list(rate = .F * rec$amt / .D, dur = .D))
    }
    list(amt = .F * rec$amt, rate = 0, dur = 0)
  }
  # state at the dose record time of a regimen repeated every ii for ever, the
  # dose arriving `lag` after the record; plus the infusions still running then
  .steady <- function(rec, t, lag, start) {
    .d <- .dose(rec, t + lag)
    .ii <- rec$ii
    .u <- rep(0, .ns)
    .u[rec$cmt] <- 1
    .on <- as.numeric(!.off)
    if (.ii == 0) {
      # constant infusion: stationary point of the system
      .g <- function(x) (.m$rhs(t, x, .covAt(t), Re(t)) + .u * .d$rate) * .on
      .x <- start
      # approach it in time first so the reachable stationary point is found
      .x <- .int(function(s, z) .g(z), .x, 0, 2000, 1e-8, 1e-10)
      return(list(y = .refNewton(.g, .x), tails = list()))
    }
    .D <- .d$dur
    .cnt <- function(ph) {
      # infusions running at phase ph (records every ii, phase 0 = this record,
      # whose own dose has not started before `lag`)
      .k <- -ceiling(Re(.D + lag) / .ii + 2):2
      sum(Re(lag) + .k * .ii <= ph & ph < Re(lag + .D) + .k * .ii)
    }
    .phase <- function(x) x - .ii * floor(Re(x) / .ii + 1e-12)
    .br <- list(0, .phase(lag))
    if (.D != 0) {
      .br <- c(.br, list(.phase(lag + .D)))
    }
    .br <- .br[order(vapply(.br, Re, 0))]
    .br <- c(.br, list(.ii))
    .ph <- Re(.phase(lag))
    .map <- function(x) {
      .given <- FALSE
      for (.i in seq_len(length(.br) - 1L)) {
        .a <- .br[[.i]]
        .b <- .br[[.i + 1L]]
        if (.D == 0 && !.given && Re(.a) == .ph && (.i > 1L || .ph == 0)) {
          x <- x + .u * .d$amt
          .given <- TRUE
        }
        if (Re(.b) > Re(.a) || .b != .a) {
          .r <- .u * (.d$rate * .cnt((Re(.a) + Re(.b)) / 2))
          x <- .int(function(s, z) (.m$rhs(t, z, .covAt(t), Re(t)) + .r) * .on, x, .a, .b, rtol, atol)
        }
      }
      x
    }
    .x <- start
    .ok <- FALSE
    # Newton can land on an unreachable (negative) fixed point of a nonlinear
    # model: give more doses first until it does not
    for (.i in c(3, 30, 300, 3000)) {
      for (.j in seq_len(.i)) {
        .x <- .map(.x)
      }
      .z <- try(.refNewton(function(x) .map(x) - x, .x), silent = TRUE)
      .ok <- !inherits(.z, "try-error") && all(Re(.z) >= -1e-9 * max(1, abs(Re(.z))) | Re(.x) < 0)
      if (.ok) break
    }
    if (!.ok) {
      stop("reference: steady state did not converge")
    }
    .x <- .z
    .tails <- list()
    if (.D != 0) {
      .k <- 1L
      while (Re(lag + .D) - .k * .ii > 1e-12) {
        .tails[[.k]] <- list(cmt = rec$cmt, rate = .d$rate, end = t + lag + .D - .k * .ii)
        .k <- .k + 1L
      }
    }
    list(y = .x, tails = .tails)
  }
  # queue of actions; prio orders ties: reset, doses/others, observations
  .q <- list()
  .push <- function(time, prio, type, rec = NULL) {
    .q[[length(.q) + 1L]] <<- list(time = time, prio = prio, seq = length(.q), type = type, rec = rec)
  }
  for (.i in seq_len(nrow(ev))) {
    .r <- as.list(ev[.i, ])
    .r$row <- .i
    if (.r$evid == 0) {
      .push(.r$time, 9, "obs", .r)
    }
    if (.r$evid %in% c(3, 4)) {
      .push(.r$time, 1, "reset", .r)
    }
    if (.r$evid == 2) {
      .push(.r$time, 3, if (.r$turnOff) "off" else "on", .r)
    }
    if (.r$evid %in% c(1, 4, 5, 6)) {
      for (.k in 0:.r$addl) {
        .o <- .r
        if (.k > 0) {
          .o$ss <- 0
        }
        .o$time <- .r$time + .k * .r$ii
        if (.k > 0 && .r$ss == 0 || .r$ss == 0) {
          .o$ii <- 0
        }
        .o$lagT <- .r$time
        .push(.o$time, 4, "record", .o)
      }
    }
    # every record is a data point where covariates may change
    .push(.r$time, 8, "stop", .r)
  }
  for (.x in .m$mtime) {
    .push(.x, 8, "stop")
  }
  .now <- min(ev$time)
  .res <- list()
  # doses recorded before `t` and not yet given: lagged ones and, for a reset,
  # the remaining addl repeats
  .cancel <- function(t, addl, before = Inf) {
    .q <<- Filter(
      function(a) {
        !((a$type == "arrive" && a$rec$time <= before) ||
          (addl && a$type == "record" && a$rec$lagT < a$rec$time && a$rec$lagT < Re(t) && a$rec$evid %in% c(1, 4)))
      },
      .q
    )
  }
  .advance <- function(to) {
    repeat {
      .e <- vapply(.inf, function(z) Re(z$end), 0)
      .w <- which(.e <= Re(to))
      if (!length(.w)) {
        break
      }
      .w <- .w[which.min(.e[.w])]
      .end <- .inf[[.w]]$end
      y <<- .go(y, .now, .end, .rateVec(.inf))
      .now <<- .end
      .inf[[.w]] <<- NULL
    }
    y <<- .go(y, .now, to, .rateVec(.inf))
    .now <<- to
  }
  .give <- function(rec, t) {
    .off[rec$cmt] <<- FALSE
    .fm <- if (modAsDose && rec$evid %in% 5:6) .prop("f", rec$cmt, t, 1) else 1
    if (rec$evid == 5) {
      y[rec$cmt] <<- .fm * rec$amt
    } else if (rec$evid == 6) {
      y[rec$cmt] <<- y[rec$cmt] * .fm * rec$amt
    } else {
      .d <- .dose(rec, t)
      if (Re(.d$dur) > 0) {
        .inf[[length(.inf) + 1L]] <<- list(cmt = rec$cmt, rate = .d$rate, end = t + .d$dur)
      } else if (!is.null(.d$amt)) {
        y[rec$cmt] <<- y[rec$cmt] + .d$amt
      }
    }
  }
  while (length(.q)) {
    .tt <- vapply(.q, function(a) Re(a$time), 0)
    .i <- order(.tt, vapply(.q, `[[`, 0, "prio"), vapply(.q, `[[`, 0L, "seq"))[1L]
    .a <- .q[[.i]]
    .q[[.i]] <- NULL
    .advance(.a$time)
    .rec <- .a$rec
    if (.a$type == "obs") {
      .c <- .covAt(.now)
      .res[[length(.res) + 1L]] <-
        c(.now, y, if (!is.null(.m$out)) .m$out(.now, y, .c, Re(.now)))
    } else if (.a$type == "reset") {
      y <- .y0
      .off[] <- FALSE
      .inf <- list()
      if (resetCancelsPending) .cancel(.now, TRUE)
    } else if (.a$type == "off") {
      .off[.rec$cmt] <- TRUE
      y[.rec$cmt] <- .y0[.rec$cmt]
      .inf <- Filter(function(z) z$cmt != .rec$cmt, .inf)
    } else if (.a$type == "on") {
      .off[.rec$cmt] <- FALSE
    } else if (.a$type == "arrive") {
      .give(.rec, .now)
    } else if (.a$type %in% c("record", "waited")) {
      .lag <- if (.a$type == "waited") {
        0
      } else if (.rec$evid %in% c(1, 4) || modAsDose) {
        .prop("alag", .rec$cmt, .rec$lagT, 0)
      } else {
        0
      }
      if (.rec$ss > 0 && .rec$ii == 0 && ssInfWaits && Re(.lag) > 0) {
        .push(.now + .lag, 4, "waited", .rec)
        next
      }
      if (.rec$ss > 0) {
        .start <- if (.rec$ss == 2 || (.rec$ss == 1 && ssReset)) .y0 else y
        # a dose turns on only the compartment it goes into
        .off[.rec$cmt] <- FALSE
        .s <- .steady(.rec, .now, .lag, .start)
        y <- if (.rec$ss == 2) y + .s$y else .s$y
        .inf <- .s$tails
        # doses recorded while a delayed steady state waits stay pending
        if (.rec$ss != 2) .cancel(.now, FALSE, .rec$time)
      }
      if (.rec$ii == 0 && .rec$ss > 0) {
        next
      }
      if (Re(.lag) > 0) {
        .push(.now + .lag, 4, "arrive", .rec)
      } else {
        # a zero-valued lag may still carry a derivative
        .give(.rec, .now + .lag)
        if (.lag != 0) .now <- .now + .lag
      }
    }
  }
  .res <- do.call(rbind, .res)
  colnames(.res) <- c("time", .st, names(spec$out))
  if (.cplx) {
    return(.res)
  }
  as.data.frame(.res)
}

.refNewton <- function(g, x) {
  .n <- length(x)
  .J <- NULL
  .best <- Inf
  for (.it in 1:60) {
    .g0 <- g(x)
    if (is.null(.J) || .it %% 5 == 1) {
      .J <- matrix(0, .n, .n)
      for (.j in seq_len(.n)) {
        .h <- 1e-4 * max(1, abs(Re(x[.j])))
        .u <- .l <- Re(x)
        .u[.j] <- .u[.j] + .h
        .l[.j] <- .l[.j] - .h
        .J[, .j] <- Re(g(.u) - g(.l)) / (2 * .h)
      }
    }
    # a compartment that is off keeps its value
    .z <- which(rowSums(abs(.J)) == 0)
    .J[cbind(.z, .z)] <- 1
    .dx <- solve(.J, -.g0)
    x <- x + .dx
    .e <- .refNorm(.dx, x, 1e-11, 1e-12)
    if (.e <= 1 && .it >= 2) return(x)
  }
  if (.e < 1e3) {
    return(x)
  }
  stop("reference: steady state did not converge")
}

.refDefaults <- function(ev, states) {
  for (.v in c("amt", "rate", "dur", "ii", "addl", "ss", "evid")) {
    if (is.null(ev[[.v]])) {
      ev[[.v]] <- 0
    }
    ev[[.v]][is.na(ev[[.v]])] <- 0
  }
  .c <- if (is.null(ev$cmt)) rep(states[1L], nrow(ev)) else as.character(ev$cmt)
  .c[is.na(.c) | .c == ""] <- states[1L]
  ev$turnOff <- startsWith(.c, "-")
  .c <- sub("^-", "", .c)
  .w <- match(.c, states)
  .w[is.na(.w)] <- 1L
  ev$cmt <- .w
  ev
}

# derivative of every output with respect to `wrt`: list of matrices, one per
# parameter (rows = observations, columns = states and outputs)
refSens <- function(spec, ev, params = spec$params, wrt = names(params), ...) {
  setNames(
    lapply(wrt, function(.p) {
      .v <- as.list(params)
      .v[[.p]] <- complex(real = .v[[.p]], imaginary = .refCs)
      .r <- refSolve(spec, ev, .v, ...)
      Im(.r[, -1, drop = FALSE]) / .refCs
    }),
    wrt
  )
}
