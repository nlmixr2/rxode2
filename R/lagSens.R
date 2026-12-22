# Sensitivities through lag()/diff() of a calculated variable (forward sensitivities).
#
# The one rule: d lag(v, 1)/dp = lag(dv/dp, 1).  Before a model is differentiated every history call of a
# calculated variable gets a name (.rxHistName()), `rx__hist<i>__=lag(v,1)`; the derivatives then treat that name
# as a state whose sensitivity `rx__sens_rx__hist<i>___BY_<p>__` is the calculated variable
# `lag0(rx__sens_<v>_BY_<p>__,1)` (.rxHistSensLines()), 0 at the first record.  The parser refuses lead(), first(),
# last() and lag(v, k > 1) of a calculated variable.

#' Name the history calls of calculated variables
#'
#' `diff(v)` becomes `v - lag(v)`, `lag(v, 0)` becomes `v`; each distinct
#' `lag(v)`/`lag0(v)` is defined once, ahead of the first line that reads it.
#'
#' @param mv model variables of a pruned model
#' @return list with the model variables and `hist`, a data.frame `(name, fn, var)`, `NULL` without such a call
#' @noRd
.rxHistName <- function(mv) {
  .lines <- strsplit(rxNorm(mv), "\n", fixed = TRUE)[[1]]
  .re <- "(?<![A-Za-z0-9_.])(lag|diff)(0?)\\(([A-Za-z.][A-Za-z0-9_.]*)(?:, *([0-9]+))?\\)"
  .hist <- NULL
  .new <- character(0)
  .one <- function(call) {
    .p <- regmatches(call, regexec(.re, call, perl = TRUE))[[1]]
    .v <- .p[4L]
    if (!(.v %in% mv$lhs)) {
      return(call)
    }
    if (.p[5L] == "0") {
      return(if (.p[2L] == "lag") .v else "0")
    }
    .fn <- paste0("lag", .p[3L])
    .i <- which(.hist$fn == .fn & .hist$var == .v)
    if (length(.i) == 0L) {
      .i <- NROW(.hist) + 1L
      .hist <<- rbind(.hist, data.frame(name = paste0("rx__hist", .i, "__"), fn = .fn, var = .v))
      .new <<- c(.new, paste0("rx__hist", .i, "__=", .fn, "(", .v, ",1);"))
    }
    if (.p[2L] == "lag") .hist$name[.i] else paste0("(", .v, "-", .hist$name[.i], ")")
  }
  .out <- lapply(.lines, function(.l) {
    .m <- gregexpr(.re, .l, perl = TRUE)
    .new <<- character(0)
    regmatches(.l, .m) <- list(vapply(regmatches(.l, .m)[[1]], .one, "", USE.NAMES = FALSE))
    c(.new, .l)
  })
  if (is.null(.hist)) {
    return(list(mv = mv, hist = NULL))
  }
  list(mv = rxGetModel(paste(unlist(.out), collapse = "\n")), hist = .hist)
}

#' Which history values move with which parameter
#'
#' @param model symengine environment from `.rxLoadPrune(histName = TRUE)`
#' @param params sensitivity parameters
#' @return `NULL` when no right-hand side or dose property reads a history value that moves with a parameter; else
#'   a list: `hist` (the rows of `..hist` they read, also through each other), `val` (the value of each variable),
#'   `nz` (logical, history values x parameters) and `event` (does a dose property read one)
#' @noRd
.rxHistSensInfo <- function(model, params) {
  .h <- get0("..hist", envir = model, inherits = FALSE)
  if (is.null(.h)) {
    return(NULL)
  }
  .get <- function(x) get0(x, envir = model, inherits = FALSE)
  .state <- rxStateOde(model)
  .val <- lapply(.h$var, function(.v) {
    .e <- model$..lagVal[[.v]]
    # a constant is not recorded: its value is the binding
    if (is.null(.e)) .get(.v) else .e
  })
  .fs <- lapply(.val, .rxEventSensFreeSyms)
  .syms <- function(ex) unique(unlist(lapply(ex[!vapply(ex, is.null, NA)], .rxEventSensFreeSyms)))
  .nz <- vapply(
    params,
    function(.p) vapply(.fs, function(.f) any(c(.rxSEres(.p), .rxSEres(rxState(model))) %in% .f), NA),
    logical(nrow(.h))
  )
  .nz <- matrix(.nz, nrow(.h), length(params), dimnames = list(.h$name, params))
  for (.k in seq_len(nrow(.h))) {
    for (.i in seq_len(nrow(.h))) {
      .nz[.i, ] <- .nz[.i, ] | colSums(.nz[.h$name %in% .fs[[.i]], , drop = FALSE]) > 0
    }
  }
  .moves <- .h$name[rowSums(.nz) > 0]
  .ev <- .rxSensEventExprs(model, .state)
  .mt <- startsWith(names(.ev), "rx__mtimeRhs_")
  .ddt <- lapply(paste0("rx__d_dt_", .state, "__"), .get)
  .refuse <- function(syms, what) {
    .w <- intersect(syms, .moves)
    if (length(.w) > 0L) {
      .rxHistStop(.h$var[match(.w[1L], .h$name)], what)
    }
  }
  .refuse(.syms(lapply(paste0("rx_", .state, "_ini_0__"), .get)), "in an initial condition")
  # these are evaluated when the records are sorted, so which record is the previous one is not defined
  .refuse(.syms(.ev[grepl("^rx_(lag|rate|dur)_", names(.ev))]), "in alag(), rate() or dur()")
  .refuse(.syms(c(.ev[.mt], model$..tswVal)), "in a switch time")
  .delay <- lapply(.ddt[!vapply(.ddt, is.null, NA)], function(.e) {
    .e <- as.character(.e)
    if (grepl("delay(", .e, fixed = TRUE)) .rxFindNamedCalls(str2lang(.e), "delay")
  })
  .txt <- c(
    unlist(lapply(c(paste0("rx__pastRhs_", .state, "__"), paste0("rx__pastTau_", .state, "__")), .get)),
    vapply(unlist(.delay), deparse1, "")
  )
  .refuse(.moves[vapply(.moves, function(.m) any(grepl(.m, .txt, fixed = TRUE)), NA)], "in delay() or past()")
  .evRead <- .syms(.ev[!.mt])
  .use <- intersect(c(.syms(.ddt), .evRead), .moves)
  repeat {
    .new <- setdiff(intersect(unlist(.fs[.h$name %in% .use]), .moves), .use)
    if (length(.new) == 0L) {
      break
    }
    .use <- c(.use, .new)
  }
  if (length(.use) == 0L) {
    return(NULL)
  }
  .w <- .h$name %in% .use
  if (any(.rxSEres(setdiff(rxState(model), .state)) %in% unlist(.fs[.w]))) {
    .rxHistStop(.h$var[.w][1L], "when it reads a linCmt() compartment")
  }
  # a record at a time that moves with a parameter: the value it stores moves with that time as well
  .timed <- .rxHistTimed(vapply(.val[.w], as.character, ""), .rxSEres(.state))
  .when <- .syms(c(.ev[grepl("^rx_(lag|rate|dur)_", names(.ev)) | .mt], model$..tswVal))
  if (any(.timed) && any(c(.rxSEres(params), .rxSEres(.state)) %in% .when)) {
    .rxHistStop(.h$var[.w][.timed][1L], "when it changes with time and a dose or switch time moves with a parameter")
  }
  list(hist = .h[.w, ], val = .val[.w], nz = .nz[.w, , drop = FALSE], event = any(.use %in% .evRead))
}

# Does the text of a value read the time, a state or the dose history?
.rxHistTimed <- function(txt, state) {
  .re <- paste0(
    "(?<![A-Za-z0-9_.])((t|time|rx_time_pk|",
    paste(gsub(".", "\\.", state, fixed = TRUE), collapse = "|"),
    ")(?![A-Za-z0-9_.(])|(tlast|tfirst|tad|tafd|dose|podo|dosenum)0?\\()"
  )
  grepl(.re, txt, perl = TRUE)
}

.rxHistStop <- function(var, what) {
  stop("sensitivities do not support lag() or diff() of '", var, "' ", what, call. = FALSE)
}

#' Stop when a derivative without the rule above would lose a history value
#'
#' @param object model
#' @param params sensitivity parameters
#' @param what the unsupported use, for the message
#' @return nothing
#' @noRd
.rxHistRefuse <- function(object, params, what) {
  .call <- grepl("(^|[^A-Za-z0-9_.])(lag|diff)0?\\(", rxNorm(rxModelVars(object)))
  if (!.call || is.null(.rxHistName(rxModelVars(rxPrune(object)))$hist)) {
    return(invisible())
  }
  .m <- .rxLoadPrune(object, FALSE, promoteLinSens = FALSE, histName = TRUE)
  .rxInjectMatExpOdes(.m)
  .i <- .rxHistSensInfo(.m, params)
  if (!is.null(.i)) {
    .rxHistStop(.i$hist$var[1L], what)
  }
  invisible()
}

# Name of the sensitivity of `x` (a variable, state or history value) by the parameters `pars`.
.rxHistSym <- function(x, pars) {
  paste0("rx__sens_", x, "_BY_", paste(pars, collapse = "_BY_"), "__")
}

#' Add the history values to the sensitivity right-hand sides
#'
#' Each row of order n is the total derivative by its first parameter p of a row E of order n - 1; this adds
#' `dE/dy * S(y, p)` for every history value, and every sensitivity of one, y that E reads.
#'
#' @param model symengine environment
#' @param grd,se rows and text from `.rxSens()`
#' @param info `.rxHistSensInfo()`
#' @param state the ODE states
#' @param vars list of the 1 to 3 parameter sets
#' @return `se` with the rows completed
#' @noRd
.rxHistSensAugment <- function(model, grd, se, info, state, vars) {
  .full <- as.integer(rownames(grd)) - 1L
  .n <- cumprod(c(length(state), lengths(vars)))
  # the lower-order symbols a row can read: name -> history value and its parameters
  .low <- lapply(info$hist$name, function(.h) list(h = .h, pars = character(0)))
  names(.low) <- info$hist$name
  for (.i in seq_len(nrow(grd))) {
    .p <- vapply(seq_along(vars), function(.j) vars[[.j]][.full[.i] %/% .n[.j] %% length(vars[[.j]]) + 1L], "")
    .rest <- .p[-1L]
    .s <- state[.full[.i] %% .n[1L] + 1L]
    .e <- if (length(.rest)) paste0("rx__d_dt_", .rxHistSym(.s, .rest), "__") else paste0("rx__d_dt_", .s, "__")
    .e <- get(.e, envir = model)
    .y <- .low
    for (.sub in unique(c(as.list(.rest), list(.rest)))) {
      for (.h in if (length(.sub)) info$hist$name) {
        .y[[.rxHistSym(.h, .sub)]] <- list(h = .h, pars = .sub)
      }
    }
    .add <- NULL
    for (.nm in intersect(names(.y), .rxEventSensFreeSyms(.e))) {
      .to <- c(.p[1L], .y[[.nm]]$pars)
      if (all(info$nz[.y[[.nm]]$h, .to])) {
        .t <- symengine::D(.e, symengine::Symbol(.nm)) * symengine::Symbol(.rxHistSym(.y[[.nm]]$h, .to))
        .add <- if (is.null(.add)) .t else .add + .t
      }
    }
    if (!is.null(.add)) {
      .new <- get(grd$ddtS[.i], envir = model) + .add
      assign(grd$ddtS[.i], .new, envir = model)
      se[.i] <- as.character(.new)
    }
  }
  se
}

#' The calculated variables that carry the history derivatives
#'
#' @param model symengine environment after `.rxSens()`
#' @param info `.rxHistSensInfo()` or `NULL`
#' @param sens the sensitivity lines of every order
#' @param vars list of the 1 to 3 parameter sets
#' @return list with `pre`, the lines ahead of the model (the variables get a start line, as lag() must follow a
#'   definition), and `post`, the derivatives, which read every state sensitivity
#' @noRd
.rxHistSensLines <- function(model, info, sens, vars) {
  if (is.null(info)) {
    return(NULL)
  }
  .h <- info$hist
  .ode <- rxStateOde(model)
  .state <- c(.ode, .h$name)
  .have <- unlist(regmatches(sens, gregexpr("(?<=d/dt\\()rx__sens_[^)]+", sens, perl = TRUE)))
  .sets <- unlist(
    lapply(seq_along(vars), function(.n) {
      .g <- expand.grid(vars[seq_len(.n)], stringsAsFactors = FALSE)
      lapply(seq_len(nrow(.g)), function(.i) unlist(.g[.i, ], use.names = FALSE))
    }),
    recursive = FALSE
  )
  .nz <- vapply(.sets, function(.p) rowSums(!info$nz[, .p, drop = FALSE]) == 0, logical(nrow(.h)))
  .nz <- matrix(.nz, nrow(.h), length(.sets))
  .hName <- vapply(.sets, function(.p) .rxHistSym(.h$name, .p), character(nrow(.h)))
  # a state sensitivity the model does not hold is a structural zero, or the mirror of a kept symmetric one
  .mirror <- character(0)
  for (.p in .sets[lengths(.sets) == 2L]) {
    .mirror[.rxHistSym(.ode, .p)] <- .rxHistSym(.ode, rev(.p))
  }
  .resolve <- function(e) {
    .miss <- setdiff(grep("^rx__sens_", .rxEventSensFreeSyms(e), value = TRUE), c(.have, .hName[.nz]))
    for (.x in .miss) {
      .to <- symengine::S("0")
      if (.mirror[.x] %in% .have) {
        .to <- symengine::Symbol(.mirror[[.x]])
      } else if (!(.x %in% c(model$..sensZero, .hName))) {
        stop("no equation for the sensitivity '", .x, "' that lag() reads", call. = FALSE)
      }
      e <- symengine::subs(e, symengine::Symbol(.x), .to)
    }
    rxFromSE(e)
  }
  # lag0(): a missing first value either is not read (derivative 0) or makes the states missing by itself
  .pre <- .post <- character(0)
  for (.j in seq_along(.sets)) {
    .p <- .sets[[.j]]
    for (.i in seq_len(nrow(.h))) {
      .hs <- .rxHistSym(.h$name[.i], .p)
      if (!.nz[.i, .j]) {
        # the dose functions name every derivative they read
        if (info$event) {
          .pre <- c(.pre, paste0(.hs, "=0"))
        }
        next
      }
      .vs <- .rxHistSym(.h$var[.i], .p)
      if (is.na(.post[.vs])) {
        .v <- info$val[[.i]]
        .d <- switch(
          length(.p),
          .rxEventSensDSym(.v, .p, .state),
          .rxEventSensD2Sym(.v, .p[1L], .p[2L], .state),
          .rxEventSensD3Sym(.v, .p[1L], .p[2L], .p[3L], .state)
        )
        .post[.vs] <- paste0(.vs, "=", if (is.null(.d)) "0" else .resolve(.d))
        .pre <- c(.pre, paste0(.vs, "=0*t"))
      }
      .pre <- c(.pre, paste0(.hs, "=lag0(", .vs, ",1)"))
    }
  }
  list(pre = .pre, post = unname(.post))
}

#' The generated C reads a history value from the previous record
#'
#' The dose-derivative functions run none of the model's statements, so a variable defined as `lag(v, 1)` is written
#' there as the macro the model's own `lag(v, 1)` uses.
#'
#' @param tabs `.rxEventSensDerivs()` tables
#' @param obj model
#' @return `tabs` with every `expr` column rewritten
#' @noRd
.rxHistEventExpr <- function(tabs, obj) {
  .l <- strsplit(rxNorm(obj), "\n", fixed = TRUE)[[1]]
  .re <- "^([A-Za-z.][A-Za-z0-9_.]*)=(?:(lag0?)\\(([A-Za-z.][A-Za-z0-9_.]*)(?:,1)?\\)|0);$"
  .m <- regmatches(.l, regexec(.re, .l, perl = TRUE))
  .m <- .m[lengths(.m) == 4L]
  if (length(.m) == 0L) {
    return(tabs)
  }
  .m <- do.call(rbind, .m)
  # a variable assigned again is not that history value
  .m <- .m[.m[, 2L] %in% names(which(table(sub("=.*$", "", .l)) == 1L)), , drop = FALSE]
  .m <- .m[nzchar(.m[, 3L]) | startsWith(.m[, 2L], "rx__sens_rx__hist"), , drop = FALSE]
  if (!any(nzchar(.m[, 3L]))) {
    return(tabs)
  }
  .to <- ifelse(nzchar(.m[, 3L]), paste0(.m[, 3L], "_", .m[, 4L], "1(", .m[, 4L], ")"), "0.0")
  names(.to) <- .m[, 2L]
  .sub <- function(x) {
    .g <- gregexpr("(?<![A-Za-z0-9_.])[A-Za-z.][A-Za-z0-9_.]*", x, perl = TRUE)
    regmatches(x, .g) <- lapply(regmatches(x, .g), function(.t) {
      .w <- .t %in% names(.to)
      .bad <- .t[!.w & startsWith(.t, "rx__sens_rx__hist")]
      if (length(.bad) > 0L) {
        stop("the model does not define the sensitivity '", .bad[1L], "' of a history value", call. = FALSE)
      }
      .t[.w] <- .to[.t[.w]]
      .t
    })
    x
  }
  lapply(tabs, function(.t) {
    if (is.data.frame(.t) && nrow(.t) > 0L) {
      .t$expr <- .sub(.t$expr)
    }
    .t
  })
}

# The lines of a sensitivity model that carry history derivatives: `var`, the lagged variables with one, and `f`,
# the f() lines; NULL without one.
.rxHistModelLines <- function(obj) {
  .l <- strsplit(rxNorm(obj), "\n", fixed = TRUE)[[1]]
  .re <- "^rx__sens_rx__hist[0-9]+__.*=lag0\\(rx__sens_(.*?)_BY_.*$"
  .h <- grep(.re, .l, value = TRUE, perl = TRUE)
  if (length(.h) == 0L) {
    return(NULL)
  }
  list(var = unique(sub(.re, "\\1", .h, perl = TRUE)), f = grep("^[fF]\\(", .l, value = TRUE), lines = .l)
}

# Finite-difference events evaluate f() at shifted parameters, but the history stays as it was.
.rxHistFdCheck <- function(obj) {
  .m <- .rxHistModelLines(obj)
  if (any(grepl("rx__hist", .m$f, fixed = TRUE))) {
    .rxHistStop(.m$var[1L], "in f() with finite-difference event sensitivities")
  }
  invisible()
}

#' Refuse infusions whose f() has no exact sensitivity with a history value
#'
#' An infusion reads f() at its start, its stop and when the records are sorted, each with another previous record,
#' and the stop of a data-rate infusion moves with f().
#'
#' @param object solve target
#' @param events event data (data frame or event table) or `NULL`
#' @return nothing; an error for the unsupported combination
#' @noRd
.rxHistInfusionGuard <- function(object, events) {
  if (!is.data.frame(events)) {
    return(invisible())
  }
  .m <- tryCatch(.rxHistModelLines(object), error = function(e) NULL)
  if (length(.m$f) == 0L) {
    return(invisible())
  }
  .col <- function(nm) {
    .w <- which(tolower(names(events)) == nm)
    if (length(.w)) suppressWarnings(as.numeric(events[[.w[1L]]])) else 0
  }
  .rate <- any(.col("rate") != 0, na.rm = TRUE) || any(.col("evid") >= 10000, na.rm = TRUE)
  .def <- .m$lines[sub("=.*$", "", .m$lines) %in% .m$var]
  .timed <- any(.rxHistTimed(sub("^[^=]*=", "", .def), rxState(object)))
  .reads <- any(grepl("rx__hist", .m$f, fixed = TRUE))
  if ((.reads && (.rate || any(.col("dur") > 0, na.rm = TRUE))) || (.timed && .rate)) {
    .rxHistStop(.m$var[1L], "with a modeled f() of an infusion")
  }
  invisible()
}
