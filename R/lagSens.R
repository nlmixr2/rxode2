# Sensitivities through lag()/diff() of a calculated variable (forward sensitivities).
#
# The one rule: d lag(v, 1)/dp = lag(dv/dp, 1).  Before a model is differentiated every history call of a
# calculated variable gets a name (.rxHistName()), `rx__hist<i>__=lag(v,1)`; the derivatives then treat that name
# as a state whose sensitivity `rx__sens_rx__hist<i>___BY_<p>__` is the calculated variable
# `lag0(rx__sens_<v>_BY_<p>__,1)` (.rxHistSensLines()), 0 at the first record.  The parser refuses lead(), first(),
# last() and lag(v, k > 1) of a calculated variable.
#
# A parameter p is the same at every record, so every history call of p itself (lag(), lead(), first(), last(), any
# number of records) has the derivative 1 where that record exists and 0 where it does not.

#' Name the history calls of calculated variables and sensitivity parameters
#'
#' `diff(v)` becomes `v - lag(v)`, `lag(v, 0)` becomes `v`; each distinct
#' call is defined once, ahead of the first line that reads it.
#'
#' @param mv model variables of a pruned model
#' @param params sensitivity parameters
#' @return list with the model variables and `hist`, a data.frame `(name, fn, var, k)`, `NULL` without such a call
#' @noRd
.rxHistName <- function(mv, params = character(0)) {
  .lines <- strsplit(rxNorm(mv), "\n", fixed = TRUE)[[1]]
  .re <- "(?<![A-Za-z0-9_.])(lag|diff|lead|first|last)(0?)\\(([A-Za-z.][A-Za-z0-9_.]*)(?:, *([0-9]+))?\\)"
  .params <- setdiff(params, mv$lhs)
  .hist <- NULL
  .new <- character(0)
  .one <- function(call) {
    .p <- regmatches(call, regexec(.re, call, perl = TRUE))[[1]]
    .v <- .p[4L]
    if (!(.v %in% c(mv$lhs, .params))) {
      return(call)
    }
    if (.p[5L] == "0") {
      return(if (.p[2L] == "diff") "0" else .v)
    }
    .fn <- paste0(if (.p[2L] == "diff") "lag" else .p[2L], .p[3L])
    .k <- if (.p[2L] %in% c("first", "last")) {
      ""
    } else if (nzchar(.p[5L])) {
      .p[5L]
    } else {
      "1"
    }
    .i <- which(.hist$fn == .fn & .hist$var == .v & .hist$k == .k)
    if (length(.i) == 0L) {
      .i <- NROW(.hist) + 1L
      .hist <<- rbind(.hist, data.frame(name = paste0("rx__hist", .i, "__"), fn = .fn, var = .v, k = .k))
      .new <<- c(.new, paste0("rx__hist", .i, "__=", .rxHistCall(.hist[.i, ]), ";"))
    }
    if (.p[2L] == "diff") paste0("(", .v, "-", .hist$name[.i], ")") else .hist$name[.i]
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

# The text of the history call of a row of `hist`.
.rxHistCall <- function(h) {
  paste0(h$fn, "(", h$var, if (nzchar(h$k)) paste0(",", h$k), ")")
}

#' Which history values move with which parameter
#'
#' @param model symengine environment from `.rxLoadPrune(histName = TRUE)`
#' @param params sensitivity parameters
#' @param timed stop for a value that changes with time next to a record whose time moves
#' @return `NULL` when no right-hand side or dose property reads a history value that moves with a parameter; else
#'   a list: `hist` (the rows of `..hist` they read, also through each other), `val` (the value of each variable),
#'   `nz` (logical, history values x parameters) and `event` (does a dose property read one)
#' @noRd
.rxHistSensInfo <- function(model, params, timed = TRUE) {
  .h <- get0("..hist", envir = model, inherits = FALSE)
  if (is.null(.h)) {
    return(NULL)
  }
  .get <- function(x) get0(x, envir = model, inherits = FALSE)
  .state <- rxStateOde(model)
  .val <- lapply(.h$var, function(.v) {
    .e <- model$..lagVal[[.v]]
    # a constant is not recorded: its value is the binding; a parameter is its own value
    if (!is.null(.e)) {
      .e
    } else if (.v %in% params) {
      symengine::Symbol(.rxSEres(.v))
    } else {
      .get(.v)
    }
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
  .read <- intersect(c(.syms(.ddt), .evRead), .h$name)
  repeat {
    .new <- setdiff(intersect(unlist(.fs[.h$name %in% .read]), .h$name), .read)
    if (length(.new) == 0L) {
      break
    }
    .read <- c(.read, .new)
  }
  # a record at a time that moves with a parameter: the value it stores moves with that time as well
  .r <- .h$name %in% .read
  .timed <- .rxHistTimed(vapply(.val[.r], as.character, ""), .rxSEres(.state))
  .when <- .syms(c(.ev[grepl("^rx_(lag|rate|dur)_", names(.ev)) | .mt], model$..tswVal))
  if (timed && any(.timed) && any(c(.rxSEres(params), .rxSEres(.state)) %in% .when)) {
    .rxHistStop(.h$var[.r][.timed][1L], "when it changes with time and a dose or switch time moves with a parameter")
  }
  .use <- intersect(.read, .moves)
  if (length(.use) == 0L) {
    return(NULL)
  }
  .w <- .h$name %in% .use
  if (any(.rxSEres(setdiff(rxState(model), .state)) %in% unlist(.fs[.w]))) {
    .rxHistStop(.h$var[.w][1L], "when it reads a linCmt() compartment")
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
  .call <- grepl("(^|[^A-Za-z0-9_.])(lag|diff|lead|first|last)0?\\(", rxNorm(rxModelVars(object)))
  if (!.call || is.null(.rxHistName(rxModelVars(rxPrune(object)), params)$hist)) {
    return(invisible())
  }
  .m <- .rxLoadPrune(object, FALSE, promoteLinSens = FALSE, histName = params)
  .rxInjectMatExpOdes(.m)
  .i <- .rxHistSensInfo(.m, params, timed = FALSE)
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
      if (.h$var[.i] %in% unlist(vars)) {
        # a parameter: 1 where the record exists
        .to <- if (length(.p) == 1L) {
          paste0("1-is.na(", sub("0(", "(", .rxHistCall(.h[.i, ]), fixed = TRUE), ")")
        } else {
          "0"
        }
        .pre <- c(.pre, paste0(.hs, "=", .to))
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
  .re <- paste0(
    "^([A-Za-z.][A-Za-z0-9_.]*)=(?:(1-is\\.na\\()?((?:lag|lead|first|last)0?)",
    "\\(([A-Za-z.][A-Za-z0-9_.]*)(?:,([0-9]+))?\\)\\)?|0);$"
  )
  .m <- regmatches(.l, regexec(.re, .l, perl = TRUE))
  .m <- .m[lengths(.m) == 6L]
  if (length(.m) == 0L) {
    return(tabs)
  }
  .m <- do.call(rbind, .m)
  # a variable assigned again is not that history value
  .m <- .m[.m[, 2L] %in% names(which(table(sub("=.*$", "", .l)) == 1L)), , drop = FALSE]
  .m <- .m[nzchar(.m[, 4L]) | startsWith(.m[, 2L], "rx__sens_rx__hist"), , drop = FALSE]
  if (!any(nzchar(.m[, 4L]))) {
    return(tabs)
  }
  .one <- .m[, 6L] %in% c("", "1")
  .to <- paste0(
    .m[, 4L],
    "_",
    .m[, 5L],
    ifelse(.one, "1(", "("),
    .m[, 5L],
    ifelse(.one, ")", paste0(",", .m[, 6L], ")"))
  )
  .to <- ifelse(nzchar(.m[, 3L]), paste0("(ISNA(", .to, ") ? 0.0 : 1.0)"), .to)
  .to[!nzchar(.m[, 4L])] <- "0.0"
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

# The refusals that need the events; every solve passes here, also one from or to a serialized file.
.rxHistSolveGuard <- function(object, events, interp) {
  if (is.data.frame(events)) {
    .rxHistInfusionGuard(object, events)
    .rxHistCovGuard(object, events, interp)
  }
  invisible()
}

#' Refuse infusions whose f() has no exact sensitivity with a history value
#'
#' An infusion reads f() at its start, its stop and when the records are sorted, each with another previous record,
#' and the stop of a data-rate infusion moves with f().
#'
#' @param object solve target
#' @param events event data frame
#' @return nothing; an error for the unsupported combination
#' @noRd
.rxHistInfusionGuard <- function(object, events) {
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

# The columns of the events that change within a subject.
.rxHistVarying <- function(events, cols) {
  .id <- which(tolower(names(events)) == "id")
  .id <- if (length(.id)) as.character(events[[.id[1L]]]) else rep("1", nrow(events))
  Filter(
    function(.c) {
      .x <- as.character(events[[.c]])
      .w <- !is.na(.x)
      anyDuplicated(unique(data.frame(.id[.w], .x[.w]))[[1L]]) > 0L
    },
    intersect(cols, names(events))
  )
}

#' Refuse a history value of a time-varying covariate when a record moves with a parameter
#'
#' The record at a moving time stores a value for the next `lag()`, so the right-hand side jumps at that time by the
#' change of the covariate; no sensitivity has that jump.  Only a calculated variable of a covariate that is carried
#' forward has none at a lagged dose: it holds the same value on both sides.  The model cannot tell a covariate from a
#' parameter, so this is checked with the events.
#'
#' @param object solve target
#' @param events event data frame
#' @param interp `rxControl()$covsInterpolation` (1: carried forward)
#' @return nothing; an error for the unsupported combination
#' @noRd
.rxHistCovGuard <- function(object, events, interp) {
  .mv <- tryCatch(rxModelVars(object), error = function(e) NULL)
  .sens <- grep("^rx__sens_", .mv$state, value = TRUE)
  .call <- "(?<![A-Za-z0-9_.])(?:lag|diff|lead)0?\\(([A-Za-z.][A-Za-z0-9_.]*)[,)]"
  .txt <- if (length(.sens)) rxNorm(.mv) else ""
  if (!grepl(.call, .txt, perl = TRUE)) {
    return(invisible())
  }
  .cov <- .rxHistVarying(events, .mv$params)
  if (length(.cov) == 0L) {
    return(invisible())
  }
  .l <- strsplit(.rxSensNameSE(.txt), "\n", fixed = TRUE)[[1]]
  .lhs <- sub("=.*$", "", .l)
  .words <- function(x) unlist(regmatches(x, gregexpr("(?<![A-Za-z0-9_.])[A-Za-z.][A-Za-z0-9_.]*", x, perl = TRUE)))
  # the lines, and the names in them, that the lines `w` depend on
  .needs <- function(w) {
    repeat {
      .new <- setdiff(which(.lhs %in% .words(sub("^[^=]*=", "", .l[w]))), w)
      if (length(.new) == 0L) {
        return(list(line = .l[w], words = .words(sub("^[^=]*=", "", .l[w]))))
      }
      w <- c(w, .new)
    }
  }
  .read <- .needs(grep("^(d/dt|[fF])\\(", .l))$line
  .var <- unique(sub(.call, "\\1", unlist(regmatches(.read, gregexpr(.call, .read, perl = TRUE))), perl = TRUE))
  # name the model's own variable in the message, not its sensitivity
  .var <- .var[order(startsWith(.var, "rx__sens_"))]
  .of <- lapply(.var, function(.v) if (.v %in% .lhs) intersect(.cov, .needs(which(.lhs == .v))$words) else .v)
  .par <- c(.mv$state, sub("__$", "", unlist(strsplit(sub("^rx__sens_.*?_BY_", "", .sens, perl = TRUE), "_BY_"))))
  .moves <- function(re) any(vapply(grep(re, .l), function(.w) any(.needs(.w)$words %in% .par), NA))
  .col <- function(nm) {
    .w <- which(tolower(names(events)) == nm)
    if (length(.w)) suppressWarnings(as.numeric(events[[.w[1L]]])) else 0
  }
  .rate <- any(.col("rate") != 0, na.rm = TRUE) || any(.col("evid") >= 10000, na.rm = TRUE)
  .all <- .moves("^mtime\\(") || (.rate && .moves("^(rate|dur|[fF])\\("))
  .lag <- .moves("^alag\\(")
  .how <- as.character(.mv$interp[.cov])
  .locf <- .cov[.how == "locf" | (.how == "default" & identical(as.integer(interp), 1L))]
  for (.i in seq_along(.var)) {
    .c <- intersect(.of[[.i]], .cov)
    if (length(.c) > 0L && (.all || (.lag && !(.var[.i] %in% .lhs && all(.c %in% .locf))))) {
      .rxHistStop(
        .var[.i],
        paste0(
          "when it reads the time-varying covariate '",
          .c[1L],
          "' and a dose or switch time moves with a parameter"
        )
      )
    }
  }
  invisible()
}
