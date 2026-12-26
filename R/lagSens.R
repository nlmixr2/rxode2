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
#' call is defined once, ahead of the first line that reads it.  A variable that is just a history call of anything
#' else (a covariate) keeps its line and is listed under its own name.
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
  if (!is.null(.hist)) {
    mv <- rxGetModel(paste(unlist(.out), collapse = "\n"))
  }
  .m <- regmatches(.lines, regexec(paste0("^([A-Za-z.][A-Za-z0-9_.]*)=", .re, ";$"), .lines, perl = TRUE))
  for (.p in .m[lengths(.m) > 0L]) {
    if (!(.p[5L] %in% c(mv$lhs, .params))) {
      .hist <- rbind(.hist, data.frame(name = .p[2L], fn = paste0(.p[3L], .p[4L]), var = .p[5L], k = .p[6L]))
    }
  }
  list(mv = mv, hist = .hist)
}

# The text of the history call of a row of `hist`.
.rxHistCall <- function(h) {
  paste0(h$fn, "(", h$var, if (nzchar(h$k)) paste0(",", h$k), ")")
}

#' Which history values move with which parameter
#'
#' Served: a history value in `d/dt()` of a model whose records stay where they are.  A record whose time can move with
#' a parameter (`alag()`, `rate()`, `dur()`, a switch time, and `f()`, which moves the stop of a data-rate infusion)
#' stores its value for the next `lag()`, so the right-hand side jumps there; `f()` of an infusion is read at several
#' records; no sensitivity has those terms.  Whether the value does jump depends on the data, so the model stops here.
#' The history of a covariate is no history value there, nor is one of a parameter that is only compared
#' (`if (lag0(occ) != occ)`, derivative 0): these are solved as before.
#'
#' @param model symengine environment from `.rxLoadPrune(histName = )`
#' @param params sensitivity parameters
#' @param records stop for a history value next to a record that can move
#' @return `NULL` when no right-hand side reads a history value that moves with a parameter; else a list: `hist` (the
#'   rows of `..hist` they read, also through each other), `val` (the value of each variable) and `nz` (logical, history
#'   values x parameters)
#' @noRd
.rxHistSensInfo <- function(model, params, records = TRUE) {
  .h <- get0("..hist", envir = model, inherits = FALSE)
  if (is.null(.h)) {
    return(NULL)
  }
  .get <- function(x) get0(x, envir = model, inherits = FALSE)
  .syms <- function(ex) unique(unlist(lapply(ex[!vapply(ex, is.null, NA)], .rxEventSensFreeSyms)))
  .state <- rxStateOde(model)
  .lhs <- model$..mv$lhs
  .val <- lapply(.h$var, function(.v) {
    .e <- .get(paste0("..lagVal_", .v))
    # a constant is not recorded: its value is the binding; a parameter or covariate is its own value
    if (!is.null(.e)) {
      .e
    } else if (.v %in% .lhs) {
      .get(.v)
    } else {
      symengine::Symbol(.rxSEres(.v))
    }
  })
  # a linCmt() amount read above the linCmt() line is a bare name; the read of the amount has the derivatives
  .lin <- .rxLinAmtReads(model)
  .val <- lapply(.val, function(.e) {
    for (.n in intersect(names(.lin), .rxEventSensFreeSyms(.e))) {
      .e <- symengine::subs(.e, symengine::Symbol(.n), eval(parse(text = .lin[[.n]]), envir = model))
    }
    .e
  })
  .fs <- lapply(.val, .rxEventSensFreeSyms)
  .own <- startsWith(.h$name, "rx__hist")
  .nz <- vapply(
    params,
    function(.p) .own & vapply(.fs, function(.f) any(c(.rxSEres(.p), .rxSEres(rxState(model))) %in% .f), NA),
    logical(nrow(.h))
  )
  .nz <- matrix(.nz, nrow(.h), length(params), dimnames = list(.h$name, params))
  for (.k in seq_len(nrow(.h))) {
    for (.i in which(.own)) {
      .nz[.i, ] <- .nz[.i, ] | colSums(.nz[.h$name %in% .fs[[.i]], , drop = FALSE]) > 0
    }
  }
  .moves <- .h$name[rowSums(.nz) > 0]
  .ddt <- lapply(paste0("rx__d_dt_", .state, "__"), .get)
  .refuse <- function(syms, what) {
    .w <- intersect(syms, .moves)
    if (length(.w) > 0L) {
      .rxHistStop(.h$var[match(.w[1L], .h$name)], what)
    }
  }
  .refuse(.syms(lapply(paste0("rx_", .state, "_ini_0__"), .get)), "in an initial condition")
  .delay <- lapply(.ddt[!vapply(.ddt, is.null, NA)], function(.e) {
    .e <- as.character(.e)
    if (grepl("delay(", .e, fixed = TRUE)) .rxFindNamedCalls(str2lang(.e), "delay")
  })
  .txt <- c(
    unlist(lapply(c(paste0("rx__pastRhs_", .state, "__"), paste0("rx__pastTau_", .state, "__")), .get)),
    vapply(unlist(.delay), deparse1, "")
  )
  .refuse(.moves[vapply(.moves, function(.m) any(grepl(.m, .txt, fixed = TRUE)), NA)], "in delay() or past()")
  .when <- .syms(c(.rxSensEventExprs(model, .state), model$..tswVal))
  # in d/dt(): not a covariate's own line, and a parameter's history only outside a comparison
  .cond <- .own & !(.h$var %in% .lhs)
  .cond[.cond] <- .h$name[.cond] %in% .rxHistOutsideCmp(.ddt)
  .read <- intersect(c(.syms(.ddt), .when), .h$name)
  .read <- .h$name[.h$name %in% .read & (.h$name %in% .when | .cond | (.own & .h$var %in% .lhs))]
  repeat {
    .new <- setdiff(intersect(unlist(.fs[.h$name %in% .read]), .h$name[.own]), .read)
    if (length(.new) == 0L) {
      break
    }
    .read <- c(.read, .new)
  }
  if (records && length(.read) > 0L && any(c(.rxSEres(c(params, .state)), .moves) %in% .when)) {
    .rxHistStop(
      .h$var[match(.read[1L], .h$name)],
      "in a model whose f(), alag(), rate(), dur() or switch time depends on a parameter"
    )
  }
  .w <- .h$name %in% intersect(.read, .moves)
  if (!any(.w)) {
    return(NULL)
  }
  if (any(.rxSEres(setdiff(rxState(model), .state)) %in% unlist(.fs[.w]))) {
    .rxHistStop(.h$var[.w][1L], "when it reads the sensitivity of a linCmt() compartment")
  }
  if (any(grepl("linCmtB(", vapply(.val[.w], as.character, ""), fixed = TRUE)) && .rxLinArgsMove(model, .h$name)) {
    .rxHistStop(.h$var[.w][1L], "when it reads a linCmt() whose parameters change with time", .rxLinToOdeHint)
  }
  list(hist = .h[.w, ], val = .val[.w], nz = .nz[.w, , drop = FALSE])
}

#' The reads of the linCmt() amounts of a loaded model
#'
#' @param model symengine environment
#' @return named list, amount -> the text of its `linCmtB()` read in symengine syntax; empty without a linCmt()
#' @noRd
.rxLinAmtReads <- function(model) {
  if (!exists("..linCmtCtx", envir = model, inherits = FALSE)) {
    return(list())
  }
  .rxSErestoreLinCmt(model)
  .amt <- setdiff(rxState(model), rxStateOde(model))
  .amt <- intersect(c("depot", "central", "peripheral1", "peripheral2"), .amt)
  Filter(Negate(is.null), sapply(.amt, .rxToSEtoLinCmt, simplify = FALSE))
}

#' Do the linCmt() parameters read the time, a state or a history value?
#'
#' The linCmt() sensitivities are those of parameters that are the same at every record.  A covariate that changes looks
#' like a parameter in the model text, so it is not found here.
#'
#' @param model symengine environment with a linCmt()
#' @param hist names of the history values
#' @return logical
#' @noRd
.rxLinArgsMove <- function(model, hist) {
  .rxSErestoreLinCmt(model)
  .arg <- unlist(mget(c("p1", "v1", "p2", "p3", "p4", "p5", "ka"), envir = .rxToSElinCmt))
  .fs <- lapply(.arg, function(.a) .rxEventSensFreeSyms(symengine::S(eval(parse(text = .a), envir = model))))
  any(c("t", "rx_time_pk", .rxSEres(rxState(model)), hist) %in% unlist(.fs))
}

#' Name the linCmt() amounts in lines that lag() reads
#'
#' At a dose record a `linCmtB()` read answers with the amount before the dose; the state is the amount after it, which
#' is the value `lag()` gives at the next record.
#'
#' @param model symengine environment
#' @param lines rxode2 lines
#' @return `lines` with each read of an amount written as the state
#' @noRd
.rxLinAmtNames <- function(model, lines) {
  if (!any(grepl("linCmtB(", lines, fixed = TRUE))) {
    return(lines)
  }
  .lin <- .rxLinAmtReads(model)
  for (.n in names(.lin)) {
    .read <- eval(parse(text = .lin[[.n]]), envir = model)
    lines <- gsub(rxFromSE(.read), .n, lines, fixed = TRUE)
  }
  lines
}

# The names that the expressions read outside the arguments of a comparison, whose derivative is 0.
.rxHistOutsideCmp <- function(ex) {
  .cmp <- c("rxEq", "rxNeq", "rxGt", "rxLt", "rxGeq", "rxLeq", "rxAnd", "rxOr", "rxNot")
  .walk <- function(e) {
    if (is.name(e)) {
      as.character(e)
    } else if (is.call(e) && !(as.character(e[[1L]])[1L] %in% .cmp)) {
      unlist(lapply(as.list(e)[-1L], .walk))
    }
  }
  unlist(lapply(ex[!vapply(ex, is.null, NA)], function(.e) {
    .walk(str2lang(gsub("**", "^", as.character(.e), fixed = TRUE)))
  }))
}

.rxLinToOdeHint <- "convert the model with linToOde() first"

.rxHistStop <- function(
  var,
  what,
  hint = "name in 'calcSens' only the parameters you need (TRUE takes the covariates too)"
) {
  stop(
    "sensitivities do not support the history (lag(), diff(), lead(), first() or last()) of '",
    var,
    "' ",
    what,
    "; ",
    hint,
    call. = FALSE
  )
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
  .i <- .rxHistSensInfo(.m, params, records = FALSE)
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
#' @param vars list of the 1 or 2 parameter sets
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
#' @param vars list of the 1 or 2 parameter sets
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
          .rxEventSensD2Sym(.v, .p[1L], .p[2L], .state)
        )
        .d <- if (is.null(.d)) "0" else .rxLinAmtNames(model, .resolve(.d))
        if (grepl("linCmtB\\(rx__PTR__,[^()]*,-2[01],", .d)) {
          # the kernel keeps no second derivatives next to an ODE: these reads are 0 there
          .rxHistStop(.h$var[.i], "in the second order (calcSens2) when it reads linCmt()", .rxLinToOdeHint)
        }
        .post[.vs] <- paste0(.vs, "=", .d)
        .pre <- c(.pre, paste0(.vs, "=0*t"))
      }
      .pre <- c(.pre, paste0(.hs, "=lag0(", .vs, ",1)"))
    }
  }
  list(pre = .pre, post = unname(.post))
}
