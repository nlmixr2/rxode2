## Delay differential equation (DDE) helpers for forward sensitivities: catalog
## the delay(state, T) terms and splice the variational delayed term
## d f_i / d[delay(y_j, T)] * delay(S_j, T) into each sensitivity ODE.

#' Top-level statements of a model's normalized text
#'
#' `rxNorm()` emits `if`/`else` with `}` and `else` on separate top-level
#' lines, which is only valid R inside a `{ }` block; wrap before parsing
#' (#1151).
#'
#' @param model anything `rxNorm()` accepts.
#' @return list of top-level statements (language objects).
#' @noRd
.rxNormStatements <- function(model) {
  .e <- parse(text = paste0("{\n", paste(rxNorm(model), collapse = "\n"), "\n}"))[[1L]]
  as.list(.e)[-1L]
}

#' Is a statement a `past(state, tau) <- expr` assignment?
#'
#' @param x a language object.
#' @return logical.
#' @noRd
.rxIsPastAssign <- function(x) {
  is.call(x) &&
    (identical(x[[1L]], quote(`=`)) ||
      identical(x[[1L]], quote(`<-`))) &&
    is.call(x[[2L]]) &&
    identical(x[[2L]][[1L]], quote(past)) &&
    length(x[[2L]]) == 3L
}

#' Catalog the delay(state, T) terms in a model
#'
#' Returns one row per distinct delayed term with a surrogate symbol name so
#' symengine can treat the delayed value as an independent variable when
#' differentiating.
#'
#' @param model anything `rxNorm()` accepts (rxode2 model, ui, model vars).
#' @return `NULL` when the model has no delay() terms, otherwise a data.frame
#'   with columns `state`, `tau` (duration expression text) and `surrogate`.
#' @author Matthew L. Fidler
#' @keywords internal
#' @noRd
.rxDelayTerms <- function(model) {
  .e <- .rxNormStatements(model)
  .found <- list()
  .walk <- function(x) {
    if (is.call(x)) {
      if (identical(x[[1]], quote(delay)) && length(x) == 3L) {
        .found[[length(.found) + 1L]] <<- list(
          state = deparse1(x[[2]]),
          tau = deparse1(x[[3]])
        )
      }
      for (.i in seq_along(x)) {
        .walk(x[[.i]])
      }
    }
  }
  for (.i in seq_along(.e)) {
    .walk(.e[[.i]])
  }
  if (length(.found) == 0L) {
    return(NULL)
  }
  .df <- do.call(
    rbind,
    lapply(.found, function(z) {
      data.frame(state = z$state, tau = z$tau, stringsAsFactors = FALSE)
    })
  )
  .df <- unique(.df)
  rownames(.df) <- NULL
  .df$surrogate <- paste0("rx__dly_", .df$state, "_", seq_len(nrow(.df)), "__")
  .df
}

#' Evaluate stored rxode2 text in a symengine env
#'
#' The `past()` pieces are stored as plain rxode2 source text, which is not
#' symengine syntax: `THETA[1]`/`ETA[1]` are subscripts there and symbols
#' (`THETA_1_`) in the env, so evaluating the text directly fails on every
#' mu-referenced model.  Translate it the way the model body itself was
#' translated, then evaluate inside `with()` (the safe idiom -- symengine masks
#' `get`/`[[`).
#'
#' @param model symengine environment.
#' @param txt rxode2 source text.
#' @return the `Basic` it evaluates to, or `NULL` when it does not resolve.
#' @noRd
.rxSeEvalTxt <- function(model, txt) {
  .e <- tryCatch(parse(text = txt)[[1L]], error = function(e) NULL)
  if (is.null(.e)) {
    return(NULL)
  }
  .se <- tryCatch(.rxToSE(.e, envir = model), error = function(e) NULL)
  if (is.null(.se)) {
    return(NULL)
  }
  .b <- tryCatch(eval(parse(text = paste0("with(model,", .se, ")"))), error = function(e) NULL)
  if (inherits(.b, "Basic")) .b else NULL
}

#' Resolve a stored past() delay duration through a symengine env
#'
#' The duration is rendered by evaluating a surrogate `delay(state, tau)` in the
#' env and taking its second argument back off, so it comes out as the same
#' expression the duration `.rxDelaySensAugment()` reads off the augmented
#' `d/dt()` is (both are `deparse1()` of the same `rxFromSE()` round trip; the
#' spacing `deparse1()` puts around an operator is normalized away when a history
#' is matched to its `delay()`).  Evaluating the duration on
#' its own is the fallback; a constant-folded intermediate is stored as a plain R
#' numeric rather than a `Basic`, which is exactly the case the surrogate gets
#' right and a bare `eval()` does not.  An unresolvable duration (env binding
#' missing, eval error) keeps its stored text.
#'
#' @param model symengine environment.
#' @param state state the history belongs to.
#' @param tauTxt stored duration text (`rx__pastTau_STATE__`).
#' @return duration text to emit.
#' @noRd
.rxTauFromEnv <- function(model, state, tauTxt) {
  if (is.null(tauTxt)) {
    return(tauTxt)
  }
  .b <- .rxSeEvalTxt(model, paste0("delay(", state, ",", tauTxt, ")"))
  if (!is.null(.b)) {
    .c <- tryCatch(parse(text = rxFromSE(.b))[[1L]], error = function(e) NULL)
    if (is.call(.c) && length(.c) == 3L) return(deparse1(.c[[3L]]))
  }
  .t <- .rxSeEvalTxt(model, tauTxt)
  if (!is.null(.t)) {
    return(rxFromSE(.t))
  }
  tauTxt
}

#' Read a state's stored past() history out of a symengine env, resolved
#'
#' Both the history RHS and the duration are stored as plain rxode2 text
#' (`rx__pastRhs_STATE__` / `rx__pastTau_STATE__`, see `R/symengine.R`).  The RHS
#' has always been resolved back through the env; the duration was not, so a
#' duration written as an intermediate (`T`) was emitted verbatim even though that
#' intermediate had been dead-code eliminated from the generated model, while the
#' matching `delay()` had its duration inlined by symengine.  Resolving both here
#' is what keeps the emitted `past()` line matched to its `delay()` terms, and
#' keeps the three emitters from drifting apart.  Both go through `.rxSeEvalTxt()`,
#' so a `THETA[n]`/`ETA[n]` subscript resolves as well -- without it a
#' mu-referenced history resolved to nothing and its per-parameter sensitivity
#' pre-history lines were silently dropped.
#'
#' @param model symengine environment.
#' @param state state the history belongs to.
#' @return `NULL` when the state has no `past()`, otherwise a list with the
#'   resolved duration `tau`, the resolved history text `rhs`, and the history
#'   `Basic` `rhsB` (`NULL` when it did not resolve) for differentiation.
#' @noRd
.rxPastFromEnv <- function(model, state) {
  .rhsTxt <- base::mget(paste0("rx__pastRhs_", state, "__"), envir = model, ifnotfound = list(NULL))[[1L]]
  if (is.null(.rhsTxt)) {
    return(NULL)
  }
  .tauTxt <- base::mget(paste0("rx__pastTau_", state, "__"), envir = model, ifnotfound = list(NULL))[[1L]]
  ## resolve the duration first: rxFromSE() of a Basic holding lag0()/llik*()
  ## poisons the next `[[`/get read from the env, and the history RHS is the one
  ## that may carry such a call
  .tau <- .rxTauFromEnv(model, state, .tauTxt)
  .rhsB <- .rxSeEvalTxt(model, .rhsTxt)
  list(tau = .tau, rhs = if (is.null(.rhsB)) .rhsTxt else rxFromSE(.rhsB), rhsB = .rhsB)
}

#' Base past(state, tau) <- expr history lines from a symengine env
#'
#' Rebuilds the base `past(state,tau)=expr` line(s) from the stored
#' `rx__pastRhs_STATE__` / `rx__pastTau_STATE__` text; used by gradient-free
#' estimators (SAEM) whose symengine env is built without sensitivities.
#'
#' @param model a symengine environment (as from `.loadSymengine`/`rxS`).
#' @return character vector of past() lines, or NULL if none.
#'
#' @keywords internal
#'
#' @export
.rxPastBaseLinesFromEnv <- function(model) {
  .states <- tryCatch(rxode2::rxStateOde(model), error = function(e) character(0))
  .lines <- character(0)
  for (.si in .states) {
    ## resolve through the env so the injected line references root parameters
    .p <- .rxPastFromEnv(model, .si)
    if (is.null(.p)) {
      next
    }
    .lines <- c(.lines, sprintf("past(%s,%s)=%s", .si, .p$tau, .p$rhs))
  }
  if (length(.lines)) .lines else NULL
}

#' Extract past(state, tau) <- expr non-constant-history terms from a model
#'
#' @param model anything `rxNorm()` accepts.
#' @return list of {state, tau, expr} (character), or NULL if none.
#' @noRd
.rxPastTerms <- function(model) {
  .e <- .rxNormStatements(model)
  .found <- list()
  for (.i in seq_along(.e)) {
    .st <- .e[[.i]]
    ## past(state, tau) = expr  parses as `=`(past(state, tau), expr)
    if (.rxIsPastAssign(.st)) {
      .lhs <- .st[[2L]]
      .found[[length(.found) + 1L]] <- list(
        state = deparse1(.lhs[[2L]]),
        tau = deparse1(.lhs[[3L]]),
        expr = deparse1(.st[[3L]])
      )
    }
  }
  if (length(.found) == 0L) {
    return(NULL)
  }
  .found
}

#' Validate past(state, tau) <- expr non-constant-history lines
#'
#' The state must be a delayed ODE state, the duration must match one of its
#' delay() terms, and the history expression may not reference an ODE state;
#' machine-generated sensitivity histories (rx__sens_*) are skipped.
#'
#' @param model anything `rxNorm()` accepts.
#' @return invisibly NULL; errors on an invalid past() line.
#' @noRd
.rxValidatePast <- function(model) {
  ## a past() history inside an if/else branch is invisible to the top-level
  ## scan (and its conditional C emission would leave the history undefined on
  ## the other branch): reject it outright
  .assertNoNestedPast <- function(x) {
    if (is.call(x)) {
      if (.rxIsPastAssign(x)) {
        stop(
          sprintf(
            "past(%s, %s) must be at the top level of the model (not inside if/else)",
            deparse1(x[[2L]][[2L]]),
            deparse1(x[[2L]][[3L]])
          ),
          call. = FALSE
        )
      }
      for (.i in seq_along(x)) {
        .assertNoNestedPast(x[[.i]])
      }
    }
  }
  for (.st in .rxNormStatements(model)) {
    if (.rxIsPastAssign(.st)) {
      next
    }
    .assertNoNestedPast(.st)
  }
  .past <- .rxPastTerms(model)
  if (is.null(.past)) {
    return(invisible(NULL))
  }
  .states <- rxode2::rxStateOde(model)
  .delays <- .rxDelayTerms(model)
  for (.p in .past) {
    if (grepl("^rx__sens_", .p$state)) {
      next
    } # machine-generated, trusted
    if (!(.p$state %in% .states)) {
      stop(
        sprintf("past(%s, %s): '%s' is not an ODE state (define d/dt(%s))", .p$state, .p$tau, .p$state, .p$state),
        call. = FALSE
      )
    }
    .sd <- if (is.null(.delays)) NULL else .delays[.delays$state == .p$state, , drop = FALSE]
    if (is.null(.sd) || nrow(.sd) == 0L) {
      stop(
        sprintf(
          "past(%s, %s): '%s' has no delay(%s, ...) term (a past history is only used by delay())",
          .p$state,
          .p$tau,
          .p$state,
          .p$state
        ),
        call. = FALSE
      )
    }
    if (!(.p$tau %in% .sd$tau)) {
      stop(
        sprintf(
          "past(%s, %s): duration '%s' does not match any delay(%s, ...) (found: %s)",
          .p$state,
          .p$tau,
          .p$tau,
          .p$state,
          paste(unique(.sd$tau), collapse = ", ")
        ),
        call. = FALSE
      )
    }
    .refs <- tryCatch(all.vars(parse(text = .p$expr)[[1L]]), error = function(e) character(0))
    .bad <- intersect(.refs, .states)
    if (length(.bad) > 0L) {
      stop(
        sprintf(
          "past(%s, %s): history may not reference ODE state(s) '%s' (it is a function of t and parameters only)",
          .p$state,
          .p$tau,
          paste(.bad, collapse = "', '")
        ),
        call. = FALSE
      )
    }
  }
  invisible(NULL)
}

#' Named list of explicit assignments (lhs = rhs) in a model
#'
#' Skips ODE (`d/dt(...)`) and compartment-property lines; used to resolve a
#' delay-duration expression down to its root symbols.  Recurses into
#' `if`/`else` branches; an lhs assigned more than once maps to a
#' `(rhs1)+(rhs2)` union of its rhs texts so root-variable resolution stays
#' conservative (any branch may execute).
#'
#' @param model anything `rxNorm()` accepts.
#' @return named character vector mapping each assigned lhs to its rhs text.
#' @noRd
.rxModelDefs <- function(model) {
  .defs <- character(0)
  .collect <- function(x) {
    if (!is.call(x)) {
      return(invisible(NULL))
    }
    if (identical(x[[1L]], quote(`=`)) || identical(x[[1L]], quote(`<-`))) {
      .lhs <- x[[2L]]
      ## only simple `name = rhs` assignments (skip d/dt(x), f(x), etc.)
      if (is.name(.lhs)) {
        .nm <- as.character(.lhs)
        .rhs <- deparse1(x[[3L]])
        if (.nm %in% names(.defs) && !identical(.defs[[.nm]], .rhs)) {
          .defs[[.nm]] <<- paste0("(", .defs[[.nm]], ")+(", .rhs, ")")
        } else {
          .defs[[.nm]] <<- .rhs
        }
      }
    } else if (identical(x[[1L]], quote(`if`)) || identical(x[[1L]], quote(`{`))) {
      for (.i in seq_along(x)[-1L]) {
        .collect(x[[.i]])
      }
    }
    invisible(NULL)
  }
  for (.st in .rxNormStatements(model)) {
    .collect(.st)
  }
  .defs
}

#' Root symbols an expression depends on, resolving through model definitions
#'
#' Transitively expands the free variables of `exprText` through the model's
#' explicit assignments so, e.g., `tau` defined as `exp(eta_tau)` resolves to
#' `eta_tau`.
#'
#' @param exprText expression text (e.g. a delay duration).
#' @param defs named vector from `.rxModelDefs()`.
#' @return character vector of root symbol names.
#' @noRd
.rxResolveRootVars <- function(exprText, defs) {
  .seen <- character(0)
  .roots <- character(0)
  .stack <- all.vars(parse(text = exprText))
  while (length(.stack) > 0L) {
    .v <- .stack[[1L]]
    .stack <- .stack[-1L]
    if (.v %in% .seen) {
      next
    }
    .seen <- c(.seen, .v)
    if (.v %in% names(defs)) {
      .stack <- c(.stack, all.vars(parse(text = defs[[.v]])))
    } else {
      .roots <- c(.roots, .v)
    }
  }
  unique(.roots)
}

#' Root symbols an expression depends on, resolving through a symengine env
#'
#' Env-based analogue of `.rxResolveRootVars()` used inside `.rxSens()`.
#' Bindings are read with `get0(envir=)` (bare `get()` is masked by symengine).
#'
#' @param exprText expression text (e.g. a delay duration).
#' @param model symengine environment.
#' @return character vector of root symbol names.
#' @noRd
.rxResolveRootVarsSE <- function(exprText, model) {
  .seen <- character(0)
  .roots <- character(0)
  .stack <- all.vars(parse(text = .rxSensNameSE(exprText)))
  while (length(.stack) > 0L) {
    .v <- .stack[[1L]]
    .stack <- .stack[-1L]
    if (.v %in% .seen) {
      next
    }
    .seen <- c(.seen, .v)
    .def <- get0(.v, envir = model, inherits = FALSE)
    if (is.null(.def)) {
      .roots <- c(.roots, .v)
      next
    }
    .fv <- tryCatch(all.vars(parse(text = .rxSensNameSE(rxFromSE(.def)))), error = function(e) .v)
    if (length(.fv) == 0L) {
      ## numeric constant: not a parameter root
    } else if (length(.fv) == 1L && .fv == .v) {
      .roots <- c(.roots, .v) # symbol defined as itself
    } else {
      .stack <- c(.stack, .fv)
    }
  }
  unique(.roots)
}

#' Validate that delay durations do not depend on a state (env)
#'
#' Parameter/eta-dependent delay durations are supported; a duration depending
#' on a *state* would need the state's own sensitivity inside the duration and
#' is rejected.  Used inside `.rxSens()`.
#'
#' @param model symengine environment from the model loader.
#' @return invisibly `TRUE`; stops with an informative error otherwise.
#' @noRd
.rxDelayValidateTauSE <- function(model) {
  .states <- rxStateOde(model)
  ## walk each RHS as rxFromSE text (symengine intercepts VecBasic `[[`)
  for (.si in .states) {
    .f <- get0(paste0("rx__d_dt_", .si, "__"), envir = model, inherits = FALSE)
    if (is.null(.f)) {
      next
    }
    .e <- parse(text = rxFromSE(.f))
    .walk <- function(x) {
      if (is.call(x)) {
        if (identical(x[[1L]], quote(delay)) && length(x) == 3L) {
          .stateJ <- deparse1(x[[2L]])
          .tau <- deparse1(x[[3L]])
          .bad <- intersect(.rxResolveRootVarsSE(.tau, model), .states)
          if (length(.bad) > 0L) {
            stop(
              "delay duration 'delay(",
              .stateJ,
              ", ",
              .tau,
              ")' depends on the state(s) ",
              paste(.bad, collapse = ", "),
              "; state-dependent delays are not supported for sensitivities",
              call. = FALSE
            )
          }
        }
        for (.i in seq_along(x)) {
          .walk(x[[.i]])
        }
      }
    }
    for (.i in seq_along(.e)) {
      .walk(.e[[.i]])
    }
  }
  invisible(TRUE)
}

#' Augment forward-sensitivity equations with the delayed (variational) terms
#'
#' Each forward-sensitivity ODE gains
#' `+ (d f_i / d[delay(y_j, T)]) * delay(rx__sens_<y_j>_BY_<p>__, T)`; the
#' delayed Jacobian comes from substituting the delay subexpression with a
#' fresh symbol and differentiating.
#'
#' @param model symengine environment from `.rxLoadPrune()` (holds the original
#'   ODE RHS as `rx__d_dt_<state>__`).
#' @param sensVec the `..sens` character vector produced by `.rxSens()`.
#' @param params character vector of sensitivity parameters.
#' @return `sensVec` with the delayed terms spliced into each matching equation.
#' @author Matthew L. Fidler
#' @noRd
.rxDelaySensAugment <- function(model, sensVec, params) {
  if (length(sensVec) == 0L) {
    return(sensVec)
  }
  .states <- rxStateOde(model)
  ## Per original state, the delay terms in its RHS and their delayed Jacobians.
  .delayJac <- lapply(.states, function(.si) {
    .f <- get(paste0("rx__d_dt_", .si, "__"), envir = model)
    .fns <- tryCatch(symengine::function_symbols(.f), error = function(e) NULL)
    if (is.null(.fns) || length(.fns) == 0L) {
      return(list())
    }
    .out <- list()
    for (.k in seq_along(.fns)) {
      .fn <- .fns[[.k]]
      ## identify delay() symbols via rxFromSE text (as.character()/get_args()
      ## are intercepted here)
      .fnTxt <- rxFromSE(.fn)
      if (!grepl("^delay\\(", .fnTxt)) {
        next
      }
      .call <- parse(text = .fnTxt)[[1L]]
      .stateJ <- deparse1(.call[[2L]])
      .tau <- deparse1(.call[[3L]])
      .gName <- paste0("rx__gdly", .k, "TMP__")
      .g <- symengine::S(.gName)
      .dj <- symengine::D(symengine::subs(.f, .fn, .g), .g)
      .djTxt <- rxFromSE(.dj)
      ## restore the substituted symbol back to the delay() subexpression
      .djTxt <- gsub(.gName, paste0("delay(", .stateJ, ",", .tau, ")"), .djTxt, fixed = TRUE)
      ## param-dependent delay: precompute d tau/d p here (symengine work stays
      ## in this lapply; the splice below is pure string assembly)
      .dtauByP <- stats::setNames(rep("0", length(params)), params)
      ## eval the duration text in the env to resolve intermediates (S() on a
      ## function expression is intercepted here)
      .tauRes <- .rxSeEvalTxt(model, .tau)
      if (!is.null(.tauRes) && inherits(.tauRes, "Basic")) {
        for (.pp in params) {
          ## assign before rxFromSE, which captures its argument (NSE)
          .psym <- .rxSEres(.pp)
          .dD <- tryCatch(symengine::D(.tauRes, .psym), error = function(e) NULL)
          if (!is.null(.dD)) .dtauByP[.pp] <- rxFromSE(.dD)
        }
      }
      .out[[length(.out) + 1L]] <- list(
        stateJ = .stateJ,
        tau = .tau,
        djac = .djTxt,
        dtauByP = .dtauByP,
        lagF = .rxDelayDoseLagF(model, .stateJ, params)
      )
    }
    .out
  })
  names(.delayJac) <- .states
  ## Non-constant pre-history: re-add the base past() line and emit the
  ## per-sensitivity-compartment history
  ## past(rx__sens_<state>_BY_<p>__, tau) = d(expr)/d(p).
  .baseLines <- character(0) # base state history (also needed by gradient-free SAEM)
  .pastLines <- character(0) # base + per-sensitivity-compartment histories
  for (.si in .states) {
    ## resolve through the env so the line references root parameters
    ## (past()-only intermediates are dead-code eliminated from the model)
    .pe <- .rxPastFromEnv(model, .si)
    if (is.null(.pe)) {
      next
    }
    .rhsB <- .pe$rhsB
    .base <- sprintf("past(%s,%s)=%s", .si, .pe$tau, .pe$rhs)
    .baseLines <- c(.baseLines, .base)
    .pastLines <- c(.pastLines, .base)
    ## sens-compartment pre-history: d(history)/d(param)
    if (is.null(.rhsB)) {
      next
    }
    for (.p in params) {
      .dp <- tryCatch(symengine::D(.rhsB, .rxSEres(.p)), error = function(e) NULL)
      if (is.null(.dp)) {
        next
      }
      .dpTxt <- rxFromSE(.dp)
      if (identical(.dpTxt, "0")) {
        next
      }
      .pastLines <- c(.pastLines, sprintf("past(rx__sens_%s_BY_%s__,%s)=%s", .si, .p, .pe$tau, .dpTxt))
    }
  }
  ## append; unique dedups the base past() line shared by the 1st/2nd-order augments
  .prevBase <- base::mget("..pastBaseLines", envir = model, ifnotfound = list(NULL))[[1L]]
  .baseLines <- unique(c(.prevBase, .baseLines))
  assign("..pastBaseLines", if (length(.baseLines)) .baseLines else NULL, envir = model)
  .prevPast <- base::mget("..pastLines", envir = model, ifnotfound = list(NULL))[[1L]]
  .pastLines <- unique(c(.prevPast, .pastLines))
  assign("..pastLines", if (length(.pastLines)) .pastLines else NULL, envir = model)
  if (all(lengths(.delayJac) == 0L)) {
    assign("..sensDelayAlagF", NULL, envir = model)
    return(sensVec)
  }
  ## Dose-induced breaking-point jump (a delay or a dose alag() of y_j that
  ## depends on p): reproduce [S_i]=-(djac)*[y_j]*d(alag_j+tau)/dp with a
  ## modeled bolus on the sensitivity compartment (alag=alag_j+tau,
  ## f=-(djac)*d(alag_j+tau)/dp*F_j); a no-op unless rxSolve() adds the
  ## mirroring doses.
  .alagf <- character(0)
  for (.si in .states) {
    .dj <- .delayJac[[.si]]
    if (is.null(.dj) || length(.dj) == 0L) {
      next
    }
    for (.p in params) {
      .cand <- list()
      for (z in .dj) {
        .dtau <- z$dtauByP[[.p]]
        .dt <- .rxDelayJumpDt(.dtau, z$lagF$dlagByP[[.p]])
        if (!identical(.dt, "0")) {
          .cand[[length(.cand) + 1L]] <- list(z = z, dt = .dt, tauMoves = !identical(.dtau, "0"))
        }
      }
      .cand <- .rxDelayJumpPick(.cand)
      if (length(.cand) == 0L) {
        next
      }
      # one delay term per state/param (per-cmt alag/f)
      .sensCmt <- paste0("rx__sens_", .si, "_BY_", .p, "__")
      .z <- .cand[[1L]]$z
      .alagf <- c(.alagf, .rxDelayJumpAlagF(.sensCmt, .z$tau, .z$djac, .cand[[1L]]$dt, .z$lagF, .states))
    }
  }
  assign("..sensDelayAlagF", if (length(.alagf)) .alagf else NULL, envir = model)
  vapply(
    sensVec,
    function(.entry) {
      .m <- regmatches(.entry, regexec("^d/dt\\(rx__sens_(.+?)_BY_(.+)__\\)=", .entry))[[1L]]
      if (length(.m) != 3L) {
        return(.entry)
      }
      .si <- .m[2L]
      .p <- .m[3L]
      .dj <- .delayJac[[.si]]
      if (is.null(.dj) || length(.dj) == 0L) {
        return(.entry)
      }
      .add <- vapply(
        .dj,
        function(z) {
          ## delay(S_j, tau): the value-sensitivity of the delayed state.
          .term <- paste0("+(", z$djac, ")*delay(rx__sens_", z$stateJ, "_BY_", .p, "__,", z$tau, ")")
          ## param-dependent delay adds -ydot_j(t-tau)*dtau/dp, with
          ## ydot_j(t-tau) = rxDelayD(y_j, tau)
          .dtau <- z$dtauByP[[.p]]
          if (!is.null(.dtau) && !identical(.dtau, "0")) {
            .term <- paste0(.term, "-(", z$djac, ")*rxDelayD(", z$stateJ, ",", z$tau, ")*(", .dtau, ")")
          }
          .term
        },
        character(1L)
      )
      .add <- paste(.add, collapse = "")
      ## insert before the initial-condition line (if any), otherwise append
      .nl <- regexpr("\n", .entry, fixed = TRUE)
      if (.nl > 0L) {
        paste0(substr(.entry, 1L, .nl - 1L), .add, substr(.entry, .nl, nchar(.entry)))
      } else {
        paste0(.entry, .add)
      }
    },
    character(1L),
    USE.NAMES = FALSE
  )
}

## Modeled alag()/f() of the delayed state j and d(alag_j)/dp, from the
## symengine env `m`: a bolus into y_j reaches delay(y_j, T) at
## t_dose + alag_j + T.
.rxDelayDoseLagF <- function(m, stateJ, params) {
  .dlag <- stats::setNames(rep("0", length(params)), params)
  .lag <- get0(paste0("rx_lag_", stateJ, "_"), envir = m, inherits = FALSE)
  .f <- get0(paste0("rx_f_", stateJ, "_"), envir = m, inherits = FALSE)
  # a constant alag()/f() is stored as a number, an expression as a Basic
  .txt <- function(x, def) {
    if (inherits(x, "Basic")) {
      return(rxFromSE(x))
    }
    if (is.numeric(x) && length(x) == 1L) {
      return(if (x == as.numeric(def)) def else sprintf("%.17g", x))
    }
    def
  }
  if (inherits(.lag, "Basic")) {
    for (.p in params) {
      .d <- tryCatch(symengine::D(.lag, .rxSEres(.p)), error = function(e) NULL)
      if (!is.null(.d)) .dlag[.p] <- rxFromSE(.d)
    }
  }
  list(lag = .txt(.lag, "0"), f = .txt(.f, "1"), dlagByP = .dlag)
}

## d(breaking point)/dp = dtau/dp + d(alag_j)/dp, as text ("0" when neither moves)
.rxDelayJumpDt <- function(dtau, dlag) {
  .z <- function(x) is.null(x) || identical(x, "0")
  if (.z(dlag)) {
    return(if (.z(dtau)) "0" else dtau)
  }
  if (.z(dtau)) {
    return(dlag)
  }
  paste0("(", dtau, ")+(", dlag, ")")
}

## One alag()/f() per sensitivity compartment: the terms whose delay moves
## win (as before #2551); a lone lag-only term is used; several lag-only terms
## (doses of different states) get no jump.
.rxDelayJumpPick <- function(cands) {
  .tm <- vapply(cands, function(x) x$tauMoves, logical(1))
  if (any(.tm)) {
    return(cands[.tm])
  }
  if (length(cands) == 1L) cands else list()
}

## `e` as read `tau` earlier: each state from its history, and t shifted
.rxDelayEarlier <- function(e, states, tau) {
  if (is.name(e)) {
    .nm <- as.character(e)
    if (.nm %in% states) {
      ## just before the dose: the history holds the value after it at the dose time
      return(call("delay", e, call("+", call("(", tau), 1e-7)))
    }
    if (.nm %in% c("t", "time")) {
      return(call("(", call("-", e, call("(", tau))))
    }
    return(e)
  }
  if (is.call(e)) {
    .fn <- if (is.name(e[[1L]])) as.character(e[[1L]]) else ""
    ## the first argument of these is a compartment, not its value
    .cmt <- .fn == "delay" || grepl("^(tad|tafd|tlast|tfirst|dosenum|podo|dose)0?$", .fn)
    for (.i in seq_along(e)[if (.cmt) -(1:2) else -1L]) {
      e[[.i]] <- .rxDelayEarlier(e[[.i]], states, tau)
    }
    if (.fn == "delay" && length(e) == 3L) {
      e[[3L]] <- call("+", call("(", e[[3L]]), call("(", tau))
    }
  }
  e
}

## alag()/f() lines of the jump bolus on a 1st-order sensitivity compartment
.rxDelayJumpAlagF <- function(sensCmt, tau, djac, dt, lagF, states) {
  .lag <- if (identical(lagF$lag, "0")) tau else paste0("(", tau, ")+(", lagF$lag, ")")
  .f <- sprintf("-(%s)*(%s)", djac, dt)
  if (!identical(lagF$f, "1")) {
    ## the bolus is given `tau` after the dose whose f() it repeats
    .at <- .rxDelayEarlier(str2lang(lagF$f), states, str2lang(tau))
    .f <- paste0(.f, "*(", paste(deparse(.at, width.cutoff = 500L), collapse = ""), ")")
  }
  c(sprintf("alag(%s)=%s", sensCmt, .lag), sprintf("f(%s)=%s", sensCmt, .f))
}

#' Dose-induced breaking-point jump for forward delay sensitivities
#'
#' A bolus `[y_j]` into a state read by `delay(y_j, T)` reaches the delayed
#' lookup at `t = t_dose + alag_j + T`; when that time moves with `p` (through
#' `T(p)` or a modeled `alag_j(p)`), the 1st-order sensitivity jumps there by
#' `[S_i] = -(d f_i/d delay(y_j,T)) * [y_j] * d(alag_j + T)/dp`, reproduced as a
#' modeled bolus of `[y_j]` on the sensitivity compartment with modeled lag
#' `alag_j + T` and bioavailability `-(d f_i/d delay)*d(alag_j + T)/dp*F_j`.
#' `.rxDelaySensJumpMap()` does the model-only symengine analysis (cached via
#' `.rxDelaySensJumpMapCached()`); `.rxDelaySensJumpEvents()` rbinds the
#' mirroring doses per solve; `.rxDelaySensJump()` does both.
#'
#' @param model base ODE model (anything `rxNorm()` accepts).
#' @param calcSens character vector of sensitivity parameters.
#' @param events an rxode2 event table (to mirror the state-j doses onto the
#'   sensitivity compartments).
#' @param jumpMap the jump map from `.rxDelaySensJumpMap()` (`$jumpMap`).
#' @param st ODE state names (`$st` from `.rxDelaySensJumpMap()`), for numeric-cmt
#'   resolution.
#' @return `.rxDelaySensJumpMap()`: list with `alagf`, `jumpMap`, and `st`, or
#'   `NULL` when the model has no parameter-dependent delay.  `.rxDelaySensJump()`:
#'   list with `alagf` and `events`, or `NULL`.
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
.rxDelaySensJumpMap <- function(model, calcSens) {
  # numeric defaults (`tau <- 1.5`) stay symbolic so their derivatives survive
  .m <- rxode2::rxS(rxode2::rxGetModel(model), FALSE, promoteLinSens = FALSE)
  .st <- rxode2::rxStateOde(.m)
  .ns <- length(.st)
  .findDelays <- function(e, acc = list()) {
    if (is.call(e)) {
      if (identical(e[[1L]], as.name("delay")) && length(e) == 3L) {
        acc[[length(acc) + 1L]] <- e
      }
      for (.a in as.list(e)[-1L]) {
        acc <- .findDelays(.a, acc)
      }
    }
    acc
  }
  .substDelay <- function(e, target, repl) {
    if (identical(e, target)) {
      return(repl)
    }
    if (is.call(e)) {
      for (.i in seq_along(e)) {
        e[[.i]] <- .substDelay(e[[.i]], target, repl)
      }
    }
    e
  }
  .alagf <- character(0)
  .jumpMap <- list()
  for (i in seq_len(.ns)) {
    # skip sensitivity compartments when applied to an already-augmented model
    # (their d/dt carries delay(rx__sens_*, tau) which must not spawn its own jump)
    if (grepl("^rx__sens_", .st[i])) {
      next
    }
    .fi <- get0(paste0("rx__d_dt_", .st[i], "__"), envir = .m, inherits = FALSE)
    if (is.null(.fi)) {
      next
    }
    .fiTxt <- rxode2::rxFromSE(.fi)
    .full <- parse(text = .fiTxt)[[1L]]
    .seen <- character(0)
    .cand <- list()
    for (.dc in .findDelays(.full)) {
      .dcTxt <- deparse1(.dc)
      if (.dcTxt %in% .seen) {
        next
      }
      .seen <- c(.seen, .dcTxt)
      .stateJ <- deparse1(.dc[[2L]])
      .tau <- deparse1(.dc[[3L]])
      if (is.na(match(.stateJ, .st))) {
        next
      }
      .g <- "rx__gdlyJTMP__"
      .dj <- symengine::D(
        .rxSEparse(.rxSensNameSE(deparse1(.rxSEresLang(.substDelay(.full, .dc, as.name(.g)))))),
        symengine::S(.g)
      )
      .djTxt <- gsub(.g, paste0("delay(", .stateJ, ",", .tau, ")"), rxode2::rxFromSE(.dj), fixed = TRUE)
      .tauRes <- .rxSeEvalTxt(.m, .tau)
      .lagF <- .rxDelayDoseLagF(.m, .stateJ, calcSens)
      for (.p in calcSens) {
        .dtau <- "0"
        if (!is.null(.tauRes) && inherits(.tauRes, "Basic")) {
          .dD <- tryCatch(symengine::D(.tauRes, .rxSEres(.p)), error = function(e) NULL)
          if (!is.null(.dD)) .dtau <- rxode2::rxFromSE(.dD)
        }
        .dt <- .rxDelayJumpDt(.dtau, .lagF$dlagByP[[.p]])
        if (identical(.dt, "0")) {
          next
        }
        .sensCmt <- paste0("rx__sens_", .st[i], "_BY_", .p, "__")
        .cand[[.sensCmt]] <- c(
          .cand[[.sensCmt]],
          list(list(
            stateJ = .stateJ,
            tau = .tau,
            djac = .djTxt,
            dt = .dt,
            lagF = .lagF,
            tauMoves = !identical(.dtau, "0"),
            deps = .rxDelaySensJumpDeps(.m, .tauRes, .stateJ)
          ))
        )
      }
    }
    for (.sensCmt in names(.cand)) {
      .c <- .rxDelayJumpPick(.cand[[.sensCmt]])
      if (length(.c) == 0L) {
        next
      }
      if (length(.c) > 1L) {
        stop(
          "forward-sens dose-jump supports one delay term per state/param; '",
          .sensCmt,
          "' has more than one",
          call. = FALSE
        )
      }
      .c <- .c[[1L]]
      # jump [S_i] = -(F_Xd_ij) * [y_j] * d(alag_j + tau)/dp  ==  bolus [y_j]
      # with lag alag_j + tau, bioavailability -(F_Xd_ij)*d(alag_j + tau)/dp*F_j,
      # on the sensitivity compartment.
      .alagf <- c(.alagf, .rxDelayJumpAlagF(.sensCmt, .c$tau, .c$djac, .c$dt, .c$lagF, .st))
      .jumpMap[[length(.jumpMap) + 1L]] <- list(sensCmt = .sensCmt, stateJ = .c$stateJ, deps = .c$deps)
    }
  }
  if (length(.jumpMap) == 0L) {
    return(NULL)
  }
  # linCmt() compartments are numbered apart from the ODE states, so a numeric
  # or missing cmt cannot be named from .st
  .lin <- tryCatch(rxModelVars(model)$flags[["linCmtFlg"]] != 0L, error = function(e) FALSE)
  attr(.st, "linCmt") <- isTRUE(.lin)
  # mirrored doses would count in the subject-wide dose history (tad(),
  # dosenum(), ...), changing the solution itself; such a model gets no jump
  .norm <- tryCatch(rxNorm(model), error = function(e) "")
  attr(.st, "doseHistory") <- grepl(
    "\\b(tad|tafd|tlast|tfirst|dosenum|podo|dose)0?\\(\\s*\\)",
    paste(.norm, collapse = "\n"),
    perl = TRUE
  )
  list(alagf = .alagf, jumpMap = .jumpMap, st = .st)
}

# Symbols the jump inputs (the delay duration and the delayed state's f() and
# alag()) depend on; the jump assumes they are constant between dose and jump.
.rxDelaySensJumpDeps <- function(m, tauRes, stateJ) {
  tryCatch(
    {
      .exprs <- c(
        list(tauRes),
        lapply(paste0(c("rx_f_", "rx_lag_"), stateJ, "_"), get0, envir = m, inherits = FALSE)
      )
      .deps <- unlist(lapply(.exprs, function(.e) {
        if (!inherits(.e, "Basic")) {
          return(character(0))
        }
        .ret <- vapply(symengine::free_symbols(.e), as.character, character(1))
        # reserved names (E, e, I, ...) come back masked
        .ret <- sub("^rx_SymPy_Res_", "", .ret)
        .txt <- rxode2::rxFromSE(.e)
        # first(x) and last(x) are constant within a subject
        .txtNoFl <- gsub("\\b(first|last)(\\((?:[^()]++|(?2))*\\))", "", .txt, perl = TRUE)
        .ret <- .ret[vapply(
          .ret,
          function(.v) grepl(paste0("\\b", gsub(".", "\\.", .v, fixed = TRUE), "\\b"), .txtNoFl),
          logical(1)
        )]
        # tad0(), tlast(), podo(), dosenum() ... read the dose history (time)
        if (grepl(paste0("\\b(", paste(.rxToSEDualVarFunction, collapse = "|"), ")\\("), .txt)) {
          .ret <- c(.ret, "t")
        }
        .ret
      }))
      unique(.deps)
    },
    error = function(e) character(0)
  )
}

# Bolus rows, read as the jump mirroring reads them: columns in any case, a
# missing evid from amt (and mdv), evid 1 or 4 (or evid 0 with an amt, no dv and mdv not
# 1), and no rate or dur (an infusion leaves the state continuous).
.rxDelaySensJumpBolus <- function(ev) {
  .col <- function(x) {
    .i <- c(match(x, names(ev)), match(x, tolower(names(ev))))
    .i <- .i[!is.na(.i)]
    if (length(.i)) ev[[.i[1L]]] else NULL
  }
  .num <- function(x, def) {
    .v <- .col(x)
    if (is.null(.v)) {
      return(rep(def, nrow(ev)))
    }
    suppressWarnings(as.numeric(if (is.factor(.v)) as.character(.v) else .v))
  }
  .amt <- .num("amt", NA_real_)
  .hasAmt <- !is.na(.amt) & .amt != 0
  .isDose <- if (is.null(.col("evid"))) {
    # without evid the solver reads mdv as the event id
    .hasAmt & (is.null(.col("mdv")) | .num("mdv", 1) %in% 1)
  } else {
    .evid <- .num("evid", NA_real_)
    .obsDose <- if (is.null(.col("dv"))) FALSE else is.na(.num("dv", NA_real_)) & !(.num("mdv", 0) %in% 1)
    .evid %in% c(1, 4) | (.evid %in% 0 & .hasAmt & .obsDose)
  }
  for (.c in c("rate", "dur")) {
    .v <- .num(.c, 0)
    .isDose <- .isDose & (is.na(.v) | .v == 0)
  }
  .isDose
}

# States a bolus goes into (a missing or "(default)" cmt is the first state,
# except in a linCmt() model, whose compartments are numbered apart from the
# ODE states); only a bolus into the delayed state makes the jump.
.rxDelaySensJumpDosed <- function(ev, st) {
  .isDose <- .rxDelaySensJumpBolus(ev)
  .i <- c(match("cmt", names(ev)), match("cmt", tolower(names(ev))))
  .i <- .i[!is.na(.i)]
  .cmt <- if (length(.i)) ev[[.i[1L]]] else rep(NA, nrow(ev))
  .cmt <- .cmt[.isDose]
  .num1 <- if (is.factor(.cmt)) rep(NA_integer_, length(.cmt)) else suppressWarnings(as.integer(.cmt))
  .ret <- ifelse(
    is.na(.cmt) | as.character(.cmt) == "(default)",
    if (isTRUE(attr(st, "linCmt"))) NA_character_ else st[1L],
    ifelse(
      !is.na(.num1) & !isTRUE(attr(st, "linCmt")) & .num1 >= 1L & .num1 <= length(st),
      st[pmax(1L, pmin(length(st), .num1))],
      as.character(.cmt)
    )
  )
  unique(.ret[!is.na(.ret)])
}

# The event columns the delay() jump reads and writes, named in lowercase
# (rxode2 reads them in any case, so the solve is unchanged).
.rxDelaySensJumpLowerCols <- function(ev) {
  for (.c in c("id", "time", "evid", "amt", "cmt")) {
    if (is.null(ev[[.c]])) {
      .w <- which(tolower(names(ev)) == .c)
      if (length(.w)) {
        names(ev)[.w[1L]] <- .c
      }
    }
  }
  ev
}

# The state a dose record's cmt names (a number, a name, or missing or
# "(default)" for the first state).
.rxDelaySensJumpCmtName <- function(c, st) {
  if (is.factor(c)) {
    c <- as.character(c)
  }
  .lin <- isTRUE(attr(st, "linCmt"))
  if (length(c) == 0L || is.na(c) || identical(c, "(default)")) {
    return(if (.lin) NA_character_ else st[1L])
  }
  .i <- suppressWarnings(as.integer(c))
  if (!.lin && !is.na(.i) && .i >= 1L && .i <= length(st)) st[.i] else as.character(c)
}

# Names each time, state or time-varying covariate a jump input depends on
# (empty when the jump is supported).
.rxDelaySensJumpUnsupported <- function(jumpMap, st, events, dosedOnly = TRUE) {
  if (is.null(events)) {
    return(character(0))
  }
  # all = TRUE keeps the covariates an event table imported
  .ev <- if (inherits(events, "rxEt")) as.data.frame(events, all = TRUE) else as.data.frame(events)
  .dosed <- .rxDelaySensJumpDosed(.ev, st)
  # the second-order jump also follows doses into coupled states and the start
  # of the delay history, so it is checked whatever is dosed
  if (dosedOnly) {
    jumpMap <- Filter(function(.jm) .jm$stateJ %in% .dosed, jumpMap)
  }
  .deps <- unique(unlist(lapply(jumpMap, `[[`, "deps")))
  if (length(.deps) == 0L) {
    return(character(0))
  }
  .ret <- character(0)
  if (any(.deps %in% c("t", "time"))) {
    .ret <- "time"
  }
  .st <- intersect(.deps, st[!grepl("^rx__sens_", st)])
  if (length(.st)) {
    .ret <- c(.ret, paste0("state '", .st, "'"))
  }
  .lc <- tolower(names(.ev))
  .id <- if ("id" %in% .lc) .ev[[which(.lc == "id")[1L]]] else rep(1L, nrow(.ev))
  for (.d in setdiff(.deps, c("t", "time", st))) {
    .col <- which(names(.ev) == .d)
    if (length(.col) == 0L) {
      .col <- which(.lc == tolower(.d))
    }
    if (length(.col) == 0L) {
      next
    }
    .v <- .ev[[.col[1L]]]
    .varies <- any(tapply(.v, .id, function(.x) {
      .x <- .x[!is.na(.x)]
      length(unique(.x)) > 1L
    }))
    if (isTRUE(.varies)) {
      .ret <- c(.ret, paste0("time-varying covariate '", .d, "'"))
    }
  }
  .ret
}

# The breaking-point jump assumes the delay duration, f() and alag() are
# constant between the dose and the jump; warn when they are not.
.rxDelaySensJumpWarn <- function(map, events, secondOrder = FALSE) {
  .why <- tryCatch(
    .rxDelaySensJumpUnsupported(map$jumpMap, map$st, events, dosedOnly = !secondOrder),
    error = function(e) character(0)
  )
  if (length(.why) == 0L) {
    return(invisible(FALSE))
  }
  warning(warningCondition(
    paste0(
      "the forward-sensitivity jump at a parameter-dependent delay() breaking point ",
      "assumes the delay duration, f() and alag() of the delayed state depend only on ",
      "parameters; here they depend on ",
      paste(.why, collapse = ", "),
      ", so sensitivities past the breaking point may be wrong"
    ),
    class = "rxDelaySensJumpWarning"
  ))
  invisible(TRUE)
}

#' @rdname dot-rxDelaySensJumpMap
#' @export
#' @keywords internal
.rxDelaySensJumpEvents <- function(jumpMap, st, events) {
  if (is.null(jumpMap) || length(jumpMap) == 0L || isTRUE(attr(st, "doseHistory"))) {
    return(events)
  }
  # mirror each state-j bolus onto its sensitivity compartment(s); no symengine.
  # An infusion leaves y_j continuous, so it moves no jump.  all = TRUE keeps
  # the covariates an event table imported.
  .ev <- if (inherits(events, "rxEt")) as.data.frame(events, all = TRUE) else as.data.frame(events)
  .nm <- function(x) {
    if (x %in% names(.ev)) {
      return(x)
    }
    .i <- match(x, tolower(names(.ev)))
    if (is.na(.i)) NULL else names(.ev)[.i]
  }
  .num <- function(x, def) {
    .c <- .nm(x)
    if (is.null(.c)) {
      return(rep(def, nrow(.ev)))
    }
    .v <- .ev[[.c]]
    suppressWarnings(as.numeric(if (is.factor(.v)) as.character(.v) else .v))
  }
  .amt <- .num("amt", NA_real_)
  .hasAmt <- !is.na(.amt) & .amt != 0
  .evid <- .num("evid", NA_real_)
  # no evid column: a nonzero amt is a dose; evid 0 with a nonzero amt, a dv
  # column holding NA and mdv not 1 is read as a dose too
  .isDose <- if (is.null(.nm("evid"))) {
    # the solver reads mdv as the event id then: an amt on an mdv 0 row is no dose
    .hasAmt & (is.null(.nm("mdv")) | .num("mdv", 1) %in% 1)
  } else {
    .obsDose <- if (is.null(.nm("dv"))) FALSE else is.na(.num("dv", NA_real_)) & !(.num("mdv", 0) %in% 1)
    .evid %in% c(1, 4) | (.evid %in% 0 & .hasAmt & .obsDose)
  }
  for (.col in c("rate", "dur")) {
    .v <- .num(.col, 0)
    .isDose <- .isDose & (is.na(.v) | .v == 0)
  }
  .cmtCol <- .nm("cmt")
  .lin <- isTRUE(attr(st, "linCmt"))
  if (is.null(.cmtCol)) {
    if (.lin || any(c("state", "var", "ytype") %in% tolower(names(.ev)))) {
      return(events) # compartment aliases are left to the event translator
    }
    # a dose without a cmt goes to the first state
    .cmtCol <- "cmt"
    .ev$cmt <- st[1L]
  }
  # a number is a state index, "(default)" (an et() dose without a cmt) the
  # first state, anything else a name
  .cmtV <- .ev[[.cmtCol]]
  if (.lin && is.numeric(.cmtV)) {
    return(events)
  }
  .cmtN <- if (is.numeric(.cmtV)) {
    ifelse(
      !is.na(.cmtV) & .cmtV >= 1 & .cmtV <= length(st),
      st[pmax(1L, pmin(length(st), as.integer(.cmtV)))],
      NA_character_
    )
  } else {
    as.character(.cmtV)
  }
  .cmtN[.cmtN %in% "(default)"] <- if (.lin) NA_character_ else st[1L]
  .add <- .ev[0, , drop = FALSE]
  for (.jm in jumpMap) {
    for (.r in which(.isDose)) {
      if (!identical(.cmtN[.r], .jm$stateJ)) {
        next
      }
      .row <- .ev[.r, , drop = FALSE]
      .row[[.cmtCol]] <- .jm$sensCmt
      # a plain bolus: a mirrored reset (evid 4) or steady state (ss) record
      # would reset or re-solve the real compartments again
      # (with no evid column the nonzero amt makes it a dose)
      if (!is.null(.nm("evid"))) {
        .row[[.nm("evid")]] <- 1L
      }
      if (!is.null(.nm("ss"))) {
        .row[[.nm("ss")]] <- 0L
      }
      .add <- rbind(.add, .row)
    }
  }
  if (nrow(.add) == 0L) {
    return(events)
  }
  if (is.numeric(.cmtV)) {
    # the mirrored rows name their compartment, so name every row's compartment
    # (a numeric cmt the model's states cannot name is left to the translator)
    if (any(!is.na(.cmtV) & is.na(.cmtN))) {
      return(events)
    }
    .ev[[.cmtCol]] <- .cmtN
  }
  rbind(.ev, .add)
}

#' @rdname dot-rxDelaySensJumpMap
#' @export
#' @keywords internal
.rxDelaySensJump <- function(model, calcSens, events) {
  .map <- .rxDelaySensJumpMap(model, calcSens)
  if (is.null(.map)) {
    return(NULL)
  }
  list(alagf = .map$alagf, events = .rxDelaySensJumpEvents(.map$jumpMap, .map$st, events))
}

#' Second-order breaking-point jump: inject the modeled boluses
#'
#' The 2nd-order jump `[S_i^{ab}](xi) = JD_ij * [ydot_j](t_break) * dTa * dTb`
#' at `xi = t_break + T` is delivered as a modeled bolus:
#' `.rxDelaySensAugment2()` emits the common `F = JD * dTa * dTb` and
#' `alag = T`; the magnitude factor is the injected dose amount (`f_j(IC)` at
#' `t0` for the initial history; each user dose on a coupled state `k` mirrored
#' with amount `A * df_j/dy_k`).  `.rxDelaySensJump2Cmts()` finds the 2nd-order
#' jump compartments; `.rxDelaySensJump2Map()` derives each compartment's
#' delayed state, history amount, and couplings.
#'
#' @param norm normalized model text (`rxNorm()` output).
#' @param model anything `rxNorm()`/`rxGetModel()` accept.
#' @param map the map from `.rxDelaySensJump2Map()`.
#' @param events event table (anything `as.data.frame()` accepts).
#' @return `.rxDelaySensJump2Cmts()`: compartment names.  `.rxDelaySensJump2Map()`:
#'   `NULL` or a list with `st` and `entries`.  `.rxDelaySensJump2Events()`:
#'   `events` with the jump boluses added.
#' @author Matthew L. Fidler
#' @noRd
.rxDelaySensJump2Cmts <- function(norm) {
  .lines <- strsplit(norm, "\n", fixed = TRUE)[[1L]]
  .hit <- regmatches(.lines, regexpr("alag\\(rx__sens_[^)]+__\\)", .lines))
  if (length(.hit) == 0L) {
    return(character(0))
  }
  .cmt <- sub("^alag\\((rx__sens_[^)]+__)\\)$", "\\1", .hit)
  ## keep only 2nd-order compartments (exactly two _BY_ groups)
  .cmt <- .cmt[lengths(gregexpr("_BY_", .cmt, fixed = TRUE)) == 2L]
  unique(.cmt)
}

## text -> numeric (via symengine simplification, so e.g. "-ke*0+0" -> 0)
.rxToNum <- function(txt) {
  if (is.null(txt)) {
    return(NA_real_)
  }
  .v <- suppressWarnings(as.numeric(txt))
  if (!is.na(.v)) {
    return(.v)
  }
  .s <- tryCatch(as.character(.rxSEparse(txt)), error = function(e) NA_character_)
  suppressWarnings(as.numeric(.s))
}

## f_j(IC): the delayed state's RHS with states/delays replaced by their initial
## conditions; numeric for constant history, NA when parameter-dependent.
.rxDelayFjICval <- function(m, j) {
  .f <- get0(paste0("rx__d_dt_", j, "__"), envir = m, inherits = FALSE)
  if (is.null(.f)) {
    return(NA_real_)
  }
  .st <- rxode2::rxStateOde(m)
  .icOf <- function(s) {
    .v <- get0(paste0("rx_", s, "_ini_0__"), envir = m, inherits = FALSE)
    if (is.null(.v)) "0" else rxode2::rxFromSE(.v)
  }
  .subIC <- function(x) {
    if (is.call(x)) {
      if (identical(x[[1L]], quote(delay)) && length(x) == 3L) {
        return(str2lang(.icOf(deparse1(x[[2L]]))))
      }
      for (.i in seq_along(x)) {
        x[[.i]] <- .subIC(x[[.i]])
      }
      return(x)
    }
    if (is.name(x) && as.character(x) %in% .st) {
      return(str2lang(.icOf(as.character(x))))
    }
    x
  }
  .rxToNum(deparse1(.subIC(parse(text = rxode2::rxFromSE(.f))[[1L]])))
}

.rxDelaySensJump2Map <- function(model) {
  .norm <- rxNorm(model)
  .cmts <- .rxDelaySensJump2Cmts(.norm)
  if (length(.cmts) == 0L) {
    return(NULL)
  }
  # numeric defaults (`tau <- 1.5`) stay symbolic so their derivatives survive
  .m <- rxode2::rxS(rxode2::rxGetModel(model), FALSE, promoteLinSens = FALSE)
  .st <- rxode2::rxStateOde(.m)
  .fjTxt <- function(s) {
    .f <- get0(paste0("rx__d_dt_", s, "__"), envir = .m, inherits = FALSE)
    if (is.null(.f)) NULL else rxode2::rxFromSE(.f)
  }
  .fjIC <- function(j) .rxDelayFjICval(.m, j)
  ## couplings df_j/dy_k (delay differentiates to 0 -> instantaneous coupling)
  .coupl <- function(j) {
    .f <- get0(paste0("rx__d_dt_", j, "__"), envir = .m, inherits = FALSE)
    if (is.null(.f)) {
      return(list())
    }
    .out <- list()
    for (.k in .st) {
      .d <- tryCatch(symengine::D(.f, .rxSEres(.k)), error = function(e) NULL)
      if (is.null(.d)) {
        next
      }
      .t <- rxode2::rxFromSE(.d)
      if (!identical(.t, "0")) .out[[.k]] <- .t
    }
    .out
  }
  .entries <- list()
  for (.cmt in .cmts) {
    .mm <- regmatches(.cmt, regexec("^rx__sens_(.+?)_BY_(.+?)_BY_(.+)__$", .cmt))[[1L]]
    if (length(.mm) != 4L) {
      next
    }
    .fi <- .fjTxt(.mm[2L])
    if (is.null(.fi)) {
      next
    }
    .dd <- NULL
    .walk <- function(x) {
      if (is.call(x)) {
        if (identical(x[[1L]], quote(delay)) && length(x) == 3L) {
          .dd <<- x
        }
        for (.i in seq_along(x)) {
          .walk(x[[.i]])
        }
      }
    }
    .walk(parse(text = .fi)[[1L]])
    if (is.null(.dd)) {
      next
    }
    .j <- deparse1(.dd[[2L]])
    .entries[[.cmt]] <- list(cmt = .cmt, stateJ = .j, histAmt = .fjIC(.j), couplings = .coupl(.j))
  }
  if (length(.entries) == 0L) {
    return(NULL)
  }
  # couplings stay symbolic; their defaults are resolved per dose at solve time
  .ini <- rxode2::rxModelVars(model)$ini
  # as the first-order jump: linCmt() compartments are numbered apart from the
  # ODE states, and a model reading the dose history gets no mirrored doses
  .lin <- tryCatch(rxode2::rxModelVars(model)$flags[["linCmtFlg"]] != 0L, error = function(e) FALSE)
  attr(.st, "linCmt") <- isTRUE(.lin)
  attr(.st, "doseHistory") <- grepl(
    "\\b(tad|tafd|tlast|tfirst|dosenum|podo|dose)0?\\(\\s*\\)",
    paste(.norm, collapse = "\n"),
    perl = TRUE
  )
  list(st = .st, entries = .entries, ini = .ini[!is.na(.ini)])
}

## Values for a coupling: model defaults < `params` < the dose row's data columns.
.rxDelaySensJump2Vals <- function(map, params, doseRow, id, iSub, nSub) {
  .v <- as.list(map$ini)
  if (is.numeric(params) && is.null(dim(params)) && !is.null(names(params))) {
    .v[names(params)] <- as.list(params)
  } else if (is.data.frame(params) || is.matrix(params)) {
    .p <- as.data.frame(params)
    .pid <- intersect(c("id", "ID"), names(.p))
    .r <- if (length(.pid) && !is.null(id)) {
      match(as.character(id), as.character(.p[[.pid[1L]]]))
    } else if (nrow(.p) == 1L) {
      1L
    } else if (nrow(.p) == nSub) {
      iSub
    } else {
      NA_integer_
    }
    if (!is.na(.r)) {
      .num <- vapply(.p, is.numeric, logical(1))
      .v[names(.p)[.num]] <- as.list(unlist(.p[.r, .num, drop = FALSE]))
    }
  }
  .num <- vapply(doseRow, is.numeric, logical(1))
  .v[names(doseRow)[.num]] <- as.list(unlist(doseRow[1L, .num, drop = FALSE]))
  .v
}

.rxDelaySensJump2Events <- function(map, events, params = NULL) {
  if (is.null(map) || length(map$entries) == 0L || isTRUE(attr(map$st, "doseHistory"))) {
    return(events)
  }
  # all = TRUE keeps the covariates an event table imported
  .ev <- .rxDelaySensJumpLowerCols(
    if (inherits(events, "rxEt")) as.data.frame(events, all = TRUE) else as.data.frame(events)
  )
  if (nrow(.ev) == 0L) {
    return(events)
  }
  # the solver's other names for the amount and the compartment are left to the
  # event translator, as the first-order jump does
  .lc <- tolower(names(.ev))
  if (
    (is.null(.ev$amt) && any(c("value", "dose") %in% .lc)) ||
      (is.null(.ev$cmt) && any(c("state", "var", "ytype") %in% .lc))
  ) {
    return(events)
  }
  if (is.null(.ev$amt)) {
    .ev$amt <- NA_real_
  }
  if (is.null(.ev$cmt)) {
    .ev$cmt <- NA_character_
  }
  .cmtNum <- is.numeric(.ev$cmt)
  if (is.factor(.ev$cmt)) {
    .ev$cmt <- as.character(.ev$cmt)
  }
  .idCol <- intersect(c("id", "ID"), names(.ev))
  .idCol <- if (length(.idCol)) .idCol[1L] else NULL
  .st <- map$st
  .cmtName <- function(c) .rxDelaySensJumpCmtName(c, .st)
  .mkRow <- function(.template, .t, .amt, .cmt, series = FALSE) {
    .row <- .template[1L, , drop = FALSE]
    .set <- function(col, val) {
      for (.w in which(tolower(names(.row)) == col)) {
        .row[[.w]] <<- val
      }
    }
    .row$time <- .t
    .row$amt <- .amt
    .row$cmt <- .cmt
    # a bolus: evid 1, or (without evid, where mdv is the event id) mdv 1
    .set("evid", 1L)
    .set("mdv", 1L)
    .set("ss", 0L)
    # a mirrored dose keeps its addl series, each repeat starting its own jump
    if (!series) {
      .set("ii", 0)
      .set("addl", 0L)
    }
    .set("rate", 0)
    .set("dur", 0)
    .set("dv", NA_real_)
    .row
  }
  .grps <- if (is.null(.idCol)) list(.ev) else split(.ev, .ev[[.idCol]])
  .add <- .ev[0, , drop = FALSE]
  for (.iSub in seq_along(.grps)) {
    .sub <- .grps[[.iSub]]
    .id <- if (is.null(.idCol)) NULL else .sub[[.idCol]][1L]
    .t0 <- min(.sub$time, na.rm = TRUE)
    # boluses only: an infusion leaves the coupled state continuous
    .dose <- .sub[.rxDelaySensJumpBolus(.sub), , drop = FALSE]
    for (.e in map$entries) {
      ## initial-history breaking point: bolus of amount f_j(IC) at t0
      .ha <- .e$histAmt
      if (is.numeric(.ha) && !is.na(.ha) && .ha != 0) {
        .add <- rbind(.add, .mkRow(.sub, .t0, .ha, .e$cmt))
      }
      ## dose-induced breaking points: mirror each user dose on a coupled state k
      if (nrow(.dose)) {
        for (.r in seq_len(nrow(.dose))) {
          .k <- .cmtName(.dose$cmt[.r])
          .cp <- .e$couplings[[.k]]
          if (is.null(.cp)) {
            next
          }
          .cpn <- .rxToNum(.cp)
          if (is.na(.cpn)) {
            .vals <- .rxDelaySensJump2Vals(map, params, .dose[.r, , drop = FALSE], .id, .iSub, length(.grps))
            .cpn <- tryCatch(
              as.numeric(eval(str2lang(.cp), .vals, baseenv())),
              error = function(e) NA_real_
            )
          }
          if (length(.cpn) != 1L || !is.finite(.cpn) || .cpn == 0) {
            next
          } # unresolved/state or zero coupling: skip (gradient stays exact)
          .A <- .dose$amt[.r]
          if (is.na(.A) || .A == 0) {
            next
          }
          .add <- rbind(.add, .mkRow(.dose[.r, , drop = FALSE], .dose$time[.r], .A * .cpn, .e$cmt, series = TRUE))
        }
      }
    }
  }
  if (nrow(.add) == 0L) {
    return(events)
  }
  if (.cmtNum) {
    # the mirrored rows name their compartment, so name every row's compartment
    # (a number the model's states cannot name is left as it was)
    .num <- .ev$cmt
    .nm <- vapply(as.list(.num), function(.c) if (is.na(.c)) NA_character_ else .cmtName(.c), character(1))
    if (isTRUE(attr(.st, "linCmt")) || any(!is.na(.num) & !(.nm %in% .st))) {
      return(events)
    }
    .ev$cmt <- .nm
  }
  rbind(.ev, .add)
}

# The jump map depends only on the model, so optimizer inner loops compute the
# symengine analysis once; the wrapper list distinguishes a cached NULL from a miss.
.rxDelaySensJumpCache <- new.env(parent = emptyenv())

#' @rdname dot-rxDelaySensJumpMap
#' @param keyTxt normalized model text used as the cache key (pass `rxNorm(model)`
#'   if already computed, else it is derived).
#' @export
#' @keywords internal
.rxDelaySensJumpMapCached <- function(model, calcSens, keyTxt = NULL) {
  if (is.null(keyTxt)) {
    keyTxt <- rxode2::rxNorm(model)
  }
  # hashed: an environment's names are limited to 10000 bytes
  .key <- digest::digest(paste0(keyTxt, "\n##cs##", paste(calcSens, collapse = ",")))
  .hit <- get0(.key, envir = .rxDelaySensJumpCache, inherits = FALSE)
  if (!is.null(.hit)) {
    return(.hit$map)
  }
  .map <- .rxDelaySensJumpMap(model, calcSens)
  assign(.key, list(map = .map), envir = .rxDelaySensJumpCache)
  .map
}

#' Validate that delay durations are constant for second-order sensitivities
#'
#' Parameter-dependent delays move the DDE breaking points with the parameter,
#' putting jump discontinuities in the second- and higher-order sensitivities;
#' unsupported cases are rejected (first-order sensitivities stay continuous
#' and are supported).
#'
#' @param model symengine environment from the model loader.
#' @param params character vector of sensitivity parameters.
#' @return invisibly `TRUE`; stops with an informative error otherwise.
#' @noRd
.rxDelayValidateHigherOrderSE <- function(model, params, thirdOrder = TRUE) {
  for (.si in rxStateOde(model)) {
    .f <- get0(paste0("rx__d_dt_", .si, "__"), envir = model, inherits = FALSE)
    if (is.null(.f)) {
      next
    }
    .e <- parse(text = rxFromSE(.f))
    ## collect the parameter-dependent delay terms in this state's RHS
    .pdep <- list()
    .walk <- function(x) {
      if (is.call(x)) {
        if (identical(x[[1L]], quote(delay)) && length(x) == 3L) {
          .bad <- intersect(.rxResolveRootVarsSE(deparse1(x[[3L]]), model), params)
          if (length(.bad) > 0L) {
            .pdep[[length(.pdep) + 1L]] <<- list(state = deparse1(x[[2L]]), tau = deparse1(x[[3L]]), bad = .bad)
          }
        }
        for (.i in seq_along(x)) {
          .walk(x[[.i]])
        }
      }
    }
    for (.i in seq_along(.e)) {
      .walk(.e[[.i]])
    }
    if (length(.pdep) == 0L) {
      next
    }
    ## 3rd order: param-dependent delays unsupported.  2nd order: a single
    ## param-dependent delay per state is handled; multiple are rejected.
    if (thirdOrder || length(.pdep) > 1L) {
      .d <- .pdep[[1L]]
      .ord <- if (thirdOrder) "third-order" else "second-order"
      .why <- if (!thirdOrder && length(.pdep) > 1L) {
        paste0(
          "multiple parameter-dependent delays on state '",
          .si,
          "' are not yet supported for ",
          .ord,
          " sensitivities"
        )
      } else {
        paste0(
          "parameter-dependent delay 'delay(",
          .d$state,
          ", ",
          .d$tau,
          ")' is not yet supported for analytic ",
          .ord,
          " sensitivities"
        )
      }
      stop(
        .why,
        ": the delay duration depends on ",
        paste(unique(unlist(lapply(.pdep, `[[`, "bad"))), collapse = ", "),
        ", which moves the DDE breaking points and introduces jump ",
        "discontinuities in the ",
        .ord,
        " sensitivities.  The first-order ",
        "sensitivities (the gradient) are exact, so fit these models with a ",
        "numeric or Gauss-Newton Hessian (the default in nlmixr2 FOCEi).",
        call. = FALSE
      )
    }
    ## 2nd order: the initial-history jump amount f_j(IC) is injected as a
    ## numeric dose amount, so it must be constant.
    if (!thirdOrder && is.na(.rxDelayFjICval(model, .pdep[[1L]]$state))) {
      stop(
        "parameter-dependent delay 'delay(",
        .pdep[[1L]]$state,
        ", ",
        .pdep[[1L]]$tau,
        ")' is not yet supported for analytic second-order ",
        "sensitivities: the delayed state's initial rate depends on ",
        "parameters (a non-constant breaking-point jump).  The first-order ",
        "sensitivities (the gradient) are exact, so fit these models with a ",
        "numeric or Gauss-Newton Hessian (the default in nlmixr2 FOCEi).",
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

#' Add the pre-history of the second- and third-order sensitivities
#'
#' `past(rx__sens_<s>_BY_<p>_BY_<q>__, tau) = d^2 expr/dp dq`, and likewise with
#' three parameters, appended to `..pastLines`.
#'
#' @param model symengine environment from the model loader.
#' @param sensVec the second- or third-order `..sens` vector.
#' @param states ODE states of the model.
#' @return nothing, called for its side effect on `model`.
#' @noRd
.rxDelayPastSens <- function(model, sensVec, states) {
  .cmts <- sub("^d/dt\\((rx__sens_.+?__)\\)=.*$", "\\1", sub("\n.*$", "", sensVec), perl = TRUE)
  .lines <- character(0)
  for (.si in states) {
    .pe <- .rxPastFromEnv(model, .si)
    if (is.null(.pe) || is.null(.pe$rhsB)) {
      next
    }
    .pre <- paste0("rx__sens_", .si, "_BY_")
    for (.cmt in unique(.cmts[startsWith(.cmts, .pre)])) {
      .d <- .pe$rhsB
      for (.p in strsplit(sub("__$", "", substring(.cmt, nchar(.pre) + 1L)), "_BY_", fixed = TRUE)[[1L]]) {
        .d <- tryCatch(symengine::D(.d, .rxSEres(.p)), error = function(e) NULL)
        if (is.null(.d)) {
          break
        }
      }
      if (is.null(.d)) {
        next
      }
      .txt <- rxFromSE(.d)
      if (!identical(.txt, "0")) {
        .lines <- c(.lines, sprintf("past(%s,%s)=%s", .cmt, .pe$tau, .txt))
      }
    }
  }
  if (length(.lines) > 0L) {
    .prev <- base::mget("..pastLines", envir = model, ifnotfound = list(NULL))[[1L]]
    assign("..pastLines", unique(c(.prev, .lines)), envir = model)
  }
  invisible()
}

#' Augment second-order forward-sensitivity equations with the delayed terms
#'
#' Second-order analogue of `.rxDelaySensAugment()`: treating each
#' `delay(y_j, T)` as a surrogate `g`, splices in the missing terms built from
#' `JD = df/dg`, `H_gy = d^2 f/dg dy`, `H_gg = d^2 f/dg dg'`, and
#' `H_gp = d^2 f/dg dp`, with the delayed sensitivities generalized to
#' surrogate sensitivities `SG` (`rxDelayD`/`rxDelayD2` corrections weighted by
#' `dT/dp`; all corrections vanish for a constant delay).  Unsupported
#' parameter-dependent cases are rejected upstream
#' (`.rxDelayValidateHigherOrderSE()`).
#'
#' @param model symengine environment from the model loader.
#' @param sensVec the second-order `..sens` vector (`rxExpandSens2_` output).
#' @param params character vector of sensitivity parameters.
#' @return `sensVec` with the delayed terms spliced into each matching equation.
#' @author Matthew L. Fidler
#' @noRd
.rxDelaySensAugment2 <- function(model, sensVec, params) {
  if (length(sensVec) == 0L) {
    return(sensVec)
  }
  .states <- rxStateOde(model)
  .rxDelayPastSens(model, sensVec, .states)
  .delayJac <- lapply(.states, function(.si) {
    .f <- get0(paste0("rx__d_dt_", .si, "__"), envir = model, inherits = FALSE)
    if (is.null(.f)) {
      return(NULL)
    }
    ## Find delay() terms as Basic function symbols directly on .f -- re-eval'ing
    ## the rxFromSE text in envir=model fails (ETA[n]/THETA[n] are not bound there).
    .fns <- tryCatch(symengine::function_symbols(.f), error = function(e) NULL)
    .terms <- list()
    if (!is.null(.fns)) {
      for (.k in seq_along(.fns)) {
        .fn <- .fns[[.k]]
        .fnTxt <- rxFromSE(.fn)
        if (!grepl("^delay\\(", .fnTxt)) {
          next
        }
        .call <- parse(text = .fnTxt)[[1L]]
        .terms[[length(.terms) + 1L]] <- list(
          fn = .fn,
          stateJ = deparse1(.call[[2L]]),
          tau = deparse1(.call[[3L]]),
          gName = paste0("rx__gdly", length(.terms) + 1L, "TMP__")
        )
      }
    }
    if (length(.terms) == 0L) {
      return(NULL)
    }
    ## Substitute every delay() Basic with its own surrogate symbol, all into
    ## the SAME .fsub so cross derivatives between two delay() terms (hgg) see
    ## both surrogates.
    .fsub <- .f
    for (.t in .terms) {
      .fsub <- symengine::subs(.fsub, .t$fn, symengine::S(.t$gName))
    }
    .restore <- function(txt) {
      for (.t in .terms) {
        txt <- gsub(.t$gName, paste0("delay(", .t$stateJ, ",", .t$tau, ")"), txt, fixed = TRUE)
      }
      txt
    }
    .nz <- function(e) {
      .txt <- rxFromSE(e)
      if (identical(.txt, "0")) NULL else .restore(.txt)
    }
    .out <- lapply(.terms, function(.t) {
      .g <- symengine::S(.t$gName)
      .jdE <- symengine::D(.fsub, .g) # JD = df/dg
      .hgy <- list()
      for (.mState in .states) {
        # H_gy = d^2 f/dg dy
        .ym <- .rxSEres(.mState)
        .v <- .nz(symengine::D(.jdE, .ym))
        if (!is.null(.v)) .hgy[[.mState]] <- .v
      }
      .hgg <- lapply(.terms, function(.tp) {
        # H_gg = d^2 f/dg dg'
        .gp <- symengine::S(.tp$gName)
        .nz(symengine::D(.jdE, .gp))
      })
      .hgp <- list()
      for (.pp in params) {
        # H_gp = d^2 f/dg dp
        .v <- .nz(symengine::D(.jdE, .rxSEres(.pp)))
        if (!is.null(.v)) .hgp[[.pp]] <- .v
      }
      ## param-dependent delay: d tau/dp and d^2 tau/dp dq weight the
      ## rxDelayD/rxDelayD2 corrections below ("0" for a constant delay)
      .dtau <- stats::setNames(rep("0", length(params)), params)
      .d2tau <- list()
      .tauRes <- .rxSeEvalTxt(model, .t$tau)
      if (!is.null(.tauRes) && inherits(.tauRes, "Basic")) {
        .dE <- list()
        for (.pp in params) {
          .psym <- .rxSEres(.pp)
          .dpp <- tryCatch(symengine::D(.tauRes, .psym), error = function(e) NULL)
          if (!is.null(.dpp)) {
            .dtau[.pp] <- rxFromSE(.dpp)
            .dE[[.pp]] <- .dpp
          }
        }
        for (.p1 in params) {
          if (is.null(.dE[[.p1]]) || identical(.dtau[[.p1]], "0")) {
            next
          }
          for (.p2 in params) {
            .d2 <- tryCatch(symengine::D(.dE[[.p1]], .rxSEres(.p2)), error = function(e) NULL)
            if (!is.null(.d2)) {
              .txt <- rxFromSE(.d2)
              if (!identical(.txt, "0")) .d2tau[[paste0(.p1, "|", .p2)]] <- .txt
            }
          }
        }
      }
      list(
        stateJ = .t$stateJ,
        tau = .t$tau,
        jd = .restore(rxFromSE(.jdE)),
        hgy = .hgy,
        hgg = .hgg,
        hgp = .hgp,
        dtau = .dtau,
        d2tau = .d2tau
      )
    })
    .out
  })
  names(.delayJac) <- .states
  if (all(vapply(.delayJac, is.null, logical(1L)))) {
    assign("..sens2DelayAlagF", NULL, envir = model)
    assign("..sens2JumpCmts", NULL, envir = model)
    return(sensVec)
  }
  ## 2nd-order breaking-point jump (param-dependent delay only): S_i^{ab} jumps
  ## at xi1 = t0 + T by (df_i/d delay(y_j,T)) * f_j(t0) * dT/da * dT/db, which
  ## the smooth rxDelayD/rxDelayD2 terms miss; reproduce it with a modeled bolus
  ## on the 2nd-order sens compartment (unit dose at t0 from rxSolve, alag=T,
  ## F=jump magnitude).  Constant delay: dT/dp=0, no jump emitted.
  .alagf2 <- character(0)
  .jump2Cmts <- character(0)
  .seen2 <- character(0)
  .nzt0 <- function(x) !is.null(x) && !identical(x, "0")
  .res <- vapply(
    sensVec,
    function(.entry) {
      .m <- regmatches(.entry, regexec("^d/dt\\(rx__sens_(.+?)_BY_(.+?)_BY_(.+)__\\)=", .entry))[[1L]]
      if (length(.m) != 4L) {
        return(.entry)
      }
      .si <- .m[2L]
      .a <- .m[3L]
      .b <- .m[4L]
      .dj <- .delayJac[[.si]]
      if (is.null(.dj)) {
        return(.entry)
      }
      .sensCmt2 <- paste0("rx__sens_", .si, "_BY_", .a, "_BY_", .b, "__")
      for (z in .dj) {
        .ta <- z$dtau[[.a]]
        .tb <- z$dtau[[.b]]
        if (!.nzt0(.ta) || !.nzt0(.tb)) {
          next
        } # constant in a or b -> no jump
        if (.sensCmt2 %in% .seen2) {
          next
        } # one delay term per 2nd-order cmt
        .seen2 <- c(.seen2, .sensCmt2)
        ## common modeled F = JD_ij * dTa * dTb; the [ydot_j](t_break) magnitude
        ## factor is carried by the injected dose amounts (.rxDelaySensJump2Events)
        .alagf2 <<- c(
          .alagf2,
          sprintf("alag(%s)=%s", .sensCmt2, z$tau),
          sprintf("f(%s)=(%s)*(%s)*(%s)", .sensCmt2, z$jd, .ta, .tb)
        )
        .jump2Cmts <<- c(.jump2Cmts, .sensCmt2)
      }
      .Sx <- function(st, ord) paste0("rx__sens_", st, "_BY_", ord, "__")
      .nzt <- function(x) !is.null(x) && !identical(x, "0")
      ## first-order surrogate sensitivity SG_k^p = delay(S_j^p, tau)
      ##   - rxDelayD(y_j, tau) * dtau/dp     (the second term only when tau(p))
      .sg1 <- function(z, p) {
        .s <- paste0("delay(", .Sx(z$stateJ, p), ",", z$tau, ")")
        .dt <- z$dtau[[p]]
        if (.nzt(.dt)) {
          .s <- paste0("(", .s, "-rxDelayD(", z$stateJ, ",", z$tau, ")*(", .dt, "))")
        }
        .s
      }
      ## second-order surrogate sensitivity SG_k^{ab} (the variational delayed
      ## second derivative; reduces to delay(S_j^{ab}, tau) for constant tau).
      .sg2 <- function(z) {
        .s <- paste0("delay(", .Sx(z$stateJ, paste0(.a, "_BY_", .b)), ",", z$tau, ")")
        .ta <- z$dtau[[.a]]
        .tb <- z$dtau[[.b]]
        .d2 <- z$d2tau[[paste0(.a, "|", .b)]]
        if (is.null(.d2)) {
          .d2 <- z$d2tau[[paste0(.b, "|", .a)]]
        }
        .corr <- character(0)
        if (.nzt(.tb)) {
          .corr <- c(.corr, paste0("-rxDelayD(", .Sx(z$stateJ, .a), ",", z$tau, ")*(", .tb, ")"))
        }
        if (.nzt(.ta)) {
          .corr <- c(.corr, paste0("-rxDelayD(", .Sx(z$stateJ, .b), ",", z$tau, ")*(", .ta, ")"))
        }
        if (.nzt(.ta) && .nzt(.tb)) {
          .corr <- c(.corr, paste0("+rxDelayD2(", z$stateJ, ",", z$tau, ")*(", .ta, ")*(", .tb, ")"))
        }
        if (.nzt(.d2)) {
          .corr <- c(.corr, paste0("-rxDelayD(", z$stateJ, ",", z$tau, ")*(", .d2, ")"))
        }
        if (length(.corr) > 0L) {
          .s <- paste0("(", .s, paste(.corr, collapse = ""), ")")
        }
        .s
      }
      .parts <- character(0)
      for (.ki in seq_along(.dj)) {
        z <- .dj[[.ki]]
        .SGa <- .sg1(z, .a)
        .SGb <- .sg1(z, .b)
        ## pure second-order term: JD * SG_k^{ab}
        .parts <- c(.parts, paste0("+(", z$jd, ")*", .sg2(z)))
        ## H_gy: SG_k^a*S_m^b + S_m^a*SG_k^b
        for (.mState in names(z$hgy)) {
          .parts <- c(
            .parts,
            paste0("+(", z$hgy[[.mState]], ")*(", .SGa, "*", .Sx(.mState, .b), "+", .Sx(.mState, .a), "*", .SGb, ")")
          )
        }
        ## H_gg: SG_k^a * SG_{k'}^b
        for (.kp in seq_along(z$hgg)) {
          .h <- z$hgg[[.kp]]
          if (is.null(.h)) {
            next
          }
          .parts <- c(.parts, paste0("+(", .h, ")*", .SGa, "*", .sg1(.dj[[.kp]], .b)))
        }
        ## H_gp: H_gp[b]*SG_k^a + H_gp[a]*SG_k^b
        if (!is.null(z$hgp[[.b]])) {
          .parts <- c(.parts, paste0("+(", z$hgp[[.b]], ")*", .SGa))
        }
        if (!is.null(z$hgp[[.a]])) .parts <- c(.parts, paste0("+(", z$hgp[[.a]], ")*", .SGb))
      }
      .add <- paste(.parts, collapse = "")
      .nl <- regexpr("\n", .entry, fixed = TRUE)
      if (.nl > 0L) {
        paste0(substr(.entry, 1L, .nl - 1L), .add, substr(.entry, .nl, nchar(.entry)))
      } else {
        paste0(.entry, .add)
      }
    },
    character(1L),
    USE.NAMES = FALSE
  )
  assign("..sens2DelayAlagF", if (length(.alagf2)) .alagf2 else NULL, envir = model)
  assign("..sens2JumpCmts", if (length(.jump2Cmts)) unique(.jump2Cmts) else NULL, envir = model)
  .res
}

#' Reject nonlinear delays for third-order sensitivities (early, env)
#'
#' `.rxDelaySensAugment3()` only covers delays that appear linearly; run the
#' same check early so a nonlinear delay errors with a clear message.
#'
#' @param model symengine environment from the model loader.
#' @return invisibly `TRUE`; stops otherwise.
#' @noRd
.rxDelayValidate3rdLinearSE <- function(model) {
  .states <- rxStateOde(model)
  for (.si in .states) {
    .f <- get0(paste0("rx__d_dt_", .si, "__"), envir = model, inherits = FALSE)
    if (is.null(.f)) {
      next
    }
    .e <- parse(text = rxFromSE(.f))[[1L]]
    .terms <- list()
    .walk <- function(x) {
      if (is.call(x)) {
        if (identical(x[[1L]], quote(delay)) && length(x) == 3L) {
          .key <- deparse1(x)
          if (!any(vapply(.terms, function(z) z$key == .key, logical(1L)))) {
            .terms[[length(.terms) + 1L]] <<- list(
              key = .key,
              stateJ = deparse1(x[[2L]]),
              tau = deparse1(x[[3L]]),
              gName = paste0("rx__gdly", length(.terms) + 1L, "TMP__")
            )
          }
        }
        for (.i in seq_along(x)) {
          .walk(x[[.i]])
        }
      }
    }
    .walk(.e)
    if (length(.terms) == 0L) {
      next
    }
    .subst <- function(x) {
      if (is.call(x)) {
        if (identical(x[[1L]], quote(delay)) && length(x) == 3L) {
          .key <- deparse1(x)
          for (.t in .terms) {
            if (identical(.t$key, .key)) return(as.name(.t$gName))
          }
        }
        for (.i in seq_along(x)) {
          x[[.i]] <- .subst(x[[.i]])
        }
      }
      x
    }
    .fsubTxt <- deparse1(.subst(.e))
    for (.t in .terms) {
      assign(.t$gName, symengine::S(.t$gName), envir = model)
    }
    .fsub <- eval(parse(text = .fsubTxt), envir = model)
    for (.t in .terms) {
      .g <- symengine::S(.t$gName)
      .jdE <- symengine::D(.fsub, .g)
      for (.zName in c(.states, vapply(.terms, function(z) z$gName, character(1L)))) {
        .zsym <- .rxSEres(.zName)
        .d <- symengine::D(.jdE, .zsym)
        if (!identical(rxFromSE(.d), "0")) {
          stop(
            "nonlinear delay 'delay(",
            .t$stateJ,
            ", ",
            .t$tau,
            ")' (the delayed value multiplies a state or another delayed ",
            "value) is not yet supported for third-order sensitivities",
            call. = FALSE
          )
        }
      }
    }
  }
  invisible(TRUE)
}

#' Augment third-order forward-sensitivity equations with the delayed terms
#'
#' Constant-delay third-order analogue of `.rxDelaySensAugment2()` for delays
#' that appear linearly: splices the missing terms built from `JD = df/dg`,
#' `H_gp = d^2 f/dg dp`, and `H_gpp = d^3 f/dg dp dq`.  Nonlinear delays are
#' rejected here; parameter-dependent delays upstream
#' (`.rxDelayValidateHigherOrderSE()`).
#'
#' @param model symengine environment from the model loader.
#' @param sensVec the third-order `..sens` vector (`rxExpandSens3_()` output).
#' @param params character vector of sensitivity parameters.
#' @return `sensVec` with the delayed terms spliced into each matching equation.
#' @author Matthew L. Fidler
#' @noRd
.rxDelaySensAugment3 <- function(model, sensVec, params) {
  if (length(sensVec) == 0L) {
    return(sensVec)
  }
  .states <- rxStateOde(model)
  .rxDelayPastSens(model, sensVec, .states)
  .delayJac <- lapply(.states, function(.si) {
    .f <- get0(paste0("rx__d_dt_", .si, "__"), envir = model, inherits = FALSE)
    if (is.null(.f)) {
      return(NULL)
    }
    .e <- parse(text = rxFromSE(.f))[[1L]]
    .terms <- list()
    .walk <- function(x) {
      if (is.call(x)) {
        if (identical(x[[1L]], quote(delay)) && length(x) == 3L) {
          .key <- deparse1(x)
          if (!any(vapply(.terms, function(z) z$key == .key, logical(1L)))) {
            .terms[[length(.terms) + 1L]] <<- list(
              key = .key,
              stateJ = deparse1(x[[2L]]),
              tau = deparse1(x[[3L]]),
              gName = paste0("rx__gdly", length(.terms) + 1L, "TMP__")
            )
          }
        }
        for (.i in seq_along(x)) {
          .walk(x[[.i]])
        }
      }
    }
    .walk(.e)
    if (length(.terms) == 0L) {
      return(NULL)
    }
    .subst <- function(x) {
      if (is.call(x)) {
        if (identical(x[[1L]], quote(delay)) && length(x) == 3L) {
          .key <- deparse1(x)
          for (.t in .terms) {
            if (identical(.t$key, .key)) return(as.name(.t$gName))
          }
        }
        for (.i in seq_along(x)) {
          x[[.i]] <- .subst(x[[.i]])
        }
      }
      x
    }
    .fsubTxt <- deparse1(.subst(.e))
    for (.t in .terms) {
      assign(.t$gName, symengine::S(.t$gName), envir = model)
    }
    .fsub <- eval(parse(text = .fsubTxt), envir = model)
    .restore <- function(txt) {
      for (.t in .terms) {
        txt <- gsub(.t$gName, paste0("delay(", .t$stateJ, ",", .t$tau, ")"), txt, fixed = TRUE)
      }
      txt
    }
    lapply(.terms, function(.t) {
      .g <- symengine::S(.t$gName)
      .jdE <- symengine::D(.fsub, .g)
      ## reject nonlinear delays; assign symengine results before rxFromSE
      ## (which captures its argument)
      for (.mState in .states) {
        .msym <- .rxSEres(.mState)
        .dm <- symengine::D(.jdE, .msym)
        if (!identical(rxFromSE(.dm), "0")) {
          stop(
            "nonlinear delay 'delay(",
            .t$stateJ,
            ", ",
            .t$tau,
            ")' (the delayed value multiplies a state) is not yet supported ",
            "for third-order sensitivities",
            call. = FALSE
          )
        }
      }
      for (.tp in .terms) {
        .gsym <- symengine::S(.tp$gName)
        .dg <- symengine::D(.jdE, .gsym)
        if (!identical(rxFromSE(.dg), "0")) {
          stop("product of delayed values is not yet supported for third-order ", "sensitivities", call. = FALSE)
        }
      }
      .hgp <- list()
      .dE <- list()
      for (.pp in params) {
        .d <- symengine::D(.jdE, .rxSEres(.pp))
        .txt <- rxFromSE(.d)
        if (!identical(.txt, "0")) {
          .hgp[[.pp]] <- .restore(.txt)
          .dE[[.pp]] <- .d
        }
      }
      .hgpp <- list()
      for (.p1 in names(.dE)) {
        for (.p2 in params) {
          .d2 <- symengine::D(.dE[[.p1]], .rxSEres(.p2))
          .txt <- rxFromSE(.d2)
          if (!identical(.txt, "0")) .hgpp[[paste0(.p1, "|", .p2)]] <- .restore(.txt)
        }
      }
      list(stateJ = .t$stateJ, tau = .t$tau, jd = .restore(rxFromSE(.jdE)), hgp = .hgp, hgpp = .hgpp)
    })
  })
  names(.delayJac) <- .states
  if (all(vapply(.delayJac, is.null, logical(1L)))) {
    return(sensVec)
  }
  vapply(
    sensVec,
    function(.entry) {
      .m <- regmatches(
        .entry,
        regexec(
          "^d/dt\\(rx__sens_(.+?)_BY_(.+?)_BY_(.+?)_BY_(.+)__\\)=",
          .entry
        )
      )[[1L]]
      if (length(.m) != 5L) {
        return(.entry)
      }
      .si <- .m[2L]
      .a <- .m[3L]
      .b <- .m[4L]
      .c <- .m[5L]
      .dj <- .delayJac[[.si]]
      if (is.null(.dj)) {
        return(.entry)
      }
      .dS <- function(st, tau, ord) paste0("delay(rx__sens_", st, "_BY_", ord, "__,", tau, ")")
      .gpp <- function(z, p, q) {
        .v <- z$hgpp[[paste0(p, "|", q)]]
        if (is.null(.v)) z$hgpp[[paste0(q, "|", p)]] else .v
      }
      .parts <- character(0)
      for (z in .dj) {
        .parts <- c(.parts, paste0("+(", z$jd, ")*", .dS(z$stateJ, z$tau, paste0(.a, "_BY_", .b, "_BY_", .c))))
        ## H_gp paired with a second-order delayed sensitivity
        for (.pr in list(c(.c, .a, .b), c(.b, .a, .c), c(.a, .b, .c))) {
          .h <- z$hgp[[.pr[1L]]]
          if (!is.null(.h)) {
            .parts <- c(.parts, paste0("+(", .h, ")*", .dS(z$stateJ, z$tau, paste0(.pr[2L], "_BY_", .pr[3L]))))
          }
        }
        ## H_gpp paired with a first-order delayed sensitivity
        for (.pr in list(c(.b, .c, .a), c(.a, .c, .b), c(.a, .b, .c))) {
          .h <- .gpp(z, .pr[1L], .pr[2L])
          if (!is.null(.h)) {
            .parts <- c(.parts, paste0("+(", .h, ")*", .dS(z$stateJ, z$tau, .pr[3L])))
          }
        }
      }
      .add <- paste(.parts, collapse = "")
      .nl <- regexpr("\n", .entry, fixed = TRUE)
      if (.nl > 0L) {
        paste0(substr(.entry, 1L, .nl - 1L), .add, substr(.entry, .nl, nchar(.entry)))
      } else {
        paste0(.entry, .add)
      }
    },
    character(1L),
    USE.NAMES = FALSE
  )
}

#' Validate that delay durations do not depend on the sensitivity parameters
#'
#' Requires `d tau / d p == 0` for every sensitivity parameter; errors naming
#' the offending term.
#'
#' @param model anything `rxNorm()` accepts.
#' @param params character vector of parameters sensitivities are taken w.r.t.
#' @param terms optional pre-computed `.rxDelayTerms()` result.
#' @return invisibly `TRUE` when valid; otherwise stops.
#' @noRd
.rxDelayValidateTau <- function(model, params, terms = NULL) {
  if (is.null(terms)) {
    terms <- .rxDelayTerms(model)
  }
  if (is.null(terms)) {
    return(invisible(TRUE))
  }
  .defs <- .rxModelDefs(model)
  for (.i in seq_len(nrow(terms))) {
    .roots <- .rxResolveRootVars(terms$tau[.i], .defs)
    .bad <- intersect(.roots, params)
    if (length(.bad) > 0L) {
      stop(
        "delay duration 'delay(",
        terms$state[.i],
        ", ",
        terms$tau[.i],
        ")' depends on the sensitivity parameter(s) ",
        paste(.bad, collapse = ", "),
        "; parameter-dependent delays are not yet supported for sensitivities",
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

#' Delayed state for delay differential equations
#'
#' `delay(state, T)` evaluates an ODE state at the past time `t - T`, turning
#' an ordinary differential equation model into a delay differential equation
#' (DDE). The semantics match the `delay()` function of Monolix.
#'
#' @param state An ODE state (compartment) defined in the model whose
#'   past value is required.
#' @param T The delay duration.  May be a constant, a parameter, a
#'   covariate, or any model expression.  The value returned is the state
#'   at time `t - T`.
#'
#' @return Inside an rxode2 model, the value of `state` at the past time
#'   `t - T`.  Before the start of integration the constant
#'   initial-condition history is used.
#'
#' @details
#' Delayed states are interpolated from the solver's dense output, so delay
#' models are solved on a dense path: the default method becomes the dense
#' AutoSwitch composite `"dop853+ros4"`, and the dense methods `"dop853"`,
#' `"dop5"`, `"bs"`, `"ros4"` and `"cvode"` also work, as does `"liblsoda"` with
#' `dense = TRUE` (without it, `"liblsoda"` switches to `"dop853+ros4"`).  The
#' step size is capped to the smallest delay, and methods that cannot record
#' dense history raise an error.  The dense-output
#' and delay-history machinery is adapted from the `dde` package by Rich
#' FitzJohn and Wes Hinsley (Imperial College of Science, Technology and
#' Medicine).
#'
#' @seealso [rxSolve()]
#'
#' @examples
#' \donttest{
#' # Classic linear delay differential equation y'(t) = -y(t - 1)
#' dde <- rxode2({
#'   y(0) <- 1
#'   d/dt(y) <- -delay(y, 1)
#' })
#'
#' s <- rxSolve(dde, et(seq(0, 5, by = 0.1)))
#'
#' # Delayed (Hutchinson) logistic growth
#' hutch <- rxode2({
#'   r <- 0.5
#'   K <- 10
#'   tau <- 1
#'   N(0) <- 2
#'   d/dt(N) <- r * N * (1 - delay(N, tau) / K)
#' })
#'
#' s2 <- rxSolve(hutch, et(seq(0, 40, by = 0.5)))
#' }
#'
#' @author Matthew L. Fidler
#' @export
#' @family Special functions
delay <- function(state, T) {
  stop("'delay()' can only be used inside an rxode2 model block", call. = FALSE)
}
