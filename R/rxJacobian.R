## Refactor Jacobian calculation
#' Faster expand.grid
#'
#' Only support x and y as characters right now
#'
#' @param x first element (must be character)
#' @param y second element (must be character)
#' @param type Internal type=0L is traditional expand grid and
#'     type=1L is Jacobian expand grid (adds symbols)
#' @return Expand grid
#' @author Matthew Fidler
#' @keywords internal
#' @examples
#'
#' ##
#' rxExpandGrid(letters, letters)
#'
#' ## Another fast method; See
#' ## https://stackoverflow.com/questions/10405637/use-outer-instead-of-expand-grid
#'
#' expand.grid.jc <- function(seq1, seq2) {
#'   cbind(
#'     Var1 = rep.int(seq1, length(seq2)),
#'     Var2 = rep.int(seq2, rep.int(length(seq1), length(seq2)))
#'   )
#' }
#' \donttest{
#' microbenchmark::microbenchmark(rxExpandGrid(letters, letters), expand.grid.jc(letters, letters))
#' }
#' @export
rxExpandGrid <- function(x, y, type = 0L) {
  .Call(`_rxode2_rxExpandGrid_`, x, y, type)
}

## Assumes model is loaded.
#'  Internal function for calculating the Jacobian
#'
#'
#' @param model symengine environment
#' @return Jacobian information
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
.rxInjectMatExpOdes <- function(model) {
  .mv <- get("..mv", envir = model, inherits = FALSE)
  if (!is.list(.mv$indLin) || length(.mv$indLin) != 4L) {
    return(invisible(FALSE))
  }
  .states <- rxStateOde(model)
  if (length(.states) == 0L) {
    return(invisible(FALSE))
  }
  if (exists(paste0("rx__d_dt_", .states[1L], "__"), envir = model, inherits = FALSE)) {
    return(invisible(FALSE))
  }
  .ddt <- setNames(replicate(length(.states), symengine::S("0"), simplify = FALSE), .states)
  .sym <- function(name) get(name, envir = model, inherits = FALSE)
  for (.p in ls(envir = model, all.names = TRUE)) {
    .m <- regexec("^k[_.]([^_.]+)[_.]([^_.]+)$", .p)[[1L]]
    if (length(.m) == 1L) {
      next
    }
    .from <- substring(.p, .m[2L], .m[2L] + attr(.m, "match.length")[2L] - 1L)
    .to <- substring(.p, .m[3L], .m[3L] + attr(.m, "match.length")[3L] - 1L)
    if (!(.from %in% .states)) {
      next
    } # check names, not integer values
    .rate <- .sym(.p)
    .ddt[[.from]] <- .ddt[[.from]] - .rate * .sym(.from)
    if (.to %in% .states) {
      .ddt[[.to]] <- .ddt[[.to]] + .rate * .sym(.from)
    }
  }
  ## Add any indLin() forcing functions (e.g. Michaelis-Menten elimination)
  ## captured during the symengine load.  Each is stored as a per-state symengine
  ## variable rx__indLinForce_<state>__; they add to the matrix-derived d/dt().
  for (.s in .states) {
    .forceName <- paste0("rx__indLinForce_", .s, "__")
    if (exists(.forceName, envir = model, inherits = FALSE)) {
      .ddt[[.s]] <- .ddt[[.s]] + get(.forceName, envir = model, inherits = FALSE)
    }
  }
  for (.s in .states) {
    assign(paste0("rx__d_dt_", .s, "__"), .ddt[[.s]], envir = model)
  }
  invisible(TRUE)
}

#'  Internal function for calculating the Jacobian
#'
#' @param model symengine environment
#' @param vars Variables
#' @param by for `vars = FALSE`: the states to differentiate by (all by default)
#' @param sens names of the sensitivity states whose couplings keep a term with
#'   a zero sensitivity at 0
#' @return Jacobian information
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
.rxJacobian <- function(model, vars = TRUE, by = NULL, sens = NULL) {
  # the columns are parameters: their history moves with them (.rxSEparHistD())
  .oldHist <- .rxSEstate$parHistD
  .rxSEstate$parHistD <- TRUE
  on.exit(.rxSEstate$parHistD <- .oldHist, add = TRUE)
  .rxInjectMatExpOdes(model)
  if (rxIs(vars, "logical")) {
    if (vars) {
      .pars <- .rxParams(model, TRUE)
      .pars <- setdiff(.pars, rxLhs(model))
      if (any(.pars == "ETA[1]")) {
        .pars <- .pars[regexpr(rex::rex(start, "ETA[", any_numbers, "]"), .pars) != -1]
      }
      .jac <- rxExpandGrid(
        rxStateOde(model),
        c(rxStateOde(model), .pars),
        1L
      )
    } else {
      .pars <- NULL
      # `by`: only the columns of these states (the grid itself is states x states)
      .jac <- rxExpandGrid(
        rxStateOde(model),
        if (is.null(by)) rxStateOde(model) else intersect(rxStateOde(model), by),
        1L
      )
    }
  } else if (rxIs(vars, "character")) {
    .pars <- vars
    .jac <- rxExpandGrid(
      rxStateOde(model),
      c(rxStateOde(model), vars),
      1L
    )
  }
  assign("..vars", .pars, envir = model)
  ## .malert("calculate jacobian")
  ## Two passes rather than one.  symengine::D() has to stay serial (this
  ## build has no thread-safe refcounting), but the translation afterwards
  ## does not, and doing it in one batch also pays rxFromSE()'s fixed per-call
  ## cost once instead of once per line.
  ## D() of a state's right-hand side by a variable it does not read is zero:
  ## skip it and assign the structural zero directly
  .sts <- unique(.jac[, 1L])
  .fs <- lapply(.sts, function(.s) {
    .e <- get0(paste0("rx__d_dt_", .s, "__"), envir = model, inherits = FALSE)
    if (inherits(.e, "Basic")) {
      as.character(symengine::free_symbols(.e))
    } else if (identical(.e, 0)) {
      character(0)
    }
  })
  names(.fs) <- .sts
  .fs <- .fs[.jac[, 1L]]
  .y <- .rxSEres(.jac[, 2L])
  .keep <- vapply(
    seq_along(.fs),
    function(.k) {
      is.null(.fs[[.k]]) || .jac[.k, 2L] %in% .fs[[.k]] || .y[.k] %in% .fs[[.k]]
    },
    NA
  )
  rxProgress(sum(.keep))
  on.exit(.rxProgressExit(), add = TRUE)
  .se <- rep("0", nrow(.jac))
  .guard <- vector("list", nrow(.jac)) # the terms of a coupling with a sensitivity factor, see .rxJacZeroTerms()
  .se[.keep] <- vapply(
    which(.keep),
    function(.k) {
      .l <- eval(parse(text = .jac[.k, "line"]))
      rxTick()
      if (.jac[.k, 1L] %in% sens) {
        .g <- .rxJacZeroTerms(.l, sens, unique(.y))
        if (!is.null(.g)) .guard[[.k]] <<- .g
      }
      as.character(.l)
    },
    ""
  )
  ## a symengine zero (as D() gives), assigned after the kept rows so that, as
  ## when every row was evaluated in order, the last row of a name wins
  .zero <- !.keep & !duplicated(.jac[, "sym"], fromLast = TRUE)
  list2env(
    setNames(rep(list(symengine::S("0")), sum(.zero)), .jac[.zero, "sym"]),
    envir = model
  )
  .se[.keep] <- .rxFromSEvec(.se[.keep])
  for (.k in which(lengths(.guard) > 0L)) {
    .g <- .guard[[.k]]
    .txt <- .rxFromSEvec(.g$term)
    # one branch for the terms with the same condition
    .sum <- vapply(split(paste0("(", .txt, ")"), .g$zero), paste, "", collapse = "+")
    .w <- nzchar(names(.sum))
    .sum[.w] <- paste0("ifelse(", names(.sum)[.w], ",0,", .sum[.w], ")")
    .se[.k] <- paste(.sum, collapse = "+")
  }
  .ret <- paste0(.jac[, "rx"], "=", .se)
  names(.ret) <- names(.se)
  assign("..jacobian", .ret, envir = model)
  rxProgressStop()
  return(.ret)
}

#' The additive terms of a coupling, those with a sensitivity factor marked
#'
#' The coupling `d(s')/dy` of a sensitivity equation is a sum of a derivative of
#' the model's `f` times sensitivities.  Where the derivative is infinite and the
#' sensitivity 0 (`x^1.5` at `x = 0`), the product has to be 0, not `0 * Inf`.
#'
#' @param e symengine expression
#' @param sens names of the sensitivity states in `e`
#' @param states names of the states of the model's own, as in `e`
#' @return `NULL` when no term needs it; else a list with the `term`s (text) and
#'   for each the condition `zero` under which it is 0 (`""`: none)
#' @noRd
.rxJacZeroTerms <- function(e, sens, states) {
  .syms <- function(x) vapply(symengine::free_symbols(x), as.character, "")
  if (!inherits(e, "Basic") || !any(.syms(e) %in% sens)) {
    return(NULL)
  }
  .split <- function(x) {
    .type <- symengine::get_type(x)
    if (.type == "Add") {
      return(unlist(lapply(as.list(symengine::get_args(x)), .split), recursive = FALSE))
    }
    if (.type == "Mul") {
      .a <- as.list(symengine::get_args(x))
      .w <- which(vapply(.a, function(a) symengine::get_type(a) == "Add" && any(.syms(a) %in% sens), NA))
      if (length(.w) > 0L) {
        .rest <- Reduce(`*`, .a[-.w[1L]])
        return(unlist(
          lapply(as.list(symengine::get_args(.a[[.w[1L]]])), function(a) .split(a * .rest)),
          recursive = FALSE
        ))
      }
    }
    list(x)
  }
  # an infinite derivative of a finite f: a fractional or symbolic power, a log
  .canBlow <- function(x) {
    .type <- symengine::get_type(x)
    if (.type %in% c("Symbol", "Integer", "Rational", "RealDouble", "Constant")) {
      return(FALSE)
    }
    .a <- as.list(symengine::get_args(x))
    # a whole exponent, also written -2.0 (Rx_pow_di()), is a pole of f itself
    .pow <- if (.type == "Pow") suppressWarnings(as.numeric(as.character(.a[[2L]]))) else 0
    if ((is.na(.pow) || .pow != round(.pow)) && any(.syms(.a[[1L]]) %in% states)) {
      return(TRUE)
    }
    (.type == "Log" && any(.syms(x) %in% states)) || any(vapply(.a, .canBlow, NA))
  }
  .term <- .split(e)
  .zero <- vapply(
    .term,
    function(x) {
      .a <- if (symengine::get_type(x) == "Mul") as.list(symengine::get_args(x)) else list(x)
      .isSens <- vapply(
        .a,
        function(a) {
          if (symengine::get_type(a) == "Pow") {
            a <- as.list(symengine::get_args(a))[[1L]]
          }
          as.character(a) %in% sens
        },
        NA
      )
      # other coefficients (rational in the states) are finite where dydt() is
      if (!any(.isSens) || !any(vapply(.a[!.isSens], .canBlow, NA))) {
        return("")
      }
      .s <- vapply(.a[.isSens], function(a) .syms(a)[1L], "")
      paste0(.s, "==0", collapse = "||")
    },
    ""
  )
  if (!any(nzchar(.zero))) {
    return(NULL)
  }
  list(term = vapply(.term, as.character, ""), zero = .zero)
}

#' Full-system Jacobian for a first-order forward-sensitivity model, reusing F_X
#'
#' Builds the full df()/dy() block for the sensitivity-expanded system (base
#' states + `rx__sens_*` variational compartments) from the `F_X`/`F_p` pieces
#' `.rxJacobian(model)` already produced.  The base x base and sens x sens blocks
#' are `F_X` (reused, no differentiation); only the sens x base block needs new
#' `symengine::D` and it vanishes for state-independent (linear) systems.
#' Requires `.rxJacobian(model)` (vars=TRUE) to have run.
#'
#' @param model symengine model environment (post `.rxJacobian`)
#' @param state base ODE state names
#' @param params sensitivity parameter names (`calcSens`)
#' @return character vector of `df(state)/dy(state)` lines for the full system
#' @author Matthew L. Fidler
#' @keywords internal
.rxFwdSensJacBlock <- function(model, state, params) {
  if (!is.null(get0("..tlSens", envir = model, inherits = FALSE))) {
    stop("dose-time terms: use the full Jacobian", call. = FALSE)
  }
  .ns <- length(state)
  .np <- length(params)
  .fx <- function(i, j) get0(paste0("rx__df_", state[i], "_dy_", state[j], "__"), envir = model, inherits = FALSE)
  .fp <- function(i, p) get0(paste0("rx__df_", state[i], "_dy_", params[p], "__"), envir = model, inherits = FALSE)
  .sn <- function(i, p) paste0("rx__sens_", state[i], "_BY_", params[p], "__")
  # differentiate by the symengine-side name: a state called `e`/`I`/`Catalan`
  # is bound under rx_SymPy_Res_* (#1359)
  .stateSe <- .rxSEres(state)
  .lines <- character(0)
  .z <- model$..sensZero
  .ssym <- function(k, p) if (.sn(k, p) %in% .z) symengine::S("0") else symengine::Symbol(.sn(k, p))
  .emit <- function(lhsSt, rhsSt, e) {
    if (is.null(e) || lhsSt %in% .z || rhsSt %in% .z) {
      return(invisible())
    }
    .txt <- rxode2::rxFromSE(e)
    if (!identical(.txt, "0") && nzchar(.txt)) {
      .lines[[length(.lines) + 1L]] <<- sprintf("df(%s)/dy(%s)=%s", lhsSt, rhsSt, .txt)
    }
  }
  ## base x base and sens x sens (block-diagonal per parameter): both are F_X,
  ## re-emitted without differentiation.
  for (i in seq_len(.ns)) {
    for (j in seq_len(.ns)) {
      .emit(state[i], state[j], .fx(i, j))
    }
  }
  for (p in seq_len(.np)) {
    for (i in seq_len(.ns)) {
      for (k in seq_len(.ns)) {
        .emit(.sn(i, p), .sn(k, p), .fx(i, k))
      }
    }
  }
  ## sens x base: the only block that needs new derivatives; identically zero
  ## whenever F_X and F_p are state-independent (linear systems).
  for (i in seq_len(.ns)) {
    for (j in seq_len(.ns)) {
      .dF_X_k <- list()
      for (k in seq_len(.ns)) {
        .fxik <- .fx(i, k)
        if (is.null(.fxik)) {
          next
        }
        .d <- symengine::D(.fxik, .stateSe[j])
        if (paste(.d) != "0") {
          .dF_X_k[[k]] <- .d
        }
      }
      for (p in seq_len(.np)) {
        .acc <- NULL
        for (k in seq_along(.dF_X_k)) {
          .d <- .dF_X_k[[k]]
          if (!is.null(.d)) {
            .term <- .d * .ssym(k, p)
            .acc <- if (is.null(.acc)) .term else .acc + .term
          }
        }
        .fpip <- .fp(i, p)
        if (!is.null(.fpip)) {
          .d <- symengine::D(.fpip, .stateSe[j])
          if (paste(.d) != "0") .acc <- if (is.null(.acc)) .d else .acc + .d
        }
        .emit(.sn(i, p), state[j], .acc)
      }
    }
  }
  .lines
}

# calcSens names, or an expression over them, as the symengine model holds them:
# THETA[n] and ETA[n] become THETA_n_ and ETA_n_.
.rxSensNameSE <- function(vars) {
  gsub("\\b(THETA|ETA)\\[([0-9]+)\\]", "\\1_\\2_", vars)
}

# Bind the THETA[n]/ETA[n] (or THETA_n_/ETA_n_) entries of params as THETA/ETA
# vectors in envir, so rxFromSE() text, which spells them THETA[n], evaluates.
.rxSensBindIdx <- function(params, envir) {
  .se <- .rxSensNameSE(names(params))
  .val <- as.numeric(unlist(params, use.names = FALSE))
  for (.v in c("THETA", "ETA")) {
    .re <- paste0("^", .v, "_([0-9]+)_$")
    .w <- grepl(.re, .se)
    if (any(.w)) {
      .i <- as.integer(sub(.re, "\\1", .se[.w]))
      .x <- rep(NA_real_, max(.i))
      .x[.i] <- .val[.w]
      assign(.v, .x, envir = envir)
    }
  }
  invisible(envir)
}

# calcSens names for the forward sensitivity build (.rxSensNameSE()).  Only the
# model's parameters (`params`, from rxParams()) can be differentiated: a state
# or a calculated variable would give a meaningless column, and an unknown name
# would stop the build with "Aborted calculation", so either is an error naming it.
.rxSensVarNames <- function(vars, params) {
  .se <- .rxSensNameSE(vars)
  .bad <- vars[!(.se %in% .rxSensNameSE(params))]
  if (length(.bad) > 0L) {
    stop(
      "cannot calculate sensitivities with respect to ",
      paste(.bad, collapse = ", "),
      ": not a parameter of the model",
      call. = FALSE
    )
  }
  .se
}

# symmetric: keep only d2/(dp dq) with p before q among the second parameters
# `vars2` (`vars2` a subset of `vars`; a p outside `vars2` has no mirror and is
# kept), every kept line references only kept states.  Delay models keep the
# full grid for their augmentation.
.rxSensSymUse <- function(model, state, vars, vars2, symmetric) {
  isTRUE(symmetric) && all(vars2 %in% vars) && !length(model$..delayedStates)
}

.rxSensSymGrid <- function(model, grd, state, vars, vars2, symmetric) {
  if (!.rxSensSymUse(model, state, vars, vars2, symmetric)) {
    return(grd)
  }
  .n1 <- length(state)
  .i <- seq_len(nrow(grd)) - 1L
  .p <- match(vars[(.i %/% .n1) %% length(vars) + 1L], vars2)
  .keep <- is.na(.p) | .p <= .i %/% (.n1 * length(vars)) + 1L
  grd[.keep, , drop = FALSE] # keeps each row's name in the full grid
}

# symmetric third order: `vars2` and `vars3` the same parameters, a subset of `vars`.
# Keep d3/(dpa dpb dpc) with pb before or equal to pc, and, for a pa in `vars2`,
# pa before or equal to pb; a pa outside `vars2` is kept.  The kept rows then
# read only second-order states a symmetric `.rxSensSymGrid()` keeps, so the
# third order is filtered exactly when the second order is (same guard).
.rxSensSymGrid3 <- function(model, grd, state, vars, vars2, vars3, symmetric) {
  if (
    !identical(as.character(vars2), as.character(vars3)) ||
      !.rxSensSymUse(model, state, vars, vars2, symmetric)
  ) {
    return(grd)
  }
  .n1 <- length(state)
  .i <- seq_len(nrow(grd)) - 1L
  .a <- match(vars[(.i %/% .n1) %% length(vars) + 1L], vars2)
  .b <- (.i %/% (.n1 * length(vars))) %% length(vars2) + 1L
  .c <- .i %/% (.n1 * length(vars) * length(vars2)) + 1L
  grd[.b <= .c & (is.na(.a) | .a <= .b), , drop = FALSE]
}

# Pruning needs every jump/delay term to be visible in the RHS: refuse delay
# models, time switches `t >= g` (their parameter acts only through the runtime
# switch jump) and an mtime() whose value was not loaded.  A modeled
# alag/F/rate/dur or mtime() is allowed: see .rxSensEventParams().
.rxSensCanPrune <- function(model, state) {
  !(length(model$..delayedStates) > 0L ||
    length(setdiff(model$..mtimeVars, model$..mtimeOrd)) > 0L ||
    length(model$..tswOrd) > 0L)
}

# The modeled alag/F/rate/dur (..eventVars, also those of linCmt()) and mtime()
# expressions of a symengine model, named by their symbols.
.rxSensEventExprs <- function(model, state) {
  .nm <- unique(c(
    model$..eventVars,
    paste0("rx_", rep(c("f", "lag", "rate", "dur"), each = length(state)), "_", state, "_"),
    paste0("rx__mtimeRhs_", model$..mtimeOrd, "__")
  ))
  .ex <- stats::setNames(lapply(.nm, get0, envir = model, inherits = FALSE), .nm)
  .ex[!vapply(.ex, is.null, logical(1))]
}

# Does a dose or switch jump the sensitivities (a modeled alag/F/rate/dur or
# mtime())?  Then the first order is kept dense: a row with a zero initial
# condition and no ODE term can still be seeded by a jump.
.rxSensHasEvents <- function(model, state) {
  length(model$..eventVars) > 0L || length(.rxSensEventExprs(model, state)) > 0L
}

# The parameters of `vars` that move one of the event expressions `ex` (all of
# them when one reads a state), so that a dose or switch can make their
# sensitivities jump.
.rxSensEventParams <- function(ex, state, vars) {
  .fs <- unique(unlist(lapply(ex, .rxEventSensFreeSyms)))
  if (any(.rxSEres(state) %in% .fs)) {
    return(vars)
  }
  vars[.rxSEres(vars) %in% .fs]
}

# Second-order rows for modeled-dose / mtime() models (grid order is q-outer, p,
# then state): `force`, the rows identically zero because S^p_k or S^q_k is a
# structural first-order zero `z1` (S^{pq}_k is their derivative), and `seed`,
# the other rows with p or q in `ev` (.rxSensEventParams()), which a dose or
# switch can make nonzero.
.rxSensEventRows2 <- function(grd, state, vars, vars2, ev, z1) {
  .ns <- length(state)
  .k <- rep(state, times = length(vars) * length(vars2))
  .p <- rep(rep(vars, each = .ns), times = length(vars2))
  .q <- rep(vars2, each = .ns * length(vars))
  .w <- match(grd$ddS2, paste0("rx__sens_", .k, "_BY_", .p, "_BY_", .q, "__"))
  .k <- .k[.w]
  .p <- .p[.w]
  .q <- .q[.w]
  .force <- paste0("rx__sens_", .k, "_BY_", .p, "__") %in%
    z1 |
    (.q %in% vars & paste0("rx__sens_", .k, "_BY_", .q, "__") %in% z1)
  list(force = .force, seed = !.force & (.p %in% ev | .q %in% ev))
}

# Substitute 0 for the symbols `syms` in e.
.rxSensSubZero <- function(e, syms) {
  .s0 <- symengine::S("0")
  for (.d in syms) {
    e <- symengine::subs(e, symengine::Symbol(.d), .s0)
  }
  e
}

# Structurally zero rows of a sensitivity grid: forced, or zero IC, not seeded,
# no term left once this order's sens symbols are 0, and depending only on zero
# rows (fixed point).  Returns list(nz, rhs, dep): the nonzero flags, each row's
# right-hand side and the grid symbols it reads.
.rxSensNonZero <- function(model, grd, s0se, seed = FALSE, force = FALSE) {
  .n <- grd$ddS2
  .rhs <- lapply(grd$ddtS, get, envir = model, inherits = FALSE)
  .dep <- lapply(.rhs, function(e) intersect(.rxEventSensFreeSyms(e), .n))
  .nz <- !force &
    (seed |
      !is.na(s0se) |
      vapply(seq_along(.rhs), function(i) paste(.rxSensSubZero(.rhs[[i]], .dep[[i]])) != "0", logical(1)))
  repeat {
    .new <- !.nz & !force & vapply(.dep, function(d) any(.nz[match(d, .n)]), logical(1))
    if (!any(.new)) {
      break
    }
    .nz <- .nz | .new
  }
  list(nz = .nz, rhs = .rhs, dep = .dep)
}

# The structurally zero rows (.rxSensNonZero()): binds each zero state and its
# d/dt symbol to 0 in model, substitutes them in the kept RHS, records them in
# model$..sensZero and returns their names.
.rxSensPrune <- function(model, grd, s0se, seed = FALSE, force = FALSE) {
  .n <- grd$ddS2
  .s0 <- symengine::S("0")
  .r <- .rxSensNonZero(model, grd, s0se, seed, force)
  .nz <- .r$nz
  .zero <- .n[!.nz]
  for (.i in which(!.nz)) {
    assign(.n[.i], .s0, envir = model)
    assign(grd$ddtS[.i], .s0, envir = model)
  }
  for (.i in which(.nz)) {
    .z <- intersect(.r$dep[[.i]], .zero)
    if (length(.z) > 0L) assign(grd$ddtS[.i], .rxSensSubZero(.r$rhs[[.i]], .z), envir = model)
  }
  assign("..sensZero", unique(c(model$..sensZero, .zero)), envir = model)
  .zero
}

# An initial condition that reads another state (`b(0) <- 2*a`) reads what inis() has set by
# then: put that in before differentiating.  A state inis() does not set (a numeric x(0) or
# none) stays a symbol, since inits= or a steady-state dose can give it another value; `start`
# puts in its default value at the start instead.
# `asWritten`: the model solved is the text itself, where a variable keeps the value it was
# given before a later x(0) line; otherwise it is the text with the variables put in.
.rxSensIniSubs <- function(model, state, start = FALSE, asWritten = start) {
  # in the model's order: an initial condition reads only those set before it
  .norm <- sub(";\\s*$", "", strsplit(rxNorm(model$..mv), "\n", fixed = TRUE)[[1]])
  .lines <- lapply(state, function(.s) which(startsWith(.norm, paste0(.s, "(0)="))))
  .pos <- stats::setNames(vapply(.lines, function(.l) max(0L, .l), integer(1)), state)
  .isNum <- vapply(.lines, function(.l) all(.rxIsNumText(sub("^[^=]*=", "", .norm[.l]))), logical(1))
  .num <- state[.pos > 0L & .isNum]
  .expr <- state[order(.pos)]
  .expr <- .expr[.expr %in% state[!.isNum]]
  .put <- .rxSensIniPut
  .set <- if (start) .num else character(0)
  for (.s in .expr) {
    .nm <- paste0("rx_", .s, "_ini_0__")
    .ini <- get0(.nm, envir = model, inherits = FALSE)
    if (inherits(.ini, "Basic")) {
      ## as the model text has it, for the fingerprint (.rxSensSrcExprs())
      .asText <- paste0("..iniAsText_", .s)
      if (!exists(.asText, envir = model, inherits = FALSE)) {
        assign(.asText, .ini, envir = model)
      }
      .early <- if (asWritten) .rxSensIniEarly(.norm, .pos, .s, .expr) else character(0)
      for (.p in setdiff(.set, .early)) {
        .ini <- .put(.ini, .p, get(paste0("rx_", .p, "_ini_0__"), envir = model))
      }
      # the state itself and those set after it start at zero; the
      # sensitivity lines, which come last, would read their final values
      for (.p in union(.early, setdiff(if (start) state else .expr, .set))) {
        .ini <- .put(.ini, .p, symengine::S("0"))
      }
      assign(.nm, .ini, envir = model)
    }
    .set <- c(.set, .s)
  }
}

# `ini` with `value` for the amount of state `p`, leaving tafd0(p) and the like alone
.rxSensIniPut <- function(ini, p, value) {
  # their argument names a compartment, not its amount
  .calls <- .rxTlCalls(ini, funs = c(.rxTlFuns, "tad", "tafd", "dose", "dose0", "podo", "podo0", "dosenum"))
  .z <- lapply(seq_along(.calls), function(.i) symengine::Symbol(paste0("rx_histC", .i, "_")))
  for (.i in seq_along(.calls)) {
    ini <- symengine::subs(ini, .calls[[.i]], .z[[.i]])
  }
  ini <- symengine::subs(ini, symengine::Symbol(.rxSEres(p)), value)
  for (.i in seq_along(.calls)) {
    ini <- symengine::subs(ini, .z[[.i]], .calls[[.i]])
  }
  ini
}

# The states of `expr` whose x(0) line (at `pos`) comes after the line at which the initial
# condition of state `s` reads them, through the variables it is written with
.rxSensIniEarly <- function(norm, pos, s, expr) {
  .m <- regexpr("[=~]", norm)
  .lhs <- ifelse(.m > 0L, substr(norm, 1L, .m - 1L), "")
  .first <- stats::setNames(rep(Inf, length(expr)), expr)
  .todo <- pos[[s]]
  .seen <- integer(0)
  while (length(.todo) > 0L) {
    .at <- .todo[1L]
    .todo <- .todo[-1L]
    .seen <- c(.seen, .at)
    .v <- tryCatch(all.vars(str2lang(substring(norm[.at], .m[.at] + 1L))), error = function(e) character(0))
    .r <- intersect(.v, expr)
    .first[.r] <- pmin(.first[.r], .at)
    .def <- vapply(setdiff(.v, expr), function(.x) max(0L, which(.lhs[seq_len(.at - 1L)] == .x)), integer(1))
    .todo <- union(.todo, setdiff(.def[.def > 0L], .seen))
  }
  expr[pos[expr] > .first]
}

# The states an initial condition still reads after .rxSensIniSubs()
.rxSensIniReads <- function(ini, state) {
  if (!inherits(ini, "Basic")) {
    return(character(0))
  }
  state[.rxSEres(state) %in% .rxEventSensFreeSyms(ini)]
}

# The parameters of a row of the sensitivity grid (rxExpandSens_() order), given
# its index in the full grid
.rxSensRowVars <- function(i, ns, vars, vars2, vars3) {
  .i <- (i - 1L) %/% ns
  .ret <- vars[.i %% length(vars) + 1L]
  .i <- .i %/% length(vars)
  if (!is.null(vars2)) {
    .ret <- c(.ret, vars2[.i %% length(vars2) + 1L])
    .i <- .i %/% length(vars2)
  }
  if (!is.null(vars3)) {
    .ret <- c(.ret, vars3[.i + 1L])
  }
  .ret
}

# Structural pattern of the first-order sensitivity states, from the model's
# expression graph and without differentiating: a logical matrix, states x vars,
# FALSE where d(state)/d(var) is zero for sure.  An entry is TRUE when the state's
# initial value or right-hand side reads the variable, or one of them reads
# a state whose entry is TRUE (closure over the state dependencies).  A superset of
# the non-zero states (a cancelled term stays TRUE; .rxSensPrune() removes those).
# Needs only the symengine environment, so it can be computed once per fit.
.rxSensPattern <- function(model, state, vars) {
  .stSe <- .rxSEres(state)
  .vSe <- .rxSEres(vars)
  .free <- function(e) {
    if (inherits(e, "Basic")) as.character(symengine::free_symbols(e)) else character(0)
  }
  .fs <- lapply(state, function(.s) .free(get0(paste0("rx__d_dt_", .s, "__"), envir = model, inherits = FALSE)))
  .ic <- lapply(state, function(.s) .free(get0(paste0("rx_", .s, "_ini_0__"), envir = model, inherits = FALSE)))
  .reads <- function(l, nm, se) vapply(l, function(.f) nm %in% .f || se %in% .f, NA)
  .nz <- matrix(FALSE, length(state), length(vars))
  for (.j in seq_along(vars)) {
    .nz[, .j] <- .reads(.fs, vars[.j], .vSe[.j]) | .reads(.ic, vars[.j], .vSe[.j])
  }
  .dep <- matrix(FALSE, length(state), length(state))
  for (.k in seq_along(state)) {
    .dep[, .k] <- .reads(.fs, state[.k], .stSe[.k]) | .reads(.ic, state[.k], .stSe[.k])
  }
  repeat {
    .new <- .nz | ((.dep %*% .nz) > 0)
    if (all(.new == .nz)) {
      break
    }
    .nz <- .new
  }
  .nz
}

# Prune the structurally zero rows of a sensitivity grid when `prune` is TRUE
# (see .rxSensPrune()); returns the grid, rhs and initial conditions to keep.
# With a modeled alag/F/rate/dur or mtime() only the second order is pruned:
# the first order stays as it is (the event jumps read its right-hand side as
# J S + f_p), its structurally zero states (..sensZero1) only read as 0 in the
# second order, and every row an event can make nonzero is kept, with at least
# one row per second parameter (the jump code reads the calcSens2 order off the
# kept states).
.rxSensDrop <- function(model, grd, se, s0se, prune, vars, vars2, vars3) {
  ## the grid symbols were just rebound, so none of them is zero yet
  assign("..sensZero", setdiff(model$..sensZero, grd$ddS2), envir = model)
  .order <- if (is.null(vars2)) {
    1L
  } else if (is.null(vars3)) {
    2L
  } else {
    3L
  }
  if (.order == 3L && isTRUE(model$..sens2Pruned)) {
    stop(
      "third-order sensitivities of a model with a modeled alag/F/rate/dur or mtime() ",
      "need its second order unpruned (build it with prune = FALSE)",
      call. = FALSE
    )
  }
  assign("..sensEvFp", NULL, envir = model)
  if (.order == 2L) {
    assign("..sens2Pruned", FALSE, envir = model)
  }
  if (.order == 1L) {
    assign("..sensZero1", NULL, envir = model)
    assign("..sensVars1", vars, envir = model)
  }
  .ret <- list(grd = grd, se = se, s0se = s0se, zero = character(0))
  .state <- rxStateOde(model)
  if (!isTRUE(prune) || !.rxSensCanPrune(model, .state)) {
    return(.ret)
  }
  .ex <- .rxSensEventExprs(model, .state)
  .event <- length(.ex) > 0L || length(model$..eventVars) > 0L
  if (!.event) {
    .ret$zero <- .rxSensPrune(model, grd, s0se)
    ## a dropped state, even a whole pair, is fingerprinted: no modeled dose quantity
    if (length(.ret$zero) > 0L) {
      assign("..sensEvFp", .rxSensEventFp(list(), .state, vars, model), envir = model)
    }
  } else {
    .r <- .rxSensEventPrune(model, grd, s0se, .ex, .state, vars, vars2, .order)
    if (is.null(.r)) {
      return(.ret)
    }
    .ret$zero <- .r
  }
  ## an event model's second order also read the first-order zeros as 0
  if (length(.ret$zero) > 0L || .event) {
    .k <- !(grd$ddS2 %in% .ret$zero)
    .ret$se <- vapply(grd$ddtS[.k], function(x) as.character(get(x, envir = model)), character(1), USE.NAMES = FALSE)
    .ret$grd <- grd[.k, , drop = FALSE]
    .ret$s0se <- s0se[.k]
  }
  .ret
}

# Pruning of a model with modeled alag/F/rate/dur or mtime() (see .rxSensDrop()):
# the first order records its structural zeros (..sensZero1) and is kept; the
# second order reads them as 0 and is pruned; a third order is not.  Returns the
# pruned names, NULL when nothing is pruned.  The third-order event jumps
# evaluate the second-order equations with nonzero first-order states, so a
# second order changed here is flagged (..sens2Pruned) for the third order to
# refuse.
.rxSensEventPrune <- function(model, grd, s0se, ex, state, vars, vars2, order) {
  .ev <- .rxSensEventParams(ex, state, unique(c(vars, vars2)))
  if (order == 1L) {
    .seed <- grd$ddS2 %in%
      paste0("rx__sens_", rep(state, length(.ev)), "_BY_", rep(.ev, each = length(state)), "__")
    .nz <- .rxSensNonZero(model, grd, s0se, .seed)$nz
    assign("..sensZero1", grd$ddS2[!.nz], envir = model)
    return(NULL)
  }
  if (order == 3L || isTRUE(model$..sens3Next)) {
    return(NULL)
  }
  .z1 <- model$..sensZero1
  .changed <- FALSE
  for (.v in grd$ddtS) {
    .e <- get(.v, envir = model)
    .n <- .rxSensSubZero(.e, .z1)
    .changed <- .changed || paste(.n) != paste(.e)
    assign(.v, .n, envir = model)
  }
  .r2 <- .rxSensEventRows2(grd, state, vars, vars2, .ev, .z1)
  .zero <- .rxSensPrune(model, grd, s0se, .r2$seed, .r2$force)
  assign("..sens2Pruned", .changed || length(.zero) > 0L, envir = model)
  if (model$..sens2Pruned) {
    assign("..sensEvFp", .rxSensEventFp(ex, state, unique(c(model$..sensVars1, vars, vars2)), model), envir = model)
  }
  .rxSensKeepEachPair(model, grd, .zero)
}

# Fingerprint of the modeled dose quantities / mtime() values `ex` (named
# symengine expressions, none for a model without them) a pruned layout was
# built for, each with the
# parameters of `vars` it reads ("*" when it reads a state of `state`), and of
# the expressions the sensitivities were built from (.rxSensSrcExprs(), #2512):
# a hash below 2^44, emitted as `rx__sensEvFp__~<hash>` and checked against the compiled
# model (.rxSensEventFpCheck()).  Sorted by radix, so it does not depend on the
# locale.
.rxSensEventFp <- function(ex, state, vars, model) {
  .q <- vapply(
    names(ex),
    function(.n) {
      .fs <- .rxEventSensFreeSyms(ex[[.n]])
      .p <- if (any(.rxSEres(state) %in% .fs)) "*" else vars[.rxSEres(vars) %in% .fs]
      paste0(.n, ":", paste(sort(as.character(unique(.p)), method = "radix"), collapse = ","))
    },
    character(1),
    USE.NAMES = FALSE
  )
  .q <- c(.q, .rxSensSrcExprs(ex, model))
  sprintf("%.0f", .rxSensHash(paste(sort(unique(.q), method = "radix"), collapse = " ")))
}

# Polynomial hash of a string, a whole number below 2^44.
.rxSensHash <- function(x) {
  .h <- 0
  for (.c in utf8ToInt(x)) {
    .h <- (.h * 257 + .c) %% 17592186044399
  }
  .h
}

# The source expressions a layout's sensitivities were built from, as
# "name=value" (.rxSensExprValue()): the modeled dose quantities / mtime() values
# `ex` and the d/dt() and initial condition of each ODE state of `model` that is
# not a sensitivity, internal or a contracted copy (a fully pruned state keeps no sensitivity, so its source is
# not one of the states the layout's map lists).  An initial condition is read as
# the text has it, before .rxSensIniSubs() puts in those it reads.
.rxSensSrcExprs <- function(ex, model) {
  .state <- grep("^rx__", rxStateOde(model), value = TRUE, invert = TRUE)
  ## a seeded adjoint / Hessian sweep adds copies of the states to the model it was made from
  .state <- .state[!.rxGeneratedCopy(.state)]
  .nm <- c(paste0("rx__d_dt_", .state, "__"), paste0("rx_", .state, "_ini_0__"))
  .from <- c(paste0("rx__d_dt_", .state, "__"), paste0("..iniAsText_", .state))
  .from <- ifelse(vapply(.from, exists, logical(1), envir = model, inherits = FALSE), .from, .nm)
  .src <- c(ex, stats::setNames(lapply(.from, get0, envir = model, inherits = FALSE), .nm))
  .src <- .src[!vapply(.src, is.null, logical(1))]
  paste0(
    names(.src),
    "=",
    vapply(.src, function(.e) .rxSensExprValue(rxFromSE(.e)), character(1), USE.NAMES = FALSE)
  )
}

# A number in [0.5, 1.5) standing for a name (or a string constant).
.rxSensNameValue <- function(x) {
  0.5 + ((.rxSensHash(x) %% 1048573 + 1) * 0.6180339887498949) %% 1
}

# A stand-in for a function without a rewrite: linear in its arguments, with
# weights given by its name.
.rxSensMix <- function(name, args) {
  .v <- vapply(args, function(.a) if (is.character(.a)) .rxSensNameValue(.a) else as.numeric(.a), numeric(1))
  .w <- vapply(seq_along(.v), function(.i) .rxSensNameValue(paste0(name, ":", .i)), numeric(1))
  .rxSensNameValue(paste0(name, "(", length(.v))) + sum(.w * .v)
}

# A stand-in for a comparison: 0 or 1, as a condition can be nested in itself
# or multiplied with another.
.rxSensBit <- function(name, args) {
  ## squared, so the shift from editing a constant differs between the numbers tried
  as.numeric((.rxSensMix(name, args)^2 * 997) %% 1 < 0.5)
}

# The truth value (0 or 1) of a condition, NA for one that cannot be evaluated at
# the numbers tried (sin() of an overflowed exp()).
.rxSensTruth <- function(x) {
  if (is.na(x)) {
    return(NA_real_)
  }
  if (x == 0 || x == 1) as.numeric(x) else .rxSensBit("!=", list(x, 0))
}

# The functions rxToSE()/rxFromSE()/rxOptExpr() rewrite into one another, real
# valued for any argument.
.rxSensValueFuns <- local({
  .log <- function(x) log(abs(x))
  .gamma <- function(x) gamma(x)
  .lgamma <- function(x) lgamma(x)
  .pow <- function(x, y) if (y == round(y)) x^y else abs(x)^y
  .phi <- function(x) stats::pnorm(x)
  list(
    "^" = .pow,
    pow = .pow,
    R_pow = .pow,
    R_pow_di = .pow,
    Rx_pow = .pow,
    Rx_pow_di = .pow,
    sqrt = function(x) sqrt(abs(x)),
    log = .log,
    log1p = function(x) .log(1 + x),
    log10 = function(x) .log(x) / log(10),
    log2 = function(x) .log(x) / log(2),
    log1pexp = function(x) .log(1 + exp(x)),
    abs = function(x) abs(x),
    fabs = function(x) abs(x),
    sinpi = function(x) sin(pi * x),
    cospi = function(x) cos(pi * x),
    tanpi = function(x) tan(pi * x),
    gamma = .gamma,
    gammafn = .gamma,
    factorial = function(x) .gamma(x + 1),
    lgamma = .lgamma,
    lgammafn = .lgamma,
    loggamma = .lgamma,
    lgamma1p = function(x) .lgamma(x + 1),
    lfactorial = function(x) .lgamma(x + 1),
    phi = .phi,
    pnorm = .phi,
    normcdf = .phi,
    erf = function(x) 2 * .phi(x * sqrt(2)) - 1,
    ## symengine orders the arguments of these
    max = function(...) .rxSensMix("max", sort(c(...))),
    min = function(...) .rxSensMix("min", sort(c(...))),
    ifelse = function(cond, yes, no) {
      .t <- .rxSensTruth(cond)
      if (is.na(.t)) {
        NaN
      } else if (.t == 1) {
        yes
      } else {
        no
      }
    },
    "==" = function(x, y) .rxSensBit("==", list(x, y)),
    "<" = function(x, y) .rxSensBit("<", list(x, y)),
    ">" = function(x, y) .rxSensBit(">", list(x, y)),
    "<=" = function(x, y) .rxSensBit("<=", list(x, y)),
    ">=" = function(x, y) .rxSensBit(">=", list(x, y)),
    ## rxOptExpr() moves a condition to its own line, reloaded as (<condition>)!=0
    "!=" = function(x, y) if (identical(y, 0)) .rxSensTruth(x) else .rxSensBit("!=", list(x, y)),
    "!" = function(x) 1 - .rxSensTruth(x),
    "&&" = function(x, y) .rxSensTruth(x) * .rxSensTruth(y),
    "||" = function(x, y) max(.rxSensTruth(x), .rxSensTruth(y))
  )
})

# The value of a model expression with every name at a number of its own, to 7
# digits: at those numbers, at their negatives (abs()), at a few other numbers
# (the branches of a condition), and with each name made large in turn (a term
# too small to show otherwise).  Its text cannot be
# compared: reloading writes cos(2*pi*t) for cospi(2*t), and orders terms
# differently.  Text that does not evaluate is returned as it is.
.rxSensExprValue <- function(text) {
  .e <- tryCatch(parse(text = text, keep.source = FALSE)[[1]], error = function(e) NULL)
  if (is.null(.e)) {
    return(text)
  }
  .known <- c("+", "-", "*", "/", "(", "exp", "expm1", "sin", "cos", "tan", names(.rxSensValueFuns))
  .funs <- setdiff(all.names(.e), .known)
  .mix <- lapply(stats::setNames(.funs, .funs), function(.n) {
    force(.n)
    function(...) .rxSensMix(.n, list(...))
  })
  ## a constant and the time have two names: a power of pi is written with that of
  ## symengine, and a reloaded tad() reads the time of its conditions
  .e <- eval(call("substitute", .e, list(pi = quote(M_PI), rx_time_pk = quote(t))))
  .vars <- all.vars(.e)
  .isCnt <- .vars %in% names(.rxSEcnt)
  .cnt <- lapply(.rxSEcnt[.vars[.isCnt]], function(.c) eval(str2lang(.c), list(E = exp(1)), baseenv()))
  .parent <- list2env(c(.rxSensValueFuns, .mix, .cnt), parent = baseenv())
  .base <- vapply(.vars[!.isCnt], .rxSensNameValue, numeric(1))
  .at <- c(
    list(.base),
    if (length(.base) > 0L) list(-.base),
    if (length(.base) > 0L) {
      lapply(1:12, function(.i) vapply(paste0(names(.base), ":", .i), .rxSensNameValue, numeric(1)))
    },
    lapply(seq_along(.base), function(.i) .base * ifelse(seq_along(.base) == .i, 1e4, 1))
  )
  .v <- tryCatch(
    suppressWarnings(vapply(
      .at,
      function(.p) as.numeric(eval(.e, stats::setNames(as.list(.p), names(.base)), .parent)),
      numeric(1)
    )),
    error = function(e) NULL
  )
  if (is.null(.v)) {
    return(text)
  }
  ## sorted: a rewrite can reorder the names
  paste(sort(ifelse(is.finite(.v), sprintf("%.6e", .v + 0), "x"), method = "radix"), collapse = " ")
}

# The fingerprint line of a pruned second order (character(0) when none).
.rxSensEventFpLine <- function(model) {
  .fp <- get0("..sensEvFp", envir = model, inherits = FALSE)
  if (is.null(.fp)) character(0) else paste0("rx__sensEvFp__~", .fp)
}

# A (possibly missing) argument passed on, NULL when missing.
.rxSensArgOrNull <- function(x) {
  if (missing(x)) NULL else x
}

# Keep the first row of every pair whose rows were all pruned (it is zero; its
# symbols stay bound to 0), so every calcSens2 parameter keeps a state (the jump
# code reads their order off the kept states) and a pruned layout always keeps
# different pairs for different states (.rxSensMap2Pruned()).  Returns the zero
# names left.
.rxSensKeepEachPair <- function(model, grd, zero) {
  .pair <- sub("^rx__sens_.*?_BY_", "", grd$ddS2, perl = TRUE)
  .z <- grd$ddS2 %in% zero
  .all <- tapply(.z, .pair, all)
  .keep <- grd$ddS2[!duplicated(.pair) & .pair %in% names(.all)[.all]]
  assign("..sensZero", setdiff(model$..sensZero, .keep), envir = model)
  setdiff(zero, .keep)
}

# tlast()/tfirst() calls (tad() and tafd() load as t - tlast() and t -
# tfirst()), and tad0()/tafd0() calls if symengine keeps them, in a symengine
# expression, named by their printed form.  A constant right-hand side
# (d/dt(x) <- 0) is stored as a plain number and has none.
.rxTlFuns <- c("tlast", "tlast0", "tfirst", "tfirst0", "tad0", "tafd0")
.rxTlCalls <- function(e, acc = list(), funs = .rxTlFuns) {
  if (is.numeric(e)) {
    return(acc)
  }
  if (symengine::get_type(e) == "FunctionSymbol") {
    .nm <- as.character(e)
    if (sub("\\(.*$", "", .nm) %in% funs) {
      acc[[.nm]] <- e
      return(acc)
    }
  }
  .a <- symengine::get_args(e)
  for (.i in seq_along(.a)) {
    acc <- .rxTlCalls(.a[[.i]], acc, funs)
  }
  acc
}

# The switch of `d` = a - b (a comparison `a op b`) on the dose clock: the time-free
# root tlast(x) + g of an expression linear in tad(x) or t - tlast(x) (tfirst() too, and the
# 0 forms).  A list with the root, g, the `clock` as the comparison reads it and the sign
# of its factor; NULL when `d` is not of that shape.
.rxClockRoot <- function(d) {
  .c <- .rxTlCalls(d)
  if (length(.c) != 1L) {
    return(NULL)
  }
  .c <- .c[[1L]]
  .fn <- symengine::get_name(.c)
  .tad <- .fn %in% c("tad0", "tafd0")
  .z <- symengine::Symbol("rx_tlZ_")
  .d <- symengine::subs(d, .c, .z)
  .t <- intersect(c("t", "time", "rx_time_pk"), .rxEventSensFreeSyms(.d))
  if (length(.t) != !.tad) {
    return(NULL)
  }
  .f <- symengine::D(.d, .z)
  if (!.tad) {
    .f <- -.f
    if (paste(symengine::expand(symengine::D(.d, symengine::S(.t)) - .f)) != "0") {
      return(NULL)
    }
  }
  .m <- suppressWarnings(as.numeric(as.character(.f)))
  if (is.na(.m) || .m == 0) {
    return(NULL)
  }
  .clock <- if (.tad) .z else symengine::S(.t) - .z
  .g <- symengine::expand(.clock - .d / .f)
  ## tlast0()/tfirst0() are 0 before the first dose, where `t > tlast0() + g` switches at g; tad0() is 0 until then
  .last <- symengine::Function(
    if (!.tad) {
      .fn
    } else if (.fn == "tad0") {
      "tlast"
    } else {
      "tfirst"
    }
  )
  list(
    root = .last(symengine::get_args(.c)[[1L]]) + .g,
    g = .g,
    clock = if (.tad) as.character(.c) else paste0("(", .t, "-", as.character(.c), ")"),
    sign = sign(.m)
  )
}

# The tlast()/tfirst() calls of the right-hand side whose dose time moves with
# a calcSens parameter through a modeled alag().  Their sensitivities are the
# dose-time slots `rx__tls_<i>__` the solver sets at each dose (_rxTlS() in
# rxode2parseHandleEvid.h): slot k = 0-based state, ns for the any-state form,
# plus ns + 1 for tfirst.  NULL when there is none.  `exprs`: the expressions
# to scan (default the d/dt() right-hand sides).
.rxTlSensInfo <- function(model, state, params, exprs = NULL) {
  .ns <- length(state)
  .lags <- lapply(state, function(.s) get0(paste0("rx_lag_", .s, "_"), envir = model, inherits = FALSE))
  ## directly, or through a delayed state or its duration
  .lagDep <- vapply(
    .lags,
    function(.l) {
      if (is.null(.l)) {
        return(FALSE)
      }
      .hold <- .rxEventSensDelayHold(.l)
      ## a state it reads moves with the parameters (its slot is 0 where it does not)
      if (.rxEventSensReads(.hold$sym, state)) {
        return(TRUE)
      }
      any(vapply(
        params,
        function(.p) {
          paste(symengine::D(.hold$sym, .rxSEres(.p))) != "0" ||
            (length(.hold$calls) > 0L && !is.null(.rxEventSensDelayChain(NULL, .hold, .p, state)))
        },
        logical(1)
      ))
    },
    logical(1)
  )
  ## and an alag() that reads the dose time of a compartment whose lag moves
  repeat {
    .new <- .lagDep |
      vapply(
        .lags,
        function(.l) {
          if (is.null(.l) || !grepl("tlast|tfirst|tad|tafd", as.character(.l))) {
            return(FALSE)
          }
          .args <- sub("^[^(]*\\((.*)\\)$", "\\1", names(.rxTlCalls(.l)))
          any(.args == "NaN" & any(.lagDep)) || any(.args %in% .rxSEres(state[.lagDep]))
        },
        logical(1)
      )
    if (identical(.new, .lagDep)) {
      break
    }
    .lagDep <- .new
  }
  names(.lagDep) <- NULL
  if (!any(.lagDep)) {
    return(NULL)
  }
  .calls <- list()
  if (is.null(exprs)) {
    exprs <- lapply(state, function(.s) get0(paste0("rx__d_dt_", .s, "__"), envir = model, inherits = FALSE))
  }
  for (.f in exprs) {
    if (!is.null(.f) && grepl("tlast|tfirst|tad0|tafd0", as.character(.f))) {
      .calls <- .rxTlCalls(.f, .calls)
    }
  }
  .se <- .rxSEres(state)
  .ret <- list()
  for (.nm in names(.calls)) {
    .arg <- sub("^[^(]*\\((.*)\\)$", "\\1", .nm)
    .i <- if (.arg == "NaN") .ns + 1L else match(.arg, .se)
    if (is.na(.i) || (.i <= .ns && !.lagDep[.i]) || (.i > .ns && !any(.lagDep))) {
      next
    }
    # d(tad0)/d(tlast) = -1 once dosed; before, the slot is 0
    .ret[[length(.ret) + 1L]] <- list(
      call = .calls[[.nm]],
      k = .i - 1L + if (startsWith(.nm, "tfirst") || startsWith(.nm, "tafd0")) .ns + 1L else 0L,
      sgn = if (startsWith(.nm, "tad0") || startsWith(.nm, "tafd0")) -1 else 1
    )
  }
  if (length(.ret) == 0L) {
    return(NULL)
  }
  list(calls = .ret, ns = .ns, params = params)
}

# The comparisons and logical functions in a symengine expression (the outermost ones)
.rxTlCmp <- function(e) {
  if (is.numeric(e)) {
    return(list())
  }
  if (symengine::get_type(e) == "FunctionSymbol" && symengine::get_name(e) %in% .rxSEstepFun) {
    return(list(e))
  }
  unlist(lapply(as.list(symengine::get_args(e)), .rxTlCmp))
}

# d(expr)/d(call) for a tlast()/tfirst() call.  A comparison is constant between its
# switches (the jump there is a separate term, .rxEventSensMtime()), so its derivative is 0
.rxTlD <- function(expr, call) {
  .z <- symengine::Symbol("rx_tlZ_")
  .cmp <- .rxTlCmp(expr)
  .cz <- lapply(seq_along(.cmp), function(.i) symengine::Symbol(paste0("rx_tlC", .i, "_")))
  for (.i in seq_along(.cmp)) {
    expr <- symengine::subs(expr, .cmp[[.i]], .cz[[.i]])
  }
  .d <- symengine::subs(symengine::D(symengine::subs(expr, call, .z), .z), .z, call)
  for (.i in seq_along(.cmp)) {
    .d <- symengine::subs(.d, .cz[[.i]], .cmp[[.i]])
  }
  .d
}

# First-order slot symbol of call `.c` for parameter index p (0-based); with
# q (calcSens2 index, `np2` of them) the second-order one; with `s3` (a 0-based
# third-order slot of `n3`) the third-order one.
.rxTlSym <- function(tl, c, p, q = NULL, np2 = 0L, s3 = NULL, n3 = 0L) {
  .np <- length(tl$params)
  .i <- if (!is.null(s3)) {
    2L * (tl$ns + 1L) * .np * (1L + np2) + c$k * n3 + s3
  } else if (is.null(q)) {
    c$k * .np + p
  } else {
    2L * (tl$ns + 1L) * .np + c$k * .np * np2 + p * np2 + q
  }
  symengine::Symbol(sprintf("rx__tls_%d__", as.integer(.i)))
}

# Does a right-hand side read dosenum()/podo()/dose() while a dose time moves
# with a calcSens parameter?
.rxMovedDoseReads <- function(model, state, params) {
  .f <- lapply(state, function(.s) get0(paste0("rx__d_dt_", .s, "__"), envir = model, inherits = FALSE))
  any(grepl("(^|[^A-Za-z0-9_.])(dosenum|podo0?|dose0?)\\(", vapply(.f, function(.e) paste(.e), ""))) &&
    ## (the tlast() of some compartment then moves too)
    !is.null(.rxTlSensInfo(
      model,
      state,
      params,
      lapply(.rxSEres(state), function(.s) symengine::Function("tlast")(symengine::Symbol(.s)))
    ))
}

# Add the moving dose time to the sensitivity right-hand sides `.se` (rows of
# `.grd`, rxExpandSens_() / rxExpandSens2_() order): first order
# d(f)/d(tlast)*tau_p, second order, for g_q the first-order right-hand side,
# d(g_q)/d(tlast)*tau_p + d(g_q)/d(tau_q)*tau_pq.
.rxTlSensAugment <- function(model, grd, se, tl, state, vars, vars2 = NULL) {
  .ns <- length(state)
  .np <- length(vars)
  ## row names hold the full-grid index (a symmetric grid keeps a subset)
  .full <- as.integer(rownames(grd))
  for (.i in seq_len(nrow(grd))) {
    .i0 <- .full[.i] - 1L
    .s <- state[.i0 %% .ns + 1L]
    if (is.null(vars2)) {
      .e <- get(paste0("rx__d_dt_", .s, "__"), envir = model)
      .p <- .i0 %/% .ns
    } else {
      .p <- (.i0 %/% .ns) %% .np
      .q <- vars2[.i0 %/% (.ns * .np) + 1L]
      .e <- get(paste0("rx__d_dt_rx__sens_", .s, "_BY_", .q, "____"), envir = model)
    }
    .add <- NULL
    .seenK <- integer(0)
    for (.c in tl$calls) {
      .t <- .rxTlD(.e, .c$call) * .c$sgn * .rxTlSym(tl, .c, .p)
      ## calls sharing a slot (tad0(x) and tlast0(x)) share tau_q: one term per slot
      if (!is.null(vars2) && !(.c$k %in% .seenK)) {
        .seenK <- c(.seenK, .c$k)
        .t <- .t +
          symengine::D(.e, .rxTlSym(tl, .c, match(.q, vars) - 1L)) *
            .rxTlSym(tl, .c, .p, match(.q, vars2) - 1L, length(vars2))
      }
      if (paste(.t) != "0") .add <- if (is.null(.add)) .t else .add + .t
    }
    if (!is.null(.add)) {
      .v <- grd$ddtS[.i]
      .new <- get(.v, envir = model) + .add
      assign(.v, .new, envir = model)
      se[.i] <- as.character(.new)
    }
  }
  se
}

# An initial condition that reads tlast()/tfirst() (tad0()/tafd0(); applied again at
# a reset) moves with the dose time too: its sensitivity is the total derivative of
# x(0), the slots `rx__tls_<i>__` standing for the moved dose times.  `.l` is the
# derivative at fixed dose times of row `.full` of the grid, parameters `.v`.
.rxTlSensIni <- function(.l, x0, tl, .v, vars, vars2) {
  .p <- match(.v[1], vars) - 1L
  .d <- lapply(tl$calls, function(.c) .rxTlD(x0, .c$call) * .c$sgn)
  .sum <- function(terms) Reduce(`+`, terms, symengine::S("0"))
  if (length(.v) == 1L) {
    return(.l + .sum(Map(function(.d1, .c) .d1 * .rxTlSym(tl, .c, .p), .d, tl$calls)))
  }
  .q <- match(.v[2], vars) - 1L
  .q2 <- match(.v[2], vars2) - 1L
  # the dose-time part of d(e)/d(q)
  .moved <- function(e) {
    .sum(lapply(tl$calls, function(.c) .rxTlD(e, .c$call) * .c$sgn * .rxTlSym(tl, .c, .q)))
  }
  .dp <- symengine::D(x0, .v[1])
  .second <- function(.d1, .c) {
    .dq <- symengine::D(.d1, .v[2]) + .moved(.d1)
    .dq * .rxTlSym(tl, .c, .p) + .d1 * .rxTlSym(tl, .c, .p, .q2, length(vars2))
  }
  .l + .moved(.dp) + .sum(Map(.second, .d, tl$calls))
}

## Assumes .rxJacobian called on model c(state,vars)
#'  Sensitivity for model
#'
#' @param model symengine model environment
#' @param vars Variables for single sensitivity
#' @param vars2 if present, 2 parameter sensitivity
#' @param vars3 if present, 3 parameter sensitivity
#' @param symmetric for 2nd order with `vars2` a subset of `vars`, only build each
#'   unordered pair of `vars2` once (`p` before `q` in `vars2`; a `p` outside
#'   `vars2` is kept).  The second-order
#'   sensitivity is symmetric (`S_pq == S_qp`), so the dropped states are
#'   duplicates; the kept states keep their names and equations.  Not used for
#'   delay models.  Default `getOption("rxode2.sensSymmetric", FALSE)`.
#'   With `vars3`, `vars2` and `vars3` the same parameters (a subset of `vars`):
#'   each unordered triple is built once, for `pa` before `pb` before `pc` among
#'   `vars2` (a `pa` outside `vars2` is kept with `pb` before `pc`); it reads
#'   only the second-order states the symmetric second-order grid keeps.
#' @param prune drop structurally zero sensitivity states (zero initial
#'   condition, no direct parameter term, depending only on other zero states);
#'   their symbols are bound to 0 in `model` and their names are added to
#'   `model$..sensZero` (also the `"sensZero"` attribute of the result).
#'   Default `getOption("rxode2.sensPrune", FALSE)`.  Skipped for delay models
#'   and time switches; with mtime() or modeled alag/F/rate/dur only the second
#'   order is pruned, keeping every row an event moves.
#' @param share write the right-hand sides from the shared expression graph (`.rxSeShare()`): each distinct
#'   sub-expression is written once, as a suppressed temporary (`rx_expr_s<order>_<k>__~...`) placed before the
#'   first sensitivity line (the lines carry no `rxOptExpr()` pass; the values are equal to round-off).  Not used for
#'   a model with `delay()` or a modeled `alag()` that moves `tad()`; those take the unshared text.
#' @return Sensitivity
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
.rxSens <- function(
  model,
  vars,
  vars2,
  vars3,
  symmetric = getOption("rxode2.sensSymmetric", FALSE),
  prune = getOption("rxode2.sensPrune", FALSE),
  share = FALSE
) {
  .oldHist <- .rxSEstate$parHistD
  .rxSEstate$parHistD <- TRUE
  on.exit(.rxSEstate$parHistD <- .oldHist, add = TRUE)
  .state <- rxStateOde(model)
  if (length(.state) > 0L) {
    if (missing(vars)) {
      vars <- get("..vars", envir = model)
    }
    if (missing(vars2)) {
      ## delay differential equations: reject state-dependent delays before the
      ## progress bar opens (so the error message is not masked).
      .rxDelayValidateTauSE(model)
    } else {
      ## second- and higher-order: parameter-dependent delays are not yet
      ## supported (moving breaking points -> jump discontinuities); reject
      ## before the progress bar so the message is not masked.
      .rxDelayValidateHigherOrderSE(
        model,
        union(union(vars, vars2), if (missing(vars3)) NULL else vars3),
        thirdOrder = !missing(vars3)
      )
      ## third-order only covers linear delays; reject nonlinear ones early too.
      if (!missing(vars3)) .rxDelayValidate3rdLinearSE(model)
    }
    if (!missing(vars3)) {
      .grd <- rxode2::rxExpandSens3_(.state, vars, vars2, vars3)
      .grd <- .rxSensSymGrid3(
        model,
        .grd,
        .state,
        vars,
        vars2,
        vars3,
        symmetric
      )
    } else if (!missing(vars2)) {
      .grd <- rxode2::rxExpandSens2_(.state, vars, vars2)
      .grd <- .rxSensSymGrid(model, .grd, .state, vars, vars2, symmetric)
    } else {
      .grd <- rxode2::rxExpandSens_(.state, vars)
    }
    .malert("calculate sensitivities")
    rxProgress(dim(.grd)[1])
    on.exit(.rxProgressExit(), add = TRUE)
    lapply(c(.grd$ddtS, .grd$ddS2), function(x) {
      assign(x, symengine::Symbol(x), envir = model)
    })
    ## Two passes, as in .rxJacobian(): symengine stays serial, the translation
    ## afterwards goes over in one batch.  The initial-condition derivative is
    ## only present for some rows, so it is collected separately and spliced
    ## back by index.
    .se <- character(nrow(.grd))
    .s0se <- rep(NA_character_, nrow(.grd))
    ## lag()/diff() of a calculated variable that moves with a parameter
    .vars <- c(list(vars), if (!missing(vars2)) list(vars2), if (!missing(vars3)) list(vars3))
    .hist <- .rxHistSensInfo(model, unique(unlist(.vars)))
    if (!is.null(.hist) && length(.vars) > 2L) {
      .rxHistStop(.hist$hist$var[1L], "in the third order (calcSens3)")
    }
    if (!is.null(.hist) && length(.vars) > 1L && isTRUE(model$..mv$flags[["hasDelay"]] == 1L)) {
      .rxHistStop(.hist$hist$var[1L], "together with delay() beyond the first order")
    }
    ## the shared text (not with a delay())
    .share <- isTRUE(share) && !isTRUE(model$..mv$flags[["hasDelay"]] == 1L)
    .rxSensIniSubs(model, .state)
    .iniChain <- .state[vapply(
      .state,
      function(.s) length(.rxSensIniReads(get0(paste0("rx_", .s, "_ini_0__"), envir = model), .state)) > 0L,
      logical(1)
    )]
    .chain <- character(0)
    .full <- as.integer(rownames(.grd))
    ## a row the model's structure makes zero is never built (see .rxSensPattern())
    .skip <- rep(FALSE, nrow(.grd))
    if (
      isTRUE(prune) &&
        missing(vars2) &&
        is.null(.hist) &&
        .rxSensCanPrune(model, .state) &&
        !.rxSensHasEvents(model, .state)
    ) {
      .skip <- !as.vector(.rxSensPattern(model, .state, vars))
      for (.i in which(.skip)) {
        assign(.grd$ddtS[.i], symengine::S("0"), envir = model)
        .se[.i] <- "0"
      }
    }
    for (.i in which(!.skip)) {
      .x <- .grd[.i, ]
      .se[.i] <- as.character(eval(parse(text = .x[["line"]])))
      if (exists(.x[["s0"]], envir = model, inherits = FALSE)) {
        .l <- eval(parse(text = .x[["s0D"]]))
        .s <- .state[(.full[.i] - 1L) %% length(.state) + 1L]
        if (.s %in% .iniChain) {
          ## it reads a state inis() does not set: chain through that state's sensitivities
          .v <- .rxSensRowVars(.full[.i], length(.state), vars, .rxSensArgOrNull(vars2), .rxSensArgOrNull(vars3))
          .l <- .rxIndLinChainD(get(.x[["s0"]], envir = model), .v, .state, .rxSEres(.state), .rxSEres(.v))
          .l <- .rxSensSubZero(.l, model$..sensZero)
          assign(paste0("rx_", .x[["ddS2"]], "_ini_0__"), .l, envir = model)
          .chain <- c(.chain, .x[["ddS2"]])
        }
        if (paste(.l) != "0") .s0se[.i] <- as.character(.l)
      }
      rxTick()
    }
    if (!is.null(.hist)) {
      .se <- .rxHistSensAugment(model, .grd, .se, .hist, .state, .vars)
    }
    ## a modeled alag() moves tlast()/tfirst() (tad()/tafd()) with the dose
    .tl <- if (missing(vars2)) {
      .tlExpr <- c(paste0("rx__d_dt_", .state, "__"), paste0("rx_", .state, "_ini_0__"))
      .tlExpr <- unlist(lapply(.tlExpr, get0, envir = model, inherits = FALSE))
      .rxTlSensInfo(model, .state, vars, .tlExpr)
    } else {
      get0("..tlSens", envir = model)
    }
    if (!is.null(.tl)) {
      .share <- FALSE
      if (!missing(vars3)) {
        stop(
          "third-order sensitivities are not supported for a right-hand side or initial condition using ",
          "tad()/tlast()/tafd()/tfirst() of a dose with a modeled alag()",
          call. = FALSE
        )
      }
      .se <- .rxTlSensAugment(model, .grd, .se, .tl, .state, vars, if (missing(vars2)) NULL else vars2)
      for (.i in which(!.skip)) {
        .x0 <- get0(.grd$s0[.i], envir = model, inherits = FALSE)
        if (!inherits(.x0, "Basic") || !grepl("tlast|tfirst|tad0|tafd0", as.character(.x0))) {
          next
        }
        .v <- .rxSensRowVars(.full[.i], length(.state), vars, .rxSensArgOrNull(vars2), NULL)
        .ini <- paste0("rx_", .grd$ddS2[.i], "_ini_0__")
        # the chained rows hold theirs in the model, the others only in `.s0se`
        .l <- if (.grd$ddS2[.i] %in% .chain) get(.ini, envir = model) else eval(parse(text = .grd$s0D[.i]))
        .l <- .rxTlSensIni(.l, .x0, .tl, .v, vars, .rxSensArgOrNull(vars2))
        assign(.ini, .l, envir = model)
        if (paste(.l) != "0") .s0se[.i] <- as.character(.l)
      }
    }
    ## and they change dosenum()/podo()/dose() at the moved time, for which the
    ## third order has no jump
    if (!missing(vars3) && .rxMovedDoseReads(model, .state, vars)) {
      stop(
        "third-order sensitivities are not supported for a right-hand side using ",
        "dosenum()/podo()/dose() with a modeled alag()",
        call. = FALSE
      )
    }
    if (missing(vars2)) {
      assign("..tlSens", .tl, envir = model)
    }
    .dr <- .rxSensDrop(
      model,
      .grd,
      .se,
      .s0se,
      prune,
      vars,
      .rxSensArgOrNull(vars2),
      .rxSensArgOrNull(vars3)
    )
    .grd <- .dr$grd
    .se <- .dr$se
    .s0se <- .dr$s0se
    for (.i in which(.grd$ddS2 %in% .chain & !is.na(.s0se))) {
      ## without the sensitivities just dropped, which are zero
      .l <- .rxSensSubZero(get(paste0("rx_", .grd$ddS2[.i], "_ini_0__"), envir = model), .dr$zero)
      .s0se[.i] <- if (paste(.l) == "0") NA_character_ else as.character(.l)
    }
    ## every row pruned: no lines (paste0() over 0 rows would give a lone "=")
    .ret <- character(0)
    .defs <- character(0)
    if (nrow(.grd) > 0L) {
      if (.share) {
        ## read the right-hand sides back from the model: pruning substitutes 0 for the dropped states there
        .sh <- .rxSeShare(
          lapply(.grd$ddtS, function(.d) symengine::S(get(.d, envir = model, inherits = FALSE))),
          prefix = paste0(
            "rx_expr_s",
            if (!missing(vars3)) {
              3L
            } else if (!missing(vars2)) {
              2L
            } else {
              1L
            },
            "_"
          )
        )
        .defs <- .sh$defs
        .ret <- paste0(.grd$ddt, "=", .sh$text)
      } else {
        .ret <- paste0(.grd$ddt, "=", .rxFromSEvec(.se))
      }
    }
    ## apply() named its result from the data frame's row names; keep that so
    ## downstream consumers see exactly what they saw before.
    names(.ret) <- rownames(.grd)
    .w <- which(!is.na(.s0se))
    if (length(.w) > 0L) {
      .ret[.w] <- paste0(.ret[.w], "\n", .grd$s0r[.w], "=", .rxFromSEvec(.s0se[.w]), "+0.0")
    }
    if (length(.defs) > 0L) {
      ## the temporaries come first, so every line that reads one follows its definition
      .ret[[1L]] <- paste0(paste(.defs, collapse = "\n"), "\n", .ret[[1L]])
    }
    if (!missing(vars3)) {
      ## Delay differential equations: add the third-order delayed (variational)
      ## terms (constant-delay) to each third-order sensitivity ODE.
      .ret <- .rxDelaySensAugment3(model, .ret, union(union(vars, vars2), vars3))
      .ret <- c(.ret, .rxSensEventFpLine(model))
      assign("..sens3", .ret, envir = model)
    } else if (missing(vars2)) {
      ## Delay differential equations: add the delayed (variational) terms
      ## d f_i/d[delay(y_j,T)] * delay(S_j,T) to each first-order sensitivity
      ## ODE.  No-op when the model has no delay() terms.  Placed here so both
      ## rxGetModel(calcSens=) and nlmixr2est's foceiEtaS path are covered.
      .ret <- .rxDelaySensAugment(model, .ret, vars)
      .ret <- c(.ret, .rxSensEventFpLine(model))
      assign("..sens", .ret, envir = model)
    } else {
      ## Delay differential equations: add the second-order delayed (variational)
      ## terms (constant-delay) to each second-order sensitivity ODE.  No-op
      ## without delay() terms.
      .ret <- .rxDelaySensAugment2(model, .ret, union(vars, vars2))
      .ret <- c(.ret, .rxSensEventFpLine(model))
      assign("..sens2", .ret, envir = model)
    }
    if (isTRUE(prune)) {
      attr(.ret, "sensZero") <- .dr$zero
    }
    rxProgressStop()
  } else {
    assign("..sens", NULL, envir = model)
    .ret <- NULL
  }
  return(.ret)
}


## Assumes .rxJacobian called on model with c(state, vars)
#' Adjoint (backward) sensitivity equations for a model
#'
#' Symbolically generates the continuous-adjoint ODE system mirroring the
#' forward sensitivity output (`.rxSens`), reusing the same
#' `rx__sens_<state>_BY_<param>__` output names.  For each output state `k` it
#' emits two backward-in-time blocks: a costate
#' `d/dt(rx__adjLambda_<k>_<i>__) = -(J^T lambda)_i` and a quadrature
#' `d/dt(rx__sens_<k>_BY_<p>__) = -(lambda^T df/dp)_p`.  The derivatives are
#' taken from the `rx__df_*` symbols `.rxJacobian()` already materialised, so no
#' new differentiation is done; the costate symbols are registered as bare
#' symengine `Symbol`s.
#'
#' @param model symengine model environment (as returned by `rxS`), with
#'   `.rxJacobian(model, c(rxStateOde(model), vars))` already called.
#' @param vars character vector of parameter names to differentiate with
#'   respect to (the `p` in `dy/dp`).  Defaults to `model$..vars`.
#' @param states character vector of output states of interest (the `k`).
#'   Defaults to all ODE states, matching the full coverage of forward
#'   sensitivities.
#' @return character vector of `d/dt(...) = ...` lines (costate block followed
#'   by quadrature block).  The costate (`rx__adjLambda_*`) lines are internal
#'   scaffolding; only the quadrature (`rx__sens_*`) lines carry user-visible
#'   output.  Also stashes the result in `model$..adjoint`.
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
.rxAdjoint <- function(model, vars, states) {
  .state <- rxStateOde(model)
  if (length(.state) == 0L) {
    assign("..adjoint", NULL, envir = model)
    return(NULL)
  }
  if (missing(vars)) {
    vars <- get("..vars", envir = model)
  }
  if (missing(states) || is.null(states)) {
    states <- .state
  }
  states <- intersect(.state, states)
  if (length(states) == 0L) {
    stop("adjoint 'states' of interest must be a subset of the ODE states", call. = FALSE)
  }
  ## register the costate (lambda) compartments as bare symbols so they survive
  ## assembly of the backward right-hand sides
  .lamName <- function(k, i) paste0("rx__adjLambda_", k, "_", i, "__")
  for (.k in states) {
    for (.i in .state) {
      .nm <- .lamName(.k, .i)
      assign(.nm, symengine::Symbol(.nm), envir = model)
    }
  }
  .malert("calculate adjoint sensitivities")
  rxProgress(length(states) * (length(.state) + length(vars)))
  on.exit(.rxProgressExit(), add = TRUE)
  .ret <- character(0)
  for (.k in states) {
    ## costate block: for each state i, -sum_j (df_j/dy_i) * lambda_{k,j}
    for (.i in .state) {
      .terms <- vapply(
        .state,
        function(.j) {
          paste0("rx__df_", .j, "_dy_", .i, "__*", .lamName(.k, .j))
        },
        character(1L)
      )
      .expr <- paste0("with(model,-(", paste(.terms, collapse = "+"), "))")
      .l <- eval(parse(text = .expr))
      .ret <- c(.ret, paste0("d/dt(", .lamName(.k, .i), ")=", rxFromSE(.l)))
      rxTick()
    }
    ## quadrature block: for each param p, -sum_j lambda_{k,j} * (df_j/dp)
    for (.p in vars) {
      .terms <- vapply(
        .state,
        function(.j) {
          paste0(.lamName(.k, .j), "*rx__df_", .j, "_dy_", .p, "__")
        },
        character(1L)
      )
      .expr <- paste0("with(model,-(", paste(.terms, collapse = "+"), "))")
      .l <- eval(parse(text = .expr))
      .ret <- c(.ret, paste0("d/dt(rx__sens_", .k, "_BY_", .p, "__)=", rxFromSE(.l)))
      rxTick()
    }
  }
  assign("..adjoint", .ret, envir = model)
  rxProgressStop()
  .ret
}


## Check for good functions for predfn and pkpars and error functions
.goodFns <- c(".GlobalEnv", "package:rxode2", "package:nlmixr")
.checkGood <- function(x) {
  .tmp <- suppressWarnings({
    utils::find(deparse1(substitute(x)))
  })
  if (!identical(.tmp, character())) {
    if (!any(.tmp == .goodFns)) {
      stop(
        sprintf(gettext("'%s' is from '%s' and cannot be used in this context"), deparse1(substitute(x)), .tmp),
        call. = FALSE
      )
    }
  }
}

#' The covariate-interpolation and dose-splitting directives of a model
#'
#' A model rebuilt from its symengine expressions has none of them, and then
#' solves with the default interpolation and the unsplit doses.
#'
#' @param mv model variables
#' @return character vector of the directive lines (`nocb(WT)`,
#'     `splitBolus(depot, depot, central)`), without the closing semicolon
#' @noRd
.rxDirectiveLines <- function(mv) {
  .re <- paste0(
    "^(locf|linear|nocb|midpoint|spline|pchip|",
    "splitBolus|splitInfusion|splitInfusionBolus|splitBolusInfusion)[(]"
  )
  .norm <- strsplit(rxNorm(mv), "\n", fixed = TRUE)[[1]]
  sub(";[[:space:]]*$", "", grep(.re, .norm, value = TRUE))
}

#' Get the state information for the current model
#'
#' @param obj rxode2 model that can take rxModelVars
#' @return character vector of initial preserved states and directives (state),
#'     extra states (statef) and dvid translation information
#'     (dvid). This is used in generating the final rxode2 model.
#' @author Matthew Fidler
#' @noRd
.rxGenFunState <- function(obj) {
  .mv0 <- rxModelVars(obj)
  .curDvid <- .mv0$dvid
  .state0 <- .mv0$state
  if (.rxLinNcmt(.mv0)["numLin"] > 0L) {
    .state0 <- rxStateOde(.mv0)
  }
  if (length(.state0) > 0) {
    .state0 <- paste(paste0("cmt(", .state0, ");\n"), collapse = "")
  } else {
    .state0 <- ""
  }
  .statef <- .mv0$stateExtra
  if (length(.statef) > 0) {
    .statef <- paste0(paste(paste0("\ncmt(", .mv0$stateExtra, ");"), collapse = ""), "\n")
  } else {
    .statef <- ""
  }
  if (length(.curDvid) > 1) {
    .dvidF <- paste0(
      "\ndvid(",
      paste(.curDvid, collapse = ","),
      ");\n"
    )
  } else {
    .dvidF <- ""
  }
  .directive <- .rxDirectiveLines(.mv0)
  if (length(.directive) > 0) {
    .state0 <- paste0(.state0, paste0(.directive, ";\n", collapse = ""))
  }
  return(c(state = .state0, statef = .statef, dvid = .dvidF))
}

.rxFixR <- function(.newmod, addProp) {
  if (!exists("..fixR", envir = .newmod, inherits = FALSE)) {
    if (exists("rx_r_", envir = .newmod, inherits = FALSE)) {
      ## Breaks focei for non-trivial examples
      ## if (!.rxErrEnv$hasAdd) {
      ##   ## Convert abs() to abs1()
      ##   .r <- get("rx_r_", envir = .newmod)
      ##   .r <- paste0("abs1(", rxFromSE(.r), ")")
      ##   .r <- symengine::S(rxToSE(.r))
      ##   assign("rx_r_", .r, envir=.newmod)
      ## }
      if (addProp == "combined1") {
        assign("rx_r_", get("rx_r_", envir = .newmod)^2, envir = .newmod)
      }
      assign("..fixR", TRUE, envir = .newmod)
    }
  }
}

#' Build restore lines for captured adaptive dosing calls
#'
#' @param captures List of capture records from `rxPrune()` attribute `"capturedEvid"`
#' @return Character vector of restore lines, one per captured call
#' @noRd
.restoreAdaptiveDosing <- function(captures) {
  vapply(
    captures,
    function(cap) {
      paste0("if (", cap$capVar, ") { ", cap$original, " }")
    },
    character(1L),
    USE.NAMES = FALSE
  )
}

.rxLoadPrune <- function(
  mod,
  doConst = TRUE,
  promoteLinSens = TRUE,
  fullModel = FALSE,
  addProp = c("combined2", "combined1"),
  pkTime = FALSE,
  timeSwitch = FALSE,
  histName = NULL
) {
  addProp <- match.arg(addProp)
  ## if (fullModel) {
  ##   .malert("pruning branches ({.code if}/{.code else}) of full model...")
  ## } else {
  ##   .malert("pruning branches ({.code if}/{.code else})...")
  ## }
  .pruned <- rxPrune(mod)
  .captures <- attr(.pruned, "capturedEvid")
  .newmod <- rxGetModel(.pruned)
  .hist <- NULL
  if (!is.null(histName)) {
    .hist <- .rxHistName(.newmod, histName)
    .newmod <- .hist$mv
  }
  ## .msuccess("done")
  ## message("Loading into symengine environment...", appendLF=FALSE)
  ## if (fullModel) {
  ##   .malert("loading full model into {.pkg symengine} environment...")
  ## } else {
  ##   .malert("loading into {.pkg symengine} environment...")
  ## }
  .newmod <- rxS(
    .newmod,
    doConst,
    promoteLinSens = promoteLinSens,
    pkTime = pkTime,
    timeSwitch = timeSwitch,
    bindLagged = TRUE
  )
  .newmod$..hist <- .hist$hist
  if (length(.captures) > 0L) {
    .newmod$..capturedEvid <- .captures
    .newmod$..restoreLines <- .restoreAdaptiveDosing(.captures)
  }
  .rxFixR(.newmod, addProp)
  ## .msuccess("done")
  return(.newmod)
}

.rxIsOp <- function(x) {
  (identical(x, quote(`*`)) ||
    identical(x, quote(`**`)) ||
    identical(x, quote(`^`)) ||
    identical(x, quote(`+`)) ||
    identical(x, quote(`-`)) ||
    identical(x, quote(`/`)) ||
    identical(x, quote(`==`)) ||
    identical(x, quote(`!=`)) ||
    identical(x, quote(`>=`)) ||
    identical(x, quote(`<=`)) ||
    identical(x, quote(`<`)) ||
    identical(x, quote(`>`)) ||
    identical(x, quote(`&&`)) ||
    identical(x, quote(`&`)) ||
    identical(x, quote(`||`)) ||
    identical(x, quote(`|`)))
}
## norm <- rxode2("
## d/dt(y)  = dy
## d/dt(dy) = mu*(1-y^2)*dy - y
## ## Initial conditions
## y(0) = 2
## dy(0) = 0
## ## mu
## mu = 1 ## nonstiff; 10 moderately stiff; 1000 stiff
## ")

#' The `..lhs` lines that must come before the ODE lines
#'
#' A variable that lag(), lead() or diff() reads stays a symbol in the
#' differentiated expressions, so the d/dt(), f(), alag(), rate() and dur()
#' lines read it by name.  Its definition (and every line before it) is then
#' written ahead of them; written after them it is a parameter there and a
#' redefinition at its definition, which rxode2 refuses for a lagged variable.
#'
#' @param s symengine environment of the model
#' @param collapse is the model collapsed (the lhs lines are dropped)
#' @return `..lhs` lines up to the last definition of a lagged variable
#' @noRd
.rxLhsLagCut <- function(s, collapse) {
  .lhs <- s$..lhs
  .v <- s$..laggedVars
  if (isTRUE(collapse) || length(.lhs) == 0L || length(.v) == 0L) {
    return(0L)
  }
  .nm <- sub("=.*$", "", .lhs)
  .w <- which(.nm %in% .v | startsWith(.nm, "rx_lagv"))
  if (length(.w) == 0L) 0L else max(.w)
}

.rxLhsPre <- function(s, collapse) {
  .lhs <- s$..lhs
  .lhs[seq_len(.rxLhsLagCut(s, collapse))]
}

.rxLhsPost <- function(s, collapse) {
  if (isTRUE(collapse)) {
    return("")
  }
  .lhs <- s$..lhs
  .lhs[seq_along(.lhs) > .rxLhsLagCut(s, collapse)]
}
