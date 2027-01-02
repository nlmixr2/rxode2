## Event ("jump") sensitivities: build-time index map relating dosing/event
## compartments to sensitivity compartments, plus the symbolic total
## derivatives of the dosing parameters (alag/F/rate/dur) used by the runtime
## jump injection.

#' Resolve the event-sensitivity calculation mode
#'
#' `"jump"` = analytic jump sensitivities, `"fd"` = finite differences (the
#' backward-compatible opt-out), `"both"` = compute both for cross-checking.
#' The default comes from `getOption("rxode2.eventSens")`.
#'
#' @param mode One of `"jump"`, `"fd"`, `"both"`, or `NULL` to use the option.
#' @return The resolved mode string.
#' @noRd
.rxEventSensMode <- function(mode = NULL) {
  if (is.null(mode)) {
    mode <- getOption("rxode2.eventSens", "jump")
  }
  mode <- as.character(mode)[1L]
  if (!mode %in% c("jump", "fd", "both", "fdAll")) {
    stop("'eventSens' must be one of \"jump\", \"fd\", \"both\", or \"fdAll\"", call. = FALSE)
  }
  mode
}

#' Split a first-order sensitivity state name into (state, param)
#'
#' Sensitivity compartments are named `rx__sens_<state>_BY_<param>__`.  Both the
#' state and parameter names may themselves contain underscores, so the split is
#' anchored on the known physical state names (the longest matching prefix) and
#' the `_BY_` separator rather than naive string splitting.
#'
#' @param sens Character vector of sensitivity compartment names.
#' @param states Character vector of physical (non-sensitivity) state names.
#' @return data.frame with columns `sens`, `state`, `param`.  Second- (and
#'   higher-) order sensitivities (two or more `_BY_`) yield `NA` and are dropped
#'   by the caller; they are handled in a later phase.
#' @noRd
.rxEventSensSplit <- function(sens, states) {
  .pre <- "rx__sens_"
  .core <- sub("__$", "", sub(paste0("^", .pre), "", sens))
  ## order states longest-first so e.g. a state named "central_x" wins over
  ## "central" when both exist.
  .states <- states[order(nchar(states), decreasing = TRUE)]
  .state <- rep(NA_character_, length(.core))
  .param <- rep(NA_character_, length(.core))
  for (.i in seq_along(.core)) {
    for (.s in .states) {
      .head <- paste0(.s, "_BY_")
      if (startsWith(.core[.i], .head)) {
        .rest <- substring(.core[.i], nchar(.head) + 1L)
        ## first-order only: the remainder must not contain another `_BY_`
        if (!grepl("_BY_", .rest, fixed = TRUE)) {
          .state[.i] <- .s
          .param[.i] <- .rest
        }
        break
      }
    }
  }
  data.frame(sens = sens, state = .state, param = .param, stringsAsFactors = FALSE)
}

#' Eta tangent states of an adjoint's forward model that jump like sensitivities
#'
#' The forward model of a seeded adjoint carries `dx/deta` as ordinary states
#' named `rx_as_<state>_<eta>`.  Without dosing modifiers or split copies of
#' their own they are first-order sensitivities, and the event jumps of
#' `eventSens = "jump"` move them.
#'
#' @param states ODE state names
#' @param params model parameter names
#' @param text normalized model text
#' @return data.frame `(sens, state, param)`, `NULL` when there are none
#' @noRd
.rxEventSensTangents <- function(states, params, text) {
  .as <- states[startsWith(states, "rx_as_")]
  if (length(.as) == 0L || grepl("(^|\n)\\s*(split[A-Za-z]+\\(|(f|alag|lag|rate|dur)\\(\\s*rx_as_)", text)) {
    return(NULL)
  }
  # names with "_" read as the C side reads them (sensBaseDe()): the longest state that fits
  .st <- setdiff(states, c(.as, states[startsWith(states, "rx__sens_")]))
  .st <- .st[order(nchar(.st), decreasing = TRUE)]
  .core <- substring(.as, 7L)
  .state <- vapply(.core, function(.n) .st[startsWith(.n, paste0(.st, "_"))][1L], character(1), USE.NAMES = FALSE)
  .param <- substring(.core, nchar(.state) + 2L)
  if (anyNA(.state) || !all(.param %in% params)) {
    return(NULL)
  }
  data.frame(sens = .as, state = .state, param = .param, stringsAsFactors = FALSE)
}

#' Split a second-order sensitivity state name into (state, p, q)
#'
#' Second-order sensitivity compartments are named
#' `rx__sens_<state>_BY_<p>_BY_<q>__`.  Anchored on the known physical state
#' names (longest match) and the two `_BY_` separators; parameter names never
#' contain `_BY_`, so the remainder splits cleanly into `(p, q)`.
#'
#' @param sens Character vector of sensitivity compartment names.
#' @param states Character vector of physical (non-sensitivity) state names.
#' @return data.frame(sens, state, p, q); first-order names (one `_BY_`) and
#'   non-matches yield `NA` and are dropped by the caller.
#' @noRd
.rxEventSensSplit2 <- function(sens, states) {
  .pre <- "rx__sens_"
  .core <- sub("__$", "", sub(paste0("^", .pre), "", sens))
  .states <- states[order(nchar(states), decreasing = TRUE)]
  .state <- rep(NA_character_, length(.core))
  .p <- rep(NA_character_, length(.core))
  .q <- rep(NA_character_, length(.core))
  for (.i in seq_along(.core)) {
    for (.s in .states) {
      .head <- paste0(.s, "_BY_")
      if (startsWith(.core[.i], .head)) {
        .rest <- substring(.core[.i], nchar(.head) + 1L)
        .parts <- strsplit(.rest, "_BY_", fixed = TRUE)[[1]]
        ## second-order only: exactly two parts (p, q)
        if (length(.parts) == 2L) {
          .state[.i] <- .s
          .p[.i] <- .parts[1]
          .q[.i] <- .parts[2]
        }
        break
      }
    }
  }
  data.frame(sens = sens, state = .state, p = .p, q = .q, stringsAsFactors = FALSE)
}

#' Split a third-order sensitivity state name into (state, p, q, r)
#'
#' Third-order sensitivity compartments are named
#' `rx__sens_<state>_BY_<p>_BY_<q>_BY_<r>__` (`rxExpandSens3_`).
#' Anchored the same way as `.rxEventSensSplit2()`.
#'
#' @param sens Character vector of sensitivity compartment names.
#' @param states Character vector of physical (non-sensitivity) state names.
#' @return data.frame(sens, state, p, q, r); non-third-order names (not
#'   exactly three `_BY_` segments) yield `NA` and are dropped by the caller.
#' @noRd
.rxEventSensSplit3 <- function(sens, states) {
  .pre <- "rx__sens_"
  .core <- sub("__$", "", sub(paste0("^", .pre), "", sens))
  .states <- states[order(nchar(states), decreasing = TRUE)]
  .state <- rep(NA_character_, length(.core))
  .p <- rep(NA_character_, length(.core))
  .q <- rep(NA_character_, length(.core))
  .r <- rep(NA_character_, length(.core))
  for (.i in seq_along(.core)) {
    for (.s in .states) {
      .head <- paste0(.s, "_BY_")
      if (startsWith(.core[.i], .head)) {
        .rest <- substring(.core[.i], nchar(.head) + 1L)
        .parts <- strsplit(.rest, "_BY_", fixed = TRUE)[[1]]
        ## third-order only: exactly three parts (p, q, r)
        if (length(.parts) == 3L) {
          .state[.i] <- .s
          .p[.i] <- .parts[1]
          .q[.i] <- .parts[2]
          .r[.i] <- .parts[3]
        }
        break
      }
    }
  }
  data.frame(sens = sens, state = .state, p = .p, q = .q, r = .r, stringsAsFactors = FALSE)
}

#' Build the event-sensitivity index map for a model
#'
#' Relates each dosing/event compartment to the first-order sensitivity
#' compartments that its events must jump.  Pure model-vars bookkeeping.
#'
#' @param obj Anything `rxModelVars()` accepts (rxUi, rxode2, modelVars).
#' @return A list with:
#'   * `states`     -- physical (non-sensitivity) state names, in compartment order.
#'   * `nState`     -- number of physical states.
#'   * `stateCmt`   -- named integer: physical state -> 1-based compartment index.
#'   * `sensParams` -- parameters the first-order sensitivities are taken wrt.
#'   * `map`        -- data.frame(state, param, stateCmt, sensCmt): for each
#'                     (physical state, sensitivity parameter) the 1-based
#'                     compartment of `rx__sens_<state>_BY_<param>__`.
#'   * `lagCmt`/`fCmt`/`rateCmt`/`durCmt` -- 1-based compartments carrying a
#'                     modeled alag/F/rate/dur (the event compartments).
#'   Returns `NULL` when the model has no first-order sensitivity compartments.
#' @noRd
.rxEventSensMap <- function(obj) {
  .mv <- rxModelVars(obj)
  .sens <- .mv$sens
  .states <- .mv$normal.state
  .tan <- if (length(.sens) == 0L) .rxEventSensTangents(.states, .mv$params, .mv$model[["normModel"]])
  if (length(.sens) == 0L && is.null(.tan)) {
    return(NULL)
  }
  .ord <- .mv$stateOrd
  .split <- if (is.null(.tan)) .rxEventSensSplit(.sens, .states) else .tan
  .split <- .split[!is.na(.split$state), , drop = FALSE]
  if (nrow(.split) == 0L) {
    return(NULL)
  }
  .split$sensCmt <- unname(.ord[.split$sens])
  .split$stateCmt <- unname(.ord[.split$state])
  .sensParams <- unique(.split$param)
  ## Only states with sensitivity compartments count: the runtime jump formula
  ## needs a contiguous block of exactly nState states starting at index 0.
  .statesWithSens <- unique(.split$state)
  ## Preserve compartment ordering from .map$stateCmt (ascending).
  .statesWithSens <- .statesWithSens[order(unname(.ord[.statesWithSens]))]
  .map <- .split[, c("state", "param", "stateCmt", "sensCmt"), drop = FALSE]
  .map <- .map[order(.map$param, .map$stateCmt), , drop = FALSE]
  rownames(.map) <- NULL
  ## Second-order sensitivity compartments (Hessian path), if present.
  .split2 <- .rxEventSensSplit2(.sens, .states)
  .split2 <- .split2[!is.na(.split2$state), , drop = FALSE]
  .map2 <- NULL
  if (nrow(.split2) > 0L) {
    .split2$sensCmt <- unname(.ord[.split2$sens])
    .split2$stateCmt <- unname(.ord[.split2$state])
    .map2 <- .split2[, c("state", "p", "q", "stateCmt", "sensCmt"), drop = FALSE]
    ## Deliberately NOT re-sorted: .rxEventSensCLines() recovers each
    ## parameter's ordinal position in calcSens/calcSens2 from
    ## unique(.map2$p)/unique(.map2$q) first-occurrence order, which must stay
    ## the compiled rxExpandSens2_ layout order; re-sorting writes 2nd-order
    ## jump values into the wrong compartment.
    rownames(.map2) <- NULL
  }
  ## Third-order compartments: same deliberately-unsorted-row-order
  ## requirement as .map2 (.pIdx/.qIdx/.rIdx use first-occurrence order).
  .split3 <- .rxEventSensSplit3(.sens, .states)
  .split3 <- .split3[!is.na(.split3$state), , drop = FALSE]
  .map3 <- NULL
  if (nrow(.split3) > 0L) {
    .split3$sensCmt <- unname(.ord[.split3$sens])
    .split3$stateCmt <- unname(.ord[.split3$state])
    .map3 <- .split3[, c("state", "p", "q", "r", "stateCmt", "sensCmt"), drop = FALSE]
    rownames(.map3) <- NULL
  }
  ## event compartments: those carrying a modeled alag/F/rate/dur
  ## (mv$alag plus stateProp bit flags; see .rxEventSensProp)
  .prop <- .rxEventSensProp(.mv)
  ## Only physical states: a delay() model puts alag()/f() on its sensitivity
  ## compartments, which the runtime would index as states.
  .phys <- unname(.ord[.statesWithSens])
  .prop <- lapply(.prop, function(.c) .c[.c %in% .phys])
  list(
    states = .statesWithSens,
    nState = length(.statesWithSens),
    stateCmt = stats::setNames(unname(.ord[.statesWithSens]), .statesWithSens),
    sensParams = .sensParams,
    map = .map,
    map2 = .map2,
    map3 = .map3,
    lagCmt = .prop$lagCmt,
    fCmt = .prop$fCmt,
    rateCmt = .prop$rateCmt,
    durCmt = .prop$durCmt
  )
}

#' Detect an ODE compartment name colliding with a linCmt() reserved name
#'
#' An explicit `d/dt()` on a linCmt()-reserved compartment name
#' (depot/central/peripheralN) conflates the ODE and linCmt compartments -- the
#' ODE state loses its sensitivity expansion (its `rx__sens_<state>_BY_*`
#' compartment is never generated), so both the continuous sensitivity ODE and
#' the analytic jump come out wrong.
#'
#' @param obj Anything `rxModelVars()`/`rxNorm()` accepts.
#' @return character vector of colliding compartment names (empty when none).
#' @noRd
.rxLinCmtNameCollision <- function(obj) {
  .mv <- rxModelVars(obj)
  if (.rxLinNcmt(.mv)["numLin"] <= 0L) {
    return(character(0))
  }
  .reservedPhys <- grep("^rx__sens_", .rxLinCmt(.mv), value = TRUE, invert = TRUE)
  if (length(.reservedPhys) == 0L) {
    return(character(0))
  }
  .norm <- rxNorm(obj)
  .reservedPhys[vapply(
    .reservedPhys,
    function(.nm) {
      grepl(paste0("d/dt(", .nm, ")"), .norm, fixed = TRUE)
    },
    logical(1)
  )]
}

#' ODE (non-linCmt) physical states of a model
#'
#' The linCmt() compartments are identified by NAME (`.rxLinCmt()`); everything
#' else in `normal.state` is an ordinary ODE state.
#'
#' @param mv A model-vars list.
#' @return character vector of ODE state names (possibly empty).
#' @noRd
.rxEventSensOdeStates <- function(mv) {
  setdiff(mv$normal.state, c(.rxLinCmt(mv), .rxLinCarry(mv$normal.state)))
}

#' Does the jump map match the compartment layout the runtime assumes?
#'
#' `handle_evid()` addresses the first-order sensitivity compartment of
#' (state `k`, param `p`) as `nState + p*nState + k` (0-based), i.e. the ODE
#' states are the leading `nState` compartments and their sensitivity
#' compartments follow as one param-major block.  `.rxEventSensMap()` carries
#' the TRUE compartment indices, so check them rather than assume.
#'
#' @param states ODE state names, in map order.
#' @param sensParams Sensitivity parameter names, in map order.
#' @param map1 First-order map rows (columns `state`, `param`, `stateCmt`,
#'   `sensCmt`).
#' @return `TRUE` when the true indices match the assumed layout.
#' @noRd
.rxEventSensLayoutOk <- function(states, sensParams, map1) {
  .ns <- length(states)
  if (.ns == 0L || length(sensParams) == 0L) {
    return(FALSE)
  }
  ## every (state, param) pair must be present exactly once
  if (nrow(map1) != .ns * length(sensParams)) {
    return(FALSE)
  }
  .k <- match(map1$state, states)
  .p <- match(map1$param, sensParams)
  if (anyNA(.k) || anyNA(.p)) {
    return(FALSE)
  }
  ## the states themselves must be compartments 1..nState (`cmt < nState` is
  ## how the runtime decides a dosed compartment is one of them)
  if (!identical(as.integer(map1$stateCmt), as.integer(.k))) {
    return(FALSE)
  }
  identical(as.integer(map1$sensCmt), as.integer(.ns + (.p - 1L) * .ns + .k))
}

#' Does the 2nd/3rd-order map match the grid layout the runtime assumes?
#'
#' `handle_evid()` zeroes (replace) or scales (multiply) the 2nd-order
#' compartment of (state k, p, q) at `nState*(1 + nParam) + k + nState*(p +
#' q*nParam)` (0-based; 3rd order one block further on).  A symmetric
#' `.rxSens()` build keeps only p <= q, so that addressing points at other
#' states.
#'
#' @param ns number of ODE states, in map order 1..ns.
#' @param sensParams first-order sensitivity parameters, in map order.
#' @param map2,map3 2nd/3rd-order map rows, or `NULL`.
#' @return `TRUE` when every row sits where the runtime looks for it.
#' @noRd
.rxEventSensLayoutHiOk <- function(ns, sensParams, map2, map3) {
  .np <- length(sensParams)
  .off <- ns * (1L + .np)
  .np2 <- 0L
  if (!is.null(map2) && nrow(map2) > 0L) {
    .q2 <- unique(map2$q)
    .np2 <- length(.q2)
    if (nrow(map2) != ns * .np * .np2) {
      return(FALSE)
    }
    .c <- .off +
      map2$stateCmt +
      ns *
        ((match(map2$p, sensParams) - 1L) +
          (match(map2$q, .q2) - 1L) * .np)
    if (anyNA(.c) || !identical(as.integer(map2$sensCmt), as.integer(.c))) return(FALSE)
  }
  if (!is.null(map3) && nrow(map3) > 0L) {
    if (.np2 == 0L) {
      return(FALSE)
    }
    .q2 <- unique(map2$q)
    .r3 <- unique(map3$r)
    .np3 <- length(.r3)
    if (nrow(map3) != ns * .np * .np2 * .np3) {
      return(FALSE)
    }
    .c <- .off +
      ns * .np * .np2 +
      map3$stateCmt +
      ns *
        ((match(map3$p, sensParams) - 1L) +
          .np * (match(map3$q, .q2) - 1L) +
          .np * .np2 * (match(map3$r, .r3) - 1L))
    if (anyNA(.c) || !identical(as.integer(map3$sensCmt), as.integer(.c))) return(FALSE)
  }
  TRUE
}

#' Is a 2nd-order map a symmetric (unordered pair) build?
#'
#' @param map2 2nd-order map rows, or `NULL`.
#' @param ns number of states.
#' @return `TRUE` for `q(q+1)/2` pairs per state over one parameter set (and the
#'   pairs of every further first parameter with each second one).
#' @noRd
.rxEventSensSymmetric2 <- function(map2, ns) {
  if (is.null(map2) || nrow(map2) == 0L) {
    return(FALSE)
  }
  .q <- unique(map2$q)
  .np <- length(unique(map2$p))
  .K <- length(.q)
  all(.q %in% map2$p) && nrow(map2) == ns * (.K * (.K + 1L) %/% 2L + (.np - .K) * .K)
}
#' Jump map for a pruned sensitivity layout
#'
#' `.rxSens(prune = TRUE)` drops structurally zero sensitivity states, so the
#' dense `nState + p*nState + k` addressing fails.  Without a modeled
#' alag/F/rate/dur or mtime() (whose models keep the first order dense, see
#' `.rxSensDrop()`), that leaves replace (S = 0),
#' multiply (S *= alpha) and compartment off (S = S(0)) as the only nonzero
#' jumps; each acts on every sensitivity compartment of the event's state, so
#' the runtime only needs that list per state.  An absent (pruned) sensitivity
#' is identically zero and stays zero under all three.
#'
#' @param mv Model vars.
#' @param map `.rxEventSensMap()` result.
#' @param states ODE state names; must be compartments 1..nState.
#' @return `map` restricted to `states` with `pruned = list(off, cmt)` (CSR by
#'   state, 0-based compartments, every order), or `NULL` when not addressable.
#' @noRd
.rxEventSensPrunedMap <- function(mv, map, states) {
  ## compartment numbers: mv$state is in compartment order (stateOrd is not)
  .ord <- stats::setNames(seq_along(mv$state), mv$state)
  .ns <- length(states)
  if (.ns == 0L || anyNA(.ord[states]) || !identical(unname(.ord[states]), seq_len(.ns))) {
    return(NULL)
  }
  # (state, param) jumps (modeled alag/F/rate/dur, an mtime() switch, a threshold
  # on the dose clock) need the dense layout
  if (
    length(unlist(.rxEventSensProp(mv))) ||
      isTRUE(as.integer(mv$nMtime) > 0L) ||
      grepl("rx_tswc_", mv$model["normModel"], fixed = TRUE)
  ) {
    return(NULL)
  }
  .lin <- .rxLinCmt(mv)
  .sens <- setdiff(mv$sens, .lin)
  .long <- states[order(nchar(states), decreasing = TRUE)]
  .st <- vapply(
    .sens,
    function(.s) {
      .h <- .long[startsWith(.s, paste0("rx__sens_", .long, "_BY_"))]
      if (length(.h)) .h[1] else NA_character_
    },
    character(1),
    USE.NAMES = FALSE
  )
  .cmt <- unname(.ord[.sens])
  if (anyNA(.st) || anyNA(.cmt) || any(.cmt <= .ns)) {
    return(NULL)
  }
  .k <- match(.st, states)
  .o <- order(.k, .cmt)
  .m1 <- map$map[map$map$state %in% states, , drop = FALSE]
  .sp <- map$sensParams[map$sensParams %in% .m1$param]
  .f <- function(m) {
    if (is.null(m) || nrow(m) == 0L) {
      return(NULL)
    }
    m <- m[m$state %in% states & m$p %in% .sp, , drop = FALSE]
    if (nrow(m) == 0L) NULL else m
  }
  list(
    states = states,
    nState = .ns,
    stateCmt = stats::setNames(seq_len(.ns), states),
    sensParams = .sp,
    map = .m1,
    map2 = .f(map$map2),
    map3 = .f(map$map3),
    lagCmt = integer(0),
    fCmt = integer(0),
    rateCmt = integer(0),
    durCmt = integer(0),
    pruned = list(
      off = c(0L, cumsum(tabulate(.k, nbins = .ns))),
      cmt = as.integer(.cmt[.o] - 1L)
    )
  )
}

# The layout of a symmetric (each unordered pair stored once; `vars2` possibly a subset of
# the first-order parameters) second-order block, for the jump code: c(kept pairs per state,
# then for every (p in calcSens, q in calcSens2) p-outer/q-inner the kept pair's ordinal, -1
# for a dropped pair), the sensitivity compartment of (state k, pair) being
# nState * (1 + np) + nState * ordinal + k.  A pruned second-order block (first order
# dense, .rxSensDrop()) gives list(that table, its map; see .rxEventSensSymLayoutPruned()).
# NULL for the full grid or any layout where a dropped pair's mirror is not kept (the
# jumps address the pair a mirror shares).
.rxEventSensSymLayout <- function(map, states, sensParams) {
  .m2 <- map$map2
  .np <- length(sensParams)
  .ns <- length(states)
  if (is.null(.m2) || !is.null(map$map3) || !is.null(map$pruned) || .np < 1L) {
    return(NULL)
  }
  .ret <- .rxEventSensSymLayoutStride(.m2, states, sensParams)
  if (is.null(.ret) && (.rxSensMap2Pruned(.m2, states) || .rxSensMap2After(.m2, states, sensParams))) {
    .ret <- .rxEventSensSymLayoutPruned(.m2, states, sensParams)
  }
  .ret
}

# Does a second-order map keep different pairs for different states (a pruned build)?
.rxSensMap2Pruned <- function(m2, states) {
  .key <- vapply(
    split(paste(m2$p, m2$q), factor(m2$state, levels = states)),
    function(.x) paste(sort(.x), collapse = " "),
    character(1)
  )
  any(.key != .key[1L])
}

# Is it a symmetric second-order block (the pairs of the first parameters with all, each stored once) that other states
# separate from the first-order one?
.rxSensMap2After <- function(m2, states, sensParams) {
  .q <- unique(m2$q)
  .key <- vapply(
    split(m2, seq_len(nrow(m2))),
    function(.x) paste(.x$state, paste(sort(c(.x$p, .x$q)), collapse = " ")),
    ""
  )
  min(m2$sensCmt) > length(states) * (1L + length(sensParams)) + 1L &&
    all(.q %in% sensParams) &&
    !anyDuplicated(.key) &&
    nrow(m2) == length(states) * (length(.q) * length(sensParams) - length(.q) * (length(.q) - 1L) / 2)
}

# The pruned second-order layout: list(c(kept pairs, table), map), the table as in
# .rxEventSensSymLayout() over the pairs keeping any state (-1: no state kept, or a
# dropped mirror), the map giving, at ordinal * nState + k, the 0-based compartment of
# (pair, state k) or -1 for a pruned state.  An absent pair or state is zero and stays
# zero under every jump (.rxSensDrop() keeps every row an event moves).
.rxEventSensSymLayoutPruned <- function(m2, states, sensParams) {
  .np <- length(sensParams)
  .ns <- length(states)
  .p <- match(m2$p, sensParams)
  .qn <- unique(m2$q)
  .k <- match(m2$state, states) - 1L
  .c <- as.integer(m2$sensCmt) - 1L
  if (anyNA(.p) || anyNA(.k) || anyNA(.c) || any(.c < .ns * (1L + .np)) || anyDuplicated(.c)) {
    return(NULL)
  }
  .pq <- (.p - 1L) * length(.qn) + match(m2$q, .qn)
  if (anyDuplicated(paste(.pq, .k))) {
    return(NULL)
  }
  .u <- unique(.pq)
  .tab <- rep(-1L, .np * length(.qn))
  .tab[.u] <- seq_along(.u) - 1L
  .i2 <- rep(-1L, length(.u) * .ns)
  .i2[(match(.pq, .u) - 1L) * .ns + .k + 1L] <- .c
  list(c(length(.u), .tab), .i2)
}

# The stride layout of .rxEventSensSymLayout(): every state keeps the same pairs.
.rxEventSensSymLayoutStride <- function(m2, states, sensParams) {
  .np <- length(sensParams)
  .ns <- length(states)
  .p <- match(m2$p, sensParams)
  .qn <- unique(m2$q)
  .q <- match(m2$q, .qn)
  .k <- match(m2$state, states) - 1L
  if (anyNA(.p) || anyNA(.q) || anyNA(.k)) {
    return(NULL)
  }
  .np2 <- length(.qn)
  .o <- (as.integer(m2$sensCmt) - 1L - .ns * (1L + .np) - .k) / .ns
  .n <- nrow(m2) / .ns
  if (anyNA(.o) || any(.o != round(.o)) || .n != round(.n) || .n >= .np * .np2) {
    return(NULL)
  }
  .tab <- rep(-1L, .np * .np2)
  .tab[(.p - 1L) * .np2 + .q] <- as.integer(.o)
  .pairs <- sum(.tab >= 0L)
  .mir <- match(.qn, sensParams)
  ## every state carries the same pairs at the same ordinals; each dropped pair has its mirror kept
  .ok <- .pairs == .n &&
    min(.o) >= 0L &&
    max(.o) == .n - 1L &&
    all(.tab[(.p - 1L) * .np2 + .q] == .o) &&
    !anyDuplicated(paste(.k, .o)) &&
    !anyNA(.mir)
  if (.ok && .rxEventSensMirrorsKept(.tab, sensParams, .qn, .mir)) c(as.integer(.n), .tab) else NULL
}

# Is every dropped pair's mirror kept in the symmetric-pair table `tab`?
.rxEventSensMirrorsKept <- function(tab, sensParams, qn, mir) {
  .np2 <- length(qn)
  for (.i in seq_along(sensParams)) {
    .jj <- match(sensParams[.i], qn)
    for (.j in seq_len(.np2)) {
      if (tab[(.i - 1L) * .np2 + .j] < 0L && (is.na(.jj) || tab[(mir[.j] - 1L) * .np2 + .jj] < 0L)) {
        return(FALSE)
      }
    }
  }
  TRUE
}

#' Restrict jump sensitivities to ODE states for mixed ODE+linCmt models
#'
#' For pure linCmt models (no ODE states), event sensitivities are handled by the
#' finite-difference linCmt path, so jump metadata is disabled (`NULL`).  For
#' mixed models, keep only ODE-scoped states/parameters in the jump map.
#'
#' @param obj Model object accepted by `rxModelVars()`.
#' @param map `.rxEventSensMap(obj)` result.
#' @return Filtered map list, or `NULL` when jump should be disabled.
#' @noRd
.rxEventSensFilterMap <- function(obj, map) {
  .mv <- rxModelVars(obj)
  .lin <- .rxLinNcmt(.mv)
  if (.lin["numLin"] <= 0L) {
    if (!.rxEventSensLayoutOk(map$states, map$sensParams, map$map)) {
      return(.rxEventSensPrunedMap(.mv, map, .mv$normal.state))
    }
    ## a symmetric 2nd/3rd-order build: the per-state jump list covers every
    ## order; without it the dense 2nd/3rd-order addressing would be wrong.
    ## indLin/matExp models use their own (calcJac) 2nd/3rd-order layout.
    if (
      length(.mv$indLin) == 0L &&
        !.rxEventSensLayoutHiOk(map$nState, map$sensParams, map$map2, map$map3)
    ) {
      .pr <- .rxEventSensPrunedMap(.mv, map, .mv$normal.state)
      if (
        !is.null(.pr) ||
          (.rxEventSensSymmetric2(map$map2, map$nState) &&
            is.null(.rxEventSensSymLayout(map, map$states, map$sensParams)))
      ) {
        return(.pr)
      }
    }
    return(map)
  }
  ## Defensive: a linCmt reserved-name collision (see .rxLinCmtNameCollision)
  ## yields silently-incorrect sensitivities; disable jump.  (Such models
  ## downgrade to FD upstream via .rxEventSensEffectiveMode, so this is a guard
  ## for any path that still reaches here.)
  if (length(.rxLinCmtNameCollision(obj)) > 0L) {
    return(NULL)
  }
  .odeStates <- .rxEventSensOdeStates(.mv)
  ## Pure linCmt: no ODE compartment can carry an analytic jump.
  if (length(.odeStates) == 0L) {
    return(NULL)
  }
  .stateCmt <- unname(map$stateCmt[.odeStates])
  ## The jump runtime assumes ODE states are the leading contiguous block
  ## [1..nState]. If not, keep behavior safe by disabling jump for this model.
  ## A fully pruned ODE state has no entry; the per-state jump list covers it.
  if (anyNA(.stateCmt) || !identical(.stateCmt, seq_along(.stateCmt))) {
    return(.rxEventSensPrunedMap(.mv, map, .odeStates))
  }
  .map1 <- map$map[map$map$state %in% .odeStates, , drop = FALSE]
  if (nrow(.map1) == 0L) {
    return(NULL)
  }
  ## Keep `map$sensParams`' order: it is the order of the sensitivity
  ## COMPARTMENTS, which is what the runtime addresses with (nState + p*nState
  ## + k) and what `.rxEventSensCLines()` builds its parameter index from.
  ## `map$map` is sorted by parameter NAME, so taking the order from it put a
  ## multi-parameter model's jump values in the wrong compartment.
  .sensParams <- map$sensParams[map$sensParams %in% .map1$param]
  ## The linCmt() block sits after the ODE states and their sensitivity
  ## compartments, so the assumed (nState + p*nState + k) addressing still has
  ## to hold for the ODE part; verify against the true indices.
  if (!.rxEventSensLayoutOk(.odeStates, .sensParams, .map1)) {
    return(.rxEventSensPrunedMap(.mv, map, .odeStates))
  }
  .map2 <- map$map2
  if (!is.null(.map2) && nrow(.map2) > 0L) {
    .map2 <- .map2[
      .map2$state %in% .odeStates & .map2$p %in% .sensParams,
      ,
      drop = FALSE
    ]
    if (nrow(.map2) == 0L) .map2 <- NULL
  }
  .map3 <- map$map3
  if (!is.null(.map3) && nrow(.map3) > 0L) {
    .map3 <- .map3[
      .map3$state %in% .odeStates & .map3$p %in% .sensParams,
      ,
      drop = FALSE
    ]
    if (nrow(.map3) == 0L) .map3 <- NULL
  }
  if (
    length(.mv$indLin) == 0L &&
      !.rxEventSensLayoutHiOk(length(.odeStates), .sensParams, .map2, .map3)
  ) {
    .pr <- .rxEventSensPrunedMap(.mv, map, .odeStates)
    if (
      !is.null(.pr) ||
        (.rxEventSensSymmetric2(.map2, length(.odeStates)) &&
          is.null(.rxEventSensSymLayout(list(map2 = .map2, map3 = .map3), .odeStates, .sensParams)))
    ) {
      return(.pr)
    }
  }
  list(
    states = .odeStates,
    nState = length(.odeStates),
    stateCmt = stats::setNames(seq_along(.odeStates), .odeStates),
    sensParams = .sensParams,
    map = .map1,
    map2 = .map2,
    map3 = .map3,
    lagCmt = map$lagCmt[map$lagCmt %in% .stateCmt],
    fCmt = map$fCmt[map$fCmt %in% .stateCmt],
    rateCmt = map$rateCmt[map$rateCmt %in% .stateCmt],
    durCmt = map$durCmt[map$durCmt %in% .stateCmt]
  )
}

#' Resolve effective event-sensitivity mode for linCmt-containing models
#'
#' `fdAll` is the explicit full finite-difference fallback.  A linCmt() model
#' downgrades to `fd` only when the analytic jump cannot cover it -- no ODE
#' compartment to jump, a linCmt reserved-name collision, or a modeled
#' alag/F/rate/dur on a linCmt() compartment itself (nlmixr2/rxode2#1119 part
#' B, not implemented); the requested mode is honored otherwise.
#'
#' @param requested Requested mode from `.rxEventSensMode()`.
#' @param obj Parsed model vars (or anything `rxModelVars()` accepts).
#' @return Effective mode string (`jump`, `fd`, or `both`).
#' @noRd
.rxEventSensEffectiveMode <- function(requested, obj) {
  if (identical(requested, "fdAll") || identical(requested, "fd")) {
    return("fd")
  }
  .mv <- rxModelVars(obj)
  if (.rxLinNcmt(.mv)["numLin"] <= 0L) {
    return(requested)
  }
  ## Mixed ODE+linCmt(): the ODE compartments keep the analytic jump (their
  ## sensitivity compartments are ordinary solved states; the linCmt() block
  ## sits after them and is untouched by the injection).
  if (length(.rxEventSensOdeStates(.mv)) == 0L) {
    return("fd")
  }
  ## A d/dt() on a linCmt()-reserved name conflates the two compartments, so
  ## the ODE state never gets its sensitivity expansion.
  if (length(.rxLinCmtNameCollision(obj)) > 0L) {
    return("fd")
  }
  ## The moving-boundary jump for a modeled alag()/f()/rate()/dur() on a
  ## linCmt() COMPARTMENT is not implemented: linCmt amounts and their
  ## sensitivities are recomputed from linCmt's own analytic solution every
  ## step, so a jump written into them is overwritten.  Fall back to finite
  ## differences for the whole model rather than report a partial answer.
  .linCmt <- unname(.mv$stateOrd[.rxLinCmt(.mv)])
  .prop <- .rxEventSensProp(.mv)
  .eventCmt <- unique(c(.prop$lagCmt, .prop$fCmt, .prop$rateCmt, .prop$durCmt))
  if (any(.eventCmt %in% .linCmt[!is.na(.linCmt)])) {
    return("fd")
  }
  requested
}

#' The record resets of an `eventSens = "fd"` model
#'
#' Finite differences stand for the dose-parameter jumps, but a replace, multiply or turn-off record also acts on the
#' sensitivity compartments of its state (0, times alpha, back to the initial value), which differences of the dose
#' parameters do not give.
#'
#' @param obj parsed model
#' @return `list(off, cmt)` (0-based sensitivity compartments `cmt[off[k] + 1]`... of ODE state `k`), or `NULL` when
#'   the model has no ODE sensitivities or its ODE states are not the leading compartments
#' @noRd
.rxEventSensReset <- function(obj) {
  .mv <- rxModelVars(obj)
  .lin <- .rxLinCmt(.mv)
  .sens <- setdiff(.mv$sens, .lin)
  .states <- setdiff(.mv$state, c(.mv$sens, .lin))
  .ns <- length(.states)
  if (length(.sens) == 0L || .ns == 0L || !identical(.mv$state[seq_len(.ns)], .states)) {
    return(NULL)
  }
  .long <- .states[order(nchar(.states), decreasing = TRUE)]
  .k <- vapply(
    .sens,
    function(.s) match(.long[startsWith(.s, paste0("rx__sens_", .long, "_BY_"))][1], .states),
    integer(1),
    USE.NAMES = FALSE
  )
  if (anyNA(.k)) {
    return(NULL)
  }
  .cmt <- match(.sens, .mv$state) - 1L
  list(off = c(0L, cumsum(tabulate(.k, nbins = .ns))), cmt = as.integer(.cmt[order(.k, .cmt)]))
}

#' Install (or turn off) the runtime for a model without jump sensitivities
#'
#' @param object model, with `eventSensReset` for an `eventSens = "fd"` sensitivity model
#' @param load `TRUE` also binds the runtime to this model, as [rxEventSensLoadModel()] does
#' @return `TRUE` when the record resets were installed
#' @noRd
.rxEventSensInstallReset <- function(object, load = FALSE) {
  .r <- tryCatch(object$eventSensReset, error = function(e) NULL)
  if (is.null(.r)) {
    return(FALSE)
  }
  .trans <- rxModelVars(object)$trans
  .Call(`_rxode2_eventSensSetPruned`, .trans[3], as.integer(.r$off), as.integer(.r$cmt), NULL)
  .dims <- list(2L, length(.r$off) - 1L, 0L, 0L, 0L, 0L)
  if (load) {
    do.call(.Call, c(list(`_rxode2_eventSensLoadFull`, .trans), .dims))
  } else {
    do.call(.Call, c(list(`_rxode2_eventSensSetDims`), .dims))
  }
  TRUE
}

#' Downgrade to `fd` when the jump map cannot be built for this model
#'
#' `.rxEventSensFilterMap()` rejects a model whose compartment layout does not
#' match what the runtime jump injection addresses.  Record that as `fd` so the
#' model falls back to the finite-difference event path instead of ending up
#' with neither.  Models with no sensitivity compartments at all keep the
#' requested mode (there is nothing to jump).
#'
#' @param mode Mode from `.rxEventSensEffectiveMode()`.
#' @param obj Built model (rxUi, rxode2, modelVars).
#' @return Effective mode string.
#' @noRd
.rxEventSensModeForMap <- function(mode, obj) {
  if (identical(mode, "fd")) {
    return("fd")
  }
  .map <- .rxEventSensMap(obj)
  if (is.null(.map)) {
    return(mode)
  }
  if (is.null(.rxEventSensFilterMap(obj, .map))) {
    return("fd")
  }
  .lag <- .rxEventSensStateLag(obj, .map)
  if (.lag) {
    warning(
      "event sensitivities: alag(",
      attr(.lag, "cmt"),
      ") depends on a state or a delay() and the moving-time jump cannot serve it, so the sensitivities ",
      "of this model do not include the effect of alag()/f()/rate()/dur() at the doses",
      call. = FALSE
    )
    return("fd")
  }
  mode
}

#' Does a modeled alag() depend on the states in a way the jump cannot serve?
#'
#' A state-dependent lag is read at the dose's own time (or the initial state).
#' The solve keeps the state of that read, and the derivatives of alag() read
#' it again at the arrival (rxEsLag()), so d(alag)/dp has the sensitivities at
#' the time the lag was read.  Not served (so the model uses "fd"): third
#' order; an f() of that compartment that reads the time, a covariate or the
#' history, whose rows move with the lag at the arrival's state; and a delay()
#' in alag() whose duration reads a state, or at an order the jump refuses for
#' the right-hand side.
#'
#' @param obj rxode2 model (or model variables)
#' @param map result of `.rxEventSensMap(obj)`
#' @return `TRUE` (attribute `cmt`: the lagged state) when the jump cannot serve a modeled alag()
#' @author Matthew L. Fidler
#' @noRd
.rxEventSensStateLag <- function(obj, map) {
  if (length(map$lagCmt) == 0L) {
    return(FALSE)
  }
  ## Only the model without its sensitivity lines can feed an alag(): loading
  ## the full expanded model into symengine is the dominant cost at third order.
  .model <- tryCatch(
    {
      .lines <- strsplit(rxNorm(obj), "\n", fixed = TRUE)[[1]]
      .rxLoadPrune(paste(.lines[!grepl("rx__sens_", .lines, fixed = TRUE)], collapse = "\n"))
    },
    error = function(e) .rxLoadPrune(obj)
  )
  for (.c in map$lagCmt) {
    .cmt <- map$states[match(.c, map$stateCmt)]
    .symName <- paste0("rx_lag_", .cmt, "_")
    if (!exists(.symName, envir = .model, inherits = FALSE)) {
      next
    }
    ## a delay() is read from the history, at any time; its duration is not
    .hold <- .rxEventSensDelayHold(get(.symName, envir = .model))
    if (
      .rxEventSensDelayTauState(.hold$calls, map$states) ||
        (length(.hold$calls) > 0L && !.rxEventSensLagOrderOk(.model, map))
    ) {
      return(structure(TRUE, cmt = .cmt))
    }
    if (.rxEventSensReads(.hold$sym, map$states) && !.rxEventSensStateLagOk(.model, .cmt, map)) {
      return(structure(TRUE, cmt = .cmt))
    }
  }
  FALSE
}

#' Does a symbolic expression change with one of the states?
#' @param sym symengine expression.
#' @param states State names.
#' @return `TRUE` or `FALSE`.
#' @noRd
.rxEventSensReads <- function(sym, states) {
  for (.s in states) {
    .d <- tryCatch(symengine::D(sym, .rxSEres(.s)), error = function(e) NULL)
    if (!is.null(.d) && !(rxFromSE(.d) %in% c("0", "0.0"))) {
      return(TRUE)
    }
  }
  FALSE
}

#' Can the jump serve a state-dependent alag() of this compartment?
#' @param model Loaded symbolic model.
#' @param cmt Compartment name of the alag().
#' @param map result of `.rxEventSensMap(obj)`
#' @return `FALSE` at third order, or when the compartment's f() moves with its arrival.
#' @noRd
.rxEventSensStateLagOk <- function(model, cmt, map) {
  if (!is.null(map$map3)) {
    return(FALSE)
  }
  .fn <- paste0("rx_f_", cmt, "_")
  if (!exists(.fn, envir = model, inherits = FALSE)) {
    return(TRUE)
  }
  .f <- get(.fn, envir = model)
  length(.rxEventSensFArriveSyms(.f, .rxSEres(c(map$states, map$sensParams)))) == 0L &&
    length(.rxTlCalls(.f)) == 0L &&
    !grepl("\\b(delay|rxDelayD[23]?)\\(", as.character(.f), perl = TRUE)
}

#' Can the jump move a dose at the orders the model carries?
#'
#' The second order refuses a right-hand side with delay()
#' (`.rxEventSensDerivs()`).
#' @param model Loaded symbolic model.
#' @param map result of `.rxEventSensMap(obj)`.
#' @return `TRUE` when neither applies.
#' @noRd
.rxEventSensLagOrderOk <- function(model, map) {
  if (is.null(map$map2)) {
    return(TRUE)
  }
  .rhs <- paste0("rx__d_dt_", map$states, "__")
  .delay <- vapply(
    .rhs[vapply(.rhs, exists, logical(1), envir = model, inherits = FALSE)],
    function(.n) grepl("\\b(delay|rxDelayD[23]?)\\(", as.character(get(.n, envir = model)), perl = TRUE),
    logical(1)
  )
  !any(.delay)
}

#' Decode which compartments carry modeled alag/F/rate/dur
#'
#' `mv$stateProp` is a named integer of per-compartment property bit flags.
#' `mv$alag` directly lists the lag compartments; this helper returns all four
#' event-property compartment sets, falling back to the bit flags when needed.
#'
#' @param mv A model-vars list.
#' @return list(lagCmt, fCmt, rateCmt, durCmt) of 1-based compartment integers.
#' @noRd
.rxEventSensProp <- function(mv) {
  .ord <- mv$stateOrd
  .prop <- mv$stateProp
  ## stateProp bit flags (src/tran.h): propF=2, propAlag=4, propRate=8, propDur=16
  .bit <- function(flag) {
    if (is.null(.prop)) {
      return(integer(0))
    }
    .nm <- names(.prop)[bitwAnd(as.integer(.prop), flag) != 0L]
    sort(unname(.ord[.nm]))
  }
  .lag <- .bit(4L)
  if (length(.lag) == 0L && !is.null(mv$alag)) {
    .lag <- sort(as.integer(mv$alag))
  }
  list(lagCmt = .lag, fCmt = .bit(2L), rateCmt = .bit(8L), durCmt = .bit(16L))
}

#' Identify (linCmt compartment, event-timing parameter) pairs needing sensitivities
#'
#' For a linCmt() model, a modeled alag()/f() on a linCmt compartment driven by a
#' `calcSens` parameter has an event-timing (moving-boundary) sensitivity that the
#' structural linCmt Jacobian (wrt p1/v1/ka/...) does not capture.  This returns
#' the (linCmt state, driving parameter) pairs so the linCmt solve can carry the
#' extra sensitivity columns (Part B of nlmixr2/rxode2#1119).
#'
#' @param obj Built model (rxUi, rxode2, modelVars).
#' @param calcSens Character vector of first-order sensitivity parameters.
#' @return data.frame(state, param, kind, cmt) (1-based `cmt`), or `NULL` when
#'   the model has no linCmt event-timing sensitivities.
#' @noRd
.rxLinCmtEventSensPairs <- function(obj, calcSens) {
  if (is.null(calcSens) || length(calcSens) == 0L) {
    return(NULL)
  }
  .mv <- rxModelVars(obj)
  if (.rxLinNcmt(.mv)["numLin"] <= 0L) {
    return(NULL)
  }
  ## linCmt physical compartments (reserved names that are not sens compartments)
  .linPhys <- grep("^rx__sens_", .rxLinCmt(.mv), value = TRUE, invert = TRUE)
  if (length(.linPhys) == 0L) {
    return(NULL)
  }
  .norm <- strsplit(rxNorm(obj), "\n", fixed = TRUE)[[1]]
  .rows <- list()
  for (.kind in c("alag", "f")) {
    .re <- paste0("^", .kind, "\\(([^)]+)\\)=(.*);$")
    for (.line in grep(.re, .norm, value = TRUE)) {
      .cmt <- sub(.re, "\\1", .line)
      if (!(.cmt %in% .linPhys)) {
        next
      }
      .rhs <- sub(.re, "\\2", .line)
      .vars <- tryCatch(all.vars(str2lang(.rhs)), error = function(e) character(0))
      for (.p in intersect(.vars, calcSens)) {
        .rows[[length(.rows) + 1L]] <-
          data.frame(state = .cmt, param = .p, kind = .kind, stringsAsFactors = FALSE)
      }
    }
  }
  if (length(.rows) == 0L) {
    return(NULL)
  }
  .df <- do.call(rbind, .rows)
  .df$cmt <- unname(.mv$stateOrd[.df$state])
  .df[!duplicated(.df[c("state", "param")]), , drop = FALSE]
}

#' Recursively collect calls to a named function inside an expression
#'
#' @param expr An R language object (call, symbol, or literal).
#' @param fname Function name to match (e.g. `"linCmtB"`).
#' @return list of matching call objects (possibly empty).
#' @noRd
.rxFindNamedCalls <- function(expr, fname) {
  if (!is.call(expr)) {
    return(list())
  }
  .out <- if (identical(as.character(expr[[1]])[1], fname)) list(expr) else list()
  for (.a in as.list(expr)[-1]) {
    .out <- c(.out, .rxFindNamedCalls(.a, fname))
  }
  .out
}

#' Constants assigned to plain names by a normalized model's own lines
#'
#' `linCmtB()`'s mode selectors (`which1`/`which2`) are always literal in
#' every generated or hand-written call this package has seen, but nothing in
#' the grammar enforces that -- a model could stash `-3` in a variable first.
#' `rxNorm()` output is one assignment per line in evaluation order, so a
#' plain `name=<number>;` line is a genuine scalar constant for every later
#' line; fold those in so `.rxLinCmtDoseTimeSensUsed()` still recognizes the
#' selector.
#'
#' @param norm Character vector, one normalized model line per element.
#' @return An environment (parent `baseenv()`) with one binding per constant.
#' @noRd
.rxLinCmtConstEnv <- function(norm) {
  .env <- new.env(parent = baseenv())
  .re <- "^([A-Za-z._][A-Za-z0-9._]*)=(-?[0-9]+(\\.[0-9]+)?)L?;$"
  for (.line in grep(.re, norm, value = TRUE)) {
    assign(sub(.re, "\\1", .line), as.numeric(sub(.re, "\\2", .line)), envir = .env)
  }
  .env
}

#' The `linCmtB()` dose-time sensitivity reads (`which1` -3, -12, -13, -14)
#'
#' `which1` is the 6th argument to `linCmtB()`
#' (`rx__PTR__, t, linCmt, ncmt, oral0, which1, which2, trans, ...`); only a
#' (possibly indirect, via `.rxLinCmtConstEnv()`) `-3` (or a second-order
#' `-12`/`-13`/`-14`) there reads the single-delay sensitivity
#' (`src/linCmt.cpp`).
#'
#' @param norm Normalized model text, one line per element.
#' @return list of calls, each as the list of its arguments
#' @noRd
.rxLinCmtDoseTimeReads <- function(norm) {
  .lines <- grep("linCmtB(", norm, fixed = TRUE, value = TRUE)
  if (length(.lines) == 0L) {
    return(list())
  }
  .constEnv <- .rxLinCmtConstEnv(norm)
  .ret <- list()
  for (.line in .lines) {
    .rhs <- sub("^[^=~]*[=~](.*);$", "\\1", .line)
    .expr <- tryCatch(str2lang(.rhs), error = function(e) NULL)
    if (is.null(.expr)) {
      next
    }
    for (.call in .rxFindNamedCalls(.expr, "linCmtB")) {
      .args <- as.list(.call)[-1]
      if (length(.args) < 6L) {
        next
      }
      .which1 <- tryCatch(eval(.args[[6]], envir = .constEnv), error = function(e) NA_real_)
      # -12/-13/-14 are the second-order reads of the same one delay
      if (isTRUE(.which1 %in% c(-3, -12, -13, -14))) {
        .ret[[length(.ret) + 1L]] <- .args
      }
    }
  }
  .ret
}

#' Does the model call a `linCmtB()` dose-time sensitivity?
#'
#' @param mv Model vars (or normalized model text, one line per element).
#' @return `TRUE`/`FALSE`.
#' @noRd
.rxLinCmtDoseTimeSensUsed <- function(mv) {
  length(.rxLinCmtDoseTimeReads(strsplit(rxNorm(mv), "\n", fixed = TRUE)[[1]])) > 0L
}

#' Variables and called functions (written `f()`) of an expression
#' @noRd
.rxLinCmtDelayReads <- function(e) {
  .v <- all.vars(e)
  .f <- setdiff(all.names(e, unique = TRUE), .v)
  # a name can be both: dose/dose()
  .call <- intersect(.v, .rxToSEDualVarFunction)
  .call <- .call[vapply(.call, .rxLinCmtCalls, logical(1), e = e, USE.NAMES = FALSE)]
  c(.v, paste0(c(.f, .call), rep("()", length(.f) + length(.call))))
}

#' Does an expression call the function `f`?
#' @noRd
.rxLinCmtCalls <- function(f, e) {
  is.call(e) &&
    (identical(e[[1]], as.name(f)) || any(vapply(as.list(e)[-1], .rxLinCmtCalls, logical(1), f = f)))
}

#' What each variable of a model reads, with the conditions around its assignments
#'
#' @param e quoted model
#' @param cond what the enclosing `if`/`while` conditions read
#' @return list with one named element (the variable) per assignment
#' @noRd
.rxLinCmtDelayDefs <- function(e, cond = character(0)) {
  if (!is.call(e)) {
    return(list())
  }
  .f <- as.character(e[[1]])[1]
  if (.f == "{") {
    return(do.call(c, lapply(as.list(e)[-1], .rxLinCmtDelayDefs, cond = cond)))
  }
  if (.f %in% c("if", "while")) {
    .cond <- c(cond, .rxLinCmtDelayReads(e[[2]]))
    return(do.call(c, lapply(as.list(e)[-(1:2)], .rxLinCmtDelayDefs, cond = .cond)))
  }
  .var <- if (.f %in% c("=", "<-", "~") && length(e) == 3L) .rxLinCmtDelayVar(e[[2]])
  if (is.null(.var)) {
    return(list())
  }
  stats::setNames(list(c(cond, .rxLinCmtDelayReads(e[[3]]))), .var)
}

#' The variable a left hand side assigns (`v` or `mtime(v)`), or `NULL`
#' @noRd
.rxLinCmtDelayVar <- function(lhs) {
  if (is.call(lhs) && identical(lhs[[1]], quote(mtime)) && length(lhs) == 2L) {
    lhs <- lhs[[2]]
  }
  if (is.name(lhs)) as.character(lhs)
}

# .rxLinCmtDelayNames() of the models solved in this session, by model md5
.rxLinCmtDelayCache <- new.env(parent = emptyenv())

#' What the differentiated delay of the `linCmt()` doses depends on
#'
#' A dose-time read written by `rxS(linCmtLag = TRUE)` carries the delay as its
#' 16th argument.  Its chain rule multiplies one read, which holds every lagged
#' dose, by the derivative of the delay at the observation: right only when
#' the delay is the same for all doses of a subject.
#'
#' @param mv Model vars.
#' @return variables and functions (`f()`) the delay reads, directly or through
#'   other assignments and the conditions around them; `character(0)` without such a read
#' @noRd
.rxLinCmtDelayNames <- function(mv) {
  .md5 <- mv$md5["parsed_md5"]
  .cached <- length(.md5) == 1L && !is.na(.md5) && nzchar(.md5)
  if (.cached && !is.null(.rxLinCmtDelayCache[[.md5]])) {
    return(.rxLinCmtDelayCache[[.md5]])
  }
  .norm <- rxNorm(mv)
  .reads <- .rxLinCmtDoseTimeReads(strsplit(.norm, "\n", fixed = TRUE)[[1]])
  .need <- unique(unlist(lapply(.reads, function(a) if (length(a) == 16L) .rxLinCmtDelayReads(a[[16]]))))
  if (length(.need) == 0L) {
    .need <- character(0)
  } else {
    .defs <- .rxLinCmtDelayDefs(str2lang(paste0("{\n", .norm, "\n}")))
    .todo <- .need
    while (length(.todo) > 0L) {
      .todo <- setdiff(unlist(.defs[names(.defs) %in% .todo]), .need)
      .need <- c(.need, .todo)
    }
  }
  if (.cached) {
    assign(.md5, .need, envir = .rxLinCmtDelayCache)
  }
  .need
}

#' Refuse the delay derivatives when the delay changes within a subject
#'
#' Called when a model is built (time and the states) and, from `rxSolve_()`,
#' with the covariates that change within a subject and the `sigma` variables.
#'
#' @param mv Model vars.
#' @param vary names that change within a subject
#' @return the error message, or `NULL` when the delay does not change
#' @noRd
.rxLinCmtDelayVaryMsg <- function(mv, vary) {
  .bad <- intersect(.rxLinCmtDelayNames(mv), vary)
  if (length(.bad) > 0L) {
    paste0(
      "the derivatives of a linCmt() alag() need one delay per subject, but it depends on '",
      paste(.bad, collapse = "', '"),
      "', which changes within a subject; use the ODE form of the model (linToOde())"
    )
  }
}

#' The modeled `alag()` expression on each linCmt() physical compartment
#'
#' @param mv Model vars.
#' @return Named character vector (alag expression text, named by linCmt
#'   compartment); `NULL` when no linCmt() compartment carries a modeled
#'   `alag()`.
#' @noRd
.rxLinCmtDoseTimeLagExprs <- function(mv) {
  .linPhys <- grep("^rx__sens_", .rxLinCmt(mv), value = TRUE, invert = TRUE)
  if (length(.linPhys) == 0L) {
    return(NULL)
  }
  .norm <- strsplit(rxNorm(mv), "\n", fixed = TRUE)[[1]]
  .re <- "^alag\\(([^)]+)\\)=(.*);$"
  .lines <- grep(.re, .norm, value = TRUE)
  if (length(.lines) == 0L) {
    return(NULL)
  }
  .cmt <- sub(.re, "\\1", .lines)
  .expr <- sub(.re, "\\2", .lines)
  .keep <- .cmt %in% .linPhys
  if (!any(.keep)) {
    return(NULL)
  }
  stats::setNames(.expr[.keep], .cmt[.keep])
}

#' Is a variable two compartments' `alag()` share reassigned between them?
#'
#' Then the same text (`alag(depot) <- ld; ld <- 2 * ld; alag(central) <- ld`)
#' is two delays.  Only lines of one block are compared: the branches of an
#' `if` each have their own delay.
#'
#' @param mv Model vars.
#' @param cmts `linCmt()` compartments with a modeled `alag()`
#' @noRd
.rxLinCmtLagReassigned <- function(mv, cmts) {
  .norm <- strsplit(rxNorm(mv), "\n", fixed = TRUE)[[1]]
  .re <- "^alag\\(([^)]+)\\)=(.*);$"
  .at <- grep(.re, .norm)
  .cmt <- sub(.re, "\\1", .norm[.at])
  .at <- .at[.cmt %in% cmts]
  .cmt <- .cmt[.cmt %in% cmts]
  .vars <- lapply(sub(.re, "\\2", .norm[.at]), function(x) all.vars(str2lang(x)))
  .asg <- sub("^(mtime\\()?([A-Za-z._][A-Za-z0-9._]*)\\)?[=~].*$", "\\2", .norm)
  any(vapply(
    seq_along(.at)[-1],
    function(i) {
      .between <- seq(.at[i - 1L], .at[i])
      .cmt[i] != .cmt[i - 1L] &&
        !any(grepl("[{}]", .norm[.between])) &&
        any(.asg[.between] %in% intersect(.vars[[i - 1L]], .vars[[i]]))
    },
    logical(1)
  ))
}

#' Refuse `linCmtB(which1 = -3)` when it cannot give a correct answer
#'
#' `linCmtB(which1 = -3)` is the derivative wrt ONE delay applied to every dose
#' feeding the linear system (see the header comment on `linCmtB` in
#' `src/linCmt.cpp`); it silently returns the single-delay answer for a model
#' that lags its linCmt() compartments differently instead of the true
#' per-compartment sensitivity (nlmixr2/rxode2#1237).  Error instead of
#' solving when the model both uses `which1 = -3` and carries more than one
#' distinct `alag()` expression across its linCmt() compartments.
#'
#' This is a static, text-level check: it does not know which compartments
#' actually receive doses (that is event-table, not model, information), so a
#' model with one modeled `alag()` that ALSO doses an unlagged (implicit
#' delay-0) linCmt() compartment still passes here.  That case is caught
#' while solving instead, where the regimen is known: `linCmtBdoseTime()`
#' (`src/linCmt.cpp`) compares the compartments an individual doses against
#' `op->linCmtLagMask` and reports `NA` for a mixed-delay regimen (and an
#' exact 0 when no dose reaches a lagged compartment).
#'
#' A single compartment's `alag()` may be assigned conditionally (different
#' text per `if`/`else` branch) without violating the shared-delay
#' assumption by itself -- only more than one linCmt() compartment carrying
#' different `alag()` expressions is the violation this refuses.  So this
#' requires BOTH more than one distinct compartment carrying a modeled
#' `alag()` AND more than one distinct expression across them; branches of
#' one compartment's own conditional alag() do not by themselves trigger it.
#'
#' @param mv Model vars.
#' @return invisibly `NULL`; called for the `stop()` side effect.
#' @noRd
.rxLinCmtDoseTimeSensCheck <- function(mv) {
  if (!.rxLinCmtDoseTimeSensUsed(mv)) {
    return(invisible(NULL))
  }
  .msg <- .rxLinCmtDelayVaryMsg(
    mv,
    c(
      "t",
      "time",
      "tlast",
      "newind",
      "NEWIND",
      "amt",
      "AMT",
      "cmt",
      "CMT",
      "rxFlag",
      paste0(.rxToSEDualVarFunction, "()"),
      rxState(mv)
    )
  )
  if (!is.null(.msg)) {
    stop(.msg, call. = FALSE)
  }
  .lag <- .rxLinCmtDoseTimeLagExprs(mv)
  if (length(.lag) == 0L) {
    return(invisible(NULL))
  }
  .cmts <- unique(names(.lag))
  if (length(.cmts) < 2L || (length(unique(unname(.lag))) < 2L && !.rxLinCmtLagReassigned(mv, .cmts))) {
    return(invisible(NULL))
  }
  stop(
    "'linCmtB(which1 = -3)' (the dose-time sensitivity) assumes every ",
    "dose feeding the linear system shares one alag(); this model lags ",
    "linCmt() compartment(s) '",
    paste(.cmts, collapse = "', '"),
    "' differently ('",
    paste(unique(unname(.lag)), collapse = "' vs '"),
    "'), which it cannot represent -- use the per-compartment ",
    "'linCmtB(which1 = -9)' instead; see nlmixr2/rxode2#1237",
    call. = FALSE
  )
}

#' Refuse an ODE that reads a linCmt() amount in a sensitivity model
#'
#' With sensitivities the linCmt() amounts an ODE reads (`central` in
#' `d/dt(eff) <- ke0 * (central / v - eff)`) become raw `linCmtB()` reads.
#' That read is emitted before the `linCmtB()` value call of the row, so it
#' reads memory the solve has not filled yet (a crash in `rxSolve()`), and the
#' amount it would read is frozen over the interval anyway.  The same holds
#' for the linCmt() amounts and their sensitivities (`central`,
#' `rx__sens_central_BY_p1`) that the sensitivity equations of an ODE reading
#' the linCmt() output (`d/dt(eff) <- ke0 * (cp - eff)`) read: the model
#' solves, but with wrong sensitivities.  Stop at build time instead.
#'
#' @param mv model variables of the model about to be compiled
#' @return `NULL`, invisibly; an error for an unsupported model
#' @noRd
.rxLinCmtOdeReadCheck <- function(mv) {
  .lines <- gsub("[[:space:]]", "", strsplit(rxNorm(mv), "\n")[[1]])
  if (!any(grepl("linCmtB(", .lines, fixed = TRUE))) {
    return(invisible(NULL))
  }
  .lines <- .lines[startsWith(.lines, "d/dt(")]
  .raw <- "linCmtB\\(rx__PTR__,t,[^,]+,[^,]+,[^,]+,[0-9]+,-2,"
  # only the compartments this linCmt() has; a name it does not use
  # (peripheral1 next to a one-compartment linCmt()) is an ODE or a parameter
  .ode <- sub("^d/dt\\(([^)]+)\\)=.*$", "\\1", .lines)
  .lin <- grep("^rx__sens_", .rxLinCmt(mv), value = TRUE, invert = TRUE)
  .lin <- setdiff(.lin, .ode)
  .amt <- paste0(
    "(^|[^[:alnum:]_.])(rx__sens_)?(",
    paste(.lin, collapse = "|"),
    ")(_BY_[[:alnum:]]+)?($|[^[:alnum:]_.])"
  )
  .rhs <- sub("^[^=]*=", "", .lines)
  if (
    !any(grepl(.raw, .lines)) &&
      (length(.lin) == 0L || !any(grepl(.amt, .rhs)))
  ) {
    return(invisible(NULL))
  }
  stop(
    "an ODE that reads a linCmt() amount (depot, central, ...) or, for ",
    "the sensitivity of a linCmt() parameter, its output is not supported ",
    "with sensitivities (calcSens=); ",
    "convert the model with linToOde() first (nlmixr2est does this for fits)",
    call. = FALSE
  )
}

#' Free symbols of a dosing expression in symengine (SE-mangled) names
#'
#' `map$sensParams` are SE-mangled names (e.g. `ETA_3_`); `all.vars()` of the
#' R-syntax text collapses an indexed `ETA[3]` to `"ETA"` and never matches,
#' silently dropping the derivative -- use symengine's `free_symbols` directly.
#'
#' @param sym symengine expression (or numeric constant).
#' @return character vector of free-symbol names (empty for constants).
#' @noRd
.rxEventSensFreeSyms <- function(sym) {
  if (is.numeric(sym)) {
    return(character(0))
  }
  tryCatch(
    vapply(symengine::free_symbols(sym), as.character, character(1)),
    error = function(e) character(0)
  )
}

#' Follow the variables that lag() keeps as symbols
#'
#' A variable that lag()/first()/... read, or that is assigned from them
#' (`z = first(k)`), stays a symbol in the symengine model, so a derivative
#' taken through it would be 0 without a message.  Its definition is put in its
#' place.  Refused: a reassigned one, and the history of a variable that is not
#' constant (`lag(z)` with `z = 2 * k`), which has no derivative here.
#'
#' @param model symengine model environment
#' @param sym symengine expression that is going to be differentiated
#' @param by symbols it is differentiated by (`t` is never one); by default
#'   `model$..followBy`, or else every symbol
#' @return `sym` with those symbols replaced by their definitions
#' @noRd
.rxSEfollow <- function(model, sym, by = get0("..followBy", envir = model, inherits = FALSE)) {
  .def <- get0("..laggedDef", envir = model, inherits = FALSE)
  if (length(.def) == 0L || !inherits(sym, "Basic")) {
    return(sym)
  }
  .no <- function(v) {
    stop(
      "sensitivities cannot differentiate through '",
      v,
      "', which lag()/first()/diff() read: ",
      "it is reassigned, or the history of a variable that is not constant",
      call. = FALSE
    )
  }
  # rx_lagv1_z, rx_diffv1_z: an earlier value of z, or the diff() of one
  .snapRe <- "^rx_(lag|lead|diff)0?v[0-9]+_"
  .moves <- function(v, seen = character(0)) {
    .seen <- c(seen, v)
    any(vapply(
      .def[names(.def) == v],
      function(d) {
        .basic <- get0(d, envir = model, inherits = FALSE)
        .free <- .rxEventSensFreeSyms(.basic)
        # a definition through other kept variables moves with what they move with
        .kept <- setdiff(intersect(sub(.snapRe, "", .free), names(.def)), .seen)
        length(if (is.null(by)) setdiff(.free, "t") else intersect(.free, by)) > 0L ||
          any(vapply(.kept, .moves, logical(1), seen = .seen))
      },
      logical(1)
    ))
  }
  # asked before every replacement: it reaches into the history calls too
  .re <- "(?<![A-Za-z0-9_.])(lag|lead|diff|first|last)0?\\(([A-Za-z0-9_.]+)"
  .checkHist <- function(sym) {
    .txt <- as.character(sym)
    for (.v in unique(sub(".*\\(", "", unlist(regmatches(.txt, gregexpr(.re, .txt, perl = TRUE)))))) {
      .v <- sub(.snapRe, "", .v)
      if (.v %in% names(.def) && .moves(.v)) .no(.v)
    }
  }
  # lag(z) reads z by name: such calls are set aside while z is replaced
  .hist <- character(0)
  .histCall <- function(txt) {
    .fn <- symengine::Function(sub("\\(.*", "", txt))
    .arg <- trimws(strsplit(sub("^[^(]*\\((.*)\\)$", "\\1", txt), ",", fixed = TRUE)[[1]])
    if (length(.arg) == 1L) {
      return(.fn(symengine::Symbol(.arg)))
    }
    .fn(symengine::Symbol(.arg[1]), symengine::S(.arg[2]))
  }
  .hideHist <- function(sym) {
    .txt <- as.character(sym)
    .calls <- unique(unlist(regmatches(.txt, gregexpr(paste0(.re, "(, *-?[0-9.]+)?\\)"), .txt, perl = TRUE))))
    .hist <<- unique(c(.hist, .calls))
    for (.c in .calls) {
      sym <- symengine::subs(sym, .histCall(.c), symengine::Symbol(paste0("rx__histCall", match(.c, .hist), "__")))
    }
    sym
  }
  # the last definition first: it reads only earlier ones, so each is replaced once
  .done <- character(0)
  repeat {
    .checkHist(sym)
    sym <- .hideHist(sym)
    .free <- .rxEventSensFreeSyms(sym)
    for (.v in c(sub(.snapRe, "", grep(.snapRe, .free, value = TRUE)), intersect(.free, .done))) {
      if (.moves(.v)) .no(.v)
    }
    .z <- setdiff(names(.def)[names(.def) %in% .free], .done)
    if (length(.z) == 0L) {
      break
    }
    .z <- .z[length(.z)]
    .done <- c(.done, .z)
    if (sum(names(.def) == .z) == 1L) {
      .basic <- get0(.def[[.z]], envir = model, inherits = FALSE)
      sym <- symengine::subs(sym, symengine::Symbol(.z), .basic)
    }
  }
  for (.i in seq_along(.hist)) {
    sym <- symengine::subs(sym, symengine::Symbol(paste0("rx__histCall", .i, "__")), .histCall(.hist[.i]))
  }
  sym
}

#' Total derivative of one dosing-parameter expression wrt a parameter
#'
#' `d(g)/dp = partial g/partial p + sum_l (partial g/partial x_l) * S^p_l`,
#' where `g` is a modeled alag/F/rate/dur expression (`rx_<kind>_<cmt>_` in the
#' symengine env) and `S^p_l = rx__sens_<x_l>_BY_<p>__`.
#'
#' @param model symengine model environment (e.g. from `.rxLoadPrune()`).
#' @param sym symengine expression for the dosing parameter `g`.
#' @param param Parameter name `p` to differentiate wrt.
#' @param states Physical state names `x_l`.
#' @return `rxFromSE` expression text for `d(g)/dp` (the string `"0"` when zero).
#' @noRd
.rxEventSensDExpr <- function(model, sym, param, states) {
  ## assign symengine results before rxFromSE (NSE capture; see R/dde.R)
  .tot <- .rxEventSensDSym(sym, param, states)
  if (is.null(.tot)) {
    return("0")
  }
  rxFromSE(.tot)
}

#' First-order total derivative of a dosing expression as a symengine object
#'
#' Same quantity as `.rxEventSensDExpr()` but returns the symengine expression
#' (or `NULL` when zero) instead of `rxFromSE` text, so it can be differentiated
#' again for the second-order total derivative.
#'
#' @return symengine expression for `d(g)/dp`, or `NULL` if identically zero.
#' @noRd
.rxEventSensDSym <- function(sym, param, states) {
  .br <- .rxEventSensDelayBranch(sym, function(x) .rxEventSensDSym(x, param, states))
  if (!is.null(.br)) {
    return(.br$d)
  }
  .hold <- .rxEventSensStepHold(.rxEventSensDelayHold(sym))
  sym <- .hold$sym
  ## guard on free symbols: skips zero terms and avoids D() on constants (errors)
  .vars <- .rxEventSensFreeSyms(sym)
  .tot <- NULL
  if (.rxSEres(param) %in% .vars) {
    .tot <- symengine::D(sym, .rxSEres(param))
  }
  # (tad(depot) reads the time of a dose, not the state)
  .held <- .rxTimeHold(sym, .rxTimeHist, "rx_tpH")
  .vars <- .rxEventSensFreeSyms(.held$e)
  for (.l in states) {
    if (!(.rxSEres(.l) %in% .vars)) {
      next
    }
    .dl <- .rxTimeRelease(symengine::D(.held$e, .rxSEres(.l)), .held)
    .dlTxt <- rxFromSE(.dl)
    if (.dlTxt != "0" && .dlTxt != "0.0") {
      .S <- symengine::Symbol(paste0("rx__sens_", .l, "_BY_", param, "__"))
      .term <- .dl * .S
      .tot <- if (is.null(.tot)) .term else .tot + .term
    }
  }
  .rxEventSensDelayChain(.tot, .hold, param, states)
}

#' Replace the delay() calls of an expression by placeholder symbols
#'
#' Outermost calls first, so a call nested in another's duration stays in that
#' duration.  With the calls held, symengine derivatives take the delayed values
#' as constants; `.rxEventSensDelayChain()` adds their part.
#'
#' @param sym symengine expression (or numeric constant).
#' @return list with `sym`, the expression without delay() calls, and `calls`, a
#'   list with the placeholder name `ph`, function name `fun`, state name `state`
#'   and symengine duration `tau` of each call.
#' @noRd
.rxEventSensDelayHold <- function(sym) {
  .calls <- list()
  .re <- "^(delay|rxDelayD[23]?)\\("
  if (is.numeric(sym) || !grepl("(delay|rxDelayD[23]?)\\(", as.character(sym))) {
    return(list(sym = sym, calls = .calls))
  }
  repeat {
    .fns <- symengine::function_symbols(sym)
    .txt <- vapply(seq_along(.fns), function(.i) as.character(.fns[[.i]]), character(1))
    .w <- grep(.re, .txt)
    if (length(.w) == 0L) {
      return(list(sym = sym, calls = .calls))
    }
    # a nested call is shorter than the call it is in
    .fn <- .fns[[.w[which.max(nchar(.txt[.w]))]]]
    .args <- symengine::get_args(.fn)
    .ph <- paste0("rxEsDly_", length(.calls) + 1L)
    .calls[[length(.calls) + 1L]] <- list(
      ph = .ph,
      fun = sub("\\(.*$", "", as.character(.fn)),
      state = as.character(.args[[1L]]),
      tau = .args[[2L]]
    )
    sym <- symengine::subs(sym, .fn, symengine::Symbol(.ph))
  }
}

#' Does a delay() duration read a state's current value?
#' @param calls `calls` of `.rxEventSensDelayHold()`.
#' @param states Physical state names.
#' @return `TRUE` when one does, outside a nested delay().
#' @noRd
.rxEventSensDelayTauState <- function(calls, states) {
  for (.call in calls) {
    .hold <- .rxEventSensDelayHold(.call$tau)
    if (
      any(.rxSEres(states) %in% .rxEventSensFreeSyms(.hold$sym)) ||
        .rxEventSensDelayTauState(.hold$calls, states)
    ) {
      return(TRUE)
    }
  }
  FALSE
}

#' A symbolic delay() (or `rxDelayD*()`) call
#'
#' Built from symbols: symengine does not parse a dotted name.
#' @param fun Function name.
#' @param state symengine name of the state.
#' @param tau symengine duration.
#' @return symengine function call.
#' @noRd
.rxEventSensDelayCall <- function(fun, state, tau) {
  .f <- symengine::Function(fun)
  .f(symengine::Symbol(state), tau)
}

#' Differentiate an expression with an `ifelse()` that reads delay() by its arms
#'
#' symengine has no derivative of `ifelse()`: the unevaluated one it leaves keeps
#' the placeholder of a held delay().
#' @param sym symengine expression.
#' @param op function giving the total derivative of an expression, or `NULL`.
#' @return `NULL` when there is no such `ifelse()`, otherwise a list with the
#'   derivative `d` (`NULL` when it is 0 in both arms).
#' @noRd
.rxEventSensDelayBranch <- function(sym, op) {
  if (is.numeric(sym) || !grepl("ifelse(", as.character(sym), fixed = TRUE)) {
    return(NULL)
  }
  .fns <- symengine::function_symbols(sym)
  .txt <- vapply(seq_along(.fns), function(.i) as.character(.fns[[.i]]), character(1))
  .w <- grep("^ifelse\\(.*\\b(delay|rxDelayD[23]?)\\(", .txt, perl = TRUE)
  if (length(.w) == 0L) {
    return(NULL)
  }
  # the outermost first
  .fn <- .fns[[.w[which.max(nchar(.txt[.w]))]]]
  .args <- symengine::get_args(.fn)
  .yes <- op(symengine::subs(sym, .fn, .args[[2L]]))
  .no <- op(symengine::subs(sym, .fn, .args[[3L]]))
  if (is.null(.yes) && is.null(.no)) {
    return(list(d = NULL))
  }
  .zero <- symengine::S(0)
  .ifelse <- symengine::Function("ifelse")
  list(d = .ifelse(.args[[1L]], if (is.null(.yes)) .zero else .yes, if (is.null(.no)) .zero else .no))
}

#' Hold the comparisons of a held expression that read delay()
#'
#' A comparison is constant between its jumps, and `symengine::subs()` does not
#' reach a placeholder in the unevaluated `Derivative()` it leaves.
#' @param hold result of `.rxEventSensDelayHold()`.
#' @return `hold` with the comparisons of `sym` replaced by placeholder symbols,
#'   listed in `steps`.
#' @noRd
.rxEventSensStepHold <- function(hold) {
  hold$steps <- list()
  if (length(hold$calls) == 0L) {
    return(hold)
  }
  .re <- paste0("^(", paste(.rxSEstepFun, collapse = "|"), ")\\(.*rxEsDly_")
  repeat {
    .fns <- symengine::function_symbols(hold$sym)
    .txt <- vapply(seq_along(.fns), function(.i) as.character(.fns[[.i]]), character(1))
    .w <- grep(.re, .txt)
    if (length(.w) == 0L) {
      return(hold)
    }
    # the outermost first
    .fn <- .fns[[.w[which.max(nchar(.txt[.w]))]]]
    .ph <- paste0("rxEsStep_", length(hold$steps) + 1L)
    hold$steps[[length(hold$steps) + 1L]] <- list(ph = .ph, fn = .fn)
    hold$sym <- symengine::subs(hold$sym, .fn, symengine::Symbol(.ph))
  }
}

#' Put the delay() calls held by `.rxEventSensDelayHold()` back
#' @param sym symengine expression with the placeholders.
#' @param calls `calls` of `.rxEventSensDelayHold()`.
#' @return `sym` with each placeholder replaced by its call.
#' @noRd
.rxEventSensDelayPut <- function(sym, calls) {
  for (.call in calls) {
    sym <- symengine::subs(
      sym,
      symengine::Symbol(.call$ph),
      .rxEventSensDelayCall(.call$fun, .call$state, .call$tau)
    )
  }
  sym
}

#' Add the delay() terms to a total derivative
#'
#' The n-th time derivative of `x(t - T)` has the total derivative
#' `S^(n)(t - T) - x^(n+1)(t - T) * dT/dp`, with `S` the sensitivity of `x`
#' (one order higher when `x` is a sensitivity itself).
#'
#' @param tot derivative with the delay() calls held constant, or `NULL`.
#' @param hold `.rxEventSensDelayHold()` of the expression differentiated.
#' @param param Parameter name `p` to differentiate wrt.
#' @param states Physical state names.
#' @return `tot` with the delay() terms and calls, or `NULL` if identically zero.
#' @noRd
.rxEventSensDelayChain <- function(tot, hold, param, states) {
  .next <- c(delay = "rxDelayD", rxDelayD = "rxDelayD2", rxDelayD2 = "rxDelayD3")
  .statesSE <- .rxSEres(states)
  for (.call in hold$calls) {
    .dg <- symengine::D(hold$sym, symengine::Symbol(.call$ph))
    if (as.character(.dg) == "0") {
      next
    }
    if (.call$fun == "rxDelayD3") {
      stop(
        "event sensitivities need a derivative of the delayed state '",
        .call$state,
        "' in f()/alag()/rate()/dur() beyond the third, which is not supported; use eventSens = \"fd\"",
        call. = FALSE
      )
    }
    .s <- if (.call$state %in% .statesSE) {
      paste0("rx__sens_", states[match(.call$state, .statesSE)], "_BY_", param, "__")
    } else if (startsWith(.call$state, "rx__sens_")) {
      sub("__$", paste0("_BY_", param, "__"), .call$state)
    }
    if (!is.null(.s)) {
      .term <- .dg * .rxEventSensDelayCall(.call$fun, .s, .call$tau)
      tot <- if (is.null(tot)) .term else tot + .term
    }
    .dT <- .rxEventSensDSym(.call$tau, param, states)
    if (!is.null(.dT)) {
      .term <- .dg * .rxEventSensDelayCall(.next[[.call$fun]], .call$state, .call$tau) * .dT
      tot <- if (is.null(tot)) -.term else tot - .term
    }
  }
  if (is.null(tot)) {
    return(NULL)
  }
  for (.st in hold$steps) {
    tot <- symengine::subs(tot, symengine::Symbol(.st$ph), .st$fn)
  }
  .rxEventSensDelayPut(tot, hold$calls)
}

#' Read the delay() calls of an expression at a shifted time
#'
#' `x(t + D - T)` is `delay(x, T - D)`.
#' @param sym symbolic expression.
#' @param d symbolic time shift `D`.
#' @return the expression with every delay() duration, nested ones too, less `D`.
#' @noRd
.rxEventSensDelayShift <- function(sym, d) {
  .hold <- .rxEventSensDelayHold(sym)
  .rxEventSensDelayPut(
    .hold$sym,
    lapply(.hold$calls, function(.call) {
      .call$tau <- .rxEventSensDelayShift(.call$tau, d) - d
      .call
    })
  )
}

#' Second-order states a symmetric grid dropped, named by their kept mirror
#'
#' `S_pq == S_qp`, so a jump expression that reads a dropped `S_pq` reads the
#' kept `S_qp` instead.
#'
#' @param map2 2nd-order map rows, or `NULL`.
#' @return character vector of kept state names, named by the dropped ones.
#' @noRd
.rxEventSensMirror2 <- function(map2) {
  if (is.null(map2) || nrow(map2) == 0L) {
    return(character(0))
  }
  .nm <- function(s, a, b) paste0("rx__sens_", s, "_BY_", a, "_BY_", b, "__")
  .kept <- .nm(map2$state, map2$p, map2$q)
  .mir <- .nm(map2$state, map2$q, map2$p)
  .w <- map2$p != map2$q & map2$p %in% map2$q & !(.mir %in% .kept)
  stats::setNames(.kept[.w], .mir[.w])
}

#' Second-order total derivative of a dosing-parameter expression
#'
#' Computes `d^2(g)/dp/dq` as a total derivative: the direct partial plus the
#' state-coupling (`* S^q_l`) and first-order-sensitivity-coupling
#' (`* S^{pq}_l`) terms.
#'
#' @param sym symengine expression for the dosing parameter `g`.
#' @param p,q Parameter names to differentiate wrt.
#' @param states Physical state names `x_l`.
#' @return `rxFromSE` text for `d^2(g)/dp/dq` (the string `"0"` when zero).
#' @noRd
.rxEventSensD2Expr <- function(sym, p, q, states) {
  .tot <- .rxEventSensD2Sym(sym, p, q, states)
  if (is.null(.tot)) {
    return("0")
  }
  rxFromSE(.tot)
}

#' Second-order total derivative as a symengine object
#'
#' Same quantity as `.rxEventSensD2Expr()` but returns the symengine
#' expression (or `NULL` when zero) instead of `rxFromSE` text, so it can be
#' differentiated again for the third-order total derivative.
#'
#' @inheritParams .rxEventSensD2Expr
#' @return symengine expression for `d^2(g)/dp/dq`, or `NULL` if identically zero.
#' @noRd
.rxEventSensD2Sym <- function(sym, p, q, states) {
  .dgp <- .rxEventSensDSym(sym, p, states)
  if (is.null(.dgp)) NULL else .rxEventSensD2Of(.dgp, p, q, states)
}

#' Total derivative with respect to `q` of a first derivative
#'
#' @param .dgp first derivative with respect to `p` (`.rxEventSensDSym()`).
#' @inheritParams .rxEventSensD2Sym
#' @return as `.rxEventSensD2Sym()`.
#' @noRd
.rxEventSensD2Of <- function(.dgp, p, q, states) {
  .br <- .rxEventSensDelayBranch(.dgp, function(x) .rxEventSensD2Of(x, p, q, states))
  if (!is.null(.br)) {
    return(.br$d)
  }
  .hold <- .rxEventSensStepHold(.rxEventSensDelayHold(.dgp))
  .dgp <- .hold$sym
  ## SE-mangled free symbols (see .rxEventSensFreeSyms)
  .vars <- .rxEventSensFreeSyms(.dgp)
  .tot <- NULL
  ## direct partial wrt q
  if (.rxSEres(q) %in% .vars) {
    .tot <- symengine::D(.dgp, .rxSEres(q))
  }
  ## state-coupling: d/dx_l * S^q_l
  for (.l in states) {
    if (!(.rxSEres(.l) %in% .vars)) {
      next
    }
    .dxl <- symengine::D(.dgp, .rxSEres(.l))
    if (rxFromSE(.dxl) %in% c("0", "0.0")) {
      next
    }
    .Sq <- symengine::Symbol(paste0("rx__sens_", .l, "_BY_", q, "__"))
    .term <- .dxl * .Sq
    .tot <- if (is.null(.tot)) .term else .tot + .term
  }
  ## first-order-sensitivity coupling: d/d(S^p_l) * S^{pq}_l
  for (.l in states) {
    .Spl <- paste0("rx__sens_", .l, "_BY_", p, "__")
    if (!(.Spl %in% .vars)) {
      next
    }
    .dSpl <- symengine::D(.dgp, symengine::Symbol(.Spl))
    if (rxFromSE(.dSpl) %in% c("0", "0.0")) {
      next
    }
    .Spq <- symengine::Symbol(paste0("rx__sens_", .l, "_BY_", p, "_BY_", q, "__"))
    .term <- .dSpl * .Spq
    .tot <- if (is.null(.tot)) .term else .tot + .term
  }
  .rxEventSensDelayChain(.tot, .hold, q, states)
}

#' Third-order total derivative of a dosing-parameter expression
#'
#' One level deeper than `.rxEventSensD2Sym()`: the direct partial plus the
#' state-coupling and the p-, q-, and pq-chain sensitivity couplings.
#' `S^{pr}_l`/`S^{qr}_l` are valid second-order compartments because
#' `calcSens3 subset calcSens2 subset calcSens`.
#'
#' @param sym symengine expression for the dosing parameter `g`.
#' @param p,q,r Parameter names to differentiate wrt (p in calcSens, q in
#'   calcSens2, r in calcSens3).
#' @param states Physical state names `x_l`.
#' @return `rxFromSE` text for `d^3(g)/dp/dq/dr` (the string `"0"` when zero).
#' @noRd
.rxEventSensD3Expr <- function(sym, p, q, r, states, text = TRUE) {
  .dgpq <- .rxEventSensD2Sym(sym, p, q, states)
  .d <- if (!is.null(.dgpq)) .rxEventSensD3Of(.dgpq, p, q, r, states)
  if (!text) {
    return(.d)
  }
  if (is.null(.d)) "0" else rxFromSE(.d)
}

#' Total derivative with respect to `r` of a second derivative
#'
#' @param .dgpq second derivative (`.rxEventSensD2Sym()`).
#' @inheritParams .rxEventSensD3Expr
#' @return symengine expression, or `NULL` when it is 0.
#' @noRd
.rxEventSensD3Of <- function(.dgpq, p, q, r, states) {
  .br <- .rxEventSensDelayBranch(.dgpq, function(x) .rxEventSensD3Of(x, p, q, r, states))
  if (!is.null(.br)) {
    return(.br$d)
  }
  .hold <- .rxEventSensStepHold(.rxEventSensDelayHold(.dgpq))
  .dgpq <- .hold$sym
  .vars <- .rxEventSensFreeSyms(.dgpq)
  .tot <- NULL
  ## direct partial wrt r
  if (.rxSEres(r) %in% .vars) {
    .tot <- symengine::D(.dgpq, .rxSEres(r))
  }
  ## state-coupling: d/dx_l * S^r_l
  for (.l in states) {
    if (!(.rxSEres(.l) %in% .vars)) {
      next
    }
    .dxl <- symengine::D(.dgpq, .rxSEres(.l))
    if (rxFromSE(.dxl) %in% c("0", "0.0")) {
      next
    }
    .Sr <- symengine::Symbol(paste0("rx__sens_", .l, "_BY_", r, "__"))
    .term <- .dxl * .Sr
    .tot <- if (is.null(.tot)) .term else .tot + .term
  }
  ## p-chain coupling: d/d(S^p_l) * S^{pr}_l
  for (.l in states) {
    .Spl <- paste0("rx__sens_", .l, "_BY_", p, "__")
    if (!(.Spl %in% .vars)) {
      next
    }
    .dSpl <- symengine::D(.dgpq, symengine::Symbol(.Spl))
    if (rxFromSE(.dSpl) %in% c("0", "0.0")) {
      next
    }
    .Spr <- symengine::Symbol(paste0("rx__sens_", .l, "_BY_", p, "_BY_", r, "__"))
    .term <- .dSpl * .Spr
    .tot <- if (is.null(.tot)) .term else .tot + .term
  }
  ## q-chain coupling: d/d(S^q_l) * S^{qr}_l.  With q = p, S^q_l is S^p_l and the p-chain already took both
  for (.l in if (identical(p, q)) character(0) else states) {
    .Sql <- paste0("rx__sens_", .l, "_BY_", q, "__")
    if (!(.Sql %in% .vars)) {
      next
    }
    .dSql <- symengine::D(.dgpq, symengine::Symbol(.Sql))
    if (rxFromSE(.dSql) %in% c("0", "0.0")) {
      next
    }
    .Sqr <- symengine::Symbol(paste0("rx__sens_", .l, "_BY_", q, "_BY_", r, "__"))
    .term <- .dSql * .Sqr
    .tot <- if (is.null(.tot)) .term else .tot + .term
  }
  ## pq-chain coupling: d/d(S^{pq}_l) * S^{pqr}_l
  for (.l in states) {
    .Spql <- paste0("rx__sens_", .l, "_BY_", p, "_BY_", q, "__")
    if (!(.Spql %in% .vars)) {
      next
    }
    .dSpql <- symengine::D(.dgpq, symengine::Symbol(.Spql))
    if (rxFromSE(.dSpql) %in% c("0", "0.0")) {
      next
    }
    .Spqr <- symengine::Symbol(paste0("rx__sens_", .l, "_BY_", p, "_BY_", q, "_BY_", r, "__"))
    .term <- .dSpql * .Spqr
    .tot <- if (is.null(.tot)) .term else .tot + .term
  }
  .rxEventSensDelayChain(.tot, .hold, r, states)
}

#' rxFromSE() text of a derivative of the right-hand side
#'
#' The derivative of every comparison is 0 here, also of an estimated threshold.
#'
#' @param x symengine expression.
#' @return `rxFromSE` text; `"0"` when the expression is zero once those
#'   derivatives are 0.
#' @noRd
.rxEventSensFromSE <- function(x) {
  .old <- .rxSEstate$stepZeroD
  .oldHist <- .rxSEstate$parHistD
  .rxSEstate$stepZeroD <- TRUE
  .rxSEstate$parHistD <- TRUE
  on.exit({
    .rxSEstate$stepZeroD <- .old
    .rxSEstate$parHistD <- .oldHist
  })
  .x <- rxFromSE(x) # NSE: a plain variable
  if (.x == "0" || .x == "0.0") {
    return("0")
  }
  # rxFromSE() unmasks a state named like a symengine constant (E, I): mask it again to parse
  .z <- tryCatch(
    identical(as.character(.rxSEparse(deparse1(.rxSEresLang(str2lang(.x))))), "0"),
    error = function(e) FALSE
  )
  if (isTRUE(.z)) "0" else .x
}

#' Third-order slots of a map3: its unique (p, q, r), first-occurrence order
#' @noRd
.rxEventSensSlots3 <- function(map3) {
  .s <- unique(map3[, c("p", "q", "r"), drop = FALSE])
  rownames(.s) <- NULL
  .s
}

#' Does no physical right-hand side read the time?
#' @noRd
.rxEventSensAuto <- function(model, states) {
  .t <- c("t", "time", "tad", "tafd", "tlast", "tfirst", "podo", "dose")
  all(vapply(
    states,
    function(.st) {
      .n <- paste0("rx__d_dt_", .st, "__")
      if (!exists(.n, envir = model, inherits = FALSE)) {
        return(FALSE)
      }
      !any(.rxEventSensFreeSyms(get(.n, envir = model)) %in% .t)
    },
    logical(1)
  ))
}

#' ev3 slot table: the trailer of the d3F buffer
#'
#' For every map3 slot (p, q, r): first-order indices, the 2nd-order table index
#' (pIdx*np2 + qIdx) and 0-based compartments of its pairs (01, 02, 12) and its
#' own compartments.  Moving-time jumps take x_tt / x_tta / x_ttt from the
#' right-hand side with a helper direction c0 (c1 for a = c0) in time's place,
#' so they need the pairs (a, c0) and (c0, c1).  A right-hand side that reads the
#' time takes them from differences along the solution (no helper direction).
#' @param map Filtered `.rxEventSensMap()` result.
#' @param useCalcJac matExp()/indLin() model.
#' @param auto `derivs$auto3`.
#' @return `NULL` without third-order compartments, else list(n3, flag, vals):
#'   flag bit 1 = fixed-time jumps, 2 = moving-time jumps too, 4 = the
#'   fixed-time fallback on each slot's own compartment only, 8 = moving-time
#'   jumps by differences in time; vals the trailer.
#' @noRd
.rxEventSensEv3Tab <- function(map, useCalcJac = FALSE, auto = TRUE) {
  .m2 <- map$map2
  .m3 <- map$map3
  if (is.null(.m3) || nrow(.m3) == 0L) {
    return(NULL)
  }
  .sl <- .rxEventSensSlots3(.m3)
  .n3 <- nrow(.sl)
  .ns <- map$nState
  .st <- map$states
  .sp <- map$sensParams
  .np <- length(.sp)
  .ok <- !is.null(.m2) &&
    nrow(.m2) > 0L &&
    is.null(map$pruned) &&
    !useCalcJac &&
    .rxEventSensLayoutOk(.st, .sp, map$map) &&
    all(c(.sl$p, .sl$q, .sl$r) %in% .sp)
  .p2 <- if (is.null(.m2)) character(0) else unique(.m2$p)
  .q2 <- if (is.null(.m2)) character(0) else unique(.m2$q)
  .np2 <- length(.q2)
  .k2 <- if (is.null(.m2)) character(0) else paste(.m2$state, .m2$p, .m2$q)
  .c2 <- function(a, b) {
    .i <- match(paste(.st, a, b), .k2)
    if (anyNA(.i)) rep(-1L, .ns) else as.integer(.m2$sensCmt[.i] - 1L)
  }
  .c2e <- function(a, b) {
    .v <- .c2(a, b)
    if (.v[1] < 0L) .c2(b, a) else .v
  }
  .i2 <- function(a, b) {
    if (a %in% .p2 && b %in% .q2) {
      return((match(a, .sp) - 1L) * .np2 + match(b, .q2) - 1L)
    }
    if (b %in% .p2 && a %in% .q2) {
      return((match(b, .sp) - 1L) * .np2 + match(a, .q2) - 1L)
    }
    -1L
  }
  .k3 <- paste(.m3$state, .m3$p, .m3$q, .m3$r)
  .slv <- unlist(lapply(seq_len(.n3), function(.s) {
    .a <- c(.sl$p[.s], .sl$q[.s], .sl$r[.s])
    .i <- match(paste(.st, .a[1], .a[2], .a[3]), .k3)
    .c3 <- if (anyNA(.i)) rep(-1L, .ns) else as.integer(.m3$sensCmt[.i] - 1L)
    c(
      match(.a, .sp) - 1L,
      .i2(.a[1], .a[2]),
      .i2(.a[1], .a[3]),
      .i2(.a[2], .a[3]),
      .c2e(.a[1], .a[2]),
      .c2e(.a[1], .a[3]),
      .c2e(.a[2], .a[3]),
      .c3
    )
  }))
  .ok <- .ok && !anyNA(.slv) && all(.slv >= 0L)
  # fixed-time fallback (matExp()/indLin(), missing pairs): each slot's first-order
  # indices and own compartments
  .w <- 6L + 4L * .ns
  .fix <- !.ok &&
    !anyNA(.slv) &&
    length(.slv) == .n3 * .w &&
    all(vapply(
      seq_len(.n3),
      function(.s) {
        .v <- .slv[(.s - 1L) * .w + seq_len(.w)]
        all(.v[1:3] >= 0L) && any(.v[6L + 3L * .ns + seq_len(.ns)] >= 0L)
      },
      logical(1)
    ))
  # helper directions for the moving-time rows
  .use <- unique(c(.sl$p, .sl$q, .sl$r))
  .c0 <- NA_character_
  for (.c in .q2[.q2 %in% .sp]) {
    if (all(vapply(setdiff(.use, .c), function(.a) .c2e(.a, .c)[1] >= 0L, logical(1)))) {
      .c0 <- .c
      break
    }
  }
  .c1 <- NA_character_
  if (!is.na(.c0)) {
    for (.c in setdiff(.sp, .c0)) {
      if (.c2e(.c0, .c)[1] >= 0L) {
        .c1 <- .c
        break
      }
    }
  }
  # without c1 the moving rows use the (c0, c0) row (stored as c0's helper block)
  .diag <- !is.na(.c0) && .c2e(.c0, .c0)[1] >= 0L
  .move <- .ok && (!auto || !is.na(.c1) || .diag)
  .hc <- unlist(lapply(.sp, function(.a) {
    if (is.na(.c0)) {
      return(rep(-1L, 2L * .ns))
    }
    if (identical(.a, .c0)) {
      return(if (.diag) rep(.c2e(.c0, .c0), 2L) else rep(-1L, 2L * .ns))
    }
    c(.c2(.a, .c0), .c2(.c0, .a))
  }))
  .flag <- as.integer(.ok) + 2L * as.integer(.move) + 4L * as.integer(.fix) + 8L * as.integer(.move && !auto)
  list(
    n3 = .n3,
    flag = .flag,
    vals = c(
      .flag,
      if (is.na(.c0)) -1L else match(.c0, .sp) - 1L,
      if (is.na(.c1)) -1L else match(.c1, .sp) - 1L,
      .hc,
      .slv
    )
  )
}

#' The names an f() expression reads that can move with the arrival time
#'
#' The time `t`, and every parameter that is not a sensitivity direction, a state,
#' a `THETA[n]`/`ETA[n]` or an internal symbol: a parameter may be a covariate the
#' data interpolate in time, which then moves with the arrival a modeled alag()
#' moves.  A reserved name keeps its symengine name (`rx_SymPy_Res_E`).
#' @param sym symbolic f() expression.
#' @param exclude Symengine names of the directions and states.
#' @return character vector of symengine names (`"t"` included when read).
#' @noRd
.rxEventSensFArriveSyms <- function(sym, exclude = character(0)) {
  .fs <- setdiff(.rxEventSensFreeSyms(sym), exclude)
  .fs[
    .fs == "t" |
      grepl("^rx_SymPy_Res_", .fs) |
      !(grepl("^rx", .fs) | grepl("[", .fs, fixed = TRUE) | grepl("^(THETA|ETA)_[0-9]+_$", .fs))
  ]
}

#' The model name of symengine name `x`, for the generated C names built on it
#' @param x symengine names.
#' @return the model names (`E` for `rx_SymPy_Res_E`).
#' @noRd
.rxEventSensModelName <- function(x) {
  sub("^rx_SymPy_Res_", "", x)
}

#' An alag() expression with its parameters read as alag() reads them
#'
#' Inside the f() rows each parameter alag() reads that may be a covariate is
#' renamed `rxEsAtDose_<name>`, which the generated code reads at the dose
#' record, as getLag() does (codegen.c).
#' @param l symbolic alag() expression.
#' @param exclude Symbols that are directions or states.
#' @return the expression with those parameters renamed.
#' @noRd
.rxEventSensLagAtDose <- function(l, exclude = character(0)) {
  for (.v in setdiff(.rxEventSensFArriveSyms(l, exclude), "t")) {
    l <- symengine::subs(
      l,
      symengine::Symbol(.v),
      symengine::Symbol(paste0("rxEsAtDose_", .rxEventSensModelName(.v)))
    )
  }
  ## alag() reads t at the dose record as well, not at the arrival, and so the
  ## history of delay(), whose clock is the arrival time
  l <- symengine::subs(l, symengine::Symbol("t"), symengine::Symbol("rxEsAtDoseTime"))
  .rxEventSensDelayShift(l, symengine::Symbol("rxEsAtDoseTime") - symengine::Symbol("t"))
}

## Whether the call `call` reads the tlast() a dose into `nm` itself sets, as one of the functions `funs`; symengine
## writes tlast() of any compartment as tlast(NaN)
.rxEventSensOwnTlast <- function(call, nm, funs = c("tlast", "tlast0")) {
  sub("\\(.*$", "", call) %in%
    funs &&
    .rxEventSensModelName(sub("^[^(]*\\((.*)\\)$", "\\1", call)) %in% c("NaN", nm)
}

#' The shift of the dose-history calls of an f() that the dose-time slots miss
#'
#' The slots give how each tlast()/tfirst() moves (.rxEventSensTlZ()).  Added
#' here: `tad0()`/`tafd0()` also read `t`, which moves by `d` with the arrival,
#' and in a steady-state bolus, whose cycles set no slots, the dose's own `tlast()`
#' moves by `d`.  A steady-state infusion reads f() before its dose is counted, so
#' its `tlast()` is the earlier dose's and keeps the slots.
#'
#' @param sym symbolic f() expression over the slot stand-ins.
#' @param calls Its history calls (.rxTlCalls()).
#' @param tz `.rxEventSensTlZ()` result, or `NULL`.
#' @param nm Compartment name of the f().
#' @param d symbolic shift of the arrival.
#' @param own How much the `tlast()` of the dose's compartment moves beyond its slots.
#' @param ownAny The same for a `tlast()` of any compartment.
#' @return `sym` with the shifts added.
#' @noRd
.rxEventSensFHist <- function(sym, calls, tz, nm, d, own, ownAny = own) {
  .slot <- if (is.null(tz)) character(0) else vapply(tz$tl$calls, function(.c) as.character(.c$call), "")
  for (.n in names(calls)) {
    .fun <- sub("\\(.*$", "", .n)
    .arg <- .rxEventSensModelName(sub("^[^(]*\\((.*)\\)$", "\\1", .n))
    .ownD <- if (.arg == "NaN") ownAny else own
    if (.rxEventSensOwnTlast(.n, nm)) {
      .add <- .ownD
    } else if (.fun %in% c("tad0", "tafd0")) {
      ## 0 until its compartment is dosed: tadOn()/tafdOn(), a symbol here
      ## (.rxEventSensCExpr())
      .on <- symengine::Symbol(paste0("rxEsOn_", sub("0$", "", .fun), "_", if (.arg != "NaN") .arg, "_rxEsOn"))
      ## tafd0() starts at tfirst(), which this dose's lag does not move
      .own <- .rxEventSensOwnTlast(.n, nm, "tad0")
      .add <- .on * (if (.own) d - .ownD else d)
    } else {
      next
    }
    .i <- match(as.character(calls[[.n]]), .slot)
    .to <- if (is.na(.i)) calls[[.n]] else symengine::Symbol(tz$z[.i])
    sym <- symengine::subs(sym, .to, .to + .add)
  }
  sym
}

#' Does an f() read the arrival so that the history its alag() reads is missing?
#'
#' The shift d of an f() row does not carry the history an alag() reads.  A
#' tad() of the dose itself is 0 there, so it is left to move with nothing; `t`,
#' another dose's tad(), tafd(), or a tad() beside a tlast()/tfirst(), has no
#' such rule and stops.
#'
#' @param sym symbolic f() expression.
#' @param follow,model the symbolic model and its follower.
#' @param nm Compartment name.
#' @param lagged Compartments whose f() moves with their alag().
#' @return `TRUE` when the history calls of the f() are to be left alone.
#' @noRd
.rxEventSensFLagHist <- function(sym, follow, model, nm, lagged) {
  if (!(nm %in% lagged) || length(.rxTlCalls(follow(get(paste0("rx_lag_", nm, "_"), envir = model)))) == 0L) {
    return(FALSE)
  }
  .calls <- names(.rxTlCalls(sym))
  .arrive <- grepl("^(tad|tafd)0?\\(", .calls)
  .own <- vapply(.calls, .rxEventSensOwnTlast, NA, nm = nm, funs = c("tad", "tad0"))
  if ("t" %in% .rxEventSensFreeSyms(sym) || any(.arrive & !.own) || (any(.own) && !all(.own))) {
    stop(
      "event sensitivities are not supported for an alag() that reads the dose history together with an f() of ",
      "the same compartment that reads t, tafd(), the tad() of another compartment, or tad() beside ",
      "tlast()/tfirst(); use eventSens = \"fd\"",
      call. = FALSE
    )
  }
  any(.own)
}

#' alag() text of each compartment whose f() reads the time, the dose history
#' or a parameter that may be a covariate
#' @param model Loaded symbolic model.
#' @param nms Compartment names with both a modeled f() and alag().
#' @param exclude Symbols that are directions or states.
#' @return Named character vector of lag text, by compartment name.
#' @noRd
.rxEventSensFLagText <- function(model, nms, exclude = character(0)) {
  .ret <- character(0)
  for (.nm in nms) {
    .fn <- paste0("rx_f_", .nm, "_")
    .ln <- paste0("rx_lag_", .nm, "_")
    if (
      exists(.fn, envir = model, inherits = FALSE) &&
        exists(.ln, envir = model, inherits = FALSE) &&
        (length(.rxEventSensFArriveSyms(get(.fn, envir = model), exclude)) > 0L ||
          length(.rxTlCalls(get(.fn, envir = model))) > 0L ||
          grepl("\\b(delay|rxDelayD[23]?)\\(", as.character(get(.fn, envir = model)), perl = TRUE))
    ) {
      ## bind first: rxFromSE() captures its argument (NSE)
      .l <- .rxEventSensLagAtDose(get(.ln, envir = model), exclude)
      .ret[.nm] <- rxFromSE(.l)
    }
  }
  .ret
}

#' Put each compartment's alag() back for the rxEsLagZero placeholder of its f() rows
#' @param tab A derivative table with `cmtName` and `expr`.
#' @param fLag Named lag text, by compartment name.
#' @return `tab` with the placeholder substituted.
#' @noRd
.rxEventSensFLag <- function(tab, fLag) {
  if (length(fLag) == 0L || is.null(tab) || nrow(tab) == 0L) {
    return(tab)
  }
  for (.i in which(tab$cmtName %in% names(fLag))) {
    tab$expr[.i] <- gsub("rxEsLagZero", paste0("(", fLag[[tab$cmtName[.i]]], ")"), tab$expr[.i], fixed = TRUE)
  }
  tab
}

#' Stand-ins for the dose times an alag() reads
#'
#' Each `tlast()`/`tfirst()` call (`tad()`/`tafd()` and their `0` forms) whose
#' dose time moves with a sensitivity parameter becomes a pseudo-state
#' `rxEsTlZ<j>`, so the total derivatives carry `d(alag)/d(tlast) * tau_p`
#' (#2537).
#'
#' @param model Loaded symbolic model.
#' @param sym The alag() expression.
#' @param states Physical state names.
#' @param params First-order sensitivity parameters.
#' @param ownOf Compartment whose own `tlast()`/`tad0()` calls get no stand-in, or `NULL`.
#' @return `NULL` when `sym` reads no moving dose time, else a list with the
#'   substituted `sym`, the pseudo-state names `z` and the `.rxTlSensInfo()`
#'   result `tl`.
#' @noRd
.rxEventSensTlZ <- function(model, sym, states, params, ownOf = NULL) {
  .tl <- .rxTlSensInfo(model, states, params, list(sym))
  if (!is.null(.tl) && !is.null(ownOf)) {
    .tl$calls <- Filter(
      function(.c) !.rxEventSensOwnTlast(as.character(.c$call), ownOf, c("tlast", "tlast0", "tad0")),
      .tl$calls
    )
  }
  if (is.null(.tl) || length(.tl$calls) == 0L) {
    return(NULL)
  }
  .z <- paste0("rxEsTlZ", seq_along(.tl$calls))
  for (.j in seq_along(.z)) {
    sym <- symengine::subs(sym, .tl$calls[[.j]]$call, symengine::Symbol(.z[.j]))
  }
  list(sym = sym, z = .z, tl = .tl)
}

#' Put the dose-time slots and calls back for the `.rxEventSensTlZ()` stand-ins
#'
#' `S^p` of a stand-in is `sgn * rx__tls_<i>__` (first order) and `S^pq` the
#' second-order slot.
#'
#' @param e symengine total derivative over the stand-ins.
#' @param tz `.rxEventSensTlZ()` result.
#' @param q2 calcSens2 parameters, in the order of the second-order slots.
#' @param slot3 Third-order slot (`list(p, q, r, s)`, `s` 0-based of `n3`), or `NULL`.
#' @param n3 Number of third-order slots.
#' @return `e` with the slots and the calls substituted.
#' @noRd
.rxEventSensTlBack <- function(e, tz, q2 = character(0), slot3 = NULL, n3 = 0L) {
  .tl <- tz$tl
  ## in a steady-state bolus its own tlast() moves by the lag instead, and its tad0() does not (.rxEventSensFHist())
  .on <- function(j) if (j %in% tz$own) 1 - symengine::S("rxEsSsRec") else 1
  .np2 <- length(q2)
  for (.j in seq_along(tz$z)) {
    .c <- .tl$calls[[.j]]
    if (!is.null(slot3)) {
      .s <- paste0("rx__sens_", tz$z[.j], "_BY_", slot3$p, "_BY_", slot3$q, "_BY_", slot3$r, "__")
      e <- symengine::subs(
        e,
        symengine::Symbol(.s),
        .on(.j) * .c$sgn * .rxTlSym(.tl, .c, 0L, np2 = .np2, s3 = slot3$s, n3 = n3)
      )
    }
    for (.p in seq_along(.tl$params)) {
      for (.q in seq_along(q2)) {
        .s <- symengine::Symbol(paste0("rx__sens_", tz$z[.j], "_BY_", .tl$params[.p], "_BY_", q2[.q], "__"))
        e <- symengine::subs(e, .s, .on(.j) * .c$sgn * .rxTlSym(.tl, .c, .p - 1L, .q - 1L, .np2))
      }
      .s <- symengine::Symbol(paste0("rx__sens_", tz$z[.j], "_BY_", .tl$params[.p], "__"))
      e <- symengine::subs(e, .s, .on(.j) * .c$sgn * .rxTlSym(.tl, .c, .p - 1L))
    }
    e <- symengine::subs(e, symengine::Symbol(tz$z[.j]), .c$call)
  }
  e
}

#' Symbolic total-derivative tables for modeled alag / F
#'
#' For each event compartment carrying a modeled `alag` (resp. `F`) and each
#' first-order sensitivity parameter, emit the total derivative
#' `d(alag_c)/dp` (resp. `d(F_c)/dp`).  These feed the runtime jump injection:
#' `d(alag)/dp` scales the `dxk/dtau` rows and `d(F)/dp` the `dxk/ddelta` rows.
#'
#' @param obj Anything `rxModelVars()`/`.rxLoadPrune()` accepts.
#' @param map Optional precomputed `.rxEventSensMap(obj)`.
#' @return list with `lag` and `f` data.frames `(cmt, cmtName, param, expr)`
#'   holding only the non-zero derivatives; `NULL` when the model has no
#'   first-order sensitivities.
#' @noRd
.rxEventSensDerivs <- function(obj, map = NULL) {
  if (is.null(map)) {
    map <- .rxEventSensMap(obj)
  }
  if (is.null(map)) {
    return(NULL)
  }
  # these are read at events: every comparison (also inside max() or abs()) has
  # its locally constant derivative, not the smoothed one
  # history functions of a parameter have its derivative (.rxSEparHistD())
  .oldStep <- .rxSEstate$stepZeroD
  .oldHist <- .rxSEstate$parHistD
  .rxSEstate$stepZeroD <- TRUE
  .rxSEstate$parHistD <- TRUE
  on.exit({
    .rxSEstate$stepZeroD <- .oldStep
    .rxSEstate$parHistD <- .oldHist
  })
  # numeric defaults (`lg <- 0.3`) stay symbolic so their derivatives survive
  # lazy: the costly symbolic load runs only if a modeled alag/F/rate/dur reads it
  delayedAssign(".model", .rxLoadPrune(obj, doConst = FALSE))
  .states <- map$states
  .params <- map$sensParams
  .cmtName <- function(cmt) map$states[match(cmt, map$stateCmt)]
  ## A bolus, data-duration infusion, replace or multiply reads f() at the
  ## moving arrival time t0 + alag(p); a data-rate infusion at the raw dose time.  Differentiate
  ## f(t + D) with D = rxEsFArrive*(alag - rxEsLagZero) and set rxEsLagZero back to alag
  ## (.rxEventSensFLag()): the derivatives carry the chain rule through the
  ## arrival time where rxEsFArrive is 1 (.rxEventSensCExpr()).  A parameter f()
  ## reads may be a covariate interpolated in time: it moves with the arrival by
  ## its Taylor series in D, sum over n of rxEsSlope<n>_v * D^n/n!, with the n-th
  ## time derivatives at the arrival (_rxCovSlopeP(); 0 for a step covariate or
  ## a parameter) up to the model's highest sensitivity order.  The alag() in D
  ## reads its parameters as alag() does (rxEsAtDose_v)
  .fExclude <- .rxSEres(c(.states, .params))
  .follow <- function(sym) .rxSEfollow(.model, sym, by = .fExclude)
  .fLag <- .rxEventSensFLagText(.model, intersect(.cmtName(map$fCmt), .cmtName(map$lagCmt)), .fExclude)
  .fOrd <- if (!is.null(map$map3)) {
    3L
  } else if (!is.null(map$map2)) {
    2L
  } else {
    1L
  }
  ## the expression and its dose-time stand-ins (NULL: it reads no moving dose
  ## time).  At third order (`slots` = FALSE) f() takes the dose's own tlast()/tad0()
  ## from the shift of the arrival, and only the other dose times from slots
  .symOf <- function(symName, nm, kind, slots = TRUE) {
    .sym <- .follow(get(symName, envir = .model))
    if (kind != "f") {
      ## (an alag() that reads a moving dose time is refused at third order, `slots` = FALSE)
      return(list(sym = .sym, tz = .tlZ(.sym, kind)))
    }
    .lagHist <- .rxEventSensFLagHist(.sym, .follow, .model, nm, names(.fLag))
    .calls <- if (.lagHist) list() else .rxTlCalls(.sym)
    .tz <- if (!.lagHist) .rxEventSensTlZ(.model, .sym, .states, .params, ownOf = if (!slots) nm)
    if (!is.null(.tz)) {
      .sym <- .tz$sym
      .slot <- vapply(.tz$tl$calls, function(.c) as.character(.c$call), "")
      .own <- vapply(names(.calls), .rxEventSensOwnTlast, NA, nm = nm, funs = c("tlast", "tlast0", "tad0"))
      .tz$own <- match(vapply(.calls[.own], as.character, ""), .slot)
    }
    if (!(nm %in% names(.fLag))) {
      return(list(sym = .sym, tz = .tz))
    }
    .l <- .rxEventSensLagAtDose(.follow(get(paste0("rx_lag_", nm, "_"), envir = .model)), .fExclude)
    .dl <- .l - symengine::S("rxEsLagZero")
    .d <- symengine::S("rxEsFArrive") * .dl
    .sym <- if (slots) {
      .rxEventSensFHist(.sym, .calls, .tz, nm, .d, symengine::S("rxEsSsRec") * .d)
    } else {
      .ownRec <- paste0(c("rxEsOwnRec", "rxEsAnyRec"), map$stateCmt[match(nm, .states)])
      .rxEventSensFHist(
        .sym,
        .calls,
        .tz,
        nm,
        .d,
        symengine::Symbol(.ownRec[1]) * .dl,
        symengine::Symbol(.ownRec[2]) * .dl
      )
    }
    .syms <- .rxEventSensFArriveSyms(.sym, .fExclude)
    # placeholders first, so no inserted expression is substituted again
    .ph <- function(v) symengine::Symbol(paste0("rxEsPh_", .rxEventSensModelName(v)))
    for (.v in .syms) {
      .sym <- symengine::subs(.sym, symengine::Symbol(.v), .ph(.v))
    }
    # before D goes in: the delay() in its alag() stays at the dose record
    .sym <- .rxEventSensDelayShift(.sym, .d)
    for (.v in .syms) {
      .to <- symengine::Symbol(.v)
      if (.v == "t") {
        .to <- .to + .d
      } else {
        for (.n in seq_len(.fOrd)) {
          .sl <- symengine::Symbol(paste0("rxEsSlope", .n, "_", .rxEventSensModelName(.v)))
          .to <- .to + .sl * .d^.n / factorial(.n)
        }
      }
      .sym <- symengine::subs(.sym, .ph(.v), .to)
    }
    ## .tlD() differentiates the stand-in expression: the shifted one
    if (!is.null(.tz)) {
      .tz$sym <- .sym
    }
    list(sym = .sym, tz = .tz)
  }
  .q2All <- if (is.null(map$map2)) character(0) else unique(map$map2$q)
  ## an alag(), rate() or dur() that reads tlast()/tfirst() also moves with the
  ## earlier doses' lag (.rxEventSensTlZ())
  .tlZ <- function(sym, kind) {
    if (kind != "f") .rxEventSensTlZ(.model, sym, .states, .params)
  }
  .tlD <- function(sym, tz, kind, p, q = NULL) {
    if (is.null(tz)) {
      return(if (is.null(q)) .rxEventSensDExpr(.model, sym, p, .states) else .rxEventSensD2Expr(sym, p, q, .states))
    }
    .st <- c(.states, tz$z)
    .d <- if (is.null(q)) .rxEventSensDSym(tz$sym, p, .st) else .rxEventSensD2Sym(tz$sym, p, q, .st)
    if (is.null(.d)) {
      return("0")
    }
    .d <- .rxEventSensTlBack(.d, tz, .q2All)
    .rxEventSensFromSE(.d)
  }
  ## third order of slot s of `.slots3`
  .tlD3 <- function(sym, tz, s) {
    .p <- .slots3$p[s]
    .q <- .slots3$q[s]
    .r <- .slots3$r[s]
    if (is.null(tz)) {
      return(.rxEventSensD3Expr(sym, .p, .q, .r, .states))
    }
    .d <- .rxEventSensD3Expr(tz$sym, .p, .q, .r, c(.states, tz$z), text = FALSE)
    if (is.null(.d)) {
      return("0")
    }
    .d <- .rxEventSensTlBack(.d, tz, .q2All, list(p = .p, q = .q, r = .r, s = s - 1L), nrow(.slots3))
    .rxEventSensFromSE(.d)
  }
  .build <- function(cmts, kind) {
    .rows <- list()
    for (.c in cmts) {
      .nm <- .cmtName(.c)
      .symName <- paste0("rx_", kind, "_", .nm, "_")
      if (!exists(.symName, envir = .model, inherits = FALSE)) {
        next
      }
      .s <- .symOf(.symName, .nm, kind)
      for (.p in .params) {
        .e <- .tlD(.s$sym, .s$tz, kind, .p)
        if (.e != "0" && .e != "0.0") {
          .rows[[length(.rows) + 1L]] <-
            data.frame(cmt = .c, cmtName = .nm, param = .p, expr = .e, stringsAsFactors = FALSE)
        }
      }
    }
    if (length(.rows) == 0L) {
      return(data.frame(
        cmt = integer(0),
        cmtName = character(0),
        param = character(0),
        expr = character(0),
        stringsAsFactors = FALSE
      ))
    }
    do.call(rbind, .rows)
  }
  ## 2nd-order tables (Hessian jump path), indexed (cmt, p, q); built only
  ## when map2 is present
  .build2 <- function(cmts, kind) {
    if (is.null(map$map2)) {
      return(data.frame(
        cmt = integer(0),
        cmtName = character(0),
        p = character(0),
        q = character(0),
        expr = character(0),
        stringsAsFactors = FALSE
      ))
    }
    .p2 <- unique(map$map2$p)
    .q2 <- unique(map$map2$q)
    .mir <- .rxEventSensMirror2(map$map2)
    .rows <- list()
    for (.c in cmts) {
      .nm <- .cmtName(.c)
      .symName <- paste0("rx_", kind, "_", .nm, "_")
      if (!exists(.symName, envir = .model, inherits = FALSE)) {
        next
      }
      .s <- .symOf(.symName, .nm, kind)
      for (.p in .p2) {
        for (.q in .q2) {
          .e <- .tlD(.s$sym, .s$tz, kind, .p, .q)
          if (.e != "0" && .e != "0.0") {
            if (length(.mir)) {
              .m <- gregexpr("rx__sens_[A-Za-z0-9_.]+", .e)
              regmatches(.e, .m) <- lapply(regmatches(.e, .m), function(x) {
                .w <- x %in% names(.mir)
                x[.w] <- .mir[x[.w]]
                x
              })
            }
            .rows[[length(.rows) + 1L]] <-
              data.frame(cmt = .c, cmtName = .nm, p = .p, q = .q, expr = .e, stringsAsFactors = FALSE)
          }
        }
      }
    }
    if (length(.rows) == 0L) {
      return(data.frame(
        cmt = integer(0),
        cmtName = character(0),
        p = character(0),
        q = character(0),
        expr = character(0),
        stringsAsFactors = FALSE
      ))
    }
    do.call(rbind, .rows)
  }
  ## 3rd-order tables over map3's (p, q, r) slots (first-occurrence order),
  ## indexed (cmt, slot); every kind (ev3 jumps)
  .slots3 <- if (is.null(map$map3)) NULL else .rxEventSensSlots3(map$map3)
  .build3 <- function(cmts, kind) {
    .rows <- list()
    for (.c in if (is.null(.slots3)) integer(0) else cmts) {
      .nm <- .cmtName(.c)
      .symName <- paste0("rx_", kind, "_", .nm, "_")
      if (!exists(.symName, envir = .model, inherits = FALSE)) {
        next
      }
      .s3 <- .symOf(.symName, .nm, kind, slots = FALSE)
      if (kind == "lag" && !is.null(.s3$tz)) {
        stop(
          "third-order event sensitivities (calcSens3) are not supported for an alag() that reads ",
          "tad()/tlast()/tafd()/tfirst() of a dose with a modeled alag(); use eventSens = \"fd\"",
          call. = FALSE
        )
      }
      for (.s in seq_len(nrow(.slots3))) {
        .e <- .tlD3(.s3$sym, .s3$tz, .s)
        if (.e != "0" && .e != "0.0") {
          .rows[[length(.rows) + 1L]] <-
            data.frame(cmt = .c, cmtName = .nm, slot = .s, expr = .e, stringsAsFactors = FALSE)
        }
      }
    }
    if (length(.rows) == 0L) {
      return(data.frame(
        cmt = integer(0),
        cmtName = character(0),
        slot = integer(0),
        expr = character(0),
        stringsAsFactors = FALSE
      ))
    }
    do.call(rbind, .rows)
  }
  ## d(F)/dq table: the first-order total derivative evaluated at the
  ## calcSens2 parameters, indexed (cmt, q) in calcSens2's own index space so
  ## the C buffer shares the same qIdx as d2Lag/d2F (no runtime remap)
  .buildQ <- function(cmts, kind, qParams) {
    .rows <- list()
    for (.c in cmts) {
      .nm <- .cmtName(.c)
      .symName <- paste0("rx_", kind, "_", .nm, "_")
      if (!exists(.symName, envir = .model, inherits = FALSE)) {
        next
      }
      .s <- .symOf(.symName, .nm, kind)
      for (.q in qParams) {
        .e <- .tlD(.s$sym, .s$tz, kind, .q)
        if (.e != "0" && .e != "0.0") {
          .rows[[length(.rows) + 1L]] <-
            data.frame(cmt = .c, cmtName = .nm, param = .q, expr = .e, stringsAsFactors = FALSE)
        }
      }
    }
    if (length(.rows) == 0L) {
      return(data.frame(
        cmt = integer(0),
        cmtName = character(0),
        param = character(0),
        expr = character(0),
        stringsAsFactors = FALSE
      ))
    }
    do.call(rbind, .rows)
  }
  ## d(f_k)/dq table: the total derivative of the physical right-hand side
  ## rx__d_dt_<k>__ wrt a calcSens2 parameter (partial + sum_l df_k/dx_l * S^q_l).
  ## The runtime evaluates it before and after the dose so the 2nd-order dtau
  ## row gets d/dq [f_k(x-) - f_k(x+)] exactly.  Indexed (cmt, k, q): cmt = the
  ## lag-carrying compartment, k = 0-based physical-state row.
  .buildRhsQ <- function(cmts) {
    if (is.null(map$map2)) {
      return(data.frame(
        cmt = integer(0),
        k = integer(0),
        q = character(0),
        expr = character(0),
        stringsAsFactors = FALSE
      ))
    }
    .q2 <- unique(map$map2$q)
    .rows <- list()
    .tl <- if (length(cmts) > 0L) .rxTlSensInfo(.model, .states, .params)
    for (.c in cmts) {
      for (.kIdx in seq_along(.states)) {
        .kName <- .states[.kIdx]
        .fSymName <- paste0("rx__d_dt_", .kName, "__")
        if (!exists(.fSymName, envir = .model, inherits = FALSE)) {
          next
        }
        .fSym <- get(.fSymName, envir = .model)
        for (.q in .q2) {
          .dF <- .rxEventSensDSym(.fSym, .q, .states)
          # the dose time tlast()/tfirst() read moves with q
          .qp <- match(.q, .params) - 1L
          for (.tc in if (is.na(.qp)) NULL else .tl$calls) {
            .t <- .rxTlD(.fSym, .tc$call) * .tc$sgn * .rxTlSym(.tl, .tc, .qp)
            if (paste(.t) != "0") .dF <- if (is.null(.dF)) .t else .dF + .t
          }
          if (is.null(.dF)) {
            next
          }
          .e <- .rxEventSensFromSE(.dF)
          if (.e != "0" && .e != "0.0") {
            .rows[[length(.rows) + 1L]] <-
              data.frame(cmt = .c, k = .kIdx - 1L, q = .q, expr = .e, stringsAsFactors = FALSE)
          }
        }
      }
    }
    if (length(.rows) == 0L) {
      return(data.frame(
        cmt = integer(0),
        k = integer(0),
        q = character(0),
        expr = character(0),
        stringsAsFactors = FALSE
      ))
    }
    do.call(rbind, .rows)
  }
  ## explicit time partial d(f_k)/dt (t, time, tad, tafd): the moving-lag
  ## 2nd-order row's d(saltation)/dtau reads it on both sides of the event
  .buildRhsT <- function(cmts) {
    .e <- character(0)
    .k <- integer(0)
    if (length(cmts) == 0L || is.null(map$map2)) {
      return(data.frame(k = .k, expr = .e, stringsAsFactors = FALSE))
    }
    for (.kIdx in seq_along(.states)) {
      .fSymName <- paste0("rx__d_dt_", .states[.kIdx], "__")
      if (!exists(.fSymName, envir = .model, inherits = FALSE)) {
        next
      }
      .fSym <- get(.fSymName, envir = .model)
      # J v from the instantaneous Jacobian has no delayed-state term: a
      # delay() right-hand side takes f_t by a central difference in time,
      # which moves the delay() lookups with t (#1922)
      if (grepl("\\b(delay|rxDelayD[23]?)\\(", as.character(.fSym), perl = TRUE)) {
        .e <- data.frame(k = integer(0), expr = character(0), stringsAsFactors = FALSE)
        return(structure(.e, rxFtFd = TRUE))
      }
      .tc <- .rxEventSensTadDt(.fSym)
      if (!("t" %in% .rxEventSensFreeSyms(.fSym)) && length(.tc) == 0L) {
        next
      }
      .x <- .rxEventSensFromSE(symengine::D(.fSym, symengine::S("t")))
      .x <- paste(c(.x, .tc), collapse = " + ")
      if (.x != "0") {
        .k <- c(.k, .kIdx - 1L)
        .e <- c(.e, .x)
      }
    }
    data.frame(k = .k, expr = .e, stringsAsFactors = FALSE)
  }
  ## d(f_k)/dp_j for every model parameter p_j the right-hand side reads (a
  ## sensitivity parameter can be a covariate too): with an interpolated
  ## covariate c, f_t gets d(f_k)/dc * dc/dt at run time (_esFtCov()).  j is
  ## the 0-based parameter index (rxModelVars()$params).
  .buildRhsC <- function(cmts) {
    .e <- character(0)
    .k <- integer(0)
    .j <- integer(0)
    if (length(cmts) == 0L || is.null(map$map2)) {
      return(data.frame(k = .k, par = .j, expr = .e, stringsAsFactors = FALSE))
    }
    .mp <- rxModelVars(obj)$params
    .mpSE <- .rxSEres(gsub("^(THETA|ETA)\\[([0-9]+)\\]$", "\\1_\\2_", .mp))
    .skip <- c(.rxSEres(.states), "t")
    for (.kIdx in seq_along(.states)) {
      .fSymName <- paste0("rx__d_dt_", .states[.kIdx], "__")
      if (!exists(.fSymName, envir = .model, inherits = FALSE)) {
        next
      }
      .fSym <- get(.fSymName, envir = .model)
      .fv <- .rxEventSensFreeSyms(.fSym)
      # nlmixr2's THETA[n] / ETA[n] are never data columns
      for (.jj in which(.mpSE %in% setdiff(.fv, .skip) & !grepl("^(THETA|ETA)_[0-9]+_$", .mpSE))) {
        .x <- .rxEventSensFromSE(symengine::D(.fSym, symengine::Symbol(.mpSE[.jj])))
        if (.x != "0") {
          .k <- c(.k, .kIdx - 1L)
          .j <- c(.j, .jj - 1L)
          .e <- c(.e, .x)
        }
      }
    }
    data.frame(k = .k, par = .j, expr = .e, stringsAsFactors = FALSE)
  }
  .buildRhsPar <- function() {
    if (is.null(map$map3) || !length(c(map$lagCmt, map$fCmt, map$rateCmt, map$durCmt))) {
      return(character(0))
    }
    .mv <- rxModelVars(obj)
    .mp <- .mv$params
    .mpSE <- .rxSEres(gsub("^(THETA|ETA)\\[([0-9]+)\\]$", "\\1_\\2_", .mp))
    .fv <- unlist(lapply(paste0("rx__d_dt_", .states, "__"), function(.n) {
      if (exists(.n, envir = .model, inherits = FALSE)) .rxEventSensFreeSyms(get(.n, envir = .model))
    }))
    .keep <- !grepl("^(THETA|ETA)\\[[0-9]+\\]$", .mp)
    # an lhs that lag() keeps as a symbol, or its snapshot, may carry any covariate
    if (any(.fv %in% .rxSEres(.mv$lhs) | grepl("^rx_(lag|lead|diff)0?v[0-9]+_", .fv))) {
      return(.mp[.keep])
    }
    .mp[.mpSE %in% setdiff(.fv, c(.rxSEres(.states), "t")) & .keep]
  }
  .ret <- list(
    lag = .build(map$lagCmt, "lag"),
    f = .build(map$fCmt, "f"),
    rate = .build(map$rateCmt, "rate"),
    dur = .build(map$durCmt, "dur"),
    f2 = .build2(map$fCmt, "f"),
    lag2 = .build2(map$lagCmt, "lag"),
    rate2 = .build2(map$rateCmt, "rate"),
    dur2 = .build2(map$durCmt, "dur"),
    f3 = .build3(map$fCmt, "f"),
    lag3 = .build3(map$lagCmt, "lag"),
    rate3 = .build3(map$rateCmt, "rate"),
    dur3 = .build3(map$durCmt, "dur"),
    ## the physical right-hand side reads no time, so the ev3 moving-time jumps
    ## take its time derivatives from the sensitivity rows (else differences)
    auto3 = is.null(map$map3) ||
      !length(c(map$lagCmt, map$fCmt, map$rateCmt, map$durCmt)) ||
      .rxEventSensAuto(.model, .states),
    ## model parameters the physical right-hand side reads: an interpolated
    ## covariate among them refuses a moving ev3 jump (.rxEventSens3CovCheck())
    rhsPar = .buildRhsPar(),
    fq = .buildQ(map$fCmt, "f", .q2All),
    lagRhsQ = .buildRhsQ(map$lagCmt),
    lagRhsT = .buildRhsT(map$lagCmt),
    lagRhsC = .buildRhsC(map$lagCmt),
    ## FALSE when some state has no symbolic right-hand side (matExp()), so the
    ## runtime falls back to the calc_jac linearization
    lagRhsQOk = length(map$lagCmt) == 0L ||
      all(vapply(paste0("rx__d_dt_", .states, "__"), exists, logical(1), envir = .model)),
    ## d(alag)/dq safety guard: when q also drives the same event's alag,
    ## the product-rule 2nd-order dtau row misses a Leibniz/moving-boundary
    ## term (dS^p_k/dt * dLag_q[c]); this table lets the runtime skip those
    ## (cmt, q) pairs rather than inject a wrong nonzero value.
    lagQ = .buildQ(map$lagCmt, "lag", .q2All),
    ## d(dur)/dq for the quotient-rule 2nd derivative of rate=F*amt/dur,
    ## in calcSens2's own index space (like fq/lagQ)
    durQ = .buildQ(map$durCmt, "dur", .q2All)
  )
  for (.k in c("f", "f2", "f3", "fq")) {
    .ret[[.k]] <- .rxEventSensFLag(.ret[[.k]], .fLag)
  }
  # only a model with mtime(), or with a switch on the dose clock that can move (a modeled
  # alag(), or a threshold with a parameter), needs the symbolic model here
  .mv <- tryCatch(rxModelVars(obj), error = function(e) NULL)
  .txt <- if (is.null(.mv)) "" else .mv$model[["normModel"]]
  .clock <- (length(map$lagCmt) > 0L || grepl("rx_tswc_", .txt, fixed = TRUE)) &&
    grepl("(^|[^A-Za-z0-9_.])(tad|tafd|tlast|tfirst)0?[(]", .txt)
  if (!.clock && !isTRUE(as.integer(.mv$nMtime) > 0L)) {
    return(.ret)
  }
  .ret$mt <- .rxEventSensMtime(obj, map, .model, function(sym, p, q = NULL) {
    .tlD(sym, .rxEventSensTlZ(.model, sym, .states, .params), "lag", p, q)
  })
  .rxEventSensMtimeInline(.ret, .model)
}

#' C order of a model's mtime() variables
#'
#' The parser numbers the mtime() variables (EVID 10 + k) in the order they
#' first appear in the model, which for a generated model is the order of the
#' declarations it starts with.
#'
#' @param obj model
#' @param vars mtime() variable names
#' @return `vars` in C order
#' @noRd
.rxEventSensMtimeOrder <- function(obj, vars) {
  # string literals (printf()) hold no symbols
  .txt <- gsub("\"([^\"\\\\]|\\\\.)*\"", "", paste(rxNorm(obj), collapse = "\n"))
  # a symbol never follows a digit (the e of 1e-10)
  .tok <- regmatches(.txt, gregexpr("(?<![A-Za-z0-9_.])[A-Za-z_.][A-Za-z0-9_.]*", .txt, perl = TRUE))[[1]]
  vars[order(match(sub("^rx_SymPy_Res_", "", vars), .tok))]
}

#' Drop the derivatives of comparisons from symengine text
#'
#' Between two switches a comparison is constant, so its derivative is 0 there
#' (the jump at the switch is a separate term).
#'
#' @param txt symengine expression text
#' @return `txt` with every `Derivative(rxGeq(...), .)` (and its `Subs()`) 0
#' @noRd
.rxEventSensDropCmpD <- function(txt) {
  .re <- "(Subs\\()?Derivative\\(rx(Geq|Leq|Lt|Gt|Eq|Neq|And|Or|Not)\\("
  repeat {
    .m <- regexpr(.re, txt)
    if (.m < 0L) {
      break
    }
    .ch <- strsplit(substring(txt, .m), "", fixed = TRUE)[[1]]
    .dep <- cumsum((.ch == "(") - (.ch == ")"))
    .e <- which(.dep == 0L & .ch == ")")[1L]
    txt <- paste0(substr(txt, 1L, .m - 1L), "0", substring(txt, .m + .e))
  }
  txt
}

#' The time derivative of a right-hand side through its tad0()/tafd0() calls
#'
#' They stay calls in symengine and read t: d/dt of each is 1 once the dose
#' landed, 0 before it (`tadOn()`/`tafdOn()`, see `.rxEventSensCExpr()`).
#'
#' @param f symengine right-hand side
#' @return character vector of terms, empty when there is none
#' @noRd
.rxEventSensTadDt <- function(f) {
  .tc <- .rxTlCalls(f)
  .tc <- .tc[grepl("^(tad0|tafd0)\\(", names(.tc))]
  .ret <- character(0)
  for (.call in .tc) {
    .d <- .rxEventSensFromSE(.rxTlD(f, .call))
    if (.d == "0") {
      next
    }
    # rxFromSE() maps a reserved state name (rx_SymPy_Res_e) back; the
    # branch keeps a d(f)/d(tad0) singular at 0 (tad0^0.5) from giving
    # Inf*0 before the first dose
    .on <- sub("^(tad|tafd)0", "\\1On", rxFromSE(.call)) # NSE: a plain variable
    .ret <- c(.ret, paste0("ifelse(", .on, " != 0.0, ", .d, ", 0.0)"))
  }
  .ret
}

#' The switches of the right-hand side at a fixed time after a dose
#'
#' A switch at the dose itself (`tad() > 0`, `t > tlast()`) has the dose's jump
#' and is none of these.
#'
#' @param model symengine environment
#' @param states state names
#' @param params sensitivity parameters
#' @param second second-order sensitivities (none with delay())
#' @return list `root`: the distinct switch times `tlast(x) + g`; `refused`: the
#'   comparisons that move with `params` and have no such root
#' @noRd
.rxClockSwitches <- function(model, states, params, second = FALSE) {
  .st <- .rxSEres(states)
  .root <- .refused <- list()
  .rhs <- lapply(states, function(.s) get0(paste0("rx__d_dt_", .s, "__"), envir = model, inherits = FALSE))
  .delay <- second && any(grepl("\\b(delay|rxDelayD[23]?)\\(", vapply(.rhs, paste, "", collapse = ""), perl = TRUE))
  .walk <- function(e) {
    if (is.numeric(e)) {
      return(invisible())
    }
    .a <- symengine::get_args(e)
    if (
      symengine::get_type(e) == "FunctionSymbol" &&
        symengine::get_name(e) %in% c("rxGeq", "rxGt", "rxLeq", "rxLt") &&
        length(.rxTlCalls(e)) > 0L
    ) {
      .r <- .rxClockRoot(.a[[1L]] - .a[[2L]])
      if (is.null(.r) || .delay || any(.rxEventSensFreeSyms(.r$g) %in% c("t", .st))) {
        .e <- .rxClockThaw(model, e)
        if (.rxClockMoves(model, states, params, .e)) .refused[[as.character(.e)]] <<- .e
      } else if (paste(.r$g) != "0") {
        .root[[as.character(.r$root)]] <<- .r$root
      }
      return(invisible())
    }
    for (.i in seq_along(.a)) {
      .walk(.a[[.i]])
    }
    invisible()
  }
  for (.f in .rhs) {
    if (!is.null(.f)) .walk(.f)
  }
  list(root = unname(.root), refused = unname(.refused))
}

#' Moving-time tables of the mtime() declarations
#'
#' An mtime() whose time tau depends on a sensitivity parameter is an event at a
#' moving time: a right-hand side switching there (`t >= tsw`) jumps the
#' sensitivities by (f(tau-) - f(tau+)) d(tau)/dp.  This builds d(tau_k)/dp,
#' d2(tau_k)/dp/dq, the values tau_k, and for second order the partial time
#' derivative of the right-hand side between switches and the parameters it
#' reads (`_esMtJump()` in rxode2parseHandleEvid.h).
#'
#' @param obj model
#' @param map `.rxEventSensMap()` result
#' The switches on the dose clock (`tad() > 1`) follow the mtime() ones: each is
#' an event at `tlast() + g` after every dose (`_esClockArm()`).
#'
#' @param model symengine environment of `obj`
#' @param tlD derivative of an expression whose dose times move (`.rxEventSensDerivs()`)
#' @return list `(n, d1, d2, val, ft, par)`, `NULL` when no switch moves
#' @noRd
.rxEventSensMtime <- function(obj, map, model, tlD) {
  .mv <- rxModelVars(obj)
  .n <- as.integer(.mv$nMtime)
  if (length(.n) == 0L || is.na(.n)) {
    .n <- 0L
  }
  .vars <- model$..mtimeOrd
  if (length(.vars) != .n) {
    stop("event sensitivities: could not load the model's mtime() declarations", call. = FALSE)
  }
  .vars <- .rxEventSensMtimeOrder(obj, .vars)
  .states <- map$states
  .params <- map$sensParams
  .q2 <- if (is.null(map$map2)) character(0) else unique(map$map2$q)
  .rhs <- lapply(.vars, function(.v) {
    .rxSEfollow(model, get(paste0("rx__mtimeRhs_", .v, "__"), envir = model), by = .rxSEres(c(.states, .params)))
  })
  .d1 <- .d2 <- .val <- NULL
  .mtUsed <- character(0)
  for (.k in seq_along(.vars)) {
    .sym <- .rhs[[.k]]
    .val <- rbind(.val, data.frame(k = .k - 1L, expr = rxFromSE(.sym), stringsAsFactors = FALSE))
    .fv <- .rxEventSensFreeSyms(.sym)
    for (.p in .params) {
      .e <- .rxEventSensDExpr(model, .sym, .p, .states)
      if (.e %in% c("0", "0.0")) {
        next
      }
      if (any(.rxSEres(.states) %in% .fv)) {
        stop(
          "event sensitivities: mtime(",
          .vars[.k],
          ") depends on a state and on the sensitivity parameter '",
          .p,
          "'; the moving-time jump is not supported",
          call. = FALSE
        )
      }
      # the switch of a time that moves with t is not at tau_p
      if ("t" %in% .fv || grepl("\\b(tad|tafd|tlast|tfirst|dose|podo)0?\\(", rxFromSE(.sym), perl = TRUE)) {
        stop(
          "event sensitivities: mtime(",
          .vars[.k],
          ") depends on time and on the sensitivity parameter '",
          .p,
          "'; the moving-time jump is not supported",
          call. = FALSE
        )
      }
      .mtUsed <- unique(c(.mtUsed, .fv))
      .d1 <- rbind(.d1, data.frame(k = .k - 1L, param = .p, expr = .e, stringsAsFactors = FALSE))
    }
    for (.p in .params) {
      for (.q in .q2) {
        .e <- .rxEventSensD2Expr(.sym, .p, .q, .states)
        if (!(.e %in% c("0", "0.0"))) {
          .d2 <- rbind(.d2, data.frame(k = .k - 1L, p = .p, q = .q, expr = .e, stringsAsFactors = FALSE))
        }
      }
    }
  }
  .moves <- !is.null(.d1)
  if (.moves && length(model$..mtimeCmpExpr) > 0L) {
    stop(
      "event sensitivities: '",
      model$..mtimeCmpExpr[1L],
      "' compares time with an expression of an ",
      "mtime() variable that moves with a sensitivity parameter; compare time with the variable itself ",
      "(as `t >= tsw`)",
      call. = FALSE
    )
  }
  if (!is.null(map$map3)) {
    # third order: the comparison's derivative is 0 (one warning, .rxTimeSwitchCheck())
    return(NULL)
  }
  if (.moves && length(.mv$indLin) > 0L) {
    stop(
      "event sensitivities: an mtime() that moves with a sensitivity parameter is not supported with matExp()/indLin()",
      call. = FALSE
    )
  }
  .clk <- if (length(.mv$indLin) == 0L) .rxClockSwitches(model, .states, .params, length(.q2) > 0L)$root
  .mv1 <- vapply(.clk, function(.r) any(vapply(.params, function(.p) tlD(.r, .p) != "0", NA)), NA)
  ## the switches on the dose clock that do not move have no event, but may fall on one that does
  .clkFix <- .clk[!.mv1]
  .clk <- .clk[.mv1]
  for (.r in .clk) {
    .k <- nrow(.val)
    if (is.null(.k)) {
      .k <- 0L
    }
    .val <- rbind(.val, data.frame(k = .k, expr = rxFromSE(.r), stringsAsFactors = FALSE))
    .mtUsed <- unique(c(.mtUsed, setdiff(.rxEventSensFreeSyms(.r), .rxSEres(.states))))
    for (.p in .params) {
      .d1 <- rbind(.d1, data.frame(k = .k, param = .p, expr = tlD(.r, .p), stringsAsFactors = FALSE))
      for (.q in .q2) {
        .d2 <- rbind(.d2, data.frame(k = .k, p = .p, q = .q, expr = tlD(.r, .p, .q), stringsAsFactors = FALSE))
      }
    }
  }
  if (is.null(.d1)) {
    return(NULL)
  }
  .d1 <- .d1[.d1$expr != "0", , drop = FALSE]
  if (!is.null(.d2)) {
    .d2 <- .d2[.d2$expr != "0", , drop = FALSE]
  }
  .ft <- NULL
  .mp <- .mv$params
  .mpSE <- .rxSEres(gsub("^(THETA|ETA)\\[([0-9]+)\\]$", "\\1_\\2_", .mp))
  # a covariate stays flagged even when it is a sensitivity parameter
  .skip <- .rxSEres(.states)
  .used <- character(0)
  .flag <- function(u) which(.mpSE %in% setdiff(u, .skip) & !grepl("^(THETA|ETA)_[0-9]+_$", .mpSE)) - 1L
  if (length(.q2) == 0L) {
    # the parameters the right-hand side reads (a covariate step at tau)
    for (.st in .states) {
      .fn <- paste0("rx__d_dt_", .st, "__")
      if (exists(.fn, envir = model, inherits = FALSE)) {
        .used <- unique(c(.used, .rxEventSensFreeSyms(get(.fn, envir = model))))
      }
    }
  } else {
    for (.j in seq_along(.states)) {
      .fn <- paste0("rx__d_dt_", .states[.j], "__")
      if (!exists(.fn, envir = model, inherits = FALSE)) {
        stop(
          "event sensitivities: second order at a moving mtime() needs the symbolic right-hand side of '",
          .states[.j],
          "'",
          call. = FALSE
        )
      }
      .f <- get(.fn, envir = model)
      if (grepl("\\bdelay\\(", rxFromSE(.f), perl = TRUE)) {
        stop(
          "event sensitivities: second order at a moving mtime() does not support delay() in the right-hand side",
          call. = FALSE
        )
      }
      .fv <- .rxEventSensFreeSyms(.f)
      .used <- unique(c(.used, .fv))
      .tad <- .rxEventSensTadDt(.f)
      if (!("t" %in% .fv) && length(.tad) == 0L) {
        next
      }
      .dt <- .rxEventSensDropCmpD(as.character(symengine::D(.f, symengine::S("t"))))
      # simplify the terms with a factor 0; a text symengine cannot parse is translated as it is
      .dt <- tryCatch(.rxSEparse(.dt), error = function(e) .dt)
      .x <- rxFromSE(.dt) # NSE: a plain variable
      .x <- paste(c(.x, .tad), collapse = " + ")
      if (!(.x %in% c("0", "0.0"))) {
        .ft <- rbind(.ft, data.frame(j = .j - 1L, expr = .x, stringsAsFactors = FALSE))
      }
    }
  }
  list(
    n = nrow(.val),
    clock = length(.clk) > 0L,
    d1 = .d1,
    d2 = .d2,
    val = .val,
    ft = .ft,
    par = .flag(.used),
    mtPar = .flag(.mtUsed),
    npar = length(.mv$params),
    fix = .rxEventSensFixedSwitch(
      model,
      .states,
      .vars,
      vapply(.clk, function(.r) rxFromSE(.r), ""),
      vapply(.clkFix, function(.r) rxFromSE(.r), "")
    )
  )
}

#' Times of the right-hand side's switches that are not mtime() records
#'
#' `_esMtJump()` takes the jump of the whole right-hand side across a moving
#' tau_k, so a second switch at the same time (`t >= 2` with tau_k = 2) would
#' add its own jump to tau_k's.  These are the other switch times: for every
#' comparison `a op b` whose difference `d = a - b` is linear in time, the
#' time-free root `g = t - d / (dd/dt)` (`t >= 2`, `t - 2 >= 0`, `2 * t >= 4`),
#' unless `g` is an mtime() variable (those are records, checked at run time
#' against each other); the solve fails when one of them falls on a moving
#' tau_k.
#'
#' @param model symengine environment
#' @param states state names
#' @param mtVars mtime() variable names
#' @param clock switch times on the dose clock that have their own event
#' @param clockFix switch times on the dose clock that do not move
#' @return data frame `(expr)` of switch-time expressions, `NULL` when none
#' @noRd
.rxEventSensFixedSwitch <- function(model, states, mtVars, clock = character(0), clockFix = character(0)) {
  .cmp <- c("rxGeq", "rxGt", "rxLeq", "rxLt")
  .time <- c("t", "time", "rx_time_pk")
  .skip <- c(.time, .rxSEres(states))
  .out <- character(0)
  .root <- function(a, b) {
    .tv <- intersect(c(all.vars(a), all.vars(b)), .time)
    if (length(.tv) != 1L) {
      return(NULL)
    }
    tryCatch(
      {
        .d <- .rxSEparse(paste0(
          "(",
          paste(deparse(a), collapse = ""),
          ") - (",
          paste(deparse(b), collapse = ""),
          ")"
        ))
        .c <- symengine::D(.d, symengine::S(.tv))
        .g <- symengine::expand(symengine::S(.tv) - .d / .c)
        .gc <- str2lang(as.character(.g))
        if (any(all.vars(str2lang(as.character(.c))) %in% .skip) || any(all.vars(.gc) %in% .skip)) {
          return(NULL)
        }
        if (is.name(.gc) && as.character(.gc) %in% mtVars) {
          return(NULL)
        }
        paste(deparse(.gc), collapse = "")
      },
      error = function(e) NULL
    )
  }
  .walk <- function(x) {
    if (!is.call(x)) {
      return(invisible())
    }
    .fn <- as.character(x[[1]])
    if (length(.fn) == 1L && .fn %in% .cmp && length(x) == 3L) {
      .out <<- c(.out, .root(x[[2]], x[[3]]))
    }
    for (.i in seq_along(x)[-1L]) {
      .walk(x[[.i]])
    }
    invisible()
  }
  for (.st in states) {
    .fn <- paste0("rx__d_dt_", .st, "__")
    if (!exists(.fn, envir = model, inherits = FALSE)) {
      next
    }
    .e <- tryCatch(str2lang(as.character(get(.fn, envir = model))), error = function(e) NULL)
    .walk(.e)
  }
  .out <- unique(.out)
  .se <- function(.x) {
    .s <- .rxSEparse(.x)
    rxFromSE(.s)
  }
  .out <- setdiff(c(vapply(.out, .se, character(1), USE.NAMES = FALSE), clockFix), clock)
  if (length(.out) > 0L) data.frame(expr = .out, stringsAsFactors = FALSE)
}

#' Refuse a time comparison with an expression of a moving mtime() variable
#'
#' `t >= tsw + 1` switches at a time the solver does not stop at, so its
#' sensitivity jump is not added (`.rxToSEMtimeCmp()` records such comparisons).
#'
#' @param model symengine environment
#' @param params sensitivity parameters
#' @return `TRUE` invisibly; an error when such a comparison reads an mtime()
#'   that moves with `params`
#' @noRd
.rxMtimeCmpCheck <- function(model, params) {
  .cmp <- model$..mtimeCmpExpr
  if (length(.cmp) == 0L) {
    return(invisible(TRUE))
  }
  .p <- .rxSEres(params)
  for (.v in model$..mtimeOrd) {
    .e <- get(paste0("rx__mtimeRhs_", .v, "__"), envir = model)
    if (any(.rxEventSensFreeSyms(.e) %in% .p)) {
      stop(
        "'",
        .cmp[1L],
        "' compares time with an expression of an mtime() variable that moves with a ",
        "sensitivity parameter; compare time with the variable itself (as `t >= tsw`)",
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

#' Declarations of the time switches of a sensitivity model
#'
#' `rxS(timeSwitch = TRUE)` loads `t >= g` (g an expression of the parameters)
#' as `t >= rx_tsw_<k>_`.  A switch that moves with a sensitivity parameter is
#' declared `mtime(rx_tsw_<k>_)~g`, so the solver stops there and the
#' moving-time jump applies; any other is a plain `rx_tsw_<k>_~g`, the same
#' value the comparison read before, and so is a threshold on the dose clock
#' (`rx_tswc_<k>_`), whose switch is an event after each dose.
#'
#' @param model symengine environment
#' @param params sensitivity parameters
#' @return character vector of model lines
#' @keywords internal
#' @export
.rxTimeSwitchLines <- function(model, params) {
  .v <- model$..tswOrd
  if (length(.v) == 0L) {
    return(character(0))
  }
  .p <- .rxSEres(params)
  vapply(
    seq_along(.v),
    function(.i) {
      .e <- model$..tswVal[[.i]]
      .txt <- rxFromSE(.e)
      if (!startsWith(.v[.i], "rx_tswc_") && any(.rxEventSensFreeSyms(.e) %in% .p)) {
        paste0("mtime(", .v[.i], ")~", .txt)
      } else {
        paste0(.v[.i], "~", .txt)
      }
    },
    character(1)
  )
}

#' The switches on the dose clock that move with a parameter
#'
#' `tad() > 1` moves with a modeled alag(), `tad() > exp(tp)` with `tp` too
#' (#3251).
#'
#' @param served leave out the ones that have their jump (`.rxEventSensMtime()`)
#' @inheritParams .rxClockSwitches
#' @return their text
#' @noRd
.rxClockMoving <- function(model, states, params, second = FALSE, served = FALSE) {
  .sw <- .rxClockSwitches(model, states, params, second)
  .e <- c(.sw$refused, if (!served) Filter(function(.r) .rxClockMoves(model, states, params, .r), .sw$root))
  unique(vapply(
    .e,
    function(.x) {
      .x <- .rxClockThaw(model, .x)
      rxFromSE(.x)
    },
    ""
  ))
}

## `e` with the thresholds held in an internal variable (.rxToSEThreshold()) written out
.rxClockThaw <- function(model, e) {
  for (.i in which(model$..tswOrd %in% .rxEventSensFreeSyms(e))) {
    e <- symengine::subs(e, symengine::Symbol(model$..tswOrd[.i]), model$..tswVal[[.i]])
  }
  e
}

.rxClockMoves <- function(model, states, params, e) {
  e <- .rxClockThaw(model, e)
  any(.rxEventSensFreeSyms(e) %in% .rxSEres(params)) || !is.null(.rxTlSensInfo(model, states, params, list(e)))
}

#' Warn about a switch on the dose clock that moves and has no jump
#'
#' @inheritParams .rxClockMoving
#' @return the switches, invisibly
#' @noRd
.rxDoseClockSwitchCheck <- function(model, states, params, second, served) {
  .e <- .rxClockMoving(model, states, params, second, served)
  if (length(.e) > 0L) {
    warning(
      "sensitivities: the switch of the right-hand side at ",
      paste0("'", .e, "'", collapse = ", "),
      " moves with a sensitivity parameter or a modeled alag() and has no jump; ",
      "the sensitivities to it are wrong there",
      call. = FALSE
    )
  }
  invisible(.e)
}

#' Warn about a switch at a moving time that has no exact sensitivity
#'
#' Checks the comparisons `rxS(timeSwitch = )` recorded (`..tswRefuse`) against
#' the sensitivity parameters: a comparison reading time in another shape than
#' `t >= g` (`t - tb >= 0`, `tad() >= tlag`), a switch time reading a state,
#' or, with `timeSwitch = "check"` (matExp), any moving switch.  These keep the
#' derivative of 0, so the jump is left out; one warning names them.
#'
#' @param model symengine environment
#' @param params sensitivity parameters
#' @param what what is approximate, for the message
#' @return the approximate comparisons, invisibly
#' @keywords internal
#' @export
.rxTimeSwitchCheck <- function(model, params, what = "sensitivities") {
  .r <- model$..tswRefuse
  if (is.null(.r) || nrow(.r) == 0L) {
    return(invisible(character(0)))
  }
  .dep <- c(.rxSEres(params), .rxSEres(rxState(model$..mv)))
  .hit <- vapply(
    strsplit(.r$deps, ",", fixed = TRUE),
    function(.d) any(.d %in% .dep),
    logical(1)
  )
  .e <- unique(.r$expr[.hit])
  if (length(.e) > 0L) {
    warning(
      what,
      ": no exact switch time for ",
      paste0("'", .e, "'", collapse = ", "),
      "; its sensitivity leaves out the jump there and is approximate ",
      "(exact: a comparison of time with an expression of the parameters, as `t >= exp(ltsw)`)",
      call. = FALSE
    )
  }
  invisible(.e)
}

#' Inline the mtime() variables in event-sensitivity expressions
#'
#' The event-sensitivity functions run none of the model's statements, so a
#' comparison reading an mtime() variable (`t >= tsw`) reads its value instead.
#'
#' @param derivs `.rxEventSensDerivs()` tables
#' @param model symengine environment
#' @return `derivs` with every `expr` column rewritten
#' @noRd
.rxEventSensMtimeInline <- function(derivs, model) {
  .vars <- model$..mtimeOrd
  if (length(.vars) == 0L) {
    return(derivs)
  }
  .val <- vapply(
    .vars,
    function(.v) {
      .e <- get(paste0("rx__mtimeRhs_", .v, "__"), envir = model)
      rxFromSE(.e)
    },
    character(1)
  )
  # the expressions name a reserved symbol by its model name (e, not rx_SymPy_Res_e)
  .raw <- sub("^rx_SymPy_Res_", "", .vars)
  .sub <- function(e) {
    for (.i in seq_along(.vars)) {
      e <- gsub(
        paste0("(?<![A-Za-z0-9_.])", gsub(".", "\\.", .raw[.i], fixed = TRUE), "(?![A-Za-z0-9_.(])"),
        paste0("(", .val[.i], ")"),
        e,
        perl = TRUE
      )
    }
    e
  }
  .fix <- function(x) {
    if (is.data.frame(x) && "expr" %in% names(x) && nrow(x) > 0L) {
      x$expr <- .sub(x$expr)
    } else if (is.list(x) && !is.data.frame(x)) {
      x <- lapply(x, .fix)
    }
    x
  }
  lapply(derivs, .fix)
}

#' Translate expressions in rxode2 syntax to C with the model parser
#'
#' The event sensitivity lines are pasted into the model's C file, so they need
#' the C that the parser writes for model lines (C's abs() takes an int, its
#' gamma() is lgamma(), it has no `%%` or `^`, and the dose history functions,
#' max() of several values and the like are renamed).  Each expression is parsed
#' as one model line and its C read back, so there is no second list of names.
#'
#' @param expr Character vector of expressions in rxode2 syntax.
#' @param stateCmt Named 1-based compartment numbers of the model states.
#' @return Character vector of C expressions.
#' @noRd
.rxEventSensCParse <- function(expr, stateCmt = integer(0)) {
  if (length(expr) == 0L) {
    return(expr)
  }
  # the parser takes blanks around tad( state ) as part of the name
  expr <- gsub("\\s+\\)", ")", gsub("\\(\\s+", "(", expr))
  # tadOn()/tafdOn() are no model functions (.buildRhsT() writes them for the C
  # macros): parse them as names and put the macro call back
  .re <- "(?<![A-Za-z0-9_.])(tadOn|tafdOn)\\(\\s*[^()]*\\)"
  .on <- unique(unlist(regmatches(expr, gregexpr(.re, expr, perl = TRUE))))
  for (.i in seq_along(.on)) {
    expr <- gsub(.on[.i], paste0("rx__on", .i, "__"), expr, fixed = TRUE)
  }
  .u <- unique(expr)
  # the states in compartment order, so tad(state) gets the model's number
  .st <- character(0)
  if (length(stateCmt) > 0L) {
    .st <- paste0("rx__gap", seq_len(max(stateCmt)))
    .st[stateCmt] <- names(stateCmt)
  }
  .txt <- paste(c(sprintf("d/dt(%s)=0", .st), sprintf("rx__esC%d=%s", seq_along(.u), .u)), collapse = "\n")
  # in an own directory: the parser writes further files beside the C file
  .dir <- tempfile("rxEs")
  dir.create(.dir)
  on.exit(unlink(.dir, recursive = TRUE))
  .file <- file.path(.dir, "es.c")
  .fail <- function(...) {
    stop("event sensitivities cannot use this in f()/alag()/rate()/dur(): ", ..., call. = FALSE)
  }
  .envir <- if (is.environment(.udfEnv$envir)) .udfEnv$envir else globalenv()
  # no suppressMessages() here: it would leave the C printing silenced
  # (rxParseSuppressMsg())
  tryCatch(
    rxode2parse(.txt, code = .file, envir = .envir),
    error = function(e) .fail(conditionMessage(e), "\n", paste(.u, collapse = "\n"))
  )
  # delay() takes the time as _tPK in the parameter functions
  .code <- gsub("(?<![A-Za-z0-9_.])_tPK(?![A-Za-z0-9_.])", "t", readLines(.file), perl = TRUE)
  .ret <- vapply(
    seq_along(.u),
    function(.i) {
      .re <- sprintf("^\\s*rx__esC%d=(.*);\\s*$", .i)
      .l <- unique(sub(.re, "\\1", grep(.re, .code, value = TRUE)))
      if (length(.l) != 1L) {
        .fail(.u[.i])
      }
      .l
    },
    character(1)
  )
  # what only the model's own functions have: R user functions and the values
  # of other records
  .udf <- regmatches(.ret, regexpr('(?<=_udf\\(")[^"]+', .ret, perl = TRUE))
  if (length(.udf) > 0L) {
    .fail("the R user function '", .udf[1], "()'; give it C code with rxFun()")
  }
  .rec <- "(?<![A-Za-z0-9_.])(lag0?|lead0?|diff0?|first|last)_[A-Za-z0-9_]+"
  # a name in the expression itself (a variable, a rxFun() function) is not such a
  # call; the parser writes its dots as _DoT_
  .vars <- unlist(regmatches(.u, gregexpr("[A-Za-z_.][A-Za-z0-9_.]*", .u)))
  .new <- setdiff(
    unlist(regmatches(.ret, gregexpr(.rec, .ret, perl = TRUE))),
    gsub(".", "_DoT_", .vars, fixed = TRUE)
  )
  if (length(.new) > 0L) {
    .fail(sub("_.*", "()", .new[1]), ", which reads another record")
  }
  # compartment numbers are defines of the whole model's file
  .ret <- gsub("(?<![A-Za-z0-9_.])__DDT([0-9]+)__(?![A-Za-z0-9_.])", "\\1", .ret, perl = TRUE)
  .ret <- gsub("(double)(_solveData->subjects[_cSub].dosenum)", "((double)_ind->dosenum)", .ret, fixed = TRUE)
  for (.i in seq_along(.on)) {
    .fn <- sub("\\(.*", "", .on[.i])
    .arg <- trimws(sub("^[^(]*\\((.*)\\)$", "\\1", .on[.i]))
    .c <- if (nzchar(.arg)) paste0("_", .fn, "1(", stateCmt[[.arg]] - 1L, ")") else paste0("_", .fn, "0()")
    .ret <- gsub(paste0("rx__on", .i, "__"), .c, .ret, fixed = TRUE)
  }
  .ret[match(expr, .u)]
}

#' Rewrite derivative expressions into the event sensitivity C
#'
#' .rxEventSensCParse(), then nlmixr2's indexed `THETA[n]`/`ETA[n]` to the plain
#' `THETA_n_`/`ETA_n_` when the model declares that name itself, and
#' `rxEsFArrive` to its C condition.
#'
#' @param expr Character vector of expressions, one per assignment line.
#' @param plainParams Parameter names the model declares plainly (no leading
#'   underscore).
#' @param stateCmt Named 1-based compartment numbers of the model states, used
#'   to map `tlast(state)` etc. to the C helper `_tlast1(cmt0)`.
#' @param delayCmt Same for every state a delay() may read, the sensitivity
#'   compartments included.
#' @return `expr` in C.
#' @noRd
.rxEventSensCExpr <- function(
  expr,
  plainParams = character(0),
  stateCmt = integer(0),
  delayCmt = stateCmt
) {
  # tadOn()/tafdOn() of the f() rows (.rxEventSensFHist()), mapped by the parse
  expr <- gsub("\\brxEsOn_(tad|tafd)_(.*?)_rxEsOn\\b", "\\1On(\\2)", expr, perl = TRUE)
  # delayCmt declares the sensitivity states too: delay() may read them
  expr <- .rxEventSensCParse(expr, delayCmt)
  # the parser writes THETA[n]/ETA[n] as _THETA_n_/_ETA_n_; a model that declares
  # the plain name THETA_n_ itself has no leading _
  for (.plain in grep("^(THETA|ETA)_[0-9]+_$", plainParams, value = TRUE)) {
    expr <- gsub(paste0("(?<![A-Za-z0-9_.])_", .plain), .plain, expr, perl = TRUE)
  }
  # 1 when the event being handled reads f() at its lagged arrival time
  # (EVIDF_NORMAL, EVIDF_INF_DUR, EVIDF_REPLACE, EVIDF_MULT); 0 for a data-rate
  # infusion (f() at the raw dose time), a data-duration infusion of a record
  # with doseAtRecord (f() at the record, getInfusionDurAmt()) and modeled
  # rate()/dur() (.rxEventSensDerivs()); also 0 while a steady-state cycle reads f()
  # at its fixed record time (ssTime set, as covariates are: _rxCovSlopeP()) rather
  # than at a lagged start (ssFLag)
  ## wh0 of the ss doses: EVID0_SS0 to EVID0_SSINF3 (9-13), SS20, SS2, SSINF
  .ss <- paste0(
    "(!ISNA(_ind->ssTime) || (_ind->wh0 >= 9 && _ind->wh0 <= 13) || ",
    "_ind->wh0 == 19 || _ind->wh0 == 20 || _ind->wh0 == 40)"
  )
  .bolus <- "(_ind->whI == 0 || _ind->whI == 4 || _ind->whI == 5)"
  # 1 for a steady-state bolus: its own tlast() has no dose-time slot
  expr <- gsub("\\brxEsSsRec\\b", paste0("((", .ss, " && ", .bolus, ") ? 1.0 : 0.0)"), expr)
  # third order, which has no slots: 1 when the tlast() of the dose's compartment moves
  # with the lag, by the history f() is read with.  A steady-state modeled infusion is
  # counted at its record time (esFIdx: a window it pushed), which does not move.
  # rxEsAnyRec: a tlast() of any compartment, when its last dose was into this one
  .modeled <- "(_ind->whI >= 6 && _ind->whI <= 9)"
  expr <- gsub(
    "\\brxEsAnyRec([0-9]+)\\b",
    paste0("((", .bolus, " || _ind->tlast == _ind->tlastS[\\1 - 1]) ? rxEsOwnRec\\1 : 0.0)"),
    expr
  )
  expr <- gsub(
    "\\brxEsOwnRec([0-9]+)\\b",
    paste0(
      "(",
      .bolus,
      " ? rxEsFArrive : ((ISNA(_ind->tlastS[\\1 - 1]) || (",
      .modeled,
      " && (_ind->doSS || _ind->esFIdx > 0 || ",
      .ss,
      "))) ? 0.0 : 1.0))"
    ),
    expr
  )
  expr <- gsub(
    "\\brxEsFArrive\\b",
    paste0(
      "(((ISNA(_ind->ssTime) || _ind->ssFLag) && (_ind->whI == 0 || _ind->whI == 4 || _ind->whI == 5 || ",
      "(_ind->whI == 2 && !(_solveData->doseAtRecord && _ind->idx >= 0)))) ? 1.0 : 0.0)"
    ),
    expr,
    perl = TRUE
  )
  expr
}

#' Record the delay() history of the states the event-sensitivity code reads
#'
#' The solver keeps history only for the states with the `propDelay` bit of
#' `stateProp`, which the parser sets from the model text; the code reads the
#' sensitivity compartments of those states too.
#'
#' @param mv Model variables to compile.
#' @param code Event-sensitivity C body lines (`.rxEventSensCodeStrings()`).
#' @return `mv` with the bit set for every state in a `_rxDelay*()` call.
#' @noRd
.rxEventSensDelayMark <- function(mv, code) {
  .m <- unlist(regmatches(code, gregexpr("_rxDelay(D[23]?)?\\(_ind, [0-9]+", code)))
  if (length(.m) > 0L) {
    .i <- unique(as.integer(sub(".* ", "", .m))) + 1L
    mv$stateProp[.i] <- bitwOr(mv$stateProp[.i], 262144L) # propDelay, src/tran.h
  }
  mv
}

#' Mark C body lines of an alag() derivative that read the dose history
#'
#' `rxEsLag()` sets `esTlUsed` to `-1 - cmt` for the dose's compartment (the
#' model code cannot name `_ind->cmt`); the body sets it to 1 when that
#' compartment's lag rows read the history (#2528).
#'
#' @param lines C assignment lines (`.rxEventSensCExpr()` output).
#' @param cmt The 1-based compartment of each line.
#' @return `lines`, preceded by one `if (_ind->esTlUsed == -1 - k) _ind->esTlUsed = 1;`
#'   per such compartment.
#' @noRd
.rxEventSensMarkHist <- function(lines, cmt) {
  # a dose-time slot read here marks only its own compartment (_rxTlSL())
  lines <- gsub("_rxTlS(", "_rxTlSL(", lines, fixed = TRUE)
  .re <- paste0(
    "(?<![A-Za-z0-9_])_(tad|tafd|tadOn|tafdOn|tlast|tfirst|dose|podo)[01]+\\(|",
    "_ind->dosenum|_rxTlSL\\(|(?<![A-Za-z0-9_.])(dosenum|transit)\\("
  )
  .c <- sort(unique(cmt[grepl(.re, lines, perl = TRUE)] - 1L))
  c(sprintf("  if (_ind->esTlUsed == %d) _ind->esTlUsed = 1;", -1L - .c), lines)
}

#' Generate the C assignment lines for the dLag / dF functions
#'
#' Produces the body assignment lines writing each dosing-parameter total
#' derivative into a flat per-subject scratch buffer indexed
#' `(cmt0 * nSensParam + paramIdx)`.  The lines are inserted into the generated
#' C verbatim; the only rewrite needed is nlmixr2's indexed
#' `THETA[n]`/`ETA[n]` parameters, which `.rxEventSensCExpr()` maps to the
#' codegen locals `_THETA_n_`/`_ETA_n_`.
#'
#' @param info An `.rxEventSensInfo()` result (mode + map + derivs).
#' @return list with `nSensParam`, `paramIdx` (named 0-based), and character
#'   vectors `lag` and `f` of C assignment lines; `NULL` if `info` is `NULL`.
#' @noRd
.rxEventSensCLines <- function(info) {
  if (is.null(info)) {
    return(NULL)
  }
  .pp <- info$params # declared param names (plain THETA_n_ vs indexed)
  .params <- info$map$sensParams
  .np <- length(.params)
  .pIdx <- stats::setNames(seq_along(.params) - 1L, .params)
  .cx <- function(e) {
    .rxEventSensCExpr(e, .pp, info$map$stateCmt, if (is.null(info$delayCmt)) info$map$stateCmt else info$delayCmt)
  }
  .lines <- function(tab, buf) {
    if (is.null(tab) || nrow(tab) == 0L) {
      return(character(0))
    }
    .cmt0 <- tab$cmt - 1L # 0-based, matches _alag[_cmt]
    .idx <- .cmt0 * .np + .pIdx[tab$param]
    sprintf("  %s[%d] = %s;", buf, .idx, .cx(tab$expr))
  }
  ## 2nd-order buffer: (cmt0*(np*np2) + pIdx*np2 + qIdx)
  .q2 <- if (is.null(info$map$map2)) character(0) else unique(info$map$map2$q)
  .np2 <- length(.q2)
  .qIdx <- stats::setNames(seq_along(.q2) - 1L, .q2)
  .lines2 <- function(tab, buf) {
    if (is.null(tab) || nrow(tab) == 0L) {
      return(character(0))
    }
    .cmt0 <- tab$cmt - 1L
    .idx <- .cmt0 * (.np * .np2) + .pIdx[tab$p] * .np2 + .qIdx[tab$q]
    sprintf("  %s[%d] = %s;", buf, .idx, .cx(tab$expr))
  }
  ## 3rd-order buffer (ev3): kind (F, alag, rate, dur) major over map3's
  ## slots, kind*(ns*n3) + cmt0*n3 + slot0, then the slot trailer
  .ev3 <- info$ev3
  .n3 <- if (is.null(.ev3)) 0L else .ev3$n3
  .ns3 <- info$map$nState
  .lines3 <- function(tab, kind) {
    if (is.null(tab) || nrow(tab) == 0L || .n3 == 0L) {
      return(character(0))
    }
    .idx <- kind * (.ns3 * .n3) + (tab$cmt - 1L) * .n3 + tab$slot - 1L
    sprintf("  _d3FSave[%d] = %s;", .idx, .cx(tab$expr))
  }
  .trail3 <- if (.n3 == 0L) {
    character(0)
  } else {
    .v <- .ev3$vals
    .w <- which(.v != 0L)
    sprintf("  _d3FSave[%d] = %d;", 4L * .ns3 * .n3 + .w - 1L, .v[.w])
  }
  ## d(F)/dq buffer: (cmt0*np2 + qIdx), q in calcSens2's own index space
  .linesQ <- function(tab, buf) {
    if (is.null(tab) || nrow(tab) == 0L) {
      return(character(0))
    }
    .cmt0 <- tab$cmt - 1L
    .idx <- .cmt0 * .np2 + .qIdx[tab$param]
    sprintf("  %s[%d] = %s;", buf, .idx, .cx(tab$expr))
  }
  ## d(f_k)/dq buffer: (cmt0*(nState*np2) + k*np2 + qIdx), sized
  ## nState*nState*np2 (every possible cmt slot, like the other buffers),
  ## followed by np2 slots mapping each calcSens2 index to its calcSens index
  ## (-1 when absent) so the runtime can read S^q from the 1st-order block, and
  ## one flag that is 1 when the d(f_k)/dq table is complete, then a flag that
  ## is 1 when the right-hand side reads time or a parameter (a possible
  ## covariate), 2 when f_t is a central difference in time (delay()), and its
  ## explicit time partials d(f_k)/dt (nState slots), then
  ## the parameter count (0: none) and d(f_k)/dp_j (nState x npar, k major).
  .ns <- info$map$nState
  .nT <- if (is.null(info$derivs$lagRhsT)) 0L else nrow(info$derivs$lagRhsT)
  .nC <- if (is.null(info$derivs$lagRhsC)) 0L else nrow(info$derivs$lagRhsC)
  .ftFd <- isTRUE(attr(info$derivs$lagRhsT, "rxFtFd"))
  if (.ftFd) {
    .nC <- 0L
  }
  .npar <- length(.pp)
  .linesJacQ <- function(tab, buf) {
    if (is.null(tab) || nrow(tab) == 0L) {
      return(character(0))
    }
    .cmt0 <- tab$cmt - 1L
    .idx <- .cmt0 * (.ns * .np2) + tab$k * .np2 + .qIdx[tab$q]
    sprintf("  %s[%d] = %s;", buf, .idx, .cx(tab$expr))
  }
  ## moving mtime() buffer (see _esMtJump()): d(tau_k)/dp at k*np + p, then
  ## d2(tau_k)/dp/dq, the partial time derivative of each physical right-hand
  ## side (ns), the calcSens2 -> calcSens map (np2), the values tau_k, a flag,
  ## the 0-based state of S^pq_k at (p*np2 + q)*ns + k (-1 when the model has
  ## none), one slot per model parameter (1 when the right-hand side reads it)
  ## and one per model parameter (1 when a moving modeled time reads it)
  .linesMt <- character(0)
  ## then one flag per mtime() (1 when a switch that is not a record, from
  ## .rxEventSensFixedSwitch(), falls within 128 ulps of the moving tau_k, or
  ## 4096 with a dose clock: _esMtJump() reads both sides of tau_k that far off)
  .linesMtFix <- function(mt, o9) {
    if (is.null(mt$fix) || nrow(mt$fix) == 0L) {
      return(character(0))
    }
    .k <- unique(mt$d1$k)
    .tau <- .cx(mt$val$expr[match(.k, mt$val$k)])
    .g <- .cx(mt$fix$expr)
    unlist(lapply(seq_along(.k), function(.i) {
      sprintf(
        "  if (fabs((%s) - (%s)) <= %d.0 * DBL_EPSILON * fmax(1.0, fabs(%s))) _dMtSave[%d] = 1;",
        .g,
        .tau[.i],
        if (mt$clock) 4096L else 128L,
        .tau[.i],
        as.integer(o9 + .k[.i])
      )
    }))
  }
  .mt <- info$derivs$mt
  if (!is.null(.mt)) {
    .n <- .mt$n
    .o2 <- .n * .np
    .o3 <- .o2 + .n * .np * .np2
    .o4 <- .o3 + .ns
    .o5 <- .o4 + .np2
    .o6 <- .o5 + .n
    ## (reading a dose-time slot here is not alag() or f() reading the history)
    .l <- function(i, e) {
      if (length(e)) sprintf("  _dMtSave[%d] = %s;", as.integer(i), gsub("_rxTlS(", "_rxTlSL(", .cx(e), fixed = TRUE))
    }
    .linesMt <- c(
      ## the number of switches (_esMtN())
      sprintf("  if (_dMtSave[-1] == 2.0) {\n    _dMtSave[0] = %d;\n    return;\n  }", .n),
      .l(.mt$d1$k * .np + .pIdx[.mt$d1$param], .mt$d1$expr),
      if (!is.null(.mt$d2)) .l(.o2 + .mt$d2$k * .np * .np2 + .pIdx[.mt$d2$p] * .np2 + .qIdx[.mt$d2$q], .mt$d2$expr),
      if (!is.null(.mt$ft)) .l(.o3 + .mt$ft$j, .mt$ft$expr),
      if (.np2 > 0L) {
        .qp <- .pIdx[.q2]
        sprintf("  _dMtSave[%d] = %d;", .o4 + .qIdx, ifelse(is.na(.qp), -1L, .qp))
      },
      .l(.o5 + .mt$val$k, .mt$val$expr),
      sprintf("  _dMtSave[%d] = 1;", .o6),
      if (.np2 > 0L) {
        .m2 <- info$map$map2
        .k2 <- match(.m2$state, info$map$states) - 1L
        .ok <- !is.na(.k2) & !is.na(.pIdx[.m2$p]) & !is.na(.qIdx[.m2$q])
        .m2 <- .m2[.ok, , drop = FALSE]
        sprintf(
          "  _dMtSave[%d] = %d;",
          .o6 + 1L + (.pIdx[.m2$p] * .np2 + .qIdx[.m2$q]) * .ns + .k2[.ok],
          as.integer(.m2$sensCmt) - 1L
        )
      },
      if (length(.mt$par) > 0L) sprintf("  _dMtSave[%d] = 1;", .o6 + 1L + .np * .np2 * .ns + .mt$par),
      if (length(.mt$mtPar) > 0L) {
        sprintf("  _dMtSave[%d] = 1;", .o6 + 1L + .np * .np2 * .ns + .mt$npar + .mt$mtPar)
      },
      .linesMtFix(.mt, .o6 + 1L + .np * .np2 * .ns + 2L * .mt$npar)
    )
  }
  list(
    nSensParam = .np,
    paramIdx = .pIdx,
    nSensParam2 = .np2,
    paramIdx2 = .qIdx,
    nSensParam3 = .n3,
    lag = .rxEventSensMarkHist(.lines(info$derivs$lag, "_dLagSave"), info$derivs$lag$cmt),
    f = .lines(info$derivs$f, "_dFSave"),
    rate = .lines(info$derivs$rate, "_dRateSave"),
    dur = .lines(info$derivs$dur, "_dDurSave"),
    f2 = .lines2(info$derivs$f2, "_d2FSave"),
    lag2 = .rxEventSensMarkHist(.lines2(info$derivs$lag2, "_d2LagSave"), info$derivs$lag2$cmt),
    rate2 = .lines2(info$derivs$rate2, "_d2RateSave"),
    dur2 = .lines2(info$derivs$dur2, "_d2DurSave"),
    f3 = c(
      ## rxEsLag() also evaluates these rows (for the alag() ones): a dose-time slot
      ## read by f(), rate() or dur() must not count as alag() reading the history
      gsub("_rxTlS(", "_rxTlSL(", .lines3(info$derivs$f3, 0L), fixed = TRUE),
      .lines3(info$derivs$lag3, 1L),
      gsub("_rxTlS(", "_rxTlSL(", .lines3(info$derivs$rate3, 2L), fixed = TRUE),
      gsub("_rxTlS(", "_rxTlSL(", .lines3(info$derivs$dur3, 3L), fixed = TRUE),
      .trail3
    ),
    fq = .linesQ(info$derivs$fq, "_dFQSave"),
    lagRhsQ = c(
      .linesJacQ(info$derivs$lagRhsQ, "_dLagJacSave"),
      if (.np2 > 0L) {
        .qp <- .pIdx[.q2]
        c(
          sprintf("  _dLagJacSave[%d] = %d;", .ns * .ns * .np2 + .qIdx, ifelse(is.na(.qp), -1L, .qp)),
          sprintf("  _dLagJacSave[%d] = %d;", .ns * .ns * .np2 + .np2, as.integer(isTRUE(info$derivs$lagRhsQOk))),
          if (.ftFd) {
            sprintf("  _dLagJacSave[%d] = 2;", .ns * .ns * .np2 + .np2 + 1L)
          } else if (.nT + .nC > 0L) {
            sprintf("  _dLagJacSave[%d] = 1;", .ns * .ns * .np2 + .np2 + 1L)
          },
          if (.nT > 0L) {
            sprintf(
              "  _dLagJacSave[%d] = %s;",
              .ns * .ns * .np2 + .np2 + 2L + info$derivs$lagRhsT$k,
              .cx(info$derivs$lagRhsT$expr)
            )
          },
          if (.nC > 0L) {
            .bc <- .ns * .ns * .np2 + .np2 + 2L + .ns
            c(
              sprintf("  _dLagJacSave[%d] = %d;", .bc, .npar),
              sprintf(
                "  _dLagJacSave[%d] = %s;",
                .bc + 1L + info$derivs$lagRhsC$k * .npar + info$derivs$lagRhsC$par,
                .cx(info$derivs$lagRhsC$expr)
              )
            )
          }
        )
      }
    ),
    lagQ = .rxEventSensMarkHist(.linesQ(info$derivs$lagQ, "_dLagQSave"), info$derivs$lagQ$cmt),
    durQ = .linesQ(info$derivs$durQ, "_dDurQSave"),
    mt = .linesMt
  )
}

#' dLag/dF/dRate/dDur/d2F/d2Lag/d2Rate/d2Dur/d3F/dFQ/dLagJac/dLagQ/dDurQ/dMt C body lines for codegen
#'
#' Returns the 14 body-line strings (empty when none), passed as `.Call`
#' arguments so the lines reach codegen in the same package instance (robust
#' under `pkgload::load_all`).
#'
#' @param info An `.rxEventSensInfo()` result, or `NULL`.
#' @return character(14): the dLag, dF, dRate, dDur, d2F, d2Lag, d2Rate,
#'   d2Dur, d3F, dFQ, dLagJac, dLagQ, dDurQ and dMt body lines.
#' @noRd
.rxEventSensCodeStrings <- function(info) {
  .cl <- .rxEventSensCLines(info)
  .join <- function(x) if (is.null(.cl) || length(x) == 0L) "" else paste(x, collapse = "\n")
  c(
    .join(.cl$lag),
    .join(.cl$f),
    .join(.cl$rate),
    .join(.cl$dur),
    .join(.cl$f2),
    .join(.cl$lag2),
    .join(.cl$rate2),
    .join(.cl$dur2),
    .join(.cl$f3),
    .join(.cl$fq),
    .join(.cl$lagRhsQ),
    .join(.cl$lagQ),
    .join(.cl$durQ),
    .join(.cl$mt)
  )
}

#' Does this model need the `calc_jac`-based dtau/lag Jacobian column?
#'
#' matExp()/indLin() models have no functional `dydt()`, so `handle_evid`'s
#' dydt-based Jacobian column is always zero for them;
#' `rxSensMatExp()` emits explicit `df()/dy()` lines and the runtime should
#' read `calc_jac` instead.
#'
#' @param object Anything `rxModelVars()` accepts.
#' @return `TRUE`/`FALSE`.
#' @noRd
.rxEventSensUseCalcJac <- function(object) {
  length(rxModelVars(object)$indLin) > 0L
}

#' Does the model carry a per-state jump list (pruned / symmetric layout)?
#'
#' @param object solve target.
#' @return `TRUE` when the event jumps act through `.rxEventSensPrunedMap()`.
#' @noRd
.rxEventSensHasPrunedJumps <- function(object) {
  .i <- tryCatch(object$eventSensInfo, error = function(e) NULL)
  !is.null(.i) &&
    !identical(.i$mode, "fd") &&
    (!is.null(.i$map$pruned) || is.list(.rxEventSensSymLayout(.i$map, .i$map$states, .i$map$sensParams)))
}

#' Which states are copies that rxode2 (or a seeded sweep) generated from another state
#'
#' `rx_sg_<state>` or `rx_as_<state>_<suffix>` of another state in `states`.  The prefix
#' alone is not enough: the parser accepts it in a user's own compartment name.
#'
#' @param states state names of one model.
#' @return logical vector along `states`.
#' @noRd
.rxGeneratedCopy <- function(states) {
  .sg <- startsWith(states, "rx_sg_")
  .as <- startsWith(states, "rx_as_")
  .base <- states[!(.sg | .as | startsWith(states, "rx__sens_"))]
  .rest <- substring(states, 7L)
  .of <- vapply(
    .rest,
    function(.r) any(startsWith(.r, paste0(.base, "_")) & nchar(.r) > nchar(.base) + 1L),
    logical(1),
    USE.NAMES = FALSE
  )
  (.sg & .rest %in% .base) | (.as & .of)
}

#' Is this sensitivity layout missing some (state, parameter) states?
#'
#' `.rxSens()` builds the full grid over the ODE states, so a pruned model has,
#' for some order, states with differing parameter tuples, or fewer first-order
#' sensitivities than first-order parameters.  Only states keeping at least one
#' sensitivity are compared (a state with none, such as the `matExp()` output
#' accumulator, cannot be told from a fully pruned one).
#'
#' @param mv model variables.
#' @return `TRUE` when the ODE sensitivity states are not the full grid.
#' @noRd
.rxSensLooksPruned <- function(mv) {
  .lin <- .rxLinCmt(mv)
  .st <- mv$state
  .all <- grep("^rx__sens_.*_BY_.*__$", .st, value = TRUE)
  .sn <- setdiff(.all, .lin)
  .base <- setdiff(.st[!(.st %in% .all)], .lin)
  ## internal states (linCmt carry, adjoint costates) carry no sensitivities
  .base <- .base[!startsWith(.base, "rx__")]
  if (length(.sn) == 0L || length(.base) == 0L) {
    return(FALSE)
  }
  .long <- .base[order(nchar(.base), decreasing = TRUE)]
  .own <- vapply(
    .sn,
    function(.s) {
      .h <- .long[startsWith(.s, paste0("rx__sens_", .long, "_BY_"))]
      if (length(.h)) .h[1] else NA_character_
    },
    character(1),
    USE.NAMES = FALSE
  )
  .ok <- !is.na(.own)
  .sn <- .sn[.ok]
  .own <- .own[.ok]
  .base <- .base[.base %in% .own]
  .suf <- substring(.sn, nchar(.own) + 14L)
  .ord <- lengths(regmatches(.suf, gregexpr("_BY_", .suf, fixed = TRUE))) + 1L
  .copy <- .rxGeneratedCopy(.base)
  for (.o in unique(.ord)) {
    .w <- .ord == .o
    .n <- tabulate(match(.own[.w], .base), nbins = length(.base))
    ## the contracted copies of a seeded adjoint / Hessian sweep have no second order of their
    ## own: only a copy without any row of this order is left out of its comparison
    .cmp <- .o == 1L | !.copy | .n > 0L
    .n <- .n[.cmp]
    if (any(.n != .n[1])) {
      return(TRUE)
    }
    if (.o == 1L && .n[1] < length(unique(.suf[.w]))) {
      return(TRUE)
    }
    ## every state keeps the same parameter tuples unless pruned
    .key <- vapply(
      split(.suf[.w], factor(.own[.w], levels = .base))[.cmp],
      function(.x) paste(sort(.x), collapse = " "),
      character(1)
    )
    if (any(.key != .key[1])) {
      return(TRUE)
    }
  }
  FALSE
}

#' Integer evid codes of an event column (numeric, `rxEvid`, or text)
#'
#' Classic (internal, `>= 100`) codes are read too: a replace/multiply record
#' gives 5/6 and a compartment turn-off gives -2.
#'
#' @param ev evid column or `NULL`.
#' @return integer vector (`NA` where not a code).
#' @noRd
.rxSensGuardEvid <- function(ev) {
  if (is.null(ev)) {
    return(integer(0))
  }
  .u <- unclass(ev)
  .e <- if (is.numeric(.u)) as.integer(.u) else suppressWarnings(as.integer(as.character(ev)))
  .cl <- !is.na(.e) & .e >= 100L
  .rateI <- (.e[.cl] %/% 10000L) %% 10L
  .e[.cl] <- ifelse(.rateI == 4L, 5L, ifelse(.rateI == 5L, 6L, ifelse(.e[.cl] %% 100L == 30L, -2L, 1L)))
  .e
}

#' Refuse pruned sensitivity models for events that need jump sensitivities
#'
#' A model built with `.rxSens(prune = TRUE)` (`options(rxode2.sensPrune = TRUE)`)
#' whose layout the jump list cannot address (no event-jump sensitivities)
#' would give wrong sensitivities for replace/multiply events (`evid` 5/6) or a
#' compartment turn-off (negative `cmt`).
#'
#' @param object solve target.
#' @param events event data (data frame or event table) or `NULL`.
#' @return invisibly `NULL`; an error for the unsupported combination.
#' @noRd
.rxSensPruneGuard <- function(object, events) {
  if (is.null(events) || !is.data.frame(events) || .rxEventSensHasPrunedJumps(object)) {
    return(invisible(NULL))
  }
  .mv <- tryCatch(rxModelVars(object), error = function(e) NULL)
  if (is.null(.mv) || !.rxSensLooksPruned(.mv)) {
    return(invisible(NULL))
  }
  .nm <- tolower(names(events))
  .ev <- if ("evid" %in% .nm) events[[which(.nm == "evid")[1L]]] else NULL
  .cmt <- if ("cmt" %in% .nm) events[[which(.nm == "cmt")[1L]]] else NULL
  .bad <- any(.rxSensGuardEvid(.ev) %in% c(5L, 6L, -2L)) ||
    (is.numeric(.cmt) && any(.cmt < 0, na.rm = TRUE)) ||
    (!is.numeric(.cmt) && any(startsWith(as.character(.cmt), "-"), na.rm = TRUE))
  if (.bad) {
    stop(
      "the model was built with pruned sensitivities (option 'rxode2.sensPrune' / `.rxSens(prune = TRUE)`), ",
      "which have no event-jump sensitivities for evid 5/6 or compartment turn-off (negative cmt) records; ",
      "rebuild the model with options(rxode2.sensPrune = FALSE)",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Refuse symmetric second-order sensitivity layouts the event jumps cannot address
#'
#' The dose-jump code addresses a symmetric (or `vars2`-subset symmetric) second-order
#' grid only when `.rxEventSensSymLayout()` recognizes its layout (pairs stored once, each
#' dropped pair's mirror kept).  Any other layout with the second-order states
#' dropped would get wrong second-order jumps (silently) for a modeled
#' `f()`/`alag()`/`rate()`/`dur()` or `mtime()`, so those are refused.
#'
#' @param object solve target.
#' @return invisibly `NULL`; an error for the unsupported combination.
#' @noRd
.rxSensSymmetricGuard <- function(object) {
  .st <- tryCatch(rxModelVars(object)$state, error = function(e) NULL)
  if (!any(grepl("^rx__sens_.*_BY_.*_BY_.*__$", .st))) {
    return(invisible(NULL))
  }
  .map <- tryCatch(.rxEventSensMap(object), error = function(e) NULL)
  .map2 <- .map$map2
  if (is.null(.map2) || nrow(.map2) == 0L) {
    return(invisible(NULL))
  }
  ## the full (p, q) grid, rectangular for a vars2 subset, drops no pair
  if (nrow(.map2) >= length(.map$states) * length(.map$sensParams) * length(unique(.map2$q))) {
    return(invisible(NULL))
  }
  if (!is.null(.rxEventSensSymLayout(.map, .map$states, .map$sensParams))) {
    return(invisible(NULL))
  }
  .what <- NULL
  if (length(c(.map$lagCmt, .map$fCmt, .map$rateCmt, .map$durCmt)) > 0L) {
    .what <- "a modeled f()/alag()/rate()/dur()"
  } else if (isTRUE(as.integer(rxModelVars(object)$nMtime) > 0L)) {
    .what <- "mtime()"
  }
  if (is.null(.what)) {
    return(invisible(NULL))
  }
  stop(
    "the model was built with a second-order sensitivity layout the event jumps cannot address ",
    "(`.rxSens(symmetric = TRUE)`), ",
    "which is not supported with ",
    .what,
    "; rebuild the model with `symmetric = FALSE`",
    call. = FALSE
  )
}

#' Refuse a moving third-order jump with an interpolated right-hand-side covariate
#'
#' The ev3 moving-time rows take x_tt/x_tta/x_ttt from the right-hand side
#' without a covariate's time derivative (#2117).  Called from the covariate
#' setup of `rxSolve()` for a solve with third-order jumps.
#'
#' @param prefix The solved model's prefix.
#' @param cov A covariate that varies within a subject under linear, spline or
#'   pchip interpolation (parameter name).
#' @param interp Its interpolation code (0 linear, 4 spline, 5 pchip).
#' @param doseCmt,doseKind 1-based compartment and infusion kind (`EVIDF_*`,
#'   0 for a bolus) of those subjects' dose records.
#' @param mv The solved model's variables: a model not yet registered (a
#'   swapped Jacobian model) is registered from them.
#' @return The error message, or `""`.
#' @noRd
.rxEventSens3CovCheck <- function(prefix, cov, interp, doseCmt, doseKind, mv) {
  if (!exists(prefix, envir = .rxEventSensCov3, inherits = FALSE)) {
    .rxEventSensSetCov3(mv, tryCatch(.rxEventSensInfo(mv, "jump"), error = function(e) NULL))
  }
  .i <- .rxEventSensCov3[[prefix]]
  if (!(cov %in% .i$rhsPar)) {
    return("")
  }
  .in <- function(cmts, kinds) any(doseCmt %in% cmts & (is.null(kinds) | doseKind %in% kinds))
  # alag() moves any dose; a modeled rate()/dur() its own infusions (9, 8);
  # f() the stop of a fixed or modeled rate infusion (1, 9)
  if (!(.in(.i$lag, NULL) || .in(.i$rate, 9L) || .in(.i$dur, 8L) || .in(.i$f, c(1L, 9L)))) {
    return("")
  }
  .nm <- c("linear", "", "", "", "spline", "pchip")[interp + 1L]
  paste0(
    "third-order sensitivities (calcSens3) at an event moved by a modeled alag(), rate(), dur() or f() ",
    "do not support the time-varying covariate '",
    cov,
    "' in the right-hand side with '",
    .nm,
    "' interpolation; use covsInterpolation = \"locf\", \"nocb\" or \"midpoint\""
  )
}

.rxEventSensCov3 <- new.env(parent = emptyenv())

#' Register a model's third-order moving-jump covariate information
#'
#' Keyed by the model prefix (which names one model), so the covariate setup
#' checks the model it solves; registered at load and solve, and by the check
#' itself for a model it has not seen.
#'
#' @param object Model carrying `eventSensInfo`.
#' @param info Its `eventSensInfo`, or `NULL`.
#' @return invisibly `NULL`.
#' @noRd
.rxEventSensSetCov3 <- function(object, info) {
  .p <- tryCatch(rxModelVars(object)$trans[[3]], error = function(e) NULL)
  if (is.null(.p)) {
    return(invisible(NULL))
  }
  .d <- info$derivs
  # an empty entry: no moving third-order jump ("fd", or no such event)
  .v <- if (is.null(info$ev3) || bitwAnd(info$ev3$flag, 2L) == 0L) {
    list()
  } else {
    list(
      rhsPar = .d$rhsPar,
      lag = unique(.d$lag$cmt),
      rate = unique(.d$rate$cmt),
      dur = unique(.d$dur$cmt),
      f = unique(.d$f$cmt)
    )
  }
  assign(.p, .v, envir = .rxEventSensCov3)
  invisible(NULL)
}

#' Push the event-sensitivity runtime dims to the solver before a solve
#'
#' Reads the model's `eventSensInfo` (attached by `rxode2()` when
#' `eventSens != "fd"`) and sets the C-side runtime gate: `active` (1 when jump
#' injection should run), `nState` (physical states), `nParam` (first-order
#' sensitivity parameters).  A no-op (`active = 0`) for `fd` models, models
#' without sensitivities, or objects that carry no `eventSensInfo`.
#'
#' @param object A solve target (rxode2 model env, UI, etc.).
#' @return invisibly `NULL`.
#' @noRd
.rxSetEventSensDims <- function(object) {
  .info <- tryCatch(object$eventSensInfo, error = function(e) NULL)
  if (is.null(.info) || identical(.info$mode, "fd")) {
    .rxEventSensSetCov3(object, NULL)
    if (.rxEventSensInstallReset(object)) {
      return(invisible())
    }
    return(invisible(.Call(`_rxode2_eventSensDeactivate`)))
  }
  .rxEventSensSetCov3(object, .info)
  .rxEventSensSetPruned(object, .info)
  .nState <- .info$map$nState
  .nParam <- length(.info$map$sensParams)
  ## number of second-order (calcSens2) parameters; 0 when no Hessian path
  .nParam2 <- if (is.null(.info$map$map2)) 0L else length(unique(.info$map$map2$q))
  ## number of third-order slots (ev3); 0 when none
  .nParam3 <- if (is.null(.info$ev3)) 0L else .info$ev3$n3
  invisible(.Call(
    `_rxode2_eventSensSetDims`,
    1L,
    as.integer(.nState),
    as.integer(.nParam),
    as.integer(.nParam2),
    as.integer(.nParam3),
    as.integer(.rxEventSensUseCalcJac(object))
  ))
}

#' Register and install a model's pruned jump layout
#'
#' Keyed by the model prefix, so the C load (`rxode2EventSensLoadFull()`)
#' installs it again for later swaps; a dense model clears it.
#'
#' @param object Model carrying `eventSensInfo`.
#' @param info Its `eventSensInfo`.
#' @return invisibly `NULL`.
#' @noRd
.rxEventSensSetPruned <- function(object, info) {
  .pr <- info$map$pruned
  .Call(
    `_rxode2_eventSensSetPruned`,
    rxModelVars(object)$trans[3],
    if (is.null(.pr)) NULL else as.integer(.pr$off),
    if (is.null(.pr)) NULL else as.integer(.pr$cmt),
    .rxEventSensSymLayout(info$map, info$map$states, info$map$sensParams)
  )
  invisible(NULL)
}

#' Read the installed event-sensitivity runtime dims
#'
#' Mirrors the C API's `rxode2EventSensGetDims()`; mostly for tests and for
#' checking what a solve or [rxEventSensLoadModel()] installed.
#'
#' @return named integer vector: `active`, `nState`, `nParam`, `nParam2`,
#'   `nParam3`, `useCalcJac`.
#' @noRd
.rxGetEventSensDims <- function() {
  .Call(`_rxode2_eventSensGetDims`)
}

#' Save / restore the installed event-sensitivity shape
#'
#' R view of the C API's `rxode2EventSensShapeSave()` /
#' `rxode2EventSensShapeRestore()`: the whole shape, dims plus the model's
#' dosing-derivative function pointers, so a caller can bracket a batch of
#' solves that install a different model's shape.  The raw vector holds live
#' function pointers -- valid only in the session that produced it, never
#' serialize it.
#'
#' @param buf A raw vector from `.rxEventSensShapeSave()`.
#' @return `.rxEventSensShapeSave()` a raw vector; `.rxEventSensShapeRestore()`
#'   invisibly `NULL`.
#' @noRd
.rxEventSensShapeSave <- function() {
  .Call(`_rxode2_eventSensShapeSave`)
}

#' @rdname dot-rxEventSensShapeSave
#' @noRd
.rxEventSensShapeRestore <- function(buf) {
  invisible(.Call(`_rxode2_eventSensShapeRestore`, buf))
}

#' Point the rxode2 event-sensitivity globals at a jump-sensitivity model
#'
#' For downstream packages (e.g. nlmixr2est's FOCEi) that solve a sensitivity
#' model through a direct C++ `ind_solve()` loop, bypassing `rxSolve()`: sets
#' rxode2's event ("jump") sensitivity function pointers and runtime dims to
#' `model` and turns the jumps on.  The jump blocks are bounds-guarded, so
#' smaller models solved afterwards skip the injection safely.  Pair with
#' `rxEventSensDeactivate()` after the run.  The C API entry points behind this
#' (`rxode2EventSensLoadFull()` and the shape save/restore) are in rxode2's
#' function-pointer table, for callers that need the swap from C++.
#'
#' @param model A built jump-sensitivity model (carrying `eventSensInfo`).
#' @return invisibly `TRUE` when the runtime was bound to `model`: its jumps, or
#'   for an fd model the resets of its sensitivities at replace, multiply and
#'   turn-off records; `FALSE` otherwise (no sensitivities).
#' @export
#' @keywords internal
rxEventSensLoadModel <- function(model) {
  .info <- tryCatch(model$eventSensInfo, error = function(e) NULL)
  if (is.null(.info) || identical(.info$mode, "fd")) {
    return(invisible(.rxEventSensInstallReset(model, load = TRUE)))
  }
  .trans <- rxModelVars(model)$trans
  # registered first: the load looks the layout up by the model prefix
  .rxEventSensSetPruned(model, .info)
  .rxEventSensSetCov3(model, .info)
  .nState <- .info$map$nState
  .nParam <- length(.info$map$sensParams)
  .nParam2 <- if (is.null(.info$map$map2)) 0L else length(unique(.info$map$map2$q))
  .nParam3 <- if (is.null(.info$ev3)) 0L else .info$ev3$n3
  .Call(
    `_rxode2_eventSensLoadFull`,
    .trans,
    1L,
    as.integer(.nState),
    as.integer(.nParam),
    as.integer(.nParam2),
    as.integer(.nParam3),
    as.integer(.rxEventSensUseCalcJac(model))
  )
  invisible(TRUE)
}

#' Turn off the rxode2 event-sensitivity jump injection
#'
#' Resets the runtime gate set by [rxEventSensLoadModel()] (active = 0) after a
#' direct C++ solve loop completes, so later unrelated solves are unaffected.
#'
#' @return invisibly `NULL`.
#' @export
#' @keywords internal
rxEventSensDeactivate <- function() {
  invisible(.Call(`_rxode2_eventSensDeactivate`))
}

#' Refuse a pruned second order built for other modeled dose quantities
#'
#' A second order pruned around a modeled alag/F/rate/dur or mtime()
#' (`.rxSensEventPrune()`) carries the fingerprint `rx__sensEvFp__~<hash>` of
#' those quantities and the parameters each reads (`.rxSensEventFp()`).  When
#' the model text no longer gives the same fingerprint (edited after pruning),
#' the pruned rows and first-order structural zeros would be read as 0.  The
#' fingerprint also covers the d/dt(), initial conditions and dose-quantity
#' expressions, so an edit keeping their parameters is refused too (#2512).  A
#' layout that looks pruned without a fingerprint is refused once the model has
#' a modeled dose quantity or mtime().
#'
#' Run by `rxode2()` for every sensitivity model, whatever its event-sensitivity
#' mode (the finite-difference fallback reads the pruned layout too).
#'
#' @param obj A parsed model.
#' @return invisibly `NULL`; an error on a mismatch.
#' @noRd
.rxSensEventFpCheck <- function(obj) {
  .mv <- rxModelVars(obj)
  .fp <- regmatches(
    .mv$model["normModel"],
    gregexpr("(?m)^rx__sensEvFp__[~=][0-9]+(\\.[0-9]*)?([eE][+]?[0-9]+)?(?=;|$)", .mv$model["normModel"], perl = TRUE)
  )[[1]]
  if (length(.fp) == 0L) {
    ## a pruned layout without one (built before fingerprints, or the line
    ## removed) cannot tell its dose quantities: refuse it once it has one
    if (
      (length(unlist(.rxEventSensProp(.mv))) > 0L || isTRUE(as.integer(.mv$nMtime) > 0L)) &&
        .rxSensLooksPruned(.mv)
    ) {
      stop(
        "the model's pruned sensitivities have no fingerprint ('rx__sensEvFp__'), so they cannot be ",
        "checked against its modeled alag()/f()/rate()/dur()/mtime(); rebuild the sensitivities ",
        "from the model, or build them with prune = FALSE",
        call. = FALSE
      )
    }
    return(invisible(NULL))
  }
  map <- .rxEventSensMap(obj)
  .st <- map$states
  if (is.null(map)) {
    ## every sensitivity pruned: the physical ODE states, no parameter
    .st <- grep("^rx__", .mv$normal.state, value = TRUE, invert = TRUE)
  }
  .s <- .rxLoadPrune(obj, doConst = FALSE, pkTime = TRUE)
  .vars <- unique(c(map$sensParams, map$map2$q))
  .ex <- .rxSensEventExprs(.s, .st)
  .now <- .rxSensEventFp(.ex, .st, .vars, .s)
  ## read as a number (a rewrite may use scientific notation); an mtime() whose
  ## value did not load cannot be fingerprinted
  .old <- suppressWarnings(as.numeric(sub("^rx__sensEvFp__[~=]", "", .fp)))
  if (anyNA(.old) || any(.old != as.numeric(.now)) || length(setdiff(.s$..mtimeVars, .s$..mtimeOrd)) > 0L) {
    stop(
      "the model's pruned sensitivities were built for other modeled ",
      "alag()/f()/rate()/dur()/mtime() (or parameters moving them), d/dt() or initial ",
      "conditions than the model has now; ",
      "rebuild the sensitivities from the edited model, or build them with prune = FALSE",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Assemble the event-sensitivity information for a built model
#'
#' Combines the resolved mode, the index map, and the symbolic total-derivative
#' tables; `NULL` for `mode = "fd"` or models without first-order sensitivities.
#'
#' @param obj A built model (rxUi, rxode2, modelVars).
#' @param mode Resolved mode from `.rxEventSensMode()`.
#' @return A list `(mode, map, derivs)` or `NULL`.
#' @noRd
.rxEventSensInfo <- function(obj, mode) {
  if (identical(mode, "fd")) {
    return(NULL)
  }
  .map <- .rxEventSensMap(obj)
  if (is.null(.map)) {
    return(NULL)
  }
  .map <- .rxEventSensFilterMap(obj, .map)
  if (is.null(.map)) {
    return(NULL)
  }
  .d <- .rxEventSensDerivs(obj, map = .map)
  .ev3 <- .rxEventSensEv3Tab(.map, .rxEventSensUseCalcJac(obj), isTRUE(.d$auto3))
  # the third-order jump of a moving event needs the ev3 tables with moving rows
  if (!is.null(.map$map3) && (is.null(.ev3) || bitwAnd(.ev3$flag, 2L) == 0L)) {
    .kinds <- c(lag = "alag()", rate = "rate()", dur = "dur()")
    .bad <- .kinds[vapply(names(.kinds), function(.k) nrow(.d[[.k]]) > 0L, logical(1))]
    if (length(.bad) > 0L) {
      stop(
        "third-order sensitivities (calcSens3) are not supported with a modeled ",
        paste(.bad, collapse = "/"),
        " that depends on a sensitivity parameter in this model (the exact moving-event ",
        "jump needs the dense layout without matExp()/indLin() and second-order ",
        "sensitivities of the parameter); use ",
        "calcSens/calcSens2 only, or fix the alag()/rate()/dur() to constants",
        call. = FALSE
      )
    }
  }
  .mv <- rxModelVars(obj)
  # params: declared param names (plain vs indexed)
  list(
    mode = mode,
    map = .map,
    derivs = .d,
    params = .mv$params,
    ev3 = .ev3,
    delayCmt = stats::setNames(seq_along(.mv$state), .mv$state)
  )
}
