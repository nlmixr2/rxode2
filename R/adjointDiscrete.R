## Discrete adjoint sensitivity analysis (fixed-step explicit RK4).
##
## The discrete adjoint differentiates the exact RK4 step map and transposes it,
## so its gradient equals the discrete forward sensitivity of the same scheme to
## machine precision (cf. Zhang, Abhyankar, Constantinescu & Anitescu, "Discrete
## Adjoint Sensitivity Analysis of Hybrid Dynamical Systems").  The adjoint is
## reverse-mode differentiation through the four RK4 stages using the symbolic F,
## dF/dy and dF/dtheta from .rxJacobian().  Reference/validation implementation.

#' Build symbolic evaluators for the discrete adjoint (RHS, Jacobian, forcing)
#'
#' Parses the model once and returns closures that evaluate the ODE RHS `F`, the
#' state Jacobian `dF/dy` and the parameter forcing `dF/dtheta` at an arbitrary
#' state (needed at interior RK4 stage points).  Pair with
#' [.rxDiscreteForwardSens()] and [.rxDiscreteAdjointGrad()].
#'
#' @param object model definition accepted by [rxode2::rxode2()].
#' @param calcSens character vector of parameters to differentiate w.r.t.
#' @return a list with `st` (state names), `ns`, `np`, `calcSens`, and evaluator
#'   closures `Fe(x, params)`, `FXe(x, params)` (`ns x ns`), `FPe(x, params)`
#'   (`ns x np`).
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
.rxDiscreteAdjointBuild <- function(object, calcSens) {
  calcSens <- .rxSensVarNames(calcSens, .rxParams(object, TRUE))
  .rxHistRefuse(object, calcSens, "with adjoint sensitivities")
  .model <- rxode2::rxS(rxode2::rxGetModel(object), FALSE, promoteLinSens = FALSE)
  .st <- rxode2::rxStateOde(.model)
  .ns <- length(.st)
  .np <- length(calcSens)
  if (.ns == 0L) {
    stop("discrete adjoint requires a model with ODE states", call. = FALSE)
  }
  invisible(rxode2::.rxJacobian(.model, c(.st, calcSens)))
  .model$..followBy <- .rxSEres(c(.st, calcSens)) # .rxSEfollow()
  ## bind each symengine object to a local before rxFromSE (NSE gotcha)
  .fromSE <- function(nm) {
    .d <- get0(nm, envir = .model, inherits = FALSE)
    rxode2::rxFromSE(.d)
  }
  .Fexpr <- vapply(.st, function(i) .fromSE(paste0("rx__d_dt_", i, "__")), character(1))
  .FXexpr <- matrix("", .ns, .ns)
  .FPexpr <- matrix("", .ns, .np)
  for (i in seq_len(.ns)) {
    for (j in seq_len(.ns)) {
      .FXexpr[i, j] <- .fromSE(paste0("rx__df_", .st[i], "_dy_", .st[j], "__"))
    }
  }
  for (i in seq_len(.ns)) {
    for (p in seq_len(.np)) {
      .FPexpr[i, p] <- .fromSE(paste0("rx__df_", .st[i], "_dy_", calcSens[p], "__"))
    }
  }
  ## bioavailability F(theta) per dose compartment and d/dtheta, for the
  ## additive-bolus dose jump X[c] += F*amt
  .fStr <- list()
  .dFdpStr <- list()
  for (.c in .st) {
    .fSE <- .rxAdjointGet(.model, "rx_f_", .c, "_")
    if (!is.null(.fSE)) {
      .fStr[[.c]] <- rxode2::rxFromSE(.fSE)
      .dFdpStr[[.c]] <- vapply(calcSens, function(p) .rxAdjointDStr(.fSE, p), character(1))
    }
  }
  ## pre-parse every expression once and evaluate the parsed forms against a
  ## single reusable environment updated in place per call
  .parse1 <- function(s) parse(text = s)[[1]]
  .FexprP <- lapply(.Fexpr, .parse1)
  .FXexprP <- lapply(as.vector(.FXexpr), .parse1)
  .FPexprP <- lapply(as.vector(.FPexpr), .parse1)
  .fStrP <- lapply(.fStr, .parse1)
  .dFdpStrP <- lapply(.dFdpStr, function(v) lapply(v, .parse1))
  .env <- new.env(parent = baseenv())
  assign("Rx_pow_di", function(a, b) a^b, .env)
  assign("Rx_pow", function(a, b) a^b, .env)
  assign("round", .rxCRound, .env)
  assign("%%", .rxCFmod, .env)
  assign("expit", function(x, a = 0, b = 1) a + (b - a) / (1 + exp(-x)), .env)
  assign("logit", function(x, a = 0, b = 1) log((x - a) / (b - x)), .env)
  # model defaults such as `k <- 0.5` stay symbolic; supplied params override
  .def <- .rxAdjDefaults(object)
  .setState <- function(x) {
    for (i in seq_len(.ns)) {
      assign(.st[i], x[i], envir = .env)
    }
  }
  .setParams <- function(params) {
    # refill omitted defaults so an earlier call's override does not persist
    params <- .rxAdjParams(params, .def)
    .nm <- names(params)
    for (i in seq_along(params)) {
      assign(.nm[i], params[[i]], envir = .env)
    }
    .rxSensBindIdx(params, .env)
  }
  .evList <- function(pl) vapply(pl, eval, numeric(1), envir = .env)
  list(
    st = .st,
    ns = .ns,
    np = .np,
    calcSens = calcSens,
    fStr = .fStr,
    dFdpStr = .dFdpStr,
    ## evaluate F(theta) for a dose cmt at parameters only (no state)
    evP = function(cmtStr, params) {
      .setState(numeric(.ns))
      .setParams(params)
      eval(cmtStr, .env)
    },
    Fe = function(x, p) {
      .setState(x)
      .setParams(p)
      .evList(.FexprP)
    },
    FXe = function(x, p) {
      .setState(x)
      .setParams(p)
      matrix(.evList(.FXexprP), .ns, .ns)
    },
    FPe = function(x, p) {
      .setState(x)
      .setParams(p)
      matrix(.evList(.FPexprP), .ns, .np)
    },
    ## pre-parsed bioavailability forms for the dose jump
    fStrP = .fStrP,
    dFdpStrP = .dFdpStrP,
    evScalar = function(pexpr, params) {
      .setState(numeric(.ns))
      .setParams(params)
      eval(pexpr, .env)
    }
  )
}

## Resolve an additive-bolus dose jump (cmt index, F*amt magnitude, d(F*amt)/dtheta).
## dose = list(step = <0-based grid step>, cmt = <state name>, amt = <numeric>).
.rxDiscreteDoseJump <- function(build, dose, params) {
  .ci <- match(dose$cmt, build$st)
  if (dose$cmt %in% names(build$fStrP)) {
    .Fval <- build$evScalar(build$fStrP[[dose$cmt]], params)
    .dFdp <- vapply(build$dFdpStrP[[dose$cmt]], build$evScalar, numeric(1), params = params)
  } else {
    .Fval <- 1
    .dFdp <- numeric(build$np)
  }
  list(ci = .ci, Fval = .Fval, dFdp = .dFdp, amt = dose$amt)
}

## one fixed-step explicit RK4 step; returns next state + the four stage states
.rxRk4Step <- function(build, Xn, params, h) {
  .k1 <- build$Fe(Xn, params)
  .a2 <- Xn + h / 2 * .k1
  .k2 <- build$Fe(.a2, params)
  .a3 <- Xn + h / 2 * .k2
  .k3 <- build$Fe(.a3, params)
  .a4 <- Xn + h * .k3
  .k4 <- build$Fe(.a4, params)
  list(Xnext = Xn + h / 6 * (.k1 + 2 * .k2 + 2 * .k3 + .k4), stages = list(Xn, .a2, .a3, .a4))
}

#' Discrete forward sensitivity of a fixed-step RK4 solve
#'
#' Integrates the state and its exact derivative `S = dX/dtheta` through the RK4
#' map, storing the stages for the discrete adjoint.
#'
#' @param build object from [.rxDiscreteAdjointBuild()].
#' @param X0 named numeric initial state (order = `build$st`).
#' @param params named numeric parameter vector.
#' @param h fixed step size.
#' @param nStep number of RK4 steps (final time `= h * nStep`).
#' @param doses optional list of additive-bolus dose specs, each
#'   `list(step = <0-based grid step>, cmt = <state name>, amt = <numeric>)`;
#'   applied (with bioavailability `f(cmt)` if defined) at the start of the step.
#' @param S0 optional initial sensitivity (`ns x np`); default zero.
#' @return list with `XN`, `SN` (`ns x np`), `Sall` (per-step `S`), `stages`.
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
.rxDiscreteForwardSens <- function(build, X0, params, h, nStep, doses = NULL, S0 = NULL) {
  .ns <- build$ns
  .np <- build$np
  .X <- X0
  .S <- if (is.null(S0)) matrix(0, .ns, .np) else S0
  .Sall <- vector("list", nStep)
  .stages <- vector("list", nStep)
  .dstep <- if (length(doses)) split(doses, vapply(doses, function(d) d$step, numeric(1))) else list()
  for (n in seq_len(nStep)) {
    for (.d in .dstep[[as.character(n - 1L)]]) {
      # dose at grid step n-1 (start of step)
      .j <- .rxDiscreteDoseJump(build, .d, params)
      .X[.j$ci] <- .X[.j$ci] + .j$Fval * .j$amt
      .S[.j$ci, ] <- .S[.j$ci, ] + .j$amt * .j$dFdp
    }
    .s4 <- .rxRk4Step(build, .X, params, h)
    .stages[[n]] <- .s4$stages
    .a1 <- .s4$stages[[1]]
    .a2 <- .s4$stages[[2]]
    .a3 <- .s4$stages[[3]]
    .a4 <- .s4$stages[[4]]
    .dk1 <- build$FXe(.a1, params) %*% .S + build$FPe(.a1, params)
    .dk2 <- build$FXe(.a2, params) %*% (.S + h / 2 * .dk1) + build$FPe(.a2, params)
    .dk3 <- build$FXe(.a3, params) %*% (.S + h / 2 * .dk2) + build$FPe(.a3, params)
    .dk4 <- build$FXe(.a4, params) %*% (.S + h * .dk3) + build$FPe(.a4, params)
    .S <- .S + h / 6 * (.dk1 + 2 * .dk2 + 2 * .dk3 + .dk4)
    .X <- .s4$Xnext
    .Sall[[n]] <- .S
  }
  list(XN = .X, SN = .S, Sall = .Sall, stages = .stages)
}

#' Discrete adjoint gradient of a trajectory objective
#'
#' Given the RK4 stages from [.rxDiscreteForwardSens()] and, per observation
#' step, the objective covector `c_n = dG/dX_{step_n}`, computes `dG/dtheta` by
#' reverse-mode differentiation through the RK4 steps -- equal to
#' `sum_n c_n^T S_{step_n}` to machine precision, in one backward pass.
#'
#' @param build object from [.rxDiscreteAdjointBuild()].
#' @param stages RK4 stage list from [.rxDiscreteForwardSens()].
#' @param params named numeric parameter vector.
#' @param h fixed step size (same as the forward solve).
#' @param obsSteps integer step indices at which observation covectors apply.
#' @param cov list of covector vectors (length `ns`), aligned with `obsSteps`.
#' @param doses optional list of additive-bolus dose specs (same format as
#'   [.rxDiscreteForwardSens()]); the exact transpose of the forward dose jump
#'   is applied, contributing `amt * dF/dtheta * lambda_c` to `dG/dtheta`.
#' @param lam0Cov optional initial-condition sensitivity `dX0/dtheta` (`ns x np`)
#'   to add the terminal transversality `lambda(t0)^T dX0/dtheta`; default none.
#' @return named numeric vector `dG/dtheta` over `build$calcSens`.
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
.rxDiscreteAdjointGrad <- function(build, stages, params, h, obsSteps, cov, doses = NULL, lam0Cov = NULL) {
  .ns <- build$ns
  .np <- build$np
  .nStep <- length(stages)
  .lam <- numeric(.ns)
  .mu <- numeric(.np)
  .obsMap <- match(seq_len(.nStep), obsSteps)
  .dstep <- if (length(doses)) split(doses, vapply(doses, function(d) d$step, numeric(1))) else list()
  for (n in .nStep:1) {
    if (!is.na(.obsMap[n])) {
      .lam <- .lam + cov[[.obsMap[n]]]
    }
    .a1 <- stages[[n]][[1]]
    .a2 <- stages[[n]][[2]]
    .a3 <- stages[[n]][[3]]
    .a4 <- stages[[n]][[4]]
    .Xbar <- .lam
    .k1b <- h / 6 * .Xbar
    .k2b <- h / 3 * .Xbar
    .k3b <- h / 3 * .Xbar
    .k4b <- h / 6 * .Xbar
    .a4b <- t(build$FXe(.a4, params)) %*% .k4b
    .Xbar <- .Xbar + .a4b
    .k3b <- .k3b + h * .a4b
    .mu <- .mu + t(build$FPe(.a4, params)) %*% .k4b
    .a3b <- t(build$FXe(.a3, params)) %*% .k3b
    .Xbar <- .Xbar + .a3b
    .k2b <- .k2b + h / 2 * .a3b
    .mu <- .mu + t(build$FPe(.a3, params)) %*% .k3b
    .a2b <- t(build$FXe(.a2, params)) %*% .k2b
    .Xbar <- .Xbar + .a2b
    .k1b <- .k1b + h / 2 * .a2b
    .mu <- .mu + t(build$FPe(.a2, params)) %*% .k2b
    .a1b <- t(build$FXe(.a1, params)) %*% .k1b
    .Xbar <- .Xbar + .a1b
    .mu <- .mu + t(build$FPe(.a1, params)) %*% .k1b
    .Ybar <- as.vector(.Xbar) # dG/dY_{n-1}, Y = post-dose state at step n-1
    for (.d in .dstep[[as.character(n - 1L)]]) {
      # transpose of the dose-parameter jump
      .j <- .rxDiscreteDoseJump(build, .d, params)
      .mu <- .mu + .j$amt * .j$dFdp * .Ybar[.j$ci]
    }
    .lam <- .Ybar # additive bolus: dD/dX = I
  }
  .g <- as.vector(.mu)
  if (!is.null(lam0Cov)) {
    .g <- .g + as.vector(.lam %*% lam0Cov)
  } # IC transversality
  stats::setNames(.g, build$calcSens)
}

## adjoint-expansion model builder for the in-engine discrete-adjoint `rk4s`
## method

## a symbolic value the expansion model environment holds under the pasted name (NULL when absent)
.rxAdjointGet <- function(model, ...) .rxSEfollow(model, get0(paste0(...), envir = model, inherits = FALSE))

## d(se)/d(wrt) as rxode2 text; "0" when the expression is absent (NB: rxFromSE is NSE, so assign the derivative first;
## `parent` is the caller's frame so each call does not add a new frame to the bounded UDF search list)
.rxAdjointDStr <- function(se, wrt, parent = parent.frame()) {
  if (is.null(se)) {
    return("0")
  }
  .d <- symengine::D(se, .rxSEres(wrt))
  # read at events: comparisons (max() in a divisor) have their locally constant derivative
  .old <- .rxSEstate$stepZeroD
  .oldHist <- .rxSEstate$parHistD
  .rxSEstate$stepZeroD <- TRUE
  .rxSEstate$parHistD <- TRUE
  on.exit({
    .rxSEstate$stepZeroD <- .old
    .rxSEstate$parHistD <- .oldHist
  })
  rxode2::rxFromSE(.d, parent = parent)
}

## `levels(name) <- c(...)` for one string-valued output of the original model
.rxAdjointLevelsLine <- function(name, mv) {
  sprintf(
    "levels(%s) <- c(%s)",
    name,
    paste(vapply(mv$strAssign[[name]], deparse1, character(1)), collapse = ", ")
  )
}

## the variable a carried assignment line defines (`mtime(t1)=...` defines t1)
.rxAdjointLhsName <- function(line) {
  ifelse(
    grepl("^mtime[(]", line),
    sub("^mtime[(]([^)]*)[)].*$", "\\1", line),
    sub("[[:space:]]*(=|<-).*$", "", line)
  )
}

## Carried output assignments in the original model's lhs order, each string
## output's levels() just before its first assignment.  Internal lines (capture
## variables, lag snapshots) stay right after the line they follow.
.rxAdjointOutputLines <- function(lines, mv) {
  if (length(lines) == 0L) {
    return(character(0))
  }
  .nm <- .rxAdjointLhsName(lines)
  .key <- match(.nm, mv$lhs)
  for (.i in seq_along(.key)) {
    if (is.na(.key[.i])) .key[.i] <- if (.i == 1L) 0 else .key[.i - 1L]
  }
  .ord <- order(.key, seq_along(lines))
  lines <- lines[.ord]
  .nm <- .nm[.ord]
  .ret <- character(0)
  .done <- character(0)
  for (.i in seq_along(lines)) {
    if (.nm[.i] %in% names(mv$strAssign) && !(.nm[.i] %in% .done)) {
      .ret <- c(.ret, .rxAdjointLevelsLine(.nm[.i], mv))
      .done <- c(.done, .nm[.i])
    }
    .ret <- c(.ret, lines[.i])
  }
  .ret
}

## Statements of the original model (`mv`) that the expansion does not rebuild
## from the symengine derivatives of the pruned load (`model`): `head` precedes
## the ODEs (param() in the original order, numeric defaults), `mtime` stands
## among them (`mtAt`), `ode` follows them (initial conditions, past()
## histories), and `tail` follows the rx__adj* lhs blocks so they keep starting
## at lhs index 0 (output columns, adaptive dosing, dvid(), extra compartments).
.rxAdjointCarryLines <- function(model, mv, st) {
  .lhs0 <- model$..lhs0
  .isStr <- names(.lhs0) %in% names(mv$strAssign)
  # constants later reassigned (`z <- 5; if (t > 1) z <- 2`)
  .prior <- model$..lhs0Prior
  .isStrP <- names(.prior) %in% names(mv$strAssign)
  .norm <- strsplit(rxNorm(mv), "\n", fixed = TRUE)[[1]]
  .ini <- character(0)
  # in the model's order: one initial condition may read another's state
  .iniPos <- vapply(
    st,
    function(.s) {
      .w <- which(startsWith(.norm, paste0(.s, "(0)=")))
      if (length(.w)) .w[1] else Inf
    },
    numeric(1)
  )
  for (.s in st[order(.iniPos)]) {
    .iSE <- .rxAdjointGet(model, "rx_", .s, "_ini_0__")
    if (!is.null(.iSE)) {
      .rhs <- rxFromSE(.iSE)
      # an expression that simplifies to a number has to stay an expression: inis() assigns it again (see
      # .rxIniHide()).  One expression line among the lines of the state is enough for that
      .lines <- .norm[startsWith(.norm, paste0(.s, "(0)="))]
      if (.rxIsNumText(.rhs) && !all(.rxIsNumText(sub(";\\s*$", "", sub("^[^=]*=", "", .lines))))) {
        .rhs <- paste0(.rhs, "+0")
      }
      .ini <- c(.ini, sprintf("%s(0)=%s", .s, .rhs))
    }
  }
  # an output of the original model whose last value is a substituted constant
  # (`if (t > 1) z <- 2; z <- 3`): assigned a second time, rxode2 keeps it an
  # output instead of a parameter
  .lhsNm <- sub("=.*$", "", model$..lhs)
  .outConst <- unname(.lhs0[!.isStr & names(.lhs0) %in% mv$lhs & !(names(.lhs0) %in% .lhsNm)])
  # covariate interpolation and dose-splitting declarations
  .decl <- .rxDirectiveLines(mv)
  .state <- .rxGenFunState(mv)
  .param <- if (length(mv$params)) sprintf("param(%s)", paste(mv$params, collapse = ", ")) else character(0)
  # a model time keeps its place among the ODEs (`mtAt`: how many of them precede it), its value written in the
  # parameters and covariates; its output column, if it has one, follows the derivative lines.  Below every ODE:
  # with the outputs, so an equation reads the value of the previous record, as in the model itself
  .lines <- gsub("[[:space:]]", "", .norm)
  .last <- function(.pre) max(0L, which(startsWith(.lines, .pre)))
  # (d/dt(x)~ hides the state)
  .ddt <- vapply(st, function(.s) max(.last(sprintf("d/dt(%s)=", .s)), .last(sprintf("d/dt(%s)~", .s))), 0L)
  .mtAt <- vapply(
    sprintf("mtime(%s)", vapply(model$..mtimeOrd, function(.v) rxFromSE(.v), "")),
    function(.v) sum(.ddt < .last(.v)),
    0L
  )
  .mtime <- model$..mtimeLines
  .mtOde <- .mtAt < length(st)
  .mtOut <- .mtime
  .mtOut[.mtOde] <- sub("^mtime[(]([^)]*)[)]=.*$", "\\1=\\1", .mtime[.mtOde])
  .mtOut <- .mtOut[!.mtOde | !grepl("^mtime[(][^)]*[)]~", .mtime)]
  list(
    # as in the sensitivity model, a lagged variable is defined ahead of the d/dt lines that read it
    head = c(.param, .decl, unname(.prior[!.isStrP]), unname(.lhs0[!.isStr]), .rxLhsPre(model, FALSE)),
    mtime = sub("^(mtime[(][^)]*[)])=", "\\1~", .mtime[.mtOde]),
    mtAt = unname(.mtAt[.mtOde]),
    ode = c(.ini, .rxPastBaseLinesFromEnv(model)),
    tail = c(
      .rxAdjointOutputLines(
        c(.mtOut, unname(.prior[.isStrP]), unname(.lhs0[.isStr]), .outConst, .rxLhsPost(model, FALSE)),
        mv
      ),
      model$..restoreLines,
      .state[c("statef", "dvid")]
    )
  )
}

## Whether a dosing modifier of one of `states` reads one of `pars`: asked of the model, as a derivative that
## is 0 at the
## current values (theta = 0, eta = 0) tells nothing.
.rxAdjointInModifier <- function(model, states, pars, kinds = c("f", "lag", "rate", "dur")) {
  for (.w in kinds) {
    for (.s in unique(states)) {
      for (.p in unique(pars)) {
        if (.rxAdjointDStr(.rxAdjointGet(model, "rx_", .w, "_", .s, "_"), .p) != "0") {
          return(TRUE)
        }
      }
    }
  }
  FALSE
}

## Stop when `eta`, along which there are tangent states, is in a dosing modifier of one of `states`.
.rxAdjointEtaInModifier <- function(model, states, eta, need, ...) {
  if (.rxAdjointInModifier(model, states, eta, ...)) {
    stop(sprintf("the tangent states of '%s', which is in a dosing modifier, %s", eta, need), call. = FALSE)
  }
}

## An eta that moves a dose in time also moves the dose history (tad(), tlast(), podo(), ...) that the right-hand side
## reads from then on.  The reverse of the tangents' jumps has no terms for that clock: its second derivatives with the
## lag, and its change on both sides of every later dose.  (A lag without an eta is served.)
.rxAdjointHistoryRhs <- function(model, states, etas) {
  .re <- "(^|[^A-Za-z0-9_.])(tad|tafd|tlast|tfirst|podo|dose|dosenum)0?\\("
  .rhs <- vapply(
    states,
    function(.s) {
      .e <- .rxAdjointGet(model, "rx__d_dt_", .s, "__")
      if (inherits(.e, "Basic")) rxode2::rxFromSE(.e) else ""
    },
    ""
  )
  if (any(grepl(.re, .rhs))) {
    for (.k in etas) {
      .rxAdjointEtaInModifier(
        model,
        states,
        .k,
        "have no adjoint yet when an ODE reads the dose history (tad(), tlast(), podo(), ...)",
        kinds = "lag"
      )
    }
  }
}

## The derivatives of the dosing modifiers the dose blocks hold: function(kind, state) gives NULL (no such
## modifier) or a function(p) with the text of its derivative; kind "idur" is 1 / dur().
## A tangent state dx_c/deta that the event jumps move (.rxEventSensTangents()) has no modifier of its own: its rows
## are the mixed second derivatives of its state's modifier, which the reverse of a jump reads there.
.rxAdjointModifierRows <- function(model, st, calcSens, mv, pairs = FALSE) {
  .text <- mv$model[["normModel"]]
  .tan <- .rxEventSensTangents(st, calcSens, .text)
  .has <- function(.k) any(startsWith(ls(model), paste0("rx_", .k, "_")))
  if (
    !is.null(.tan) &&
      !identical(utils::tail(calcSens, length(unique(.tan$param))), unique(.tan$param)) &&
      any(vapply(c("f", "lag", "rate", "dur"), .has, NA))
  ) {
    # the engine finds an eta's column by its place (src/adjTanJump.h)
    stop(
      "the parameters of the tangent states 'rx_as_*' must be the last of 'calcSens', in the states' order",
      call. = FALSE
    )
  }
  # (a model with pair rows runs on the forward model's own second-order states: its tangents are not jumped here)
  .all <- if (is.null(.tan) && !pairs) .rxEventSensTangents(st, .rxSensNameSE(union(mv$params, calcSens)), .text)
  for (.k in unique(.all$param)) {
    .rxAdjointEtaInModifier(model, .all$state, .k, "need it in 'calcSens'")
  }
  .ret <- function(kind, state) {
    .i <- match(state, .tan$sens)
    .c <- if (is.na(.i)) state else .tan$state[.i]
    .e <- .rxAdjointGet(model, "rx_", if (kind == "idur") "dur" else kind, "_", .c, "_")
    if (is.null(.e)) {
      return(NULL)
    }
    .inv <- if (kind == "idur") -1 / (.e * .e)
    .d <- function(.x, .p, .inv = NULL) {
      .r <- symengine::D(.x, .rxSEres(.p))
      if (is.null(.inv)) .r else .inv * .r
    }
    if (is.na(.i)) {
      return(function(p) {
        .r <- .d(.e, p, .inv)
        rxode2::rxFromSE(.r)
      })
    }
    .g <- .d(.e, .tan$param[.i], .inv)
    function(p) {
      .r <- .d(.g, p)
      rxode2::rxFromSE(.r)
    }
  }
  # (the event sensitivities move the tangents only when every state has one along each eta)
  .full <- is.null(.tan) || nrow(.tan) == length(unique(.tan$param)) * (length(st) - nrow(.tan))
  if (!.full && !pairs) {
    for (.k in unique(.tan$param)) {
      .rxAdjointEtaInModifier(model, setdiff(st, .tan$sens), .k, "need a tangent state of every state")
    }
  }
  attr(.ret, "tangents") <- !is.null(.tan)
  attr(.ret, "eta") <- .rxAdjointInModifier(model, .tan$state, .tan$param)
  attr(.ret, "nModel") <- length(unique(.tan$state))
  if (!is.null(.tan)) {
    .rxAdjointHistoryRhs(model, unique(.tan$state), unique(.tan$param))
  }
  .ret
}

## The adjoint jumps take f/alag/rate/dur as functions of the parameters only;
## refuse one that reads a state, which would need a d/dstate term.
.rxAdjointAssertModifiers <- function(model, st) {
  for (.k in st) {
    for (.w in c("f", "lag", "rate", "dur")) {
      .se <- .rxAdjointGet(model, "rx_", .w, "_", .k, "_")
      if (!inherits(.se, "Basic")) {
        next
      }
      # (tad(depot) reads the time of a dose, not the state)
      .se <- .rxTimeHold(.se, .rxTimeHist, "rx_tpH")$e
      for (.s in st) {
        if (.rxAdjointDStr(.se, .s) != "0") {
          stop(
            sprintf(
              paste0(
                "the discrete adjoint does not support a %s(%s)",
                " that depends on a state (%s); use sensMethod=\"forward\""
              ),
              if (.w == "lag") "alag" else .w,
              .k,
              .s
            ),
            call. = FALSE
          )
        }
      }
    }
  }
  invisible(TRUE)
}

## A past() history that depends on a sensitivity parameter has no adjoint term;
## refuse it.
.rxAdjointAssertPast <- function(model, st, calcSens) {
  for (.s in st) {
    for (.w in c("Rhs", "Tau")) {
      .txt <- .rxAdjointGet(model, "rx__past", .w, "_", .s, "__")
      if (!is.character(.txt)) {
        next
      }
      .bad <- intersect(tryCatch(all.vars(str2lang(.txt)), error = function(e) character(0)), calcSens)
      if (length(.bad)) {
        stop(
          sprintf(
            paste0(
              "the discrete adjoint does not support a past(%s)",
              " that depends on a sensitivity parameter (%s); use sensMethod=\"forward\""
            ),
            .s,
            paste(.bad, collapse = ", ")
          ),
          call. = FALSE
        )
      }
    }
  }
  invisible(TRUE)
}

## A switch at a time that moves with a sensitivity parameter needs a time-jump term
## the adjoint does not have; refuse it.  Read from the loaded model, which follows
## assignments of every kind: an mtime(), a comparison of time with an expression of the
## parameters (`t > lag + 1`), and one of the dose clock (`tad() > 1`) when its threshold or
## a modeled alag() moves it (a switch at the dose itself, `tad() > 0`, has the dose's jump).
.rxAdjointAssertMtime <- function(model, st, calcSens) {
  .p <- .rxSEres(calcSens)
  .free <- function(e) .rxEventSensFreeSyms(.rxSEfollow(model, e, by = .p))
  .mt <- model$..mtimeOrd
  .mtFree <- lapply(.mt, function(.v) .free(get(paste0("rx__mtimeRhs_", .v, "__"), envir = model)))
  .stop <- function(what, bad) {
    stop(
      sprintf(
        paste0(
          "the discrete adjoint does not support %s that depends on a sensitivity parameter (%s); ",
          "use sensMethod=\"forward\""
        ),
        what,
        paste(calcSens[.p %in% bad], collapse = ", ")
      ),
      call. = FALSE
    )
  }
  .bad <- intersect(unlist(.mtFree), .p)
  if (length(.bad)) {
    .stop("an mtime()", .bad)
  }
  .walk <- function(e) {
    if (is.numeric(e)) {
      return(invisible())
    }
    if (symengine::get_type(e) == "FunctionSymbol" && symengine::get_name(e) %in% c("rxGeq", "rxGt", "rxLeq", "rxLt")) {
      .fv <- .free(e)
      .bad <- intersect(.fv, .p)
      if (length(.bad) && any(c("t", "time") %in% .fv) && length(.rxTlCalls(e)) == 0L) {
        .stop(sprintf("a switch at a time ('%s')", rxFromSE(e)), .bad)
      }
    }
    for (.a in as.list(symengine::get_args(e))) {
      .walk(.a)
    }
    invisible()
  }
  for (.s in st) {
    .f <- get0(paste0("rx__d_dt_", .s, "__"), envir = model, inherits = FALSE)
    if (!is.null(.f)) .walk(.f)
  }
  .clock <- .rxClockMoving(model, st, calcSens)
  if (length(.clock)) {
    stop(
      "the discrete adjoint does not support a switch at a fixed time after a dose ('",
      .clock[1L],
      "') that moves with a sensitivity parameter or a modeled alag(); use sensMethod=\"forward\"",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

## The sweep does not solve linCmt(): an ODE state, dosing modifier or initial
## condition that reads its output or compartments cannot be reversed (the
## value would be read before it is set, and its derivatives taken as zero).
## `lines` are the expansion's `lhs=rhs` lines of those.
.rxAdjointAssertLinCmt <- function(mv, st, lines) {
  .norm <- strsplit(rxNorm(mv), "\n", fixed = TRUE)[[1]]
  .out <- sub("[=~].*$", "", grep("^[^=~]+[=~]linCmt[AB]?[(]", .norm, value = TRUE))
  if (!length(.out)) {
    return(invisible())
  }
  .rhs <- sub("^[^=]*=", "", lines)
  .read <- unlist(lapply(.rhs, function(.r) all.vars(str2lang(.r))))
  .bad <- intersect(.read, c(.out, setdiff(mv$state, st)))
  if (length(.bad)) {
    stop(
      "discrete adjoint: the ODE system reads '",
      paste(.bad, collapse = "', '"),
      "' from linCmt(), which the adjoint sweep does not solve; ",
      "write the linCmt() compartments as ODEs or use forward sensitivities",
      call. = FALSE
    )
  }
  invisible()
}

#' Build the adjoint-expansion model text for an in-engine discrete-adjoint solve
#'
#' Exposes the state Jacobian `F_X = dF/dy` and parameter forcing
#' `F_p = dF/dtheta` as rxode2 lhs assignments spliced onto the base ODE, so the
#' C++ backward sweep can evaluate them at any stage state via `calc_lhs`.  The
#' lhs are emitted in a fixed order: all `F_X` entries row-major
#' (`rx__adjFX_i_j__` at index `i*ns + j`), then `F_p` (`rx__adjFP_i_p__` at
#' `ns*ns + i*np + p`).  The rest of the model (initial conditions, dosing
#' modifiers, output columns, etc.) is carried through unchanged.
#'
#' @inheritParams .rxDiscreteAdjointBuild
#' @param slots emit the `rx__sens_*` output-slot states the full-trajectory
#'   solve writes; `FALSE` for the seeded scalar adjoint
#'   ([.rxAdjointSeeded()]), which needs none.
#' @param vjp also return `vjpText`, the vector-Jacobian-product companion
#'   (see [.rxAdjointVjpModel()]); `NULL` for delay models.
#' @param jac emit the dense `F_X`/`F_p` lhs; `FALSE` (with
#'   `slots = FALSE`, no delay, not stiff) leaves them out, so the seeded solve
#'   needs a companion (`vjpText` or `jacComp`).  The returned `jac` says which was built.
#'   Without `vjp` as well (the expansion liblsodaadj reverses through `jacComp`) no derivative
#'   block is an lhs: the dose and initial-condition blocks are rows of `jacComp$h2` (nonzero
#'   entries only, rows `.rxAdjDoseRow` + block), and the one marker lhs is
#'   `rx__adjVjp_<np>_<spMask>__` (`spMask`: which of dF, dlag, drate, dx0 exist, bits 0 to 3; bit 4 with `stiffSp`).
#' @param stiffSp with `stiff`, `jac = FALSE`, `slots = FALSE` and no `vjp`: the one-step stiff methods
#'   (`"ros4s"`, `"radauiia5s"`, ...) read their dJ/dtheta and dJ/dy blocks as rows of the Jacobian
#'   companion too (`jacComp$h2`, the second derivatives of the equations with respect to a state and a
#'   state or parameter), like `"liblsodaadj"` reads its Jacobian: the expansion then has no derivative
#'   table as an lhs and no `df()/dy()` line.
#' @param hvp parameter names (need not be in `calcSens`) for the second-order
#'   (Hessian-, Jacobian-vector-product) block of the `vjp` companion, used by
#'   the pair quadratures of [.rxAdjointSeeded()].
#' @param outputs named character vector of output expressions in the base
#'   states and parameters (needs `hvp`); adds their directional derivatives and
#'   Hessian-vector products to the companion.
#' @param hess with `hvp`, also the scalar Hessian of \eqn{L^T F} over (base states,
#'   `hvp`) as companion outputs `rx__hessO_<a>_<b>__` (upper triangle).  An
#'   integer keeps only the leading `hess` base states and also returns
#'   `pairXText`, the x-only companion over them (their VJP and scalar Hessian).
#' @param outputs1 further output expressions whose gradients alone (over the base states and `calcSens`) join
#'   the Jacobian companion (`jacComp`), after those of `outputs`: an engine then forms a seed set's cover and
#'   explicit terms from output seeds
#' @param contract with `hvp` and `hess = TRUE`: `NULL`, or a list of base states: `sum`, the contracted
#'   second-order state (the sum of the second tangents of the model states along pairs of directions, with weights
#'   that are parameters), `skip`, tangents without rows of second derivatives, and `over`, the model states.  The
#'   rows of `sum` are then over (`over`, `hvp`) alone, with its first derivatives over `hvp` beside them (`r` = the
#'   number of variables): the engine forms the rest from the rows of the tangents (`src/adjContract.h`)
#' @return list with `text` (expanded model text), `st`, `ns`, `np`,
#'   `calcSens`, and lhs layout `fxOff` (=0), `fpOff` (=ns*ns), `nlhsAdj`, and
#'   `dx0Off` (the initial-condition derivative block, -1 if none), `vjpText`,
#'   `pairXText`, `hvp`, `nh` (its length), `outputs`, `nOut` and `hess`.
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
.rxAdjointExpand <- function(
  object,
  calcSens,
  stiff = FALSE,
  slots = TRUE,
  vjp = FALSE,
  hvp = character(0),
  outputs = character(0),
  hess = FALSE,
  jac = TRUE,
  outputs1 = character(0),
  stiffSp = FALSE,
  contract = NULL
) {
  .oldHist <- .rxSEstate$parHistD
  .rxSEstate$parHistD <- TRUE
  on.exit(.rxSEstate$parHistD <- .oldHist, add = TRUE)
  # (a quadrature parameter may be one only the outputs read)
  calcSens <- .rxSensVarNames(
    calcSens,
    unique(c(
      .rxParams(object, TRUE),
      unlist(lapply(c(outputs, outputs1), function(.x) all.vars(parse(text = .x, keep.source = FALSE))))
    ))
  )
  # Prune if/else branches first (rxS cannot differentiate conditional-dosing
  # lines); the dosing modifiers (f/alag/rate/dur) remain as unconditional
  # assignments, each activated only when the data flags that dose.  A numeric
  # default such as `k <- 0.5` stays symbolic so the solve can override it;
  # other constants (`z <- 5; if (t > 1) z <- 2`) are substituted.
  .rxHistRefuse(object, calcSens, "with adjoint sensitivities", par = FALSE)
  .model <- .rxLoadPrune(object, doConst = rxode2::rxModelVars(object)$params, promoteLinSens = FALSE)
  .st <- rxode2::rxStateOde(.model)
  .ns <- length(.st)
  .np <- length(calcSens)
  if (.ns == 0L) {
    stop("discrete adjoint requires a model with ODE states", call. = FALSE)
  }
  .carry <- .rxAdjointCarryLines(.model, rxode2::rxModelVars(object), .st)
  invisible(rxode2::.rxJacobian(.model, c(.st, calcSens)))
  .model$..followBy <- .rxSEres(c(.st, calcSens)) # .rxSEfollow()
  .fromSE <- function(nm) {
    .d <- get0(nm, envir = .model, inherits = FALSE)
    if (.rxSEisZero(.d) || identical(.d, 0)) {
      return("0")
    }
    rxode2::rxFromSE(.d)
  }
  # the right-hand sides are written once for all states, their common sub-expressions as temporaries
  # (`rx_adjsh_<k>__`, ahead of the lines); a model time among the equations starts a new group, as the equations
  # after it read its new value
  .odeSe <- lapply(.st, function(i) {
    .d <- get0(paste0("rx__d_dt_", i, "__"), envir = .model, inherits = FALSE)
    if (inherits(.d, "Basic")) {
      .d
    } else if (is.numeric(.d) && length(.d) == 1L) {
      # (a constant right-hand side such as d/dt(x) = 1 is a plain number in the model environment)
      symengine::S(.d)
    } else {
      symengine::S(0)
    }
  })
  .odeAt <- vapply(seq_len(.ns), function(i) max(0L, .carry$mtAt[.carry$mtAt < i]), 0L)
  .odeText <- character(.ns)
  .odeDefs <- character(0)
  .odeDefsAt <- numeric(0)
  for (.a in unique(.odeAt)) {
    .w <- which(.odeAt == .a)
    .sh <- .rxSeShare(.odeSe[.w], if (.a == 0L) "rx_adjsh_" else sprintf("rx_adjsh_%d0", .a))
    .odeText[.w] <- .sh$text
    .odeDefs <- c(.odeDefs, .sh$defs)
    .odeDefsAt <- c(.odeDefsAt, rep(.a + 0.25, length(.sh$defs)))
  }
  .odeLines <- sprintf("d/dt(%s)=%s", .st, .odeText)
  # Preserve modeled dosing modifiers (f/alag/rate/dur) so the forward primal
  # applies the same dosing as the real model.
  .fLines <- character(0)
  for (k in seq_len(.ns)) {
    for (.w in c("f", "alag", "rate", "dur")) {
      .se <- .rxAdjointGet(.model, "rx_", sub("alag", "lag", .w), "_", .st[k], "_")
      if (!is.null(.se)) {
        .fLines <- c(.fLines, sprintf("%s(%s)=%s", .w, .st[k], rxode2::rxFromSE(.se)))
      }
    }
  }
  .rxAdjointAssertLinCmt(rxode2::rxModelVars(object), .st, c(.odeLines, .fLines, .carry$ode))
  .rxAdjointAssertModifiers(.model, .st)
  .rxAdjointAssertPast(.model, .st, calcSens)
  .rxAdjointAssertMtime(.model, .st, unique(c(calcSens, hvp)))
  .fxLines <- character(0)
  # Analytic Jacobian for the stiff adjoint solvers only (Rosenbrock/implicit-RK
  # and the dop853s+ros4s composite).  Emit the nonzero base block (F_X) as real
  # df()/dy() lines so codegen fills calc_jac; the sens block is zero (d/dt==0)
  # and the solver zero-inits the Jacobian, so it stays 0.
  .jacLines <- character(0)
  # stiffSp: the Jacobian and its derivatives are rows of the Jacobian companion, not lines of the model
  .spStiff <- isTRUE(stiffSp) && isTRUE(stiff) && identical(jac, FALSE) && !isTRUE(slots) && !isTRUE(vjp)
  # (its companion holds dJ/dtheta, dJ/dy and the `outputs1` gradients: no pair block, and so no `hvp` outputs)
  if (.spStiff && length(hvp)) {
    stop("`stiffSp` does not take `hvp`; give output gradients with `outputs1`", call. = FALSE)
  }
  if (isTRUE(stiff) && !.spStiff) {
    for (i in seq_len(.ns)) {
      for (j in seq_len(.ns)) {
        .je <- .fromSE(paste0("rx__df_", .st[i], "_dy_", .st[j], "__"))
        if (!identical(.je, "0") && nzchar(.je)) {
          .jacLines <- c(.jacLines, sprintf("df(%s)/dy(%s)=%s", .st[i], .st[j], .je))
        }
      }
    }
  }
  .fxE <- matrix("0", .ns, .ns)
  for (i in seq_len(.ns)) {
    for (j in seq_len(.ns)) {
      .fxE[i, j] <- .fromSE(paste0("rx__df_", .st[i], "_dy_", .st[j], "__"))
    }
  }
  .fxLines <- sprintf("rx__adjFX_%d_%d__=%s", rep(seq_len(.ns) - 1L, each = .ns), rep(seq_len(.ns) - 1L, .ns), t(.fxE))
  # F_p is built AFTER the delay scan so a param-dependent delay tau(p) can add
  # its breaking-point correction to the quadrature source F_p.
  .dtauList <- vector("list", .ns) # per state i: list(stateJ, tau, djac, dtauByP)
  # DDE delayed Jacobian F_Xd[i][j] = d f_i / d(delay(y_j, tau)) and the delay
  # duration tau, as nBase x nBase lhs blocks, for the anticipating costate term.
  # Reuses the delayed-Jacobian machinery from .rxDelaySensAugment (R/dde.R).
  .fxdLines <- character(0)
  .tauLines <- character(0)
  .dtauLines <- character(0)
  .hasDelayAdj <- FALSE
  .fxdMat <- matrix("0", .ns, .ns)
  .tauMat <- matrix("0", .ns, .ns)
  .dtauMat <- vector("list", .ns) # [[i]][[j]] = named dtau/dp over calcSens (dose-jump)
  # Collect every delay() subexpression by walking the R expression tree
  # (symengine's VecBasic accessors are masked after .rxJacobian).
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
  # Replace every structurally-identical `target` node with `repl` in a tree
  # (spacing-robust; text gsub is unreliable against rxFromSE spacing).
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
  for (i in seq_len(.ns)) {
    .fi <- .rxAdjointGet(.model, "rx__d_dt_", .st[i], "__")
    if (is.null(.fi)) {
      next
    }
    .fiTxt <- rxode2::rxFromSE(.fi)
    .fullExpr <- parse(text = .fiTxt)[[1L]]
    .dcalls <- .findDelays(.fullExpr)
    if (length(.dcalls) == 0L) {
      next
    }
    .seen <- character(0)
    for (.dc in .dcalls) {
      .dcTxt <- deparse1(.dc)
      if (.dcTxt %in% .seen) {
        next
      } # identical() subst already captured all copies
      .seen <- c(.seen, .dcTxt)
      .stateJ <- deparse1(.dc[[2L]])
      .tau <- deparse1(.dc[[3L]])
      .j <- match(.stateJ, .st)
      if (is.na(.j)) {
        next
      }
      # d f_i / d(delay(y_j, tau)): substitute a plain symbol for delay(), then
      # differentiate w.r.t. it.
      .gName <- "rx__gdlyATMP__"
      .modTxt <- deparse1(.rxSEresLang(.substDelay(.fullExpr, .dc, as.name(.gName))))
      .dj <- symengine::D(.rxSEparse(.modTxt), symengine::Symbol(.gName))
      .djTxt <- gsub(.gName, paste0("delay(", .stateJ, ",", .tau, ")"), rxode2::rxFromSE(.dj), fixed = TRUE)
      # one delay per (equation, state): the layout keeps one tau for each pair
      if (!identical(.tauMat[i, .j], "0") && !identical(.tauMat[i, .j], .tau)) {
        stop(
          "the adjoint methods do not support two delay() of '",
          .stateJ,
          "' with different delays in d/dt(",
          .st[i],
          "); use forward sensitivities",
          call. = FALSE
        )
      }
      .fxdMat[i, .j] <- if (identical(.fxdMat[i, .j], "0")) {
        .djTxt
      } else {
        paste0(.fxdMat[i, .j], "+(", .djTxt, ")")
      }
      .tauMat[i, .j] <- .tau
      .hasDelayAdj <- TRUE
      # Param-dependent delay tau(p): d tau / d p per calcSens param (resolved in
      # the symengine env), feeding the breaking-point correction to F_p below.
      .dtauByP <- stats::setNames(rep("0", .np), calcSens)
      .tauRes <- tryCatch(eval(.rxSEresLang(parse(text = .tau)[[1L]]), envir = .model), error = function(e) NULL)
      if (!is.null(.tauRes) && inherits(.tauRes, "Basic")) {
        for (.pp in calcSens) {
          .dD <- tryCatch(symengine::D(.tauRes, .rxSEres(.pp)), error = function(e) NULL)
          if (!is.null(.dD)) .dtauByP[.pp] <- rxode2::rxFromSE(.dD)
        }
      }
      if (any(.dtauByP != "0")) {
        .dtauList[[i]] <- c(.dtauList[[i]], list(list(stateJ = .stateJ, tau = .tau, djac = .djTxt, dtauByP = .dtauByP)))
        if (is.null(.dtauMat[[i]])) {
          .dtauMat[[i]] <- vector("list", .ns)
        }
        .dtauMat[[i]][[.j]] <- .dtauByP # for the dose-jump block
      }
    }
  }
  # F_p (quadrature source): explicit df_i/dp plus, for a param-dependent delay
  # tau(p), the breaking-point term -(d f_i/d delay(y_j,tau)) * rxDelayD(y_j,tau)
  # * d tau/dp (dual of the forward-sens term in .rxDelaySensAugment).
  .fpLines <- character(0)
  .fpE <- matrix("0", .ns, .np)
  for (i in seq_len(.ns)) {
    for (p in seq_len(.np)) {
      .fpExpr <- .fromSE(paste0("rx__df_", .st[i], "_dy_", calcSens[p], "__"))
      for (.z in .dtauList[[i]]) {
        .dt <- .z$dtauByP[[calcSens[p]]]
        if (!is.null(.dt) && !identical(.dt, "0")) {
          .fpExpr <- paste0(.fpExpr, "-(", .z$djac, ")*rxDelayD(", .z$stateJ, ",", .z$tau, ")*(", .dt, ")")
        }
      }
      .fpE[i, p] <- .fpExpr
      .fpLines <- c(.fpLines, sprintf("rx__adjFP_%d_%d__=%s", i - 1L, p - 1L, .fpExpr))
    }
  }
  if (.hasDelayAdj) {
    for (i in seq_len(.ns)) {
      for (j in seq_len(.ns)) {
        .fxdLines <- c(.fxdLines, sprintf("rx__adjFXd_%d_%d__=%s", i - 1L, j - 1L, .fxdMat[i, j]))
        .tauLines <- c(.tauLines, sprintf("rx__adjTau_%d_%d__=%s", i - 1L, j - 1L, .tauMat[i, j]))
      }
    }
    # d tau_ij / d p block (i,j,p) for the dose-induced breaking-point jump the
    # smooth rxDelayD term misses; applied per dose in the C++ backward sweep.
    for (i in seq_len(.ns)) {
      for (j in seq_len(.ns)) {
        for (p in seq_len(.np)) {
          .v <- if (!is.null(.dtauMat[[i]]) && !is.null(.dtauMat[[i]][[j]])) .dtauMat[[i]][[j]][[calcSens[p]]] else "0"
          if (is.null(.v)) {
            .v <- "0"
          }
          .dtauLines <- c(.dtauLines, sprintf("rx__adjDtau_%d_%d_%d__=%s", i - 1L, j - 1L, p - 1L, .v))
        }
      }
    }
  }
  # rx__sens_<state>_BY_<param>__ output-storage compartments (d/dt = 0): the
  # backward sweep writes dy_k(t_i)/dtheta_p here per observation.  Emitted after
  # the base ODEs so state order is [base, sens]; slot (k,p) is nBase + k*np + p.
  .sensLines <- character(0)
  if (isTRUE(slots)) {
    for (k in seq_len(.ns)) {
      for (p in seq_len(.np)) {
        .sensLines <- c(.sensLines, sprintf("d/dt(rx__sens_%s_BY_%s__)=0", .st[k], calcSens[p]))
      }
    }
  }
  # dF/dtheta of per-compartment bioavailability F, as lhs (rx__adjdF_k_p__), for
  # the adjoint contribution mu += amt*dF/dtheta*lambda[c].
  .mod <- .rxAdjointModifierRows(.model, .st, calcSens, rxode2::rxModelVars(object), pairs = length(hvp) > 0L)
  # tells the engine about the tangent states ("Plain": no f(), alag(), rate() or dur(); "Eta": an eta is in
  # one of them)
  .plain <- bitwAnd(as.integer(rxode2::rxModelVars(object)$needSort), 15L) == 0L
  .tanKind <- if (.plain) {
    "Plain"
  } else if (attr(.mod, "eta")) {
    "Eta"
  }
  .tanLine <- if (attr(.mod, "tangents")) paste0("rx__adjTan", .tanKind, "__=0")
  # the rows of f(), alag() and rate()/dur(): a comparison has a derivative of 0, as in the forward event
  # sensitivities (.rxEventSensFromSE())
  .stepOld <- .rxSEstate$stepZeroD
  on.exit(.rxSEstate$stepZeroD <- .stepOld, add = TRUE)
  .rxSEstate$stepZeroD <- TRUE
  .dfLines <- character(0)
  for (k in seq_len(.ns)) {
    .fSE <- .mod("f", .st[k])
    for (p in seq_len(.np)) {
      .dfLines <- c(
        .dfLines,
        sprintf("rx__adjdF_%d_%d__=%s", k - 1L, p - 1L, if (is.null(.fSE)) "0" else .fSE(calcSens[p]))
      )
    }
  }
  # a companion-only expansion without a modeled F has no use for the all-zero block (the stiff and
  # delay layouts keep it: their offsets assume it)
  if (
    identical(jac, FALSE) &&
      !isTRUE(vjp) &&
      !isTRUE(slots) &&
      !isTRUE(stiff) &&
      !.hasDelayAdj &&
      all(endsWith(.dfLines, "=0"))
  ) {
    .dfLines <- character(0)
  }
  # dlag/dtheta of a per-compartment modeled lag time, as lhs (rx__adjDlag_k_p__),
  # for the dose-time transversality jump mu += -amt*dlag_c/dtheta*(lambda^T F_X[:,c]).
  .dlagLines <- character(0)
  .hasLagAdj <- FALSE
  for (k in seq_len(.ns)) {
    if (!is.null(.rxAdjointGet(.model, "rx_lag_", .st[k], "_"))) .hasLagAdj <- TRUE
  }
  if (.hasLagAdj) {
    for (k in seq_len(.ns)) {
      .lSE <- .mod("lag", .st[k])
      for (p in seq_len(.np)) {
        .dlagLines <- c(
          .dlagLines,
          sprintf("rx__adjDlag_%d_%d__=%s", k - 1L, p - 1L, if (is.null(.lSE)) "0" else .lSE(calcSens[p]))
        )
      }
    }
  }
  # the time terms of a dose that a lag moves (.rxAdjointTimeRows()), right after the dlag block
  .timeLines <- if (.hasLagAdj && .np > 0L) {
    .rxAdjointHistoryRate(.model, .st, calcSens)
    .tm <- .rxAdjointTimeRows(
      .model,
      .st,
      calcSens,
      .rxAdjointTimeCovs(object, calcSens),
      if (isTRUE(attr(.mod, "eta"))) attr(.mod, "nModel") else 0L
    )
    sprintf("rx__adjTm_%d__=%s", seq_along(.tm) - 1L, .tm)
  }
  .timeMark <- if (length(.timeLines)) sprintf("rx__adjTime_%d__=0", length(.timeLines))
  # dR/dtheta of a per-compartment modeled infusion, as lhs (rx__adjDrate_k_p__),
  # for the infusion forcing quadrature and off-boundary transversality duals: d(rate)/dtheta in the first .ns
  # rows, d(1/dur)/dtheta in the next .ns (runtime multiplies by amt).  A dose reads the row of its own kind
  # (rxAdjDrateRow(), src/adjRecCtx.h); a compartment with only one of the two has it in both.
  .drateLines <- character(0)
  .rateOf <- lapply(.st, function(.k) .mod("rate", .k))
  .idurOf <- lapply(.st, function(.k) .mod("idur", .k))
  .noRate <- vapply(.rateOf, is.null, NA)
  .noDur <- vapply(.idurOf, is.null, NA)
  .hasRateAdj <- !all(.noRate & .noDur)
  if (.hasRateAdj) {
    # (an infusion copy of an adjoint tangent declares both: the dummy
    # rate() = 1 / dur() = 1 marks it, the other is the real one)
    .dummy <- function(.w) {
      vapply(
        .st,
        function(.k) {
          .e <- if (startsWith(.k, "rx_as_")) .rxAdjointGet(.model, "rx_", .w, "_", .k, "_")
          !is.null(.e) && identical(rxode2::rxFromSE(.e), "1")
        },
        NA
      )
    }
    .useDur <- .noRate | (!.noDur & .dummy("rate"))
    .useRate <- .noDur | (!.noRate & !.useDur & .dummy("dur"))
    .rateOf[.useDur] <- .idurOf[.useDur]
    .idurOf[.useRate] <- .rateOf[.useRate]
    .se <- c(.rateOf, .idurOf)
    for (k in seq_along(.se)) {
      for (p in seq_len(.np)) {
        .drateLines <- c(
          .drateLines,
          sprintf("rx__adjDrate_%d_%d__=%s", k - 1L, p - 1L, if (is.null(.se[[k]])) "0" else .se[[k]](calcSens[p]))
        )
      }
    }
  }
  # d(initial condition)/dtheta as lhs (rx__adjDx0_k_p__), for the term
  # mu += lambda^T dX0/dtheta at the window start and at each reset (which
  # restores the initial conditions); only emitted when one is nonzero.
  # an initial condition that reads another state (`y(0) <- b * x`) reads that
  # state's initial condition, so substitute those before differentiating
  .iniEnv <- new.env(parent = emptyenv())
  .hasIni <- logical(.ns)
  for (k in seq_len(.ns)) {
    .iSE <- .rxAdjointGet(.model, "rx_", .st[k], "_ini_0__")
    if (is.numeric(.iSE)) {
      .iSE <- symengine::S(format(.iSE, digits = 17))
    }
    if (inherits(.iSE, "Basic")) {
      assign(.st[k], .iSE, envir = .iniEnv)
      .hasIni[k] <- TRUE
    }
  }
  # in the model's order: an initial condition reads only those set before it
  .norm0 <- strsplit(rxode2::rxNorm(rxode2::rxModelVars(object)), "\n", fixed = TRUE)[[1]]
  .iniPos <- vapply(
    .st,
    function(.s) {
      .w <- which(startsWith(.norm0, paste0(.s, "(0)=")))
      if (length(.w)) .w[1] else Inf
    },
    numeric(1)
  )
  for (k in order(.iniPos)) {
    if (!.hasIni[k]) {
      next
    }
    .iSE <- get0(.st[k], envir = .iniEnv, inherits = FALSE)
    for (j in which(.hasIni & .iniPos < .iniPos[k])) {
      .iSE <- symengine::subs(.iSE, .rxSEres(.st[j]), get0(.st[j], envir = .iniEnv, inherits = FALSE))
    }
    assign(.st[k], .iSE, envir = .iniEnv)
  }
  .dx0 <- matrix("0", .ns, .np)
  for (k in which(.hasIni)) {
    .iSE <- get0(.st[k], envir = .iniEnv, inherits = FALSE)
    for (p in seq_len(.np)) {
      .dx0[k, p] <- .rxAdjointDStr(.iSE, calcSens[p])
    }
  }
  .hasDx0Adj <- any(.dx0 != "0")
  .rxSEstate$stepZeroD <- .stepOld
  .dx0Lines <- if (.hasDx0Adj) {
    sprintf(
      "rx__adjDx0_%d_%d__=%s",
      rep(seq_len(.ns) - 1L, each = .np),
      rep(seq_len(.np) - 1L, times = .ns),
      as.vector(t(.dx0))
    )
  } else {
    character(0)
  }
  # STIFF (Rosenbrock) only: the stage matrix W = I/(h*gamma) - J depends on theta
  # and y through J, so the exact discrete adjoint needs rx__adjJp_ = dJ/dtheta
  # and rx__adjJy_ = dJ/dy (d2f/dy2, zero for state-linear f).
  .jpLines <- character(0)
  .jyLines <- character(0)
  .jdLines <- character(0)
  if (.spStiff && .hasDelayAdj) {
    stop("`stiffSp` does not cover a model with delay()", call. = FALSE)
  }
  if (isTRUE(stiff) && !.spStiff) {
    for (i in seq_len(.ns)) {
      for (j in seq_len(.ns)) {
        .dfx <- .rxAdjointGet(.model, "rx__df_", .st[i], "_dy_", .st[j], "__")
        # J reads the history too: rx__adjJd_ = dJ/d(delay(y_m, tau)), d2f/dy dy(t - tau)
        .jd <- if (.hasDelayAdj) .rxAdjJdRow(.dfx, .st, .findDelays, .substDelay) else character(0)
        .jdLines <- c(.jdLines, sprintf("rx__adjJd_%d_%d_%d__=%s", i - 1L, j - 1L, seq_along(.jd) - 1L, .jd))
        for (p in seq_len(.np)) {
          .expr <- .rxAdjointDStr(.dfx, calcSens[p])
          # a parameter delay moves the history J reads: -Jd * rxDelayD * dtau/dp
          for (m in which(.jd != "0")) {
            .dt <- if (!is.null(.dtauMat[[i]]) && !is.null(.dtauMat[[i]][[m]])) {
              .dtauMat[[i]][[m]][[calcSens[p]]]
            } else {
              "0"
            }
            if (!identical(.dt, "0")) {
              .expr <- paste0(.expr, "-(", .jd[m], ")*rxDelayD(", .st[m], ",", .tauMat[i, m], ")*(", .dt, ")")
            }
          }
          .jpLines <- c(.jpLines, sprintf("rx__adjJp_%d_%d_%d__=%s", i - 1L, j - 1L, p - 1L, .expr))
        }
        for (m in seq_len(.ns)) {
          .jyLines <- c(
            .jyLines,
            sprintf("rx__adjJy_%d_%d_%d__=%s", i - 1L, j - 1L, m - 1L, .rxAdjointDStr(.dfx, .st[m]))
          )
        }
      }
    }
  }
  # lhs layout (contiguous from 0): fx, fp, df, [jp, jy if stiff, jd if stiff and DDE],
  # [fxd, tau, dtau if DDE]  (dtau is the (i,j,p) dose-jump block), [dlag],
  # [drate], [dx0]; the carried output columns follow
  # jac = FALSE: no dense F_X/F_p lhs, only the marker rx__adjVjp_<np>__; the reverse
  # stages then go through the VJP companion (.rxAdjointVjpModel())
  .jac <- !(identical(jac, FALSE) && !isTRUE(slots) && !.hasDelayAdj && (!isTRUE(stiff) || .spStiff))
  # companion-only expansion (liblsodaadj's small-block reversal): the dose and initial-condition blocks are
  # rows of the Jacobian companion (their nonzero entries), not lhs; the marker's second number says which exist
  .sp <- !.jac && !isTRUE(vjp)
  .dose <- NULL
  .spMask <- 0L
  if (.sp) {
    .bl <- list(.dfLines, .dlagLines, .drateLines, .dx0Lines, .timeLines)
    .spMask <- as.integer(sum(2^(0:3)[lengths(.bl[1:4]) > 0L]) + (if (.spStiff) 16L else 0L))
    .dose <- do.call(
      rbind,
      lapply(seq_along(.bl), function(.b) {
        .e <- sub("^[^=]*=", "", .bl[[.b]])
        .w <- which(!(.e %in% c("0", "0.0", "")))
        # (the time rows are one table: its last entry gives the companion's buffer the table's full length)
        if (.b == 5L && length(.e)) {
          .w <- union(.w, length(.e))
        }
        data.frame(
          row = rep(.rxAdjDoseRow + .b - 1L, length(.w)),
          u = (.w - 1L) %/% max(.np, 1L),
          r = .ns + (.w - 1L) %% max(.np, 1L),
          expr = .e[.w]
        )
      })
    )
    .dfLines <- .dlagLines <- .drateLines <- .dx0Lines <- .timeLines <- character(0)
  }
  .denseN <- if (.jac) .ns * .ns + .ns * .np else 1L
  .afterStiff <- if (isTRUE(stiff)) {
    .denseN + .ns * .np + .ns * .ns * .np + (if (.hasDelayAdj) 2L else 1L) * .ns * .ns * .ns
  } else {
    .denseN + length(.dfLines)
  }
  # dlag block is appended last (after the DDE blocks) so it shifts no offset
  .afterDelay <- .afterStiff + (if (.hasDelayAdj) 2L * .ns * .ns + .ns * .ns * .np else 0L)
  .dlagLen <- if (.hasLagAdj) .ns * .np + length(.timeLines) else 0L
  .drateLen <- if (.hasRateAdj) 2L * .ns * .np else 0L
  .vjpOn <- isTRUE(vjp) && !.hasDelayAdj
  if (is.numeric(hess) && (length(hess) != 1L || is.na(hess) || hess != round(hess) || hess < 1 || hess > .ns)) {
    stop("'hess' must be TRUE/FALSE or a whole number of states in 1..", .ns, call. = FALSE)
  }
  .pairX <- .vjpOn && length(hvp) && is.numeric(hess) && hess >= 1L
  if (.pairX && hess < .ns && !all(.fxE[seq_len(hess), -seq_len(hess)] %in% c("0", "0.0", ""))) {
    stop("'hess' = ", hess, " needs the leading states' right-hand sides free of the later states", call. = FALSE)
  }
  .hvpText <- if (.vjpOn && length(hvp)) {
    .rxAdjointHvpText(.model, .st, hvp, .rxAdjointHvpDep(.model, .st, .iniEnv, .hasIni, hvp), outputs, hess)
  }
  .vjpText <- if (.vjpOn) c(.rxAdjointVjpText(.st, .fxE, .fpE), .hvpText)
  # a parameter only the outputs (or `hvp`, `calcSens`) name is declared, so the solve and the companion carry it
  # the Jacobian companion's pair block: which `hvp` a dosing modifier reads; `.depBolus`: only bioavailabilities
  # do, and none of them reads a state, so a bolus's second-order jump term is the companion's rows of it
  .depHvp <- if (length(hvp) && !isTRUE(vjp) && !.hasDelayAdj) {
    .rxAdjointHvpDep(.model, .st, new.env(), logical(.ns), hvp)
  } else {
    logical(length(hvp))
  }
  .depState <- function(.k) any(.rxAdjointHvpDep(.model, .st, new.env(), logical(.ns), .st, kinds = .k))
  .depBolus <- any(.depHvp) &&
    !any(.rxAdjointHvpDep(.model, .st, new.env(), logical(.ns), hvp, kinds = c("lag", "rate", "dur"))) &&
    !.depState("f")
  # `.depMove`: lag times, rates and durations may read a direction too (event times move, rates are forcings):
  # no modifier reads a state
  .depMove <- any(.depHvp) && !.depState(c("f", "lag", "rate", "dur"))
  .depBolus <- .depBolus || .depMove
  .outPar <- unique(c(
    hvp,
    calcSens,
    unlist(lapply(c(outputs, outputs1), function(.x) all.vars(parse(text = .x, keep.source = FALSE))))
  ))
  .mv0 <- rxode2::rxModelVars(object)
  # (calcSens holds the normalized spelling THETA_1_ of a model's THETA[1])
  .outPar <- setdiff(
    grep(.rxSeSharedRe, .outPar, value = TRUE, invert = TRUE),
    c(.mv0$params, if (length(.mv0$params)) .rxSensNameSE(.mv0$params), .mv0$lhs, .mv0$state, "t", "time", "pi")
  )
  .outPar <- if (length(.outPar)) sprintf("param(%s)", paste(.outPar, collapse = ", "))
  # subject-constant exp()/log()/^ terms as statements ahead of the lines, so rxode2's per-subject cache applies
  .hz <- .rxAdjointHoist(
    c(
      c(.carry$mtime, .odeDefs, .odeLines)[order(c(.carry$mtAt, .odeDefsAt, seq_len(.ns) - 0.5))],
      .carry$ode,
      .fLines,
      .sensLines,
      .jacLines,
      if (.jac) .fxLines,
      if (.jac) {
        .fpLines
      } else if (.sp) {
        sprintf("rx__adjVjp_%d_%d__=0", .np, .spMask)
      } else {
        sprintf("rx__adjVjp_%d__=0", .np)
      },
      .dfLines,
      .jpLines,
      .jyLines,
      .jdLines,
      .fxdLines,
      .tauLines,
      .dtauLines,
      .dlagLines,
      .timeLines,
      .drateLines,
      .dx0Lines,
      .timeMark,
      .tanLine
    ),
    unique(c(rxode2::rxModelVars(object)$params, calcSens))
  )
  list(
    text = paste(
      c(.carry$head, .outPar, .hz$defs, .hz$lines, .carry$tail),
      collapse = "\n"
    ),
    st = .st,
    ns = .ns,
    np = .np,
    calcSens = calcSens,
    stiff = isTRUE(stiff),
    fxOff = if (.jac) 0L else -1L,
    fpOff = if (.jac) .ns * .ns else -1L,
    dfOff = if (length(.dfLines)) .denseN else -1L,
    jpOff = if (isTRUE(stiff) && !.spStiff) .ns * .ns + 2L * .ns * .np else -1L,
    jyOff = if (isTRUE(stiff) && !.spStiff) .ns * .ns + 2L * .ns * .np + .ns * .ns * .np else -1L,
    fxdOff = if (.hasDelayAdj) .afterStiff else -1L,
    tauOff = if (.hasDelayAdj) .afterStiff + .ns * .ns else -1L,
    dtauOff = if (.hasDelayAdj) .afterStiff + 2L * .ns * .ns else -1L,
    dlagOff = if (.hasLagAdj && !.sp) .afterDelay else -1L,
    drateOff = if (.hasRateAdj && !.sp) .afterDelay + .dlagLen else -1L,
    dx0Off = if (.hasDx0Adj && !.sp) .afterDelay + .dlagLen + .drateLen else -1L,
    spMask = .spMask,
    hasDelay = .hasDelayAdj,
    nlhsAdj = .denseN,
    sensOff = .ns,
    vjpText = .vjpText,
    # Jacobian companion: every nonzero dF/dy and dF/dp entry, one call (the small-block reversal)
    # with `hvp` (and no `vjp`) it also carries the second derivatives the pair quadratures contract
    jacComp = if (!.hasDelayAdj) {
      .rxAdjointJacText(
        fxSE = matrix(
          lapply(seq_len(.ns * (.ns + .np)), function(.k) {
            .d <- get0(
              paste0("rx__df_", .st[(.k - 1L) %% .ns + 1L], "_dy_", c(.st, calcSens)[(.k - 1L) %/% .ns + 1L], "__"),
              envir = .model,
              inherits = FALSE
            )
            if (is.character(.d)) .rxSEparse(.d) else .d
          }),
          .ns,
          .ns + .np
        ),
        .st,
        .fxE,
        .fpE,
        if (.spStiff) {
          # dJ/dtheta and dJ/dy: the second derivatives of each equation over (state, state or parameter)
          .tn <- .rxAdjointHvpText(
            .model,
            .st,
            calcSens,
            outputs = character(0),
            hess = .ns,
            tensor = TRUE,
            outputs1 = outputs1,
            calcSens = calcSens
          )
          # (the output gradients' rows, 2 ns + nOut + output, are kept whole:
          # an engine forms the covers of output seeds)
          .kp <- which(.tn$u < .ns | .tn$row >= 2L * .ns)
          .tn[c("row", "u", "r", "val")] <- lapply(.tn[c("row", "u", "r", "val")], function(.v) .v[.kp])
          # (the entries as expressions, when they are shared, are kept with their rows)
          if (!is.null(.tn$se)) {
            .tn$se <- .tn$se[.kp]
          }
          c(.tn, list(dep = logical(length(calcSens))))
        } else if ((length(hvp) || length(outputs1)) && !isTRUE(vjp)) {
          c(
            .rxAdjointHvpText(
              .model,
              .st,
              hvp,
              outputs = if (length(hvp)) outputs else character(0),
              # without `hvp` only the output gradients (no second derivatives)
              hess = if (!length(hvp)) {
                0L
              } else if (is.numeric(hess)) {
                hess
              } else {
                TRUE
              },
              tensor = TRUE,
              ini = mget(.st[.hasIni], .iniEnv),
              outputs1 = outputs1,
              calcSens = calcSens,
              contract = contract,
              mods = if (.depBolus) {
                .mods <- lapply(c("f", if (.depMove) c("lag", "rate", "dur")), function(.k) {
                  stats::setNames(mget(paste0("rx_", .k, "_", .st, "_"), .model, ifnotfound = list(NULL)), .st)
                })
                .rhs <- stats::setNames(mget(paste0("rx__d_dt_", .st, "__"), .model, ifnotfound = list(NULL)), .st)
                c(
                  .mods,
                  if (.depMove) .rxAdjTimeMods(.mods, .rhs, .rxAdjointTimeCovs(object, c(hvp, calcSens)), contract$over)
                )
              }
            ),
            # depBolus: the bioavailabilities' rows are in the table (a bolus's term is formed); depMove: the lag
            # times', rates' and durations' too (the terms of moving event times and of infusions)
            # depKinds: which kinds (f, lag, rate, dur) read a direction
            list(
              covs = if (.depMove) .rxAdjointTimeCovs(object, c(hvp, calcSens)),
              dep = .depHvp,
              depBolus = .depBolus,
              depMove = .depMove,
              depKinds = vapply(
                c(f = "f", lag = "lag", rate = "rate", dur = "dur"),
                function(.k) any(.rxAdjointHvpDep(.model, .st, new.env(), logical(.ns), hvp, kinds = .k)),
                logical(1)
              )
            )
          )
        },
        .dose
      )
    },
    # x-only pair companion: VJP over the leading `hess` states plus their scalar Hessian
    pairXText = if (.pairX) {
      .hx <- seq_len(as.integer(hess))
      c(
        .rxAdjointVjpText(.st[.hx], .fxE[.hx, .hx, drop = FALSE], .fpE[.hx, , drop = FALSE]),
        .rxAdjointHvpText(.model, .st, hvp, hess = hess, hessOnly = TRUE)
      )
    },
    jac = .jac,
    hvp = as.character(hvp),
    nh = length(hvp),
    outputs = if (length(hvp)) outputs else character(0),
    nOut = if (length(hvp)) length(outputs) else 0L,
    hess = if (length(hvp) && (isTRUE(hess) || is.numeric(hess))) hess else FALSE
  )
}

#' Derivatives of one Jacobian entry with respect to each state's delay() read
#'
#' @param dfx the Jacobian entry (a symengine `Basic`, or `NULL` for zero)
#' @param st the base states
#' @param findDelays,substDelay the expansion's delay() call walker and substituter
#' @return character, one derivative per state (`"0"` when the entry reads no delay of it)
#' @noRd
.rxAdjJdRow <- function(dfx, st, findDelays, substDelay) {
  .ret <- rep("0", length(st))
  if (is.null(dfx)) {
    return(.ret)
  }
  .full <- parse(text = rxode2::rxFromSE(dfx))[[1L]]
  .gName <- "rx__gdlyJTMP__"
  for (.dc in unique(findDelays(.full))) {
    .m <- match(deparse1(.dc[[2L]]), st)
    if (is.na(.m)) {
      next
    }
    .mod <- deparse1(.rxSEresLang(substDelay(.full, .dc, as.name(.gName))))
    .d <- symengine::D(.rxSEparse(.mod), symengine::Symbol(.gName))
    .d <- rxode2::rxFromSE(.d)
    if (identical(.d, "0")) {
      next
    }
    .d <- gsub(.gName, deparse1(.dc), .d, fixed = TRUE)
    .ret[.m] <- if (identical(.ret[.m], "0")) .d else paste0(.ret[.m], "+(", .d, ")")
  }
  .ret
}

#' Hoist the subject-constant transcendental terms of expansion lines into statements
#'
#' The expansion inlines every `exp(...)` of the model's parameter lines into the
#' right-hand sides, so rxode2's per-subject value cache never sees them.  Each
#' subtree that is a call to `exp`, `log`, `^`, ... of parameters and numbers alone
#' becomes one statement `.rxhN__~<subtree>` ahead of the lines (equal subtrees share
#' one statement), which rxode2 then evaluates once per subject.  A `~` statement is not
#' an lhs column of the solve, so the lhs layout does not move.
#' @param lines model lines (`name=rhs`, `d/dt(x)=rhs`, `df(x)/dy(y)=rhs`; others are kept)
#' @param consts names that are constant over a subject (the model's parameters)
#' @return list: `defs` (statements to emit first), `lines`
#' @noRd
.rxAdjointHoist <- function(lines, consts, prefix = ".rxh") {
  .root <- c(
    "exp",
    "log",
    "log10",
    "log1p",
    "expm1",
    "sqrt",
    "^",
    "abs",
    "sin",
    "cos",
    "tan",
    "tanh",
    "sinh",
    "cosh",
    "atan"
  )
  .ari <- c("(", "+", "-", "*", "/")
  .tab <- new.env(parent = emptyenv())
  .defs <- character(0)
  .isC <- function(e) {
    if (is.numeric(e)) {
      TRUE
    } else if (is.name(e)) {
      as.character(e) %in% consts
    } else if (is.call(e) && is.name(e[[1L]]) && as.character(e[[1L]]) %in% c(.root, .ari)) {
      all(vapply(as.list(e)[-1L], .isC, NA))
    } else {
      FALSE
    }
  }
  .txt <- function(e) paste(deparse(e, width.cutoff = 500L, control = "digits17"), collapse = "")
  .walk <- function(e) {
    if (!is.call(e)) {
      return(e)
    }
    .top <- is.name(e[[1L]]) && as.character(e[[1L]]) %in% .root && .isC(e)
    for (.i in seq_along(e)[-1L]) {
      .a <- .walk(e[[.i]])
      if (!is.null(.a)) e[[.i]] <- .a
    }
    if (!.top) {
      return(e)
    }
    .key <- .txt(e)
    .tk <- digest::digest(.key) # (an environment's names are limited to 10000 bytes)
    .nm <- get0(.tk, envir = .tab, inherits = FALSE)
    if (is.null(.nm)) {
      .nm <- sprintf("%s%d__", prefix, length(.defs) + 1L)
      assign(.tk, .nm, envir = .tab)
      .defs <<- c(.defs, sprintf("%s~%s", .nm, .key))
    }
    as.name(.nm)
  }
  # (`name~rhs`, a shared sub-expression's line, too: an exp() of parameters inside a sum with a state is hoisted)
  .re <- "^(d/dt\\([^)]*\\)|df\\([^)]*\\)/dy\\([^)]*\\)|[A-Za-z_][A-Za-z0-9_.]*)([=~])([^=].*)$"
  .out <- vapply(
    lines,
    function(.l) {
      .m <- regmatches(.l, regexec(.re, .l))[[1L]]
      if (length(.m) != 4L) {
        return(.l)
      }
      .e <- tryCatch(parse(text = .m[4L], keep.source = FALSE)[[1L]], error = function(e) NULL)
      if (is.null(.e) || (.m[3L] == "~" && .isC(.e))) {
        # (a `~` line of parameters alone is a cached statement of rxode2 itself)
        return(.l)
      }
      .n0 <- length(.defs)
      .r <- .walk(.e)
      if (is.name(.e) || length(.defs) == .n0 && identical(.r, .e)) {
        return(.l)
      }
      paste0(.m[2L], .m[3L], .txt(.r))
    },
    character(1),
    USE.NAMES = FALSE
  )
  list(defs = .defs, lines = .out)
}

#' Is a symengine expression the literal 0? (`rxFromSE()` would give "0"; skips its cost)
#' @noRd
.rxSEisZero <- function(e) {
  # (the type first: the text of a large expression is long to write only to see that it is not "0")
  inherits(e, "Basic") && identical(symengine::get_type(e), "Integer") && identical(as.character(e), "0")
}

#' The outermost `linCmtB()` calls of a text
#' @param txt character(1), model text
#' @return character, the calls in order of appearance
#' @noRd
.rxSeLinCmtCalls <- function(txt) {
  .re <- "(?<![A-Za-z0-9_.])linCmtB(\\((?:[^()]++|(?1))*+\\))"
  regmatches(txt, gregexpr(.re, txt, perl = TRUE))[[1L]]
}

#' The value call (`which1 = which2 = -1`) a `linCmtB()` read depends on
#' @param calls character, `linCmtB()` state reads
#' @return character, the value call with the arguments of each; `NA` for the value call itself and for the
#'   eta-space carry's reads (-33 .. -36), which read what the carry's own advance computed
#' @noRd
.rxSeLinCmtValue <- function(calls) {
  .re <- "^(linCmtB\\((?:[^,()]*,){5})([^,()]*),([^,()]*),"
  .w <- regmatches(calls, regexec(.re, calls, perl = TRUE))
  .w1 <- suppressWarnings(as.numeric(vapply(.w, `[`, "", 3L)))
  .ret <- sub(.re, "\\1-1,-1,", calls, perl = TRUE)
  .ret[is.na(.w1) | .w1 == -1 | .w1 < -30] <- NA_character_
  .ret
}

#' Which `linCmtB()` calls of the whole-written nodes of `.rxSeShare()` become temporaries
#'
#' Only state reads are shared (`.rxOptLinCmtIsStateRead()`, as in `rxOptExpr()`); with a state-changing call among
#' the expressions every call stays where it is, since the temporaries would move the reads ahead of it.
#' A read needs the record's value call to have run, and the temporaries come before the lines that hold it, so the
#' value call of every read is the first temporary.
#' @param txt character, the text of the nodes
#' @param n integer, how often each node is used
#' @return character, the calls to define, in order
#' @noRd
.rxSeLinCmtShared <- function(txt, n) {
  .mark <- .rxOptLinCmtMarkStateReads(paste(txt, collapse = "\n"))
  if (grepl("linCmtB(", .mark, fixed = TRUE)) {
    return(character(0))
  }
  .calls <- lapply(txt, .rxSeLinCmtCalls)
  .all <- unlist(.calls)
  .cnt <- tapply(rep(n, lengths(.calls)), factor(.all, unique(.all)), sum)
  .val <- .rxSeLinCmtValue(names(.cnt))
  .ret <- unique(c(.val[!is.na(.val)], names(.cnt)[.cnt > 1L]))
  # (a call whose arguments read the history or draw at random is not moved)
  .imp <- .rxOptCallRe(setdiff(c(.rxOptImpureBuiltin, .rxImpureFunNames()), "linCmtB"))
  .ret[!grepl(.rxOptHistRe, .ret, perl = TRUE) & !grepl(.imp, .ret, perl = TRUE)]
}

#' Text of the nodes of `.rxSeShare()`'s graph that are written whole (all but symbols and constants)
#' @param nd environment, node id -> list(e, type, kids, lit, fn)
#' @param cn environment, node id -> how often the node is used
#' @return list: `txt` (named by node id), `calls` (the `linCmtB()` calls to define, `.rxSeLinCmtShared()`)
#' @noRd
.rxSeWholeNodes <- function(nd, cn) {
  .txt <- character(0)
  .n <- integer(0)
  for (.k in ls(nd, all.names = TRUE)) {
    .node <- nd[[.k]]
    # (a step derivative's Subs is written from its own rule, and a number through .write()'s fast path)
    if (
      length(.node$kids) == 0L && is.null(.node$lit) &&
        !(.node$type %in% c("Symbol", "Constant", "Integer", "RealDouble"))
    ) {
      .e <- .node$e # (rxFromSE() takes its argument unevaluated)
      .txt[[.k]] <- rxode2::rxFromSE(.e)
      .n <- c(.n, cn[[.k]])
    }
  }
  .has <- grepl("linCmtB(", .txt, fixed = TRUE)
  list(txt = .txt, calls = if (any(.has)) .rxSeLinCmtShared(.txt[.has], .n[.has]) else character(0))
}

#' A symengine `Subs(Derivative(F(...), ...), ...)` node of a step function, resolved without its values
#'
#' The graph version of the tuple rules of `.rxSubsTupleExpand()`: the derivative of a comparison, of `ifelse()` with
#' respect to its condition or of a second order is 0 almost everywhere, and the first derivative of `ifelse(C, v, B)`
#' with respect to a branch `v` (C and B free of substitution variables) is `ifelse(C, 1, 0)`.  The derivative of an
#' estimated threshold is written whole.
#' @param e a symengine node of type `Subs`
#' @return `NULL` (not such a node: it is written whole), or a list: `lit` (the text, or its tail after
#'   `ifelse(<cond>`), `fn`, and `cond` (the condition node, when `lit` is a tail)
#' @noRd
.rxSeSubsStep <- function(e) {
  .a <- symengine::get_args(e)
  if (length(.a) < 3L || !identical(symengine::get_type(.a[[1L]]), "Derivative")) {
    return(NULL)
  }
  .d <- symengine::get_args(.a[[1L]])
  .f <- .d[[1L]]
  if (!identical(symengine::get_type(.f), "FunctionSymbol")) {
    return(NULL)
  }
  .fn <- symengine::get_name(.f)
  if (.fn %in% c(.rxSEstepFun, "ifelse") && .rxSeKeepStep(e, .a[[3L]])) {
    return(NULL)
  }
  if (.fn %in% .rxSEstepFun) {
    return(list(lit = "0", fn = .fn))
  }
  if (.fn != "ifelse") {
    return(NULL)
  }
  if (length(.d) > 2L) {
    return(list(lit = "0", fn = .fn))
  }
  .v <- as.character(.d[[2L]])
  .fa <- symengine::get_args(.f)
  .is <- vapply(
    seq_along(.fa),
    function(.i) {
      identical(symengine::get_type(.fa[[.i]]), "Symbol") &&
        identical(as.character(.fa[[.i]]), .v)
    },
    NA
  )
  if (.is[1L]) {
    return(list(lit = "0", fn = .fn))
  }
  .w <- which(.is[2:3])
  .xi <- function(.x) any(startsWith(as.character(symengine::free_symbols(.x)), "_xi_"))
  if (length(.w) != 1L || .xi(.fa[[1L]]) || .xi(.fa[[4L - .w]])) {
    return(NULL)
  }
  list(lit = if (.w == 1L) ", 1, 0)" else ", 0, 1)", fn = .fn, cond = .fa[[1L]])
}

#' Does a symengine condition compare data with an estimated threshold (src/seThreshold.h)?
#'
#' Read off the graph, as the text of a guard can be long.
#' @noRd
.rxSeThreshold <- function(e) {
  if (!identical(symengine::get_type(e), "FunctionSymbol")) {
    return(FALSE)
  }
  .fn <- symengine::get_name(e)
  .a <- symengine::get_args(e)
  if (.fn %in% c("rxAnd", "rxOr", "rxNot")) {
    return(any(vapply(seq_along(.a), function(.i) .rxSeThreshold(.a[[.i]]), NA)))
  }
  .fn %in% c("rxGeq", "rxLeq", "rxLt", "rxGt") && any(vapply(seq_along(.a), function(.i) .rxSeTheta(.a[[.i]]), NA))
}

#' Is a symengine expression one of population parameters alone?
#' @noRd
.rxSeTheta <- function(e) {
  .s <- as.character(symengine::free_symbols(e))
  length(.s) > 0L && all(startsWith(.s, "THETA_"))
}

#' Does the derivative of an estimated threshold stay (`.rxSEstepZero()`) in the `Subs()` node `e` with the value `val`?
#' @noRd
.rxSeKeepStep <- function(e, val) {
  (.rxSeTheta(val) || .rxSeThreshold(val)) && !identical(.rxSEstepZero(as.character(e)), "0")
}

#' Write symengine expressions with their common sub-expressions shared
#'
#' The entries of a derivative table repeat the same factors (the partial derivatives of the right-hand side, the
#' products of tangent states): written out one by one their text grows with the expanded size of every entry.
#' This walks the expression graph once, keyed on symengine's node hash, so each distinct sub-expression is visited
#' once whatever the expanded size, and writes every node that is used more than once as a temporary
#' (`<prefix><k>__~...`, in dependency order).  The text needs no pass of `rxOptExpr()` afterwards.
#' A `linCmtB()` call that only reads the record's state is a temporary too (`.rxSeLinCmtShared()`).
#' @param exprs list of symengine expressions (`Basic`)
#' @param prefix prefix of the temporaries (`rx_expr_`: the names `.rxAdjointGate()` moves with their users)
#' @return list(defs, text): the temporaries' lines and the expressions' text
#' @noRd
.rxSeShare <- function(exprs, prefix = "rx_expr_s") {
  # the same expressions written again (the text only depends on them and on the translator's mode): the earlier text
  .key <- .rxSeShareKey(exprs, prefix)
  .hit <- .rxSeShareMemo[[.key]]
  if (!is.null(.hit) && length(.hit$exprs) == length(exprs)) {
    .same <- TRUE
    for (.i in seq_along(exprs)) {
      if (!isTRUE(.hit$exprs[[.i]] == exprs[[.i]])) {
        .same <- FALSE
        break
      }
    }
    if (.same) {
      return(.hit$res)
    }
  }
  .res <- .rxSeShareWrite(exprs, prefix)
  .rxSeShareMemoPut(.key, exprs, .res)
  .res
}

# memo of .rxSeShare(): key -> list(exprs, res); a few entries, the oldest dropped first
.rxSeShareMemo <- new.env(parent = emptyenv())
.rxSeShareMemoKeys <- new.env(parent = emptyenv())

# (an environment's names are limited to 10000 bytes: the key of a long table is hashed)
.rxSeShareKey <- function(exprs, prefix) {
  digest::digest(paste(
    c(
      prefix,
      isTRUE(getOption("rxode2.symengineC", TRUE)),
      isTRUE(.rxSEstate$stepZeroD),
      isTRUE(.rxSEstate$parHistD),
      # (rxD() / rxFun() / rxRmFun() change how a derivative is written)
      .rxSEstate$dGen,
      # (the C user functions registered: rxFun() / rxRmFun() change what a function call is written as)
      digest::digest(.udfRegPortable()),
      vapply(exprs, function(.e) paste0(symengine::get_type(.e), ":", symengine::get_hash(.e)), "", USE.NAMES = FALSE)
    ),
    collapse = "|"
  ))
}

.rxSeShareMemoPut <- function(key, exprs, res) {
  .old <- .rxSeShareMemoKeys$keys
  .old <- c(setdiff(.old, key), key)
  while (length(.old) > 4L) {
    rm(list = .old[1L], envir = .rxSeShareMemo)
    .old <- .old[-1L]
  }
  .rxSeShareMemoKeys$keys <- .old
  assign(key, list(exprs = exprs, res = res), envir = .rxSeShareMemo)
}

# Is the `Log`/`Sin`/`Cos`/`Tan` node e one that rxFromSE() writes as log1p()/log1pexp()/sinpi()/cospi()/tanpi()?  It
# is written whole, so its text keeps that form.
.rxSeWhole <- function(e, ty) {
  if (!(ty %in% c("Log", "Sin", "Cos", "Tan"))) {
    return(FALSE)
  }
  .a <- symengine::get_args(e)[[1L]]
  .at <- symengine::get_type(.a)
  if (ty == "Log") {
    if (.at != "Add") {
      return(FALSE)
    }
    return(any(vapply(
      symengine::get_args(.a),
      function(.x) {
        # (1 as an integer, or as the double a model writes: log(1.0 + exp(x)))
        symengine::get_type(.x) %in% c("Integer", "RealDouble") && isTRUE(as.numeric(as.character(.x)) == 1)
      },
      NA
    )))
  }
  .at == "Mul" &&
    any(vapply(
      symengine::get_args(.a),
      function(.x) {
        identical(symengine::get_type(.x), "Constant") && identical(as.character(.x), "pi")
      },
      NA
    ))
}

.rxSeShareWrite <- function(exprs, prefix) {
  .nd <- new.env(hash = TRUE, parent = emptyenv()) # node id -> list(e, type, kids, ...)
  .cn <- new.env(hash = TRUE, parent = emptyenv()) # node id -> how often the node is used
  .bk <- new.env(hash = TRUE, parent = emptyenv()) # hash -> node ids (symengine's hash is not unique: equality decides)
  .impRe <- .rxOptCallRe(c(.rxOptImpureBuiltin, .rxImpureFunNames()))
  .raw <- new.env(hash = TRUE, parent = emptyenv()) # node id -> its text before it became a temporary
  .open <- c("Add", "Mul", "Pow", "Log", "Abs", "Sin", "Cos", "Tan", "Sinh", "Cosh", "Tanh", "ATan", "Erf", "Erfc")
  # pass 1: the graph and how often each node is used
  .visit <- function(.e) {
    .ty <- symengine::get_type(.e)
    .h <- paste0(.ty, ":", symengine::get_hash(.e))
    .ids <- .bk[[.h]]
    for (.k in .ids) {
      .n <- .nd[[.k]]
      if (isTRUE(.n$e == .e)) {
        .cn[[.k]] <- .cn[[.k]] + 1L
        return(.k)
      }
    }
    .k <- paste0(.h, "#", length(.ids) + 1L)
    .bk[[.h]] <- c(.ids, .k)
    .kids <- character(0)
    .lit <- NULL
    .fn <- NULL
    # only arithmetic and elementary functions (and ifelse() and the comparisons) are opened; anything else (a model
    # function, its derivative) is written whole, as rxFromSE() writes it
    if (.ty %in% .open && !.rxSeWhole(.e, .ty)) {
      .a <- symengine::get_args(.e)
      .kids <- vapply(.a, .visit, "", USE.NAMES = FALSE)
    } else if (.ty == "FunctionSymbol" && (.fn <- symengine::get_name(.e)) %in% c("ifelse", .rxSEstepFun)) {
      .a <- symengine::get_args(.e)
      .kids <- vapply(.a, .visit, "", USE.NAMES = FALSE)
    } else if (.ty == "Subs" && !is.null(.sd <- .rxSeSubsStep(.e))) {
      # a derivative of a step function: 0, or ifelse(cond, 1, 0) (see .rxSubsTupleExpand()); the substituted value
      # (the whole branch) is never read
      .lit <- .sd$lit
      .fn <- .sd$fn
      if (!is.null(.sd$cond)) .kids <- .visit(.sd$cond)
    }
    .nd[[.k]] <- list(e = .e, type = .ty, kids = .kids, lit = .lit, fn = .fn)
    .cn[[.k]] <- 1L
    .k
  }
  .top <- vapply(exprs, .visit, "")
  # pass 2: text; a node used more than once becomes a temporary, defined after what it reads
  .defs <- character(0)
  .txt <- new.env(hash = TRUE, parent = emptyenv())
  .parRe <- "^[A-Za-z_.][A-Za-z0-9_.]*$|^[0-9.]+$"
  .parMemo <- new.env(hash = TRUE, parent = emptyenv()) # text -> its parenthesized form
  .par <- function(.t) {
    # (an environment's names are limited to 10000 bytes: a longer text is not kept)
    .keep <- nchar(.t, "bytes") < 10000L
    .p <- if (.keep) .parMemo[[.t]]
    if (is.null(.p)) {
      .p <- if (grepl(.parRe, .t)) .t else paste0("(", .t, ")")
      if (.keep) .parMemo[[.t]] <- .p
    }
    .p
  }
  # a product: 0 when a factor is 0; a factor ifelse(C, a, 0) takes the other factors into its branch, so a
  # non-finite factor is not read when C is false (as rxFromSE())
  .mul <- function(.n, .kt) {
    if ("0" %in% .kt) {
      return("0")
    }
    .ie <- which(vapply(.n$kids, function(.c) identical(.nd[[.c]]$fn, "ifelse"), NA))
    .t <- if (length(.ie) && length(.kt) > 1L) {
      .rxIfelseGuard(.raw[[.n$kids[.ie[1L]]]], paste(vapply(.kt[-.ie[1L]], .par, ""), collapse = "*"), "l")
    }
    if (is.null(.t)) paste(vapply(.kt, .par, ""), collapse = "*") else .t
  }
  # does node .k (text .t) become a temporary: used more than once, not a name or number, not an ifelse() (.mul()
  # reads its text), no call whose evaluations can differ (as rxOptExpr())
  .temp <- function(.k, .n, .t) {
    .cn[[.k]] > 1L && !grepl(.parRe, .t) && !identical(.n$fn, "ifelse") && !grepl(.impRe, .t, perl = TRUE)
  }
  # the linCmtB() state reads are written in their temporaries, the nodes that hold them are filled in here
  .whole <- .rxSeWholeNodes(.nd, .cn)
  if (length(.whole$calls) > 0L) {
    .nm <- sprintf("%s%d__", prefix, seq_along(.whole$calls))
    .defs <- paste0(.nm, "~", .whole$calls)
    for (.i in seq_along(.nm)) {
      .whole$txt[] <- gsub(.whole$calls[.i], .nm[.i], .whole$txt, fixed = TRUE)
    }
  }
  list2env(as.list(.whole$txt), envir = .txt)
  .write <- function(.k) {
    .t <- .txt[[.k]]
    if (!is.null(.t)) {
      return(.t)
    }
    .n <- .nd[[.k]]
    if (!is.null(.n$lit)) {
      .t <- if (length(.n$kids)) paste0("ifelse(", .write(.n$kids), .n$lit) else .n$lit
      .raw[[.k]] <- .t
    } else if (!length(.n$kids)) {
      .e0 <- .n$e # (rxFromSE() takes its argument unevaluated)
      # (a constant on its own is written by its symengine name, which rxode2 would read as a parameter)
      .t <- if (.n$type %in% c("Constant", "Symbol") && identical(as.character(.e0), "pi")) {
        "M_PI"
      } else if (.n$type %in% c("Symbol", "Integer", "RealDouble")) {
        # (what rxFromSE() makes of a symbol or a number, without its search of the call stack for the argument)
        .rxFromSEtxt(as.character(.e0))
      } else {
        rxode2::rxFromSE(.e0)
      }
    } else {
      .kt <- vapply(.n$kids, .write, "", USE.NAMES = FALSE)
      .t <- NULL
      if (.n$type == "FunctionSymbol") {
        .op <- c(
          rxEq = "==",
          rxNeq = "!=",
          rxGeq = ">=",
          rxLeq = "<=",
          rxLt = "<",
          rxGt = ">",
          rxAnd = "&&",
          rxOr = "||"
        )
        .t <- if (.n$fn %in% names(.op) && length(.kt) == 2L) {
          paste0("(", .kt[1L], .op[[.n$fn]], .kt[2L], ")")
        } else if (.n$fn == "rxNot" && length(.kt) == 1L) {
          paste0("(!(", .kt, "))")
        } else {
          paste0(.n$fn, "(", paste(.kt, collapse = ", "), ")")
        }
      } else if (.n$type == "Add") {
        # (the zero terms a step derivative leaves go: a + 0, 0 * a)
        .kt <- .kt[.kt != "0"]
        .t <- if (length(.kt)) paste(vapply(.kt, .par, ""), collapse = "+") else "0"
      } else if (.n$type == "Mul") {
        .t <- .mul(.n, .kt)
      } else if (.n$type == "Pow") {
        .b <- .nd[[.n$kids[1L]]]
        .x <- .nd[[.n$kids[2L]]]
        if (identical(.kt[[1L]], "M_E")) {
          .t <- paste0("exp(", .kt[2L], ")")
        } else if (.x$type == "Integer") {
          .i <- as.character(.x$e)
          .t <- if (.i == "-1") paste0("1/", .par(.kt[1L])) else paste0("Rx_pow_di(", .kt[1L], ",", .i, ")")
        } else if (.x$type == "Rational" && identical(as.character(.x$e), "1/2")) {
          .t <- paste0("sqrt(", .kt[1L], ")")
        } else if (.x$type == "RealDouble" && !is.na(.v <- as.numeric(.x$e)) && .v >= 0 && round(.v) == .v) {
          # a whole-number exponent that came in as a double (the model environment reads `^2` as 2.0): as rxFromSE()
          .t <- paste0("Rx_pow_di(", .kt[1L], ",", .kt[2L], ")")
        }
      }
      if (is.null(.t)) {
        # any other node: its own text with placeholders in place of its arguments
        .a <- symengine::get_args(.n$e)
        .ph <- sprintf("rxShPh%dq", seq_along(.kt))
        .sh <- .n$e
        for (.i in seq_along(.kt)) {
          .sh <- symengine::subs(.sh, .a[[.i]], symengine::Symbol(.ph[.i]))
        }
        .t <- rxode2::rxFromSE(.sh)
        for (.i in rev(seq_along(.kt))) {
          .t <- gsub(.ph[.i], .par(.kt[.i]), .t, fixed = TRUE)
        }
      }
      .raw[[.k]] <- .t
      if (.temp(.k, .n, .t)) {
        .nm <- sprintf("%s%d__", prefix, length(.defs) + 1L)
        .defs <<- c(.defs, paste0(.nm, "~", .t))
        .t <- .nm
      }
    }
    .txt[[.k]] <- .t
    .t
  }
  .out <- vapply(.top, .write, "")
  list(defs = .defs, text = unname(.out))
}

#' Text of the Jacobian companion of an adjoint expansion
#'
#' States: the base states (derivative 0), then one `rx__jac_<k>__` per structurally
#' nonzero `df_i/dy_j` (column-major) and `df_i/dp`, so one `dydt` call gives the
#' right-hand side's Jacobian at the base states.
#' @param st base states
#' @param fxE,fpE `df_i/dy_j` and `df_i/dp` expressions
#' @param fxSE the entries of `fxE` and `fpE` as symengine expressions (a list matrix), read when `h2` carries its
#'   entries as expressions (`h2$se`): then the text of both is written with their sub-expressions shared
#'   (`.rxSeShare()`)
#' @param h2 second-order block (`.rxAdjointHvpText(tensor = TRUE)`): its expressions follow as
#'   `rx__h2_<k>__`
#' @param dose data frame `row`, `u`, `r`, `expr`: the nonzero entries of the dose / initial-condition blocks
#'   (`row` = `.rxAdjDoseRow` + block, state `u`, parameter \code{r - length(st)}), which join `h2`
#' @return list: `text`, and per entry its 0-based `row` (i), `col` (j, or
#'   `length(st) + p` for a parameter) and `val` (its `rx__jac_` state); `h2`: per second
#'   derivative `row`, `u`, `r` (variables: the states, then `hvp`), `val`, and `nb`, `nh`, `nOut`.
#'   The `rx__h2_` states of the rows every step reads (equations, dose blocks) come first; the others (outputs,
#'   initial values) sit in an `if` block on the buffer value of its first state, so a call computes them on
#'   request only.
#' @noRd
.rxAdjointJacText <- function(st, fxE, fpE, h2 = NULL, dose = NULL, fxSE = NULL) {
  .e <- cbind(fxE, fpE)
  .nz <- which(matrix(!(.e %in% c("0", "0.0", "")), nrow(.e)), arr.ind = TRUE)
  .defs <- character(0)
  if (!is.null(h2$se)) {
    # the second-derivative entries came as expressions: one text for them and the state Jacobian, shared
    .js <- lapply(seq_len(nrow(.nz)), function(.k) {
      fxSE[[.nz[.k, 1], .nz[.k, 2]]]
    })
    .has <- vapply(.js, inherits, NA, "Basic")
    .sh <- .rxSeShare(c(.js[.has], h2$se))
    .et <- .e[.nz]
    .et[.has] <- .sh$text[seq_len(sum(.has))]
    .e[.nz] <- .et
    .ht <- .sh$text[sum(.has) + seq_along(h2$se)]
    # (an entry that is 0 once its step-function derivatives are dropped has no row)
    .kp <- .ht != "0"
    if (!all(.kp)) {
      for (.nm in c("row", "u", "r")) {
        h2[[.nm]] <- h2[[.nm]][.kp]
      }
      .ht <- .ht[.kp]
    }
    h2$expr <- unique(.ht)
    h2$val <- match(.ht, h2$expr) - 1L
    h2$se <- NULL
    .defs <- .sh$defs
  }
  # an expression that occurs several times (the state Jacobian inside every tangent block) is one state
  .uq <- unique(.e[.nz])
  .hx <- c(h2$expr[h2$val + 1L], dose$expr)
  .hr <- as.integer(c(h2$row, dose$row))
  .ung <- .hr < (if (length(h2$nb)) h2$nb else 0L) | (.hr >= .rxAdjDoseRow & .hr < .rxAdjModRow)
  .hu <- unique(c(.hx[.ung], .hx[!.ung]))
  .nu <- length(unique(.hx[.ung]))
  .hl <- sprintf("d/dt(rx__h2_%d__)=%s", seq_along(.hu) - 1L, .hu)
  list(
    text = .rxTimeSlopes(
      c(
        sprintf("d/dt(%s)=0", st),
        .defs,
        sprintf("d/dt(rx__jac_%d__)=%s", seq_along(.uq) - 1L, .uq),
        .hl[seq_len(.nu)],
        if (length(.hu) > .nu) c(sprintf("if (rx__h2_%d__>0.5) {", .nu), .hl[seq_along(.hl) > .nu], "}")
      ),
      h2$covs
    ),
    row = as.integer(.nz[, 1] - 1L),
    col = as.integer(.nz[, 2] - 1L),
    val = as.integer(match(.e[.nz], .uq) - 1L),
    h2 = if (!is.null(h2) || length(.hr)) {
      c(
        list(row = .hr, u = as.integer(c(h2$u, dose$u)), r = as.integer(c(h2$r, dose$r)), val = match(.hx, .hu) - 1L),
        h2[setdiff(names(h2), c("expr", "row", "u", "r", "val", "covs"))]
      )
    }
  )
}

# first row of the dose / initial-condition blocks in a companion's second table (src/adjSeed.h RXADJ_DROW)
.rxAdjDoseRow <- 1048576L
# first row of the dosing modifiers' rows (src/adjSeed.h RXADJ_MROW, RXADJ_MSTEP per kind f, lag, rate, dur): on
# request, like the outputs' rows
.rxAdjModRow <- .rxAdjDoseRow + 16L
.rxAdjModStep <- 262144L

#' Put the on-request rows of a Jacobian companion back in their `if` block
#'
#' Their `rx_expr_` definitions that no other line reads move in with them, except a `linCmtB()` call: the reads of
#' the other lines depend on the value call without naming it.
#' @param lines the companion's lines after [rxOptExpr()] (definitions precede their uses)
#' @param gate the \code{if (...) \{} line
#' @param gst the states of the on-request rows
#' @return the lines; unchanged (every row on every call) when a line does not parse
#' @noRd
.rxAdjointGate <- function(lines, gate, gst) {
  .ddt <- startsWith(lines, "d/dt(")
  .lhs <- ifelse(.ddt, sub("^d/dt\\(([^)]*)\\).*$", "\\1", lines), sub("^([^~=]*)[~=].*$", "\\1", lines))
  .use <- tryCatch(
    lapply(sub("^[^~=]*[~=]", "", lines), function(.r) all.names(str2lang(.r), functions = FALSE, unique = TRUE)),
    error = function(e) NULL
  )
  if (is.null(.use)) {
    return(lines)
  }
  .in <- .ddt & .lhs %in% gst
  .keep <- .ddt | !startsWith(.lhs, "rx_expr_") | grepl("^[^~=]*[~=]linCmtB[(]", lines)
  .need <- new.env(parent = emptyenv())
  for (.i in rev(seq_along(lines))) {
    if (.in[.i]) {
      next
    }
    if (.keep[.i] || exists(.lhs[.i], envir = .need, inherits = FALSE)) {
      for (.n in .use[[.i]]) {
        assign(.n, TRUE, envir = .need)
      }
    } else {
      .in[.i] <- TRUE
    }
  }
  c(lines[!.in], gate, lines[.in], "}")
}

#' Text of the vector-Jacobian-product companion of an adjoint expansion
#'
#' States: the base states (derivative 0), then `rx__vjpL_<j>__` with
#' `d/dt = sum_i df_i/dy_j * rx__vjpL_<i>__` and `rx__vjpQ_<p>__` with
#' `d/dt = sum_i df_i/dp * rx__vjpL_<i>__`, so one `dydt` call is a transposed
#' stage `(J^T v, F_p^T v)`; structurally zero terms are dropped.
#' @param st base states
#' @param fxE,fpE `df_i/dy_j` and `df_i/dp` expressions
#' @return character vector of model lines
#' @noRd
.rxAdjointVjpText <- function(st, fxE, fpE) {
  .sum <- function(.e) {
    .nz <- which(!(.e %in% c("0", "0.0", "")))
    if (length(.nz) == 0L) "0" else paste0("(", .e[.nz], ")*rx__vjpL_", .nz - 1L, "__", collapse = "+")
  }
  c(
    sprintf("d/dt(%s)=0", st),
    vapply(
      seq_along(st),
      function(j) sprintf("d/dt(rx__vjpL_%d__)=%s", j - 1L, .sum(fxE[, j])),
      character(1)
    ),
    vapply(
      seq_len(ncol(fpE)),
      function(p) sprintf("d/dt(rx__vjpQ_%d__)=%s", p - 1L, .sum(fpE[, p])),
      character(1)
    )
  )
}

#' Does a base state's dosing modifier or initial value depend on each hvp parameter?
#' @noRd
.rxAdjointHvpDep <- function(model, st, iniEnv, hasIni, hvp, kinds = c("f", "lag", "rate", "dur")) {
  .ex <- c(
    mget(paste0("rx_", kinds, "_", rep(st, each = length(kinds)), "_"), model, ifnotfound = list(NULL)),
    mget(st[hasIni], iniEnv, ifnotfound = list(NULL))
  )
  .ex <- .ex[vapply(.ex, inherits, NA, "Basic")]
  # (tad(depot) reads the time of a dose, not the state)
  .ex <- lapply(.ex, function(.e) .rxTimeHold(.e, .rxTimeHist, "rx_tpH")$e)
  vapply(
    hvp,
    function(.p) {
      .ps <- symengine::Symbol(.rxSEres(.p))
      any(vapply(
        .ex,
        function(.e) {
          .d <- symengine::D(.e, .ps)
          !identical(rxode2::rxFromSE(.d), "0")
        },
        logical(1)
      ))
    },
    logical(1)
  )
}

# .rxSEparse() of the rxode2 text of an expression.  rxToSE() leaves lgamma() as it is, which the string parser takes
# for an unknown function (its derivative would be written as a finite difference by rxFromSE()): loggamma() is the
# symengine one
# `model`: a pruned model environment; the temporaries of a shared text (`.rxSeSharedRe`) its lines define are
# replaced by their expressions (the text of an output may read them)
.rxSeSharedRe <- "^rx_(lapsh_|adjsh_)[0-9]+__$"
.rxSEfromRx <- function(x, model = NULL) {
  .e <- .rxSEparse(gsub("(?<![[:alnum:]_.])lgamma\\(", "loggamma(", rxode2::rxToSE(x), perl = TRUE))
  if (is.null(model)) {
    return(.e)
  }
  .fs <- vapply(symengine::free_symbols(.e), as.character, "")
  .fs <- grep(.rxSeSharedRe, .fs, value = TRUE)
  .v <- lapply(.fs, function(.n) get0(.n, envir = model, inherits = FALSE))
  # (a temporary the model environment folded to a number is bound as one)
  .v <- lapply(.v, function(.x) if (is.numeric(.x) && length(.x) == 1L) symengine::S(.x) else .x)
  .ok <- vapply(.v, inherits, NA, what = "Basic")
  if (!any(.ok)) {
    return(.e)
  }
  .pairs <- do.call(c, lapply(which(.ok), function(.i) list(symengine::S(.fs[.i]), .v[[.i]])))
  do.call(symengine::subs, c(list(.e), .pairs))
}

#' Second-order block of the VJP companion
#'
#' Inputs `rx__hvpWy_<j>__`, `rx__hvpWp_<k>__` (derivative 0), then
#' `rx__hvpOy_<j>__` / `rx__hvpOp_<k>__` = the `(y, hvp)` Hessian of
#' `sum_i rx__vjpL_<i>__ f_i` times `(Wy, Wp)`, `rx__jvpO_<j>__` = `F_y Wy +
#' F_hvp Wp`, the constant flags `rx__hvpDep_<k>__`, and for each output `G_k`:
#' `rx__ojvO_<k>__`, `rx__ohvO_<k>_<j>__` (k-major), `rx__ohvP_<k>_<m>__`
#' (k-major).  Structural zeros are dropped.
#' @param model pruned model environment (holds `rx__d_dt_<state>__`)
#' @param st base states
#' @param hvp parameter names
#' @param dep logical per `hvp`: a dosing modifier or initial value depends on it
#' @param outputs output expressions
#' @param hess append `rx__hessO_<a>_<b>__`, the upper triangle of the `(y, hvp)`
#'   Hessian of `sum_i rx__vjpL_<i>__ f_i`; an integer keeps only the leading `hess`
#'   states (rows and columns)
#' @return character vector of model lines
#' @noRd
.rxAdjointHvpText <- function(
  model,
  st,
  hvp,
  dep = logical(length(hvp)),
  outputs = character(0),
  hess = FALSE,
  hessOnly = FALSE,
  tensor = FALSE,
  ini = list(),
  outputs1 = character(0),
  calcSens = character(0),
  mods = list(),
  contract = NULL
) {
  .ns <- length(st)
  .nh <- length(hvp)
  .vars <- c(st, hvp)
  .sym <- lapply(.rxSEres(.vars), symengine::Symbol)
  .symNm <- vapply(.sym, as.character, "")
  .w <- c(sprintf("rx__hvpWy_%d__", seq_len(.ns) - 1L), sprintf("rx__hvpWp_%d__", seq_len(.nh) - 1L))
  .isZero <- function(.x) .x %in% c("0", "0.0", "")
  .sumT <- function(.t) if (length(.t)) paste(.t, collapse = "+") else "0"
  .nv <- length(.vars)
  .hb <- if (isTRUE(hess)) {
    .ns
  } else if (is.numeric(hess)) {
    as.integer(hess)
  } else {
    0L
  }
  .hs <- vector("list", if (.hb > 0L) .nv * .nv else 0L) # scalar Hessian terms, [u, r] at (u - 1) * nv + r
  .ten <- list() # tensor mode: the nonzero second derivatives, c(row, u, r) (0-based, u <= r) and expression
  # tensor mode keeps the expressions and shares their sub-expressions when the text is written
  .share <- isTRUE(tensor) && isTRUE(getOption("rxode2.adjointShare", TRUE))
  # the text of a table entry: written with the table's sub-expressions shared (.rxSeShare()) when sharing, so not here
  .tenText <- function(.x) {
    if (.share) NA_character_ else rxode2::rxFromSE(.x)
  }
  # first derivatives along (Wy, Wp) and Hessian rows of a scalar e; wt multiplies each term
  .second <- function(.e, .wt, .rec = FALSE, .row = NA_integer_, .us = seq_along(.vars), .third = integer(0)) {
    .jv <- character(0)
    .hr <- vector("list", length(.vars))
    # only a variable the expression reads has a nonzero first derivative
    for (u in intersect(.us, which(.symNm %in% as.character(symengine::free_symbols(.e))))) {
      .d1 <- symengine::D(.e, .sym[[u]])
      if (.rxSEisZero(.d1)) {
        next
      }
      if (is.na(.row)) {
        # (the tensor rows read no first-derivative text)
        .d1s <- rxode2::rxFromSE(.d1)
        if (.isZero(.d1s)) {
          next
        }
        .jv <- c(.jv, sprintf("(%s)*%s", .d1s, .w[u]))
      }
      # only a variable the first derivative reads has a nonzero second one
      for (r in intersect(
        if (is.na(.row)) seq_along(.vars) else .us[.us >= u],
        which(.symNm %in% as.character(symengine::free_symbols(.d1)))
      )) {
        .d2 <- symengine::D(.d1, .sym[[r]])
        if (.rxSEisZero(.d2)) {
          next
        }
        # ... and the third ones along the states `.third` (positions in `st`, the first is 0): the rows of
        # src/adjContract.h lsAdjCon::th
        for (.s in .third) {
          .d3 <- symengine::D(.d2, .sym[[.s]])
          if (!.rxSEisZero(.d3)) {
            .ten[[length(.ten) + 1L]] <<- list(
              c(.rxAdjModRow + 16L * .rxAdjModStep + .row * 512L + .s - 1L, u - 1L, r - 1L),
              .tenText(.d3),
              .d3
            )
          }
        }
        if (!is.na(.row) && .share) {
          # the expression itself: its text is written once for the whole table (.rxSeShare())
          .ten[[length(.ten) + 1L]] <<- list(c(.row, u - 1L, r - 1L), NA_character_, .d2)
          next
        }
        .d2 <- rxode2::rxFromSE(.d2) # rxFromSE() takes its argument unevaluated
        if (.isZero(.d2)) {
          next
        }
        if (!is.na(.row)) {
          .ten[[length(.ten) + 1L]] <<- list(c(.row, u - 1L, r - 1L), .d2)
          next
        }
        .hr[[r]] <- c(.hr[[r]], sprintf("(%s)*%s%s", .d2, .w[u], .wt))
        if (.rec && u <= r) .hs[[(u - 1L) * .nv + r]] <<- c(.hs[[(u - 1L) * .nv + r]], sprintf("(%s)%s", .d2, .wt))
      }
    }
    list(jv = .jv, hr = .hr)
  }
  if (isTRUE(tensor)) {
    # rows: the leading hb equations, then the outputs, then the initial values (parameters only)
    .hv <- .ns + seq_len(.nh)
    .isSum <- st %in% contract$sum
    .us <- setdiff(seq_along(.vars), which(.isSum | st %in% contract$skip))
    # a contracted state's row: over the model states and `hvp`, and its first derivatives over `hvp` (r = nv)
    .first <- function(.e, .row) {
      for (u in .hv) {
        .d1 <- symengine::D(.e, .sym[[u]])
        .t1 <- if (.rxSEisZero(.d1)) "0" else rxode2::rxFromSE(.d1)
        if (!.isZero(.t1)) {
          .ten[[length(.ten) + 1L]] <<- list(c(.row, u - 1L, .nv), .t1, .d1)
        }
      }
    }
    for (i in setdiff(seq_len(.hb), which(st %in% contract$skip))) {
      .f <- .rxAdjointGet(model, "rx__d_dt_", st[i], "__")
      if (!inherits(.f, "Basic")) {
        next
      }
      .over <- match(contract$over, st)
      # (only a record with a dosing modifier reads the third derivatives of an equation of x)
      .third <- if (length(mods) && st[i] %in% contract$over) .over else integer(0)
      if (length(.third) && max(.third) > 512L) {
        stop("a contracted second-order set has no row numbers for more than 512 states", call. = FALSE)
      }
      .second(.f, "", .row = i - 1L, .us = if (.isSum[i]) c(.over, .hv) else .us, .third = .third)
      if (.isSum[i]) .first(.f, i - 1L)
    }
    .g <- lapply(outputs, function(.x) .rxSEfromRx(.x, model))
    for (k in seq_along(.g)) {
      .second(.g[[k]], "", .row = .hb + k - 1L, .us = .us)
    }
    for (i in seq_len(.hb)) {
      if (inherits(ini[[st[i]]], "Basic")) {
        .second(ini[[st[i]]], "", .row = .hb + length(outputs) + i - 1L, .us = .hv)
        if (.isSum[i]) .first(ini[[st[i]]], .hb + length(outputs) + i - 1L)
      }
    }
    # dosing modifiers (`mods`: per kind f, lag, rate, dur a list by state): rows .rxAdjModRow + kind .rxAdjModStep
    # + (state) (nh + 3) + m hold the second derivatives over `hvp` of the modifier M (m = 0) and of dM / d hvp[m]
    # (m = 1 .. nh), its gradient (m = nh + 1, entries (u, u)) and its value (m = nh + 2, one entry)
    # The time derivatives of f() (.rxAdjTimeMods()) have what a third-order composite along the lag reads: `.ord`
    # derivatives; that of an equation (kind 9) its gradient over the states too
    for (kd in seq_along(mods)) {
      .ord <- c(3L, 3L, 3L, 3L, 2L, 1L, 0L, 0L, 0L, 1L, 0L, 0L)[kd]
      for (i in seq_len(.hb)) {
        .M <- mods[[kd]][[st[i]]]
        if (!inherits(.M, "Basic")) {
          next
        }
        .r0 <- .rxAdjModRow + (kd - 1L) * .rxAdjModStep + (i - 1L) * (.nh + 3L)
        .ten[[length(.ten) + 1L]] <- list(c(.r0 + .nh + 2L, .ns, .ns), .tenText(.M), .M)
        for (m in if (.ord > 0L) (if (kd == 10L) 1L - .ns else 0L):.nh) {
          .G <- if (m == 0L && kd < 10L) .M else symengine::D(.M, .sym[[.ns + m]])
          if (.rxSEisZero(.G)) {
            next
          }
          if (.ord > 2L || (.ord == 2L && m == 0L)) {
            .second(.G, "", .row = .r0 + m, .us = .ns + seq_len(.nh))
          }
          if (m > 0L || kd == 10L) {
            .g1 <- .tenText(.G)
            if (!.isZero(.g1)) {
              .ten[[length(.ten) + 1L]] <- list(c(.r0 + .nh + 1L, .ns + m - 1L, .ns + m - 1L), .g1, .G)
            }
          }
          # the fourth derivatives, for a contracted state: rows of the kinds 12 .. 15,
          # (state) nh^2 + (m - 1) nh + m2 - 1
          if (m > 0L && kd < 5L && st[i] %in% contract$over) {
            for (m2 in m:.nh) {
              .G2 <- symengine::D(.G, .sym[[.ns + m2]])
              if (!.rxSEisZero(.G2)) {
                .o4 <- (i - 1L) * .nh^2L + (m - 1L) * .nh + m2 - 1L
                # (a larger one would be read as a row of the next kind)
                if (.o4 >= .rxAdjModStep) {
                  stop(
                    "a contracted second-order set: the fourth derivatives of the dosing modifier of '",
                    st[i],
                    "' have no row numbers with ",
                    .nh,
                    " directions",
                    call. = FALSE
                  )
                }
                .r4 <- .rxAdjModRow + (kd + 11L) * .rxAdjModStep + .o4
                .second(.G2, "", .row = .r4, .us = .ns + m2:.nh)
              }
            }
          }
        }
      }
    }
    # the gradients of the outputs (then of `outputs1`) over the states and the quadrature parameters `calcSens`:
    # rows 2 hb + nOut + output, variable = state or ns + its `calcSens` index (the engine forms covers from seeds)
    .g1 <- c(.g, lapply(outputs1, function(.x) .rxSEfromRx(.x, model)))
    .v1 <- c(st, calcSens)
    .s1 <- lapply(.rxSEres(.v1), symengine::Symbol)
    for (k in seq_along(.g1)) {
      for (u in seq_along(.v1)) {
        .d1se <- symengine::D(.g1[[k]], .s1[[u]])
        if (.rxSEisZero(.d1se)) {
          next
        }
        .d1 <- .tenText(.d1se)
        if (!.isZero(.d1)) {
          .ten[[length(.ten) + 1L]] <- list(c(2L * .hb + length(outputs) + k - 1L, u - 1L, u - 1L), .d1, .d1se)
        }
      }
    }
    .ix <- vapply(.ten, function(.x) as.integer(.x[[1]]), integer(3))
    .ex <- vapply(.ten, function(.x) .x[[2]], character(1))
    .o <- order(.ix[1, ])
    .ix <- .ix[, .o, drop = FALSE]
    .ex <- .ex[.o]
    .uq <- unique(.ex)
    if (.share) {
      # (.rxAdjointJacText() writes the text of these with the Jacobian's, their sub-expressions shared)
      return(list(
        se = lapply(.ten[.o], function(.x) .x[[3]]),
        row = if (length(.ten)) .ix[1, ] else integer(0),
        u = if (length(.ten)) .ix[2, ] else integer(0),
        r = if (length(.ten)) .ix[3, ] else integer(0),
        nb = .hb,
        nh = .nh,
        nOut = length(outputs),
        nOutAll = length(.g1)
      ))
    }
    return(list(
      expr = .uq,
      row = if (length(.ten)) .ix[1, ] else integer(0),
      u = if (length(.ten)) .ix[2, ] else integer(0),
      r = if (length(.ten)) .ix[3, ] else integer(0),
      val = match(.ex, .uq) - 1L,
      nb = .hb,
      nh = .nh,
      nOut = length(outputs),
      nOutAll = length(.g1)
    ))
  }
  .terms <- vector("list", length(.vars))
  .jvp <- rep("0", .ns)
  for (i in seq_len(if (hessOnly) .hb else .ns)) {
    .f <- .rxAdjointGet(model, "rx__d_dt_", st[i], "__")
    if (!inherits(.f, "Basic")) {
      next
    }
    # the full companion's Hessian keeps every equation's terms; hessOnly stops at .hb
    .s <- .second(.f, sprintf("*rx__vjpL_%d__", i - 1L), .hb > 0L)
    .jvp[i] <- .sumT(.s$jv)
    .terms <- Map(c, .terms, .s$hr)
  }
  .rhs <- vapply(.terms, .sumT, character(1))
  .out <- if (hessOnly) {
    character(0)
  } else {
    c(
      sprintf("d/dt(%s)=0", .w),
      sprintf("d/dt(rx__hvpOy_%d__)=%s", seq_len(.ns) - 1L, .rhs[seq_len(.ns)]),
      if (.nh) sprintf("d/dt(rx__hvpOp_%d__)=%s", seq_len(.nh) - 1L, .rhs[.ns + seq_len(.nh)]),
      sprintf("d/dt(rx__jvpO_%d__)=%s", seq_len(.ns) - 1L, .jvp),
      if (.nh) sprintf("d/dt(rx__hvpDep_%d__)=%d", seq_len(.nh) - 1L, as.integer(dep))
    )
  }
  .nOut <- if (hessOnly) 0L else length(outputs)
  if (.nOut) {
    # through rxToSE(): rxode2 syntax (Rx_pow_di, ...) is unknown to symengine, whose
    # derivatives of an unknown function rxFromSE() writes as finite differences
    .g <- lapply(outputs, function(.x) .rxSEfromRx(.x, model))
    .so <- lapply(.g, .second, .wt = "")
    .oj <- vapply(.so, function(.s) .sumT(.s$jv), character(1))
    .oy <- unlist(lapply(.so, function(.s) vapply(.s$hr[seq_len(.ns)], .sumT, character(1))))
    .op <- unlist(lapply(.so, function(.s) vapply(.s$hr[.ns + seq_len(.nh)], .sumT, character(1))))
    .k <- seq_len(.nOut) - 1L
    .out <- c(
      .out,
      sprintf("d/dt(rx__ojvO_%d__)=%s", .k, .oj),
      sprintf("d/dt(rx__ohvO_%d_%d__)=%s", rep(.k, each = .ns), rep(seq_len(.ns) - 1L, .nOut), .oy),
      if (.nh) sprintf("d/dt(rx__ohvP_%d_%d__)=%s", rep(.k, each = .nh), rep(seq_len(.nh) - 1L, .nOut), .op)
    )
  }
  if (.hb > 0L) {
    .iv <- c(seq_len(.hb), .ns + seq_len(.nh)) # Hessian variables: leading states, hvp
    .m <- length(.iv)
    .ut <- which(upper.tri(diag(.m), diag = TRUE), arr.ind = TRUE)
    .ut <- .ut[order(.ut[, 1], .ut[, 2]), , drop = FALSE] # row-major upper triangle
    .out <- c(
      .out,
      sprintf(
        "d/dt(rx__hessO_%d_%d__)=%s",
        .ut[, 1] - 1L,
        .ut[, 2] - 1L,
        vapply(
          seq_len(nrow(.ut)),
          function(.k) .sumT(.hs[[(.iv[.ut[.k, 1]] - 1L) * .nv + .iv[.ut[.k, 2]]]]),
          character(1)
        )
      )
    )
  }
  .out
}

## Dosing modifiers with a non-zero parameter derivative in an adjoint
## expansion (the rx__adjdF / rx__adjDlag / rx__adjDrate blocks it emitted),
## named as statements: what a sweep without dosing duals would leave out.
.rxAdjointDoseDuals <- function(object) {
  .l <- strsplit(rxNorm(object), "\n", fixed = TRUE)[[1]]
  # 1-based compartments of each block's non-zero rows
  .nz <- list()
  for (.b in c("dF", "Dlag", "Drate")) {
    .x <- grep(paste0("^rx__adj", .b, "_[0-9]+_[0-9]+__="), .l, value = TRUE)
    .x <- .x[!grepl("=[[:space:]]*0(\\.0*)?[[:space:]]*;?[[:space:]]*$", .x)]
    .nz[[.b]] <- unique(as.integer(sub(paste0("^rx__adj", .b, "_([0-9]+)_.*$"), "\\1", .x)) + 1L)
  }
  .prop <- .rxEventSensProp(rxModelVars(object))
  c(
    if (length(.nz$dF)) "f()",
    if (length(.nz$Dlag)) "alag()",
    if (any(.nz$Drate %in% .prop$rateCmt)) "rate()",
    if (any(.nz$Drate %in% .prop$durCmt)) "dur()"
  )
}

## Whether a parameter is in an alag() of an adjoint expansion: from its rows, or, when the Jacobian companion has them,
## from the marker rx__adjVjp_<np>_<mask>__ (bit 1: the dlag block)
.rxAdjointHasLagDual <- function(object) {
  .lhs <- rxModelVars(object)$lhs
  .mark <- grep("^rx__adjVjp_[0-9]+_[0-9]+__$", .lhs, value = TRUE)
  .mask <- as.integer(sub("^rx__adjVjp_[0-9]+_([0-9]+)__$", "\\1", .mark))
  any(bitwAnd(.mask, 2L) != 0L) || (any(.lhs == "rx__adjFX_0_0__") && "alag()" %in% .rxAdjointDoseDuals(object))
}

#' Compile the vector-Jacobian-product companion of an adjoint model
#'
#' @param object compiled adjoint-expanded model (the solve's model)
#' @param vjpText `vjpText` from [.rxAdjointExpand()]
#' @param optExpression share common subexpressions with [rxOptExpr()]
#' @return compiled companion model, whose parameters match `object`'s order
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
.rxAdjointVjpModel <- function(object, vjpText, optExpression = TRUE) {
  .mvO <- rxModelVars(object)
  .par <- .mvO$params
  vjpText <- unlist(strsplit(vjpText, "\n", fixed = TRUE))
  # the on-request rows of a Jacobian companion (.rxAdjointJacText()): optimized with the rest, then gated again
  .gi <- grep("^if \\(rx__h2_[0-9]+__>0\\.5\\) \\{$", vjpText)
  .gate <- NULL
  if (length(.gi) == 1L && identical(vjpText[length(vjpText)], "}")) {
    .gate <- vjpText[.gi]
    .gst <- sub("^d/dt\\(([^)]*)\\)=.*$", "\\1", vjpText[seq(.gi + 1L, length(vjpText) - 1L)])
    vjpText <- vjpText[-c(.gi, length(vjpText))]
  }
  .body <- paste(vjpText, collapse = "\n")
  # A solve model with sensitivity states reads CMT less their count (codegen's _CMT: an endpoint's compartment
  # is numbered after the states); the companion has none, so it is given the same number
  .so <- sum(startsWith(.mvO$state, "rx__sens_"))
  if (.so > 0L && grepl("\\bCMT\\b", .body)) {
    .bs <- length(.mvO$state) + .mvO$extraCmt - .so
    .body <- paste(
      c(
        sprintf("rx__cmt__~CMT-%d*(CMT>%d)+%d*(-CMT>%d)", .so, .bs, .so, .bs),
        gsub("\\bCMT\\b", "rx__cmt__", unlist(strsplit(.body, "\n", fixed = TRUE)))
      ),
      collapse = "\n"
    )
  }
  # the expanded derivatives share most of their factors; rxOptExpr() computes each once
  # (a companion written by .rxSeShare() already computes each sub-expression once)
  if (isTRUE(optExpression) && !any(startsWith(vjpText, "rx_expr_s"))) {
    .body <- tryCatch(rxOptExpr(.body, "adjoint VJP model"), error = function(e) .body)
  }
  .hz <- .rxAdjointHoist(strsplit(.body, "\n", fixed = TRUE)[[1L]], .par)
  if (!is.null(.gate)) {
    .hz$lines <- .rxAdjointGate(.hz$lines, .gate, .gst)
  }
  .txt <- paste(c(sprintf("param(%s)", paste(.par, collapse = ", ")), .hz$defs, .hz$lines), collapse = "\n")
  # long straight-line code: -O1 compiles faster and runs as fast as the default -O3 (debug info stays: never -g0)
  .op <- options(rxode2.compile.O = getOption("rxode2.compile.O", "1"))
  on.exit(options(.op), add = TRUE)
  # the parser writes the companion's Jacobian and second-derivative slots as plain outputs
  .Call(`_rxode2_rxAdjCompParseSet`, TRUE, PACKAGE = "rxode2")
  .m <- tryCatch(rxode2(.txt), finally = .Call(`_rxode2_rxAdjCompParseSet`, FALSE, PACKAGE = "rxode2"))
  .p2 <- rxModelVars(.m)$params
  if (!identical(.p2[seq_along(.par)], .par)) {
    stop("the VJP companion's parameters do not match the model's", call. = FALSE)
  }
  # a parameter the model does not declare would be read as 0 by the companion
  if (length(.p2) > length(.par)) {
    stop(
      "the companion reads parameter(s) the model does not declare: ",
      paste(.p2[-seq_along(.par)], collapse = ", "),
      call. = FALSE
    )
  }
  rxDynLoad(.m)
  .m
}

## Cached build + solve convenience for the in-engine discrete adjoint ----------

.rxAdjointModelCache <- new.env(parent = emptyenv())

# Key of a cache entry: rxode2's own model key (the parsed md5 every model carries, which also folds in
# the options that change the parse), or rxMd5() of a model text; plus the inputs of the expansion and the
# rxCondition() in force.
# Fixed length (an environment name is limited to 10000 bytes) and, with no condition set, no rxNorm().
.rxAdjointModelKey <- function(object, tag, calcSens) {
  .md5 <- if (is.character(object) && length(object) == 1L) {
    rxode2::rxMd5(object)$digest
  } else {
    rxode2::rxModelVars(object)$md5[["parsed_md5"]]
  }
  # rxCondition() changes the text rxPrune() expands; look it up only when one is set (it parses the model)
  .cnd <- if (length(.rxState$conditionLst) > 0L) digest::digest(rxCondition(object)) else ""
  paste0(.md5, "##", tag, "##", paste(calcSens, collapse = ","), "##", .cnd)
}

# The expanded model is one long straight-line C function (megabytes for a model with several random
# effects); gcc -O3 needs many minutes and GBs on it, -O1 a fraction, and it runs as fast.
.rxAdjointCompile <- function(text, tanJump = TRUE) {
  .op <- options(rxode2.compile.O = getOption("rxode2.compile.O", "1"))
  on.exit(options(.op), add = TRUE)
  # only the .rxAdjointTanJumpMethods reverse the event jumps of tangent states (.rxEventSensTangents())
  if (tanJump) rxode2::rxode2(text) else rxode2::rxode2(text, eventSens = "fd")
}

#' Build (and cache) the compiled adjoint-expansion model for rk4s
#'
#' Runs [.rxAdjointExpand()] and compiles the result, caching by the normalized
#' model text + `calcSens` so an optimizer that resolves the gradient many times
#' compiles once.
#'
#' @inheritParams .rxDiscreteAdjointBuild
#' @return list with `model` (compiled rxode2) and `info` (the
#'   [.rxAdjointExpand()] layout).
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
.rxAdjointModel <- function(object, calcSens, stiff = FALSE) {
  calcSens <- .rxSensVarNames(calcSens, .rxParams(object, TRUE))
  .key <- .rxAdjointModelKey(object, paste0("adj", if (isTRUE(stiff)) "S" else ""), calcSens)
  .hit <- get0(.key, envir = .rxAdjointModelCache, inherits = FALSE)
  if (!is.null(.hit)) {
    return(.hit)
  }
  .ex <- .rxAdjointExpand(object, calcSens, stiff = isTRUE(stiff))
  .ret <- list(model = .rxReadFirstSet(.rxAdjointCompile(.ex$text), object), info = .ex)
  assign(.key, .ret, envir = .rxAdjointModelCache)
  .ret
}

## The methods whose seeded sweep reverses the event jumps of tangent states (src/adjTanJump.h).
.rxAdjointTanJumpMethods <- c("liblsodaadj", "dop853s", "ros4s", "radauiia5s", "rk4s", "dop853s+ros4s")

## Stiff (Rosenbrock / implicit-RK) adjoint methods: those needing the analytic
## Jacobian, so the expansion must be built with stiff=TRUE.  The dop853s+ros4s
## composite counts (its ros4s secondary needs the Jacobian).
.rxAdjointStiffMethods <- c(
  "ros4s",
  "ros6s",
  "ros43s",
  "radauiia5s",
  "gauss6s",
  "geng5s",
  "sdirk43s",
  "iiic6s",
  "backwardEulers"
)

#' The message rxSolve() stops with for an adjoint method it cannot run
#'
#' @param method the method's code, as from [odeMethodToInt()]
#' @param why 1, the model has no ODE state; 2, it has sensitivity states but
#'   not the expansion's Jacobian lhs; 3, a stiff adjoint method on a model
#'   without the expansion, which it cannot solve forward-only
#' @return the message, naming the method
#' @noRd
#' @author Matthew L. Fidler
.rxAdjointRefuseMsg <- function(method, why) {
  .idx <- odeMethodToInt(NULL)
  .name <- names(.idx)[match(method, .idx)]
  if (is.na(.name)) {
    .name <- as.character(method)
  }
  .build <- "; build it with calcSens or rxode2::.rxAdjointExpand()"
  switch(
    why,
    sprintf("method='%s' needs a model with ODE states", .name),
    sprintf(
      paste0(
        "method='%s' needs the adjoint expansion's Jacobian lhs ",
        "(rx__adjFX_*, rx__adjFP_*) for the model's sensitivities%s"
      ),
      .name,
      .build
    ),
    sprintf("method='%s' cannot solve a model without the adjoint expansion%s", .name, .build)
  )
}

#' Dose cases the adjoint engine handles exactly (not exported)
#'
#' nlmixr2est reads this optional function to lift its stop-gap declines: each
#' element is `TRUE` when the engine's gradient for that case matches the
#' forward sensitivities (the case is gated in the tests of this package).
#' @return named logical: `ss2` (an ss = 2 superposition dose), `lagSs` (an ss
#'   dose into a compartment with a modeled `alag()`), `lagAddl` (`addl` doses
#'   into a compartment with a modeled `alag()`: no defect was found, the
#'   engine was right already; TRUE says so), `rateDurSs` (an ss infusion
#'   with a modeled `rate()` / `dur()`), `etaRateDur` (an eta in a modeled
#'   `rate()` / `dur()` of the tangent block), `etaDoseSs` (an eta in
#'   `f()` / `alag()` of a steady-state bolus: the tangent states' copies of
#'   the ss record are dosed in the same ss cycle), `etaLagInf` (an eta in
#'   `alag()` of a fixed infusion: the tangent gets the start and the stop
#'   record as boluses), `etaRateDurSs` (an eta in a modeled `rate()` /
#'   `dur()` of a steady-state infusion: the tangent copies run in the same ss
#'   cycle), `etaFixedRateF` (an eta in `f()` of a fixed-rate infusion: the
#'   tangent gets the bolus `A F_k` at the moving stop; liblsodaadj only),
#'   `etaFRateDur` (an eta in `f()` of a modeled-rate or modeled-duration
#'   infusion, alone or together with an eta in the rate or duration;
#'   liblsodaadj only), `lagSsInfOneStep` (a steady-state infusion into a
#'   compartment with a modeled `alag()`, one-step methods), `ss2LagOneStep`
#'   (an ss = 2 bolus with a modeled `alag()`, and with a modeled `f()`,
#'   one-step methods), `tangentCopiesOneStep` (the tangent copies of a moving
#'   infusion window: net-zero, stop-only and over the source's window, and
#'   the grouped ss infusion on `dop853s`; one-step methods), `tangentCopiesRadau`
#'   (`radauiia5s` transposes those jumps through df/dy at the start of the step, exact on a
#'   nonlinear model), `etaLagInfRetrans`
#'   (an eta in `alag()` of a fixed infusion when the table is translated again by
#'   a model that declares the split: the bolus copies are not doubled),
#'   `etaFRateDurTied` (stops of the tangent copies of one window that close within
#'   rounding are one time), `rateDurSsStiff` (a steady-state infusion with a modeled `rate()` / `dur()` on the stiff
#'   one-step methods `ros4s` and `radauiia5s`, which refused it before), `etaRateDurSs2` (an eta in a modeled
#'   `rate()` / `dur()` of an `ss = 2` infusion: the tangent states were right already, the
#'   seeded sweep refused the record; the added regimen's own steady state is
#'   superposed on the state, so the costate before the dose passes unchanged and
#'   the added part is transposed as the `ss = 1` window; first-order gradients
#'   only, the pair rows stay NA as for any `ss = 2` dose with a direction in a
#'   dosing modifier); `etaRateDurSs` is for `ss = 1`,
#'   `ssInfusionThreads` (the sensitivities of a steady-state infusion with an eta
#'   in its rate or duration do not depend on the number of threads), `cmtOff`
#'   (compartment-off / on and EVID 7 records have first-order and pair rows),
#'   `sweepMultFdep` (the sweep reverses a multiply record on a compartment whose `f()` reads a direction),
#'   `lagSsClassic` (an `ss = 1` / `ss = 2` dose in classic EVID form into a
#'   compartment with a modeled `alag()`: the whole record lands at its lagged
#'   time and has its lag term; `liblsodaadj` and the one-step methods),
#'   `lagSsInf` (a steady-state constant infusion, `amt = 0, rate = R, ss = 1`,
#'   moved by a modeled `alag()` has its lag term; both engines),
#'   `tanJump` (the methods of `.rxAdjointTanJumpMethods`, seeded: tangent states `rx_as_<state>_<eta>` of a model
#'   built with `eventSens = "jump"` are moved by the event sensitivities and need no
#'   dosed copies), `tanJumpSs` (also at steady state, where copies are not
#'   served: `etaDoseSs`, `etaRateDurSs`, `etaRateDurSs2`), `tanJumpRateDur` (also with `rate()` and
#'   `dur()` on one compartment), `tanJumpMovingRate` (also a lagged replace or
#'   multiply during an infusion whose rate a parameter moves, and an eta whose
#'   derivatives are zero at the current parameters),
#'   `sweepLagPairs` (the pair rows of a moving lag time, duration or bioavailability need
#'   only a direction the solve carries: a tangent a pruned layout drops is zero),
#'   `sweepJumpRule` (the pair rows follow the dosing records by the rule of the first order: every kind of record,
#'   also lagged and at steady state),
#'   `sweepLagSs` (the `liblsodaadj` pair rows of the second-order sweep take the
#'   lag into the steady-state period: exact for an `ss = 1` / `ss = 3` bolus or fixed
#'   infusion when no dosing modifier reads a direction; not an infusion longer than `ii`)
#' @noRd
.rxAdjointDoseFixes <- function() {
  c(
    ss2 = TRUE,
    sweepMultFdep = TRUE,
    lagSs = TRUE,
    lagAddl = TRUE,
    rateDurSs = TRUE,
    etaRateDur = TRUE,
    etaDoseSs = FALSE,
    etaLagInf = TRUE,
    etaRateDurSs = FALSE,
    etaFixedRateF = TRUE,
    etaFRateDur = TRUE,
    lagSsInfOneStep = TRUE,
    ss2LagOneStep = TRUE,
    tangentCopiesOneStep = TRUE,
    tangentCopiesRadau = TRUE,
    etaLagInfRetrans = TRUE,
    etaFRateDurTied = TRUE,
    etaRateDurSs2 = FALSE,
    ssInfusionThreads = TRUE,
    cmtOff = TRUE,
    rateDurSsStiff = TRUE,
    tanJump = TRUE,
    tanJumpRateDur = TRUE,
    tanJumpMovingRate = TRUE,
    tanJumpSs = TRUE,
    lagSsClassic = TRUE,
    lagSsInf = TRUE,
    sweepLagPairs = TRUE,
    sweepJumpRule = TRUE,
    sweepLagSs = TRUE
  )
}

#' Does an adjoint (`s`) solve method require the stiff analytic Jacobian?
#'
#' @param method adjoint method name(s) -- a single name, a composite vector
#'   `c("dop853s","ros4s")`, or a `"dop853s+ros4s"` string.
#' @return `TRUE` if any component is a stiff adjoint method.
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
.rxAdjointMethodStiff <- function(method) {
  if (is.null(method)) {
    return(FALSE)
  }
  .m <- unlist(strsplit(as.character(method), "+", fixed = TRUE))
  any(.m %in% .rxAdjointStiffMethods)
}

#' Solve a model with an in-engine discrete-adjoint (`s`) method
#'
#' Applies the (cached) adjoint expansion, solves with the requested adjoint
#' method, and drops the internal `rx__adj*` lhs, returning the full-trajectory
#' `rx__sens_<state>_BY_<param>__` columns.  The stiff analytic Jacobian is
#' emitted into the expansion automatically, inferred from `method`.  For a
#' model with `delay()`, the adjoint is the exact transpose of the steps'
#' history lookups and the steps land on the delay breakpoints;
#' `"liblsodaadj"` does not support `delay()`.  The one-step methods with an
#' error test (`"ros4s"`, `"dop853s"`, ...) always have a sensitivity in it, so
#' the error of the result follows `atol` and `rtol` also where the state sits
#' at an equilibrium while its sensitivity does not (eg a dose with
#' `f() = 0`, a state at its baseline).  `"liblsodaadj"` solves a subject with
#' such a state a second time, with steps that a small displacement of the state
#' controls.  With `delay()` or `linCmt()` the error test sees the states only.
#'
#' @inheritParams .rxDiscreteAdjointBuild
#' @param events an rxode2 event table / data set.
#' @param params optional named parameter vector or data frame (per subject).
#' @param method adjoint solve method (default `"rk4s"`).  May be a composite
#'   (`"dop853s+ros4s"`).
#' @param ... passed to [rxode2::rxSolve()].
#' @return the solved data frame with `rx__sens_<state>_BY_<param>__` columns.
#' @author Matthew L. Fidler
#' @export
#' @family Sensitivities
#' @examples
#' \donttest{
#' pk <- function() {
#'   model({
#'     d/dt(depot) <- -ka * depot
#'     d/dt(central) <- ka * depot - cl / v * central
#'   })
#' }
#' ev <- et(amt = 100, cmt = "depot") |> et(c(1, 2, 4, 8, 12))
#' rxSolveAdjointRk4(rxode2(pk), ev, params = c(ka = 1.2, cl = 3.5, v = 25),
#'                   calcSens = c("ka", "cl"))
#' }
rxSolveAdjointRk4 <- function(object, events, params = NULL, calcSens, method = "rk4s", ...) {
  .b <- .rxAdjointModel(object, calcSens, stiff = .rxAdjointMethodStiff(method))
  .df <- as.data.frame(rxode2::rxSolve(.b$model, events, params = params, method = method, ...))
  .drop <- grep("^(rx__adj|rxCaptureId[0-9]+$)", names(.df), value = TRUE)
  .df[, setdiff(names(.df), .drop), drop = FALSE]
}

#' Seeded discrete adjoint of a model with an `s` method (cached expansion)
#'
#' Expands the model once (cached by model text, `calcSens` and the stiff flag; no output
#' slots, so no `nBase * np` extra states), then runs [.rxAdjointSeeded()] with the
#' requested method: the solver the user chose runs forward at the user's tolerance, and
#' ONE backward sweep over its recorded steps adds every seed set's covector as it passes
#' each observation.  With `"liblsodaadj"` the recorded steps are reversed as they were taken (no other solver
#' is substituted); an unsupported event, or a subject that fails the reversal check, is declined (`ok = 0`).
#'
#' @inheritParams rxSolveAdjointRk4
#' @param sets list of cover sets, each a list (one matrix per subject) of `nObs x nBase`
#'   covectors over the model's states at the subject's observation records (`evid = 0`)
#' @param check passed to [.rxAdjointSeeded()]: `NULL` (default) verifies nothing, so a `"liblsodaadj"` subject whose
#'   reversal needs the check is returned as not verified (`ok = 0`, `NA`, one warning); `FALSE` returns the
#'   unverified values
#' @param ... passed to [rxSolve()] (`atol`, `rtol`, `cores`, ...)
#' @return list with `grad` (per set, subjects x `calcSens` matrix of
#'   sum_o cover_o . dY(t_o)/dp), `ok` (per subject; 0 declined) and `nObs`
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
rxSolveAdjointSeeded <- function(object, events, params, calcSens, sets, method = "liblsodaadj", check = NULL, ...) {
  calcSens <- .rxSensVarNames(calcSens, .rxParams(object, TRUE))
  .stiff <- .rxAdjointMethodStiff(method)
  .jump <- isTRUE(method %in% .rxAdjointTanJumpMethods)
  .key <- .rxAdjointModelKey(
    object,
    paste0("adjSeed", if (.stiff) "S" else "", if (.jump) "J" else ""),
    calcSens
  )
  .hit <- get0(.key, envir = .rxAdjointModelCache, inherits = FALSE)
  if (is.null(.hit)) {
    .ex <- .rxAdjointExpand(object, calcSens, stiff = .stiff, slots = FALSE)
    # (tangent states jump at the doses only where the engine transposes that)
    .m <- if (.jump) .rxAdjointCompile(.ex$text) else .rxAdjointCompile(.ex$text, tanJump = FALSE)
    .hit <- list(model = .rxReadFirstSet(.m, object), np = .ex$np)
    assign(.key, .hit, envir = .rxAdjointModelCache)
  }
  .r <- .rxAdjointSeeded(
    .hit$model,
    params,
    events,
    NULL,
    .hit$np,
    passes = list(sets),
    method = method,
    check = check,
    ...
  )
  .r$grad <- .r$grad[[1]]
  .r
}

#' Plain kernels of adjoint companions, one host library
#'
#' Each text's parameter-only temporaries are hoisted into a pre model whose
#' derivatives are their values; the kernel model takes them as parameters after the
#' model's.  Both are parsed (no model compile) for their device code (`rxg_dydt()`),
#' and all of them are compiled as host C into one library whose units export
#' `kset`/`kcall`; the reverse sweep calls these instead of the companions.
#' @param object the solve's model (its parameters lead)
#' @param specs named list of `list(text, quad = NULL)`: `text`
#'   a companion text (`vjpText` or `pairXText`);
#'   `quad` (1-based) keeps only those quadratures (a set whose other quadratures are not
#'   read)
#' @return named list of kernels (`fns`, `npar`, `nh`, `n`, `quad`, `hz` the structurally zero
#'   packed Hessian entries, 0-based; NULL for one that cannot be device code)
#' @noRd
.rxAdjointKernels <- function(object, specs) {
  .par <- rxModelVars(object)$params
  # the texts' optimization, device code and library are built once per session
  .key <- digest::digest(list(.par, specs))
  .hit <- get0(.key, envir = .rxAdjointKernelCache, inherits = FALSE)
  if (!is.null(.hit) && file.exists(.hit$dll)) {
    return(.rxAdjointKernelsLoad(object, .hit))
  }
  .units <- list()
  .split <- function(.sp) {
    .ln0 <- unlist(strsplit(.sp$text, "\n", fixed = TRUE))
    .ln0 <- .ln0[!grepl("^[[:space:]]*param[(]", .ln0)]
    # structurally zero Hessian entries (packed upper triangle in line order)
    .hl <- .ln0[grepl("^[[:space:]]*d/dt[(]rx__hessO_", .ln0)]
    .hz <- which(grepl("[)][[:space:]]*[=~][[:space:]]*0[[:space:]]*;?[[:space:]]*$", .hl)) - 1L
    if (!is.null(.sp$quad)) {
      # only these quadratures (1-based); the others are 0
      .qp <- suppressWarnings(as.integer(sub("^[[:space:]]*d/dt[(]rx__vjpQ_([0-9]+)__[)].*$", "\\1", .ln0)))
      .ln0 <- ifelse(!is.na(.qp) & !((.qp + 1L) %in% .sp$quad), sprintf("d/dt(rx__vjpQ_%d__)=0", .qp), .ln0)
    }
    .body <- paste(.ln0, collapse = "\n")
    .body <- tryCatch(rxOptExpr(.body, "adjoint kernel"), error = function(e) .body)
    .ln <- strsplit(.body, "\n", fixed = TRUE)[[1]]
    .lhs <- trimws(sub("[~=].*$", "", .ln))
    .rhs <- sub("^[^~=]*[~=]", "", .ln)
    .known <- .par
    .h <- logical(length(.ln))
    for (.i in seq_along(.ln)) {
      if (!startsWith(.lhs[.i], "rx_expr_")) {
        next
      }
      .v <- tryCatch(all.vars(str2lang(.rhs[.i])), error = function(e) NA_character_)
      if (!anyNA(.v) && all(.v %in% .known)) {
        .h[.i] <- TRUE
        .known <- c(.known, .lhs[.i])
      }
    }
    # parameter-only subexpressions the optimizer left inline (e.g. exp(a - (b)) repeated in
    # many terms) go to the pre kernel too: the same expression tree, so the same value
    .ih <- .rxAdjointHoistInline(.rhs, .lhs, .h, .known)
    if (length(.ih$name)) {
      .ln <- c(.ln, sprintf("%s=%s", .ih$name, .ih$text))
      .lhs <- c(.lhs, .ih$name)
      .h <- c(.h, rep(TRUE, length(.ih$name)))
      # (each rewritten line keeps its own assignment operator)
      .ln[.ih$line] <- paste0(
        regmatches(.ln[.ih$line], regexpr("^[^~=]*[~=]", .ln[.ih$line])),
        sub("^[^~=]*[~=]", "", .ih$repl)
      )
      .rhs <- sub("^[^~=]*[~=]", "", .ln)
    }
    .hn <- .lhs[.h]
    # the model parameters the kernel (and its pre kernel) read, 0-based; NULL: all
    .v <- unique(unlist(lapply(.rhs, function(.r) tryCatch(all.vars(str2lang(.r)), error = function(e) NA_character_))))
    .use <- if (anyNA(.v)) NULL else which(.par %in% .v) - 1L
    list(
      ker = c(sprintf("param(%s)", paste(c(.par, .hn), collapse = ", ")), .ln[!.h]),
      pre = if (length(.hn)) {
        c(
          sprintf("param(%s)", paste(.par, collapse = ", ")),
          .ln[.h],
          sprintf("d/dt(rx__hz_%d__)=%s", seq_along(.hn) - 1L, .hn)
        )
      },
      nh = length(.hn),
      hz = .hz,
      use = .use
    )
  }
  .sp <- lapply(specs, .split)
  .dir <- file.path(rxTempDir(), "rxk")
  if (!dir.exists(.dir)) {
    dir.create(.dir, recursive = TRUE)
  }
  # one unit per model text: its device code plus exports under a unit prefix
  .unit <- function(.txt, .k) {
    .txt <- paste(.txt, collapse = "\n")
    .md <- digest::digest(.txt)
    .c <- file.path(.dir, paste0("m_", .md, ".c"))
    .mv <- rxode2parse(.txt, code = .c)
    if (!isTRUE(as.integer(.mv$flags["gpuSafe"]) == 1L) || !file.exists(paste0(.c, "l"))) {
      return(NULL)
    }
    .p <- sprintf("rxk%d_", .k)
    list(
      neq = length(.mv$state),
      st = .mv$state,
      md5 = .md,
      pre = .p,
      src = c(
        .rxGpuDefines(),
        sprintf("#include \"%s\"", normalizePath(paste0(.c, "l"), winslash = "/")),
        "#include <string.h>",
        "static _Thread_local rxg_ctx _rxkc;",
        sprintf("void %skset(const double *par, const int *on, double sh) {", .p),
        "  memset(&_rxkc, 0, sizeof(_rxkc));",
        "  memcpy(_rxkc.p0, par, sizeof(double)*RXG_NPAR); memcpy(_rxkc.p1, par, sizeof(double)*RXG_NPAR);",
        "  memcpy(_rxkc.on, on, sizeof(int)*RXG_NEQ); _rxkc.curShift = sh;",
        "}",
        sprintf("void %skcall(double t, double *y, double *dy) { rxg_dydt(t, y, dy, &_rxkc); }", .p),
        # this thread's context, then calls on it (no thread-local lookup per call)
        sprintf("void *%skctx(void) { return &_rxkc; }", .p),
        sprintf("void %skcallc(void *c, double t, double *y, double *dy) { rxg_dydt(t, y, dy, (rxg_ctx *)c); }", .p)
      )
    )
  }
  .k <- 0L
  .u <- lapply(.sp, function(.s) {
    .ker <- .unit(.s$ker, .k <<- .k + 1L)
    .pre <- if (.s$nh) .unit(.s$pre, .k <<- .k + 1L)
    if (is.null(.ker) || (.s$nh && is.null(.pre))) {
      return(NULL)
    }
    list(ker = .ker, pre = .pre)
  })
  .all <- unlist(lapply(.u, function(.x) list(.x$ker, .x$pre)), recursive = FALSE)
  .all <- .all[!vapply(.all, is.null, logical(1))]
  if (!length(.all)) {
    return(lapply(specs, function(.x) NULL))
  }
  .lmd <- digest::digest(lapply(.all, `[[`, "src"))
  .dll <- file.path(.dir, paste0("rxk_", .lmd, .Platform$dynlib.ext))
  if (!file.exists(.dll)) {
    # built in a directory of its own and renamed into place, so a process sharing
    # rxTempDir() never sees (or loads) a half-written library
    .bdir <- tempfile("rxkb_", .dir)
    dir.create(.bdir)
    .files <- vapply(
      .all,
      function(.x) {
        .f <- file.path(.bdir, paste0(.x$pre, .lmd, ".c"))
        writeLines(.x$src, .f)
        basename(.f)
      },
      character(1)
    )
    writeLines(c(sprintf("PKG_CPPFLAGS=-I\"%s\"", .rxGpuIncludeDir())), file.path(.bdir, "Makevars"))
    # long straight-line code: -O1 compiles faster and runs as fast as -O3
    .op <- options(rxode2.compile.O = getOption("rxode2.compile.O", "1"))
    on.exit(options(.op), add = TRUE)
    .mk <- .rxCompileOMakevars()
    if (!is.null(.mk)) {
      .om <- Sys.getenv("R_MAKEVARS_USER", NA)
      Sys.setenv(R_MAKEVARS_USER = .mk)
      on.exit(if (is.na(.om)) Sys.unsetenv("R_MAKEVARS_USER") else Sys.setenv(R_MAKEVARS_USER = .om), add = TRUE)
    }
    .old <- setwd(.bdir)
    on.exit(setwd(.old), add = TRUE)
    # (after the working directory is restored)
    on.exit(unlink(.bdir, recursive = TRUE), add = TRUE)
    .out <- suppressWarnings(system2(
      file.path(R.home("bin"), "R"),
      c("CMD", "SHLIB", "-o", basename(.dll), .files),
      stdout = TRUE,
      stderr = TRUE
    ))
    .tmp <- file.path(.bdir, basename(.dll))
    # (another process may have put the same library in place first)
    if (file.exists(.tmp) && !file.exists(.dll)) {
      file.rename(.tmp, .dll)
    }
    if (!file.exists(.dll)) stop("compiling the adjoint kernels failed:\n", paste(.out, collapse = "\n"), call. = FALSE)
  }
  .b <- list(
    dll = .dll,
    u = .u,
    sp = lapply(.sp, function(.s) .s[c("nh", "hz", "use")]),
    qd = lapply(specs, function(.x) if (!is.null(.x$quad)) as.integer(.x$quad))
  )
  assign(.key, .b, envir = .rxAdjointKernelCache)
  .rxAdjointKernelsLoad(object, .b)
}
.rxAdjointKernelCache <- new.env(parent = emptyenv())

#' Parameter-only subexpressions left inline in a kernel's lines
#'
#' The maximal subtrees of each not-hoisted line whose symbols are all `known` (parameters
#' and hoisted temporaries) and whose calls are pure arithmetic / math functions, other than a
#' bare symbol, a parenthesis or a sign.  Each distinct one becomes a hoisted temporary
#' `rx_expr_h<k>`; the line keeps the same expression tree with the subtree replaced, so the
#' kernel computes the same values (the subtree's value is computed once, in the pre kernel).
#' @param rhs,lhs,h the kernel lines' right / left sides and which are hoisted already
#' @param known parameters and hoisted temporaries
#' @return list(name, text, line, repl): new temporaries (name = text) and the rewritten lines
#' @noRd
.rxAdjointHoistInline <- function(rhs, lhs, h, known) {
  .pure <- c(
    "+",
    "-",
    "*",
    "/",
    "^",
    "(",
    "exp",
    "log",
    "sqrt",
    "abs",
    "fabs",
    "sin",
    "cos",
    "tan",
    "asin",
    "acos",
    "atan",
    "sinh",
    "cosh",
    "tanh",
    "log1p",
    "expm1",
    "log10",
    "log2",
    "lgamma",
    "gamma",
    "expit",
    "logit",
    "probit",
    "probitInv",
    "R_pow",
    "R_pow_di",
    "Rx_pow",
    "Rx_pow_di",
    "pow",
    "lbeta",
    "beta",
    "erf",
    "pnorm",
    "qnorm",
    "phi",
    "abs0",
    "lfactorial",
    "factorial"
  )
  .name <- character(0)
  .text <- character(0)
  .line <- integer(0)
  .repl <- character(0)
  .dp <- function(e) paste(deparse(e, width.cutoff = 500L, control = "digits17"), collapse = " ")
  # q: e qualifies (all symbols known, at least one symbol, pure calls only, nontrivial)
  .q <- function(e) {
    if (!is.call(e)) {
      return(FALSE)
    }
    .ok <- TRUE
    .nt <- FALSE
    .w <- function(x) {
      if (!.ok) {
        return(invisible())
      }
      if (is.call(x)) {
        .f <- x[[1L]]
        if (!is.name(.f) || !(as.character(.f) %in% .pure)) {
          .ok <<- FALSE
          return(invisible())
        }
        .fn <- as.character(.f)
        if (!(.fn == "(" || (.fn %in% c("-", "+") && length(x) == 2L))) {
          .nt <<- TRUE
        }
        for (.a in as.list(x)[-1L]) {
          .w(.a)
        }
      } else if (is.name(x)) {
        if (!(as.character(x) %in% known)) .ok <<- FALSE
      } else if (!(is.numeric(x) && length(x) == 1L)) {
        .ok <<- FALSE
      }
    }
    .w(e)
    .ok && .nt && length(all.vars(e)) > 0L
  }
  .sub <- function(e) {
    if (!is.call(e)) {
      return(e)
    }
    if (.q(e)) {
      .t <- .dp(e)
      .k <- match(.t, .text)
      if (is.na(.k)) {
        .text <<- c(.text, .t)
        .name <<- c(.name, sprintf("rx_expr_h%d", length(.text)))
        .k <- length(.text)
      }
      return(as.name(.name[.k]))
    }
    for (.i in seq_along(e)[-1L]) {
      if (!is.null(e[[.i]])) e[[.i]] <- .sub(e[[.i]])
    }
    e
  }
  for (.i in which(!h)) {
    .e <- tryCatch(str2lang(rhs[.i]), error = function(e) NULL)
    if (is.null(.e) || !is.call(.e)) {
      next
    }
    .e2 <- .sub(.e)
    if (identical(.e2, .e)) {
      next
    }
    .line <- c(.line, .i)
    .repl <- c(.repl, paste0(lhs[.i], "=", .dp(.e2)))
  }
  list(name = .name, text = .text, line = .line, repl = .repl)
}

#' Load a built kernel library and resolve its kernels (see `.rxAdjointKernels()`)
#' @noRd
.rxAdjointKernelsLoad <- function(object, b) {
  .par <- rxModelVars(object)$params
  .info <- dyn.load(b$dll)
  .sym <- function(.x, .s) getNativeSymbolInfo(paste0(.x$pre, .s), .info)$address
  Map(
    function(.x, .s, .q) {
      if (is.null(.x)) {
        return(NULL)
      }
      .pr <- if (is.null(.x$pre)) .x$ker else .x$pre
      .fns <- list(
        .sym(.x$ker, "kset"),
        .sym(.x$ker, "kcall"),
        .sym(.pr, "kset"),
        .sym(.pr, "kcall"),
        NULL,
        .sym(.x$ker, "kctx"),
        .sym(.x$ker, "kcallc")
      )
      list(
        fns = .fns,
        npar = length(.par),
        nh = .s$nh,
        n = .x$ker$neq,
        quad = .q,
        hz = .s$hz,
        use = .s$use
      )
    },
    b$u,
    b$sp,
    b$qd
  )
}

#' A `trans` that resolves a companion's dydt to its registered plain kernel
#'
#' For a companion whose kernel is registered (`.rxAdjointRegister()`, role `lean` or
#' `pairX`) for every solve that reads it: the companion then needs no compiled model.
#' Unregistered, the dydt gives NaN.
#' @param role "lean" or "pairX"
#' @return character(20) in `rxModelVars()$trans` layout (library, dydt, assignFuns)
#' @noRd
.rxAdjointKernelTrans <- function(role = c("lean", "pairX")) {
  .w <- match.arg(role)
  .t <- character(20)
  .t[1] <- "rxode2"
  .t[4] <- if (.w == "lean") "rxode2AdjKernDydt0" else "rxode2AdjKernDydt1"
  .t[20] <- "rxode2AdjKernNoop"
  .t
}

#' Register the lean adjoint pieces for the solves that follow
#'
#' @param vjpPairX x-only pair companion (`.rxAdjointVjpModel()` of `pairXText`), or NULL
#' @param kernels `list(lean = , pairX = )` from `.rxAdjointKernels()`; NULL
#'   entries are left unset
#' @return a function that unregisters them
#' @noRd
.rxAdjointRegister <- function(vjpPairX = NULL, kernels = NULL) {
  if (!is.null(vjpPairX)) {
    .pxs <- rxModelVars(vjpPairX)$state
    .Call(
      `_rxode2_rxAdjVjpPairXSetModel`,
      rxModelVars(vjpPairX)$trans,
      length(.pxs),
      sum(startsWith(.pxs, "rx__vjpL_"))
    )
  }
  .ws <- integer(0)
  .px <- !is.null(vjpPairX)
  .undo <- function() {
    if (.px) {
      .Call(`_rxode2_rxAdjVjpPairXSetModel`, NULL, 0L, 0L)
    }
    for (.wi in .ws) {
      .Call(`_rxode2_rxAdjVjpKernelSetR`, .wi, NULL, integer(3))
    }
    invisible(NULL)
  }
  .ok <- FALSE
  on.exit(if (!.ok) .undo(), add = TRUE)
  for (.w in seq_along(kernels)) {
    .kk <- kernels[[.w]]
    if (is.null(.kk)) {
      next
    }
    # kernel roles (0-based, adjSeed.h rk4sAdjSt::kern): 0 lean, 1 pairX
    .wi <- match(names(kernels)[.w], c("lean", "pairX")) - 1L
    if (is.na(.wi)) {
      stop("unknown kernel role: ", names(kernels)[.w], call. = FALSE)
    }
    # then the kept quadratures (0-based), -1 all; then the structurally zero H^ entries
    .q <- if (is.null(.kk$quad)) -1L else c(length(.kk$quad), .kk$quad - 1L)
    .hz <- c(length(.kk$hz), .kk$hz)
    # then the model parameters it reads (none listed: all)
    .us <- if (!is.null(.kk$use)) c(length(.kk$use), .kk$use)
    .Call(`_rxode2_rxAdjVjpKernelSetR`, .wi, .kk$fns, as.integer(c(.kk$npar, .kk$nh, .kk$n, .q, .hz, .us)))
    .ws <- c(.ws, .wi)
  }
  .ok <- TRUE
  .undo
}

## the adjoint methods whose engine is a one-step discrete one (every adjoint code but liblsodaadj and the CVODES ones)
.rxAdjointOneStepMethods <- function() {
  .t <- odeMethodToInt(NULL)
  .a <- names(.t)[.t >= 200L]
  .a[!(.a == "liblsodaadj" | startsWith(.a, "cvode"))]
}

#' Seeded scalar adjoint (one reverse sweep per subject)
#'
#' Entry of the seeded adjoint: solves an adjoint-expanded model (built by
#' [.rxAdjointExpand()], usually with `slots = FALSE`) and, instead of
#' per-observation `rx__sens_*` columns, returns per subject
#' `sum_o cover_o . dY(t_o)/dp`, where `cover_o` is the caller's covector over
#' the base states at observation `o` (the gradient of a scalar objective of
#' the base states at the observations).  The covectors reach the engine
#' through the seed callback (`rxode2AdjSeedSet()`, or the K-set driver
#' `rxode2AdjSeedKSet()` when `passes` is given); the engine reverses the
#' subject's forward solve once per cover set and writes the contraction.  A
#' solve with no engine active refuses every subject (`ok` is 0).
#'
#' @param object adjoint-expanded rxode2 model.
#' @param params parameters, as for [rxSolve()].
#' @param events event table, as for [rxSolve()].
#' @param cover one `nObs x nBase` matrix per subject (a list in subject
#'   order), or one matrix for a single subject; the rows are the subject's
#'   observation records (`evid = 0`) in time order.
#' @param np number of sensitivity parameters of the expansion.
#' @param ... passed to [rxSolve()].
#' @param vjp optional companion from [.rxAdjointVjpModel()] of the
#'   expansion's `vjpText`: the explicit Runge-Kutta reverse stages then use
#'   its matrix-free products (needed for an expansion built with
#'   `jac = FALSE`); registered for the solve.
#' @param pairs optional pair quadratures (needs a `vjp` companion from
#'   `.rxAdjointExpand(hvp = )`; an engine that computes pair terms):
#'   `list(tan, par, outSeed, hess, set)`.  Per direction `d`, `tan[d, ]` (an
#'   integer matrix, directions x base states) gives the 0-based base state
#'   that holds the tangent of each base state along `d` (`-1`: zero), and
#'   `par[d]` its 0-based `hvp` parameter (`-1` none).  Returns `pair`
#'   (subjects x pairs `a <= b`, row-major upper triangle), the sum over
#'   reverse stages of `W_a' H W_b`, with `H` the `(y, hvp)` Hessian of the
#'   stage costate times the right-hand side and `W_d` the tangent along `d`;
#'   with `passes`, given `outSeed` (per subject `nObs x nOut`), also
#'   `pairOut`.  With `liblsodaadj`, and the one-step methods when `all` and `allBase` are `TRUE`, the pair
#'   terms of doses, dosing modifiers and steady states are included; the caller
#'   must dose the tangent states as well (a tangent state that should jump and
#'   does not gives wrong pair rows).  Rows that cannot be formed are `NaN`,
#'   with a warning that says why.  `hess = TRUE` takes
#'   the stage pairs from a `.rxAdjointExpand(hess = )` companion's scalar
#'   Hessian (one call per stage).  `contract` (`"liblsodaadj"`, with `all` and `jac$blk`, whose last block is the
#'   state of `.rxAdjointExpand(contract = )`): the rows of a contracted second-order set; per subject (a column) the
#'   q x q matrix that its weights are half the inverse of (without an inverse that set has no row, with a warning).
#'   The sets are then those of `src/adjContract.h`; the ones after the contracted one have no rows (`NA`).
#' @param passes optional K-set route: a list of backward passes over ONE
#'   forward solve, each a list of cover sets (each as `cover`);
#'   `pairs$set = c(pass, set)` (0-based, default `c(0, 0)`) runs the pairs on
#'   that set.  `grad` is then a list (pass) of lists (set) of subjects x `np`
#'   matrices.
#' @param vjpLean with `passes`: a VJP-only companion of the same expansion,
#'   used for the sets without pairs.
#' @param vjpPairX companion from `pairXText` (x-only VJP plus scalar
#'   Hessian over the leading `hess` states): the pair set's stages whose
#'   costate is zero beyond those states use it.
#' @param jac list(model, row, col, val, h2): the Jacobian companion (`jacComp`), the small-block reversal of
#'   `"liblsodaadj"`
#' @param allBase `TRUE`: `object` is a plain model solved by `"liblsodaadj"` or a one-step method with
#'   every state (its sensitivity
#'   states included) a recorded base state and no parameter of its own, the layout a C caller registers for pair
#'   rows whose tangents are the model's own sensitivity states; `np` is then 0 and a cover has one column per state.
#' @param check list(tan, par): the a-posteriori check of the `"liblsodaadj"` reversal.  `tan` is an nEta x nBase
#'   integer matrix whose entry (l, c) is the 0-based state index of the forward tangent dx_c/deta_l in the solved
#'   model (-1: none), `par` the 0-based parameter index of each eta.  A subject that has steps transposed as
#'   executed with h J_cc below -100 is checked: the reversal of a unit seed on each x state must reproduce the
#'   forward tangents summed over the observations.  A subject that disagrees comes back with NA gradients (`ok` 0)
#'   and a warning, so the caller uses the forward sensitivities of the same solver for it; no other solver is
#'   substituted.  With `check = NULL` (the default) a subject that needs the check (steps transposed as executed
#'   with h J_cc below -100) cannot be verified: it comes back with `NA` gradients (`ok` 0, info flag 1) and one
#'   warning that says how many subjects could not be verified.  `check = FALSE` returns those unverified values,
#'   with info flag 2.  Subjects without such steps are never affected.
#' @return list with `grad` (subjects x `np`), `ok` (1 for a subject the
#'   sweep covered, 0 otherwise: a refused cover, a method without the seeded
#'   sweep, or a subject whose records are all at the first time) and `nObs`
#'   (observations the engine passed to the seed callback, `-1` if none);
#'   with `vjp` also `vjpUsed` (subjects reversed through the companion), with
#'   `pairs` also `pair` and, as available, `pairOut`; with `"liblsodaadj"` also `info`, a matrix
#'   with one row per subject: steps, chord steps, steps transposed as executed, corrector passes, the most
#'   negative h J_cc over the executed steps, the check's statistic, its threshold, and 1 when the subject was
#'   flagged or could not be verified, 2 when `check = FALSE` returned its unverified values.
#' @details
#' With `"liblsodaadj"` the solver runs forward as chosen and the backward sweep reverses its own recorded steps; the
#' dop853s substitution of the per-observation interface (a subject whose recorded Adams steps are unstable) does
#' not apply to a seeded solve.  A step is transposed in implicit-function form, except a step on which liblsoda's
#' corrector was converged only in a norm that ignores an unresolved fast mode (past the stability limit of its
#' formula, or Adams-labelled with h J_cc < -5 on a mode the formula keeps): that step is transposed as the
#' corrector passes liblsoda executed.  The environment variable `RX_LSADJ_SELFCHECK` is a debugging switch: it prints
#' the replay of the transposed steps against the recorded solve, and the values `converged` / `executed` force one
#' form on every step (for a per-observation solve this also skips the dop853s fallback).
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
#' @examples
#' \donttest{
#' pk <- function() {
#'   model({
#'     d/dt(depot) <- -ka * depot
#'     d/dt(central) <- ka * depot - cl / v * central
#'   })
#' }
#' x <- .rxAdjointExpand(rxode2(pk), c("ka", "cl", "v"), slots = FALSE)
#' ev <- et(amt = 100, cmt = "depot") |> et(c(1, 2, 4, 8, 12))
#' # gradient of sum(central) at the observations
#' # no engine is active: the subject is refused
#' .rxAdjointSeeded(rxode2(x$text), c(ka = 1.2, cl = 3.5, v = 25), ev,
#'                  cbind(0, rep(1, 5)), x$np, method = "dop853")$ok
#' }
.rxAdjointSeeded <- function(
  object,
  params,
  events,
  cover,
  np,
  ...,
  vjp = NULL,
  pairs = NULL,
  passes = NULL,
  vjpLean = NULL,
  vjpPairX = NULL,
  jac = NULL,
  check = NULL,
  allBase = FALSE
) {
  if (isTRUE(allBase)) {
    .Call(`_rxode2_rxAdjAllBaseSet`, TRUE, PACKAGE = "rxode2")
    on.exit(.Call(`_rxode2_rxAdjAllBaseSet`, FALSE, PACKAGE = "rxode2"), add = TRUE)
  }
  if (isFALSE(check)) {
    .Call(`_rxode2_rxAdjLsCheckSet`, FALSE, NULL, PACKAGE = "rxode2")
    on.exit(.Call(`_rxode2_rxAdjLsCheckSet`, NULL, NULL, PACKAGE = "rxode2"), add = TRUE)
  } else if (!is.null(check)) {
    storage.mode(check$tan) <- "integer"
    .Call(`_rxode2_rxAdjLsCheckSet`, check$tan, as.integer(check$par), PACKAGE = "rxode2")
    on.exit(.Call(`_rxode2_rxAdjLsCheckSet`, NULL, NULL, PACKAGE = "rxode2"), add = TRUE)
  }
  # jac: list(model, row, col), the Jacobian companion of `jacComp`: the small-block reversal of liblsodaadj
  if (!is.null(jac)) {
    # a companion that emits identical Jacobian expressions once has fewer states than entries: `val` maps them
    # (the second-derivative states, jac$h2, follow the Jacobian ones)
    .nH2 <- if (length(jac$h2$val)) max(jac$h2$val) + 1L else 0L
    if (is.null(jac$val) && length(rxModelVars(jac$model)$state) - length(jac$row) - .nH2 <= max(jac$row, 0L)) {
      stop("`jac` needs `val` (`jacComp$val`): its companion shares identical Jacobian expressions", call. = FALSE)
    }
    .Call(
      `_rxode2_rxAdjJacSetModel`,
      rxModelVars(jac$model)$trans,
      length(rxModelVars(jac$model)$state),
      as.integer(jac$row),
      as.integer(jac$col),
      PACKAGE = "rxode2"
    )
    on.exit(.Call(`_rxode2_rxAdjJacSetModel`, NULL, 0L, integer(0), integer(0), PACKAGE = "rxode2"), add = TRUE)
    # its entries' states and second-derivative block (`jacComp$val`, `jacComp$h2`)
    .h <- jac$h2
    .Call(
      `_rxode2_rxAdjJac2SetModel`,
      as.integer(jac$val),
      if (length(.h$row)) as.integer(rbind(.h$row, .h$u, .h$r, .h$val)) else integer(0),
      # 2: the bioavailabilities' rows are in the table (a bolus's term is formed); 3: every dosing modifier's
      as.integer(c(
        if (length(.h$nb)) c(.h$nb, .h$nh, .h$nOut) else c(0L, 0L, 0L),
        if (isTRUE(.h$depMove)) {
          3L
        } else if (isTRUE(.h$depBolus)) {
          2L
        } else {
          any(.h$dep)
        }
      )),
      PACKAGE = "rxode2"
    )
  }
  .one <- function(x) if (is.data.frame(x) || !is.list(x)) list(as.matrix(x)) else lapply(x, as.matrix)
  if (!is.null(passes)) {
    passes <- lapply(passes, function(.ps) lapply(.ps, .one))
    cover <- passes[[1]][[1]]
  } else {
    cover <- .one(cover)
  }
  # the engine only checks each cover's length: a transposed cover would pass
  .st <- rxStateOde(object) # no linCmt() or carry states: they are not swept
  .nBase <- if (isTRUE(allBase)) length(.st) else sum(!startsWith(.st, "rx__sens_"))
  .allCov <- if (is.null(passes)) cover else unlist(unlist(passes, recursive = FALSE), recursive = FALSE)
  if (any(vapply(.allCov, ncol, integer(1)) != .nBase)) {
    stop(sprintf("each cover needs one column per base state (%d)", .nBase), call. = FALSE)
  }
  .ev <- as.data.frame(events)
  .id <- which(tolower(names(.ev)) == "id")
  .nId <- if (length(.id) == 1L) length(unique(.ev[[.id]])) else 1L
  # nSub/nStud replicate the subjects: one cover per solved subject
  .dots <- list(...)
  .rep <- function(.n) if (is.numeric(.dots[[.n]]) && length(.dots[[.n]]) == 1L) .dots[[.n]] else 1
  .nSolve <- max(.nId, .rep("nSub")) * .rep("nStud")
  if (length(cover) < .nSolve) {
    stop("'cover' needs one matrix per subject", call. = FALSE)
  }
  .nObs <- vapply(cover, nrow, integer(1))
  # the engine slices every set with the first set's subject rows
  if (
    !is.null(passes) &&
      any(vapply(
        passes,
        function(.p) {
          any(vapply(.p, function(.s) !identical(vapply(.s, nrow, integer(1)), .nObs), logical(1)))
        },
        logical(1)
      ))
  ) {
    stop(
      "every cover set needs the same subjects and observation rows as the first: the same rows per subject",
      call. = FALSE
    )
  }
  if (!is.null(vjp)) {
    .Call(`_rxode2_rxAdjVjpSetModel`, rxModelVars(vjp)$trans, length(rxModelVars(vjp)$state), PACKAGE = "rxode2")
    on.exit(.Call(`_rxode2_rxAdjVjpSetModel`, NULL, 0L, PACKAGE = "rxode2"), add = TRUE)
  }
  if (!is.null(vjpPairX)) {
    .pxs <- rxModelVars(vjpPairX)$state
    .Call(
      `_rxode2_rxAdjVjpPairXSetModel`,
      rxModelVars(vjpPairX)$trans,
      length(.pxs),
      sum(startsWith(.pxs, "rx__vjpL_")),
      PACKAGE = "rxode2"
    )
    on.exit(.Call(`_rxode2_rxAdjVjpPairXSetModel`, NULL, 0L, 0L, PACKAGE = "rxode2"), add = TRUE)
  }
  if (!is.null(vjpLean)) {
    .Call(
      `_rxode2_rxAdjVjpLeanSetModel`,
      rxModelVars(vjpLean)$trans,
      length(rxModelVars(vjpLean)$state),
      PACKAGE = "rxode2"
    )
    on.exit(.Call(`_rxode2_rxAdjVjpLeanSetModel`, NULL, 0L, PACKAGE = "rxode2"), add = TRUE)
  }
  .seed <- NULL
  if (!is.null(pairs)) {
    # the one-step discrete engines (dop853s, ros4s, radauiia5s, ...) form the pair rows with the second derivatives of
    # the Jacobian companion, over a solve whose tangents are states of the model; abs has none
    .meth <- .dots$method
    if (
      is.character(.meth) &&
        length(.meth) == 1L &&
        .meth %in% .rxAdjointOneStepMethods() &&
        length(pairs$par) > 0L && # (output seeds without directions: the one-step engines form their covers)
        (.meth == "abs" || !(isTRUE(pairs$all) && isTRUE(allBase)))
    ) {
      stop(
        sprintf(
          paste0(
            "method = \"%s\" computes pair quadratures ('pairs') with `all = TRUE` and `allBase = TRUE` only; ",
            "use \"liblsodaadj\""
          ),
          .meth
        ),
        call. = FALSE
      )
    }
    .tan <- if (is.null(pairs$tan)) integer(0) else pairs$tan
    if (!is.matrix(.tan)) {
      .tan <- matrix(.tan, nrow = length(pairs$par))
    }
    storage.mode(.tan) <- "integer"
    .vs <- if (!is.null(vjp)) rxModelVars(vjp)$state else character(0)
    .dim <- as.integer(c(
      .nBase,
      sum(startsWith(.vs, "rx__hvpWp_")),
      sum(startsWith(.vs, "rx__ojvO_")),
      isTRUE(pairs$hess) && any(startsWith(.vs, "rx__hessO_"))
    ))
    # pairs$all (a Jacobian companion with a second-derivative block): a pair row for every set of every pass;
    # pairs$outSeed then holds the output seeds like `passes` (per pass, per set, per subject)
    if (isTRUE(pairs$all)) {
      # pairs$seedCover: the output seeds also give their cover (added to the set's cover)
      # (no second-derivative block: no parameters or outputs, not a length-1 vector recycled over all three)
      .dim[2:4] <- as.integer(c(
        if (length(jac$h2$nh)) jac$h2$nh else 0L,
        if (length(jac$h2$nOutAll)) jac$h2$nOutAll else 0L,
        if (isTRUE(pairs$seedCover)) 2L else 0L
      ))
      .seed <- if (!is.null(pairs$outSeed)) {
        as.double(unlist(lapply(unlist(pairs$outSeed, recursive = FALSE), function(.s) {
          lapply(.one(.s), function(m) as.vector(t(m)))
        })))
      }
    } else if (!is.null(pairs$outSeed)) {
      .os <- .one(pairs$outSeed)
      if (
        length(.os) != length(cover) ||
          any(vapply(.os, nrow, integer(1)) != .nObs) ||
          any(vapply(.os, ncol, integer(1)) != .dim[3])
      ) {
        stop(
          sprintf("'pairs$outSeed' needs one matrix per subject, its cover's rows by %d columns", .dim[3]),
          call. = FALSE
        )
      }
      .seed <- as.double(unlist(lapply(.os, function(m) as.vector(t(m)))))
    }
    .Call(
      `_rxode2_rxAdjPairFixedSet`,
      .tan,
      as.integer(pairs$par),
      .dim,
      length(cover),
      PACKAGE = "rxode2"
    )
    .pairGot <- FALSE
    on.exit(if (!.pairGot) .Call(`_rxode2_rxAdjPairFixedGet`, PACKAGE = "rxode2"), add = TRUE)
  }
  # jac$blk (blocks x companion base states, 0-based, -1 none): the base states that repeat the model states' layout
  # (the eta tangents); the sweep then carries adjoints of the model states alone
  if (!is.null(pairs$contract) && (is.null(jac$blk) || is.null(passes) || !isTRUE(pairs$all))) {
    stop("'pairs$contract' needs 'jac$blk', 'passes' and 'pairs$all'", call. = FALSE)
  }
  if (!is.null(jac$blk)) {
    .blk <- as.matrix(jac$blk)
    storage.mode(.blk) <- "integer"
    .con <- pairs$contract
    if (!is.null(.con)) {
      .con <- as.matrix(.con)
      storage.mode(.con) <- "double"
      if (ncol(.con) != length(.nObs)) {
        stop("'pairs$contract' has ", ncol(.con), " columns for ", length(.nObs), " subjects", call. = FALSE)
      }
    }
    .Call(`_rxode2_rxAdjBlkSet`, .blk, .con, PACKAGE = "rxode2")
    on.exit(.Call(`_rxode2_rxAdjBlkSet`, NULL, NULL, PACKAGE = "rxode2"), add = TRUE)
  }
  .flat <- function(l) as.double(unlist(lapply(l, function(m) as.vector(t(m)))))
  if (!is.null(passes)) {
    .ps <- rep(-1L, length(passes))
    if (!is.null(pairs)) {
      .pp <- if (is.null(pairs$set)) c(0L, 0L) else as.integer(pairs$set)
      .ps[.pp[1] + 1L] <- .pp[2]
      if (isTRUE(pairs$all)) .ps[] <- -2L
    }
    .Call(
      `_rxode2_rxAdjSeedKFixedSet`,
      .flat(unlist(passes, recursive = FALSE) |> unlist(recursive = FALSE)),
      vapply(passes, length, integer(1)),
      as.integer(cumsum(c(0L, .nObs))),
      as.integer(np),
      .ps,
      .seed,
      PACKAGE = "rxode2"
    )
    .gotK <- FALSE
    on.exit(if (!.gotK) .Call(`_rxode2_rxAdjSeedKFixedGet`, PACKAGE = "rxode2"), add = TRUE)
    rxode2::rxSolve(object, params, events, ...)
    .gotK <- TRUE
    .r <- .Call(`_rxode2_rxAdjSeedKFixedGet`, PACKAGE = "rxode2")
    .nsub <- length(cover)
    .g <- .r$grad
    .sz <- as.integer(np) * .nsub
    .ko <- cumsum(c(0L, lengths(passes)))
    .r$grad <- lapply(seq_along(passes), function(.p) {
      lapply(seq_along(passes[[.p]]), function(.k) {
        t(matrix(.g[(.ko[.p] + .k - 1L) * .sz + seq_len(.sz)], as.integer(np), .nsub))
      })
    })
    # pairs$all: per pass and set, subjects x pairs (a <= b, row-major upper triangle)
    .npr <- length(.r$pairK) / (.nsub * sum(lengths(passes)))
    .r$pairK <- if (isTRUE(pairs$all) && .npr >= 1) {
      lapply(seq_along(passes), function(.p) {
        lapply(seq_along(passes[[.p]]), function(.k) {
          t(matrix(.r$pairK[(.ko[.p] + .k - 1L) * .nsub * .npr + seq_len(.nsub * .npr)], .npr, .nsub))
        })
      })
    }
    if (!is.null(vjp)) {
      .r$vjpUsed <- .Call(`_rxode2_rxAdjVjpSetModel`, NULL, 0L, PACKAGE = "rxode2")
    }
    if (!is.null(pairs)) {
      .Call(`_rxode2_rxAdjPairFixedGet`, PACKAGE = "rxode2")
      .pairGot <- TRUE
    }
    return(.r)
  }
  .len <- vapply(cover, length, integer(1))
  .off <- as.integer(cumsum(c(0L, .len))[seq_along(cover)])
  .Call(`_rxode2_rxAdjSeedFixedSet`, .flat(cover), .off, as.integer(np), PACKAGE = "rxode2")
  .got <- FALSE
  on.exit(if (!.got) .Call(`_rxode2_rxAdjSeedFixedGet`, PACKAGE = "rxode2"), add = TRUE)
  rxode2::rxSolve(object, params, events, ...)
  .got <- TRUE
  .ret <- .Call(`_rxode2_rxAdjSeedFixedGet`, PACKAGE = "rxode2")
  .ret$grad <- t(.ret$grad)
  # unregisters the companion (the on.exit call then finds nothing to clear)
  if (!is.null(vjp)) {
    .ret$vjpUsed <- .Call(`_rxode2_rxAdjVjpSetModel`, NULL, 0L, PACKAGE = "rxode2")
  }
  if (!is.null(pairs)) {
    .pg <- .Call(`_rxode2_rxAdjPairFixedGet`, PACKAGE = "rxode2")
    .pairGot <- TRUE
    .ret$pair <- .pg$pair
  }
  .ret
}

#' Does a modeled dur()/rate() the solve re-reads possibly change during an infusion?
#'
#' The solve re-reads a modeled `dur()`/`rate()` at each later data record
#' (`durAtDoseTime = FALSE`, `rateAtDoseTime = FALSE`); the discrete adjoint
#' reads it at the dose only.  The two agree when the value cannot change: it
#' reads nothing but parameters (data columns with one value per subject
#' included),
#' directly or through other statements.  Anything else (time, a state,
#' `newind`, a covariate column, an unknown name) counts as changing.
#'
#' @param mv the model variables
#' @param evDf the event data frame
#' @param kinds `"dur"` and/or `"rate"`: the modeled kinds that are re-read
#'   and requested by the data (`rate` -2 / -1)
#' @return the kinds (subset of `kinds`) whose value can change
#' @noRd
#' @author Matthew L. Fidler
.rxAdjointRereadKinds <- function(mv, evDf, kinds) {
  .exprs <- tryCatch(
    as.list(str2lang(paste0("{\n", mv$model[["normModel"]], "\n}")))[-1L],
    error = function(e) NULL
  )
  if (is.null(.exprs)) {
    return(kinds)
  }
  # a time- or dose-relative function (tad0(), dosenum(), lag(), ...) reads the
  # clock or other records, so it counts as reading time
  .timeFuns <- c(.rxToSEDualVarFunction, "lag", "lead", "diff", "lag0", "lead0", "diff0", "first", "last")
  # a subscripted parameter such as ETA[4] is the model parameter "ETA[4]", not
  # the unknown name ETA
  .names <- function(.x) {
    if (is.name(.x)) {
      return(if (nzchar(as.character(.x))) as.character(.x) else character(0))
    }
    if (!is.call(.x)) {
      return(character(0))
    }
    if (identical(.x[[1L]], as.name("[")) && length(.x) == 3L && is.name(.x[[2L]]) && is.numeric(.x[[3L]])) {
      return(sprintf("%s[%d]", as.character(.x[[2L]]), as.integer(.x[[3L]])))
    }
    unlist(lapply(as.list(.x)[-1L], .names), use.names = FALSE)
  }
  .vars <- function(.x) {
    c(.names(.x), if (any(all.names(.x) %in% .timeFuns)) "t")
  }
  .def <- new.env(parent = emptyenv()) # name -> variables it reads
  .roots <- list(dur = character(0), rate = character(0))
  .add <- function(.nm, .vars, .root = FALSE) {
    if (.root) {
      .roots[[.nm]] <<- c(.roots[[.nm]], .vars)
    } else {
      .def[[.nm]] <- c(get0(.nm, envir = .def, inherits = FALSE), .vars)
    }
  }
  .walk <- function(.e, .ctl) {
    if (!is.call(.e)) {
      return(invisible())
    }
    .h <- as.character(.e[[1L]])[1L]
    if (.h %in% c("{", "(")) {
      for (.x in as.list(.e)[-1L]) {
        .walk(.x, .ctl)
      }
    } else if (.h == "if") {
      .c <- c(.ctl, .vars(.e[[2L]]))
      .walk(.e[[3L]], .c)
      if (length(.e) > 3L) .walk(.e[[4L]], .c)
    } else if (.h %in% c("=", "<-", "~")) {
      .l <- .e[[2L]]
      .v <- c(.ctl, .vars(.e[[3L]]))
      if (is.name(.l)) {
        .add(as.character(.l), .v)
      } else if (is.call(.l) && as.character(.l[[1L]])[1L] %in% c("dur", "rate")) {
        .add(as.character(.l[[1L]])[1L], .v, TRUE)
      }
    }
    invisible()
  }
  for (.e in .exprs) {
    .walk(.e, character(0))
  }
  # a data column that holds one value for each subject cannot change either
  .idCol <- which(tolower(names(evDf)) == "id")[1L]
  .ids <- if (is.na(.idCol)) rep(1L, nrow(evDf)) else evDf[[.idCol]]
  # a missing value is filled from the neighboring records, so it is not a change
  .oneVal <- function(.x) {
    all(vapply(split(.x, .ids), function(.v) length(unique(.v[!is.na(.v)])) <= 1L, logical(1)))
  }
  # only the columns the dur()/rate() definitions can read
  .used <- intersect(names(evDf), c(unlist(as.list(.def), use.names = FALSE), unlist(.roots, use.names = FALSE)))
  .cols <- .used[!vapply(evDf[.used], .oneVal, logical(1))]
  .par <- setdiff(mv$params, .cols)
  .seen <- character(0)
  .changes <- function(.vars) {
    for (.v in .vars) {
      if (.v %in% .seen) {
        next
      }
      .seen <<- c(.seen, .v)
      # a changing data column overrides a model default of the same name
      if (.v %in% .cols) {
        return(TRUE)
      }
      if (exists(.v, envir = .def, inherits = FALSE)) {
        if (.changes(get(.v, envir = .def, inherits = FALSE))) return(TRUE)
      } else if (!(.v %in% .par)) {
        return(TRUE)
      }
    }
    FALSE
  }
  Filter(
    function(.k) {
      .seen <<- character(0)
      .changes(.roots[[.k]])
    },
    kinds
  )
}

#' The modeled kinds a solve re-reads that can change during an infusion
#'
#' @param object the model
#' @param events the event data
#' @param ctl the solving control
#' @return the kinds (`"dur"`, `"rate"`) the data request, the solve re-reads
#'   (`durAtDoseTime = FALSE` / `rateAtDoseTime = FALSE`) and whose value can
#'   change during an infusion; `character(0)` for none
#' @noRd
#' @author Matthew L. Fidler
.rxRereadBadKinds <- function(object, events, ctl) {
  # all = TRUE keeps the covariates an imported event table hides but solves with
  .evDf <- tryCatch(
    if (inherits(events, "rxEt")) as.data.frame(events, all = TRUE) else as.data.frame(events),
    error = function(e) NULL
  )
  if (is.null(.evDf)) {
    return(character(0))
  }
  # event columns are matched without case, as etTrans() does
  .col <- function(.nm, .def) {
    .i <- which(tolower(names(.evDf)) == .nm)[1L]
    if (is.na(.i)) rep(.def, nrow(.evDf)) else .evDf[[.i]]
  }
  .rate <- .col("rate", NA_real_)
  .ss <- .col("ss", 0)
  .addl <- .col("addl", 0)
  .evid <- .col("evid", 1L)
  .amt <- .col("amt", 0)
  .dv <- .col("dv", NA_real_)
  # evid 0 with a nonzero amt is read as a dose; a steady-state dose keeps the
  # rate of the dose in the solve as well, but its addl repeats are plain doses
  .isDose <- .evid %in% c(1L, 4L) | (.evid %in% 0L & is.na(.dv) & !is.na(.amt) & .amt != 0)
  .dose <- !is.na(.rate) & .isDose & (.ss %in% 0 | (!is.na(.addl) & .addl > 0))
  .kinds <- c(
    if (!isTRUE(ctl$durAtDoseTime) && any(.dose & .rate == -2)) "dur",
    if (!isTRUE(ctl$rateAtDoseTime) && any(.dose & .rate == -1)) "rate"
  )
  if (length(.kinds) == 0L) {
    return(character(0))
  }
  .rxAdjointRereadKinds(rxModelVars(object), .evDf, .kinds)
}

#' Refuse an adjoint solve of a modeled dur()/rate() that the solve re-reads
#'
#' Called for an expanded adjoint model solved with an adjoint method.
#'
#' @param object the model
#' @param events the event data
#' @param ctl the solving control
#' @return `NULL`, or an error when a modeled `dur()`/`rate()` that can change
#'   during an infusion is re-read (`durAtDoseTime = FALSE` /
#'   `rateAtDoseTime = FALSE`) for a dose of the data
#' @noRd
#' @author Matthew L. Fidler
.rxAdjointAssertReread <- function(object, events, ctl) {
  .bad <- .rxRereadBadKinds(object, events, ctl)
  if (length(.bad) > 0L) {
    stop(
      sprintf(
        paste0(
          "adjoint sensitivities do not support a modeled %s() that can change during ",
          "an infusion (it reads time, a state, newind, a covariate or a statement ",
          "that does) while %s re-reads it at each data record, as the ",
          "adjoint reads it at the dose; set %s (forward sensitivities also keep ",
          "it at the dose, see rxControl())"
        ),
        paste(.bad, collapse = "() and "),
        paste0(.bad, "AtDoseTime = FALSE", collapse = " and "),
        paste0(.bad, "AtDoseTime = TRUE", collapse = " and ")
      ),
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Do the one-step adjoint engines form the covers of output seeds?
#'
#' The one-step engines (`"dop853s"`, `"ros4s"`, `"radauiia5s"`, ...) take the K sets of a seeded sweep as output seeds
#' (`rxode2AdjPairSet(NULL, NULL, NULL, 0, nBase, nBase, 0, nOut, 2)`) like `"liblsodaadj"`: the cover and the explicit
#' terms of each set are formed from the Jacobian companion's output gradients.  A caller that seeds outputs
#' (nlmixr2est's `adjointGrad`) checks for this function.
#' @return `TRUE`
#' @keywords internal
#' @noRd
.rxAdjointOneStepOutputSeeds <- function() TRUE

#' The one-step and liblsoda adjoint methods next to the plain solvers they reverse
#'
#' For the rule that the solver the user chooses is the one that runs forward and backward: an adjoint
#' solve of `method = "dop853"` is `"dop853s"`, and so on (`"liblsoda"` is `"liblsodaadj"`).  One row per
#' adjoint method whose plain solver exists.
#' @return data frame: `method` (the plain solver), `adjoint`, `code`, `exact` (the reversal is the exact
#'   discrete adjoint of the recorded steps of the solve: all rows), `stiff` (needs the stiff expansion),
#'   `companion` (reads the companion-only text: `.rxAdjointExpand(jac = FALSE)`, `stiffSp` for the stiff
#'   ones), and `steps` (`"plain"`: the forward steps are the plain solver's own;
#'   `"fixed"`: a fixed-step method; `"controlled"`: the method's own error control with a
#'   sensitivity in its error test and steps inside the stability region)
#' @keywords internal
#' @noRd
.rxAdjointMethodMap <- function() {
  .t <- odeMethodToInt(NULL)
  .n <- names(.t)
  .a <- .n[.t >= 200L]
  .p <- ifelse(.a == "liblsodaadj", "liblsoda", sub("s$", "", .a))
  .k <- .p %in% .n[.t < 200L]
  .a <- .a[.k]
  .p <- .p[.k]
  .code <- as.integer(.t[.a])
  .fixed <- c("rk4", "euler", "midpoint", "heun", "rk3", "ssp22", "ssp33", "ssp53", "radauiia5")
  data.frame(
    method = .p,
    adjoint = .a,
    code = .code,
    exact = TRUE,
    stiff = vapply(.a, .rxAdjointMethodStiff, NA, USE.NAMES = FALSE),
    companion = !(.code %in% c(208L, 221L, 231L:235L, 237L, 238L)),
    steps = ifelse(.p == "liblsoda", "plain", ifelse(.p %in% .fixed, "fixed", "controlled")),
    stringsAsFactors = FALSE
  )
}

#' How a model uses the dose history, from the flags the parser saved
#'
#' `reads`: the `doseHist` flag, a read that moves with every dose (`tad()`, `tlast()`, `podo()`, `dosenum()`,
#' `transit()`, ...; not `tafd()` or `tfirst()`).  `moves`: the model changes the history itself, pushing doses
#' (the `evid_` flag) or delaying them with `alag()` (the `propAlag` bit, 4, of `stateProp`).
#' @param mv the model variables, `rxModelVars()`
#' @return a list of two logicals, `reads` and `moves`
#' @noRd
.rxAdjointDoseHist <- function(mv) {
  .flag <- function(n) isTRUE(unname(mv$flags[n]) > 0L)
  list(
    reads = .flag("doseHist"),
    moves = .flag("evid_") || any(bitwAnd(as.integer(mv$stateProp), 4L) != 0L)
  )
}

#' Do the equations of an adjoint model read the times or amounts of the doses?
#'
#' The lines of `alag()`, `f()` and their derivatives do not count: they are read
#' once per dose, with the history the solve read them with, and have their own
#' terms for a dose time that moves (`.rxAdjointTimeRows()`).
#'
#' @param object The expanded adjoint model.
#' @return Logical scalar.
#' @noRd
.rxAdjointClockReads <- function(object) {
  .l <- strsplit(rxNorm(object), "\n", fixed = TRUE)[[1]]
  .l <- .l[!grepl("^(alag\\(|lag\\(|f\\(|rx__adjDlag_|rx__adjdF_|rx__adjTm_)", .l)]
  # shared terms that only those lines use
  .shared <- sub("^(\\.rxh[0-9]+__)~.*$|^.*$", "\\1", .l)
  for (.i in rev(which(nzchar(.shared)))) {
    if (!any(grepl(.shared[.i], .l[-.i], fixed = TRUE))) {
      .l[.i] <- ""
    }
  }
  any(grepl("(^|[^A-Za-z0-9_.])(tad0?|tlast0?|tafd0?|tfirst0?|dose0?|podo0?)\\s*\\(", .l))
}
