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
  .model <- rxode2::rxS(rxode2::rxGetModel(object), FALSE, promoteLinSens = FALSE)
  .st <- rxode2::rxStateOde(.model)
  .ns <- length(.st)
  .np <- length(calcSens)
  if (.ns == 0L) {
    stop("discrete adjoint requires a model with ODE states", call. = FALSE)
  }
  invisible(rxode2::.rxJacobian(.model, c(.st, calcSens)))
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
    .fSE <- get0(paste0("rx_f_", .c, "_"), envir = .model, inherits = FALSE)
    if (!is.null(.fSE)) {
      .fStr[[.c]] <- rxode2::rxFromSE(.fSE)
      .dFdpStr[[.c]] <- vapply(
        calcSens,
        function(p) {
          .d <- symengine::D(.fSE, .rxSEres(p))
          rxode2::rxFromSE(.d)
        },
        character(1)
      )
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
## the ODEs (param() in the original order, numeric defaults), `ode` follows
## them (initial conditions, past() histories), and `tail` follows the rx__adj*
## lhs blocks so they keep starting at lhs index 0 (mtime(), output columns,
## adaptive dosing, dvid(), extra compartments).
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
    .iSE <- get0(paste0("rx_", .s, "_ini_0__"), envir = model, inherits = FALSE)
    if (!is.null(.iSE)) {
      .ini <- c(.ini, sprintf("%s(0)=%s", .s, rxFromSE(.iSE)))
    }
  }
  # an output of the original model whose last value is a substituted constant
  # (`if (t > 1) z <- 2; z <- 3`): assigned a second time, rxode2 keeps it an
  # output instead of a parameter
  .lhsNm <- sub("=.*$", "", model$..lhs)
  .outConst <- unname(.lhs0[!.isStr & names(.lhs0) %in% mv$lhs & !(names(.lhs0) %in% .lhsNm)])
  # covariate interpolation and dose-splitting declarations
  .decl <- sub(
    ";[[:space:]]*$",
    "",
    grep(
      "^(locf|linear|nocb|midpoint|splitBolus|splitInfusion|splitInfusionBolus|splitBolusInfusion)[(]",
      .norm,
      value = TRUE
    )
  )
  .state <- .rxGenFunState(mv)
  .param <- if (length(mv$params)) sprintf("param(%s)", paste(mv$params, collapse = ", ")) else character(0)
  .mtime <- sub(";[[:space:]]*$", "", grep("^mtime[(]", .norm, value = TRUE))
  list(
    head = c(.param, .decl, unname(.prior[!.isStrP]), unname(.lhs0[!.isStr])),
    ode = c(.ini, .rxPastBaseLinesFromEnv(model)),
    tail = c(
      .rxAdjointOutputLines(c(.mtime, unname(.prior[.isStrP]), unname(.lhs0[.isStr]), .outConst, model$..lhs), mv),
      model$..restoreLines,
      .state[c("statef", "dvid")]
    )
  )
}

## The adjoint jumps take f/alag/rate/dur as functions of the parameters only;
## refuse one that reads a state, which would need a d/dstate term.
.rxAdjointAssertModifiers <- function(model, st) {
  for (.k in st) {
    for (.w in c("f", "lag", "rate", "dur")) {
      .se <- get0(paste0("rx_", .w, "_", .k, "_"), envir = model, inherits = FALSE)
      if (!inherits(.se, "Basic")) {
        next
      }
      for (.s in st) {
        .d <- symengine::D(.se, .rxSEres(.s))
        if (rxode2::rxFromSE(.d) != "0") {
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
      .txt <- get0(paste0("rx__past", .w, "_", .s, "__"), envir = model, inherits = FALSE)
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

## An mtime() that moves with a sensitivity parameter needs a time-jump term the
## adjoint does not have; refuse it.
.rxAdjointAssertMtime <- function(mv, calcSens) {
  .norm <- strsplit(rxNorm(mv), "\n", fixed = TRUE)[[1]]
  .mt <- grep("^mtime[(]", .norm, value = TRUE)
  if (length(.mt) == 0L) {
    return(invisible(TRUE))
  }
  .rhs <- function(l) sub(";[[:space:]]*$", "", sub("^[^=]*=", "", l))
  .vars <- function(l) tryCatch(all.vars(str2lang(.rhs(l))), error = function(e) character(0))
  .asg <- grep("^[A-Za-z._][A-Za-z0-9._]*[[:space:]]*=[^=]", .norm, value = TRUE)
  .asgNm <- sub("[[:space:]]*=.*$", "", .asg)
  .dep <- unique(unlist(lapply(.mt, .vars)))
  .seen <- character(0)
  while (length(setdiff(.dep, .seen))) {
    .new <- setdiff(.dep, .seen)
    .seen <- c(.seen, .new)
    .dep <- unique(c(.dep, unlist(lapply(.asg[.asgNm %in% .new], .vars))))
  }
  .bad <- intersect(.dep, calcSens)
  if (length(.bad)) {
    stop(
      sprintf(
        paste0(
          "the discrete adjoint does not support an mtime()",
          " that depends on a sensitivity parameter (%s); use sensMethod=\"forward\""
        ),
        paste(.bad, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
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
#' @return list with `text` (expanded model text), `st`, `ns`, `np`,
#'   `calcSens`, and lhs layout `fxOff` (=0), `fpOff` (=ns*ns), `nlhsAdj`, and
#'   `dx0Off` (the initial-condition derivative block, -1 if none).
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
.rxAdjointExpand <- function(object, calcSens, stiff = FALSE, slots = TRUE) {
  calcSens <- .rxSensVarNames(calcSens, .rxParams(object, TRUE))
  # Prune if/else branches first (rxS cannot differentiate conditional-dosing
  # lines); the dosing modifiers (f/alag/rate/dur) remain as unconditional
  # assignments, each activated only when the data flags that dose.  A numeric
  # default such as `k <- 0.5` stays symbolic so the solve can override it;
  # other constants (`z <- 5; if (t > 1) z <- 2`) are substituted.
  .model <- .rxLoadPrune(object, doConst = rxode2::rxModelVars(object)$params, promoteLinSens = FALSE)
  .st <- rxode2::rxStateOde(.model)
  .ns <- length(.st)
  .np <- length(calcSens)
  if (.ns == 0L) {
    stop("discrete adjoint requires a model with ODE states", call. = FALSE)
  }
  .carry <- .rxAdjointCarryLines(.model, rxode2::rxModelVars(object), .st)
  invisible(rxode2::.rxJacobian(.model, c(.st, calcSens)))
  .fromSE <- function(nm) {
    .d <- get0(nm, envir = .model, inherits = FALSE)
    rxode2::rxFromSE(.d)
  }
  .odeLines <- vapply(
    .st,
    function(i) {
      sprintf("d/dt(%s)=%s", i, .fromSE(paste0("rx__d_dt_", i, "__")))
    },
    character(1)
  )
  # Preserve modeled dosing modifiers (f/alag/rate/dur) so the forward primal
  # applies the same dosing as the real model.
  .fLines <- character(0)
  for (k in seq_len(.ns)) {
    .fSE <- get0(paste0("rx_f_", .st[k], "_"), envir = .model, inherits = FALSE)
    if (!is.null(.fSE)) {
      .fLines <- c(.fLines, sprintf("f(%s)=%s", .st[k], rxode2::rxFromSE(.fSE)))
    }
    .lSE <- get0(paste0("rx_lag_", .st[k], "_"), envir = .model, inherits = FALSE)
    if (!is.null(.lSE)) {
      .fLines <- c(.fLines, sprintf("alag(%s)=%s", .st[k], rxode2::rxFromSE(.lSE)))
    }
    .rSE <- get0(paste0("rx_rate_", .st[k], "_"), envir = .model, inherits = FALSE)
    if (!is.null(.rSE)) {
      .fLines <- c(.fLines, sprintf("rate(%s)=%s", .st[k], rxode2::rxFromSE(.rSE)))
    }
    .dSE <- get0(paste0("rx_dur_", .st[k], "_"), envir = .model, inherits = FALSE)
    if (!is.null(.dSE)) .fLines <- c(.fLines, sprintf("dur(%s)=%s", .st[k], rxode2::rxFromSE(.dSE)))
  }
  .rxAdjointAssertModifiers(.model, .st)
  .rxAdjointAssertPast(.model, .st, calcSens)
  .rxAdjointAssertMtime(rxode2::rxModelVars(object), calcSens)
  .fxLines <- character(0)
  # Analytic Jacobian for the stiff adjoint solvers only (Rosenbrock/implicit-RK
  # and the dop853s+ros4s composite).  Emit the nonzero base block (F_X) as real
  # df()/dy() lines so codegen fills calc_jac; the sens block is zero (d/dt==0)
  # and the solver zero-inits the Jacobian, so it stays 0.
  .jacLines <- character(0)
  if (isTRUE(stiff)) {
    for (i in seq_len(.ns)) {
      for (j in seq_len(.ns)) {
        .je <- .fromSE(paste0("rx__df_", .st[i], "_dy_", .st[j], "__"))
        if (!identical(.je, "0") && nzchar(.je)) {
          .jacLines <- c(.jacLines, sprintf("df(%s)/dy(%s)=%s", .st[i], .st[j], .je))
        }
      }
    }
  }
  for (i in seq_len(.ns)) {
    for (j in seq_len(.ns)) {
      .fxLines <- c(
        .fxLines,
        sprintf("rx__adjFX_%d_%d__=%s", i - 1L, j - 1L, .fromSE(paste0("rx__df_", .st[i], "_dy_", .st[j], "__")))
      )
    }
  }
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
    .fi <- get0(paste0("rx__d_dt_", .st[i], "__"), envir = .model, inherits = FALSE)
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
      .dj <- symengine::D(symengine::S(.modTxt), symengine::S(.gName))
      .djTxt <- gsub(.gName, paste0("delay(", .stateJ, ",", .tau, ")"), rxode2::rxFromSE(.dj), fixed = TRUE)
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
  for (i in seq_len(.ns)) {
    for (p in seq_len(.np)) {
      .fpExpr <- .fromSE(paste0("rx__df_", .st[i], "_dy_", calcSens[p], "__"))
      for (.z in .dtauList[[i]]) {
        .dt <- .z$dtauByP[[calcSens[p]]]
        if (!is.null(.dt) && !identical(.dt, "0")) {
          .fpExpr <- paste0(.fpExpr, "-(", .z$djac, ")*rxDelayD(", .z$stateJ, ",", .z$tau, ")*(", .dt, ")")
        }
      }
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
  .dfLines <- character(0)
  for (k in seq_len(.ns)) {
    .fSE <- get0(paste0("rx_f_", .st[k], "_"), envir = .model, inherits = FALSE)
    for (p in seq_len(.np)) {
      .expr <- if (is.null(.fSE)) {
        "0"
      } else {
        .d <- symengine::D(.fSE, .rxSEres(calcSens[p]))
        rxode2::rxFromSE(.d)
      }
      .dfLines <- c(.dfLines, sprintf("rx__adjdF_%d_%d__=%s", k - 1L, p - 1L, .expr))
    }
  }
  # dlag/dtheta of a per-compartment modeled lag time, as lhs (rx__adjDlag_k_p__),
  # for the dose-time transversality jump mu += -amt*dlag_c/dtheta*(lambda^T F_X[:,c]).
  .dlagLines <- character(0)
  .hasLagAdj <- FALSE
  for (k in seq_len(.ns)) {
    if (!is.null(get0(paste0("rx_lag_", .st[k], "_"), envir = .model, inherits = FALSE))) .hasLagAdj <- TRUE
  }
  if (.hasLagAdj) {
    for (k in seq_len(.ns)) {
      .lSE <- get0(paste0("rx_lag_", .st[k], "_"), envir = .model, inherits = FALSE)
      for (p in seq_len(.np)) {
        .expr <- if (is.null(.lSE)) {
          "0"
        } else {
          .d <- symengine::D(.lSE, .rxSEres(calcSens[p]))
          rxode2::rxFromSE(.d)
        }
        .dlagLines <- c(.dlagLines, sprintf("rx__adjDlag_%d_%d__=%s", k - 1L, p - 1L, .expr))
      }
    }
  }
  # dR/dtheta of a per-compartment modeled infusion, as lhs (rx__adjDrate_k_p__),
  # for the infusion forcing quadrature and off-boundary transversality duals.  A
  # rate() cmt emits d(rate)/dtheta; a dur() cmt emits d(1/dur)/dtheta (runtime
  # multiplies by amt).  NB: rxFromSE is NSE, so assign the derivative to .d first.
  .drateLines <- character(0)
  .hasRateAdj <- FALSE
  for (k in seq_len(.ns)) {
    if (
      !is.null(get0(paste0("rx_rate_", .st[k], "_"), envir = .model, inherits = FALSE)) ||
        !is.null(get0(paste0("rx_dur_", .st[k], "_"), envir = .model, inherits = FALSE))
    ) {
      .hasRateAdj <- TRUE
    }
  }
  if (.hasRateAdj) {
    for (k in seq_len(.ns)) {
      .rSE <- get0(paste0("rx_rate_", .st[k], "_"), envir = .model, inherits = FALSE)
      .dSE <- get0(paste0("rx_dur_", .st[k], "_"), envir = .model, inherits = FALSE)
      for (p in seq_len(.np)) {
        .expr <- if (!is.null(.rSE)) {
          # rate(): d(rate)/dtheta
          .d <- symengine::D(.rSE, .rxSEres(calcSens[p]))
          rxode2::rxFromSE(.d)
        } else if (!is.null(.dSE)) {
          # dur(): d(1/dur)/dtheta = -dur'/dur^2
          .d <- -symengine::D(.dSE, .rxSEres(calcSens[p])) / (.dSE * .dSE)
          rxode2::rxFromSE(.d)
        } else {
          "0"
        }
        .drateLines <- c(.drateLines, sprintf("rx__adjDrate_%d_%d__=%s", k - 1L, p - 1L, .expr))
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
    .iSE <- get0(paste0("rx_", .st[k], "_ini_0__"), envir = .model, inherits = FALSE)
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
      .d <- symengine::D(.iSE, .rxSEres(calcSens[p]))
      .dx0[k, p] <- rxode2::rxFromSE(.d)
    }
  }
  .hasDx0Adj <- any(.dx0 != "0")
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
  if (isTRUE(stiff)) {
    for (i in seq_len(.ns)) {
      for (j in seq_len(.ns)) {
        .dfx <- get0(paste0("rx__df_", .st[i], "_dy_", .st[j], "__"), envir = .model, inherits = FALSE)
        for (p in seq_len(.np)) {
          .expr <- if (is.null(.dfx)) {
            "0"
          } else {
            .d <- symengine::D(.dfx, .rxSEres(calcSens[p]))
            rxode2::rxFromSE(.d)
          }
          .jpLines <- c(.jpLines, sprintf("rx__adjJp_%d_%d_%d__=%s", i - 1L, j - 1L, p - 1L, .expr))
        }
        for (m in seq_len(.ns)) {
          .expr <- if (is.null(.dfx)) {
            "0"
          } else {
            .d <- symengine::D(.dfx, .rxSEres(.st[m]))
            rxode2::rxFromSE(.d)
          }
          .jyLines <- c(.jyLines, sprintf("rx__adjJy_%d_%d_%d__=%s", i - 1L, j - 1L, m - 1L, .expr))
        }
      }
    }
  }
  # lhs layout (contiguous from 0): fx, fp, df, [jp, jy if stiff],
  # [fxd, tau, dtau if DDE]  (dtau is the (i,j,p) dose-jump block), [dlag],
  # [drate], [dx0]; the carried output columns follow
  .afterStiff <- if (isTRUE(stiff)) {
    .ns * .ns + 2L * .ns * .np + .ns * .ns * .np + .ns * .ns * .ns
  } else {
    .ns * .ns + 2L * .ns * .np
  }
  # dlag block is appended last (after the DDE blocks) so it shifts no offset
  .afterDelay <- .afterStiff + (if (.hasDelayAdj) 2L * .ns * .ns + .ns * .ns * .np else 0L)
  .dlagLen <- if (.hasLagAdj) .ns * .np else 0L
  .drateLen <- if (.hasRateAdj) .ns * .np else 0L
  list(
    text = paste(
      c(
        .carry$head,
        .odeLines,
        .carry$ode,
        .fLines,
        .sensLines,
        .jacLines,
        .fxLines,
        .fpLines,
        .dfLines,
        .jpLines,
        .jyLines,
        .fxdLines,
        .tauLines,
        .dtauLines,
        .dlagLines,
        .drateLines,
        .dx0Lines,
        .carry$tail
      ),
      collapse = "\n"
    ),
    st = .st,
    ns = .ns,
    np = .np,
    calcSens = calcSens,
    stiff = isTRUE(stiff),
    fxOff = 0L,
    fpOff = .ns * .ns,
    dfOff = .ns * .ns + .ns * .np,
    jpOff = if (isTRUE(stiff)) .ns * .ns + 2L * .ns * .np else -1L,
    jyOff = if (isTRUE(stiff)) .ns * .ns + 2L * .ns * .np + .ns * .ns * .np else -1L,
    fxdOff = if (.hasDelayAdj) .afterStiff else -1L,
    tauOff = if (.hasDelayAdj) .afterStiff + .ns * .ns else -1L,
    dtauOff = if (.hasDelayAdj) .afterStiff + 2L * .ns * .ns else -1L,
    dlagOff = if (.hasLagAdj) .afterDelay else -1L,
    drateOff = if (.hasRateAdj) .afterDelay + .dlagLen else -1L,
    dx0Off = if (.hasDx0Adj) .afterDelay + .dlagLen + .drateLen else -1L,
    hasDelay = .hasDelayAdj,
    nlhsAdj = .ns * .ns + .ns * .np,
    sensOff = .ns
  )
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

## Cached build + solve convenience for the in-engine discrete adjoint ----------

.rxAdjointModelCache <- new.env(parent = emptyenv())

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
  .txt <- if (is.character(object) && length(object) == 1L) object else rxode2::rxNorm(rxode2::rxModelVars(object))
  .key <- paste0(.txt, "\n##adj", if (isTRUE(stiff)) "S" else "", "##", paste(calcSens, collapse = ","))
  .hit <- get0(.key, envir = .rxAdjointModelCache, inherits = FALSE)
  if (!is.null(.hit)) {
    return(.hit)
  }
  .ex <- .rxAdjointExpand(object, calcSens, stiff = isTRUE(stiff))
  .ret <- list(model = rxode2::rxode2(.ex$text), info = .ex)
  assign(.key, .ret, envir = .rxAdjointModelCache)
  .ret
}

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
#' model with `delay()`, the delayed-state term of the adjoint is first order
#' in the step size whatever the method's order, and an adaptive method's
#' error control does not limit it: cap the step with `hmax` (or use a
#' fixed-step method with a small `hmin`) for accurate sensitivities.  Where
#' the state sits at an equilibrium while its sensitivity does not (eg an
#' `ss = 1` infusion whose duration is a multiple of `ii`, with `f()`), the
#' error control does not see the sensitivity either: `"liblsodaadj"` then
#' runs at order 2, so its error falls only as `hmax^2`, and `"dop853s"` needs
#' a finite `hmax`; `"ros4s"` and `"radauiia5s"` are not affected.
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

#' States the adaptive explicit-RK error norm covers in the next solves
#'
#' With `n > 0`, the adaptive discrete-adjoint explicit Runge-Kutta methods
#' (`dop853s`, `dop5s`, ...) and `liblsoda` (its error, step, order and
#' method-switch norms) control the step size on the first `n` states
#' only, so models that differ only in appended sensitivity states (e.g. an
#' adjoint expansion and its plain model) take the same steps.  The value is
#' read at each solve's setup (including a solve restored from a serialized
#' state) and stays in force until it is reset.  A steady-state pre-solve
#' uses the base method's error norm over every state.
#'
#' @param n number of leading states (a single value); `0`, a negative value
#'   or `NA` restores the default (all states).
#' @return the previous value, invisibly
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
#' @examples
#' \donttest{
#' old <- .rxSetErrNeq(2L)
#' # ... solves whose first two states set the step size ...
#' .rxSetErrNeq(old)
#' }
.rxSetErrNeq <- function(n) {
  checkmate::assertIntegerish(n, len = 1)
  invisible(.Call(`_rxode2_rxSetErrNeq`, as.integer(n)))
}

#' Options of the polished liblsoda corrector and the liblsodaadj recorder
#'
#' @param polish `1` iterates the corrector of every `liblsoda` solve to
#'   roundoff after LSODA's own convergence test, so the computed step is the
#'   exactly solved corrector map; `0` is LSODA's own corrector, unchanged
#'   bitwise; `-1` (default) polishes `liblsodaadj` solves only, which is what
#'   its transpose differentiates.  `NA` keeps the setting.
#' @param sched `1` records the step schedule of the next `liblsodaadj` solve;
#'   `2` replays it (frozen steps, orders and methods, one subject, serial), so
#'   finite differences of the computed solution are of one smooth map.
#' @param check `1` replays every `liblsodaadj` solve on its recorded schedule
#'   with an exactly solved corrector and counts how far the primal replay and
#'   the adjoint are from it (`checkPrimal`, `checkSens`).
#' @param blocks block-diagonal chord matrix in polished solves of a
#'   forward-sensitivity system `(x, S_1, ..., S_q)` (`dS_k/dt = J_x S_k + f_{p_k}`,
#'   each `S_k` ordered like `x`): `n > 0` states in `x` (one finite-difference
#'   Jacobian of `x` and one LU serve every block), `-1` (default) the adjoint base
#'   as `x` in `liblsodaadj` solves, `0` off (full Jacobian).  `c(n, q)` limits the
#'   S blocks to `q`; later states get their own finite-difference block.  Used
#'   only when the block matrix costs at most half the function evaluations of the
#'   full one.  The polish still converges to the same corrector root.
#' @param blockMap the backward's layout of a pruned `(x, S_1, ..., S_q)` adjoint
#'   base (the forward-sensitivity pruning drops the structurally zero rows of
#'   each `S_k`): one integer per base state, `b * nx + i` for block `b` (0 is
#'   `x`) and `x` row `i` of `x`, zero-based; the first `nx` states are `x` itself.
#'   A map that does not fit the base (another length, a repeated entry, `-1`)
#'   leaves the whole-blocks layout.  `NULL` keeps the setting; an empty vector
#'   (`integer(0)`) clears it.
#' @return a named numeric vector: the previous `polish`, `sched`, `check` and
#'   `blocks`, then the counters since the last call: polishes run
#'   (`polishSteps`), their function evaluations (`polishF`), polishes not at
#'   roundoff (`polishBad`), polishes stopped at the rounding floor of the model
#'   function (`polishFloor`), error-failure restarts, replay mismatches, the
#'   self-check's relative adjoint and primal replay errors, steps, method
#'   switches and the maximum order, then the backward's x-only steps
#'   (`xOnly`) and the steps of a sweep with an x size that were not x-only
#'   (`xOnlyDense`), and the split solves' counters (`splitMis`, `tailF`,
#'   `tailBad`, `tailP`, `tailRedo`, `tailFix`), then the block backward's steps
#'   (`blockSteps`).
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
.rxLsodaAdjOpt <- function(
  polish = NA_integer_,
  sched = NA_integer_,
  check = NA_integer_,
  blocks = NA_integer_,
  blockMap = NULL
) {
  checkmate::assertIntegerish(polish, len = 1)
  .Call(
    `_rxode2_rxLsodaAdjOpt`,
    as.integer(polish),
    as.integer(sched),
    as.integer(check),
    as.integer(blocks),
    if (is.null(blockMap)) NULL else as.integer(blockMap)
  )
}

#' Seeded scalar discrete adjoint (one reverse sweep per subject)
#'
#' Solves an adjoint-expanded model (built by [.rxAdjointExpand()], usually
#' with `slots = FALSE`) with a discrete-adjoint method and, instead of the
#' per-observation `rx__sens_*` columns, returns per subject
#' `sum_o cover_o . dY(t_o)/dp`, where `cover_o` is the caller's covector over
#' the base states at observation `o` (the gradient of a scalar objective of
#' the base states at the observations).  One backward sweep per subject
#' replaces the `nBase` sweeps per observation of the full-trajectory solve;
#' the result is the same discrete adjoint contracted with `cover`.
#'
#' @param object adjoint-expanded rxode2 model.
#' @param params parameters, as for [rxSolve()].
#' @param events event table, as for [rxSolve()].
#' @param cover one `nObs x nBase` matrix per subject (a list in subject
#'   order), or one matrix for a single subject; the rows are the subject's
#'   observation records (`evid = 0`) in time order.
#' @param np number of sensitivity parameters of the expansion.
#' @param ... passed to [rxSolve()] (for example `method = "dop853s"`).
#' @return list with `grad` (subjects x `np`), `ok` (1 for a subject the
#'   sweep covered, 0 otherwise: a refused cover, a method without the seeded
#'   sweep, or a subject whose records are all at the first time) and `nObs`
#'   (observations the engine passed to the seed callback, `-1` if none).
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
#' .rxAdjointSeeded(rxode2(x$text), c(ka = 1.2, cl = 3.5, v = 25), ev,
#'                  cbind(0, rep(1, 5)), x$np, method = "dop853s")
#' }
.rxAdjointSeeded <- function(object, params, events, cover, np, ...) {
  # a stiff method needs the stiff expansion's Jacobian derivatives, without
  # which its transpose silently drops terms
  if (
    .rxAdjointMethodStiff(list(...)$method) &&
      !any(rxModelVars(object)$lhs == "rx__adjJp_0_0_0__")
  ) {
    stop(
      "a stiff method needs the stiff adjoint expansion (.rxAdjointExpand(stiff = TRUE))",
      call. = FALSE
    )
  }
  if (is.data.frame(cover) || !is.list(cover)) {
    cover <- list(as.matrix(cover))
  } else {
    cover <- lapply(cover, as.matrix)
  }
  # the engine only checks each cover's length: a transposed cover would pass
  .st <- rxModelVars(object)$state
  .nBase <- sum(!startsWith(.st, "rx__sens_") & !startsWith(.st, "rx__carry_"))
  if (any(vapply(cover, ncol, integer(1)) != .nBase)) {
    stop(sprintf("each cover needs one column per base state (%d)", .nBase), call. = FALSE)
  }
  .ev <- as.data.frame(events)
  .id <- which(tolower(names(.ev)) == "id")
  if (length(.id) == 1L && length(cover) < length(unique(.ev[[.id]]))) {
    stop("'cover' needs one matrix per subject", call. = FALSE)
  }
  .len <- vapply(cover, length, integer(1))
  .off <- as.integer(cumsum(c(0L, .len))[seq_along(cover)])
  .flat <- as.double(unlist(lapply(cover, function(m) as.vector(t(m)))))
  .Call(`_rxode2_rxAdjSeedFixedSet`, .flat, .off, as.integer(np))
  .got <- FALSE
  on.exit(if (!.got) .Call(`_rxode2_rxAdjSeedFixedGet`), add = TRUE)
  rxode2::rxSolve(object, params, events, ...)
  .got <- TRUE
  .ret <- .Call(`_rxode2_rxAdjSeedFixedGet`)
  .ret$grad <- t(.ret$grad)
  .ret
}

#' Forward-map id of a compiled model (kept-solve replay key)
#'
#' A hash of what a solve's forward map evaluates: every state's d/dt(), initial value and
#' dosing modifiers, the assignments they read substituted as one shared expression tree
#' (so temporaries and redundant parentheses do not count), states and parameters by
#' position.  Two models with the same id evaluate the same floating-point operations on
#' the same inputs: a solve kept on one is bitwise a fresh solve of the other.  0 (no
#' cross-model replay) when the text branches or a forward line reads a variable assigned
#' twice or before its assignment, or a parameter that also has an in-model assignment
#' (`ka = 0.5` with `ka` in the parameters: a supplied `ka` overrides the line, so the text
#' alone does not fix the value).  Jacobian lines (`df(x)/dy(y)`) are roots too: a solver
#' that uses them (`calc_jac`) steps differently with them.
#' @param object compiled model (or its model variables)
#' @return integer id (0: none)
#' @noRd
.rxAdjointFwdId <- function(object) {
  .mv <- rxModelVars(object)
  .key <- tryCatch(.mv$md5[["parsed_md5"]], error = function(e) NULL)
  .hit <- if (!is.null(.key)) get0(.key, envir = .rxAdjointFwdIdCache, inherits = FALSE)
  if (!is.null(.hit)) return(.hit)
  .id <- tryCatch(.rxAdjointFwdId0(.mv), error = function(e) 0L)
  if (!is.null(.key)) assign(.key, .id, envir = .rxAdjointFwdIdCache)
  .id
}
.rxAdjointFwdIdCache <- new.env(parent = emptyenv())
.rxAdjointFwdId0 <- function(mv) {
  .ln <- trimws(sub(";[[:space:]]*$", "", strsplit(rxNorm(mv), "\n", fixed = TRUE)[[1]]))
  .ln <- .ln[nzchar(.ln)]
  if (any(grepl("^(if|else)\\b|^[{}]", .ln))) return(0L)
  .st <- mv$state
  .nS <- length(.st)
  .par <- mv$params
  .m <- regmatches(.ln, regexec("^([^=~]*[^=~[:space:]])[[:space:]]*(=|~)(.*)$", .ln))
  .def <- new.env(parent = emptyenv())   # plain assignments: their right-hand side
  .early <- new.env(parent = emptyenv()) # names read before their assignment
  .twice <- character(0)
  .root <- list()
  .read <- function(.e) for (.v in all.vars(.e)) if (is.null(.def[[.v]])) assign(.v, TRUE, envir = .early)
  for (.x in .m) {
    if (length(.x) != 4L) next
    .lhs <- gsub("[[:space:]]", "", .x[2])
    .e <- str2lang(.x[4])
    .r <- regmatches(.lhs, regexec("^(d/dt|f|F|alag|lag|rate|dur)[(]([^()]+)[)]$|^([^()]+)[(]0[)]$", .lhs))[[1]]
    .j <- regmatches(.lhs, regexec("^df[(]([^()]+)[)]/dy[(]([^()]+)[)]$", .lhs))[[1]]
    if (length(.j)) {
      # Jacobian entry df(i)/dy(j), j a state or a parameter: one integer index per entry
      .ji <- match(.j[2], .st)
      .jj <- match(.j[3], c(.st, .par))
      if (is.na(.ji) || is.na(.jj)) return(0L)
      .k <- paste0("jac:", (.ji - 1L) * (length(.st) + length(.par)) + .jj)
      if (!is.null(.root[[.k]])) return(0L)
      .read(.e)
      .root[[.k]] <- .e
    } else if (length(.r)) {
      .k <- if (nzchar(.r[4])) paste0("ini:", match(.r[4], .st)) else
        paste0(sub("^lag$", "alag", tolower(.r[2])), ":", match(.r[3], .st))
      if (!is.null(.root[[.k]])) return(0L)
      .read(.e)
      .root[[.k]] <- .e
    } else if (grepl("^[A-Za-z.][A-Za-z0-9._]*$", .lhs)) {
      if (!is.null(.def[[.lhs]])) .twice <- c(.twice, .lhs)
      .read(.e)
      assign(.lhs, list(.e), envir = .def)
    }
  }
  # expression nodes interned in first-visit order from the roots
  .tab <- new.env(parent = emptyenv())
  .keys <- character(0)
  .memo <- new.env(parent = emptyenv())
  .intern <- function(k) {
    .i <- .tab[[k]]
    if (is.null(.i)) {
      .keys[length(.keys) + 1L] <<- k
      .i <- length(.keys)
      assign(k, .i, envir = .tab)
    }
    .i
  }
  .nm <- function(n) {
    .p <- match(n, .par)
    if (!is.na(.p)) return(paste0("p", .p))
    .s <- match(n, .st)
    if (!is.na(.s)) return(paste0("s", .s))
    paste0("v", n)
  }
  .canon <- function(e) {
    if (is.symbol(e)) {
      .n <- as.character(e)
      .d <- .def[[.n]]
      if (is.null(.d)) return(.intern(.nm(.n)))
      # a parameter with an in-model default: its value is the supplied one or the line's
      if (.n %in% .twice || isTRUE(.early[[.n]]) || .n %in% .par) stop("not a fixed forward map")
      .h <- .memo[[.n]]
      if (is.null(.h)) {
        .h <- .canon(.d[[1]])
        assign(.n, .h, envir = .memo)
      }
      return(.h)
    }
    if (is.numeric(e) || is.logical(e)) return(.intern(paste0("n", deparse(e, control = "digits17"))))
    if (is.character(e)) return(.intern(paste0("c", e)))
    if (!is.call(e)) stop("not a fixed forward map")
    .f <- deparse(e[[1]])
    if (.f == "(") return(.canon(e[[2]]))
    if (.f == "[") return(.intern(.nm(deparse(e))))
    .a <- vapply(as.list(e)[-1], .canon, integer(1))
    .intern(paste0(.f, "(", paste(.a, collapse = ","), ")"))
  }
  .ix <- suppressWarnings(as.integer(sub("^.*:", "", names(.root))))
  if (anyNA(.ix)) return(0L)
  .ord <- names(.root)[order(sub(":.*$", "", names(.root)), .ix)]
  .r <- vapply(.ord, function(.k) .canon(.root[[.k]]), integer(1))
  .h <- digest::digest(list(.nS, .ord, unname(.r), .keys), algo = "md5")
  strtoi(substr(.h, 1L, 7L), 16L) + 1L
}
