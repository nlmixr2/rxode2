## Dose jumps of the eta tangents of the adjoint's forward model.
##
## The forward model of the adjoint is z = (x, T), T_jk = dx_j/deta_k solved as
## ordinary states.  A bolus into c with amount A, bioavailability F(theta, eta)
## and lag time L(theta, eta) moves the tangents by
##   T_jk += A * E_jck,   E_jck = [j == c] dF_c/deta_k - F_c dL_c/deta_k J_jc,
## with J = df/dx (the lag term is -(f(x+) - f(x-)) dL/deta for a linear
## right-hand side, f(x+) - f(x-) = J[, c] F A).  An infusion with a fixed or
## modeled duration moves the tangent forcing by the same dF_c/deta_k.  Both are
## the dose of the tangent state with its own f(): rxode2's splitBolus() /
## splitInfusion() record that copy, and the engine's modeled-f() terms then
## give the transposed jumps (amt dE/dp times the costate of T) with no engine
## change.
##
## With `contracted` and `weight`, the contracted second-order states
## sigma_j = sum_kl W_kl d2x_j/deta_k deta_l (W symmetric) get the dose of the
## second derivative of the jump map along the tangents in the same way (a
## bolus only, see .rxAdjointDoseContracted()); `covs` names the model's
## covariates, which an eta-lag jump may not read.
##
## Returns list(lines, why): `lines` are the model lines to append (empty when
## no eta is in f()/alag()), `why` the reason this case is not covered.
.rxAdjointDoseTangents <- function(
  object,
  dirs,
  tangent,
  kind = c("bolus", "infusion"),
  contracted = NULL,
  weight = NULL,
  covs = character(0)
) {
  kind <- match.arg(kind)
  .no <- function(why) list(lines = character(0), why = why)
  .mv <- rxode2::rxModelVars(object)
  if (any(lengths(.mv[c("splitBolus", "splitInfusion", "splitInfusionBolus", "splitBolusInfusion")]) > 0L)) {
    return(.no("a dose-splitting directive in the model"))
  }
  .model <- .rxLoadPrune(object, doConst = .mv$params, promoteLinSens = FALSE)
  .st <- rxode2::rxStateOde(.model)
  .get <- function(nm) get0(nm, envir = .model, inherits = FALSE)
  .one <- symengine::S("1")
  # rxFromSE() deparses its argument: hand it a bound symbol
  .fromSE <- function(e) {
    .e <- e
    rxode2::rxFromSE(.e)
  }
  .d <- function(e, p) symengine::D(e, .rxSEres(p))
  .dep <- function(e) {
    # the dirs the expression moves with
    if (!inherits(e, "Basic")) {
      return(character(0))
    }
    dirs[vapply(dirs, function(p) !.rxSEisZero(.d(e, p)), logical(1))]
  }
  .dose <- list()
  for (.c in .st) {
    .f <- .get(paste0("rx_f_", .c, "_"))
    .l <- .get(paste0("rx_lag_", .c, "_"))
    .dose[[.c]] <- list(f = .f, lag = .l, dF = .dep(.f), dL = .dep(.l))
  }
  # a modeled rate() / dur() that moves with an eta (an infusion: its window moves,
  # the tangent gets the net-zero input below)
  for (.c in .st) {
    for (.w in c("rate", "dur")) {
      .e <- .get(paste0("rx_", .w, "_", .c, "_"))
      if (inherits(.e, "Basic") && length(.dep(.e))) {
        .dose[[.c]]$rd <- list(w = .w, e = .e, dir = .dep(.e))
      }
    }
  }
  .act <- .st[vapply(
    .st,
    function(.c) length(.dose[[.c]]$dF) + length(.dose[[.c]]$dL) + length(.dose[[.c]]$rd) > 0L,
    logical(1)
  )]
  if (length(.act) == 0L) {
    return(list(lines = character(0), why = NULL))
  }
  if (kind == "bolus" && length(.act) == 1L && !length(.dose[[.act]]$dF) && !length(.dose[[.act]]$dL)) {
    # an eta only in a rate or duration does nothing to a bolus
    return(list(lines = character(0), why = NULL))
  }
  if (length(.act) > 1L) {
    return(.no("an eta in the bioavailability or lag of more than one compartment"))
  }
  if (!is.null(contracted) && kind == "infusion") {
    return(.no("an eta in the bioavailability, lag, rate or duration of an infusion (second order)"))
  }
  .c <- .act
  .x <- .dose[[.c]]
  .hasL <- length(.x$dL) > 0L
  # a rate()/dur() that moves with an eta, or a rate() with a modeled F, is not a scaled copy
  .rd <- character(0)
  for (.s in .st) {
    for (.w in c("rate", "dur")) {
      .e <- .get(paste0("rx_", .w, "_", .s, "_"))
      if (inherits(.e, "Basic")) .rd <- c(.rd, .w)
    }
  }
  if (kind == "infusion") {
    if (.hasL) {
      # start and stop of a FIXED infusion move together with the lag L: d/deta_k of
      # R 1[t0 + L, t0 + L + D) is -R L_k at the start and +R L_k at the stop: the
      # tangent state gets the start and the stop record as boluses (of the rate,
      # minus the rate) with f(T) = -L_k and the same lag (etTran turns the copies of
      # a rx_as_* state that declares alag() and f() into boluses)
      if (
        length(.x$dF) ||
          length(.x$rd) ||
          any(vapply(
            .st,
            function(.s) {
              inherits(.get(paste0("rx_rate_", .s, "_")), "Basic") ||
                inherits(.get(paste0("rx_dur_", .s, "_")), "Basic")
            },
            logical(1)
          ))
      ) {
        return(.no("an eta in the lag of an infusion together with a modeled F, rate or duration"))
      }
      .lines <- character(0)
      .tg <- character(0)
      for (.k in dirs) {
        .t <- tangent(.c, .k)
        if (is.na(.t)) {
          return(.no("a tangent state of the dose jump is not in the model"))
        }
        .lk <- .d(.x$lag, .k)
        if (.rxSEisZero(.lk)) {
          next
        }
        .tg <- c(.tg, .t)
        .lines <- c(.lines, sprintf("f(%s)=%s", .t, .fromSE(-.lk)), sprintf("alag(%s)=%s", .t, .fromSE(.x$lag)))
      }
      return(list(lines = c(sprintf("splitInfusion(%s)", paste(c(.c, .c, .tg), collapse = ", ")), .lines), why = NULL))
    }
  }
  if (
    kind == "infusion" &&
      length(.x$dF) &&
      !length(.x$rd) &&
      inherits(.x$lag, "Basic") &&
      !inherits(.get(paste0("rx_dur_", .c, "_")), "Basic")
  ) {
    # the copy would declare f() and alag() and no dur(), which etTrans takes for a lag tangent (start and stop boluses)
    return(.no("an eta in the bioavailability of a lagged infusion without a modeled duration"))
  }
  .F <- if (inherits(.x$f, "Basic")) .x$f else .one
  if (kind == "infusion" && length(.x$rd)) {
    if (.hasL) {
      return(.no("an eta in the bioavailability or lag and in the rate or duration of an infusion"))
    }
    if (inherits(.x$lag, "Basic")) {
      # the copies below declare no alag(): they would run on the unlagged window
      return(.no("an eta in the rate or duration of a lagged infusion"))
    }
    # input derivative of the modeled infusion R 1[ton, ton + F amt / R): d/deta_k = R_k
    # on the window (an infusion of the same window with amount F R_k / R) and, for the
    # moving stop, a bolus -F R_k amt / R at the stop (the net amount is 0); for a
    # modeled duration D: amount -F D_k / D over the same window D and the opposite
    # bolus at the stop.  The infusion copy of the tangent declares rate() AND dur():
    # the translated stop record of such a copy carries the stop bolus.
    .lines <- character(0)
    .tg <- character(0)
    for (.k in dirs) {
      .t <- tangent(.c, .k)
      if (is.na(.t)) {
        return(.no("a tangent state of the dose jump is not in the model"))
      }
      .ek <- .d(.x$rd$e, .k)
      if (!.rxSEisZero(.ek) && .k %in% .x$dF) {
        # the same eta in the bioavailability and in the rate or duration: the window is the source's, the copy
        # infuses at r_T over it and at the stop gets the bolus f(T) A less what it infused (f(T) = F_k).
        # A modeled rate: r_T = R_k (absolute).  A modeled duration D: F A / D on the window moves by
        # (A F_k - F A D_k / D) / D, so r_T = (F_k - F D_k / D) / D per unit amount.
        .Fk <- .d(.F, .k)
        .tg <- c(.tg, .t)
        .rT <- if (.x$rd$w == "rate") .ek else (.Fk - .F * .ek / .x$rd$e) / .x$rd$e
        .lines <- c(.lines, sprintf("f(%s)=%s", .t, .fromSE(.Fk)), sprintf("rate(%s)=%s", .t, .fromSE(.rT)))
        next
      }
      if (.rxSEisZero(.ek)) {
        # an eta in the bioavailability only: a modeled rate moves the stop with F (the copy is a bolus at the
        # stop, f() only, the window is the source's); a modeled duration keeps the window, so F scales the infusion
        if (.k %in% .x$dF) {
          .Fk <- .d(.F, .k)
          .tg <- c(.tg, .t)
          .lines <- c(.lines, sprintf("f(%s)=%s", .t, .fromSE(.Fk)))
          if (.x$rd$w == "dur") {
            .lines <- c(.lines, sprintf("dur(%s)=%s", .t, .fromSE(.x$rd$e)))
          }
        }
        next
      }
      .tg <- c(.tg, .t)
      if (.x$rd$w == "rate") {
        .lines <- c(
          .lines,
          sprintf("f(%s)=%s", .t, .fromSE(.F * .ek / .x$rd$e)),
          sprintf("rate(%s)=%s", .t, .fromSE(.ek)),
          sprintf("dur(%s)=1", .t)
        )
      } else {
        .lines <- c(
          .lines,
          sprintf("f(%s)=%s", .t, .fromSE(-.F * .ek / .x$rd$e)),
          sprintf("dur(%s)=%s", .t, .fromSE(.x$rd$e)),
          sprintf("rate(%s)=1", .t)
        )
      }
    }
    return(list(lines = c(sprintf("splitInfusion(%s)", paste(c(.c, .c, .tg), collapse = ", ")), .lines), why = NULL))
  }
  .J <- NULL
  if (.hasL) {
    invisible(rxode2::.rxJacobian(.model, c(.st, dirs)))
    .J <- lapply(.st, function(.j) {
      .e <- .get(paste0("rx__df_", .j, "_dy_", .c, "__"))
      if (is.null(.e)) symengine::S("0") else .e
    })
    names(.J) <- .st
    for (.j in .st) {
      for (.s in .st) {
        if (!.rxSEisZero(.d(.J[[.j]], .s))) {
          return(.no("an eta in the lag of a compartment whose Jacobian column moves with the states"))
        }
      }
    }
  }
  .lines <- character(0)
  .tg <- character(0)
  for (.k in dirs) {
    for (.j in .st) {
      .E <- if (length(.x$dF) && .j == .c) .d(.F, .k) else symengine::S("0")
      if (.hasL) {
        .E <- .E - .F * .d(.x$lag, .k) * .J[[.j]]
      }
      .E <- symengine::expand(.E)
      if (.rxSEisZero(.E)) {
        next
      }
      .t <- tangent(.j, .k)
      if (is.na(.t)) {
        return(.no("a tangent state of the dose jump is not in the model"))
      }
      .tg <- c(.tg, .t)
      .Es <- .fromSE(.E)
      .lines <- c(.lines, sprintf("f(%s)=%s", .t, .Es))
      if (inherits(.x$lag, "Basic")) {
        # the copy lands with the dose it differentiates: the same lag, also when the lag has no eta
        .lines <- c(.lines, sprintf("alag(%s)=%s", .t, .fromSE(.x$lag)))
      }
      for (.w in c("dur", "rate")) {
        .e <- .get(paste0("rx_", .w, "_", .c, "_"))
        # (a modeled rate: the copy declares f() only, its input is the bolus at the stop)
        if (kind == "infusion" && .w == "rate" && !.hasL && length(.x$dF) && !length(.x$dL)) {
          next
        }
        if (inherits(.e, "Basic")) .lines <- c(.lines, sprintf("%s(%s)=%s", .w, .t, .fromSE(.e)))
      }
    }
  }
  if (!is.null(contracted)) {
    .s2 <- .rxAdjointDoseContracted(.model, .st, .c, .x, .F, dirs, contracted, weight, covs)
    if (!is.null(.s2$why)) {
      return(.no(.s2$why))
    }
    .tg <- c(.tg, .s2$tg)
    .lines <- c(.lines, .s2$lines)
  }
  .dir <- if (kind == "bolus") "splitBolus" else "splitInfusion"
  list(lines = c(sprintf("%s(%s)", .dir, paste(c(.c, .c, .tg), collapse = ", ")), .lines), why = NULL)
}

## Second-order dose jump of the contracted states of a bolus.
##
## A bolus A into c with bioavailability F and lag L moves
## S_jkl = d2x_j/deta_k deta_l by A E_jkl, with J = df/dx, J_c its column c
## (constant in the states when L moves with an eta) and subscripts the eta
## derivatives:
##   E_jkl = [j == c] F_kl - F L_kl J_jc - L_k (F J_jc,l + F_l J_jc)
##           - L_l (F J_jc,k + F_k J_jc) + F L_k L_l (J J_c)_j.
## sigma_j = sum_kl W_kl S_jkl gets the copy f(sigma_j) = sum_kl W_kl E_jkl
## with the dose's own lag; the sweep reverses it like the tangents' copies.
## `weight(k, l)` names W_kl for k before l in `dirs` (off-diagonal entries
## count twice).  Under an eta in L, F, L, J_c and J J_c may not read the time
## or a covariate (`covs`): L is read at the dose record, the copy at arrival,
## and the jump has no time-derivative term.  Returns list(lines, tg, why).
.rxAdjointDoseContracted <- function(model, st, cmt, dose, bio, dirs, contracted, weight, covs = character(0)) {
  .no <- function(why) list(lines = character(0), tg = character(0), why = why)
  .get <- function(nm) get0(nm, envir = model, inherits = FALSE)
  .d <- function(e, p) symengine::D(e, .rxSEres(p))
  .zero <- symengine::S("0")
  .fromSE <- function(e) {
    .e <- e
    rxode2::rxFromSE(.e)
  }
  .L <- if (inherits(dose$lag, "Basic")) dose$lag else .zero
  .hasL <- length(dose$dL) > 0L
  .J <- NULL
  .JJ <- NULL
  if (.hasL) {
    # (the caller's .rxJacobian() bound rx__df_<j>_dy_<m>__ in the model)
    .jac <- function(.j, .m) {
      .e <- .get(paste0("rx__df_", .j, "_dy_", .m, "__"))
      if (is.null(.e)) .zero else .e
    }
    .J <- lapply(st, function(.j) .jac(.j, cmt))
    names(.J) <- st
    .JJ <- lapply(st, function(.j) {
      .e <- .zero
      for (.m in st) {
        .e <- .e + .jac(.j, .m) * .J[[.m]]
      }
      .e
    })
    names(.JJ) <- st
    for (.e in c(.J, .JJ, list(bio, .L))) {
      for (.v in c("t", "newind", covs)) {
        if (!.rxSEisZero(.d(.e, .v))) {
          return(.no(paste(
            "an eta in the lag of a bolus whose bioavailability, lag or Jacobian",
            "reads the time, newind or a covariate (second order)"
          )))
        }
      }
      for (.s in st) {
        if (!.rxSEisZero(.d(.e, .s))) {
          return(.no("an eta in the lag of a compartment whose Jacobian moves with the states (second order)"))
        }
      }
    }
  }
  .E <- function(.j, .k, .l) {
    .e <- if (.j == cmt) .d(.d(bio, .k), .l) else .zero
    if (.hasL) {
      .Lk <- .d(.L, .k)
      .Ll <- .d(.L, .l)
      .Jc <- .J[[.j]]
      .e <- .e -
        bio * .d(.Lk, .l) * .Jc -
        .Lk * (bio * .d(.Jc, .l) + .d(bio, .l) * .Jc) -
        .Ll * (bio * .d(.Jc, .k) + .d(bio, .k) * .Jc) +
        bio * .Lk * .Ll * .JJ[[.j]]
    }
    .e
  }
  .lines <- character(0)
  .tg <- character(0)
  .q <- length(dirs)
  for (.j in st) {
    .e <- .zero
    for (.b in seq_len(.q)) {
      for (.a in seq_len(.b)) {
        .ekl <- symengine::expand(.E(.j, dirs[.a], dirs[.b]))
        if (.rxSEisZero(.ekl)) {
          next
        }
        .w <- symengine::Symbol(.rxSEres(weight(dirs[.a], dirs[.b])))
        .e <- .e + (if (.a == .b) 1L else 2L) * .w * .ekl
      }
    }
    if (.rxSEisZero(.e)) {
      next
    }
    .t <- contracted(.j)
    if (is.na(.t)) {
      return(.no("a contracted state of the dose jump is not in the model"))
    }
    .tg <- c(.tg, .t)
    .lines <- c(.lines, sprintf("f(%s)=%s", .t, .fromSE(.e)))
    if (inherits(dose$lag, "Basic")) {
      .lines <- c(.lines, sprintf("alag(%s)=%s", .t, .fromSE(dose$lag)))
    }
    for (.w in c("dur", "rate")) {
      .r <- .get(paste0("rx_", .w, "_", cmt, "_"))
      if (inherits(.r, "Basic")) .lines <- c(.lines, sprintf("%s(%s)=%s", .w, .t, .fromSE(.r)))
    }
  }
  list(lines = .lines, tg = .tg, why = NULL)
}
