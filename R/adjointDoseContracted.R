## Second-order dose jumps of the contracted states sigma = sum_kl W_kl d2x/deta_k deta_l
## of the seeded adjoint sweep, for .rxAdjointDoseTangents(contracted =).

## J_jm = df_j/dx_m read from the model (after .rxJacobian(); 0 when not bound)
.rxAdjointDoseJac <- function(model) {
  function(j, m) {
    .e <- get0(paste0("rx__df_", j, "_dy_", m, "__"), envir = model, inherits = FALSE)
    if (is.null(.e)) symengine::S("0") else .e
  }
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
  .d <- function(e, p) symengine::D(e, .rxSEres(p))
  .zero <- symengine::S("0")
  .L <- if (inherits(dose$lag, "Basic")) dose$lag else .zero
  .hasL <- length(dose$dL) > 0L
  .J <- NULL
  .JJ <- NULL
  if (.hasL) {
    .jac <- .rxAdjointDoseJac(model)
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
  .rxAdjointDoseContractedLines(model, st, cmt, dose, dirs, contracted, weight, .E)
}

## Second-order dose jump of the contracted states of a fixed infusion with an eta in its lag L.
##
## The start of the window moves S_jkl by R E_jkl and the stop by -R E_jkl
## (R the rate), E_jkl = -[j == c] L_kl + L_k L_l J_jc with J_c constant in the
## states, J_c and L free of the time and the covariates `covs`.  The copies
## declare f() = sum_kl W_kl E_jkl and the lag, which etTrans turns into a bolus at the start
## and the opposite one at the stop for a state named rx_sg_*.  Returns list(lines, tg, why).
.rxAdjointDoseContractedLagInf <- function(model, st, cmt, dose, dirs, contracted, weight, covs = character(0)) {
  .no <- function(why) list(lines = character(0), tg = character(0), why = why)
  .d <- function(e, p) symengine::D(e, .rxSEres(p))
  invisible(rxode2::.rxJacobian(model, c(st, dirs)))
  .jac <- .rxAdjointDoseJac(model)
  .J <- lapply(st, function(.j) .jac(.j, cmt))
  names(.J) <- st
  for (.e in c(.J, list(dose$lag))) {
    for (.v in c("t", "newind", covs)) {
      if (!.rxSEisZero(.d(.e, .v))) {
        return(.no(
          "an eta in the lag of an infusion whose lag or Jacobian reads the time, newind or a covariate (second order)"
        ))
      }
    }
    for (.s in st) {
      if (!.rxSEisZero(.d(.e, .s))) {
        return(.no(
          "an eta in the lag of an infusion into a compartment whose Jacobian moves with the states (second order)"
        ))
      }
    }
  }
  .E <- function(.j, .k, .l) {
    .Lk <- .d(dose$lag, .k)
    .e <- .Lk * .d(dose$lag, .l) * .J[[.j]]
    if (.j == cmt) {
      .e <- .e - .d(.Lk, .l)
    }
    .e
  }
  .r <- .rxAdjointDoseContractedLines(model, st, cmt, dose, dirs, contracted, weight, .E)
  if (is.null(.r$why) && !all(startsWith(.r$tg, "rx_sg_"))) {
    return(.no("a contracted state of an infusion's dose jump not named rx_sg_*"))
  }
  .r
}

## The contracted copies sigma_j <- f() = sum_kl W_kl E(j, k, l), with the dose's lag (and its modeled
## rate() / dur()); a copy only for a nonzero sum.  Returns list(lines, tg, why).
.rxAdjointDoseContractedLines <- function(model, st, cmt, dose, dirs, contracted, weight, E) {
  .get <- function(nm) .rxSEfollow(model, get0(nm, envir = model, inherits = FALSE), by = .rxSEres(c(st, dirs)))
  .zero <- symengine::S("0")
  .fromSE <- function(e) {
    .e <- e
    .rxEventSensFromSE(.e)
  }
  .lines <- character(0)
  .tg <- character(0)
  .q <- length(dirs)
  for (.j in st) {
    .e <- .zero
    for (.b in seq_len(.q)) {
      for (.a in seq_len(.b)) {
        .ekl <- symengine::expand(E(.j, dirs[.a], dirs[.b]))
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
      return(list(
        lines = character(0),
        tg = character(0),
        why = "a contracted state of the dose jump is not in the model"
      ))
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
