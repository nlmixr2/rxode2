## Second-order dose jumps of the contracted states sigma = sum_kl W_kl d2x/deta_k deta_l
## of the seeded adjoint sweep, for .rxAdjointDoseTangents(contracted =).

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
