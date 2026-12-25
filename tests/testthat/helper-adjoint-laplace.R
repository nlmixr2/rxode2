# The contracted second-order (Laplace) system of nlmixr2est's exact outer Hessian, as model text:
# E = (x, S = dx/deta, sigma = sum_kl W_kl d2x/deta_k deta_l), W the symmetric parameters w<k><l> (k <= l),
# and the tangents of E along every eta (`tText`).  `f`: named right-hand sides of x; `theta`: the other
# parameters.  States: x, s_<x>_<eta>, g_<x>; tangents t_<E>_<eta>.
.adjLaplaceS <- function(c, e) sprintf("s_%s_%s", c, e)
.adjLaplaceT <- function(v, e) sprintf("t_%s_%s", v, e)
# the forward sensitivity of v along the etas given (rxode2's calcSens/calcSens2 name)
.adjLaplaceSens <- function(v, ...) paste0("rx__sens_", v, "_BY_", paste(c(...), collapse = "_BY_"), "__")

.adjLaplaceDp <- function(e) paste(deparse(e, width.cutoff = 500L), collapse = "")

# d/dt S along eta e for state c: df/de + sum_j df/dx_j s_j_e
.adjLaplaceSRhs <- function(ex, st, c, e) {
  .t <- .adjLaplaceDp(D(ex[[c]], e))
  for (.j in st) {
    .t <- sprintf("%s + (%s)*%s", .t, .adjLaplaceDp(D(ex[[c]], .j)), .adjLaplaceS(.j, e))
  }
  .t
}

# d/dt sigma for state c: sum_kl W_kl D2 f_c[z_k, z_l] + f_x sigma, z_k = (s_._k, e_k)
.adjLaplaceSigmaRhs <- function(ex, st, eta, w, c) {
  .tx <- function(v, e) {
    if (v %in% st) {
      .adjLaplaceS(v, e)
    } else if (v == e) {
      "1"
    } else {
      "0"
    }
  }
  .t <- "0"
  for (.k in seq_along(eta)) {
    for (.l in seq_along(eta)) {
      for (.u in c(st, eta)) {
        for (.r in c(st, eta)) {
          .d2 <- D(D(ex[[c]], .u), .r)
          .wa <- .tx(.u, eta[.k])
          .wb <- .tx(.r, eta[.l])
          if (!identical(.d2, 0) && .wa != "0" && .wb != "0") {
            .t <- sprintf("%s + %s*(%s)*(%s)*(%s)", .t, w[.k, .l], .adjLaplaceDp(.d2), .wa, .wb)
          }
        }
      }
    }
  }
  for (.j in st) {
    .t <- sprintf("%s + (%s)*g_%s", .t, .adjLaplaceDp(D(ex[[c]], .j)), .j)
  }
  .t
}

# d/dt of the tangent of E state v along eta e: dr/de + sum_j dr/dE_j t_j_e
.adjLaplaceTRhs <- function(rhs, en, v, e) {
  .r <- str2lang(rhs[[v]])
  .t <- .adjLaplaceDp(D(.r, e))
  for (.j in en) {
    .dj <- D(.r, .j)
    if (!identical(.dj, 0)) .t <- sprintf("%s + (%s)*%s", .t, .adjLaplaceDp(.dj), .adjLaplaceT(.j, e))
  }
  .t
}

.adjLaplaceSystem <- function(f, eta, theta) {
  .st <- names(f)
  .ex <- lapply(f, str2lang)
  .w <- outer(seq_along(eta), seq_along(eta), function(k, l) sprintf("w%d%d", pmin(k, l), pmax(k, l)))
  .en <- c(.st, vapply(eta, function(.e) .adjLaplaceS(.st, .e), character(length(.st))), sprintf("g_%s", .st))
  .rhs <- c(
    f,
    unlist(lapply(eta, function(.e) vapply(.st, function(.c) .adjLaplaceSRhs(.ex, .st, .c, .e), ""))),
    vapply(.st, function(.c) .adjLaplaceSigmaRhs(.ex, .st, eta, .w, .c), "")
  )
  names(.rhs) <- .en
  .prm <- sprintf("param(%s)", paste(c(theta, eta, unique(.w[upper.tri(.w, diag = TRUE)])), collapse = ", "))
  .tText <- unlist(lapply(eta, function(.e) {
    vapply(.en, function(.v) sprintf("d/dt(%s) = %s", .adjLaplaceT(.v, .e), .adjLaplaceTRhs(.rhs, .en, .v, .e)), "")
  }))
  list(
    st = .st,
    en = .en,
    eText = paste(c(.prm, sprintf("d/dt(%s) = %s", .en, .rhs)), collapse = "\n"),
    tText = .tText
  )
}
