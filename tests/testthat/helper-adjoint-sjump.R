# Richardson-extrapolated central differences of J along each of cs (steps h and 2h)
.adjCd <- function(J, p, cs = names(p), h = 5e-4) {
  vapply(
    cs,
    function(k) {
      .d <- function(h) {
        .pp <- p
        .pp[[k]] <- .pp[[k]] + h
        .jp <- J(.pp)
        .pp[[k]] <- p[[k]] - h
        (.jp - J(.pp)) / (2 * h)
      }
      (4 * .d(h) - .d(2 * h)) / 3
    },
    0
  )
}
# S-jump models: x = (depot, center) with F(h), lag(h) on depot (mod: further modifier lines)
# and its slice tangents s_<state>_<dir> as base states; .sens(nm, sx) the tangent equations
# (tangent of j along a read as sx(j, a))
.adjSj <- function(dirs, th, mod = character(0)) {
  .S <- symengine::S
  .D <- symengine::D
  .st <- c("depot", "center")
  .rhs <- list(depot = "-exp(tka)*depot", center = "exp(tka)*depot - exp(tcl+ecl)*center/(km+center)")
  .Fe <- "exp(tf+eF)/(1+exp(tf+eF))"
  .Le <- "exp(tlag+eL)*(1+eL^2)"
  .sa <- function(i, a) sprintf("s_%s_%s", i, a)
  .sens <- function(nm, sx) {
    unlist(lapply(dirs, function(a) {
      vapply(
        .st,
        function(i) {
          e <- .S(.rhs[[i]])
          o <- .D(e, .S(a))
          for (j in .st) {
            o <- o + .D(e, .S(j)) * .S(sx(j, a))
          }
          sprintf("d/dt(%s) = %s", nm(i, a), as.character(o))
        },
        ""
      )
    }))
  }
  .ode <- c(sprintf("d/dt(%s) = %s", .st, unlist(.rhs)), .sens(.sa, .sa))
  .par <- sprintf("param(%s)", paste(c(th, dirs), collapse = ", "))
  list(
    .st = .st,
    .rhs = .rhs,
    .Fe = .Fe,
    .Le = .Le,
    .sa = .sa,
    .sens = .sens,
    .ode = .ode,
    .par = .par,
    .cs = c(th, dirs),
    .base = c(.st, as.vector(outer(.st, dirs, .sa))),
    .txt = paste(c(.par, .ode, sprintf("f(depot) = %s", .Fe), sprintf("alag(depot) = %s", .Le), mod), collapse = "\n")
  )
}
# its expansion, a seed-7 cover of nObs rows and the slice pair set (.pk)
.adjSjBuild <- function(G, dirs, nObs, txt = G$.txt) {
  set.seed(7)
  .cov <- matrix(rnorm(nObs * length(G$.base)), nObs, length(G$.base))
  .x <- .rxAdjointExpand(rxode2(txt), G$.cs, slots = FALSE, vjp = TRUE, jac = FALSE, hvp = dirs)
  .m <- rxode2(.x$text)
  # the dense F_X / F_p lhs liblsodaadj transposes
  .mL <- rxode2(.rxAdjointExpand(rxode2(txt), G$.cs, slots = FALSE, vjp = TRUE, jac = TRUE, hvp = dirs)$text)
  .nd <- length(dirs)
  .tan <- matrix(-1L, .nd, length(G$.base))
  for (a in seq_len(.nd)) {
    for (c in seq_along(G$.st)) {
      .tan[a, c] <- match(G$.sa(G$.st[c], dirs[a]), G$.base) - 1L
    }
  }
  list(
    .cov = .cov,
    .x = .x,
    .m = .m,
    .mL = .mL,
    .v = .rxAdjointVjpModel(.m, .x$vjpText),
    .nd = .nd,
    .tan = .tan,
    .pk = list(tan = .tan, par = seq_len(.nd) - 1L, nRec = length(G$.base), kind = integer(.nd))
  )
}
