.adjFdSolve <- function(m, ev, p, method = "dop853", ...) {
  .r <- rxSolve(
    m,
    ev,
    params = p,
    method = method,
    atol = 1e-13,
    rtol = 1e-13,
    ssAtol = 1e-13,
    ssRtol = 1e-13,
    maxSS = 50000,
    ...
  )
  as.data.frame(.r)
}

# Central finite difference of rxSolve() for each parameter in `cs` at a relative
# step h0, named like the adjoint output (rx__sens_<state>_BY_<param>__): dop853
# (or `method`) with tight solver and steady-state tolerances; `...` goes to
# rxSolve().
.adjFdStep <- function(m, ev, p, cs, h0, method = "dop853", ...) {
  .ret <- list()
  for (.pn in cs) {
    .h <- max(abs(p[[.pn]]), 1) * h0
    .pu <- p
    .pd <- p
    .pu[.pn] <- .pu[.pn] + .h
    .pd[.pn] <- .pd[.pn] - .h
    .u <- .adjFdSolve(m, ev, .pu, method, ...)
    .d <- .adjFdSolve(m, ev, .pd, method, ...)
    for (.s in rxStateOde(m)) {
      .ret[[paste0("rx__sens_", .s, "_BY_", .pn, "__")]] <- (.u[[.s]] - .d[[.s]]) / (2 * .h)
    }
  }
  .ret
}

# The finite-difference reference for the adjoint tests: Richardson-extrapolated
# from relative steps of 1e-4 and 5e-5, which removes the O(h^2) error.  With
# delay() a solve at 1e-13 is still only good to 1e-10 or so of its size, which a
# difference divides by the step: the steps are 50 times longer there.
.adjFd <- function(txt, ev, p, cs = names(p), ...) {
  .m <- rxode2(txt)
  .h <- if (grepl("delay(", txt, fixed = TRUE)) 5e-3 else 1e-4
  .a <- .adjFdStep(.m, ev, p, cs, .h, ...)
  .b <- .adjFdStep(.m, ev, p, cs, .h / 2, ...)
  for (.n in names(.a)) {
    .a[[.n]] <- (4 * .b[[.n]] - .a[[.n]]) / 3
  }
  .a
}

# The central difference (order h^4) of y(p), a number or vector, for each parameter in `cs`
.adjFdOf <- function(y, p, cs = names(p), h = 1e-3) {
  .at <- function(n, d) {
    p[n] <- p[n] + d
    y(p)
  }
  sapply(cs, function(n) (8 * (.at(n, h) - .at(n, -h)) - (.at(n, 2 * h) - .at(n, -2 * h))) / (12 * h))
}

# adjoint (and `fwd`: forward) sensitivities against differences of the solve
.adjExpect <- function(
  txt,
  ev,
  p,
  me = c("liblsodaadj", "dop853s", "ros4s", "radauiia5s"),
  fwd = FALSE,
  tol = 1e-6,
  ...
) {
  .ref <- .adjFd(txt, ev, p, ...)
  .sc <- max(vapply(.ref, function(x) max(abs(x)), 0))
  .chk <- function(a, nm) {
    for (.n in names(.ref)) {
      expect_lt(max(abs(a[[.n]] - .ref[[.n]])) / .sc, tol, label = paste(nm, .n))
    }
  }
  for (.m in me) {
    .chk(
      rxSolveAdjointRk4(
        txt,
        ev,
        params = p,
        calcSens = names(p),
        method = .m,
        atol = 1e-10 * max(1, .sc / 100),
        rtol = 1e-10,
        ssAtol = 1e-12,
        ssRtol = 1e-12,
        maxSS = 50000,
        maxsteps = 500000L,
        hmin = if (.m == "rk4s") 0.001 else 0,
        ...
      ),
      .m
    )
  }
  if (fwd) {
    .chk(.adjFdSolve(rxode2(txt, calcSens = names(p)), ev, p, ...), "forward")
  }
}
