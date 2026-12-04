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
# from relative steps of 1e-4 and 5e-5, which removes the O(h^2) error.
.adjFd <- function(txt, ev, p, cs = names(p), ...) {
  .m <- rxode2(txt)
  .a <- .adjFdStep(.m, ev, p, cs, 1e-4, ...)
  .b <- .adjFdStep(.m, ev, p, cs, 5e-5, ...)
  for (.n in names(.a)) {
    .a[[.n]] <- (4 * .b[[.n]] - .a[[.n]]) / 3
  }
  .a
}

# The continuous seeded adjoint (.rxAdjointSeeded with .rxContAdj(1)) of one subject with a
# random cover against the Richardson finite difference of the plain solve: list(ok, rel =
# largest error relative to the largest component, msgs = warnings and printed messages).
# fd = FALSE skips the finite differences (rel is NA: a subject the engine declines).
# `...` goes to the finite-difference solves and to the seeded solve (covsInterpolation).
.adjSeededVsFd <- function(txt, cs, prm, ev, method = "dop853", tol = 1e-10, fd = TRUE, ...) {
  .x <- .rxAdjointExpand(txt, cs, slots = FALSE, vjp = TRUE, jac = FALSE)
  .mod <- rxode2(.x$text)
  .st <- rxStateOde(rxode2(txt))
  .ev <- as.data.frame(ev)
  if (is.null(.ev$id)) {
    .ev$id <- 1L
  }
  .no <- sum(.ev$evid == 0)
  set.seed(3)
  .cv <- matrix(rnorm(.no * length(.st)), .no)
  .fdg <- NA_real_
  if (fd) {
    .f <- .adjFd(txt, .ev, prm, cs, ...)
    .fdg <- vapply(
      cs,
      function(p) {
        sum(vapply(
          seq_along(.st),
          function(j) sum(.cv[, j] * .f[[paste0("rx__sens_", .st[j], "_BY_", p, "__")]][seq_len(.no)]),
          0
        ))
      },
      0
    )
  }
  .rxContAdj(1)
  on.exit(.rxContAdj(0))
  .msgs <- character(0)
  .o2 <- capture.output(
    .o1 <- capture.output(
      .r <- withCallingHandlers(
        .rxAdjointSeeded(
          .mod,
          prm,
          .ev,
          list(.cv),
          .x$np,
          method = method,
          vjp = .rxAdjointVjpModel(.mod, .x$vjpText),
          atol = tol,
          rtol = tol,
          ...
        ),
        warning = function(w) {
          .msgs <<- c(.msgs, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      ),
      type = "output"
    ),
    type = "message"
  )
  list(ok = .r$ok, rel = max(abs(.r$grad - .fdg)) / max(abs(.fdg)), msgs = c(.msgs, .o1, .o2))
}
