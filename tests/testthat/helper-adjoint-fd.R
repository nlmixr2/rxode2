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

# The continuous seeded adjoint of a depot / center model with two etas (registered pair directions, the lean
# FOCE / FOCEI layout z = (x, S)) for the event table ev: the result of .rxAdjointSeeded plus nMsg, the number of
# "continuous adjoint" messages (declines) it printed; `...` goes to the solve.
.adjPairTxt <- paste(
  c(
    "param(tka, tcl, tv, etaka, etacl)",
    "d/dt(depot) = -exp(tka+etaka)*depot",
    "d/dt(center) = exp(tka+etaka)*depot - exp(tcl+etacl-tv)*center",
    "d/dt(s_depot_1) = -exp(tka+etaka)*(s_depot_1 + depot)",
    "d/dt(s_depot_2) = -exp(tka+etaka)*s_depot_2",
    "d/dt(s_center_1) = exp(tka+etaka)*(s_depot_1 + depot) - exp(tcl+etacl-tv)*s_center_1",
    "d/dt(s_center_2) = exp(tka+etaka)*s_depot_2 - exp(tcl+etacl-tv)*(s_center_2 + center)"
  ),
  collapse = "\n"
)
.adjPairSeeded <- function(ev, method, tol, ...) {
  .x <- .rxAdjointExpand(
    .adjPairTxt,
    c("etaka", "etacl", "tka"),
    slots = FALSE,
    vjp = TRUE,
    jac = FALSE,
    hvp = c("etaka", "etacl"),
    hess = TRUE
  )
  .m <- rxode2(.x$text)
  .tan <- matrix(-1L, 2L, .x$ns)
  for (l in 1:2) {
    for (c in 1:2) {
      .tan[l, c] <- match(sprintf("s_%s_%d", c("depot", "center")[c], l), .x$st) - 1L
    }
  }
  .v <- .rxAdjointVjpModel(.m, .x$vjpText)
  .px <- if (!is.null(.x$pairXText)) .rxAdjointVjpModel(.m, .x$pairXText)
  .nO <- sum(as.data.frame(ev)$evid == 0)
  set.seed(3)
  .cv <- cbind(matrix(rnorm(2 * .nO), .nO, 2), matrix(0, .nO, .x$ns - 2))
  .msgs <- character(0)
  .rxContAdj(1)
  on.exit(.rxContAdj(0))
  .o1 <- capture.output(
    .o2 <- capture.output(
      .r <- withCallingHandlers(
        .rxAdjointSeeded(
          .m,
          c(tka = 1.2, tcl = 0.5, tv = 3, etaka = 0.3, etacl = 0.1),
          ev,
          .cv,
          .x$np,
          vjp = .v,
          method = method,
          atol = tol,
          rtol = tol,
          pairs = list(tan = .tan, par = 0:1, hess = TRUE),
          vjpPairX = .px,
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
  c(.r, list(nMsg = sum(grepl("continuous adjoint", c(.msgs, .o1, .o2)))))
}
