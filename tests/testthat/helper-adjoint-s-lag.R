# The one-step `s` adjoint methods, and their comparison with the finite-difference reference (.adjFd, helper-adjoint-fd.R)
.adjSMethods <- c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s")
.adjSExpect <- function(txt, ev, p, meth = .adjSMethods, tol = 1e-6) {
  .ref <- .adjFd(txt, ev, p)
  .sc <- max(vapply(.ref, function(x) max(abs(x)), 0))
  for (.m in meth) {
    .a <- rxSolveAdjointRk4(
      txt,
      ev,
      params = p,
      calcSens = names(p),
      method = .m,
      atol = 1e-10,
      rtol = 1e-10,
      ssAtol = 1e-12,
      ssRtol = 1e-12,
      maxSS = 50000,
      hmin = if (.m == "rk4s") 0.001 else 0
    )
    expect_equal(nrow(.a), length(.ref[[1]]), label = .m)
    for (.n in names(.ref)) {
      expect_lt(max(abs(.a[[.n]] - .ref[[.n]])) / .sc, tol, label = paste(.m, .n))
    }
  }
}

# a lagged steady-state dose the one-step methods do not reverse stops the solve with a named reason
.adjSRefused <- function(txt, ev, p) {
  .out <- utils::capture.output(
    expect_error(
      suppressWarnings(rxSolveAdjointRk4(txt, ev, params = p, calcSens = names(p), method = "rk4s")),
      "could not solve"
    )
  )
  expect_true(any(grepl("steady-state dose into a compartment with a lag time", .out)))
}
