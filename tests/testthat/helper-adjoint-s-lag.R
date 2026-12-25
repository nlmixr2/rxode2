# The one-step `s` adjoint methods, and their comparison with differences (.adjExpect(), helper-adjoint-fd.R)
.adjSMethods <- c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s")
.adjSExpect <- function(txt, ev, p, meth = .adjSMethods, tol = 1e-6) .adjExpect(txt, ev, p, meth, tol = tol)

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
