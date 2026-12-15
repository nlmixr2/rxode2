# cvodesadj and abs reverse each recorded piece with the compartments' on
# flags and the dose history it was integrated with, and a compartment-off
# record cuts that compartment's costate (#2252): shared pieces of
# test-adjoint-cvodes-abs-records.R and test-adjoint-cvodes-abs-dose-history.R,
# checked against central differences of the plain solve (helper-adjoint-fd.R).
.caTwo <- "
d/dt(central) <- -(cl/v)*central - (q/v)*central + (q/vp)*periph
d/dt(periph) <- (q/v)*central - (q/vp)*periph"
.caP2 <- c(cl = 1.1, v = 5, q = 0.8, vp = 7)
.caObs <- c(0.5, 1, 2, 3, 4, 5, 6, 8, 10, 12)
.caRec <- function(e, t, cmt) e |> et(time = t, amt = 0, evid = 2, cmt = cmt)
.caMeths <- c("cvodesadj", "abs")
.caExpectFd <- function(txt, ev, p, tol = 1e-6) {
  .ref <- .adjFd(txt, ev, p)
  .sc <- max(vapply(.ref, function(x) max(abs(x)), 0))
  for (.m in .caMeths) {
    .a <- rxSolveAdjointRk4(
      txt,
      ev,
      params = p,
      calcSens = names(p),
      method = .m,
      atol = 1e-10,
      rtol = 1e-10
    )
    expect_equal(nrow(.a), length(.ref[[1]]), label = .m)
    for (.n in names(.ref)) {
      expect_lt(
        max(abs(.a[[.n]] - .ref[[.n]])) / .sc,
        tol,
        label = paste(.m, .n)
      )
    }
  }
}
.caExpectRefused <- function(expr, label = NULL) {
  .out <- utils::capture.output(
    .err <- tryCatch(suppressWarnings(expr), error = function(e) e)
  )
  expect_s3_class(.err, "error")
  expect_match(conditionMessage(.err), "could not solve", label = label)
  expect_true(
    any(grepl("cannot reverse a record", .out, fixed = TRUE)),
    label = label
  )
}
