rxTest({
  # rxode2lincmt drops what it kept of a subject when the number of its solve changes
  test_that("every method numbers a subject's solves, once per solve and never 0", {
    skip_on_cran()
    skip_if_not_installed("Rcpp")
    .inc <- function(p) paste0("-I", system.file("include", package = p))
    withr::local_envvar(c(PKG_CPPFLAGS = paste(.inc("rxode2"), .inc("lotri"), .inc("RcppArmadillo"))))
    Rcpp::sourceCpp(testthat::test_path("solve-no.cpp"), env = environment(), verbose = FALSE)
    m <- rxode2("d/dt(depot) = -ka * depot\nd/dt(central) = ka * depot - k * central")
    # one record, and a reset as the second one: what the state of the solve does not show
    .evs <- list(et(amt = 100, ss = 1, ii = 12) |> et(1, evid = 3) |> et(2), et(0))
    for (.meth in c("liblsoda", "lsoda", "dop853", "rk4s", "ros4", "ck54", "cvode", "indLin", "euler", "abm")) {
      for (.ev in .evs) {
        # rxSolve() starts with new subjects, whose number is 0 before the solve
        rxSolve(m, c(ka = 1, k = 0.2), .ev, method = .meth, cores = 1L, returnType = "data.frame")
        expect_equal(solveNo(.rxode2ptrs()), 1, info = .meth)
      }
    }
  })
})
