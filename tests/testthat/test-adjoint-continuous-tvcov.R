rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # Continuous adjoint: a time-varying covariate in the ODE of a swept theta (wcl), against the forward
  # sensitivities of the same solver.  A locf covariate changes at every record: at the end of an interval
  # the backward must read the interval's value, as the forward does, not the value of the record that ends it.
  .txt <- paste(
    "d/dt(depot) = -exp(lka)*depot",
    "d/dt(central) = exp(lka)*depot - exp(lcl)*(WT/70)^wcl/exp(lv)*central",
    sep = "\n"
  )
  .cs <- c("lka", "lcl", "lv", "wcl")
  .prm <- c(lka = log(1.2), lcl = log(3), lv = log(30), wcl = 0.75)
  .obs <- c(0.5, 1, 2, 4, 6, 8, 11, 13, 16, 24)
  .ev <- as.data.frame(et(amt = 100, cmt = "depot") |> et(.obs))
  .ev$id <- 1L
  .ev$WT <- 70 * (1 + 0.02 * .ev$time)
  .x <- .rxAdjointExpand(.txt, .cs, slots = FALSE, vjp = TRUE, jac = FALSE)
  .mod <- rxode2(.x$text)
  .st <- rxStateOde(rxode2(.txt))
  .vjp <- .rxAdjointVjpModel(.mod, .x$vjpText)
  .fwd <- rxode2(.txt, calcSens = .cs)
  set.seed(3)
  .cv <- list(matrix(rnorm(length(.obs) * length(.st)), length(.obs), length(.st)))
  .tol <- 1e-10

  .adj <- function(method, interp) {
    .rxContAdj(1)
    on.exit(.rxContAdj(0))
    suppressWarnings(suppressMessages(capture.output(
      .r <- .rxAdjointSeeded(
        .mod,
        .prm,
        .ev,
        .cv,
        .x$np,
        method = method,
        vjp = .vjp,
        atol = .tol,
        rtol = .tol,
        covsInterpolation = interp
      )
    )))
    .r
  }
  .fwdGrad <- function(method, interp) {
    .s <- as.data.frame(rxSolve(
      .fwd,
      .prm,
      .ev,
      method = method,
      atol = .tol,
      rtol = .tol,
      atolSens = .tol,
      rtolSens = .tol,
      covsInterpolation = interp
    ))
    vapply(
      .cs,
      function(p) {
        sum(vapply(
          seq_along(.st),
          function(j) sum(.cv[[1]][, j] * .s[[paste0("rx__sens_", .st[j], "_BY_", p, "__")]]),
          0
        ))
      },
      0
    )
  }

  for (.interp in c("locf", "linear")) {
    for (.m in c("dop853", "liblsoda", "sdirk43")) {
      # sdirk43 is compared with dop853's forward sensitivities
      .g <- .fwdGrad(if (.m == "sdirk43") "dop853" else .m, .interp)
      test_that(paste("continuous adjoint: time-varying covariate,", .interp, .m), {
        .r <- .adj(.m, .interp)
        expect_equal(.r$ok, 1L)
        expect_lt(max(abs(.r$grad - .g)) / max(abs(.g)), 1e-8)
      })
    }
  }

})
