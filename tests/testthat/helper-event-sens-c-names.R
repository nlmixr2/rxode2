# Helpers of test-event-sens-c-names.R and test-event-sens-history.R
.esCnAmt <- function(m, par) {
  as.data.frame(rxSolve(
    m,
    par,
    et(amt = 1) |> et(c(1, 3)),
    atol = 1e-12,
    rtol = 1e-12,
    atolSens = 1e-12,
    rtolSens = 1e-12
  ))
}
# sensitivity of the bolus amount of `a` against a central difference
.esCnCheck <- function(mod, par, p, h = 1e-5 * par[[p]]) {
  .m <- rxode2(mod, calcSens = p)
  .v <- function(d) {
    par[p] <- par[p] + d
    .esCnAmt(.m, par)$a[1]
  }
  expect_equal(
    .esCnAmt(.m, par)[[paste0("rx__sens_a_BY_", p, "__")]][1],
    (.v(h) - .v(-h)) / (2 * h),
    tolerance = 1e-5,
    info = mod
  )
}

# the derivative of the f() of `mod` to k, as .rxEventSensDerivs() takes it
.esCnDF <- function(mod) {
  .state <- .rxSEstate
  .old <- .state$parHistD
  .state$parHistD <- TRUE
  on.exit(.state$parHistD <- .old)
  .s <- .rxLoadPrune(rxode2(mod), doConst = FALSE)
  .sym <- .rxSEfollow(.s, get("rx_f_a_", envir = .s), by = c("k", "a"))
  eval(parse(text = .rxEventSensDExpr(.s, .sym, "k", "a")), list(k = 2.1, trunc = trunc))
}
