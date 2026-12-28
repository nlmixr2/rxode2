# Event sensitivities of delay() in f()/alag()/rate()/dur() against central
# differences (test-event-sens-delay-*2780.R)
# y2 starts empty and is only dosed, so its sensitivities come from the dose modifiers
.esDlBase <- "y(0)<-10\nd/dt(y) <- -k*y\nd/dt(y2) <- -0.1*y2\n"
.esDlPars <- c(k = 0.2, p = 0.5, l = 0.7, tau = 2)
.esDlSolve <- function(.m, .p, .ev, .method = "dop853") {
  # a value-only solve re-reads rate()/dur() at data records unless asked not to
  as.data.frame(rxSolve(
    .m,
    .p,
    .ev,
    method = .method,
    atol = 1e-12,
    rtol = 1e-12,
    cores = 1L,
    rateAtDoseTime = TRUE,
    durAtDoseTime = TRUE
  ))
}
.esDlCd <- function(.f, .p, .nm, .h = 1e-5) {
  .up <- .dn <- .p
  .up[.nm] <- .up[.nm] + .h
  .dn[.nm] <- .dn[.nm] - .h
  (.f(.up) - .f(.dn)) / (2 * .h)
}
.esDlExpectFirst <- function(.mod, .ev, .method = "dop853") {
  .nm <- intersect(names(.esDlPars), rxModelVars(.mod)$params)
  .p <- .esDlPars[.nm]
  expect_no_warning(.m <- rxode2(.mod, calcSens = .nm, calcJac = TRUE))
  expect_equal(.m$eventSens, "jump")
  .m0 <- rxode2(.mod)
  .s <- .esDlSolve(.m, .p, .ev, .method)
  for (.q in .nm) {
    .fd <- .esDlCd(function(.x) .esDlSolve(.m0, .x, .ev, .method)$y2, .p, .q)
    expect_gt(max(abs(.fd)), 1e-3)
    expect_equal(.s[[paste0("rx__sens_y2_BY_", .q, "__")]], .fd, tolerance = 1e-6, info = .q)
  }
}
.esDlBolus <- function() et(amt = 3, time = 5, cmt = "y2") |> et(c(4, 5.5, 6, 8, 12))
.esDlInf <- function(.rate) et(amt = 3, time = 5, cmt = "y2", rate = .rate) |> et(c(4, 5.2, 6, 8, 12))
