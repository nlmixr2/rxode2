## Shared by test-event-sens-covariate-*.R: forward event sensitivities of a
## modeled f() reading a time-varying covariate, against central differences.

# every interpolation a covariate can have
.esCovInterp <- c("locf", "nocb", "linear", "spline", "pchip")

# a WT that changes at every record, curved so spline/pchip differ from linear
.esCovWt <- function(time) 70 + 3 * time + 0.2 * time^2

# Richardson-extrapolated central difference of column `col` of solve(pp) in
# parameter q (step h)
.esCovFd <- function(solve, p, col, q, h = 1e-3) {
  .d <- function(hh) {
    .a <- p
    .b <- p
    .a[q] <- .a[q] + hh
    .b[q] <- .b[q] - hh
    (solve(.a)[[col]] - solve(.b)[[col]]) / (2 * hh)
  }
  (4 * .d(h / 2) - .d(h)) / 3
}

# max relative error of the first-order sensitivities of `state` to `cs` from
# model `txt` against the differences of the plain model; `...` goes to rxSolve()
.esCovFirst <- function(txt, ev, p, cs, obs, state = "central", h = 1e-3, ...) {
  .plain <- rxode2(txt)
  .fwd <- rxode2(txt, calcSens = cs)
  .sl <- function(m, pp, ...) {
    .s <- as.data.frame(rxSolve(m, pp, ev, atol = 1e-13, rtol = 1e-13, ...))
    .s[.s$time %in% obs, ]
  }
  .x <- list(...)
  .s <- do.call(.sl, c(list(.fwd, p, atolSens = 1e-13, rtolSens = 1e-13), .x))
  vapply(
    cs,
    function(.n) {
      .r <- .esCovFd(function(pp) do.call(.sl, c(list(.plain, pp), .x)), p, state, .n, h)
      max(abs(.s[[paste0("rx__sens_", state, "_BY_", .n, "__")]] - .r)) / max(abs(.r))
    },
    numeric(1)
  )
}

# sensitivity column name rx__sens_<state>_BY_<p>_BY_..__
.esCovNm <- function(...) {
  .a <- c(...)
  paste0("rx__sens_", .a[1], "_BY_", paste(.a[-1], collapse = "_BY_"), "__")
}

# max relative error of the second (third) order sensitivities of central
# against differences of the first (second) order ones; `...` goes to rxSolve()
.esCovHigher <- function(txt, ev, p, cs, obs, ...) {
  .m1 <- rxode2(txt, calcSens = cs)
  .m2 <- rxode2(txt, calcSens = cs, calcSens2 = cs)
  .m3 <- rxode2(txt, calcSens = cs, calcSens2 = cs, calcSens3 = cs)
  .sl <- function(m, pp) {
    .s <- as.data.frame(rxSolve(m, pp, ev, atol = 1e-13, rtol = 1e-13, atolSens = 1e-13, rtolSens = 1e-13, ...))
    .s[.s$time %in% obs, ]
  }
  .s2 <- .sl(.m2, p)
  .s3 <- .sl(.m3, p)
  .w <- c(second = 0, third = 0, n2 = 0, n3 = 0)
  for (.p in cs) {
    for (.q in cs) {
      .col <- .esCovNm("central", .p, .q)
      if (.col %in% names(.s2)) {
        .r <- .esCovFd(function(pp) .sl(.m1, pp), p, .esCovNm("central", .p), .q)
        .w["second"] <- max(.w["second"], max(abs(.s2[[.col]] - .r)) / max(abs(.r), 1e-8))
        .w["n2"] <- .w["n2"] + 1
      }
      for (.r3 in cs) {
        .col <- .esCovNm("central", .p, .q, .r3)
        if (.col %in% names(.s3)) {
          .r <- .esCovFd(function(pp) .sl(.m2, pp), p, .esCovNm("central", .p, .q), .r3)
          .w["third"] <- max(.w["third"], max(abs(.s3[[.col]] - .r)) / max(abs(.r), 1e-8))
          .w["n3"] <- .w["n3"] + 1
        }
      }
    }
  }
  .w
}
