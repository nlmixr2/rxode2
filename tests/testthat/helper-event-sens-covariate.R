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
  .plain <- .esCovModel(txt, character(0), 0L)
  .fwd <- .esCovModel(txt, cs, 1L)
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

# the model of `txt` with sensitivities to `cs` up to order `ord` (0: none),
# built once per session: building the symbolic sensitivities, not the solve,
# is what a test spends its time on
.esCovModels <- new.env(parent = emptyenv())
.esCovModel <- function(txt, cs, ord) {
  .key <- paste(txt, paste(cs, collapse = ","), ord, sep = "\r")
  .m <- .esCovModels[[.key]]
  if (is.null(.m)) {
    .m <- switch(
      ord + 1L,
      rxode2(txt),
      rxode2(txt, calcSens = cs),
      rxode2(txt, calcSens = cs, calcSens2 = cs),
      rxode2(txt, calcSens = cs, calcSens2 = cs, calcSens3 = cs)
    )
    assign(.key, .m, envir = .esCovModels)
  }
  .m
}

# Richardson-extrapolated central difference of every column of solve(pp) in
# parameter q: each perturbed solve serves all of its columns
.esCovFdAll <- function(solve, p, q, h = 1e-3) {
  .d <- function(hh) {
    .a <- p
    .b <- p
    .a[q] <- .a[q] + hh
    .b[q] <- .b[q] - hh
    .u <- solve(.a)
    .l <- solve(.b)
    .n <- names(.u)[vapply(.u, is.numeric, logical(1))]
    lapply(stats::setNames(.n, .n), function(.c) (.u[[.c]] - .l[[.c]]) / (2 * hh))
  }
  .full <- .d(h)
  .half <- .d(h / 2)
  lapply(stats::setNames(names(.full), names(.full)), function(.c) (4 * .half[[.c]] - .full[[.c]]) / 3)
}

# max relative error of the second (third) order sensitivities of central
# against differences of the first (second) order ones; `...` goes to rxSolve()
.esCovHigher <- function(txt, ev, p, cs, obs, ...) {
  .m1 <- .esCovModel(txt, cs, 1L)
  .m2 <- .esCovModel(txt, cs, 2L)
  .m3 <- .esCovModel(txt, cs, 3L)
  .sl <- function(m, pp) {
    .s <- as.data.frame(rxSolve(m, pp, ev, atol = 1e-13, rtol = 1e-13, atolSens = 1e-13, rtolSens = 1e-13, ...))
    .s[.s$time %in% obs, ]
  }
  .s2 <- .sl(.m2, p)
  .s3 <- .sl(.m3, p)
  .w <- c(second = 0, third = 0, n2 = 0, n3 = 0)
  .err <- function(a, r) max(abs(a - r)) / max(abs(r), 1e-8)
  for (.q in cs) {
    .d1 <- .esCovFdAll(function(pp) .sl(.m1, pp), p, .q)
    .d2 <- .esCovFdAll(function(pp) .sl(.m2, pp), p, .q)
    for (.p in cs) {
      .col <- .esCovNm("central", .p, .q)
      if (.col %in% names(.s2)) {
        .w["second"] <- max(.w["second"], .err(.s2[[.col]], .d1[[.esCovNm("central", .p)]]))
        .w["n2"] <- .w["n2"] + 1
      }
      for (.r in cs) {
        .col <- .esCovNm("central", .r, .p, .q)
        if (.col %in% names(.s3)) {
          .w["third"] <- max(.w["third"], .err(.s3[[.col]], .d2[[.esCovNm("central", .r, .p)]]))
          .w["n3"] <- .w["n3"] + 1
        }
      }
    }
  }
  .w
}
