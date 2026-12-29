# The one-step dose-test harness (test-adjoint-dose-onestep.R): the base model with a dose modifier, its expansion, and
# the seeded gradient checked against 4th order central differences of the plain model.
.base4 <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl-lv)*central"
.p04 <- c(lka = log(1.2), lcl = log(3), lv = log(30))
.mk4 <- function(extra, cs, p, stiff = FALSE) {
  .txt <- paste0(.base4, extra)
  .x <- .rxAdjointExpand(.txt, cs, slots = FALSE, stiff = stiff)
  .m <- rxode2(.x$text)
  .jm <- .rxAdjointVjpModel(.m, .x$jacComp$text)
  list(
    txt = .txt,
    cs = cs,
    p = p,
    x = .x,
    m = .m,
    plain = rxode2(.txt),
    jl = list(model = .jm, row = .x$jacComp$row, col = .x$jacComp$col, val = .x$jacComp$val)
  )
}
.fd4 <- function(S, ev, cv, obs) {
  .f <- function(p) {
    .s <- as.data.frame(rxSolve(
      S$plain,
      p,
      ev,
      atol = 1e-13,
      rtol = 1e-13,
      ssAtol = 1e-13,
      ssRtol = 1e-13,
      maxSS = 100000L
    ))
    .s <- .s[.s$time %in% obs, ]
    sum(cv * as.matrix(.s[, c("depot", "central")]))
  }
  vapply(
    S$cs,
    function(n) {
      .h <- 1e-4 * max(1, abs(S$p[[n]]))
      .d <- function(h) {
        .a <- S$p
        .b <- S$p
        .a[n] <- .a[n] + h
        .b[n] <- .b[n] - h
        (.f(.a) - .f(.b)) / (2 * h)
      }
      (4 * .d(.h / 2) - .d(.h)) / 3
    },
    numeric(1)
  )
}
# every parameter column against the central differences, on data that really activates the modifier
.check4 <- function(S, ev, tol = 1e-6, active = NULL, method = "liblsodaadj") {
  .ev <- as.data.frame(ev)
  .ev$id <- 1L
  obs <- .ev$time[.ev$evid == 0]
  set.seed(2)
  .cv <- matrix(rnorm(length(obs) * 2), length(obs), 2)
  .r <- suppressWarnings(.rxAdjointSeeded(
    S$m,
    S$p,
    .ev,
    NULL,
    S$x$np,
    method = method,
    atol = 1e-10,
    rtol = 1e-10,
    ssAtol = 1e-10,
    ssRtol = 1e-10,
    maxSS = 100000L,
    passes = list(list(list(.cv))),
    jac = if (identical(method, "liblsodaadj")) S$jl else NULL
  ))
  expect_equal(as.integer(.r$ok), 1L)
  .g <- as.numeric(.r$grad[[1]][[1]])
  .ref <- .fd4(S, .ev, .cv, obs)
  if (!is.null(active)) {
    # the modifier's parameter changes the solution: its FD column is not zero
    expect_true(abs(.ref[[active]]) > 1e-3 * max(abs(.ref)))
  }
  expect_equal(.g, unname(.ref), tolerance = tol, info = paste(method, S$p[["tlag"]]))
  invisible(.g)
}
