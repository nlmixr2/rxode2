# a modeled dur()/rate() the solve re-reads at each data record (rxode2#2085):
# shared pieces of test-adjoint-modeled-reread.R and
# test-adjoint-modeled-reread-fallback.R
.rrB <- "d/dt(depot)=-ka*depot\nd/dt(center)=ka*depot-(cl/v)*center\n"
.rrP <- c(ka = 1.2, cl = 3.5, v = 25, D1 = 1.5, D2 = 2.5, R1 = 60, b = 0.2, fd = 0.8, lg = 0.3)
.rrEvDur <- et(et(amt = 100, cmt = "depot", rate = -2), c(1, 2.2, 5, 7))
.rrEvRate <- et(et(amt = 100, cmt = "depot", rate = -1), c(1, 2.2, 5, 7))

.rrAdj <- function(.m, .cs, .ev, .meth = "rk4s", ...) {
  as.data.frame(rxSolve(
    rxode2(.rxAdjointExpand(.m, .cs)$text),
    .ev,
    params = .rrP,
    method = .meth,
    cores = 1,
    atol = 1e-10,
    rtol = 1e-10,
    ...
  ))
}

# central Richardson difference of the forward solve
.rrRich <- function(.m, .ev, .pn, ...) {
  .mf <- rxode2(.m)
  .f <- function(.h) {
    .a <- .rrP
    .b2 <- .rrP
    .a[.pn] <- .a[.pn] + .h
    .b2[.pn] <- .b2[.pn] - .h
    .c <- function(.q) as.data.frame(rxSolve(.mf, .ev, params = .q, atol = 1e-13, rtol = 1e-13, ...))$center
    (.c(.a) - .c(.b2)) / (2 * .h)
  }
  (4 * .f(5e-4) - .f(1e-3)) / 3
}

# the adjoint gradient of center matches the forward solve's differences
.rrExpectRich <- function(.m, .cs, .ev, .meth = c("rk4s", "dop853s", "liblsodaadj", "cvodesadj"), ...) {
  for (.me in .meth) {
    .s <- .rrAdj(.m, .cs, .ev, .me, ...)
    for (.pn in .cs) {
      expect_equal(
        .s[[sprintf("rx__sens_center_BY_%s__", .pn)]],
        .rrRich(.m, .ev, .pn, ...),
        tolerance = 1e-6,
        label = paste(.me, .pn)
      )
    }
  }
}
