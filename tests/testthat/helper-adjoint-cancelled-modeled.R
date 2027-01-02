# The harness of test-adjoint-cancelled-modeled-start.R and test-adjoint-cancelled-lagged-ss.R (#2962): a modeled
# rate()/dur() infusion into center, then a depot dose, with the one-step adjoints checked against finite differences.
.cmsBase <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center"
.cmsDur <- "\ndur(center) <- exp(td)"
.cmsRate <- "\nrate(center) <- exp(tr)"
.cmsLag <- "\nalag(center) <- exp(tl)"
.cmsP <- c(ka = 1.2, k = 0.2)
.cmsPD <- c(.cmsP, td = log(5.5))
.cmsPR <- c(.cmsP, tr = log(60 / 5.5))
.cmsTl <- c(tl = log(1.3))
.cmsMethods <- c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s")
.cmsInf <- function(rate, time = 2, ...) et(amt = 60, cmt = "center", rate = rate, time = time, ...)
.cmsDepot <- function(ev, time, ...) {
  et(ev, amt = 100, time = time, cmt = "depot", ...) |>
    et(c(0.4, 3, 6.4, 9, 10.3, 14, 17.5, 19))
}
.cmsReset <- function(rate) .cmsInf(rate) |> et(time = 2.5, evid = 3) |> .cmsDepot(2.7)
.cmsGrad <- function(txt, ev, p, method, ...) {
  suppressWarnings(suppressMessages(rxSolveAdjointRk4(
    txt,
    ev,
    params = p,
    calcSens = names(p),
    method = method,
    atol = 1e-10,
    rtol = 1e-10,
    hmin = if (method == "rk4s") 0.001 else 0,
    ssAtol = 1e-13,
    ssRtol = 1e-13,
    maxSS = 50000,
    ...
  )))
}
.cmsExpectFd <- function(cases, ..., states = "") {
  for (.nm in names(cases)) {
    .c <- cases[[.nm]]
    .fd <- .adjFd(.c$txt, .c$ev, .c$p, ...)
    for (.m in .cmsMethods) {
      .a <- .cmsGrad(.c$txt, .c$ev, .c$p, .m, ...)
      for (.s in grep(paste0("rx__sens_", states), names(.fd), value = TRUE)) {
        expect_lt(max(abs(.a[[.s]] - .fd[[.s]])) / max(abs(.fd[[.s]]), 1), 1e-6, label = paste(.nm, .m, .s))
      }
    }
  }
}
