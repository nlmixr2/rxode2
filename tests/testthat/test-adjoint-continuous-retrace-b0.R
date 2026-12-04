rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # Explicit tableaux with b_0 = 0 (midpoint, f78): stage 0 still feeds later stages, so the retrace must not
  # skip it.  The retrace backward equals the forward sensitivities of the same fixed-step method.
  .txt <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl)*central/exp(lv) - exp(lvm)*central/(exp(lkm)+central)"
  .cs <- c("lka", "lcl", "lv", "lvm", "lkm")
  .prm <- c(lka = log(1.2), lcl = log(3), lv = log(30), lvm = log(5), lkm = log(8))
  .obs <- c(0.5, 1, 2, 4, 6, 8, 12, 16, 24)
  .ev <- as.data.frame(et(amt = 100, cmt = "depot") |> et(amt = 60, cmt = "depot", time = 10) |> et(.obs))
  .ev$id <- 1L
  .x <- .rxAdjointExpand(.txt, .cs, slots = FALSE, vjp = TRUE, jac = FALSE)
  .mod <- rxode2(.x$text)
  .st <- rxStateOde(rxode2(.txt))
  .vjp <- .rxAdjointVjpModel(.mod, .x$vjpText)
  .fwd <- rxode2(.rxAdjointExpand(.txt, .cs)$text)
  set.seed(3)
  .cv <- matrix(rnorm(length(.obs) * 2), length(.obs), 2)
  .fwdGrad <- function(m) {
    .s <- as.data.frame(rxSolve(.fwd, .prm, .ev, method = m, atol = 1e-10, rtol = 1e-10))
    .s <- .s[match(.obs, .s$time), ]
    vapply(
      .cs,
      function(p) {
        sum(vapply(seq_along(.st), function(j) sum(.cv[, j] * .s[[paste0("rx__sens_", .st[j], "_BY_", p, "__")]]), 0))
      },
      0
    )
  }
  for (.meth in c("midpoint", "f78", "rk4")) {
    for (.bw in c("retrace", "generic")) {
      test_that(paste("continuous adjoint: backward", .bw, "of", .meth, "equals the forward sensitivities"), {
        .g <- .fwdGrad(.meth)
        .rxContAdj(1, backward = .bw)
        on.exit(.rxContAdj(0, backward = "retrace"))
        .r <- suppressMessages(.rxAdjointSeeded(
          .mod,
          .prm,
          .ev,
          list(.cv),
          .x$np,
          method = .meth,
          vjp = .vjp,
          atol = 1e-10,
          rtol = 1e-10
        ))
        expect_equal(.r$ok, 1L)
        expect_lt(max(abs(.r$grad - .g)) / max(abs(.g)), if (.bw == "retrace") 1e-8 else 1e-4)
      })
    }
  }
})
