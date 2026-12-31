# Two cases at the edge of the one-step backward sweep: a moving stop with no step after it, and a delay() model
# without a dF block
rxTest({
  test_that("a moving stop at the last record reads df/dy at its own state, as one followed by later records does", {
    skip_on_cran()
    withr::local_options(rxode2.useLinCmt = FALSE)
    .base <- "d/dt(cent) <- -exp(tvm) * cent / (exp(tkm) + cent)\n f(cent) <- exp(tF + eta.F)\n"
    .p <- c(tvm = log(50), tkm = log(3), tF = -0.3, eta.F = 0.2)
    .mj <- rxode2(.base, calcSens = "eta.F")
    .l <- strsplit(rxNorm(.mj), "\n", fixed = TRUE)[[1]]
    .l <- gsub("rx__sens_(.+?)_BY_(.+?)__", "rx_as_\\1_\\2", .l[startsWith(.l, "d/dt(rx__sens_")], perl = TRUE)
    .h <- .rxAdjointDoseTangents(.base, "eta.F", function(j, k) paste0("rx_as_", j, "_", k), "infusion")
    .txt <- paste(c(.h$lines, .base, .l), collapse = "\n")
    .st <- rxModelVars(rxode2(.txt))$state
    # the fixed-rate infusion stops at f() amt / rate; only the observation there carries a weight
    .stop <- 100 * exp(-0.3 + 0.2) / 40
    .grad <- function(times, method) {
      .ev <- as.data.frame(et(amt = 100, cmt = "cent", rate = 40) |> et(times))
      .ev$id <- 1L
      .cov <- matrix(0, length(times), length(.st))
      .cov[2L, match("rx_as_cent_eta.F", .st)] <- 1
      .r <- rxSolveAdjointSeeded(.txt, .ev, .p, names(.p), list(list(.cov)), method = method, atol = 1e-6, rtol = 1e-6)
      expect_equal(as.integer(.r$ok), 1L)
      as.numeric(.r$grad[[1]][1, ])
    }
    for (.m in c("dop853s", "ros4s", "radauiia5s")) {
      expect_equal(.grad(c(0.5, .stop), .m), .grad(c(0.5, .stop, 5), .m), tolerance = 1e-4, info = .m)
    }
  })

  test_that("a bolus jumps delay() in an expansion without a dF block", {
    skip_on_cran()
    .ex <- .rxAdjointExpand("d/dt(central) = -k * delay(central, tau)", c("k", "tau"))
    .lines <- strsplit(.ex$text, "\n", fixed = TRUE)[[1]]
    # (.rxAdjointExpand() keeps the all-zero block for delay(); a hand-written expansion need not)
    .m <- rxode2(paste(.lines[!startsWith(.lines, "rx__adjdF_")], collapse = "\n"))
    .ev <- et(amt = 10, time = 1, cmt = "central") |> et(c(0.7, 4.1, 5.8, 7.5, 9.2))
    .p <- c(k = 0.3, tau = 2)
    .s <- function(p) {
      as.data.frame(rxSolve(.m, .ev, params = p, method = "rk4s", hmin = 0.002, cores = 1))
    }
    .h <- 1e-3
    .fd <- (.s(.p + c(0, .h))$central - .s(.p - c(0, .h))$central) / (2 * .h)
    expect_equal(.s(.p)[["rx__sens_central_BY_tau__"]], .fd, tolerance = 1e-5)
    .a <- as.data.frame(rxSolve(.m, .ev, params = .p, method = "abs", hmin = 0.002, cores = 1))
    expect_equal(.a[["rx__sens_central_BY_tau__"]], .fd, tolerance = 1e-5)
  })
})
