rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The tangent copy of an infusion (an eta in f(), rate() or dur()) gets its stop's bolus from the copy's f().  The source reads
  # f() at its dose, so the copy must as well: with an f() that reads t or a time-varying covariate, the tangent states equal
  # rxode2's own sensitivities only then (#2523).
  .tan <- function(j, k) paste0("rx_as_", j, "_", k)
  .fwd <- function(base, dirs, ev, p, ...) {
    .mj <- rxode2(base, calcSens = dirs)
    .l <- strsplit(rxNorm(.mj), "\n", fixed = TRUE)[[1]]
    .l <- .l[startsWith(.l, "d/dt(rx__sens_")]
    .l <- gsub("rx__sens_(.+?)_BY_(.+?)__", "rx_as_\\1_\\2", .l, perl = TRUE)
    .h <- .rxAdjointDoseTangents(base, dirs, .tan, "infusion")
    expect_null(.h$why)
    .z <- paste(c(.h$lines, base, .l), collapse = "\n")
    .sz <- suppressWarnings(as.data.frame(rxSolve(rxode2(.z), p, ev, atol = 1e-12, rtol = 1e-12, ...)))
    .sj <- as.data.frame(rxSolve(.mj, p, ev, atol = 1e-12, rtol = 1e-12, ...))
    for (.k in dirs) {
      expect_equal(.sz[[.tan("cent", .k)]], .sj[[sprintf("rx__sens_cent_BY_%s__", .k)]], tolerance = 1e-8, info = .k)
    }
  }

  .base <- "cl <- exp(tcl); v <- exp(tv)\nd/dt(cent) <- -cl / v * cent\n"
  .p <- c(tcl = -1, tv = 1, tF = -0.3, trate = log(40), tdur = 0.2, eta.F = 0.2, eta.r = 0.1)
  .evR <- et(amt = 100, cmt = "cent", time = 1, rate = -1) |>
    et(amt = 50, time = 6, cmt = "cent", rate = -1) |>
    et(c(2, 4, 8, 12))
  .evD <- et(amt = 100, cmt = "cent", time = 1, rate = -2) |>
    et(amt = 50, time = 6, cmt = "cent", rate = -2) |>
    et(c(2, 4, 8, 12))
  .evF <- et(amt = 100, cmt = "cent", time = 1, rate = 40) |>
    et(amt = 50, time = 6, cmt = "cent", rate = 40) |>
    et(c(2, 4, 8, 12))

  test_that("an eta in an f() that reads t: the copy of a modeled-rate infusion", {
    .b <- paste0(.base, "f(cent) <- exp(tF + eta.F + 0.05*t)\nrate(cent) <- exp(trate)")
    .fwd(.b, "eta.F", .evR, .p)
    .fwd(.b, "eta.F", .evR, .p, rateAtDoseTime = TRUE)
  })

  test_that("an eta in an f() that reads t: the copy of a modeled-duration infusion", {
    .fwd(paste0(.base, "f(cent) <- exp(tF + eta.F + 0.05*t)\ndur(cent) <- exp(tdur)"), "eta.F", .evD, .p)
  })

  test_that("an eta in an f() that reads t: the stop-only copy of a fixed-rate infusion", {
    .fwd(paste0(.base, "f(cent) <- exp(tF + eta.F + 0.05*t)"), "eta.F", .evF, .p)
  })

  test_that("an eta in rate() with an f() that reads t: the net-zero copy takes back what it infused", {
    .fwd(paste0(.base, "f(cent) <- exp(tF + 0.05*t)\nrate(cent) <- exp(trate + eta.r)"), "eta.r", .evR, .p)
    .fwd(
      paste0(.base, "f(cent) <- exp(tF + eta.F + 0.05*t)\nrate(cent) <- exp(trate + eta.r)"),
      c("eta.F", "eta.r"),
      .evR,
      .p
    )
  })

  test_that("an eta in an f() that reads a time-varying covariate", {
    .b <- paste0(.base, "f(cent) <- exp(tF + eta.F + 0.1*wt)\nrate(cent) <- exp(trate)")
    .ev <- as.data.frame(.evR)
    .ev$wt <- 0.2 * .ev$time
    .fwd(.b, "eta.F", .ev, .p)
    .eF <- as.data.frame(.evF)
    .eF$wt <- 0.2 * .eF$time
    .fwd(paste0(.base, "f(cent) <- exp(tF + eta.F + 0.1*wt)"), "eta.F", .eF, .p)
  })
})
