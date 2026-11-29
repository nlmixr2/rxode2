rxTest({
  # A right-hand side switching at a modeled time (mtime()) that moves with a
  # sensitivity parameter: the sensitivities jump at the switch.
  .mtModel <- function(sw) {
    paste0(
      "ka <- exp(lka); cl <- exp(lcl); v <- exp(lv)\n",
      "mtime(tsw) <- exp(ltsw + 0.2 * lka)\n",
      sw,
      "\n",
      "d/dt(depot) <- -ka * depot\n",
      "d/dt(center) <- ka * depot - (cl / v + kx) * center\n"
    )
  }
  .th <- c(lka = 0.45, lcl = 1, lv = 3.45, ltsw = log(2))
  .obs <- c(0.5, 1, 1.9, 2.5, 4, 8, 12)
  .ev <- et(amt = 320, cmt = "depot") |> et(.obs)
  .ps <- c("lka", "lcl", "ltsw")
  .rich <- function(f, nm, h = 1e-3) {
    .g <- function(h) {
      .a <- .th
      .b <- .th
      .a[nm] <- .a[nm] + h
      .b[nm] <- .b[nm] - h
      (f(.a) - f(.b)) / (2 * h)
    }
    (4 * .g(h / 2) - .g(h)) / 3
  }
  .rel <- function(a, f) max(abs(a - f) / pmax(abs(f), 1e-6))

  for (.sw in c(
    "kx <- 0.3 * (t >= tsw)",
    "if (t >= tsw) {kx <- 0.3 + 0.01 * cl} else {kx <- 0.05 * exp(-0.1 * t)}"
  )) {
    .code <- .mtModel(.sw)
    .m0 <- rxode2(.code)
    .m1 <- rxode2(.code, calcSens = .ps)
    .m2 <- rxode2(.code, calcSens = .ps, calcSens2 = .ps)
    for (.meth in c("liblsoda", "dop853")) {
      test_that(paste("moving mtime() sensitivities are exact:", .meth, .sw), {
        .slv <- function(m, p) {
          # the mtime() record's own row sits at the moving time
          .d <- as.data.frame(rxSolve(m, p, .ev, method = .meth, atol = 1e-12, rtol = 1e-12))
          .d[.d$time %in% .obs, ]
        }
        .s1 <- .slv(.m1, .th)
        .s2 <- .slv(.m2, .th)
        # the sensitivity models keep the modeled time
        expect_equal(.s1$center, .slv(.m0, .th)$center, tolerance = 1e-10)
        for (.p in .ps) {
          .f <- .rich(function(x) .slv(.m0, x)$center, .p)
          .col <- paste0("rx__sens_center_BY_", .p, "__")
          expect_lt(.rel(.s1[[.col]], .f), 1e-6)
          expect_lt(.rel(.s2[[.col]], .f), 1e-6)
        }
        for (.p in .ps) {
          for (.q in .ps) {
            .col <- paste0("rx__sens_center_BY_", .p, "_BY_", .q, "__")
            if (!.col %in% names(.s2)) {
              next
            }
            .f <- .rich(function(x) .slv(.m1, x)[[paste0("rx__sens_center_BY_", .p, "__")]], .q)
            expect_lt(.rel(.s2[[.col]], .f), 1e-5)
          }
        }
      })
    }
  }

  test_that("a switch at an expression of a moving mtime() is its own switch time", {
    # exactness: test-time-switch-sens.R
    .m <- rxode2(.mtModel("kx <- 0.3 * (t >= tsw + 1)"), calcSens = .ps)
    expect_equal(rxModelVars(.m)$nMtime, 2L)
  })
})
