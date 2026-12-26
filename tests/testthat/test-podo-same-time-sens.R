rxTest({
  # Sensitivities of a model reading podo() of same-time boluses (#2755)
  test_that("forward sensitivities of a lagged dose see the summed podo()", {
    .p <- c("tlag", "tka")
    .th <- c(tlag = log(0.5), tka = log(0.7))
    .mj <- rxode2(
      paste0(
        "ka <- exp(tka)\n",
        "alag(depot) <- exp(tlag)\n",
        "d/dt(depot) <- -ka * depot\n",
        "d/dt(hist) <- -ka * podo0(depot) - 0.1 * hist\n"
      ),
      calcSens = .p
    )
    .grid <- seq(0.13, 6, 0.21)
    .two <- et(amt = 100, time = 1, cmt = "depot") |>
      et(amt = 20, time = 1, cmt = "depot") |>
      et(.grid)
    .one <- et(amt = 120, time = 1, cmt = "depot") |> et(.grid)
    sj <- rxSolve(.mj, .two, .th)
    s1 <- rxSolve(.mj, .one, .th)
    h <- 1e-5
    for (.sp in .p) {
      pp <- .th
      pp[.sp] <- pp[.sp] + h
      pm <- .th
      pm[.sp] <- pm[.sp] - h
      fd <- (rxSolve(.mj, .two, pp)$hist - rxSolve(.mj, .two, pm)$hist) / (2 * h)
      .n <- paste0("rx__sens_hist_BY_", .sp, "__")
      expect_equal(sj[[.n]], fd, tolerance = 1e-4, info = .sp)
      expect_equal(sj[[.n]], s1[[.n]], tolerance = 1e-6, info = .sp)
    }
  })
  # records at one time sort by compartment, so the two depot boluses stay next to each other
  test_that("liblsodaadj: lagged same-time boluses with a dose into another compartment", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    .txt <- paste0(
      "d/dt(depot) = -exp(lka)*depot\n",
      "d/dt(central) = exp(lka)*depot - exp(lcl-lv)*central*(1+0.002*podo0(depot))\n",
      "alag(depot) = exp(tlag)\nalag(central) = exp(tlag)"
    )
    .p <- c(lka = log(1.2), lcl = log(3), lv = log(30), tlag = log(0.9))
    .x <- .rxAdjointExpand(.txt, names(.p), slots = FALSE)
    .m <- rxode2(.x$text)
    .jm <- .rxAdjointVjpModel(.m, .x$jacComp$text)
    .plain <- rxode2(.txt)
    .obs <- c(0.2, 1.1, 2.2, 4.3, 6.7, 8.1, 11.3, 14.4)
    .e <- as.data.frame(
      et(amt = 100, time = 1, cmt = "depot") |>
        et(amt = 50, time = 1, cmt = "central") |>
        et(amt = 20, time = 1, cmt = "depot") |>
        et(.obs)
    )
    .e$id <- 1L
    withr::local_seed(2)
    .cv <- matrix(rnorm(length(.obs) * 2), length(.obs), 2)
    .r <- suppressWarnings(.rxAdjointSeeded(
      .m,
      .p,
      .e,
      NULL,
      .x$np,
      method = "liblsodaadj",
      atol = 1e-10,
      rtol = 1e-10,
      passes = list(list(list(.cv))),
      jac = list(model = .jm, row = .x$jacComp$row, col = .x$jacComp$col, val = .x$jacComp$val)
    ))
    expect_equal(as.integer(.r$ok), 1L)
    .f <- function(p) {
      .s <- as.data.frame(rxSolve(.plain, p, .e, atol = 1e-13, rtol = 1e-13))
      .s <- .s[.s$time %in% .obs, ]
      sum(.cv * as.matrix(.s[, c("depot", "central")]))
    }
    .ref <- vapply(
      names(.p),
      function(n) {
        .h <- 1e-4 * max(1, abs(.p[[n]]))
        .d <- function(h) {
          .a <- .p
          .b <- .p
          .a[n] <- .a[n] + h
          .b[n] <- .b[n] - h
          (.f(.a) - .f(.b)) / (2 * h)
        }
        (4 * .d(.h / 2) - .d(.h)) / 3
      },
      numeric(1)
    )
    expect_lt(max(abs(as.numeric(.r$grad[[1]][[1]]) - .ref)) / max(abs(.ref)), 1e-7)
  })
})
