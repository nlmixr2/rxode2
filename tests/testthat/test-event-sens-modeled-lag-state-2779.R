rxTest({
  # A parameter-dependent alag() moves the start of a modeled infusion whose
  # rate()/dur()/f() reads a state: their derivatives read the total derivative
  # of y(tau(p), p), S + ydot * d(alag)/dp (rxode2#2779).
  .p <- c(tka = log(0.8), b = 0.1, tl = log(0.5))
  .obs <- c(2.5, 4, 6, 9, 12, 24, 240)
  .nm <- function(...) {
    .a <- c(...)
    if (length(.a) == 1L) {
      return(.a)
    }
    paste0("rx__sens_", .a[1], "_BY_", paste(.a[-1], collapse = "_BY_"), "__")
  }
  # max difference of the event sensitivities of order `ord` from central
  # differences of the order below, relative to the column's size
  .err <- function(line, rate, ord, rhs = "", lag = "exp(tl)", push = FALSE, ...) {
    .p <- .p[c(TRUE, TRUE, grepl("tl", lag, fixed = TRUE))]
    .m <- rxode2(
      paste0(
        "ka <- exp(tka)\n",
        line,
        "\nalag(depot) <- ",
        lag,
        "\nd/dt(depot) <- -ka * depot",
        rhs,
        "\nd/dt(central) <- ka * depot - central / 10\n",
        if (push) "if (time == 1) {\nevid_(1, 1, 100, 1, -1, 0, 0, 0)\n}\n"
      ),
      calcSens = names(.p),
      calcSens2 = if (ord > 1) names(.p),
      calcSens3 = if (ord > 2) names(.p),
      ...
    )
    # central is not empty at either start, and the infusions overlap
    .e <- et(time = 0, amt = 20, cmt = "central")
    .e <- if (push) {
      et(.e, 1)
    } else {
      et(.e, time = 1, amt = 100, rate = rate, cmt = "depot") |>
        et(time = 3, amt = 50, rate = rate, cmt = "depot")
    }
    .e <- et(.e, .obs)
    .sv <- function(pp) {
      .s <- as.data.frame(rxSolve(.m, pp, .e, atol = 1e-12, rtol = 1e-12, atolSens = 1e-12, rtolSens = 1e-12))
      .s[.s$time %in% .obs, ]
    }
    .s <- .sv(.p)
    h <- 3e-5
    .low <- list(character(0))
    for (.i in seq_len(ord - 1)) {
      .low <- unlist(lapply(.low, function(w) lapply(names(.p), function(v) c(w, v))), recursive = FALSE)
    }
    max(vapply(
      names(.p),
      function(q) {
        .u <- .sv(.p + h * (names(.p) == q))
        .l <- .sv(.p - h * (names(.p) == q))
        max(vapply(
          c("depot", "central"),
          function(st) {
            max(vapply(
              .low,
              function(w) {
                .a <- .s[[.nm(st, w, q)]]
                .fd <- (.u[[.nm(st, w)]] - .l[[.nm(st, w)]]) / (2 * h)
                max(abs(.a - .fd)) / max(1, abs(.fd))
              },
              numeric(1)
            ))
          },
          numeric(1)
        ))
      },
      numeric(1)
    ))
  }

  .cases <- list(
    list("rate(depot) <- 10 + b*ka\nf(depot) <- 1 + b*(central + depot)/100", -1),
    list("rate(depot) <- 10 + b*ka*(central + depot)", -1),
    list("dur(depot) <- 2 + b*ka\nf(depot) <- 1 + b*(central + depot)/100", -2),
    list("dur(depot) <- 2 + b*ka*(central + depot)/10", -2)
  )
  for (.c in .cases) {
    test_that(paste("a lag moves a modeled infusion reading a state:", .c[[1]]), {
      expect_lt(.err(.c[[1]], .c[[2]], 1), 1e-6)
      expect_lt(.err(.c[[1]], .c[[2]], 2), 1e-6)
      expect_lt(.err(.c[[1]], .c[[2]], 3), 1e-6)
    })
  }

  test_that("the moved start reads a right-hand side with the time (second order)", {
    expect_lt(.err("rate(depot) <- 10 + b*ka*(central + depot)", -1, 2, "*(1 + 0.3*sin(t))*depot/(5 + depot)"), 1e-6)
  })

  test_that("a start moved only at second order reads the state's second derivative", {
    # d(alag)/d(tl) is 0 at tl = log(0.5), its second derivative is not
    expect_lt(
      .err("rate(depot) <- 10 + b*ka*(central + depot)", -1, 2, lag = "0.5 + (tl + 0.6931471805599453)^2"),
      1e-6
    )
  })

  test_that("a pushed dose and a matrix-exponential model read the moved start too", {
    .line <- "rate(depot) <- 10 + b*ka*(central + depot)"
    expect_lt(.err(.line, -1, 2, push = TRUE), 1e-6)
    expect_lt(.err(.line, -1, 2, indLin = TRUE), 1e-6)
  })

  test_that("third order of a modeled infusion reading a state, without a parameter in the lag (#2778)", {
    expect_lt(.err("rate(depot) <- 10 + b*ka*central", -1, 3, lag = "0.5"), 1e-6)
    expect_lt(.err("dur(depot) <- 2 + b*ka\nf(depot) <- 1 + b*central/100", -2, 3, lag = "0.5"), 1e-6)
  })
})
