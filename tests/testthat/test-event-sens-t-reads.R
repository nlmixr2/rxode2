rxTest({
  # Forward event sensitivities of a modeled f(), rate() and dur() that read t: t and a
  # covariate are read at the dose record, not where the infusion stops (no
  # observation sits on a dose time or an infusion stop: that is a kink).
  .p <- .esTrP
  .ev <- .esTrEv
  .err <- .esTrErr

  test_that("a modeled dur() reading t is read at the start record at the stop", {
    for (.ci in c("locf", "nocb")) {
      expect_lt(
        .err(
          "\nf(depot) = exp(tf)\ndur(depot) = exp(td + b*t/10)",
          .p,
          c("tf", "b", "td"),
          .ev(rate = -2),
          .ci,
          durAtDoseTime = TRUE
        ),
        1e-7
      )
    }
  })

  test_that("a modeled dur() and f() reading t, with a lag that reads t", {
    expect_lt(
      .err(
        "\nf(depot) = exp(tf + b*t/10)\nalag(depot) = exp(tl + tw*t/10)\ndur(depot) = exp(td + b*t/10)",
        .p,
        c("tf", "b", "td", "tl", "tw"),
        .ev(rate = -2, obs = c(1, 2.5, 4, 5, 7, 8.5, 11, 12.5, 16.5, 20)),
        "locf",
        durAtDoseTime = TRUE
      ),
      1e-7
    )
  })

  test_that("a modeled rate() reading t is read at the start record at the stop", {
    expect_lt(
      .err(
        "\nf(depot) = exp(tf + b*t/10)\nrate(depot) = exp(td + b*t/10)",
        c(.p[names(.p) != "td"], td = log(150)),
        c("tf", "b", "td"),
        .ev(rate = -1),
        "locf",
        rateAtDoseTime = TRUE
      ),
      1e-7
    )
  })

  test_that("second order: a modeled dur() and rate() reading t", {
    expect_lt(
      .err(
        "\nf(depot) = exp(tf)\nalag(depot) = exp(tl)\ndur(depot) = exp(td + b*t/10)",
        .p,
        c("tf", "b", "td", "tl"),
        .ev(rate = -2),
        "locf",
        2,
        durAtDoseTime = TRUE
      ),
      1e-5
    )
    expect_lt(
      .err(
        "\nf(depot) = exp(tf)\nrate(depot) = exp(td + b*t/10)",
        c(.p[names(.p) != "td"], td = log(150)),
        c("tf", "b", "td"),
        .ev(rate = -1),
        "locf",
        2,
        rateAtDoseTime = TRUE
      ),
      1e-5
    )
  })

  test_that("third order: a modeled dur() and rate() reading t", {
    expect_lt(
      .err(
        "\nf(depot) = exp(tf)\ndur(depot) = exp(td + b*t/10)",
        .p,
        c("tf", "b", "td"),
        .ev(rate = -2),
        "locf",
        3,
        durAtDoseTime = TRUE
      ),
      1e-5
    )
    expect_lt(
      .err(
        "\nf(depot) = exp(tf)\nrate(depot) = exp(td + b*t/10)",
        c(.p[names(.p) != "td"], td = log(150)),
        c("tf", "b", "td"),
        .ev(rate = -1),
        "locf",
        3,
        rateAtDoseTime = TRUE
      ),
      1e-5
    )
  })

  test_that("addl repeats read the alag() inside the f() rows at the dose they repeat (nocb)", {
    .e <- .ev(dt = 0, obs = c(1.37, 2.61, 4.13, 5.77, 7.31, 9.43, 11.9, 13.3, 15.1, 18.7), addl = 3, ii = 3.3)
    for (.f in c("exp(tf + b*t/10)", "exp(tf + b*WT/100)")) {
      expect_lt(
        .err(
          sprintf("\nf(depot) = %s\nalag(depot) = exp(tl + tw*WT/70)", .f),
          .p,
          c("tf", "b", "tl", "tw"),
          .e,
          "nocb"
        ),
        1e-7
      )
    }
  })
})
