rxTest({
  ## value of the symengine right-hand side of d/dt(center) at time tv
  .ddtAt <- function(txt, tv) {
    .s <- rxS(rxode2(rxPrune(rxode2(txt))))
    .e <- as.character(get("rx__d_dt_center__", envir = .s))
    .env <- list(
      t = tv,
      center = 10,
      depot = 2,
      rxLt = function(a, b) as.numeric(a < b),
      rxGt = function(a, b) as.numeric(a > b),
      rxLe = function(a, b) as.numeric(a <= b),
      rxGe = function(a, b) as.numeric(a >= b)
    )
    eval(parse(text = .e), envir = .env)
  }
  .pre <- "ka <- 1; cl <- 0.5; v <- 3; tf2 <- 0.2; d/dt(depot) <- -ka*depot\n"
  .ref <- function(tv) {
    if (tv < 6) 1 * 2 - 0.5 / 3 * 10 else 1 * 2 - 0.5 / 3 * exp(0.2) * 10
  }

  test_that("d/dt() in both branches of if/else loads", {
    .m <- paste0(
      .pre,
      "if (t < 6) { d/dt(center) <- ka*depot - cl/v*center } else { d/dt(center) <- ka*depot - cl/v*exp(tf2)*center }"
    )
    expect_equal(.ddtAt(.m, 3), .ref(3))
    expect_equal(.ddtAt(.m, 9), .ref(9))
  })

  test_that("d/dt() in one branch after a default loads", {
    .m <- paste0(
      .pre,
      "d/dt(center) <- ka*depot - cl/v*exp(tf2)*center\nif (t < 6) { d/dt(center) <- ka*depot - cl/v*center }"
    )
    expect_equal(.ddtAt(.m, 3), .ref(3))
    expect_equal(.ddtAt(.m, 9), .ref(9))
  })

  test_that("nested if/else and else if chains load", {
    .m <- paste0(
      .pre,
      "if (t < 6) { if (t < 2) { d/dt(center) <- ka*depot - cl/v*center } else { d/dt(center) <- ka*depot - cl/v*center } } else { d/dt(center) <- ka*depot - cl/v*exp(tf2)*center }"
    )
    expect_equal(.ddtAt(.m, 3), .ref(3))
    expect_equal(.ddtAt(.m, 9), .ref(9))
    .m <- paste0(
      .pre,
      "if (t < 2) { d/dt(center) <- ka*depot - cl/v*center } else if (t < 6) { d/dt(center) <- ka*depot - cl/v*center } else { d/dt(center) <- ka*depot - cl/v*exp(tf2)*center }"
    )
    expect_equal(.ddtAt(.m, 1), .ref(1))
    expect_equal(.ddtAt(.m, 3), .ref(3))
    expect_equal(.ddtAt(.m, 9), .ref(9))
  })
})
