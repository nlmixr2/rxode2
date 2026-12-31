rxTest({
  # With nonmem = TRUE, `time` is the record time in a statement that reads no state
  # and the continuous time in d/dt() (#1429).  rxOptExpr() may move an expression
  # out of either into a temporary, which must not change what each line reads (#3132).

  .ev <- et(amt = 100, time = c(0, 24), cmt = "central") |>
    et(c(6, 12, 23, 30, 47))

  .solve <- function(model, nonmem) {
    as.data.frame(rxSolve(rxode2(model), .ev, nonmem = nonmem, covsInterpolation = "nocb", atol = 1e-10, rtol = 1e-10))
  }

  # `opt` is the optimized form of `model`
  .expectSame <- function(model, opt = suppressMessages(rxOptExpr(model))) {
    expect_match(opt, "rx_expr_")
    for (nonmem in c(TRUE, FALSE)) {
      a <- .solve(model, nonmem)
      b <- .solve(opt, nonmem)
      expect_equal(b[, names(a)], a, tolerance = 1e-8, info = paste("nonmem =", nonmem))
    }
  }

  .lines <- function(...) paste(c(..., ""), collapse = "\n")

  test_that("a temporary that only d/dt() lines read keeps the continuous time", {
    .m <- .lines(
      "d/dt(central) = -0.1 * exp(0.02 * time) * central",
      "cp = central * exp(0.02 * time) / exp(0.02 * time)"
    )
    .expectSame(.m)
    # no statement reads the record time, as without the optimizer
    expect_equal(rxModelVars(rxOptExpr(.m))$flags[["pkTime"]], 0L)
  })

  test_that("one temporary read by d/dt() and by $PK statements gives each its time", {
    .expectSame(.lines(
      "z = exp(0.02 * time) + 1",
      "d/dt(central) = -0.1 * exp(0.02 * time) * central",
      "d/dt(p) = exp(0.02 * time) - p",
      "cp = central / z"
    ))
    .expectSame(.lines(
      "cl = 0.1 * exp(0.02 * time)",
      "d/dt(central) = -cl * central",
      "d/dt(p) = 0.1 * exp(0.02 * time) - p",
      "cp = central / (0.1 * exp(0.02 * time))"
    ))
  })

  test_that("nested temporaries", {
    .m <- .lines(
      "y = exp(exp(0.02 * time)) + exp(0.02 * time)",
      "d/dt(central) = -0.03 * exp(exp(0.02 * time)) * central * exp(0.02 * time)",
      "d/dt(p) = exp(exp(0.02 * time)) - p",
      "cp = central + y"
    )
    .expectSame(.m)
    withr::with_options(list(rxode2.chunk.bytes = 1L), {
      .expectSame(.m, paste0(suppressMessages(rxOptExpr(.m)), "\n# chunked"))
    })
  })

  test_that("a temporary and an f() statement", {
    .expectSame(.lines(
      "z = exp(0.02 * time)",
      "d/dt(central) = -0.1 * exp(0.02 * time) * central",
      "f(central) = exp(0.02 * time)",
      "cp = central / z"
    ))
  })

  # rxOptExpr() cannot write `if` blocks back, so these are optimized by hand
  test_that("temporaries read inside if blocks", {
    .if <- function(tmp, x) {
      c(
        tmp,
        "if (time > 10) {",
        paste0(" w = ", x, " + 1"),
        "} else {",
        " w = 1",
        "}",
        paste0("d/dt(central) = -0.1 * w * ", x, " * central"),
        paste0("d/dt(p) = ", x, " - p"),
        "cp = central"
      )
    }
    .expectSame(.lines(.if(NULL, "exp(0.02 * time)")), .lines(.if("rx_expr_0~exp(0.02*time)", "rx_expr_0")))
    # an if block that reads a state, with a temporary assigned inside it
    .des <- function(tmp, x) {
      c(
        "d/dt(p) = 1",
        "if (p > 10) {",
        tmp,
        paste0(" k = ", x),
        paste0(" m = ", x),
        "} else {",
        " k = 1",
        " m = 1",
        "}",
        "d/dt(central) = -0.1 * k * central",
        "cp = central + m"
      )
    }
    .expectSame(.lines(.des(NULL, "exp(0.02 * time)")), .lines(.des(" rx_expr_0~exp(0.02*time)", "rx_expr_0")))
    # conditions
    .cond <- function(tmp, x) {
      c(
        tmp,
        "z = 1",
        paste0("if (", x, " > 1.3) {"),
        " z = 2",
        "}",
        "d/dt(p) = 1",
        paste0("if (", x, " * p > 13) {"),
        " k = 0.2",
        "} else {",
        " k = 0.1",
        "}",
        "d/dt(central) = -k * central",
        "cp = central + z"
      )
    }
    .expectSame(.lines(.cond(NULL, "exp(0.02 * time)")), .lines(.cond("rx_expr_0~exp(0.02*time)", "rx_expr_0")))
  })

  test_that("sensitivity equations", {
    .m <- .lines("cl = exp(tcl)", "d/dt(central) = -cl * central * exp(0.02 * time)", "cp = central / exp(0.02 * time)")
    .s <- suppressMessages(rxode2(.m, calcSens = "tcl", calcJac = TRUE))
    .n <- rxNorm(.s)
    .o <- suppressMessages(rxOptExpr(.n))
    expect_match(.o, "rx_expr_")
    for (nonmem in c(TRUE, FALSE)) {
      a <- as.data.frame(rxSolve(
        rxode2(.n),
        .ev,
        params = c(tcl = -2),
        nonmem = nonmem,
        covsInterpolation = "nocb",
        atol = 1e-10,
        rtol = 1e-10
      ))
      b <- as.data.frame(rxSolve(
        rxode2(.o),
        .ev,
        params = c(tcl = -2),
        nonmem = nonmem,
        covsInterpolation = "nocb",
        atol = 1e-10,
        rtol = 1e-10
      ))
      expect_equal(b[, names(a)], a, tolerance = 1e-8, info = paste("nonmem =", nonmem))
    }
  })
})
