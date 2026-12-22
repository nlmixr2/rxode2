rxTest({
  test_that("grids work in function-form models", {
    f <- function() {
      ini({
        tD <- log(0.1)
        tk <- log(0.2)
      })
      model({
        D <- exp(tD)
        k <- exp(tk)
        grid(x, from = 0, to = 1, n = 8)
        d/dt(C[x]) <- D * d2x(C) - k * C[x]
        C[x](0) <- 1
        tot <- integrate(C, x)
      })
    }
    .s <- rxSolve(f, et(seq(0, 4, by = 1)))
    expect_equal(.s$tot, exp(-0.2 * .s$time), tolerance = 1e-5)
  })

  test_that("PDE models work with endpoints and model piping", {
    f <- function() {
      ini({
        tD <- log(0.1)
        tk <- log(0.2)
        prop.sd <- 0.1
        eta.D ~ 0.1
      })
      model({
        D <- exp(tD + eta.D)
        k <- exp(tk)
        grid(x, from = 0, to = 1, n = 5)
        d/dt(C[x]) <- D * d2x(C) - k * C[x]
        flux(C, x = 0) <- 1
        cp <- C[x = 1]
        cp ~ prop(prop.sd)
      })
    }
    ui <- f()
    expect_equal(ui$state, paste0("C_", 1:5))
    expect_equal(ui$predDf$cond, "cp")
    expect_equal(ui$muRefTable$theta, "tD")
    ## resize the grid
    ui2 <- ui |> model(grid(x, from = 0, to = 1, n = 10))
    expect_equal(ui2$state, paste0("C_", 1:10))
    expect_equal(sum(vapply(ui2$lstExpr, .rxPdeIsGridLine, logical(1))), 1L)
    ## replace a boundary condition and the PDE
    ui3 <- ui |> model(flux(C, x = 0) <- 2)
    expect_equal(ui3$lstExpr[[5]], quote(flux(C, x = 0) <- 2))
    ui4 <- ui |> model(d/dt(C[x]) <- D * d2x(C))
    expect_equal(ui4$lstExpr[[4]], quote(d/dt(C[x]) <- D * d2x(C)))
    ## named grid() arguments in any order
    ui6 <- ui |> model(grid(from = 0, to = 1, n = 3, name = x))
    expect_equal(ui6$state, paste0("C_", 1:3))
    ## a new grid is appended
    ui5 <- ui |> model(grid(y, from = 0, to = 2, n = 2))
    expect_equal(sum(vapply(ui5$lstExpr, .rxPdeIsGridLine, logical(1))), 2L)
    .s <- rxSolve(ui, et(0:2), nStud = 1)
    expect_true(all(is.finite(.s$cp)))
  })

  test_that(".rxPrune expands grids before re-printing calls", {
    .p <- .rxPrune(quote({
      k <- THETA[1]
      grid(x, from = 0, to = 1, n = 2)
      d/dt(C[x]) <- d2x(C) - k * C[x]
      value(C, x = 0) <- 0
      cp <- C[x = 1]
    }))
    expect_false(grepl("grid|value|\\[x", .p))
    expect_true(grepl("cp<-C_2", .p, fixed = TRUE))
    expect_true(grepl("k<-THETA[1]", .p, fixed = TRUE))
    .p <- .rxPrune(quote({
      grid(n = 2, from = 0, to = 1, name = x)
      d/dt(C[x]) <- d2x(C)
    }))
    expect_false(grepl("grid", .p))
  })

  test_that("grid sizes can be fixed ini() values", {
    f <- function() {
      ini({
        tD <- log(0.1)
        nx <- fix(4)
        eta.D ~ 0.1
        add.sd <- 0.1
      })
      model({
        D <- exp(tD + eta.D)
        grid(x, 0, 1, n = nx)
        d/dt(C[x]) <- D * d2x(C)
        C[x](0) <- 1
        tot <- integrate(C, x)
        tot ~ add(add.sd)
      })
    }
    .u <- rxode2(f)
    expect_equal(.u$mv0$state, paste0("C_", 1:4))
    expect_true(any(grepl("n = nx", deparse(.u$fun), fixed = TRUE)))
    ## ini() piping refines the grid
    .u2 <- .u |> ini(nx = 6)
    expect_equal(.u2$mv0$state, paste0("C_", 1:6))
    expect_equal(.u2$iniDf$est[.u2$iniDf$name == "nx"], 6)
    ## other piping keeps the ini() size
    .u3 <- .u2 |> model(tot2 <- 2 * tot, append = TRUE)
    expect_equal(.u3$mv0$state, paste0("C_", 1:6))
    .u4 <- .u2 |> model(grid(x, from = 0, to = 2, n = nx))
    expect_equal(.u4$mv0$state, paste0("C_", 1:6))
    expect_true(any(grepl("to = 2, n = nx", deparse(.u4$fun), fixed = TRUE)))
    .s <- rxSolve(.u2, et(0:2))
    expect_equal(.s$tot, rep(1, 3), tolerance = 1e-6)
    ## a numeric size drops the ini() value
    .u5 <- .u2 |> model(grid(x, 0, 1, n = 3))
    expect_equal(.u5$mv0$state, paste0("C_", 1:3))
    expect_false("nx" %in% .u5$iniDf$name)
    ## ini() piping keeps the model's user functions
    .u6 <- rxUiDecompress(.copyUi(.u))
    .u6$meta$keep <- 1
    .iniHandleLine(quote(nx <- 5), .u6)
    expect_equal(.u6$mv0$state, paste0("C_", 1:5))
    expect_equal(.u6$meta$keep, 1)
    ## the size must be fixed
    f2 <- function() {
      ini({
        tD <- 1
        nx <- 4
      })
      model({
        D <- tD
        grid(x, 0, 1, n = nx)
        d/dt(C[x]) <- D * d2x(C)
      })
    }
    expect_error(rxode2(f2), "must be fixed")
  })
})
