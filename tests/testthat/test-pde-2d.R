rxTest({
  test_that("rxPde expands states on two grids", {
    .m <- rxPde(
      "
      grid(x, 0, 1, 3)
      grid(y, 0, 2, 2)
      d/dt(C[x, y]) = D * (d2x(C) + d2y(C)) - v * dy(C)
      C[x, y](0) = x * y
      value(C, x = 0) = sin(y)
      flux(C, y = 2) = kin
      m[y] <- integrate(C, x)
      tot <- integrate(C, x, y)
      cp <- C[x = 0.5, y = 1]
      ce <- C[x = 0, y = 0.5]
    "
    )
    .l <- strsplit(.m, "\n")[[1]]
    expect_equal(sum(grepl("^d/dt\\(C_[1-3]_[1-2]\\)", .l)), 6L)
    ## i varies fastest
    expect_equal(sub(" .*", "", .l[1:3]), c("d/dt(C_1_1)", "d/dt(C_2_1)", "d/dt(C_3_1)"))
    ## value() along x = 0 uses the y center of each edge cell
    expect_true(any(grepl("d/dt(C_1_1) = D * (((C_2_1 - C_1_1) - (2 * (C_1_1 - (sin(0.5)))))", .l, fixed = TRUE)))
    ## flux() through y = 2 enters the j = 2 cells
    expect_true(any(startsWith(.l, "d/dt(C_3_2) = (D * ") & endsWith(.l, " + (kin)/1")))
    expect_true(any(grepl("C_3_2(0) = 0.833333333333333 * 1.5", .l, fixed = TRUE)))
    expect_true(any(grepl("m_2 <- 0.333333333333333 * (C_1_2 + C_2_2 + C_3_2)", .l, fixed = TRUE)))
    expect_true(any(grepl(
      "tot <- 0.333333333333333 * (C_1_1 + C_2_1 + C_3_1 + C_1_2 + C_2_2 + C_3_2)",
      .l,
      fixed = TRUE
    )))
    expect_true(any(grepl("cp <- (0.5 * C_2_1 + 0.5 * C_2_2)", .l, fixed = TRUE)))
    expect_true(any(grepl("ce <- (sin(0.5))", .l, fixed = TRUE)))
    ## a 1-D variable in a 2-D equation and a partial point value
    .m <- rxPde(
      "grid(x, 0, 1, 2)\ngrid(y, 0, 1, 2)\nr[x] <- x\nd/dt(C[x, y]) = r * C\nflux(C, y = 0) = -k * C[x, y = 0]"
    )
    expect_true(grepl("d/dt(C_2_1) = (r_2 * C_2_1) + (-k * C_2_1)/0.5", .m, fixed = TRUE))
    ## the grid order of the declaration sets the cell names
    .m <- rxPde("grid(x, 0, 1, 2)\ngrid(y, 0, 1, 2)\nd/dt(C[y, x]) = 0\ncp = C[x = 0.25, y = 0.75]")
    expect_true(grepl("cp = C_2_1", .m, fixed = TRUE))
  })

  test_that("rxPde errors on two grids are informative", {
    .g <- "grid(x, 0, 1, 2)\ngrid(y, 0, 1, 2)\n"
    expect_error(rxPde(paste0(.g, "d/dt(C[x, y]) = 0\ncp = C")), "integrate\\(C, x, y\\)")
    expect_error(rxPde(paste0(.g, "d/dt(C[x, x]) = 0")), "repeat a grid")
    expect_error(rxPde(paste0(.g, "grid(z, 0, 1, 2)\nd/dt(C[x, y, z]) = 0")), "at most two")
    expect_error(rxPde(paste0(.g, "d/dt(C[x, y]) = 0\nvalue(C, x = 0) = x")), "fixed boundary")
    expect_error(rxPde(paste0(.g, "d/dt(C[x, y]) = 0\nvalue(C, x = 0) = C[x = 1, y = 0.5]")), "fixed boundary")
    expect_error(rxPde(paste0(.g, "d/dt(C[x, y]) = 0\nr[y] <- C[x = 1]")), "indexed as")
    expect_error(rxPde(paste0(.g, "d/dt(C[x, y]) = 0\ncp = integrate(C, x, x)")), "more than once")
    expect_error(rxPde(paste0(.g, "d/dt(C[x]) = 0\nd/dt(B[x, y]) = d2y(C)")), "not on grid")
    expect_error(rxPde(paste0(.g, "d/dt(C[x, y]) = 0\nm[y] <- d2x(C)")), "only defined")
    expect_error(rxPde(paste0(.g, "d/dt(C[x, y]) = 0\nd/dt(C_1[x]) = 0")), "clash")
    expect_error(rxPde(paste0(.g, "d/dt(C[x, y]) = 0\na = C[x = 2, x = 0.75, y = 0.25]")), "indexed as")
    expect_error(rxPde(paste0(.g, "grid(z, 0, 1, 2)\nd/dt(C[x, y]) = 0\nC[x, z](0) = 9")), "not 'x', 'z'")
    ## a gridded variable named like the other coordinate is still gridded
    expect_error(rxPde(paste0(.g, "y[y] <- 10\nd/dt(C[x, y]) = 0\nvalue(C, x = 0) = y")), "fixed boundary")
  })

  test_that("rxPde corner values, integrands and initial conditions", {
    .g <- "grid(x, 0, 1, 2)\ngrid(y, 0, 1, 2)\n"
    ## a corner reads the edge value at the boundary coordinate
    .m <- rxPde(paste0(.g, "d/dt(C[x, y]) = 0\nvalue(C, x = 0) = y\nvalue(C, y = 0) = x\ncp = C[x = 0, y = 0]"))
    expect_true(grepl("cp = (0)", .m, fixed = TRUE))
    ## a point on an edge keeps that edge's value next to a conflicting corner
    .m <- rxPde(paste0(.g, "d/dt(C[x, y]) = 0\nvalue(C, x = 0) = 1\nvalue(C, y = 0) = 0\ncp = C[x = 0.125, y = 0]"))
    expect_true(grepl("cp = (0.5 * (0) + 0.5 * (0))", .m, fixed = TRUE))
    expect_error(rxPde(paste0(.g, "d/dt(C[x, y]) = 0\na = C[x = NULL, x = 0.25, y = 0.25]")), "indexed as")
    ## each integrand term keeps its precedence
    .m <- rxPde(paste0(.g, "d/dt(C[x, y]) = 0\na = integrate(C > 0, x, y)"))
    expect_true(grepl("a = 0.25 * ((C_1_1 > 0) + (C_2_1 > 0) + (C_1_2 > 0) + (C_2_2 > 0))", .m, fixed = TRUE))
    ## a named integrand
    .m <- rxPde("grid(x, 0, 1, 2)\nd/dt(C[x]) = 0\ntot <- integrate(expr = C, x)")
    expect_true(grepl("tot <- 0.5 * (C_1 + C_2)", .m, fixed = TRUE))
    .m <- rxPde("grid(x, 0, 1, 2)\nd/dt(C[x]) = 0\ntot <- integrate(C, grid = x)")
    expect_true(grepl("tot <- 0.5 * (C_1 + C_2)", .m, fixed = TRUE))
    ## C[x](0) sets the cells of states written out by hand
    .m <- rxPde("grid(x, 0, 1, 2)\nd/dt(C_1) = 0\nd/dt(C_2) = 0\nC[x](0) = x")
    expect_true(grepl("C_2(0) = 0.75", .m, fixed = TRUE))
    expect_error(
      rxPde(paste0(.g, "grid(z, 0, 2, 2)\nd/dt(C[x, y]) = 0\nC_1[z](0) = z")),
      "another gridded variable"
    )
  })

  ## u_t = D (u_xx + u_yy) on [0, 1]^2, u = 0 on the edges,
  ## u(x, y, 0) = sin(pi x) sin(pi y): u = exp(-2 D pi^2 t) sin(pi x) sin(pi y)
  .diffErr2 <- function(n) {
    .m <- rxode2(paste0("
      grid(x, from = 0, to = 1, n = ", n, ")
      grid(y, from = 0, to = 1, n = ", n, ")
      d/dt(C[x, y]) = D * (d2x(C) + d2y(C))
      C[x, y](0) = sin(pi * x) * sin(pi * y)
      value(C, x = 0) = 0
      value(C, x = 1) = 0
      value(C, y = 0) = 0
      value(C, y = 1) = 0
      cm = C[x = 0.5, y = 0.5]
    "))
    .s <- rxSolve(.m, c(D = 0.1), et(seq(0, 1, by = 0.5)), atol = 1e-10, rtol = 1e-10)
    max(abs(.s$cm - exp(-2 * 0.1 * pi^2 * .s$time)))
  }

  test_that("2-D diffusion with fixed-value boundaries matches the analytic solution", {
    ## odd n puts x = y = 0.5 on a cell center
    .e <- vapply(c(5L, 15L), .diffErr2, numeric(1))
    expect_lt(.e[1], 3e-2)
    ## second order: error shrinks about 9-fold when h is divided by 3
    expect_lt(.e[2], .e[1] / 5)
  })

  test_that("2-D no-flux boundaries conserve the total and fluxes add their integral", {
    .m <- rxode2("
      grid(x, from = 0, to = 2, n = 6)
      grid(y, from = 0, to = 1, n = 5)
      d/dt(C[x, y]) = D * (d2x(C) + d2y(C)) - v * dx(C) + w * dy(C, \"forward\")
      C[x, y](0) = exp(-10 * ((x - 0.5)^2 + (y - 0.5)^2))
      tot = integrate(C, x, y)
      m[y] <- integrate(C, x)
      tot2 = integrate(m, y)
    ")
    expect_equal(length(rxState(.m)), 30L)
    .s <- rxSolve(.m, c(D = 0.05, v = 0, w = 0), et(seq(0, 5, by = 1)))
    expect_equal(.s$tot, rep(.s$tot[1], length(.s$tot)), tolerance = 1e-6)
    expect_equal(.s$tot2, .s$tot, tolerance = 1e-10)
    ## an inward flux q per unit edge length adds q * (edge length) per time
    .m <- rxode2("
      grid(x, from = 0, to = 2, n = 4)
      grid(y, from = 0, to = 1, n = 3)
      d/dt(C[x, y]) = D * (d2x(C) + d2y(C))
      flux(C, y = 0) = kin
      flux(C, x = 2) = 2 * y
      tot = integrate(C, x, y)
    ")
    .s <- rxSolve(.m, c(D = 0.05, kin = 2), et(seq(0, 5, by = 1)))
    ## edge y = 0 has length 2; edge x = 2 has integral of 2 * y over [0, 1] = 1
    expect_equal(.s$tot, (2 * 2 + 1) * .s$time, tolerance = 1e-6)
  })

  test_that("2-D grids are block banded and solve with the band solver", {
    .m <- rxode2("
      grid(x, from = 0, to = 1, n = 5)
      grid(y, from = 0, to = 1, n = 4)
      d/dt(C[x, y]) = D * (d2x(C) + d2y(C)) - k * C[x, y]
      flux(C, x = 0) = kin
      tot = integrate(C, x, y)
    ")
    expect_equal(.rxStateBandwidth(.m), c(5L, 5L))
    .ev <- et(seq(0, 5, by = 1))
    .p <- c(D = 0.05, k = 0.1, kin = 1)
    .d <- rxSolve(.m, .p, .ev, method = "cvode", cvodeLinSolver = "dense")
    .b <- rxSolve(.m, .p, .ev, method = "cvode", cvodeLinSolver = "band")
    expect_equal(.b$tot, .d$tot, tolerance = 1e-5)
  })

  test_that("2-D grids work in function-form models and piping", {
    f <- function() {
      ini({
        tD <- log(0.1)
        nx <- fix(4)
      })
      model({
        D <- exp(tD)
        grid(x, from = 0, to = 1, n = nx)
        grid(y, from = 0, to = 1, n = 3)
        d/dt(C[x, y]) <- D * (d2x(C) + d2y(C))
        C[x, y](0) <- 1
        tot <- integrate(C, x, y)
      })
    }
    ui <- f()
    expect_equal(length(ui$state), 12L)
    expect_equal(ui$state[1:2], c("C_1_1", "C_2_1"))
    .s <- rxSolve(ui, et(0:2))
    expect_equal(.s$tot, rep(1, 3), tolerance = 1e-6)
    ui2 <- ui |> ini(nx = 6)
    expect_equal(length(ui2$state), 18L)
    ui3 <- ui |> model(grid(y, from = 0, to = 1, n = 2))
    expect_equal(length(ui3$state), 8L)
  })
})
