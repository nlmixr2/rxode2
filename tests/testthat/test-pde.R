rxTest({
  test_that("rxPde leaves models without grid() alone", {
    .m <- "d/dt(a) = -k*a\nb = a"
    expect_identical(rxPde(.m), .m)
    expect_identical(rxPde("grid_x = 3"), "grid_x = 3")
  })

  test_that("rxPde expands states, operators and boundaries", {
    .m <- rxPde(
      "
      grid(x, from = 0, to = 1, n = 4)
      d/dt(C[x]) = D * d2x(C) - k * C[x]
      C[x](0) = x
      flux(C, x = 0) = kin
      value(C, x = 1) = 0
      r[x] <- k * C[x]
      tot <- integrate(C, x)
      cm <- C[x = 0.5]
    "
    )
    .l <- strsplit(.m, "\n")[[1]]
    expect_equal(sum(grepl("^d/dt\\(C_[1-4]\\)", .l)), 4L)
    expect_true(any(grepl("d/dt(C_1) = (D * ((C_2 - C_1)/0.0625) - k * C_1) + (kin)/0.25", .l, fixed = TRUE)))
    expect_true(any(grepl("C_4(0) = 0.875", .l, fixed = TRUE)))
    expect_true(any(grepl("r_3 <- k * C_3", .l, fixed = TRUE)))
    expect_true(any(grepl("tot <- 0.25 * (C_1 + C_2 + C_3 + C_4)", .l, fixed = TRUE)))
    expect_true(any(grepl("cm <- (0.5 * C_2 + 0.5 * C_3)", .l, fixed = TRUE)))
    expect_false(any(grepl("grid|flux|value|d2x", .l)))
    ## upwind first derivatives
    .m <- rxPde("grid(x, 0, 1, 2)\nd/dt(C[x]) = -dx(C)\nvalue(C, x = 0) = cin")
    expect_true(grepl("d/dt(C_1) = -(((C_1) - ((cin)))/0.5)", .m, fixed = TRUE))
    .m <- rxPde("grid(x, 0, 1, 2)\nd/dt(C[x]) = dx(C, \"forward\")\nvalue(C, x = 1) = 2")
    expect_true(grepl("d/dt(C_2) = (((2)) - (C_2))/0.5", .m, fixed = TRUE))
  })

  test_that("rxPde errors are informative", {
    expect_error(rxPde("grid(x, 0, 1, 2.5)\nd/dt(C[x]) = 0"), "positive integer")
    expect_error(rxPde("grid(t, 0, 1, 2)\nd/dt(C[t]) = 0"), "cannot be named")
    expect_error(rxPde("grid(x, 0, 1, 2)\nd/dt(C[x]) = 0\ncp = C"), "integrate")
    expect_error(rxPde("grid(x, 0, 1, 2)\nd/dt(C[x]) = 0\nflux(C, x = 0.5) = 1"), "boundary")
    expect_error(rxPde("grid(x, 0, 1, 2)\nd/dt(C[x]) = 0\nflux(B, x = 0) = 1"), "gridded state")
    expect_error(rxPde("grid(x, 0, 1, 2)\nd/dt(C[x]) = 0\nC_1 = 3"), "clash")
    expect_error(rxPde("grid(x, 0, 1, 2)\nd/dt(C[x]) = 0\ncp = d2x(C)"), "only defined")
    expect_error(rxPde("grid(x, 0, 1, 2)\nd/dt(C[x]) = 0\nC[x] <- 1"), "gridded state")
    expect_error(rxPde("grid(x, 0, 1, 2)\ngrid(y, 0, 1, 3)\nr[x] <- 1\nr[y] <- 2"), "grids")
    expect_error(rxPde("grid(x, 0, 1, 2)\nr[x] <- 1\nd/dt(r[x]) = 0"), "more than once")
    expect_error(rxPde("grid(x, 0, 1, 2)\nd/dt(C[x]) = 0\nvalue(C, x = 0) = C[x = 1]"), "fixed boundary")
    expect_error(rxPde("grid(x, 0, 1, 2)\nd/dt(C[x]) = 0\nd/dt(C_1[x]) = 0"), "clash")
    expect_error(rxPde("grid(x, 0, 1, 2)\nd/dt(C[x]) = 0\nif (a) {C_2 = 1}"), "clash")
    ## per-cell properties may name the expanded states
    .m <- rxPde("grid(x, 0, 1, 2)\nd/dt(C[x]) = 0\nalag(C_1) = 2\nC_2(0) = 1")
    expect_true(grepl("alag(C_1) = 2", .m, fixed = TRUE))
    ## mixed numeric and symbolic bounds
    .m <- rxPde("grid(x, 0.1 + 0.2, L, 2)\nd/dt(C[x]) = d2x(C)\nvalue(C, x = 0.3) = 1")
    expect_true(grepl("(1)", .m, fixed = TRUE))
    ## a flux() may read a value() given after it
    .m <- rxPde("grid(x, 0, 1, 2)\nd/dt(C[x]) = 0\nflux(C, x = 0) = C[x = 1]\nvalue(C, x = 1) = cin")
    expect_true(grepl("d/dt(C_1) = (0) + ((cin))/0.5", .m, fixed = TRUE))
  })

  test_that("integrate() over a very large grid expands (#2392)", {
    .syms <- function(n) lapply(paste0("C_", seq_len(n)), as.name)
    expect_equal(deparse1(.rxPdeSum(.syms(4))), "C_1 + C_2 + C_3 + C_4")
    expect_equal(deparse1(.rxPdeSum(.syms(5), chunk = 2L)), "((C_1 + C_2) + (C_3 + C_4)) + ((C_5))")
    .n <- 70000L
    .txt <- rxPde(paste0("grid(x, 0, 1, ", .n, ")\nd/dt(C[x]) = -C[x]\ntot = integrate(C, x)"))
    .tot <- str2lang(sub(".*\ntot = ", "", .txt))
    expect_equal(eval(.tot, as.list(setNames(rep(2, .n), paste0("C_", seq_len(.n))))), 2)
  })
})

rxTest({
  test_that("integrate() over a very large grid expands (#2392)", {
    .syms <- function(n) lapply(paste0("C_", seq_len(n)), as.name)
    expect_equal(deparse1(.rxPdeSum(.syms(4))), "C_1 + C_2 + C_3 + C_4")
    expect_equal(deparse1(.rxPdeSum(.syms(5), chunk = 2L)), "((C_1 + C_2) + (C_3 + C_4)) + ((C_5))")
    .n <- 70000L
    .txt <- rxPde(paste0("grid(x, 0, 1, ", .n, ")\nd/dt(C[x]) = -C[x]\ntot = integrate(C, x)"))
    .tot <- str2lang(sub(".*\ntot = ", "", .txt))
    expect_equal(eval(.tot, as.list(setNames(rep(2, .n), paste0("C_", seq_len(.n))))), 2)
  })
})
