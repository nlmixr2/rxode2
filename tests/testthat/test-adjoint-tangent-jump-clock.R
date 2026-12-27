# The mixed rows of an f() or alag() that reads the time of another dose, which a parameter moves; an ifelse() whose
# other branch has no value; a solve with an absolute tolerance only
rxTest({
  .me <- c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")
  # d y / d cs of the last state and of its eta tangent, at the only observation
  .grad <- function(base, ev, p, me) {
    .txt <- .tjText(base, "eta")
    .st <- rxModelVars(rxode2(.txt))$state
    .last <- rxModelVars(rxode2(base))$state
    .last <- .last[length(.last)]
    .ev <- as.data.frame(ev)
    .ev$id <- 1L
    .set <- lapply(c(.last, paste0("rx_as_", .last, "_eta")), function(.s) list(matrix(as.numeric(.st == .s), 1)))
    .r <- do.call(rxSolveAdjointSeeded, c(list(.txt, .ev, p, names(p), .set, method = me), .tjCtl))
    expect_equal(as.integer(.r$ok), 1L, info = me)
    unname(rbind(.r$grad[[1]][1, ], .r$grad[[2]][1, ]))
  }
  .two <- et(amt = 1, time = 0, cmt = "a") |> et(amt = 1, time = 3, cmt = "b") |> et(6)

  test_that("f() reads the time of a dose that a parameter moves: the mixed derivative at eta = 0", {
    skip_on_cran()
    .m <- "d/dt(a) <- 0\nd/dt(b) <- 0\nalag(a) <- theta\nf(b) <- 1 + eta * tafd0()"
    # b = 1 + eta (3 - theta)
    for (.k in .me) {
      for (.e in c(0, 0.05)) {
        .g <- .grad(.m, .two, c(theta = 1, eta = .e), .k)
        expect_equal(.g, rbind(c(-.e, 2), c(-1, 0)), tolerance = 1e-6, info = paste(.k, .e))
      }
    }
  })

  test_that("alag() reads the time of a dose that a parameter moves: the mixed derivative", {
    skip_on_cran()
    .m <- "d/dt(a) <- 0\nd/dt(b) <- -b\nalag(a) <- theta\nalag(b) <- 1 + eta * tafd0()"
    # b = exp(-(2 - eta (3 - theta)))
    for (.k in .me) {
      for (.e in c(0, 0.05)) {
        .g <- .grad(.m, .two, c(theta = 1, eta = .e), .k)
        .b <- exp(-2 + 2 * .e)
        expect_equal(.g, .b * rbind(c(-.e, 2), c(-1 - 2 * .e, 4)), tolerance = 1e-6, info = paste(.k, .e))
      }
    }
  })

  test_that("the branch of an ifelse() in f() that is not taken is not evaluated", {
    skip_on_cran()
    .m <- "d/dt(x) <- -x * exp(eta)\nalag(x) <- exp(theta)\nf(x) <- ifelse(t < 3, 1, sqrt(t - 3))"
    .e <- et(amt = 1, time = 1, cmt = "x") |> et(4)
    for (.k in .me) {
      .g <- .grad(.m, .e, c(theta = 0, eta = 0), .k)
      expect_equal(.g, exp(-2) * rbind(c(1, -2), c(-1, 2)), tolerance = 1e-6, info = .k)
    }
  })

  test_that("rtol = 0 (an absolute tolerance only) solves", {
    skip_on_cran()
    .m <- "d/dt(depot) <- -ka * depot\nd/dt(cent) <- ka * depot - k * cent"
    .p <- c(ka = 1.2, k = 0.13)
    .t <- c(1, 4, 12)
    .e <- et(amt = 100, cmt = "depot") |> et(.t)
    .c <- function(p) 100 * p[["ka"]] / (p[["ka"]] - p[["k"]]) * (exp(-p[["k"]] * .t) - exp(-p[["ka"]] * .t))
    .fd <- .adjFdOf(.c, .p)
    for (.k in .me) {
      .a <- as.data.frame(rxSolveAdjointRk4(
        .m,
        .e,
        params = .p,
        calcSens = names(.p),
        method = .k,
        atol = 1e-8,
        rtol = 0
      ))
      .g <- unname(as.matrix(.a[paste0("rx__sens_cent_BY_", names(.p), "__")]))
      expect_equal(.g, unname(.fd), tolerance = 1e-6, info = .k)
    }
  })
})
