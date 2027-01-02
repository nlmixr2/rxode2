rxTest({
  test_that("rxOptExpr() writes if/while blocks that give the same solution", {
    ev <- et(amt = 10) |> et(0:4)
    p <- c(a = 0.1, b = 0.2, wt = 7)
    for (m in c(
      "w = 1\nif (wt > 10) {\n w = exp(a+b) + exp(a+b)\n}\nz = exp(a+b)\nd/dt(central) = -0.1*w*z*central",
      "w = 1\nif (wt > 10) {\n w = 2\n} else if (wt > 5) {\n w = exp(a+b)*exp(a+b)\n} else {\n w = 3\n}\nz = exp(a+b)\nd/dt(central) = -0.1*w*z*central",
      "i = 0\nk = 0\nwhile (i < 3) {\n i = i + 1\n k = k + exp(a+b) + i*i + i*i\n}\nz = exp(a+b) + i*i\nd/dt(central) = -0.01*k*z*central/wt"
    )) {
      opt <- rxOptExpr(m)
      expect_equal(
        rxSolve(rxode2(opt), p, ev)$central,
        rxSolve(rxode2(m), p, ev)$central
      )
    }
  })

  test_that("rxOptExpr() reads a model with mtime()", {
    m <- "mtime(m1) <- exp(a) + exp(a)\nw = exp(a)\nif (t >= m1) {\n w = 2*exp(a)\n}\nd/dt(central) = -0.1*w*central"
    ev <- et(amt = 10) |> et(0:4)
    expect_equal(
      rxSolve(rxode2(rxOptExpr(m)), c(a = 0.1), ev)$central,
      rxSolve(rxode2(m), c(a = 0.1), ev)$central
    )
  })

  test_that("podo0() in alag() is the same with calcSens", {
    mod <- "d/dt(depot) = -exp(lka)*depot
d/dt(central) = exp(lka)*depot - exp(lcl - lv)*central
alag(depot) = tw + 0.002*podo0()"
    plain <- rxode2(mod)
    sens <- rxode2(mod, calcSens = "tw")
    ev <- et(amt = 100, cmt = "depot") |>
      et(amt = 100, cmt = "depot", time = 4) |>
      et(c(2.25, 4.75, 5.25))
    p <- c(lka = 0, lcl = 0, lv = 2.5, tw = 0.5)
    s <- function(m, d = 0) {
      p["tw"] <- p[["tw"]] + d
      rxSolve(m, p, ev, method = "dop853", atol = 1e-11, rtol = 1e-11)
    }
    a <- s(sens)
    expect_equal(a$depot, s(plain)$depot, tolerance = 1e-7)
    expect_equal(a$rx__sens_depot_BY_tw__, (s(plain, 1e-5)$depot - s(plain, -1e-5)$depot) / 2e-5, tolerance = 1e-5)
  })

  test_that("calcSens keeps the model time of mtime() over an earlier assignment", {
    for (m in c("m1 <- p\nmtime(m1) <- 4\n", "m1 = 3\nmtime(m1) <- 4\n")) {
      m <- paste0(m, "d/dt(x) <- -m1*p*x/30\nx(0) <- 1")
      ev <- et(c(0, 2, 5))
      s <- rxSolve(rxode2(m, calcSens = "p"), c(p = 3), ev)
      u <- rxSolve(rxode2(m), c(p = 3), ev)
      expect_equal(s$time, u$time)
      expect_equal(s$m1, u$m1)
      expect_equal(s$x, u$x, tolerance = 1e-5)
    }
  })

  test_that("third order refuses dosenum()/podo()/dose() with a moving alag()", {
    p <- c("tcl", "tl")
    for (r in c("dosenum()", "podo(central)", "dose(central)")) {
      m <- paste0("alag(central) <- exp(tl)\nd/dt(central) <- -exp(tcl)*(1 + 0.001*", r, ")*central")
      expect_error(
        rxode2(m, calcSens = p, calcSens2 = p, calcSens3 = p),
        "third-order sensitivities are not supported.*dosenum"
      )
    }
    # a dose time that does not move is served
    m <- "alag(central) <- 0.5\nd/dt(central) <- -exp(tcl + tl)*(1 + 0.3*dosenum())*central"
    expect_s3_class(rxode2(m, calcSens = p, calcSens2 = p, calcSens3 = p), "rxode2")
  })

  test_that("rxSolveAdjoint() follows a variable that lag() reads", {
    ev <- et(amt = 1) |> et(c(0.5, 1, 2))
    for (m in c(
      "z = 3*k\nw = lag(z)\nd/dt(a) = -0.3*a\nf(a) = z",
      "z = 3*k\nw = lag(z)\nd/dt(a) = -0.3*a\nf(a) = z*k",
      "z = 3*k\nw = lag(z)\nd/dt(a) = -z*a"
    )) {
      mod <- rxode2(m)
      s <- function(k) rxSolve(mod, c(k = k), ev, atol = 1e-12, rtol = 1e-12)$a
      expect_equal(
        rxSolveAdjoint(mod, c(k = 2.1), ev, calcSens = "k", atol = 1e-12, rtol = 1e-12)$rx__sens_a_BY_k__,
        (s(2.1 + 1e-5) - s(2.1 - 1e-5)) / 2e-5,
        tolerance = 1e-3
      )
    }
  })

  test_that("rxOptExpr() shares nothing that a block changes", {
    p <- c(a = 1, b = 2, c0 = 3, ka = 0.5, tcl = 2, tv = 10, sex = 1)
    for (m in c(
      "i = 0\ny = 0\nwhile (i < 3) {\n y = y + exp(-i*ka)\n i = i + 1\n}",
      "cl = tcl\nv = tv\nif (sex > 0) {\n cl = tcl*0.5\n} else {\n ke0 = cl/v\n}\ny = cl/v",
      "x = a\nif (b > 1) {\n if (c0 > 1) {\n  x = 2*a\n }\n y = exp(x) + x*exp(x)\n} else {\n y = 0\n}"
    )) {
      m <- paste0(m, "\nd/dt(central) = -0.01*y*central")
      s <- function(m) rxSolve(rxode2(m), p, et(amt = 10) |> et(0:2), returnType = "data.frame")$y
      expect_equal(s(rxOptExpr(m)), s(m))
      # a model with blocks is not split into chunks
      withr::with_options(list(rxode2.optExprChunkChars = 0L), expect_equal(s(rxOptExpr(m, chunkLines = 3L)), s(m)))
    }
    # what no line changes is still shared
    expect_match(
      rxOptExpr("k = exp(a)\nif (b > 1) {\n y = exp(k+b)\n}\nz = exp(k+b)\nd/dt(x) = -y*z*x"),
      "~exp\\("
    )
  })

  test_that("rxOptExpr() does not share a d/dt() read", {
    for (cse in c(TRUE, FALSE)) {
      withr::local_options(list(rxode2.optExprC = cse))
      m <- "d/dt(x) = -a*x\ny = exp(d/dt(x)) + 2*exp(d/dt(x))"
      s <- function(m) rxSolve(rxode2(m), c(a = 0.1), et(amt = 10) |> et(0:2))$y
      expect_equal(s(rxOptExpr(m)), s(m))
    }
  })

  test_that("the adjoint builds follow a variable that lag() reads, also in x(0)", {
    m <- "z = 3*k\nw = lag(z)\na(0) = z\nd/dt(a) = -z*a"
    mod <- rxode2(m)
    ev <- et(amt = 1) |> et(c(0.5, 1, 2))
    s <- function(k) rxSolve(mod, c(k = k), ev, atol = 1e-12, rtol = 1e-12)$a
    expect_equal(
      rxSolveAdjoint(mod, c(k = 0.7), ev, calcSens = "k", atol = 1e-12, rtol = 1e-12)$rx__sens_a_BY_k__,
      (s(0.7 + 1e-5) - s(0.7 - 1e-5)) / 2e-5,
      tolerance = 1e-3
    )
    # the reference build: d(-3*k*a)/dk
    expect_equal(c(.rxDiscreteAdjointBuild(m, "k")$FPe(c(a = 2), c(k = 0.7))), -6)
  })
})
