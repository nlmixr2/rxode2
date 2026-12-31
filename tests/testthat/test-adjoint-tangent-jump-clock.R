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

  # the sum of the last state over the observations, against central differences
  .right <- function(nm, m, ev, p) {
    .mod <- rxode2(m)
    .st <- .mod$state
    .last <- .st[length(.st)]
    .ev <- as.data.frame(ev)
    .ev$id <- 1L
    .no <- sum(.ev$evid == 0)
    .fd <- .adjFdOf(function(q) sum(.tjSolve(.mod, q, .ev)[[.last]]), p)
    .c <- list(list(matrix(rep(as.numeric(.st == .last), each = .no), .no)))
    for (.k in .me) {
      .r <- do.call(rxSolveAdjointSeeded, c(list(m, .ev, p, names(p), .c, method = .k), .tjCtl))
      expect_equal(as.integer(.r$ok), 1L, info = paste(nm, .k))
      expect_equal(unname(.r$grad[[1]][1, ]), unname(.fd), tolerance = 1e-6, info = paste(nm, .k))
    }
  }

  test_that("f() reads the time of a moved dose and no parameter: an expansion without f() derivatives", {
    skip_on_cran()
    .txt <- "d/dt(a) = 0\nd/dt(b) = -k*b\nalag(a) = theta\nf(b) = 1 + 0.1*tafd0()\n"
    .p <- c(k = 0.2, theta = 1)
    .x <- .rxAdjointExpand(.txt, names(.p), slots = FALSE, jac = FALSE)
    expect_false(grepl("rx__adjdF_", .x$text, fixed = TRUE))
    .m <- rxode2(.x$text)
    .jc <- .x$jacComp
    .jac <- c(list(model = .rxAdjointVjpModel(.m, .jc$text)), .jc[c("row", "col", "val", "h2")])
    .ev <- as.data.frame(.two)
    .ev$id <- 1L
    for (.k in c("liblsodaadj", "dop853s")) {
      .c <- list(list(matrix(c(0, 1), 1)))
      .r <- .rxAdjointSeeded(.m, .p, .ev, NULL, .x$np, method = .k, jac = .jac, passes = .c, atol = 1e-10, rtol = 1e-10)
      expect_equal(unname(.r$grad[[1]][[1]][1, ]), exp(-0.6) * c(-3.6, -0.1), tolerance = 1e-6, info = .k)
    }
  })

  test_that("alag() that reads the time of a dose whose lag has only a mixed derivative is declined", {
    skip_on_cran()
    .no <- function(la, lb, p) {
      .txt <- .tjText(paste0("d/dt(a) <- 0\nd/dt(b) <- -b\nalag(a) <- ", la, "\nalag(b) <- ", lb), "eta")
      .st <- rxModelVars(rxode2(.txt))$state
      .ev <- as.data.frame(.two)
      .ev$id <- 1L
      .c <- list(list(matrix(as.numeric(.st == "rx_as_b_eta"), 1)))
      for (.k in .me) {
        .r <- do.call(rxSolveAdjointSeeded, c(list(.txt, .ev, p, names(p), .c, method = .k), .tjCtl))
        expect_equal(as.integer(.r$ok), 0L, info = paste(lb, .k))
      }
    }
    .no("tl * exp(eta)", "1 + 0.5 * tafd0()", c(tl = 0, eta = 0))
    # the time counts through a parameter that is 0
    .no("exp(tl + eta)", "1 + kt * tafd0()", c(kt = 0, tl = 0, eta = 0))
  })

  test_that("alag() with an eta times the time of a dose whose lag has a mixed derivative", {
    skip_on_cran()
    .m <- "d/dt(a) <- 0\nd/dt(b) <- -b\nalag(a) <- tl * exp(eta)\nalag(b) <- 1 + 0.5 * eta * tafd0()"
    # b = exp(-(2 - eta (3 - tl exp(eta)) / 2))
    for (.k in .me) {
      .g <- .grad(.m, .two, c(tl = 0, eta = 0), .k)
      expect_equal(.g, exp(-2) * rbind(c(0, 1.5), c(-0.5, 2.25)), tolerance = 1e-6, info = .k)
    }
  })

  test_that("f() with an ifelse() inside a comparison or a step function", {
    skip_on_cran()
    .e <- as.data.frame(et(amt = 100, cmt = "x") |> et(c(5, 24)))
    .e$WT <- 60
    for (.f in c("1 - 0.3 * (t > tc)", "1 - 0.01 * floor(t / tc)", "1 - 0.01 * (t %% tc)")) {
      .m <- paste0("tc <- ifelse(WT > 70, 8, 12)\nd/dt(x) <- -k * x\nalag(x) <- exp(tl)\nf(x) <- ", .f)
      .right(.f, .m, .e, c(k = 0.1, tl = 0.1))
    }
  })

  test_that("f() with a covariate that the model assigns again, or that sits on a comparison without moving", {
    skip_on_cran()
    .ode <- "\nalag(depot) <- exp(tlag)\nd/dt(depot) <- -depot\nd/dt(cent) <- depot - exp(tcl) * cent"
    .e <- as.data.frame(et(amt = 100, cmt = "depot") |> et(c(2, 8)))
    .e$wt <- 80
    .e$sex <- 1
    .p <- c(tcl = -1, tlag = -1, tf = 0.1)
    .right("assigned", paste0("wt <- wt / 70\nf(depot) <- exp(tf - 0.1 * wt)", .ode), .e, .p)
    .if <- "if (sex == 1) {\n fd <- exp(tf)\n} else {\n fd <- exp(2 * tf)\n}\nf(depot) <- fd"
    .right("sex", paste0(.if, .ode), .e, .p)
    # a condition inside the comparison
    .cr <- "crcl <- wt * ifelse(sex == 1, 0.85, 1)\nf(depot) <- exp(tf) * (1 - 0.3 * (crcl > 60))"
    .right("crcl", paste0(.cr, .ode), .e, .p)
  })

  test_that("second order: an ifelse() inside another function, whose other branch has no value", {
    skip_on_cran()
    .m <- "d/dt(x) <- -k * x\nalag(x) <- exp(tl + eta)\nf(x) <- exp(ifelse(t < 3, 0, -0.1 * (t - 3)^1.3))"
    .e <- et(amt = 1, time = 1, cmt = "x") |> et(6)
    # x = exp(-k (5 - L)), L = exp(tl + eta) = 1
    .k <- 0.2
    .x <- exp(-4 * .k)
    for (.me1 in .me) {
      .g <- .grad(.m, .e, c(k = .k, tl = 0, eta = 0), .me1)
      .w <- .x * rbind(c(-4, .k, .k), c(1 - 4 * .k, .k + .k^2, .k + .k^2))
      expect_equal(.g, .w, tolerance = 1e-6, info = .me1)
    }
    # divided by an ifelse(): f() = 1 - 0.1 / L at the landing time 1 + L
    .m <- "d/dt(x) <- -k * x\nalag(x) <- exp(tl + eta)\ns <- ifelse(t > 1, t - 1, 0)
      f(x) <- ifelse(s > 0.5, 1 - 0.1 / s, 1)"
    .y <- function(q) {
      .l <- exp(q[["tl"]] + q[["eta"]])
      (1 - 0.1 / .l) * exp(-q[["k"]] * (5 - .l))
    }
    .p <- c(k = .k, tl = 0, eta = 0)
    .y2 <- function(q) unname(.adjFdOf(.y, q, "eta"))
    for (.me1 in .me) {
      .g <- .grad(.m, .e, .p, .me1)
      .w <- unname(rbind(.adjFdOf(.y, .p), .adjFdOf(.y2, .p)))
      expect_equal(.g, .w, tolerance = 1e-6, info = .me1)
    }
  })
})
