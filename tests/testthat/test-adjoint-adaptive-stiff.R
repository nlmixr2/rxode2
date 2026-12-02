rxTest({
  # sdirk43s, ros4s and ros43s step adaptively as sdirk43, ros4 and ros43 do; the seeded
  # discrete adjoint transposes the accepted steps (their sizes are frozen, as for dop853s).
  # Oracle: Richardson central differences of the computed objective on the recorded
  # (frozen) steps (.rxAutoFreeze: 1 records, 2 replays), solved on the plain model.
  .fz <- function(m, n = 1L) invisible(.Call(`_rxode2_rxAutoFreeze`, as.integer(m), as.integer(n), PACKAGE = "rxode2"))
  .rel <- function(a, b) max(abs(a - b) / pmax(abs(b), 1e-3 * max(abs(b))))

  # stiff 3-compartment Michaelis-Menten model: modeled lag and bioavailability, two doses
  .mods <- list(
    mm3 = list(
      txt = paste("d/dt(depot) = -exp(lka)*depot",
        "d/dt(center) = exp(lka)*depot - exp(lvm)*center/(exp(lkm)+center) - exp(lk12)*center + exp(lk21)*periph",
        "d/dt(periph) = exp(lk12)*center - exp(lk21)*periph",
        "alag(depot) = exp(llag)", "f(depot) = 1/(1+exp(-lf))", sep = "\n"),
      cs = c("lka", "lvm", "lkm", "lk12", "lk21", "llag", "lf"),
      pr = c(lka = 0.2, lvm = 2, lkm = 1.5, lk12 = log(40), lk21 = log(20), llag = log(0.33), lf = 0.4),
      ev = et(amt = 100, cmt = "depot") |>
        et(amt = 60, cmt = "depot", time = 5) |>
        et(c(0.5, 1, 2, 4, 6, 8, 12, 24))
    ),
    # a bolus, then a fixed-rate infusion into the central compartment
    inf = list(
      txt = paste("d/dt(depot) = -exp(lka)*depot",
        "d/dt(center) = exp(lka)*depot - exp(lvm)*center/(exp(lkm)+center) - exp(lk12)*center + exp(lk21)*periph",
        "d/dt(periph) = exp(lk12)*center - exp(lk21)*periph", sep = "\n"),
      cs = c("lka", "lvm", "lkm", "lk12", "lk21"),
      pr = c(lka = 0.3, lvm = 1.5, lkm = 1, lk12 = log(2), lk21 = log(1)),
      ev = et(amt = 100, cmt = "depot") |>
        et(amt = 50, rate = 20, cmt = "center", time = 6) |>
        et(c(0.5, 1, 2, 4, 6, 7, 8.5, 12, 24))
    ),
    # quasi-equilibrium target-mediated disposition: a fast binding step
    tmdd = list(
      txt = paste("d/dt(L) = -exp(lkon)*L*R + exp(lkoff)*C - exp(lkel)*L",
        "d/dt(R) = exp(lksyn) - exp(lkdeg)*R - exp(lkon)*L*R + exp(lkoff)*C",
        "d/dt(C) = exp(lkon)*L*R - (exp(lkoff) + exp(lkint))*C", "R(0) = exp(lksyn - lkdeg)", sep = "\n"),
      cs = c("lkon", "lkoff", "lkel", "lksyn", "lkdeg", "lkint"),
      pr = c(lkon = log(30), lkoff = log(0.5), lkel = log(0.3), lksyn = log(0.2), lkdeg = log(0.1), lkint = log(0.4)),
      ev = et(amt = 5, cmt = "L") |> et(amt = 3, cmt = "L", time = 8) |> et(c(0.5, 1, 2, 4, 6, 8.5, 12, 24)))
  )

  # the seeded gradient of the first subject's cover against the frozen-step differences;
  # dense: the stiff expansion's Jacobian lhs; mf: a VJP-only expansion with the companion
  # (the Rosenbrock methods differentiate W through its HVP block)
  .check <- function(M, method, mf, tol = 1e-8) {
    mb <- rxode2(M$txt)
    .so <- list(method = method, atol = tol, rtol = tol)
    x <- if (mf) .rxAdjointExpand(mb, M$cs, slots = FALSE, vjp = TRUE, jac = FALSE, hvp = M$cs) else
      .rxAdjointExpand(mb, M$cs, stiff = TRUE, slots = FALSE)
    m <- rxode2(x$text)
    v <- if (mf) .rxAdjointVjpModel(m, x$vjpText)
    set.seed(3)
    nobs <- sum(is.na(as.data.frame(M$ev)$amt))
    cov <- matrix(rnorm(nobs * x$ns), nobs, x$ns)
    on.exit(.fz(0L), add = TRUE)
    .fz(1L)
    g <- do.call(.rxAdjointSeeded, c(list(m, M$pr, M$ev, cov, x$np, vjp = v, rosHp = if (mf) seq_along(M$cs) - 1L), .so))
    .fz(0L)
    expect_equal(g$ok, 1L)
    if (mf) expect_equal(g$vjpUsed, 1L)
    J <- function(p) {
      .fz(2L)
      d <- do.call(rxSolve, c(list(mb, p, M$ev, returnType = "data.frame", addDosing = FALSE), .so))
      sum(cov * as.matrix(d[, x$st]))
    }
    fd <- function(h) vapply(M$cs, function(k) {
      p <- M$pr; q <- M$pr; p[k] <- p[k] + h; q[k] <- q[k] - h
      (J(p) - J(q)) / (2 * h)
    }, 0)
    r <- (4 * fd(5e-5) - fd(1e-4)) / 3
    list(err = .rel(as.vector(g$grad), r), grad = g$grad)
  }

  test_that("sdirk43s seeded gradient = Richardson differences on its frozen steps", {
    skip_on_cran()
    for (.n in names(.mods)) expect_lt(.check(.mods[[.n]], "sdirk43s", FALSE, 1e-6)$err, 1e-7, label = .n)
  })

  test_that("ros4s / ros43s seeded gradient = Richardson differences on their frozen steps", {
    skip_on_cran()
    skip_if_not_installed("symengine")
    for (.meth in c("ros4s", "ros43s")) for (.mf in c(FALSE, TRUE)) for (.n in names(.mods))
      expect_lt(.check(.mods[[.n]], .meth, .mf)$err, 1e-7, label = paste(.meth, if (.mf) "matrix-free" else "dense", .n))
  })

  test_that("adaptive stiff seeded gradients: 1 and 4 threads are identical", {
    skip_on_cran()
    skip_if_not_installed("symengine")
    M <- .mods$mm3
    mb <- rxode2(M$txt)
    x <- .rxAdjointExpand(mb, M$cs, slots = FALSE, vjp = TRUE, jac = FALSE, hvp = M$cs)
    m <- rxode2(x$text)
    v <- .rxAdjointVjpModel(m, x$vjpText)
    ev1 <- as.data.frame(M$ev)
    ev <- do.call(rbind, lapply(1:4, function(i) cbind(ev1, id = i)))
    prm <- do.call(rbind, lapply(1:4, function(i) as.data.frame(t(M$pr + c(0, 0.1, 0, 0, 0, 0, 0) * i))))
    set.seed(5)
    cov <- lapply(1:4, function(i) matrix(rnorm(8 * x$ns), 8, x$ns))
    for (.meth in c("ros4s", "ros43s")) {
      one <- .rxAdjointSeeded(m, prm, ev, cov, x$np, method = .meth, atol = 1e-8, rtol = 1e-8, vjp = v,
        rosHp = seq_along(M$cs) - 1L, cores = 1L)
      four <- .rxAdjointSeeded(m, prm, ev, cov, x$np, method = .meth, atol = 1e-8, rtol = 1e-8, vjp = v,
        rosHp = seq_along(M$cs) - 1L, cores = 4L)
      expect_equal(one$ok, rep(1L, 4), label = .meth)
      expect_identical(four$grad, one$grad, label = .meth)
    }
    x2 <- .rxAdjointExpand(mb, M$cs, stiff = TRUE, slots = FALSE)
    m2 <- rxode2(x2$text)
    cov2 <- lapply(1:4, function(i) matrix(rnorm(8 * x2$ns), 8, x2$ns))
    one <- .rxAdjointSeeded(m2, prm, ev, cov2, x2$np, method = "sdirk43s", atol = 1e-6, rtol = 1e-6, cores = 1L)
    four <- .rxAdjointSeeded(m2, prm, ev, cov2, x2$np, method = "sdirk43s", atol = 1e-6, rtol = 1e-6, cores = 4L)
    expect_equal(one$ok, rep(1L, 4))
    expect_identical(four$grad, one$grad)
  })
})
