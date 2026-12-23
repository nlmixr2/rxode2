rxTest({
  # A derivative is read where the solve read the value: the moment, the record, its covariates and dose history.
  # Seeded gradients against 4th order central differences of the plain solve.
  .tol <- list(atol = 1e-12, rtol = 1e-12)
  .check <- function(txt, ev, p, method, ..., h = 1e-4) {
    m <- rxode2(txt)
    ev$id <- 1L
    .y <- function(q) {
      .s <- do.call(rxSolve, c(list(m, q, ev), .tol, list(...)))
      as.matrix(as.data.frame(.s)[, rxModelVars(m)$state, drop = FALSE])
    }
    set.seed(11)
    .w <- matrix(stats::rnorm(length(.y(p))), nrow(.y(p)))
    .fd <- vapply(
      names(p),
      function(n) {
        .f <- function(d) {
          q <- p
          q[n] <- q[n] + d
          sum(.w * .y(q))
        }
        (-.f(2 * h) + 8 * .f(h) - 8 * .f(-h) + .f(-2 * h)) / (12 * h)
      },
      numeric(1)
    )
    .r <- do.call(rxSolveAdjointSeeded, c(list(txt, ev, p, names(p), list(list(.w)), method = method), .tol, list(...)))
    expect_equal(.r$ok, 1L)
    expect_equal(unname(.r$grad[[1]][1, ]), unname(.fd), tolerance = 1e-5, info = paste(method, txt))
  }
  .reset <- data.frame(
    time = c(0, 1, 4, 10, 0, 2, 3, 12),
    evid = c(1, 0, 0, 0, 3, 1, 0, 0),
    amt = c(10, 0, 0, 0, 0, 10, 0, 0)
  )

  test_that("after a time reset the backward pass reads the model on the clock the solve did", {
    for (.m in c("liblsodaadj", "dop853s")) {
      for (.txt in c(
        "d/dt(cent) = -kel*cent*(1+th*t)",
        "d/dt(cent) = -kel*cent\nf(cent) = 1+th*t",
        "d/dt(cent) = -kel*cent\nalag(cent) = th*(1+t)"
      )) {
        .check(.txt, .reset, c(kel = 0.2, th = 0.3), .m)
      }
    }
  })

  test_that("dF is read with the covariates of its own record", {
    .ev <- data.frame(time = c(2, 2, 3, 4), evid = c(1, 1, 0, 0), amt = c(100, 100, 0, 0), WT = c(10, 20, 20, 20))
    for (.m in c("liblsodaadj", "dop853s")) {
      .check("d/dt(cent) = -k*cent\nf(cent) = th*WT", .ev, c(k = 0.2, th = 0.1), .m)
    }
  })

  test_that("a comparison in f() has no derivative of its own", {
    .ev <- data.frame(time = c(0, 1.5, 2, 4), evid = c(1, 0, 0, 0), amt = c(100, 0, 0, 0))
    .txt <- "d/dt(cent) = -exp(tcl)*cent\nf(cent) = ifelse(t > th, 0.5+0.1*t, 0.5)\nalag(cent) = exp(tl)"
    for (.m in c("liblsodaadj", "dop853s")) {
      .check(.txt, .ev, c(tcl = log(0.2), th = 0.9999, tl = 0), .m, h = 1e-6)
    }
  })

  test_that("a delay() model whose tangent states move at its doses is refused", {
    .txt <- "d/dt(cent) = -exp(lk)*delay(cent, 1)\nd/dt(rx_as_cent_eta) = -exp(lk)*delay(rx_as_cent_eta, 1)\nf(cent) = exp(eta)"
    .ev <- data.frame(time = c(0, 2, 3, 5), evid = c(1, 0, 1, 0), amt = c(100, 0, 50, 0), id = 1L)
    .r <- rxSolveAdjointSeeded(
      .txt,
      .ev,
      c(lk = log(0.3), eta = 0.2),
      c("lk", "eta"),
      list(list(matrix(1, 2, 2))),
      method = "dop853s"
    )
    expect_equal(.r$ok, 0L)
  })

  test_that("a lagged dose landing on a jump of its f() is refused", {
    .txt <- "d/dt(cent) = -exp(lk)*cent\nf(cent) = exp(tf-0.1*WT)\nalag(cent) = exp(tl)"
    .ev <- data.frame(time = c(0, 2, 4, 6), evid = c(1, 0, 0, 0), amt = c(100, 0, 0, 0), WT = c(1, 2, 1, 1), id = 1L)
    .w <- list(list(matrix(1, 3, 1)))
    for (.m in c("liblsodaadj", "dop853s")) {
      .r <- rxSolveAdjointSeeded(
        .txt,
        .ev,
        c(lk = log(0.2), tf = 0.1, tl = log(2)),
        c("lk", "tf", "tl"),
        .w,
        method = .m,
        covsInterpolation = "midpoint"
      )
      expect_equal(.r$ok, 0L)
    }
  })
})
