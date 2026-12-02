rxTest({
  # ros4 solves a forward-sensitivity system with one n x n LU per step (block
  # forward substitution over the sensitivity blocks); its states and
  # sensitivities must match dop853's
  .m1 <- "ka <- exp(lka)\ncl <- exp(lcl)\nv <- exp(lv)
d/dt(depot) <- -ka*depot
d/dt(center) <- ka*depot - cl/v*center
cp <- center/v"
  .p1 <- c(lka = 0.45, lcl = 1, lv = 3.45)
  .m2 <- "ka <- exp(lka)\ncl <- exp(lcl)\nv <- exp(lv)\nq <- exp(lq)\nvp <- exp(lvp)
d/dt(depot) <- -ka*depot
d/dt(center) <- ka*depot - cl/v*center - q/v*center + q/vp*periph
d/dt(periph) <- q/v*center - q/vp*periph
cp <- center/v"
  .p2 <- c(lka = 0.1, lcl = 1, lv = 3, lq = 1.5, lvp = 4)
  .ev <- et(amt = 320, cmt = "depot") |>
    et(amt = 100, cmt = "center", time = 12, dur = 2) |>
    et(c(0.25, 0.5, 1, 2, 4, 6, 8, 12, 13, 14, 16, 24, 36))

  .sens <- function(txt, p, method) {
    .s <- as.data.frame(rxSolve(
      rxode2(txt, calcSens = names(p)),
      .ev,
      params = p,
      method = method,
      atol = 1e-10,
      rtol = 1e-10,
      cores = 1
    ))
    .s[, -1, drop = FALSE]
  }

  test_that("ros4 forward sensitivities match dop853 (1 and 2 compartments)", {
    for (.k in list(list(.m1, .p1), list(.m2, .p2))) {
      .r <- .sens(.k[[1]], .k[[2]], "ros4")
      .d <- .sens(.k[[1]], .k[[2]], "dop853")
      .sn <- grep("^rx__sens_", names(.r), value = TRUE)
      expect_true(length(.sn) >= 2 * length(.k[[2]]))
      expect_equal(.r, .d, tolerance = 1e-6)
      expect_gt(max(abs(as.matrix(.r[, .sn]))), 1)
    }
  })

  test_that("ros4 states do not depend on the sensitivities riding along", {
    .r <- .sens(.m2, .p2, "ros4")
    .s <- as.data.frame(rxSolve(rxode2(.m2), .ev, params = .p2, method = "ros4", atol = 1e-10, rtol = 1e-10, cores = 1))
    expect_equal(.r[, c("depot", "center", "periph")], .s[, c("depot", "center", "periph")], tolerance = 1e-6)
  })

  test_that("ros4 sensitivities are the same across threads and subjects", {
    .f <- rxode2(.m1, calcSens = names(.p1))
    .ev2 <- do.call(
      rbind,
      lapply(1:4, function(i) {
        .e <- as.data.frame(et(amt = 100 * i, cmt = "depot") |> et(c(1, 2, 4, 8, 24)))
        .e$id <- i
        .e
      })
    )
    .a <- rxSolve(.f, .ev2, params = .p1, method = "ros4", cores = 1)
    .b <- rxSolve(.f, .ev2, params = .p1, method = "ros4", cores = 2)
    expect_identical(as.data.frame(.a), as.data.frame(.b))
  })

  test_that("ros4 sensitivities are accurate when the state LU pivots", {
    # strong coupling into a later state: the n x n LU swaps rows past the
    # first column, so the block solve must apply every swap before the
    # forward substitution
    .m3 <- "ka <- exp(lka)\nk2 <- exp(lk2)
d/dt(a) <- -ka*a
d/dt(b) <- 0.5*ka*a - 0.1*b
d/dt(c) <- 2*ka*a + 50*b - k2*c"
    .p3 <- c(lka = log(0.1), lk2 = 0)
    .ev3 <- et(amt = 10, cmt = "a") |> et(c(1, 5, 10, 20, 50, 100, 200))
    .f <- rxode2(.m3, calcSens = names(.p3))
    .s <- function(method, tol) {
      as.matrix(as.data.frame(rxSolve(.f, .ev3, params = .p3, method = method, atol = tol, rtol = tol, cores = 1))[,
        -1
      ])
    }
    .r <- .s("ros4", 1e-6)
    .d <- .s("dop853", 1e-12)
    expect_lt(max(abs(.r - .d) / pmax(1, abs(.d))), 2e-5)
  })

  test_that("ros4 forward sensitivities match dop853 when d/dt() reads time", {
    # the df/dt term rides along with the block solve
    .m4 <- "ka <- exp(lka)\ncl <- exp(lcl)\nv <- exp(lv)
d/dt(depot) <- -ka*depot
d/dt(center) <- ka*depot - cl*(1 + 0.5*sin(t))/v*center"
    .r <- .sens(.m4, .p1, "ros4")
    .d <- .sens(.m4, .p1, "dop853")
    expect_equal(.r, .d, tolerance = 1e-6)
  })

  test_that("the ros4 stepper scratch is a per-thread memory component", {
    .ev1 <- et(amt = 320, cmt = "depot") |> et(c(1, 2, 4))
    .f <- rxode2(.m1, calcSens = names(.p1))
    .w <- function(method, cores) {
      .e <- rxMemoryEstimate(.ev1, model = .f, control = rxControl(method = method, cores = cores))
      if (is.null(.e$ros4Work)) 0 else as.numeric(.e$ros4Work)
    }
    expect_gt(.w("ros4", 1L), 0)
    expect_equal(.w("ros4", 4L), 4 * .w("ros4", 1L))
    # ros4 as the stiff secondary of a composite
    expect_equal(.w("dop853+ros4", 4L), .w("ros4", 4L))
    expect_equal(.w("dop853", 1L), 0)
    expect_equal(.w("liblsoda", 1L), 0)
  })
})
