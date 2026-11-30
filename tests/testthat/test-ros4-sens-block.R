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
})
