# The dose clock (tad(), tlast(), tafd()) in the equations, next to a dose that a modeled alag() moves (#3224): the
# jump reads them just after the dose (tad() > 0 is true there) and an older dose from the left.
rxTest({
  .t <- c(1, 4, 7, 9)
  .ev <- as.data.frame(et(amt = 100, time = 0) |> et(amt = 60, time = 5) |> et(.t))
  .ev$id <- 1L
  .p <- c(tl = -0.7)
  .solve <- function(m, p = .p) rxSolve(m, p, .ev, atol = 1e-12, rtol = 1e-12, maxsteps = 500000L)
  .diff <- function(f, h) (f(.p + h) - f(.p - h)) / (2 * h)
  .mod <- function(ka) paste0("ka <- 0.5\n", ka, "\nalag(cent) <- exp(tl)\nd/dt(cent) <- -ka*cent")
  .adjoint <- function(txt) {
    rxSolveAdjointRk4(txt, .ev, params = .p, calcSens = "tl", method = "liblsodaadj", atol = 1e-12, rtol = 1e-12)
  }

  test_that("tad() > 0 in the equations matches the closed form", {
    skip_on_cran()
    .txt <- .mod("if (tad() > 0) {\nka <- 0.5 + 0.3*exp(-tad())\n}")
    .a <- function(s) 0.5 * s + 0.3 * (1 - exp(-s))
    .k <- function(s) 0.5 + 0.3 * exp(-s)
    .l <- exp(.p[["tl"]])
    .since <- ifelse(.t < 5 + .l, .t - .l, .t - 5 - .l)
    .dose <- ifelse(.t < 5 + .l, 100, 100 * exp(-.a(5)) + 60)
    .cent <- .dose * exp(-.a(.since))
    # d/dtl: the time since the dose shrinks by the lag
    .d1 <- .cent * .k(.since) * .l
    .d2 <- .d1 * .k(.since) * .l + .cent * (.k(.since) * .l + 0.3 * exp(-.since) * .l^2)
    .s <- .solve(rxode2(.txt, calcSens = "tl", calcSens2 = "tl"))
    expect_equal(.s$cent, .cent, tolerance = 1e-8)
    expect_equal(.s$rx__sens_cent_BY_tl__, .d1, tolerance = 1e-7)
    expect_equal(.s$rx__sens_cent_BY_tl_BY_tl__, .d2, tolerance = 1e-6)
    expect_equal(.adjoint(.txt)$rx__sens_cent_BY_tl__, .d1, tolerance = 1e-6)
  })

  test_that("other readings of the dose clock at a moved dose match differences", {
    skip_on_cran()
    for (.ka in c(
      "if (tad() >= 0) ka <- 0.5 + 0.3*exp(-tad())",
      "if (tad() > 0) ka <- 0.8",
      "if (tad() >= 0) ka <- 0.8",
      "if (tafd() > 0) ka <- 1.1",
      "if (t > tlast()) ka <- 1.1",
      "if (tad() < 5) ka <- 1.1"
    )) {
      .txt <- .mod(.ka)
      .m <- rxode2(.txt)
      .s <- .solve(rxode2(.txt, calcSens = "tl", calcSens2 = "tl"))
      .fd <- .diff(function(p) .solve(.m, p)$cent, 1e-5)
      expect_equal(.s$rx__sens_cent_BY_tl__, .fd, tolerance = 1e-6, info = .ka)
      .m1 <- rxode2(.txt, calcSens = "tl")
      expect_equal(
        .s$rx__sens_cent_BY_tl_BY_tl__,
        .diff(function(p) .solve(.m1, p)$rx__sens_cent_BY_tl__, 1e-5),
        tolerance = 1e-5,
        info = .ka
      )
      if (.ka == "if (tad() < 5) ka <- 1.1") {
        # (the adjoint declines a threshold beside a modeled alag(), here one the next dose always overtakes)
        expect_error(.adjoint(.txt), "a switch at a fixed time after a dose")
      } else {
        expect_equal(.adjoint(.txt)$rx__sens_cent_BY_tl__, .fd, tolerance = 1e-6, info = .ka)
      }
    }
  })

  test_that("a switch at a fixed time after a moved dose warns (#3251)", {
    skip_on_cran()
    for (.ka in c(
      "if (tad() > 1) ka <- 0.7",
      "tv <- tad()\nif (tv < 2) ka <- 0.7",
      "if (t > tlast() + 1) ka <- 0.7",
      "if (tad() > 1) {\n ka <- 0.7\n} else {\n ka <- 0.5\n}"
    )) {
      expect_warning(rxode2(.mod(.ka), calcSens = "tl"), "has no jump", info = .ka)
      expect_error(.adjoint(.mod(.ka)), "a switch at a fixed time after a dose", info = .ka)
    }
    for (.txt in c(
      .mod("if (tad() > 0) ka <- 0.7"),
      .mod("if (t > tlast()) ka <- 0.7"),
      .mod("if (tad() > 0) {\n ka <- 0.7\n} else {\n ka <- 0.5\n}"),
      "ka <- exp(tl)\nif (tad() > 1) ka <- 0.7\nd/dt(cent) <- -ka*cent"
    )) {
      expect_no_warning(rxode2(.txt, calcSens = "tl"))
    }
  })

  test_that("the adjoint methods decline a switch at a time that moves with a parameter, however it is written", {
    skip_on_cran()
    .mt <- "mtime(sw) <- s0\nif (t > sw) ka <- 0.7"
    for (.ka in c(
      paste0("s0 <- exp(tl) + 1\n", .mt),
      paste0("s0 ~ exp(tl) + 1\n", .mt),
      paste0("l1 ~ exp(tl)\ns0 = l1 + 1\n", .mt),
      "if (t > exp(tl) + 1) ka <- 0.7",
      "l1 ~ exp(tl) + 1\nif (l1 < t) ka <- 0.7",
      "l1 ~ exp(tl) + 1\nif (t - l1 >= 0) ka <- 0.7"
    )) {
      expect_error(
        .adjoint(.mod(.ka)),
        "does not support .* that depends on a sensitivity parameter \\(tl\\)",
        info = .ka
      )
    }
    # a threshold with a parameter, without a lag
    .txt <- "ka <- 0.5\nif (tad() > exp(tl)) ka <- 0.7\nd/dt(cent) <- -ka*cent"
    expect_error(.adjoint(.txt), "does not support .* that depends on a sensitivity parameter \\(tl\\)")
    # fixed switches stay served
    for (.txt in c(.mod("if (t > 2) ka <- 0.7"), .mod("mtime(sw) <- 2\nif (t > sw) ka <- 0.7"))) {
      .fd <- .diff(function(p) .solve(rxode2(.txt), p)$cent, 1e-5)
      expect_equal(.adjoint(.txt)$rx__sens_cent_BY_tl__, .fd, tolerance = 1e-6, info = .txt)
    }
  })
})
