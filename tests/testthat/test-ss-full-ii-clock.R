# A steady-state infusion as long as ii has two states when the equations read the clock: that of a constant rate and
# that of cycles.  Whether they do is known from the model, so a solve with sensitivities gives the plain solution
rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  .p <- c(tcl = 1, tv = 3, tf = 0)
  .txt <- function(x, pre = "", post = "") {
    paste0("cl <- exp(tcl)\nv <- exp(tv)\n", pre, "\nd/dt(cent) <- -cl/v*(", x, ")*cent\nf(cent) <- exp(tf)\n", post)
  }
  .ev <- function(ss = 1) {
    et(time = 72, amt = 240, rate = 10, ii = 24, ss = ss, cmt = "cent") |> et(c(73, 92, 102))
  }
  .sol <- function(m, e, ...) {
    as.data.frame(rxSolve(m, e, .p, method = "dop853", atol = 1e-11, rtol = 1e-11, ssAtol = 1e-11, ssRtol = 1e-11, ...))
  }
  .M <- c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")
  .adj <- function(txt, e, me, ...) {
    suppressWarnings(rxSolveAdjointRk4(
      txt,
      e,
      params = .p,
      calcSens = names(.p),
      method = me,
      atol = 1e-9,
      rtol = 1e-9,
      ssAtol = 1e-11,
      ssRtol = 1e-11,
      ...
    ))
  }

  test_that("sensitivities do not change the solution when the equations read the clock", {
    .sw <- "if (t >= 48) {\n g <- 1.5\n} else {\n g <- 1\n}"
    .L <- list(
      # a switch before the dose, one in the last minutes of the cycle, and the time since the dose
      .txt("1 + 0.5*(t >= 48)"),
      .txt("1 + 2*(t > 95.9)*(t < 96)"),
      .txt("1 + 0.5*(tad(cent) > 23.9)"),
      .txt("1 + 0.01*tlast0(cent)"),
      # through a variable
      .txt("g", .sw),
      .txt("h", "g <- t\nh <- 1 + 0.5*(g >= 48)")
    )
    for (.m in .L) {
      for (.ss in 1:2) {
        .y <- .sol(rxode2(.m), .ev(.ss))$cent
        expect_equal(.sol(rxode2(.m, calcSens = names(.p)), .ev(.ss))$cent, .y, tolerance = 1e-8, label = .m)
        for (.me in .M[1:2]) {
          .a <- .adj(.m, .ev(.ss), .me)
          expect_equal(.a$cent, .y, tolerance = 1e-6, label = paste(.me, .m))
          # and no derivative is given for a state that the cycles do not have
          expect_true(all(is.na(.a$rx__sens_cent_BY_tf__)))
        }
      }
    }
  })

  test_that("an output or a dosing modifier that reads the time leaves the derivatives", {
    .e <- as.data.frame(.ev())
    .e$CR <- c(1, 1, 0.8, 0.7)
    .same <- function(x, y) {
      for (.n in grep("cent", names(y), value = TRUE)) {
        expect_equal(x[[.n]], y[[.n]], tolerance = 1e-8)
      }
    }
    .m0 <- .txt("CR")
    .f0 <- .sol(rxode2(.m0, calcSens = names(.p)), .e, covsInterpolation = "locf")
    .ref <- .adjFd(.m0, .e, .p, covsInterpolation = "locf")
    expect_equal(.f0$rx__sens_cent_BY_tf__, .ref$rx__sens_cent_BY_tf__, tolerance = 1e-6)
    for (.out in c("y <- cent*t", "if (t > 80) {\n y <- cent\n} else {\n y <- 0\n}")) {
      .m <- .txt("CR", post = .out)
      .same(.sol(rxode2(.m, calcSens = names(.p)), .e, covsInterpolation = "locf"), .f0)
      for (.me in .M) {
        .a <- .adj(.m, .e, .me, covsInterpolation = "locf")
        expect_equal(.a$rx__sens_cent_BY_tf__, .ref$rx__sens_cent_BY_tf__, tolerance = 1e-5, label = .me)
      }
    }
  })

  test_that("delay() does not read the clock: the forward sensitivities stay", {
    .m <- .txt("1 + 0.1*delay(cent, 2)/(1 + delay(cent, 2))")
    .y <- .sol(rxode2(.m), .ev())$cent
    .f <- .sol(rxode2(.m, calcSens = names(.p)), .ev())
    expect_equal(.f$cent, .y, tolerance = 1e-8)
    expect_equal(.f$rx__sens_cent_BY_tf__, .adjFd(.m, .ev(), .p)$rx__sens_cent_BY_tf__, tolerance = 1e-5)
  })
})
