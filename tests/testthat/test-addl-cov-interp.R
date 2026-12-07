rxTest({
  # An addl repeat has no covariate values of its own.  While the solver
  # integrates, the covariate at the repeat's time is the one the data records
  # give there (interpolated across the repeat), so a model dosed with addl
  # solves exactly as the same doses given as data records carrying that value.
  # Before, a linear covariate read the previous record's value at exactly the
  # repeat's time (rk4: 1.2e-4 in the state).
  .m <- rxode2({
    d/dt(depot) <- -ka * depot
    d/dt(central) <- ka * depot - cl * (WT / 70)^0.75 / v * central
    d/dt(iw) <- WT
  })
  .wt <- function(t) 70 * (1 + 0.05 * t)
  .ev <- function(addl, interp) {
    .e <- if (addl) {
      et(amt = 100, cmt = "depot", ii = 12, addl = 1)
    } else {
      et(amt = 100, cmt = "depot") |> et(amt = 100, cmt = "depot", time = 12)
    }
    .e <- as.data.frame(.e |> et(c(1, 2, 4, 6, 8, 11, 13, 16, 24)))
    .e$id <- 1L
    .e$WT <- .wt(.e$time)
    # the data record at 12 carries the value the covariate has there anyway
    .d <- !addl & .e$time == 12 & .e$evid == 1
    if (interp == "locf") {
      .e$WT[.d] <- .wt(11)
    }
    if (interp == "nocb") {
      .e$WT[.d] <- .wt(13)
    }
    .e
  }
  for (.interp in c("linear", "locf", "nocb")) {
    for (.meth in c("rk4", "dop853", "liblsoda", "ros4")) {
      test_that(paste0("addl dosing equals the same doses as records (", .interp, ", ", .meth, ")"), {
        .s <- function(addl) {
          as.data.frame(
            rxSolve(
              .m,
              c(ka = 1.2, cl = 3, v = 30),
              .ev(addl, .interp),
              method = .meth,
              atol = 1e-10,
              rtol = 1e-10,
              covsInterpolation = .interp
            )
          )
        }
        .a <- .s(TRUE)
        .b <- .s(FALSE)
        expect_equal(.a$central, .b$central, tolerance = 1e-12)
        expect_equal(.a$iw, .b$iw, tolerance = 1e-12)
      })
    }
  }
  test_that("addl dosing equals the same doses as records for the adjoint sensitivities (linear)", {
    .p <- c(lka = log(1.2), lcl = log(3), lv = log(30), wcl = 0.75)
    .txt <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl)*(WT/70)^wcl/exp(lv)*central"
    for (.meth in c("rk4s", "dop853s", "ros4s")) {
      .g <- lapply(c(TRUE, FALSE), function(addl) {
        rxSolveAdjointRk4(
          .txt,
          .ev(addl, "linear"),
          params = .p,
          calcSens = names(.p),
          method = .meth,
          atol = 1e-10,
          rtol = 1e-10,
          covsInterpolation = "linear"
        )
      })
      .sc <- grep("^rx__sens_central", names(.g[[1]]), value = TRUE)
      expect_equal(.g[[1]]$central, .g[[2]]$central, tolerance = 1e-12, label = .meth)
      expect_equal(as.matrix(.g[[1]][, .sc]), as.matrix(.g[[2]][, .sc]), tolerance = 1e-12, label = .meth)
    }
  })
  test_that("addl dosing equals the same doses as records for forward sensitivities (linear)", {
    .ms <- rxode2("d/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - cl * (WT / 70)^0.75 / v * central",
                  calcSens = c("ka", "cl"))
    for (.meth in c("rk4", "dop853", "liblsoda")) {
      .s <- lapply(c(TRUE, FALSE), function(addl) {
        as.data.frame(
          rxSolve(
            .ms,
            c(ka = 1.2, cl = 3, v = 30),
            .ev(addl, "linear"),
            method = .meth,
            atol = 1e-10,
            rtol = 1e-10,
            covsInterpolation = "linear"
          )
        )
      })
      .sc <- grep("^rx__sens_central", names(.s[[1]]), value = TRUE)
      expect_equal(
        as.matrix(.s[[1]][, c("central", .sc)]),
        as.matrix(.s[[2]][, c("central", .sc)]),
        tolerance = 1e-12,
        label = .meth
      )
    }
  })
  test_that("addl dosing equals the same doses as records with alag() and resampled covariates (linear)", {
    .ma <- rxode2({
      alag(depot) <- 0
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl * (WT / 70)^0.75 / v * central
      d/dt(iw) <- WT
    })
    .ev3 <- function(addl) {
      .e <- .ev(addl, "linear")
      do.call(
        rbind,
        lapply(1:3, function(i) {
          .e$id <- i
          .e
        })
      )
    }
    for (.meth in c("rk4", "dop853")) {
      .s <- function(m, e, ...) {
        as.data.frame(rxSolve(
          m,
          c(ka = 1.2, cl = 3, v = 30),
          e,
          method = .meth,
          atol = 1e-10,
          rtol = 1e-10,
          covsInterpolation = "linear",
          ...
        ))
      }
      expect_equal(
        .s(.ma, .ev(TRUE, "linear"))$central,
        .s(.ma, .ev(FALSE, "linear"))$central,
        tolerance = 1e-12,
        label = paste("alag", .meth)
      )
      expect_equal(
        .s(.m, .ev3(TRUE), resample = "WT")$central,
        .s(.m, .ev3(FALSE), resample = "WT")$central,
        tolerance = 1e-12,
        label = paste("resample", .meth)
      )
    }
  })
  test_that("the output's covariate at an addl repeat does not depend on the model having lhs", {
    .m1 <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl * (WT / 70)^0.75 / v * central
      d/dt(iw) <- WT
      cp <- central
    })
    .o <- lapply(list(.m, .m1), function(m) {
      .r <- as.data.frame(rxSolve(
        m,
        c(ka = 1.2, cl = 3, v = 30),
        .ev(TRUE, "linear"),
        addDosing = TRUE,
        addCov = TRUE,
        covsInterpolation = "linear"
      ))
      .r$WT[.r$time == 12]
    })
    expect_equal(.o[[1]], .o[[2]])
    # the output reads the repeat's own (locf-filled) value, not the interpolation
    expect_equal(.o[[1]], .wt(11))
  })
  test_that("liblsodaadj keeps its forward and backward passes reading an addl repeat alike", {
    .p <- c(lka = log(1.2), lcl = log(3), lv = log(30), wcl = 0.75)
    .txt <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl)*(WT/70)^wcl/exp(lv)*central"
    .g <- lapply(c(TRUE, FALSE), function(addl) {
      rxSolveAdjointRk4(
        .txt,
        .ev(addl, "linear"),
        params = .p,
        calcSens = names(.p),
        method = "liblsodaadj",
        atol = 1e-10,
        rtol = 1e-10,
        covsInterpolation = "linear"
      )
    })
    .sc <- grep("^rx__sens_central", names(.g[[1]]), value = TRUE)
    expect_equal(as.matrix(.g[[1]][, .sc]), as.matrix(.g[[2]][, .sc]), tolerance = 1e-6)
  })
})
