# lag() of a variable that reads linCmt(), in d/dt(): the sensitivities (#3127)
rxTest({
  skip_if_not_installed("symengine")

  .p <- c(tcl = 0.3, tv = 1.5, tka = 0.1)
  .pk <- "cl <- exp(tcl)\nv <- exp(tv)\nka <- exp(tka)\n"
  .lin <- "cp <- linCmt(cl, v, ka)\n"
  .use <- "prev <- lag0(cc, 1)\nd/dt(eff) <- 1 - 0.3*eff*(1 + prev)\n"
  .obs <- c(0.5, 1.5, 3, 6, 9, 14)
  # doses at 4 and 8, where no observation is
  .oral <- et(amt = 100, ii = 4, addl = 2, cmt = "depot") |> et(.obs)
  .iv <- et(amt = 100, ii = 4, addl = 2, cmt = "central") |> et(.obs)

  .solve <- function(m, p, ev) {
    rxSolve(m, p, ev, atol = 1e-12, rtol = 1e-12, method = "dop853", returnType = "data.frame")
  }

  # the states and every sensitivity of `eff` against the model without sensitivities
  .check <- function(txt, ev, p = .p, info = NULL) {
    .m0 <- rxode2(txt)
    .r <- .solve(rxode2(txt, calcSens = names(p)), p, ev)
    expect_equal(.r$eff, .solve(.m0, p, ev)$eff, tolerance = 1e-8, info = info)
    for (.v in names(p)) {
      .cd <- function(h) {
        .up <- .dn <- p
        .up[.v] <- .up[.v] + h
        .dn[.v] <- .dn[.v] - h
        (.solve(.m0, .up, ev)$eff - .solve(.m0, .dn, ev)$eff) / (2 * h)
      }
      .fd <- (4 * .cd(5e-4) - .cd(1e-3)) / 3
      expect_equal(.r[[paste0("rx__sens_eff_BY_", .v, "__")]], .fd, tolerance = 1e-6, info = paste(info, .v))
    }
  }

  test_that("a lagged variable assigned above linCmt() has its sensitivities", {
    .above <- function(def) paste0(.pk, def, .use, .lin)
    .check(.above("cc <- central/v\n"), .oral, info = "central, oral")
    .check(.above("cc <- central/v\n"), .iv, info = "central, iv")
    .check(.above("cc <- depot/v + 0.1*eff\n"), .oral, info = "depot and an ODE state")
    .check(.above("cc <- central/v\nz <- 2*cc\ncc <- cc + z\n"), .iv, info = "assigned twice")
    .check(
      .above("cc <- central/v\n"),
      et(amt = 100, ii = 6, ss = 1, cmt = "depot") |> et(c(0.5, 1.5, 3, 5, 9)),
      info = "steady state"
    )
  })

  test_that("the peripheral amount above linCmt() has its sensitivities", {
    .m <- paste0(.pk, "cc <- central/v + peripheral1/vp\n", .use, "cp <- linCmt(cl, v, ka, q, vp)\n")
    .check(
      .m,
      et(amt = 100, rate = 60, cmt = "central", ii = 4, addl = 1) |> et(.obs),
      c(.p, q = 0.7, vp = 6)
    )
  })

  test_that("a lagged variable assigned below linCmt() reads the amount after a dose", {
    # a linCmtB() read of the amount gave the one before the dose
    .check(paste0(.pk, .lin, "cc <- central/v\n", .use), .iv, info = "central, iv")
    .check(paste0(.pk, .lin, "cc <- depot/v\n", .use), .oral, info = "depot, oral")
  })

  test_that("a sensitivity that does not go through linCmt() is served in the second order", {
    .m <- paste0(.pk, "cc <- central/v\n", sub("0.3", "exp(tk)", .use, fixed = TRUE), .lin)
    .q <- c(.p, tk = -1)
    .g <- rxode2(.m, calcSens = "tk")
    .h <- 1e-4
    .cd <- function(h) {
      .q["tk"] <- .q["tk"] + h
      .solve(.g, .q, .oral)$rx__sens_eff_BY_tk__
    }
    expect_equal(
      .solve(rxode2(.m, calcSens = "tk", calcSens2 = "tk"), .q, .oral)$rx__sens_eff_BY_tk_BY_tk__,
      (.cd(.h) - .cd(-.h)) / (2 * .h),
      tolerance = 1e-6
    )
  })

  test_that("what linCmt() has no derivative for stops", {
    .amt <- paste0(.pk, "cc <- central/v\n", .use, .lin)
    # its second derivatives are 0 next to an ODE
    expect_error(rxode2(.amt, calcSens = "tcl", calcSens2 = "tcl"), "second order.*linToOde")
    expect_error(rxode2(paste0(.pk, .lin, "cc <- cp\n", .use), calcSens = "tcl", calcSens2 = "tcl"), "linToOde")
    # its sensitivities are those of constant parameters
    expect_error(rxode2(sub("exp(tcl)", "exp(tcl)*(1 + t)", .amt, fixed = TRUE), calcSens = "tcl"), "change with time")
    # a dose that moves
    for (.d in c("alag(depot) <- exp(tl)\n", "f(depot) <- exp(tl)\n")) {
      expect_error(rxode2(paste0(.amt, .d), calcSens = "tl"), "depends on a parameter")
    }
    expect_error(.rxDiscreteAdjointBuild(rxode2(.amt), "tcl"), "of 'cc'.*adjoint")
  })
})
