# The jumps of the eta tangents at the dosing records (helper-adjoint-tangent-jump.R): the kinds of dose and their modifiers
rxTest({
  .t0 <- c("tcl", "tvm")
  .E <- c("eta.cl", "eta.F")
  .EL <- c(.E, "eta.lag")
  .FL <- c(.t0, "tF", "tlag", .EL)
  .m <- paste0(.tjOne, .tjF, .tjL)

  test_that("eta tangents are recognized as first-order sensitivities", {
    .z <- rxode2(.tjText(paste0(.tjOne, .tjF), .E))
    .mv <- rxModelVars(.z)
    .t <- .rxEventSensTangents(.mv$state, .mv$params, rxNorm(.z))
    expect_equal(.t$sens, c("rx_as_cent_eta.cl", "rx_as_cent_eta.F"))
    expect_equal(.t$param, .E)
    # a dosed copy: the model moves the tangents itself
    expect_null(.rxEventSensTangents(.mv$state, .mv$params, paste0(rxNorm(.z), "\nf(rx_as_cent_eta.F)=1")))
    expect_true(.rxAdjointDoseFixes()[["tanJump"]])
    expect_true(.rxAdjointDoseFixes()[["tanJumpMovingRate"]])
  })

  test_that("an eta of a tangent state that a modifier reads must be a parameter of the gradient", {
    expect_error(
      .rxAdjointExpand(.tjText(paste0(.tjOne, .tjF), .E), c("tcl", "tF"), slots = FALSE),
      "need it in 'calcSens'"
    )
    expect_error(
      .rxAdjointExpand(.tjText(paste0(.tjOne, .tjF), .E), c(.E, "tcl", "tF"), slots = FALSE),
      "must be the last"
    )
  })

  test_that("bolus and infusions, fixed and modeled, with f() and alag()", {
    .bol <- .tjEv(et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent"))
    .inf <- .tjEv(et(amt = 100, cmt = "cent", rate = 40) |> et(amt = 60, time = 5, cmt = "cent", rate = 35))
    .idr <- .tjEv(et(amt = 100, cmt = "cent", dur = 2) |> et(amt = 60, time = 5, cmt = "cent", dur = 1.5))
    .mr <- .tjEv(et(amt = 100, cmt = "cent", rate = -1) |> et(amt = 60, time = 5, cmt = "cent", rate = -1))
    .md <- .tjEv(et(amt = 100, cmt = "cent", rate = -2) |> et(amt = 60, time = 5, cmt = "cent", rate = -2))
    .tjExpect("bolus", .m, .EL, .FL, .bol, fd = TRUE)
    .tjExpect("fixed rate", .m, .EL, .FL, .inf, fd = TRUE)
    .tjExpect("fixed duration", .m, .EL, .FL, .idr, fd = TRUE)
    .er <- c(.EL, "eta.r")
    .ed <- c(.EL, "eta.d")
    .tjExpect("modeled rate", paste0(.m, .tjR), .er, c(.t0, "tF", "tlag", "trate", .er), .mr, fd = TRUE)
    .tjExpect("modeled duration", paste0(.m, .tjD), .ed, c(.t0, "tF", "tlag", "tdur", .ed), .md, fd = TRUE)
  })

  test_that("several kinds of dose into one compartment, overlapping, addl, two dosed compartments", {
    .tjExpect(
      "bolus, rate and duration",
      .m,
      .EL,
      .FL,
      .tjEv(
        et(amt = 100, cmt = "cent") |>
          et(amt = 50, time = 1, cmt = "cent", rate = 35) |>
          et(amt = 60, time = 1.5, cmt = "cent", dur = 2)
      )
    )
    .tjExpect("addl", .m, .EL, .FL, .tjEv(et(amt = 100, cmt = "cent", rate = 80, ii = 3, addl = 3)))
    .tjExpect(
      "etas in two compartments",
      paste0(.tjOral, .tjFd, .tjL),
      .EL,
      c("tka", .FL),
      .tjEv(
        et(amt = 100, cmt = "depot") |>
          et(amt = 60, time = 5, cmt = "cent", rate = 35) |>
          et(amt = 20, time = 8, cmt = "cent")
      )
    )
  })

  test_that("one eta in two modifiers of a compartment", {
    .f <- "\nf(cent) <- exp(tF + eta.F)"
    .md <- .tjEv(et(amt = 100, cmt = "cent", rate = -2) |> et(amt = 60, time = 5, cmt = "cent", rate = -2))
    .mr <- .tjEv(et(amt = 100, cmt = "cent", rate = -1) |> et(amt = 60, time = 5, cmt = "cent", rate = -1))
    .inf <- .tjEv(et(amt = 100, cmt = "cent", rate = 40) |> et(amt = 60, time = 5, cmt = "cent", rate = 35))
    .tjExpect("f, dur", paste0(.tjOne, .f, "\ndur(cent) <- exp(tdur + eta.F)"), .E, c(.t0, "tF", "tdur", .E), .md)
    .tjExpect("f, rate", paste0(.tjOne, .f, "\nrate(cent) <- exp(trate + eta.F)"), .E, c(.t0, "tF", "trate", .E), .mr)
    .tjExpect("f, lag", paste0(.tjOne, .f, "\nalag(cent) <- exp(tlag + eta.F)"), .E, c(.t0, "tF", "tlag", .E), .inf)
  })
})
