# The jumps of the eta tangents at the dosing records (helper-adjoint-tangent-jump.R): ros4s and radauiia5s
rxTest({
  .t0 <- c("tcl", "tvm")
  .E <- c("eta.cl", "eta.F")
  .EL <- c(.E, "eta.lag")
  .FL <- c(.t0, "tF", "tlag", .EL)
  .m <- paste0(.tjOne, .tjF, .tjL)

  test_that("ros4s and radauiia5s reverse the same records", {
    .me <- c("ros4s", "radauiia5s")
    .mix <- et(amt = 100, cmt = "cent") |>
      et(amt = 50, time = 1, cmt = "cent", rate = 35) |>
      et(amt = 60, time = 1.5, cmt = "cent", dur = 2) |>
      et(amt = 0.3, time = 4, cmt = "cent", evid = 6) |>
      et(amt = 20, time = 6, cmt = "cent", evid = 5)
    .tjExpect("mixed", .m, .EL, .FL, .tjEv(.mix), me = .me)
    .e <- c(.EL, "eta.r")
    .tjExpect(
      "modeled rate",
      paste0(.m, .tjR),
      .e,
      c(.t0, "tF", "tlag", "trate", .e),
      .tjEv(et(amt = 100, cmt = "cent", rate = -1) |> et(amt = 60, time = 5, cmt = "cent", rate = -1)),
      me = .me
    )
    .off <- et(amt = 100, cmt = "depot") |>
      et(amt = 0, time = 0.5, cmt = "-cent", evid = 2) |>
      et(amt = 60, time = 3, cmt = "cent")
    .tjExpect("off with inflow", paste0(.tjOral, .tjFd, .tjL), .EL, c("tka", .FL), .tjEv(.off), me = .me)
  })
})
