rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # records that change the dose history (helper-adjoint-cvodes-abs.R)
  test_that("cvodesadj and abs: a dose history that changes between records", {
    .ot <- c(0.25, 0.5, 1, 2, 3, 4, 6, 8, 10, 12)
    .ev2 <- et(amt = 100, cmt = "depot") |>
      et(time = 4, amt = 60, cmt = "depot") |>
      et(.ot)
    .pk <- c(ka = 0.9, k = 0.25)
    .caExpectFd(
      "
d/dt(depot) <- -ka*depot
d/dt(cen) <- ka*depot - k*(1 + 0.05*tad(depot))*cen",
      .ev2,
      .pk
    )
    .caExpectFd(
      "
d/dt(depot) <- -ka*depot
d/dt(cen) <- ka*depot - k*(1 + 0.1*dosenum())*cen",
      .ev2,
      .pk
    )
    .caExpectFd(
      "
d/dt(depot) <- -ka*depot
d/dt(cen) <- ka*depot - k*(1 + 0.002*podo(depot) + 0.01*tlast(depot))*cen",
      .ev2,
      .pk
    )
    # transit() with a second phantom (evid = 7) record
    .caExpectFd(
      "
d/dt(depot) <- transit(n, mtt, bio) - ka*depot
d/dt(cen) <- ka*depot - k*cen",
      et(amt = 20, cmt = "depot", evid = 7) |>
        et(time = 5, amt = 10, cmt = "depot", evid = 7) |>
        et(.ot),
      c(n = 4.5, mtt = 1.3, bio = 0.8, ka = 0.9, k = 0.25)
    )
  })
})
