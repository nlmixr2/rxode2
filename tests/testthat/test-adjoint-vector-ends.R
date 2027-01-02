# The reversals read parts of their work vectors that can be empty: without a sensitivity block that carries a costate,
# without parameters.  A build with libstdc++'s assertions aborts on a subscript at the end of a vector, also where only
# its address is taken; the values are right in every other build.
rxTest({
  test_that("a cover set that is zero on the sensitivity blocks (ros4s)", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    .txt <- paste(
      "param(tk, ek)",
      "d/dt(d) = -exp(tk + ek) * d",
      "d/dt(c) = exp(tk + ek) * d - 0.1 * c",
      "d/dt(rx_as_d_ek) = -exp(tk + ek) * d + (-exp(tk + ek)) * rx_as_d_ek",
      "d/dt(rx_as_c_ek) = exp(tk + ek) * d + exp(tk + ek) * rx_as_d_ek + (-0.1) * rx_as_c_ek",
      sep = "\n"
    )
    .stf <- .rxAdjointMethodStiff("ros4s")
    .x <- .rxAdjointExpand(.txt, c("ek", "tk"), stiff = .stf, slots = FALSE, jac = FALSE, stiffSp = .stf)
    .m <- rxode2(.x$text)
    .jac <- c(list(model = .rxAdjointVjpModel(.m, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
    .t <- 1:3
    .ev <- as.data.frame(et(amt = 100, cmt = "d") |> et(.t))
    .ev$id <- 1
    # the sum of d and c over the observations
    .cover <- cbind(1, 1, 0, 0)[rep(1, 3), ]
    .g <- .rxAdjointSeeded(
      .m,
      c(tk = 0, ek = 0),
      .ev,
      NULL,
      .x$np,
      passes = list(list(list(.cover))),
      method = "ros4s",
      atol = 1e-10,
      rtol = 1e-10,
      jac = .jac
    )$grad[[1]][[1]]
    # d and c with k = exp(tk + ek), and their derivative to k at 1
    .e <- exp(-.t)
    .b <- exp(-0.1 * .t)
    .ref <- sum(-100 * .t * .e + 100 * (-0.1 / 0.81 * (.b - .e) + .t * .e / 0.9))
    expect_equal(as.vector(.g), rep(.ref, 2), tolerance = 1e-5)
  })

  test_that("pair rows without parameters in the layout", {
    .h <- .adjPairsHarness()
    .m <- .h$.mk()
    .e <- .h$.doseObs(data.frame(time = 0, evid = 1, amt = 40, cmt = "depot"))
    for (.meth in c("dop853s", "radauiia5s", "ros4s")) {
      .h$.expectPairs(.h$.run(.m, .h$.p3[1, ], .e, tol = 1e-9, method = .meth), 1e-4)
    }
  })
})
