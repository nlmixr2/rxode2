rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # Lagged steady-state records in the one-step methods (#2962): served when cancelled before they land, else refused
  # for a modeled rate()/dur().

  test_that("a lagged steady-state record kept whole (ssAtDoseTime = FALSE) and cancelled before it lands", {
    .pL <- c(.cmsPD, .cmsTl)
    .txt <- paste0(.cmsBase, .cmsDur, .cmsLag)
    .cmsExpectFd(
      list(
        durSs1 = list(
          txt = .txt,
          ev = .cmsInf(-2, ii = 12, ss = 1) |> et(time = 2.5, evid = 3) |> .cmsDepot(2.7),
          p = .pL
        ),
        durSs2 = list(
          txt = .txt,
          ev = .cmsInf(-2, ii = 12, ss = 2) |> et(time = 2.5, evid = 3) |> .cmsDepot(2.7),
          p = .pL
        ),
        durBySs = list(txt = .txt, ev = .cmsInf(-2, ii = 12, ss = 1) |> .cmsDepot(2.5, ii = 12, ss = 1), p = .pL),
        bolus = list(
          txt = paste0(.cmsBase, .cmsLag),
          ev = .cmsInf(0, ii = 12, ss = 1) |> et(time = 2.5, evid = 3) |> .cmsDepot(2.7),
          p = c(.cmsP, .cmsTl)
        )
      ),
      ssAtDoseTime = FALSE
    )
  })

  test_that("a cancelled whole steady-state record that would land with the dose cancelling it", {
    # a fixed lag, so the two times stay equal
    .txt <- paste0(.cmsBase, "\ndur(depot) <- exp(td)\ndur(center) <- exp(tc)\nalag(depot) <- 1.5")
    .ev <- et(amt = 100, cmt = "depot", rate = -2, time = 2, ii = 12, ss = 1) |>
      et(amt = 60, cmt = "center", rate = -2, time = 3.5, ii = 12, ss = 1) |>
      et(c(0.4, 3, 6.4, 9, 10.3, 14))
    .cmsExpectFd(list(tie = list(txt = .txt, ev = .ev, p = c(.cmsPD, tc = log(3)))), ssAtDoseTime = FALSE)
  })

  test_that("a cancelled whole steady-state record that lands with an unrelated applied one", {
    .txt <- paste(
      "d/dt(a) <- -ka*a",
      "d/dt(center) <- ka*a - k*center",
      "d/dt(p3) <- -k*p3",
      "dur(center) <- exp(tc)",
      "alag(center) <- 1.5",
      "dur(p3) <- exp(td)",
      "alag(p3) <- 1.5",
      sep = "\n"
    )
    .ev <- et(amt = 60, cmt = "p3", rate = -2, time = 2, ii = 12, ss = 1) |>
      et(amt = 100, cmt = "center", rate = -2, time = 2, ii = 12, ss = 1) |>
      et(amt = 60, cmt = "a", time = 2, ii = 12, ss = 1) |>
      et(c(0.4, 3, 6.4, 9.2, 10.3))
    # only the states the cancelled record reaches: the one that lands (p3) is not served
    .cmsExpectFd(
      list(third = list(txt = .txt, ev = .ev, p = c(.cmsPD, tc = log(3)))),
      ssAtDoseTime = FALSE,
      states = "(a|center)_"
    )
  })

  test_that("a lagged steady-state modeled infusion replaced by another steady-state dose at its own time", {
    .ev <- .cmsInf(-2, 0, ii = 12, ss = 1) |>
      et(amt = 100, cmt = "depot", time = 0, ii = 12, ss = 1) |>
      et(time = 3, evid = 3) |>
      .cmsDepot(4)
    .cmsExpectFd(list(replaced = list(txt = paste0(.cmsBase, .cmsDur, .cmsLag), ev = .ev, p = c(.cmsPD, .cmsTl))))
  })

  test_that("a lagged steady-state modeled infusion stays refused, not wrong", {
    # its lagged start is ignored by its own steady-state solve, not cancelled
    .txt <- paste0(.cmsBase, .cmsDur, .cmsLag)
    .ev <- .cmsInf(-2, 0, ii = 5, ss = 1) |> et(c(0.4, 3, 6.4, 9))
    for (.m in .cmsMethods) {
      expect_error(.cmsGrad(.txt, .ev, c(.cmsPD, .cmsTl), .m), "could not solve the system", label = .m)
    }
    # also when a reset or a later steady-state dose follows, before or after the start lands
    .ss <- .cmsInf(-2, 0, ii = 12, ss = 1)
    .evs <- list(
      .ss |> et(time = 3, evid = 3) |> .cmsDepot(4),
      .ss |> .cmsDepot(3, ii = 12, ss = 1),
      .ss |> et(time = 0.5, evid = 3) |> et(amt = 100, cmt = "depot", time = 0.7) |> .cmsDepot(6, ii = 12, ss = 1)
    )
    for (.k in seq_along(.evs)) {
      for (.m in .cmsMethods) {
        expect_error(
          .cmsGrad(.txt, .evs[[.k]], c(.cmsPD, .cmsTl), .m),
          "could not solve the system",
          label = paste(.k, .m)
        )
      }
    }
    # a lag of 0 and an infusion longer than ii, cut by a reset before its stop
    .ev0 <- .cmsInf(-2, 0, ii = 5, ss = 1) |> et(time = 3, evid = 3) |> et(c(1, 2, 4))
    for (.m in .cmsMethods) {
      expect_error(
        .cmsGrad(paste0(.cmsBase, .cmsDur, "\nalag(center) <- 0*ka"), .ev0, c(.cmsP, td = log(8)), .m),
        "could not solve the system",
        label = paste("zero lag", .m)
      )
    }
  })

  test_that("a lagged fixed-rate steady-state infusion is served with a later modeled one", {
    .ev <- et(amt = 60, cmt = "center", rate = 20, time = 0, ii = 12, ss = 1) |>
      et(amt = 100, cmt = "depot", rate = -2, time = 24, ii = 12, ss = 1) |>
      et(c(1, 6.4, 14, 25, 28, 33))
    .cmsExpectFd(list(
      fixed = list(txt = paste0(.cmsBase, .cmsLag, "\ndur(depot) <- exp(td)"), ev = .ev, p = c(.cmsPD, .cmsTl))
    ))
    # lasting exactly ii, with a later ss = 2 modeled infusion longer than its own ii
    .ev <- et(amt = 60, cmt = "center", rate = 5, time = 0, ii = 12, ss = 1) |>
      et(amt = 100, cmt = "depot", rate = -2, time = 24, ii = 5, ss = 2) |>
      et(c(1, 6.4, 14, 25, 30))
    .txt <- paste0(.cmsBase, "\nalag(center) <- 1.3\ndur(depot) <- exp(td)")
    .cmsExpectFd(list(fullIi = list(txt = .txt, ev = .ev, p = c(.cmsP, td = log(8)))))
  })
})
