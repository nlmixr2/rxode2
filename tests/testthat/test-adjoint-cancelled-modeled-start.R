rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A modeled rate()/dur() infusion that a reset or steady-state dose cancels before it delivers anything (#2962): it
  # starts at the time of the steady-state dose, or its lagged start is still to land.

  test_that("a modeled infusion starting at the time of the ss dose that cancels it", {
    .cmsExpectFd(list(
      durSs1 = list(txt = paste0(.cmsBase, .cmsDur), ev = .cmsDepot(.cmsInf(-2), 2, ii = 12, ss = 1), p = .cmsPD),
      durSs2 = list(txt = paste0(.cmsBase, .cmsDur), ev = .cmsDepot(.cmsInf(-2), 2, ii = 12, ss = 2), p = .cmsPD),
      rateSs2 = list(txt = paste0(.cmsBase, .cmsRate), ev = .cmsDepot(.cmsInf(-1), 2, ii = 12, ss = 2), p = .cmsPR)
    ))
  })

  test_that("a modeled infusion starting at the time of the reset that cancels it", {
    # tieOrder = "data" keeps the infusion's record before the reset's
    .ev <- .cmsInf(-2) |> et(time = 2, evid = 3) |> .cmsDepot(2.7)
    .cmsExpectFd(list(reset = list(txt = paste0(.cmsBase, .cmsDur), ev = .ev, p = .cmsPD)), tieOrder = "data")
  })

  test_that("a lagged modeled infusion cancelled before its start lands", {
    .cmsExpectFd(list(
      durReset = list(txt = paste0(.cmsBase, .cmsDur, .cmsLag), ev = .cmsReset(-2), p = c(.cmsPD, .cmsTl)),
      rateReset = list(txt = paste0(.cmsBase, .cmsRate, .cmsLag), ev = .cmsReset(-1), p = c(.cmsPR, .cmsTl)),
      durFReset = list(
        txt = paste0(.cmsBase, .cmsDur, .cmsLag, "\nf(center) <- fd"),
        ev = .cmsReset(-2),
        p = c(.cmsPD, .cmsTl, fd = 0.7)
      ),
      durSs1 = list(
        txt = paste0(.cmsBase, .cmsDur, .cmsLag),
        ev = .cmsDepot(.cmsInf(-2), 2.5, ii = 12, ss = 1),
        p = c(.cmsPD, .cmsTl)
      )
    ))
  })

  test_that("one infusion running and one still to land at the same reset, and one given after it", {
    .ev <- .cmsInf(-2, 0) |>
      et(amt = 30, cmt = "center", rate = -2, time = 2) |>
      et(time = 2.5, evid = 3) |>
      et(amt = 40, cmt = "center", rate = -2, time = 3) |>
      .cmsDepot(2.7)
    .cmsExpectFd(list(mixed = list(txt = paste0(.cmsBase, .cmsDur, .cmsLag), ev = .ev, p = c(.cmsPD, .cmsTl))))
  })

  test_that("a phantom modeled infusion: cancelled before it lands, or open at a cancelled one's stop", {
    .txt <- paste0(.cmsBase, .cmsDur, .cmsLag)
    .cmsExpectFd(list(
      cancelled = list(
        txt = .txt,
        ev = .cmsInf(-2, evid = 7) |> et(time = 2.5, evid = 3) |> .cmsDepot(2.7),
        p = c(.cmsPD, .cmsTl)
      ),
      # a fixed lag: the lag gradient of a phantom infusion is not covered here
      openLater = list(
        txt = paste0(.cmsBase, .cmsDur, "\nalag(center) <- 1.3"),
        ev = .cmsInf(-2) |>
          et(time = 2.5, evid = 3) |>
          et(amt = 40, cmt = "center", rate = -2, evid = 7, time = 3) |>
          .cmsDepot(2.7),
        p = .cmsPD
      )
    ))
  })

  test_that("a steady-state modeled infusion cancelled by another steady-state dose at its own time", {
    .txt <- paste0(.cmsBase, .cmsDur)
    .first <- .cmsInf(-2, ii = 12, ss = 1)
    .cmsExpectFd(list(
      ss1 = list(txt = .txt, ev = .cmsDepot(.first, 2, ii = 12, ss = 1), p = .cmsPD),
      ss2 = list(txt = .txt, ev = .cmsDepot(.first, 2, ii = 12, ss = 2), p = .cmsPD)
    ))
  })

  test_that("a running modeled infusion cancelled by a steady-state bolus of a negative amount", {
    .txt <- paste0(.cmsBase, .cmsDur)
    .neg <- function(ev) et(ev, amt = -10, cmt = "depot", time = 2, ii = 12, ss = 1) |> et(c(1, 3, 6.4, 9))
    .cmsExpectFd(list(
      plain = list(txt = .txt, ev = .neg(.cmsInf(-2, 0)), p = .cmsPD),
      ss1 = list(txt = .txt, ev = .neg(.cmsInf(-2, 0, ii = 12, ss = 1)), p = .cmsPD)
    ))
  })
})
