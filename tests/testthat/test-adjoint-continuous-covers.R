rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # .rxContAdjCovers() is the one place that says which event and model features the continuous seeded adjoint
  # reverses; a subject with an uncovered feature is declined with one message that the table lists.
  test_that(".rxContAdjCovers is a table of covered features and the messages of the declined ones", {
    .t <- .rxContAdjCovers()
    expect_named(.t, c("feature", "covered", "message"))
    expect_false(anyDuplicated(.t$feature) > 0L)
    expect_identical(is.na(.t$message), .t$covered)
    expect_true(all(startsWith(.t$message[!.t$covered], "continuous adjoint: ")))
    expect_true(all(
      c("bolus, with a modeled F or alag()", "steady state (ss = 1 / 2): bolus, infusion, continuous infusion") %in%
        .t$feature
    ))
  })

  .declined <- function(msgs) {
    .m <- grep("declined: ", msgs, value = TRUE)
    sub("^.*declined: (.*?)\\].*$", "\\1", .m, perl = TRUE)
  }
  .oral <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl)*central/exp(lv)"
  .cs <- c("lka", "lcl", "lv")
  .p0 <- c(lka = log(1.2), lcl = log(3), lv = log(30), lF = log(0.8), llag = log(0.7), lR = log(40))
  .obs <- c(0.5, 1, 2, 4, 6, 8, 11, 13, 16, 24)
  .cases <- list(
    onOff = list(.oral, .cs, et(amt = 100, cmt = "depot") |> et(time = 3, cmt = "-depot") |> et(.obs)),
    ssLag = list(
      paste0("alag(depot) = exp(llag)\n", .oral),
      c(.cs, "llag"),
      et(amt = 100, ii = 24, ss = 1, cmt = "depot") |> et(.obs)
    ),
    ssF = list(
      paste0("f(depot) = exp(lF)\n", .oral),
      c(.cs, "lF"),
      et(amt = 100, ii = 24, ss = 1, cmt = "depot") |> et(.obs)
    ),
    ssRate = list(
      paste0("rate(central) = exp(lR)\n", .oral),
      c(.cs, "lR"),
      et(amt = 100, rate = -1, ii = 24, ss = 1, cmt = "central") |> et(.obs)
    ),
    lagReplace = list(
      paste0("alag(depot) = exp(llag)\n", .oral),
      c(.cs, "llag"),
      et(amt = 100, cmt = "depot") |> et(amt = 20, cmt = "depot", evid = 5, time = 6) |> et(.obs)
    ),
    lagTad = list(
      "alag(depot) = exp(llag)\nd/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl)*(1+0.05*tad0(depot))*central/exp(lv)",
      c(.cs, "llag"),
      et(amt = 100, cmt = "depot") |> et(amt = 60, cmt = "depot", time = 9) |> et(.obs)
    ),
    movingStop = list(
      paste0("f(central) = exp(lF)\n", .oral),
      c(.cs, "lF"),
      et(amt = 100, cmt = "central", rate = 25) |> et(c(1, 2, 3.2, 5, 8, 12))
    )
  )
  test_that("every decline of the continuous adjoint is a message of .rxContAdjCovers", {
    skip_if_not_installed("symengine")
    .t <- .rxContAdjCovers()
    for (.n in names(.cases)) {
      .k <- .cases[[.n]]
      .r <- .adjSeededVsFd(.k[[1]], .k[[2]], .p0[.k[[2]]], .k[[3]], "dop853", fd = FALSE)
      expect_equal(.r$ok, 0L, label = paste(.n, "declined"))
      .m <- .declined(.r$msgs)
      expect_length(.m, 1L)
      expect_true(.m %in% .t$message[!.t$covered], label = paste(.n, "message is in the table"))
    }
  })

  # the pair terms and the jumps of the tangent rows (an S-jump) of a replace / multiply, a dose modifier or a steady state
  # are not in this engine: with pair directions that subject declines; a plain bolus and a reset keep gradient and pairs
  test_that("a pair layout declines events with a jump and keeps the identity ones", {
    skip_if_not_installed("symengine")
    .t <- .rxContAdjCovers()
    .e <- function(...) et(amt = 320, cmt = "depot") |> et(...) |> et(c(0.5, 2, 6, 12, 24))
    for (.ev in list(
      .e(amt = 30, cmt = "center", evid = 5, time = 6),
      et(amt = 320, ii = 24, ss = 1, cmt = "depot") |> et(c(0.5, 2, 6, 12, 24))
    )) {
      .r <- .adjPairSeeded(.ev, "dop853", 1e-8)
      expect_equal(.r$ok, 0L)
      expect_equal(.r$nMsg, 1L)
    }
    for (.ev in list(.e(time = 7, evid = 3), .e(amt = 100, cmt = "depot", time = 12))) {
      .r <- .adjPairSeeded(.ev, "dop853", 1e-8)
      expect_equal(.r$ok, 1L)
      expect_equal(.r$nMsg, 0L)
      expect_true(all(is.finite(.r$grad)) && all(is.finite(.r$pair)))
    }
  })
})
