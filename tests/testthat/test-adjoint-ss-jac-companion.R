rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # liblsodaadj's seeded sweep through a registered Jacobian companion on an expansion without the dense
  # F_X / F_p lhs: a steady-state dose takes them from the companion (issue #2225), so jac = FALSE (with or
  # without vjp) gives the jac = TRUE gradient for every kind of steady state.
  .txt <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl-lv)*central"
  .cs <- c("lka", "lcl", "lv")
  .p <- c(lka = log(1.2), lcl = log(3), lv = log(30))
  .txtF <- paste0(.txt, "\nf(depot) = exp(lf)\nf(central) = exp(lf)")
  .csF <- c(.cs, "lf")
  .pF <- c(.p, lf = log(0.8))
  .txtL <- paste0(.txt, "\nalag(depot) = exp(ltl)")
  .csL <- c(.cs, "ltl")
  .pL <- c(.p, ltl = log(0.5))
  .obs <- c(0.5, 1, 2, 4, 6, 8, 12, 16, 24)

  .mk <- function(txt, cs, ...) {
    .x <- .rxAdjointExpand(txt, cs, slots = FALSE, ...)
    .m <- rxode2(.x$text)
    .jm <- .rxAdjointVjpModel(.m, .x$jacComp$text)
    list(x = .x, m = .m, jl = c(list(model = .jm), .x$jacComp[c("row", "col", "val", "h2")]))
  }
  .run <- function(S, p, ev, cv) {
    suppressWarnings(.rxAdjointSeeded(
      S$m,
      p,
      ev,
      NULL,
      S$x$np,
      method = "liblsodaadj",
      atol = 1e-8,
      rtol = 1e-8,
      passes = list(cv),
      jac = S$jl
    ))
  }
  .ev1 <- function(e) {
    .d <- as.data.frame(e)
    .d$id <- 1L
    .d
  }
  .scen <- list(
    base = list(
      txt = .txt,
      cs = .cs,
      p = .p,
      ev = list(
        bolus = et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs),
        infusion = et(amt = 100, rate = 25, cmt = "central", ii = 12, ss = 1) |> et(.obs),
        continuous = et(amt = 0, rate = 25, cmt = "central", ii = 0, ss = 1) |> et(.obs),
        ss2 = et(amt = 100, cmt = "depot", ii = 12, ss = 1) |>
          et(amt = 50, cmt = "depot", ii = 12, ss = 2, time = 6) |>
          et(.obs)
      )
    ),
    bioavailability = list(
      txt = .txtF,
      cs = .csF,
      p = .pF,
      ev = list(
        bolus = et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs),
        infusion = et(amt = 100, rate = 25, cmt = "central", ii = 12, ss = 1) |> et(.obs)
      )
    ),
    lag = list(
      txt = .txtL,
      cs = .csL,
      p = .pL,
      ev = list(bolus = et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs))
    )
  )

  test_that("a steady-state dose on a jac = FALSE expansion gives the jac = TRUE gradient (issue #2225)", {
    for (.sn in names(.scen)) {
      .s <- .scen[[.sn]]
      .St <- .mk(.s$txt, .s$cs)
      .Sv <- .mk(.s$txt, .s$cs, jac = FALSE, vjp = TRUE)
      .Sc <- .mk(.s$txt, .s$cs, jac = FALSE)
      expect_false(.Sv$x$jac)
      expect_false(.Sc$x$jac)
      withr::with_seed(7, {
        .cv <- list(list(matrix(rnorm(length(.obs) * .St$x$ns), length(.obs), .St$x$ns)))
      })
      for (.en in names(.s$ev)) {
        .ev <- .ev1(.s$ev[[.en]])
        .lab <- paste(.sn, .en)
        .t <- .run(.St, .s$p, .ev, .cv)
        .v <- .run(.Sv, .s$p, .ev, .cv)
        .c <- .run(.Sc, .s$p, .ev, .cv)
        expect_equal(.t$ok, 1L, label = .lab)
        expect_equal(.v$ok, 1L, label = paste(.lab, "vjp"))
        expect_equal(.c$ok, 1L, label = paste(.lab, "companion only"))
        expect_true(all(is.finite(.t$grad[[1]][[1]])), label = .lab)
        expect_equal(.v$grad[[1]][[1]], .t$grad[[1]][[1]], tolerance = 1e-10, label = paste(.lab, "vjp"))
        expect_equal(.c$grad[[1]][[1]], .t$grad[[1]][[1]], tolerance = 1e-10, label = paste(.lab, "companion only"))
      }
    }
  })
})
