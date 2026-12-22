# A composite adjoint method transposes each step with the method that took it: the stiff secondary's steps
# (Rosenbrock or implicit RK) match finite differences as the secondary alone does (#2735)
rxTest({
  .csBase <- paste0(
    "d/dt(central) = -k*central - vm*central/(5 + central)\n",
    "d/dt(eff) = ke0*(central - eff) - 0.01*eff^2\n"
  )
  .csObs <- c(0.6, 1.7, 3, 4.5, 8)
  # the largest relative difference of the gradients from central differences
  .csErr <- function(txt, ev, p, method) {
    .fd <- .adjFd(txt, ev, p)
    .a <- suppressWarnings(rxSolveAdjointRk4(
      txt,
      ev,
      params = p,
      calcSens = names(p),
      method = method,
      atol = 1e-10,
      rtol = 1e-10
    ))
    max(vapply(names(.fd), function(.n) max(abs(.a[[.n]] - .fd[[.n]])) / max(abs(.fd[[.n]]), 1e-3), 0))
  }

  test_that("stiff steps of a composite: bolus, lagged bolus, modeled rate() and dur()", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    .p <- c(k = 0.2, vm = 3, ke0 = 300)
    .cases <- list(
      bolus = list(.csBase, et(amt = 100, cmt = "central"), .p),
      lag = list(
        paste0(.csBase, "alag(central) = L\nf(central) = FF\n"),
        et(amt = 100, cmt = "central") |> et(amt = 50, time = 2, cmt = "central"),
        c(.p, L = 0.3, FF = 0.8)
      ),
      rate = list(
        paste0(.csBase, "rate(central) = R\nf(central) = FF\n"),
        et(amt = 100, cmt = "central", rate = -1),
        c(.p, R = 40, FF = 0.8)
      ),
      dur = list(
        paste0(.csBase, "dur(central) = D\nf(central) = FF\n"),
        et(amt = 100, cmt = "central", rate = -2),
        c(.p, D = 2.2, FF = 0.8)
      )
    )
    for (.n in names(.cases)) {
      .c <- .cases[[.n]]
      for (.m in c("dop853s+ros4s", "dop853s+radauiia5s", "dop853s+gauss6s")) {
        expect_lt(.csErr(.c[[1]], .c[[2]] |> et(.csObs), .c[[3]], .m), 1e-5, label = paste(.n, .m))
      }
    }
  })

  test_that("explicit and stiff steps in one solve, under every step control", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    .old <- .rxOneStepCtl()
    withr::defer(.rxOneStepCtl(.old))
    # short intervals run the explicit primary, long ones the stiff secondary
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 50, time = 6, cmt = "central") |>
      et(c(0.3, 0.6, 5, 6.5, 6.8, 7, 12, 12.2))
    .txt <- paste0(.csBase, "alag(central) = L\n")
    .p <- c(k = 0.2, vm = 3, ke0 = 30, L = 0.25)
    for (.ctl in c(0L, 1L, 3L)) {
      .rxOneStepCtl(.ctl)
      for (.m in c("dop853s+ros4s", "dop853s+radauiia5s")) {
        expect_lt(.csErr(.txt, .ev, .p, .m), 1e-5, label = paste(.ctl, .m))
      }
    }
  })

  test_that("a composite whose primary has more than 16 stages", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    .ev <- et(amt = 100, cmt = "central") |> et(c(0.3, 0.6, 5, 5.2))
    .p <- c(k = 0.2, vm = 3, ke0 = 30)
    # 21 and 29 stages
    for (.m in c("c108s+ros4s", "o129s+radauiia5s")) {
      expect_lt(.csErr(.csBase, .ev, .p, .m), 1e-5, label = .m)
    }
  })
})
