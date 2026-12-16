rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The rk4s-family adjoints read an infusion's dR/dtheta and dF/dtheta blocks
  # with the record and dose history its start was read with (#2502): a
  # modeled rate()/dur()/f() reading dosenum() (also at steady state) or a
  # covariate that changes at a record tied with the dose.
  .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center"
  .meths <- c("rk4s", "ros4s", "radauiia5s", "dop853s", "dop853s+ros4s")
  .tt <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 30, 40)
  .twoDoses <- function(rate) {
    et(amt = 100, cmt = "depot", time = 1, rate = rate) |>
      et(amt = 60, cmt = "depot", time = 12, rate = rate) |>
      et(.tt)
  }
  .scen <- list(
    rateDosenum = list(
      txt = paste0(.base, "\nrate(depot) <- r*(1 + 0.2*dosenum())"),
      p = c(ka = 1.2, k = 0.2, r = 20),
      ev = .twoDoses(-1)
    ),
    durDosenum = list(
      txt = paste0(.base, "\ndur(depot) <- 50/r*(1 + 0.2*dosenum())"),
      p = c(ka = 1.2, k = 0.2, r = 20),
      ev = .twoDoses(-2)
    ),
    fixedRateFDosenum = list(
      txt = paste0(.base, "\nf(depot) <- fd*(1 + 0.2*dosenum())"),
      p = c(ka = 1.2, k = 0.2, fd = 0.7),
      ev = .twoDoses(20)
    ),
    rateFDosenum = list(
      txt = paste0(.base, "\nrate(depot) <- r\nf(depot) <- fd*(1 + 0.2*dosenum())"),
      p = c(ka = 1.2, k = 0.2, r = 20, fd = 0.7),
      ev = .twoDoses(-1)
    ),
    durFDosenum = list(
      txt = paste0(.base, "\ndur(depot) <- 50/r\nf(depot) <- fd*(1 + 0.2*dosenum())"),
      p = c(ka = 1.2, k = 0.2, r = 20, fd = 0.7),
      ev = .twoDoses(-2)
    ),
    ssFixedRateFDosenum = list(
      txt = paste0(.base, "\nf(depot) <- fd*(1 + 0.2*dosenum())"),
      p = c(ka = 1.2, k = 0.2, fd = 0.7),
      ev = et(amt = 100, cmt = "depot", rate = 20, ii = 12, ss = 1, time = 1) |> et(.tt)
    ),
    ssRateDosenum = list(
      txt = paste0(.base, "\nrate(depot) <- r*(1 + 0.2*dosenum())"),
      p = c(ka = 1.2, k = 0.2, r = 20),
      ev = et(amt = 100, cmt = "depot", rate = -1, ii = 12, ss = 1, time = 1) |> et(.tt)
    ),
    covTied = list(
      txt = paste0(.base, "\ndur(depot) <- 50/(r*x)"),
      p = c(ka = 1.2, k = 0.2, r = 20),
      ev = data.frame(
        id = 1,
        time = c(0, 6, 6, 9, 14, 20, 30),
        amt = c(0, 100, 0, 0, 0, 0, 0),
        evid = c(0, 1, 0, 0, 0, 0, 0),
        rate = c(0, -2, 0, 0, 0, 0, 0),
        cmt = c(2, 1, 2, 2, 2, 2, 2),
        x = c(1, 1, 5, 5, 5, 5, 5)
      )
    )
  )

  test_that("rk4s-family adjoints read an infusion's blocks with its dose's record and dose history", {
    for (.nm in names(.scen)) {
      .k <- .scen[[.nm]]
      .ref <- .adjFd(.k$txt, .k$ev, .k$p, rateAtDoseTime = TRUE, durAtDoseTime = TRUE)
      for (.m in .meths) {
        .a <- rxSolveAdjointRk4(
          .k$txt,
          .k$ev,
          params = .k$p,
          calcSens = names(.k$p),
          method = .m,
          atol = 1e-10,
          rtol = 1e-10,
          hmin = if (.m == "rk4s") 0.001 else 0,
          rateAtDoseTime = TRUE,
          durAtDoseTime = TRUE
        )
        expect_equal(nrow(.a), length(.ref[[1]]), label = paste(.nm, .m, "rows"))
        for (.cn in names(.ref)) {
          expect_lt(max(abs(.a[[.cn]] - .ref[[.cn]])), 1e-6, label = paste(.nm, .m, .cn))
        }
      }
    }
  })
})
