rxTest({
  # A compartment turned off (evid 2, negative cmt) is held at its initial value
  # until it is turned on; method = "indLin" must do as the ODE solvers do.
  .ode <- "d/dt(depot) = -ka*depot
d/dt(central) = ka*depot - vm*central/(km + central/v)/v - q/v*central + q/v2*periph
d/dt(periph) = q/v*central - q/v2*periph
"
  .mexp <- "matExp()
cmt(depot)
cmt(central)
cmt(periph)
k_depot_central <- ka
k_central_periph <- q/v
k_periph_central <- q/v2
indLin(central) <- -vm*central/(km + central/v)/v
"
  .p <- c(ka = 1, v = 10, q = 4, v2 = 20, vm = 20, km = 2)
  .obs <- data.frame(time = seq(0.5, 12, by = 0.5) + 0.01, evid = 0, amt = 0, cmt = "central", rate = 0)
  # periph off at 3 and on at 6, a dose into it while off, an infusion running
  .ev <- rbind(
    data.frame(
      time = c(0, 2, 3, 4, 6),
      evid = c(1, 1, 2, 1, 2),
      amt = c(100, 80, 0, 50, 0),
      cmt = c("depot", "central", "-periph", "periph", "periph"),
      rate = c(0, 20, 0, 0, 0)
    ),
    .obs
  )
  .off <- rbind(
    data.frame(
      time = c(0, 3, 6),
      evid = c(1, 2, 2),
      amt = c(100, 0, 0),
      cmt = c("depot", "-central", "central"),
      rate = 0
    ),
    .obs
  )
  .check <- function(m, ref, label) {
    for (.e in list(.ev, .off)) {
      .e <- .e[order(.e$time), ]
      .r <- rxSolve(ref, .p, .e, method = "dop853", atol = 1e-12, rtol = 1e-12)
      .s <- rxSolve(m, .p, .e, method = "indLin", atol = 1e-10, rtol = 1e-10)
      .cols <- setdiff(intersect(names(.r), names(.s)), "time")
      .err <- vapply(
        .cols,
        function(n) max(abs(.s[[n]] - .r[[n]]) / pmax(1, abs(.r[[n]]))),
        double(1)
      )
      expect_lt(max(.err), 1e-5, label = label)
    }
  }

  test_that("indLin holds a switched-off compartment", {
    .m <- rxode2(.ode)
    .check(.m, .m, "ODE model")
    .check(rxode2(.mexp), .m, "matExp() model")
  })

  test_that("indLin holds the sensitivities of a switched-off compartment", {
    .check(
      rxode2(rxSensMatExp(.ode, calcSens = c("vm", "q"))),
      rxode2(.ode, calcSens = c("vm", "q")),
      "sensitivity model"
    )
  })
})
