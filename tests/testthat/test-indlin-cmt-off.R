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
  # infusion into central running while periph is off from 3 to 6, a dose into
  # depot (periph stays off) at 4
  .across <- rbind(
    data.frame(
      time = c(0, 2, 3, 4, 6),
      evid = c(1, 1, 2, 1, 2),
      amt = c(100, 80, 0, 50, 0),
      cmt = c("depot", "central", "-periph", "depot", "periph"),
      rate = c(0, 20, 0, 0, 0)
    ),
    .obs
  )
  # a dose into periph while it is off turns it on again
  .redose <- .across
  .redose$cmt[4] <- "periph"
  # central off and on again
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
  # depot, which feeds central, off and on again
  .depot <- .off
  .depot$cmt[2:3] <- c("-depot", "depot")
  # a compartment that is off keeps its initial value but reads as 0
  .init <- "depot(0) = 50\nperiph(0) = 30\n"
  .check <- function(m, ref, label) {
    for (.e in list(.across, .redose, .off, .depot)) {
      .e <- .e[order(.e$time), ]
      .r <- rxSolve(ref, .p, .e, method = "dop853", atol = 1e-12, rtol = 1e-12)
      .s <- rxSolve(m, .p, .e, method = "indLin", atol = 1e-10, rtol = 1e-10)
      .cols <- setdiff(rxState(ref), "output")
      expect_true(all(.cols %in% names(.s)), label = label)
      .err <- vapply(
        .cols,
        function(n) max(abs(.s[[n]] - .r[[n]]) / pmax(1, abs(.r[[n]]))),
        double(1)
      )
      expect_lt(max(.err), 1e-5, label = label)
    }
  }

  test_that("indLin holds a switched-off compartment", {
    for (.i in c("", .init)) {
      .m <- rxode2(paste0(.i, .ode))
      .check(.m, .m, "ODE model")
      .check(rxode2(paste0(.mexp, .i)), .m, "matExp() model")
    }
  })

  test_that("indLin holds the sensitivities of a switched-off compartment", {
    .v <- c("vm", "q")
    for (.i in c("", .init)) {
      .txt <- paste0(.i, .ode)
      .check(
        rxode2(rxSensMatExp(.txt, calcSens = .v)),
        rxode2(.txt, calcSens = .v),
        "sensitivity model"
      )
      .check(
        rxode2(rxSensMatExp(.txt, calcSens = .v, calcSens2 = .v)),
        rxode2(.txt, calcSens = .v, calcSens2 = .v),
        "second-order model"
      )
    }
  })
})
