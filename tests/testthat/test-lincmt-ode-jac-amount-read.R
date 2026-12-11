rxTest({
  # An ODE that reads a linCmt() amount (`central`) with a method that needs a
  # Jacobian (ros4, ros6, ros54p, ros43, sdirk43): the Jacobian read the amount
  # through linCmtB(), which a model that calls only linCmtA() does not build,
  # and R crashed (segfault).
  .jaPar <- c(ka = 0.5, cl = 1, v = 10, k = 0.05, kin = 1)
  .jaEv <- et(amt = 100) |> et(c(0.5, 1.5, 3, 6.5, 12, 18, 23.5))
  .jaMethods <- c("ros4", "ros6", "ros54p", "ros43", "sdirk43")

  .jaRef <- function() {
    .ode <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl / v * central
      d/dt(eff) <- -k * central * eff + kin
    })
    rxSolve(.ode, .jaPar, .jaEv, method = "dop853", atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
  }

  test_that("the Jacobian of a linCmt() amount read has no linCmtB() call", {
    .m <- rxode2({
      cp <- linCmt(ka, cl, v)
      d/dt(eff) <- -k * central * eff + kin
    })
    .j <- .rxJacStateModel(.m)
    expect_false(grepl("linCmtB", .j$code, fixed = TRUE))
    expect_true(grepl("df(eff)/dy(eff)=-k*central", .j$code, fixed = TRUE))
  })

  test_that("the amount-read replacement handles a depot, a nested call and a sensitivity", {
    .f <- .rxJacLinCmtReads
    expect_equal(.f("a=2*linCmtB(rx__PTR__,t,3,2,1,0,-2,1,cl,v,q,vp,0,0,ka)+1"), "a=2*depot+1")
    expect_equal(.f("a=linCmtB(rx__PTR__,t,3,2,1,2,-2,1,(cl),v,q,vp,0,0,ka)"), "a=peripheral1")
    expect_equal(.f("a=linCmtB(rx__PTR__,t,3,1,0,0,-2,1,cl,v,0,0,0,0,ka)"), "a=central")
    expect_null(.f("a=linCmtB(rx__PTR__,t,3,1,1,-1,-1,1,cl,v,0,0,0,0,ka)"))
  })

  test_that("ros4, ros6, ros54p, ros43 and sdirk43 solve linCmt() + an ODE reading central", {
    skip_if_not_installed("callr")
    .ref <- .jaRef()
    for (.method in .jaMethods) {
      # a subprocess: the old code ended R
      .s <- callr::r(
        function(.par, .ev, .method) {
          library(rxode2)
          .m <- rxode2({
            cp <- linCmt(ka, cl, v)
            d/dt(eff) <- -k * central * eff + kin
          })
          rxSolve(.m, .par, .ev, method = .method, atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
        },
        list(.jaPar, .jaEv, .method)
      )
      expect_equal(.s$eff, .ref$eff, tolerance = 1e-5, label = .method)
      expect_equal(.s$cp, .ref$central / .jaPar[["v"]], tolerance = 1e-6, label = .method)
    }
  })
})
