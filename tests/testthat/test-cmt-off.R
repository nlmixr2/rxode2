rxTest({
  # A compartment turn-off (evid 2 with a negative cmt) resets that state to its
  # initial value at its own record; every method must leave the other output
  # rows, the dose row at t = 0 among them, as they are.
  test_that("a compartment turn-off leaves the first output row alone in every method", {
    .m <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - k * central
    })
    .d <- data.frame(
      id = 1,
      time = c(0, 1, 2, 3),
      evid = c(1, 0, 2, 0),
      amt = c(100, 0, 0, 0),
      cmt = c(1, 1, -1, 1)
    )
    .cen <- function(t) 100 / 0.9 * (exp(-0.1 * t) - exp(-t))
    # rows at t = 1 and t = 3: depot, central, central
    .exact <- c(100 * exp(-1), .cen(1), .cen(2) * exp(-0.1))
    .check <- function(.s, .tol, .lab) {
      expect_identical(.s$time, c(0, 1, 3), label = .lab)
      expect_identical(.s$depot[c(1, 3)], c(100, 0), label = .lab)
      expect_identical(.s$central[1], 0, label = .lab)
      expect_lt(max(abs(c(.s$depot[2], .s$central[2:3]) / .exact - 1)), .tol, label = .lab)
    }
    # vv needs coordinate-momentum state pairs and these adjoint methods need
    # the adjoint expansion, so they refuse this model
    .refused <- c(
      "vv",
      "ros4s",
      "radauiia5s",
      "backwardEulers",
      "gauss6s",
      "sdirk43s",
      "iiic6s",
      "ros43s",
      "ros6s",
      "geng5s",
      "cvodesadj"
    )
    .firstOrder <- c("euler", "eulers", "backwardEuler")
    .secondOrder <- c("heun", "heuns", "midpoint", "midpoints", "ssp22", "trapz", "sb3a", "sb3am4", "em", "iem", "sem")
    .methods <- setdiff(names(odeMethodToInt(NULL)), .refused)
    expect_length(.methods, 169L)
    for (.meth in .methods) {
      expect_no_warning(
        .s <- rxSolve(
          .m,
          c(ka = 1, k = 0.1),
          .d,
          method = !!.meth,
          addDosing = TRUE,
          returnType = "data.frame"
        )
      )
      .tol <- if (.meth %in% .firstOrder) {
        1e-2
      } else if (.meth %in% .secondOrder) {
        2e-4
      } else {
        1e-5
      }
      .check(.s, .tol, .meth)
    }
    # cvode and dop853 solve with dense output in drivers of their own
    for (.meth in c("cvode", "dop853")) {
      expect_no_warning(
        .s <- rxSolve(
          .m,
          c(ka = 1, k = 0.1),
          .d,
          method = !!.meth,
          dense = TRUE,
          addDosing = TRUE,
          returnType = "data.frame"
        )
      )
      .check(.s, 1e-5, paste(.meth, "dense"))
    }
    for (.meth in .refused) {
      expect_error(
        rxSolve(.m, c(ka = 1, k = 0.1), .d, method = .meth),
        "coordinate-momentum pairs|cannot solve a model without the adjoint expansion",
        label = .meth
      )
    }
    # cvodesadj solves the model once it has the adjoint expansion
    .b <- .rxAdjointModel(
      "d/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - k * central",
      c("ka", "k"),
      stiff = .rxAdjointMethodStiff("cvodesadj")
    )
    expect_no_warning(
      .s <- rxSolve(
        .b$model,
        c(ka = 1, k = 0.1),
        .d,
        method = "cvodesadj",
        addDosing = TRUE,
        returnType = "data.frame"
      )
    )
    .check(.s, 1e-5, "cvodesadj")
  })

  test_that("a momentum turn-off leaves the first output row alone with vv", {
    .m <- rxode2({
      d/dt(q) <- p
      d/dt(p) <- -q
    })
    .d <- data.frame(
      id = 1,
      time = c(0, 1, 2, 3),
      evid = c(1, 0, 2, 0),
      amt = c(100, 0, 0, 0),
      cmt = c(2, 2, -2, 2)
    )
    expect_no_warning(
      .s <- rxSolve(.m, .d, method = "vv", addDosing = TRUE, returnType = "data.frame")
    )
    expect_identical(.s$time, c(0, 1, 3))
    expect_identical(.s$q[1], 0)
    expect_identical(.s$p[c(1, 3)], c(100, 0))
    .exact <- 100 * c(sin(1), cos(1), sin(2))
    expect_lt(max(abs(c(.s$q[2], .s$p[2], .s$q[3]) / .exact - 1)), 1e-4)
  })
})
