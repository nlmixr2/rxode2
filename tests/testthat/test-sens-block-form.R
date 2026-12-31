rxTest({
  # Which models get the Jacobian of the plain states only (.rxJacPlainOnly()), and who reads it

  test_that("the block form is for equations that have it, not for names", {
    .is <- function(...) .rxJacPlainOnly(rxode2(paste(..., sep = "\n")))
    .a <- "d/dt(a) = -k*a"
    expect_true(.is(.a, "d/dt(rx__sens_a_BY_k__) = -k*rx__sens_a_BY_k__ - a"))
    # equations of its own
    expect_false(.is(.a, "d/dt(rx__sens_a_BY_k__) = -2*k*rx__sens_a_BY_k__ - a"))
    # also beside a large constant
    expect_false(.is("d/dt(a) = 0", "d/dt(rx__sens_a_BY_k__) = 1e9 - 500*rx__sens_a_BY_k__"))
    # an adjoint quadrature: it does not read itself
    expect_false(.is("d/dt(a) = -k*a", "d/dt(l) = k*l", "d/dt(rx__sens_a_BY_k__) = l*a"))
    # a plain state that reads a sensitivity
    expect_false(.is("d/dt(a) = -k*a + rx__sens_a_BY_k__", "d/dt(rx__sens_a_BY_k__) = -k*rx__sens_a_BY_k__ - a"))
    # wrong in one branch only
    .if <- function(x) {
      .is(
        "if (t > 3) {",
        .a,
        "d/dt(rx__sens_a_BY_k__) = -k*rx__sens_a_BY_k__ - a",
        "} else {",
        .a,
        paste0("d/dt(rx__sens_a_BY_k__) = -", x, "*rx__sens_a_BY_k__ - a"),
        "}"
      )
    }
    expect_true(.if("k"))
    expect_false(.if("3"))
    # wrong only in the inner else of the outer if
    .nest <- function(x, first = "") {
      .is(
        first,
        .a,
        "if (t > 3) {",
        "if (t > 5) {",
        "g = k",
        "} else {",
        paste0("g = ", x),
        "}",
        "} else {",
        "g = k",
        "}",
        "d/dt(rx__sens_a_BY_k__) = -g*rx__sens_a_BY_k__ - a"
      )
    }
    expect_true(.nest("k"))
    expect_false(.nest("3"))
    # more combinations than are checked, and a chain with few of them
    .z <- paste(sprintf("z%d = ifelse(t > %d, 1, 2)", 1:5, 1:5), collapse = "\n")
    expect_false(.nest("k", .z))
    .chain <- paste(sprintf("if (t > %d) {\nz = %d\n} else ", 10:4, 10:4), collapse = "")
    expect_true(.nest("k", paste0(.chain, "{\nz = 0\n}")))
    # wrong in one combination, or on one side of a comparison
    .s <- "d/dt(rx__sens_a_BY_k__) = -k*rx__sens_a_BY_k__ - a"
    .q <- "q = ifelse(t > 1, 1, 0)\nr = ifelse(t > 2, 0, 1)"
    expect_true(.is(.q, .a, paste0(.s, " + q*r")))
    expect_false(.is(.q, .a, paste0(.s, " + q*r*rx__sens_a_BY_k__")))
    expect_false(.is(.a, paste0(.s, " + (t > 50)*rx__sens_a_BY_k__")))
    expect_false(.is(.a, paste0(.s, " + (t < 50)*rx__sens_a_BY_k__")))
    expect_false(.is(.a, paste0(.s, " + (t > 50)*(t < 100)*rx__sens_a_BY_k__")))
    .o <- paste0(" + (t > ", 201:206, ")", collapse = "")
    expect_false(.is(.a, paste0(.s, .o, " + (t > 50)*(t < 100)*rx__sens_a_BY_k__")))
    # not a polynomial in the sensitivity, which the values at one point can hide; in an output it is no matter
    for (.x in c("abs(rx__sens_a_BY_k__)", "(rx__sens_a_BY_k__^2)^0.5", "w")) {
      expect_false(.is("w = max(rx__sens_a_BY_k__, 0)", .a, sprintf("d/dt(rx__sens_a_BY_k__) = -k*%s - a", .x)))
    }
    expect_true(.is(.a, .s, "w = exp(rx__sens_a_BY_k__)", "z = abs(w) + (rx__sens_a_BY_k__ > 0)"))
    # a state in a condition, a comparison or a function with a jump, also through a variable
    for (.f in c("(a > c0)", "abs(a)", "max(a, 1)", "ifelse(a > 1, 1, 2)", "ReLU(a)", "w")) {
      .m <- paste0("w = 1 + (a > 1)\nd/dt(a) = -k*a*", .f)
      expect_false(.is(.m, paste0("d/dt(rx__sens_a_BY_k__) = -k*rx__sens_a_BY_k__*", .f, " - a*", .f)))
    }
    # another derivative at negative states; equations without a value there are no matter
    expect_false(.is("d/dt(a) = -k*(a^2)^0.5", "d/dt(rx__sens_a_BY_k__) = -k*rx__sens_a_BY_k__ - (a^2)^0.5"))
    expect_true(.is(rxNorm(rxode2("d/dt(x) = -k*x*log(x)", calcSens = "k"))))
    # a delayed sensitivity, and derivatives with the constants of C
    for (.f in c("d/dt(x) = r - k*delay(x, 1)", "d/dt(x) = -k*erf(x)", "d/dt(x) = -k*phi(x)")) {
      expect_true(.rxJacPlainOnly(rxode2(.f, calcSens = "k")))
    }
    # the same comparison written in three ways
    expect_true(.is(
      "d/dt(a) = -k*a*(t > 50)",
      "d/dt(rx__sens_a_BY_k__) = -k*rx__sens_a_BY_k__*(50 < t) - a*(1 - (t <= 50))"
    ))
    .m <- paste0("d/dt(x) = -k*x*(1", paste0(" + (t > c", 1:6, ")", collapse = ""), ")")
    expect_true(.is(rxNorm(rxode2(.m, calcSens = c("k", "c1")))))
    # a sensitivity read by a condition, by a comparison, and through a variable
    expect_false(.is("d/dt(a) = -ifelse(rx__sens_a_BY_k__ > 0, k, 2*k)*a", .s))
    expect_false(.is("d/dt(a) = -k*a + (rx__sens_a_BY_k__ > 50)", .s))
    expect_false(.is(
      "w = rx__sens_a_BY_k__ + 1",
      "d/dt(a) = -k*a",
      "if (w > 0) {",
      "g = k",
      "} else {",
      "g = 3",
      "}",
      .s
    ))
    # a tanh() of the model
    expect_false(.is(.a, "d/dt(rx__sens_a_BY_k__) = -k*rx__sens_a_BY_k__ - a + tanh(rx__sens_a_BY_k__)"))
    expect_false(.is(.a, "d/dt(rx__sens_a_BY_k__) = -k*rx__sens_a_BY_k__ - a + tanh(10*rx__sens_a_BY_k__)"))
    expect_false(.is("d/dt(a) = -k*tanh(a)", "d/dt(rx__sens_a_BY_k__) = -tanh(a)"))
    for (.f in c("d/dt(x) = -k*tanh(x)", "d/dt(x) = -k*x*(t > c0)", "d/dt(x) = -k*abs(c0 - 1)*x")) {
      .s <- rxNorm(rxode2(.f, calcSens = "k"))
      expect_true(.is(.s))
      expect_true(.is(suppressMessages(rxOptExpr(.s))))
    }
  })

  test_that("the plain states' Jacobian is never taken for the whole one", {
    .m <- rxode2("d/dt(x) = -a*x^2; x(0) = 2", calcSens = "a")
    .ev <- et(c(0, 0.1, 1))
    .s <- rxSolve(.m, c(a = 100), .ev, method = "ros4")
    expect_equal(rxModelVars(.s)$trans[["jac"]], "coupled")
    .t <- c(0, 0.1, 1)
    for (.me in c("lsoda", "lsode", "bdf", "indLin", "liblsoda", "ros4")) {
      .r <- as.data.frame(rxSolve(.s, .ev, method = .me, atol = 1e-10, rtol = 1e-10))
      expect_equal(.r$rx__sens_x_BY_a__, -4 * .t / (1 + 200 * .t)^2, tolerance = 1e-7)
    }
    .p <- .rxJacStateModel(.m)$obj
    expect_false(.rxGpuHasJac(.p))
    # the whole one from the model that has the plain states' lines, and one that is given
    .f <- .rxJacStateModel(.p, full = TRUE)$obj
    expect_equal(rxModelVars(.f)$trans[["jac"]], "fulluser")
    expect_true(.rxGpuHasJac(.f))
    # without sensitivity states the lines of all states are the whole Jacobian
    expect_equal(rxModelVars(.rxJacStateModel(rxode2("d/dt(x) = -a*x^2"))$obj)$trans[["jac"]], "fulluser")
  })

  test_that("a state that starts on the threshold of a comparison", {
    # a difference across the jump is 1e8 times the jump
    .m <- rxode2(
      "d/dt(d) = -ka*d
       d/dt(x) = ka*d - ke*x
       d/dt(e) = kin*(x > 0) - kout*e",
      calcSens = "kin"
    )
    .p <- c(ka = 1, ke = 0.1, kin = 1, kout = 0.5)
    .f <- function(...) rxSolve(.m, .p, et(amt = 10, cmt = "d") |> et(0:10), ...)$rx__sens_e_BY_kin__
    expect_equal(.f(method = "ros6", hmin = 0.02), .f(method = "dop853", atol = 1e-10, rtol = 1e-10), tolerance = 0.01)
  })
})
