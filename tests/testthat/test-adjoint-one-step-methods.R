# Which plain solver each one-step adjoint method reverses, and the pair quadratures they decline.
test_that("the adjoint method map names the solver each plain method reverses", {
  .m <- .rxAdjointMethodMap()
  expect_equal(.m$adjoint[.m$method == "dop853"], "dop853s")
  expect_equal(.m$adjoint[.m$method == "ros4"], "ros4s")
  expect_equal(.m$adjoint[.m$method == "radauiia5"], "radauiia5s")
  expect_equal(.m$adjoint[.m$method == "liblsoda"], "liblsodaadj")
  expect_true(all(.m$exact))
  expect_equal(
    .m$steps[match(c("ros4", "liblsoda", "dop853", "radauiia5"), .m$method)],
    c("controlled", "plain", "controlled", "fixed")
  )
  expect_true(.m$stiff[.m$method == "ros4"])
  expect_false(.m$stiff[.m$method == "dop853"])
  expect_true(.m$companion[.m$method %in% c("dop853", "ros4", "radauiia5", "liblsoda")] |> all())
})

# A request for pair quadratures through a one-step engine used to return NaN pair rows with ok = 1: the R entry
# stops for an explicit one-step method and the C entry declines (ok = 0) when the method is reached by a plain name.
test_that("one-step adjoint methods decline pair quadratures", {
  skip_on_cran()
  withr::local_options(rxode2.useLinCmt = FALSE)
  .txt <- paste(
    c(
      "param(tka, tcl, tv, etacl, etav)",
      "d/dt(depot) = -exp(tka)*depot",
      "d/dt(center) = exp(tka)*depot - exp(tcl+etacl-tv-etav)*center",
      "d/dt(s_depot_1) = -exp(tka)*s_depot_1",
      "d/dt(s_depot_2) = -exp(tka)*s_depot_2",
      "d/dt(s_center_1) = exp(tka)*s_depot_1 - exp(tcl+etacl-tv-etav)*(center + s_center_1)",
      "d/dt(s_center_2) = exp(tka)*s_depot_2 + exp(tcl+etacl-tv-etav)*(center - s_center_2)"
    ),
    collapse = "\n"
  )
  .eta <- c("etacl", "etav")
  .prm <- c(tka = 0.3, tcl = 1, tv = 3, etacl = 0.1, etav = -0.05)
  .ev <- et(amt = 320, cmt = "depot") |> et(c(0.5, 1, 2, 4, 8, 12, 24))
  .x0 <- c("depot", "center")
  .x <- .rxAdjointExpand(.txt, c(.eta, "tka"), slots = FALSE, vjp = TRUE, jac = FALSE, hvp = .eta)
  .m <- rxode2(.x$text)
  .tan <- matrix(-1L, 2L, .x$ns)
  for (.l in 1:2) {
    for (.c in 1:2) {
      .tan[.l, .c] <- match(sprintf("s_%s_%d", .x0[.c], .l), .x$st) - 1L
    }
  }
  .v <- .rxAdjointVjpModel(.m, .x$vjpText)
  set.seed(3)
  .cov <- cbind(matrix(rnorm(2 * 7), 7, 2), matrix(0, 7, 4))
  .run <- function(method) {
    .rxAdjointSeeded(
      .m,
      .prm,
      .ev,
      .cov,
      .x$np,
      vjp = .v,
      pairs = list(tan = .tan, par = 0:1, hess = FALSE),
      method = method,
      atol = 1e-10,
      rtol = 1e-10
    )
  }
  for (.meth in c("dop853s", "ros4s", "radauiia5s")) {
    expect_error(.run(.meth), .meth, fixed = TRUE)
  }
  # reached by its plain name (the discrete engine is substituted): the C entry declines
  .r <- suppressWarnings(.run("dop853"))
  expect_identical(.r$ok, 0L)
  expect_true(all(is.na(.r$pair)))
})
