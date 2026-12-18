# Second derivatives of REGISTERED functions, i.e. the multi-variable
# `Derivative(f(...), v1, v2)` that symengine emits during a 2nd-order
# sensitivity expansion.
#
# Before the converter was fixed, every one of these aborted with
# "'Derivative' conversion only takes one function and one argument": the
# multi-variable loop applied `.rxD` for the first variable and then searched
# the RESULT's operands for the next, which only works while each derivative is
# itself a bare registered call.  A derivative that comes back as a product or
# a sum -- which most of them are -- found nothing and threw.  The consequence
# was silent rather than loud further up: a model needing these had no analytic
# 2nd-order sensitivities at all, so the FOCEi-family analytic outer gradient
# fell back to finite differences without saying so.

test_that("a second derivative of a registered function converts", {
  # gammapInv/gammapDer are registered here and their derivatives are NOT bare
  # registered calls, which is exactly the case that used to throw
  for (.e in c("Derivative(gammapInv(a, x), x, x)", "Derivative(gammapDer(a, x), x, x)")) {
    .r <- rxode2::rxFromSE(.e)
    expect_true(is.character(.r) && nzchar(.r), info = .e)
    # it must be parsable R, not a fragment
    expect_silent(str2lang(.r))
  }
})

test_that("a MIXED second partial converts, tuple-form Subs included", {
  # A mixed partial of a multi-argument registered function makes symengine
  # emit simultaneous substitution, `Subs(Derivative(f(a, b), a, b), (a, b),
  # (e1, e2))`.  `(a, b)` is not an R expression, so this used to fail in
  # parse() with "unexpected ','" before the converter ever saw it.
  .r <- rxode2::rxFromSE("Derivative(gammapInv(a, x), a, x)")
  expect_true(is.character(.r) && nzchar(.r))
  expect_silent(str2lang(.r))
})

test_that("the xi renaming is idempotent", {
  # Text passes through the converter twice whenever a converted expression is
  # handed back to symengine and re-converted, which is precisely what a second
  # derivative does.  A non-idempotent rename produced `rxrx_xi_1`, which
  # leaked into the generated model as a free parameter ("the following
  # parameter(s) are required for solving: rxrx_xi_1").
  .r <- rxode2::rxFromSE("Derivative(gammapInv(a, x), a, x)")
  expect_false(grepl("rxrx_xi_", .r, fixed = TRUE))
})

test_that("digamma and trigamma survive the from-symengine direction", {
  # Both are emitted BY registered derivatives (.rxD$gammapDer and
  # .rxD$ibetaDer produce digamma), so they arrive from symengine.  Missing
  # from the arity table they took the user-function path and were rejected as
  # "requires 0 arguments (supplied 1)".
  # literal strings: rxFromSE() treats a CALL as an expression to convert, so
  # paste0(.f, "(x)") would be converted rather than evaluated
  .rd <- rxode2::rxFromSE("digamma(x)")
  expect_true(grepl("digamma", .rd, fixed = TRUE))
  expect_silent(str2lang(.rd))
  .rt <- rxode2::rxFromSE("trigamma(x)")
  expect_true(grepl("trigamma", .rt, fixed = TRUE))
  expect_silent(str2lang(.rt))
})

test_that("Subs() keeps an operator replacement grouped where the symbol stood", {
  # B/v with v = a*b was written B/a*b: the cross derivative of a linCmt() model
  # with v <- tv*exp(eta.v) came out multiplied by v^2
  .env <- list(x = 2, a = 3, b = 5)
  .cases <- c(
    "Subs(x/v, v, a*b)" = 2 / 15,
    "Subs(x/v, v, a + b)" = 2 / 8,
    "Subs(x - v, v, a - b)" = 4,
    "Subs(v^x, v, a*b)" = 225,
    "Subs(x/v, v, -a)" = -2 / 3,
    "Subs(x/v, v, a/b)" = 10 / 3,
    "Subs(x^v, v, a - b)" = 0.25,
    "Subs(v^x, v, -a)" = 9,
    "Subs(v - x, v, a - b)" = -4,
    "Subs(x + v, v, a*b)" = 17,
    "Subs(x/-v, v, a*b)" = -2 / 15,
    "Subs(x*+v, v, a + b)" = 16,
    "Subs(x**-v, v, a*b)" = 2^-15,
    "Subs(x/-v, v, a/b)" = -10 / 3,
    "Subs(v**x, v, a**b)" = 243^2,
    "Subs(x/v, v, -3)" = -2 / 3,
    "Subs(Subs(x/v, v, u), u, a*b)" = 2 / 15,
    # a Subs() result used as a divisor, power base or exponent
    "Subs(x/v, v, Subs(a*w, w, b))" = 2 / 15,
    "a/Subs(x*v, v, b)" = 3 / 10,
    "Subs(x*v, v, b)**a" = 1000,
    "a**Subs(x*v, v, b)" = 3^10,
    "a/-Subs(x*v, v, b)" = -3 / 10,
    "a**-Subs(x*v, v, b)" = 3^-10,
    "Subs(a/-w, w, Subs(x*v, v, b))" = -3 / 10,
    "ifelse(a > 1, b, 0)/Subs(x*v, v, a)" = 5 / 6,
    "sin(a/Subs(x*v, v, b))" = sin(3 / 10),
    "sin(a/-Subs(x*v, v, b))" = sin(-3 / 10),
    "sin(a*pi/Subs(x*v, v, b))" = sin(3 * pi / 10),
    "Subs(sin(a/w), w, Subs(x*v, v, b))" = sin(3 / 10),
    "a/Subs(x*v, v, b)^1" = 3 / 10,
    "Subs(a^w, w, x^b)" = 3^(2^5)
  )
  # the C emitter declines what it cannot group, so both paths give the same text
  for (.e in names(.cases)) {
    .rc <- withr::with_options(list(rxode2.symengineC = TRUE), rxode2::rxFromSE(.e))
    .rr <- withr::with_options(list(rxode2.symengineC = FALSE), rxode2::rxFromSE(.e))
    expect_identical(.rc, .rr, info = .e)
  }
  # grouping only where it is needed
  expect_identical(rxode2::rxFromSE("Subs(v - x, v, a - b)"), "(a-b-x)")
  expect_identical(rxode2::rxFromSE("Subs(x/v, v, a*b)"), "x/(a*b)")
  for (.c in c(TRUE, FALSE)) {
    withr::with_options(list(rxode2.symengineC = .c), {
      for (.e in names(.cases)) {
        .r <- rxode2::rxFromSE(.e)
        expect_equal(eval(str2lang(.r), .env), .cases[[.e]], info = paste(.e, "->", .r, "C:", .c))
      }
      .l <- symengine::S("linCmtB(rx__PTR__,t,2,1,1,-1,-1,1,cl,tv*ev,0,0,0,0,ka)")
      .d <- symengine::D(symengine::D(.l, symengine::S("ev")), symengine::S("ka"))
      .r <- rxode2::rxFromSE(.d)
      expect_false(grepl("/(tv\\*ev|ev\\*tv)", .r), info = .r)
      expect_true(grepl("/\\((tv\\*ev|ev\\*tv)\\)", .r), info = .r)
    })
  }
})
