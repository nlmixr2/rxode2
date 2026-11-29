# The parser finds symbols and function names through hash tables (not a scan
# of every symbol per identifier); the parsed model must not change.
test_that("a model with thousands of symbols parses to the same variables", {
  n <- 3000
  txt <- paste0(
    "d/dt(x) = -a*x\nv1 = a*x\n",
    paste(sprintf("v%d = v%d*b + v%d", 2:n, 1:(n - 1), pmax(1, (2:n) %/% 2)), collapse = "\n")
  )
  mv <- rxModelVars(txt)
  expect_equal(mv$lhs, paste0("v", 1:n))
  expect_equal(mv$params, c("a", "b"))
  expect_equal(mv$state, "x")
})

test_that("the symbol table starts empty for each parse", {
  big <- paste0("d/dt(x) = -k*x\n", paste(sprintf("w%d = k*%d", 1:500, 1:500), collapse = "\n"))
  expect_length(rxModelVars(big)$lhs, 500)
  mv <- rxModelVars("d/dt(y) = -w2*y\nz = w1 + y")
  expect_equal(mv$params, c("w2", "w1"))
  expect_equal(mv$lhs, "z")
  expect_equal(mv$state, "y")
})

test_that("an interpolation given twice still errors", {
  msg <- capture.output(
    expect_error(rxModelVars("linear(a)\nlocf(a)\nd/dt(x) = -a*x"))
  )
  expect_true(any(grepl("more than one interpolation", msg)))
})

test_that("a variable named like a function keeps its C prefix", {
  f <- tempfile(fileext = ".c")
  on.exit(unlink(f))
  rxode2parse("gamma = k + 1\nz = b\nd/dt(x) = -gamma*x*z", code = f)
  l <- readLines(f)
  expect_true(any(grepl("_rxNotFun_gamma", l, fixed = TRUE)))
  # and only it
  expect_equal(sum(grepl("_rxNotFun_", l, fixed = TRUE)), sum(grepl("_rxNotFun_gamma", l, fixed = TRUE)))
})
