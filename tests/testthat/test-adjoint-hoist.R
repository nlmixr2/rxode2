test_that("kernel lines: parameter-only subexpressions left inline are hoisted, same trees", {
  .h <- utils::getFromNamespace(".rxAdjointHoistInline", "rxode2")
  ln <- c(
    "rx_expr_17=(rx_expr_10)*rx__vjpL_8__",
    "d/dt(x)=(-rx_expr_29-exp(rx_expr_30-(rx_expr_27)))*L1+(rx_expr_29*rx_expr_14+exp(rx_expr_30-(rx_expr_27))*rx_expr_14)*center",
    "d/dt(z)=(-4+rx_expr_0)*y+rnorm()*y",
    "d/dt(w)=0",
    "d/dt(v)=(-rx_expr_0)*y"
  )
  lhs <- trimws(sub("[~=].*$", "", ln))
  rhs <- sub("^[^~=]*[~=]", "", ln)
  known <- c("rx_expr_10", "rx_expr_29", "rx_expr_30", "rx_expr_27", "rx_expr_14", "rx_expr_0")
  r <- .h(rhs, lhs, rep(FALSE, length(ln)), known)
  expect_equal(r$name, c("rx_expr_h1", "rx_expr_h2", "rx_expr_h3"))
  expect_equal(r$line, 2:3)
  # a hoisted subtree is replaced by its name, the rest of the tree unchanged
  expect_equal(str2lang(sub("^[^=]*=", "", r$repl[1])), quote(rx_expr_h1 * L1 + rx_expr_h2 * center))
  expect_equal(str2lang(r$text[1]), quote((-rx_expr_29 - exp(rx_expr_30 - (rx_expr_27)))))
  # an impure call (rnorm) and a bare sign / parenthesis are left in place
  expect_equal(str2lang(sub("^[^=]*=", "", r$repl[2])), quote(rx_expr_h3 * y + rnorm() * y))
  # the same values: each line evaluated before and after
  e <- list2env(list(
    rx_expr_10 = 1.3,
    rx_expr_29 = 0.7,
    rx_expr_30 = 2.1,
    rx_expr_27 = 0.4,
    rx_expr_14 = -0.2,
    rx_expr_0 = 3.3,
    L1 = 0.9,
    center = 11.5,
    y = 2.5
  ))
  for (k in seq_along(r$name)) {
    assign(r$name[k], eval(str2lang(r$text[k]), e), envir = e)
  }
  expect_identical(eval(str2lang(rhs[2]), e), eval(str2lang(sub("^[^=]*=", "", r$repl[1])), e))
})

test_that("hoist table and adjoint model cache keys over 10000 bytes work (environment names are limited)", {
  .hoist <- utils::getFromNamespace(".rxAdjointHoist", "rxode2")
  .v <- paste0("parameter_with_a_long_name_number_", seq_len(300))
  .e <- paste0("exp(", paste(.v, collapse = "+"), ")")
  .big <- c(paste0("y=", .e, "*x"), paste0("z=", .e, "*w"))
  expect_gt(nchar(.e, "bytes"), 10000L)
  .r <- expect_no_error(.hoist(.big, .v))
  expect_length(.r$defs, 1L) # equal trees share one statement
})

# Run the cache tests against an empty adjoint model cache and no rxCondition(), restoring both on exit, so
# their mocked entries never reach a later test and a rerun in the same session starts clean.
.localAdjointCacheState <- function(env = parent.frame()) {
  .saved <- as.list(.rxAdjointModelCache, all.names = TRUE)
  .cnd <- .rxState$conditionLst
  rm(list = ls(.rxAdjointModelCache, all.names = TRUE), envir = .rxAdjointModelCache)
  .rxState$conditionLst <- list()
  withr::defer(
    {
      rm(list = ls(.rxAdjointModelCache, all.names = TRUE), envir = .rxAdjointModelCache)
      list2env(.saved, envir = .rxAdjointModelCache)
      .rxState$conditionLst <- .cnd
    },
    envir = env
  )
}

test_that("adjoint model cache keys over 10000 bytes work", {
  .localAdjointCacheState()
  .txt <- paste0(paste0("a", seq_len(1500), "=", seq_len(1500), collapse = "\n"), "\nd/dt(x)=-k*x")
  expect_gt(nchar(.txt, "bytes"), 10000L)
  .n <- 0L
  testthat::local_mocked_bindings(
    .rxAdjointExpand = function(...) list(text = "x", np = 1L),
    .rxAdjointCompile = function(text) {
      .n <<- .n + 1L
      list(compiled = .n)
    },
    .rxSensVarNames = function(calcSens, ...) calcSens,
    .rxParams = function(...) "k",
    .package = "rxode2"
  )
  .m <- utils::getFromNamespace(".rxAdjointModel", "rxode2")
  .a <- expect_no_error(.m(.txt, "k"))
  .m(.txt, "k")
  expect_identical(.n, 1L) # the second call hits the cache
})

test_that("seeded adjoint cache key over 10000 bytes works", {
  .localAdjointCacheState()
  .txt <- paste0(paste0("a", seq_len(1500), "=", seq_len(1500), collapse = "\n"), "\nd/dt(x)=-k*x")
  .n <- 0L
  testthat::local_mocked_bindings(
    .rxAdjointExpand = function(...) list(text = "x", np = 1L),
    .rxAdjointCompile = function(text) {
      .n <<- .n + 1L
      list(compiled = .n)
    },
    .rxSensVarNames = function(calcSens, ...) calcSens,
    .rxParams = function(...) "k",
    .rxAdjointSeeded = function(...) stop("reached"),
    .package = "rxode2"
  )
  .s <- utils::getFromNamespace("rxSolveAdjointSeeded", "rxode2")
  expect_error(.s(.txt, NULL, NULL, "k", NULL), "reached", fixed = TRUE)
  expect_error(.s(.txt, NULL, NULL, "k", NULL), "reached", fixed = TRUE)
  expect_identical(.n, 1L) # the second call hits the cache
})

test_that("adjoint model cache is keyed by the model's parsed md5: no sharing between models, no rxNorm", {
  .localAdjointCacheState()
  .m1 <- rxode2::rxode2("d/dt(x) = -k*x; y = x")
  .m2 <- rxode2::rxode2("d/dt(x) = -k*x*x; y = x")
  expect_identical(rxode2::rxModelVars(.m1)$params, rxode2::rxModelVars(.m2)$params)
  .n <- 0L
  .nNorm <- 0L
  testthat::local_mocked_bindings(
    .rxAdjointExpand = function(...) list(text = "x", np = 1L),
    .rxAdjointCompile = function(text) {
      .n <<- .n + 1L
      list(compiled = .n)
    },
    rxNorm = function(...) {
      .nNorm <<- .nNorm + 1L
      "x"
    },
    .package = "rxode2"
  )
  .m <- utils::getFromNamespace(".rxAdjointModel", "rxode2")
  .a <- .m(.m1, "k")
  .b <- .m(.m2, "k")
  expect_identical(.n, 2L) # same parameters, different models: two entries
  expect_false(identical(.a, .b))
  expect_identical(.m(.m1, "k"), .a)
  expect_identical(.m(.m2, "k"), .b)
  expect_identical(.n, 2L) # hits
  .m(.m1, "k", stiff = TRUE) # the stiff flag is part of the key
  expect_identical(.n, 3L)
  expect_identical(.nNorm, 0L) # the key never builds the model text
})

test_that("adjoint model cache key follows rxCondition()", {
  .localAdjointCacheState()
  .m1 <- rxode2::rxode2("if (a == 1) { d/dt(x) = -k*x } else { d/dt(x) = -2*k*x }; y = x")
  testthat::local_mocked_bindings(
    .rxAdjointExpand = function(object, ...) list(text = rxode2::rxNorm(object), np = 1L),
    .rxAdjointCompile = function(text) list(compiled = text),
    .package = "rxode2"
  )
  .m <- utils::getFromNamespace(".rxAdjointModel", "rxode2")
  .all <- .m(.m1, "k")
  .cnd <- rxode2::rxNorm(.m1, TRUE)
  for (.c in .cnd) {
    rxode2::rxCondition(.m1, .c)
    .r <- .m(.m1, "k")
    expect_identical(.r$info$text, rxode2::rxNorm(.m1)) # the expansion of the condition in force
    expect_false(identical(.r, .all))
  }
  rxode2::rxCondition(.m1, FALSE)
  expect_identical(.m(.m1, "k"), .all)
})

test_that("a shared `~` line of parameters and a state has its exp() of parameters hoisted, a `~` line of parameters alone is kept", {
  h <- utils::getFromNamespace(".rxAdjointHoist", "rxode2")
  r <- h(
    c("rx_expr_s41__~(exp(THETA_4_+ETA_4_))+x2", "rx_expr_s4__~exp(THETA_1_+ETA_1_)", "d/dt(x)=exp(a)*x"),
    c("THETA_4_", "ETA_4_", "THETA_1_", "ETA_1_", "a")
  )
  expect_equal(r$defs, c(".rxh1__~exp(THETA_4_ + ETA_4_)", ".rxh2__~exp(a)"))
  expect_equal(r$lines[1:2], c("rx_expr_s41__~(.rxh1__) + x2", "rx_expr_s4__~exp(THETA_1_+ETA_1_)"))
  expect_equal(r$lines[3], "d/dt(x)=.rxh2__ * x")
})
