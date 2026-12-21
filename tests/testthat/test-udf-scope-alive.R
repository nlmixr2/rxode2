test_that("the scope frame is found by its number, and a dead one is seen", {
  .inside <- function() {
    .udfEnvLocal(environment())
    list(
      pos = .udfEnv$scopePos,
      alive = .udfScopeAlive(),
      nested = (function() .udfScopeAlive())()
    )
  }
  .r <- .inside()
  expect_true(.r$alive)
  expect_true(.r$nested)
  expect_false(is.na(.r$pos))
  # the scope ended with its frame: nothing is kept
  expect_equal(.udfEnv$depth, 0L)
  expect_true(is.na(.udfEnv$scopePos))
  # a frame whose restore was dropped is seen as gone
  .dropped <- function() {
    .udfEnvLocal(environment())
    on.exit(NULL)
    NULL
  }
  .dropped()
  expect_equal(.udfEnv$depth, 1L)
  expect_false(.udfScopeAlive())
  .udfEnvEndDeadScope()
  expect_equal(.udfEnv$depth, 0L)
  # a scope frame the number of which is not known is searched for
  .search <- function() {
    .udfEnvLocal(environment())
    .udfEnv$scopePos <- NA_integer_
    .udfScopeAlive()
  }
  expect_true(.search())
})
