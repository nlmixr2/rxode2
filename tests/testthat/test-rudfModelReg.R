rxTest({
  test_that(".udfRegActivate() leaves none of its registrations when one fails", {
    # what a mirai daemon is sent for a C user function, with the symengine
    # function it rebuilds
    .reg <- function(n) {
      list(
        eq = 1L,
        code = sprintf("double %s(double x) { return x; }", n),
        sfs = symengine::Function(n),
        d = NULL
      )
    }
    .names <- c("fleak1887a", "fleak1887b")
    .before <- lapply(.names, .udfRegGet)
    expect_null(.before[[1]]$eq)
    .setReal <- .udfRegSet
    .st <- new.env(parent = emptyenv())
    .st$failed <- FALSE
    # the second name is set, then its registration fails
    local_mocked_bindings(
      .udfRegSet = function(name, reg) {
        .setReal(name, reg)
        if (name == "fleak1887b" && !.st$failed) {
          .st$failed <- TRUE
          stop("registration failed")
        }
        invisible()
      },
      .package = "rxode2"
    )
    expect_error(
      .udfRegActivate(stats::setNames(lapply(.names, .reg), .names)),
      "registration failed"
    )
    expect_true(.st$failed)
    expect_identical(lapply(.names, .udfRegGet), .before)
    # a call that succeeds keeps its registrations, and returns what to restore
    .saved <- .udfRegActivate(list(fleak1887a = .reg("fleak1887a")))
    expect_identical(.udfRegGet("fleak1887a")$eq, 1L)
    .udfRegRestore(.saved)
    expect_identical(.udfRegGet("fleak1887a"), .before[[1]])
  })
})
