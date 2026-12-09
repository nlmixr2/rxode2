rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The seed registration of the seeded adjoint is process state.  A solve that did not register
  # seeds itself must never see another call's: after a seeded solve that errors, a plain solve of
  # an adjoint-capable `s` method gives its own result (the output slots), and does not run the
  # seeded sweep (a stale or damaged callback used to be called from the plain Rosenbrock fill).
  .txt <- "d/dt(depot)=-ka*depot\nd/dt(center)=ka*depot-(cl/v)*center\ncp=center/v"
  .par <- c(ka = 1.2, cl = 3.5, v = 25)
  .m <- rxode2(rxode2::.rxAdjointExpand(.txt, names(.par))$text)
  .ev <- et(amt = 100, cmt = "depot") |> et(c(0.5, 1, 2, 4))
  .solve <- function(method) as.data.frame(rxSolve(.m, .par, .ev, method = method))

  test_that("a seeded solve that errors leaves no seeds for the next plain `s` solve", {
    for (.meth in c("ros4s", "dop853s", "radauiia5s")) {
      .ref <- .solve(.meth)
      .sl <- grep("^rx__sens_", names(.ref), value = TRUE)
      expect_true(length(.sl) > 0L, label = .meth)
      expect_false(anyNA(.ref[, .sl]), label = .meth)
      # the covers are registered, then rxSolve() errors (unknown method): the registration must be gone
      .cov <- list(matrix(1, 4, 2))
      .bad <- try(
        rxode2:::.rxAdjointSeeded(
          .m,
          .par,
          .ev,
          .cov,
          3L,
          method = "notAMethod"
        ),
        silent = TRUE
      )
      expect_s3_class(.bad, "try-error")
      .after <- .solve(.meth)
      expect_equal(.after, .ref, label = .meth)
    }
  })

  test_that("a registration left behind by a caller that never clears it is not called by a plain solve", {
    .ref <- .solve("ros4s")
    # register covers and walk away (the `get` that clears is never called): the next solve is the
    # registered solve's, and the one after it a plain one
    .Call(`_rxode2_rxAdjSeedFixedSet`, as.double(rep(1, 8)), 0L, 3L, PACKAGE = "rxode2")
    on.exit(.Call(`_rxode2_rxAdjSeedFixedGet`, PACKAGE = "rxode2"), add = TRUE)
    expect_no_error(suppressWarnings(.solve("ros4s")))
    .Call(`_rxode2_rxAdjSeedFixedGet`, PACKAGE = "rxode2")
    expect_equal(.solve("ros4s"), .ref)
  })
})
