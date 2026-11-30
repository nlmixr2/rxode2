rxTest({
  # iniRxodePtrs() as a package linking to rxode2 compiles it (see
  # .rxPtrProbeBuild() in helper-rxode2ptr.R), handed function-pointer tables
  # of different lengths.  A package built against a newer rxode2ptr.h and
  # loaded with an older rxode2 sees a shorter table than the header knows.
  # The C library and the two C++ ones (iniRxode2ptr inside and outside an
  # extern "C" block, as C++ packages write it) must agree.
  .probes <- c(
    .rxPtrProbeBuild("rxPtrProbeC", "c"),
    .rxPtrProbeBuild("rxPtrProbeCxxIn", "cxxIn"),
    .rxPtrProbeBuild("rxPtrProbeCxxOut", "cxxOut")
  )
  .ptrs <- .rxode2ptrs()
  .nSlot <- nrow(.rxPtrHeaderSlots())

  test_that("the header reads every slot of the table rxode2 builds", {
    expect_equal(.nSlot, length(.ptrs))
    for (.pkg in .probes) {
      expect_equal(
        .Call("rxPtrProbe", .ptrs, PACKAGE = .pkg),
        list(count = length(.ptrs), set = rep(TRUE, .nSlot)),
        label = .pkg
      )
    }
  })

  test_that("a shorter table fills its slots and leaves the later ones NULL", {
    for (.pkg in .probes) {
      # slot 104 (setIndNewind) is the first slot past a 104-slot table
      expect_equal(
        .Call("rxPtrProbe", .ptrs[seq_len(104L)], PACKAGE = .pkg),
        list(count = 104L, set = c(rep(TRUE, 104L), rep(FALSE, .nSlot - 104L))),
        label = .pkg
      )
      expect_equal(
        .Call("rxPtrProbe", .ptrs[1L], PACKAGE = .pkg),
        list(count = 1L, set = c(TRUE, rep(FALSE, .nSlot - 1L))),
        label = .pkg
      )
      expect_equal(
        .Call("rxPtrProbe", list(), PACKAGE = .pkg),
        list(count = 0L, set = rep(FALSE, .nSlot)),
        label = .pkg
      )
    }
  })

  test_that("a longer table fills the slots the header knows and counts them all", {
    for (.pkg in .probes) {
      expect_equal(
        .Call("rxPtrProbe", c(.ptrs, .ptrs[1L]), PACKAGE = .pkg),
        list(count = length(.ptrs) + 1L, set = rep(TRUE, .nSlot)),
        label = .pkg
      )
    }
  })

  test_that("a table that is not a list is refused", {
    .msg <- "rxode2's function-pointer table must be a list (rxode2::.rxode2ptrs())"
    for (.pkg in .probes) {
      expect_identical(
        tryCatch(.Call("rxPtrProbe", NULL, PACKAGE = .pkg), error = conditionMessage),
        .msg
      )
      expect_identical(
        tryCatch(.Call("rxPtrProbe", 1:3, PACKAGE = .pkg), error = conditionMessage),
        .msg
      )
    }
  })

  test_that("a table already read is not checked again", {
    for (.pkg in .probes) {
      .Call("rxPtrProbe", .ptrs, PACKAGE = .pkg)
      expect_identical(.Call("rxPtrProbeAgain", NULL, PACKAGE = .pkg), length(.ptrs), label = .pkg)
      expect_identical(.Call("rxPtrProbeAgain", 1:3, PACKAGE = .pkg), length(.ptrs), label = .pkg)
    }
  })
})
