rxTest({
  # iniRxodePtrs() as a package linking to rxode2 compiles it (see
  # .rxPtrProbeBuild() in helper-rxode2ptr.R), handed function-pointer tables
  # of different lengths.  A package built against a newer rxode2ptr.h and
  # loaded with an older rxode2 sees a shorter table than the header knows.
  .probeDir <- tempfile("rxPtrProbe")
  dir.create(.probeDir)
  .probeDll <- .rxPtrProbeBuild(.probeDir)
  .ptrs <- .rxode2ptrs()
  .nSlot <- nrow(.rxPtrHeaderSlots())

  test_that("the header reads every slot of the table rxode2 builds", {
    expect_equal(.nSlot, length(.ptrs))
    expect_equal(
      .Call("rxPtrProbe", .ptrs, PACKAGE = "rxPtrProbe"),
      list(count = length(.ptrs), set = rep(TRUE, .nSlot))
    )
  })

  test_that("a shorter table fills its slots and leaves the later ones NULL", {
    # slot 104 (setIndNewind) is the first slot past a 104-slot table
    expect_equal(
      .Call("rxPtrProbe", .ptrs[seq_len(104L)], PACKAGE = "rxPtrProbe"),
      list(count = 104L, set = c(rep(TRUE, 104L), rep(FALSE, .nSlot - 104L)))
    )
    expect_equal(
      .Call("rxPtrProbe", .ptrs[1L], PACKAGE = "rxPtrProbe"),
      list(count = 1L, set = c(TRUE, rep(FALSE, .nSlot - 1L)))
    )
    expect_equal(
      .Call("rxPtrProbe", list(), PACKAGE = "rxPtrProbe"),
      list(count = 0L, set = rep(FALSE, .nSlot))
    )
  })

  test_that("a longer table fills the slots the header knows and counts them all", {
    expect_equal(
      .Call("rxPtrProbe", c(.ptrs, .ptrs[1L]), PACKAGE = "rxPtrProbe"),
      list(count = length(.ptrs) + 1L, set = rep(TRUE, .nSlot))
    )
  })

  test_that("a table that is not a list is refused", {
    .msg <- "rxode2's function-pointer table must be a list (rxode2::.rxode2ptrs())"
    expect_identical(
      tryCatch(.Call("rxPtrProbe", NULL, PACKAGE = "rxPtrProbe"), error = conditionMessage),
      .msg
    )
    expect_identical(
      tryCatch(.Call("rxPtrProbe", 1:3, PACKAGE = "rxPtrProbe"), error = conditionMessage),
      .msg
    )
  })

  dyn.unload(.probeDll)
  unlink(.probeDir, recursive = TRUE)
})
