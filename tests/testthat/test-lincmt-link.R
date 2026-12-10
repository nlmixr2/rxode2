rxTest({
  # rxode2 <-> rxode2lincmt wiring (src/rxode2lincmtLink.cpp).  Nothing is
  # checked at load, so the invariants live here.

  test_that("every lincmt table slot is bound after load", {
    .linked <- .Call(`_rxode2_rxode2lincmtLinked`)
    expect_length(.linked, 9L)
    expect_true(all(.linked))
  })

  test_that("rxode2lincmt holds exactly the offsets rxode2 builds", {
    .host <- .Call(`_rxode2_rxode2lincmtHost`)
    .info <- rxode2lincmt::.rxode2lincmtHostInfo()
    expect_identical(.info$offsets, .host[[1]])
    expect_true(all(.info$fns))
    expect_length(.host, 1L + length(.info$fns))
  })

  test_that("offsets are consistent with the struct size", {
    .off <- .Call(`_rxode2_rxode2lincmtHost`)[[1]]
    .names <- rxode2lincmt::.rxode2lincmtHostFieldNames()
    expect_length(.off, 3L + length(.names))
    .indSize <- .off[1]
    .ind <- .off[-(1:3)][startsWith(.names, "ind_")]
    expect_true(all(.ind >= 0L & .ind < .indSize))
    expect_identical(.off[2:3], c(8L, 4L))
  })

  test_that("the linCmt() carry accessors are pointer-table slots 118-120", {
    .p <- .rxode2ptrs()
    expect_identical(
      names(.p)[119:121],
      c("rxode2IndNAllTimes", "rxode2OpNumLinCarry", "rxode2IndLinCmtCarryRow")
    )
    expect_true(all(vapply(.p[119:121], typeof, "") == "externalptr"))
  })

  test_that("the rxode2lincmt re-link hook is installed once and relinks", {
    .event <- packageEvent("rxode2lincmt", "onLoad")
    .rxode2lincmtRelinkHook()
    .rxode2lincmtRelinkHook()
    .tagged <- Filter(function(h) isTRUE(attr(h, "rxode2Relink")), getHook(.event))
    expect_length(.tagged, 1L)
    .tagged[[1]]()
    expect_true(all(.Call(`_rxode2_rxode2lincmtLinked`)))
  })

  test_that("re-linking is idempotent", {
    .linkAll()
    expect_true(all(.Call(`_rxode2_rxode2lincmtLinked`)))
    expect_identical(rxode2lincmt::.rxode2lincmtHostInfo()$offsets, .Call(`_rxode2_rxode2lincmtHost`)[[1]])
  })

  # The capability level of the linked rxode2lincmt.  An rxode2lincmt below the
  # level this rxode2 needs (RXLC_CAPABILITY_NEEDED) returns wrong linCmt()
  # values without an error, so a linCmt() solve stops on it; a load never
  # checks.

  .capInfo <- function() .Call(`_rxode2_rxode2lincmtCapabilityInfo`)

  # Makes the linked build look like one that predates the capability number,
  # through the same lookup `.iniRxode2lincmtCapability()` does at a real link,
  # and restores it when `env` exits
  .withStaleLincmt <- function(env = parent.frame()) {
    .exports <- getNamespaceInfo("rxode2lincmt", "exports")
    expect_false(environmentIsLocked(.exports), info = "rxode2lincmt's exports environment is locked")
    .nm <- ".rxode2lincmtCapability"
    .saved <- .exports[[.nm]]
    rm(list = .nm, envir = .exports)
    withr::defer(
      {
        assign(.nm, .saved, envir = .exports)
        .iniRxode2lincmtCapability()
      },
      envir = env
    )
    .iniRxode2lincmtCapability()
  }

  .capMod <- rxode2({
    cl <- tcl
    v <- tv
    cp <- linCmt()
  })
  .capOde <- rxode2({
    cl <- tcl
    v <- tv
    d/dt(central) <- -cl / v * central
    cp <- central / v
  })
  .capPars <- c(tcl = 4, tv = 20)
  .capEv <- et(amt = 100) |> et(seq(1, 12, by = 1))

  test_that("the linked rxode2lincmt offers the level this rxode2 needs", {
    .info <- .capInfo()
    expect_identical(.info$linked, rxode2lincmt::.rxode2lincmtCapability())
    expect_identical(.info$linkedVersion, as.character(utils::packageVersion("rxode2lincmt")))
    expect_gte(.info$linked, .info$needed)
    expect_true(is.na(.info$error))
  })

  test_that("the version in the message is the DESCRIPTION bound on rxode2lincmt", {
    # the source DESCRIPTION under load_all(), the installed one otherwise
    .path <- system.file("DESCRIPTION", package = "rxode2")
    expect_true(nzchar(.path), info = "rxode2's DESCRIPTION was not found")
    .desc <- read.dcf(.path, fields = c("Imports", "LinkingTo"))
    for (.f in c("Imports", "LinkingTo")) {
      .field <- gsub("[[:space:]]+", " ", unname(.desc[1L, .f]))
      expect_match(.field, "rxode2lincmt \\(>= [0-9.]+\\)", info = paste(.f, "has no bound on rxode2lincmt"))
      .bound <- sub("^.*rxode2lincmt \\(>= ([0-9.]+)\\).*$", "\\1", .field)
      expect_identical(.bound, .capInfo()$neededVersion, info = .f)
    }
  })

  test_that("a linCmt() solve stops on an rxode2lincmt without the capability, naming both versions", {
    .ref <- rxSolve(.capMod, .capPars, .capEv)
    .odeRef <- rxSolve(.capOde, .capPars, .capEv)
    local({
      .withStaleLincmt()
      .info <- .capInfo()
      expect_identical(.info$linked, 0L)
      expect_match(.info$error, .info$linkedVersion, fixed = TRUE)
      expect_match(.info$error, paste0("needs rxode2lincmt >= ", .info$neededVersion), fixed = TRUE)
      expect_match(.info$error, "level 0 (reading it failed: ", fixed = TRUE)
      expect_match(.info$error, ".rxode2lincmtCapability", fixed = TRUE)
      expect_match(.info$error, "and 1 is needed", fixed = TRUE)
      expect_error(rxSolve(.capMod, .capPars, .capEv), "is linked, but this rxode2 needs rxode2lincmt >=", fixed = TRUE)
      # a model without linCmt() does not use the kernels
      expect_equal(rxSolve(.capOde, .capPars, .capEv), .odeRef)
    })
    expect_true(is.na(.capInfo()$error))
    expect_equal(rxSolve(.capMod, .capPars, .capEv), .ref)
  })

  test_that("linking a build without the capability fails nothing", {
    local({
      .withStaleLincmt()
      expect_no_error(.linkAll())
      expect_identical(.capInfo()$linked, 0L)
    })
    expect_no_error(.linkAll())
    expect_true(is.na(.capInfo()$error))
  })

  test_that("replaying a saved linCmt() solve stops on a stale rxode2lincmt", {
    withr::with_tempdir({
      .file <- tempfile(fileext = ".rxbin")
      .ref <- rxSolve(.capMod, .capPars, .capEv)
      rxSolve(.capMod, .capPars, .capEv, serializeFile = .file)
      .bundle <- .rxReadStateBundle(.file)
      .replay <- function() {
        .rxRestoreStateBundle(.bundle)
        rxSolveFromRaw_(.capMod, .bundle$cState, .bundle$solveState, rxControl(), NULL, NULL, .capPars, NULL, NULL)
      }
      local({
        .withStaleLincmt()
        expect_error(.replay(), "needs rxode2lincmt >=", fixed = TRUE)
      })
      expect_equal(as.data.frame(.replay()), as.data.frame(.ref))
    })
  })

  test_that("anything but a positive integer level counts as level 0", {
    withr::defer(.iniRxode2lincmtCapability())
    for (.bad in list(NULL, NA_integer_, 0L, -1L, 2, "2", c(2L, 3L), integer())) {
      .Call(`_rxode2_iniRxode2lincmtCapability`, .bad, NA_character_, NA_character_)
      .info <- .capInfo()
      expect_identical(.info$linked, 0L, info = deparse(.bad))
      expect_identical(.info$linkedVersion, "unknown", info = deparse(.bad))
      expect_match(.info$error, "rxode2lincmt unknown is linked", fixed = TRUE, info = deparse(.bad))
      expect_identical(.info$note, "", info = deparse(.bad))
      expect_false(grepl("reading it failed", .info$error, fixed = TRUE), info = deparse(.bad))
    }
    .Call(`_rxode2_iniRxode2lincmtCapability`, 0L, "0.1.1", "")
    expect_match(.capInfo()$error, "rxode2lincmt 0.1.1 is linked", fixed = TRUE)
    # the needed level and anything above it
    for (.ok in c(.capInfo()$needed, .capInfo()$needed + 1L, 99L)) {
      .Call(`_rxode2_iniRxode2lincmtCapability`, .ok, "9.9.9", "")
      expect_true(is.na(.capInfo()$error), info = .ok)
    }
  })

  test_that("an error from the live call counts as level 0 and fails nothing", {
    withr::defer(.iniRxode2lincmtCapability())
    local_mocked_bindings(.rxode2lincmtCapability = function() stop("not available"), .package = "rxode2lincmt")
    expect_identical(.rxode2lincmtCapabilityLive(), list(level = 0L, note = "not available"))
    expect_no_error(.linkAll())
    expect_identical(.capInfo()$linked, 0L)
    expect_identical(.capInfo()$note, "not available")
    expect_match(.capInfo()$error, "needs rxode2lincmt >=", fixed = TRUE)
    expect_match(.capInfo()$error, "level 0 (reading it failed: not available) and 1 is needed", fixed = TRUE)
    expect_error(rxSolve(.capMod, .capPars, .capEv), "reading it failed: not available", fixed = TRUE)
  })
})
