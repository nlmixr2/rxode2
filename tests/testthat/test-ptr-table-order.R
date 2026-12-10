# The function-pointer table (`.rxode2ptrs()`, read by position through
# inst/include/rxode2ptr.h by rxode2lincmt, nlmixr2est, babelmixr2 and any other
# package built against it) only grows: a slot keeps its index and its meaning.
# A package built against an older header reads the lower indices and ignores the
# rest, so a slot reused for another function is called with the old signature.

test_that("every slot of the pointer table keeps its index and name, and the table only appends", {
  # Index 0 first.  Append the name of a new slot at the end; never edit or move
  # a name.  Slots 0 to 98 are in rxode2 5.1.8, the last release.
  .slots <- c(
    "rxode2rxRmvnSEXP",
    "rxode2rxParProgress",
    "rxode2getRxSolve_",
    "rxode2indSolve",
    "rxode2getTime",
    "rxode2isRstudio",
    "rxode2iniSubjectE",
    "rxode2sortIds",
    "getSolvingOptionsInd",
    "rxode2getUpdateInis",
    "rxode2_rxode2_rxModelVars_",
    "rxode2_par_solve",
    "rxode2rxGetId",
    "rxode2getIndLambda",
    "rxode2getIndLambdaYj",
    "rxode2getIndLogitLow",
    "rxode2getIndLogitHi",
    "rxode2setIndParPtr",
    "rxode2getIndParPtr",
    "rxode2getIndNallTimes",
    "rxode2setIndIdx",
    "rxode2getIndIx",
    "rxode2getIndEvid",
    "rxode2getIndLhs",
    "rxode2getIndNdoses",
    "rxode2getIndNevid2",
    "rxode2setIndSolve",
    "rxode2getIndSolve",
    "rxode2getIndDv",
    "rxode2getIndYj",
    "rxode2getIndLimit",
    "rxode2getIndCens",
    "rxode2getIndIdx",
    "rxode2getOpNeq",
    "rxode2setOpNeq",
    "rxode2hasOpBadSolve",
    "rxode2getOpNlin",
    "rxode2getOpCores",
    "rxode2getOpNlhs",
    "rxode2getOpStiff",
    "rxode2resetOpBadSolve",
    "rxode2getRxNsub",
    "rxode2hasRxLimit",
    "rxode2hasRxCens",
    "rxode2getRxNall",
    "rxode2getRxNobs",
    "rxode2getRxNobs2",
    "rxode2getOpIndSolve",
    "rxode2getRxNpars",
    "rxode2getIndMixest",
    "rxode2setIndMixest",
    "rxode2mexpit",
    "rxode2getRxMixnum",
    "rxode2setRxMixnum",
    "rxode2getIndTolFactor",
    "rxode2setIndTolFactor",
    "rxode2getIndNeqOverride",
    "rxode2setIndNeqOverride",
    "rxode2rxSetSilentErr",
    "rxode2getOrdId",
    "rxode2solveMethodThreadSafe",
    "rxode2atolRtolFactor_",
    "rxode2rxInt",
    "rxode2rxReal",
    "rxode2getRxNsim",
    "rxode2setRxThreadId",
    "rxode2AdjointSweep",
    "rxode2AdjointTrajSweep",
    "rxode2rxSetSolveAtolRtol",
    "rxode2rxGetSolveAtolRtol",
    "rxode2getRxSeed1",
    "rxode2setSeedEng1",
    "rxode2seedEng",
    "rxode2rxNormEng",
    "rxode2setIndSolvePtr",
    "rxode2getIndSolveSave",
    "rxode2setIndSolveSave",
    "rxode2getIndSolveLast",
    "rxode2setIndSolveLast",
    "rxode2getIndSolveLast2",
    "rxode2setIndSolveLast2",
    "rxode2rxUnifEng",
    "rxode2getIndCmt",
    "rxode2setIndCmt",
    "rxode2EventSensShapeSize",
    "rxode2EventSensShapeSave",
    "rxode2EventSensShapeRestore",
    "rxode2EventSensLoadFull",
    "rxode2EventSensGetDims",
    "rxode2EventSensSetDims",
    "rxode2EventSensSetActive",
    "rxode2EventSensDeactivate",
    "rxode2rxRegisterParLoader",
    "rxode2rxRemoveParLoader",
    "rxode2rxRegisterDydtForce",
    "rxode2rxRemoveDydtForce",
    "rxode2rxRegisterParLoaderNamed",
    "rxPriorLogDensityEval",
    "rxPriorOmegaToCholOmegaInvGrad",
    "rxode2getRxThreadId",
    "rxode2rxRmvtSEXP",
    "rxode2rxRmvtSetup",
    "rxode2rxRmvtDraw",
    "rxode2rxRmvtFree",
    "rxode2setIndNewind",
    "rxode2rxDfWalkInit",
    "rxode2rxDfWalkStep",
    "rxode2rxDfWalkDull",
    "rxode2rxDfKeepSetup",
    "rxode2rxDfKeepFirst",
    "rxode2rxDfKeepRow",
    "rxode2rxDfKeepCols",
    "rxode2getDfLevels",
    "rxode2rxDfSolveRefused",
    "rxode2rxSubjConstEnable",
    "rxode2rxSetIndCache",
    "rxode2rxSubjConstClear",
    "rxode2IndSolveThread",
    "rxode2IndNAllTimes",
    "rxode2OpNumLinCarry",
    "rxode2IndLinCmtCarryRow",
    "rxode2IndLinCmtIni",
    "rxode2AdjLayout",
    "rxode2AdjLayoutSwap",
    "rxode2AdjTlsBegin",
    "rxode2AdjTlsEnd",
    "rxode2AdjVjpSetModel",
    "rxode2AdjVjpSet",
    "rxode2AdjSeedKSet",
    "rxode2AdjPairSet",
    "rxode2AdjVjpLeanSet",
    "rxode2AdjVjpPairXSet",
    "rxode2AdjVjpKernelSet",
    "rxode2AdjKeep",
    "rxode2AdjSeedSet",
    "rxode2AdjJacSet"
  )
  .live <- names(.rxode2ptrs())
  expect_false(anyDuplicated(.live) > 0L)
  expect_identical(.live, .slots)
  expect_true(all(vapply(.rxode2ptrs(), typeof, character(1)) == "externalptr"))
})

test_that("the installed header feeds each slot of the table to the variable it is named for", {
  .hdr <- system.file("include", "rxode2ptr.h", package = "rxode2")
  expect_true(nzchar(.hdr), info = "rxode2ptr.h was not found")
  .code <- paste(readLines(.hdr, warn = FALSE), collapse = "\n")
  .code <- gsub("(?s)/\\*.*?\\*/", "", .code, perl = TRUE)
  .lines <- sub("//.*$", "", strsplit(.code, "\n", fixed = TRUE)[[1L]])
  # `x = (x_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 103));`, behind a guard on the
  # table's length for the slots appended after the first release
  .reads <- regmatches(
    .lines,
    regexec(
      paste0(
        "([[:alnum:]_]+)[[:space:]]*=[[:space:]]*\\([[:alnum:]_]+\\)[[:space:]]*",
        "R_ExternalPtrAddrFn\\(VECTOR_ELT\\(p, ([0-9]+)\\)\\)"
      ),
      .lines
    )
  )
  .reads <- .reads[lengths(.reads) == 3L]
  .variable <- vapply(.reads, `[`, character(1), 2L)
  .slot <- as.integer(vapply(.reads, `[`, character(1), 3L))
  .name <- names(.rxode2ptrs())
  # every index of the table is read, once
  expect_false(anyDuplicated(.slot) > 0L)
  expect_identical(sort(.slot), seq_along(.name) - 1L)
  # A slot's name is its variable's, with or without the "rxode2" prefix, except
  # for these, which are listed by name: two slots carry a label that is not the
  # variable they feed, and the rest only spell it differently.
  .differs <- c(
    rxode2rxRmvnSEXP = "_rxode2_rxRmvnSEXP_",
    rxode2rxParProgress = "par_progress",
    rxode2indSolve = "ind_solve",
    getSolvingOptionsInd = "getSolvingOptions",
    rxode2getUpdateInis = "getSolvingOptionsInd",
    rxode2_par_solve = "par_solve",
    rxode2rxRmvtSEXP = "_rxode2_rxRmvtSEXP_"
  )
  expect_true(all(names(.differs) %in% .name))
  .expected <- .name[.slot + 1L]
  .ok <- ifelse(
    .expected %in% names(.differs),
    .variable == .differs[.expected],
    .variable == .expected | .variable == sub("^rxode2", "", .expected)
  )
  expect_identical(.expected[!.ok], character(0))
})
