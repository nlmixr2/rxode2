# The slots iniRxodePtrs0() in rxode2ptr.h reads, as a data frame of the
# 0-based slot number and the function-pointer variable it fills, in header
# order.  Shared by the table-layout test (test-event-sensitivities-api.R) and
# the table-length test (test-rxode2ptr.R).
.rxPtrHeaderSlots <- function() {
  .h <- system.file("include", "rxode2ptr.h", package = "rxode2")
  .lines <- grep("rxode2PtrSlot\\(p, n, [0-9]+\\)", readLines(.h), value = TRUE)
  data.frame(
    slot = as.integer(sub(".*rxode2PtrSlot\\(p, n, ([0-9]+)\\).*", "\\1", .lines)),
    var = trimws(sub("^\\s*([A-Za-z0-9_]+)\\s*=.*", "\\1", .lines)),
    stringsAsFactors = FALSE
  )
}

# C source of a library built the way a package linking to rxode2 builds its
# own: rxode2ptr.h plus the iniRxode2ptr macro.  rxPtrProbe(p) clears every
# pointer (re-arming iniRxodePtrs()'s once-only initialisation), calls
# iniRxodePtrs(p) and returns list(count = rxode2PtrCount, set = <logical, one
# per slot from 0, whether that slot's pointer is non-NULL>).
.rxPtrProbeCode <- function(slots) {
  .ord <- slots[order(slots$slot), ]
  c(
    "#include <rxode2ptr.h>",
    "iniRxode2ptr",
    "SEXP rxPtrProbe(SEXP p) {",
    sprintf("  %s = NULL;", .ord$var),
    "  rxode2PtrCount = -1;",
    "  iniRxodePtrs(p);",
    sprintf("  SEXP set = PROTECT(Rf_allocVector(LGLSXP, %d));", nrow(.ord)),
    sprintf("  LOGICAL(set)[%d] = %s != NULL;", .ord$slot, .ord$var),
    "  SEXP ret = PROTECT(Rf_allocVector(VECSXP, 2));",
    "  SET_VECTOR_ELT(ret, 0, Rf_ScalarInteger(rxode2PtrCount));",
    "  SET_VECTOR_ELT(ret, 1, set);",
    "  SEXP nm = PROTECT(Rf_allocVector(STRSXP, 2));",
    "  SET_STRING_ELT(nm, 0, Rf_mkChar(\"count\"));",
    "  SET_STRING_ELT(nm, 1, Rf_mkChar(\"set\"));",
    "  Rf_setAttrib(ret, R_NamesSymbol, nm);",
    "  UNPROTECT(3);",
    "  return ret;",
    "}"
  )
}

# Compile .rxPtrProbeCode() in `dir` with R CMD SHLIB against rxode2's include
# directory and load it; returns the loaded DLL's path.
.rxPtrProbeBuild <- function(dir) {
  writeLines(.rxPtrProbeCode(.rxPtrHeaderSlots()), file.path(dir, "rxPtrProbe.c"))
  .inc <- system.file("include", package = "rxode2")
  .out <- withr::with_dir(
    dir,
    withr::with_envvar(
      c(PKG_CPPFLAGS = paste0("-I", shQuote(.inc)), PKG_LIBS = "", USE_CXX17 = ""),
      suppressWarnings(tools::Rcmd(c("SHLIB", "rxPtrProbe.c"), stdout = TRUE, stderr = TRUE))
    )
  )
  .dll <- file.path(dir, paste0("rxPtrProbe", .Platform$dynlib.ext))
  if (!is.null(attr(.out, "status")) || !file.exists(.dll)) {
    stop("building the rxode2ptr.h probe failed:\n", paste(.out, collapse = "\n"), call. = FALSE)
  }
  dyn.load(.dll)
  .dll
}
