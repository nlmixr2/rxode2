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

# Source of a library built the way a package linking to rxode2 builds its
# own: rxode2ptr.h plus the iniRxode2ptr macro, as C ("c") or as C++ with the
# macro inside ("cxxIn") or outside ("cxxOut") an extern "C" block.
# rxPtrProbe(p) clears every pointer (re-arming iniRxodePtrs()'s once-only
# initialisation), calls iniRxodePtrs(p) and returns list(count =
# rxode2PtrCount, set = <logical, one per slot from 0, whether that slot's
# pointer is non-NULL>).  rxPtrProbeAgain(p) calls iniRxodePtrs(p) without
# clearing anything and returns rxode2PtrCount.
.rxPtrProbeCode <- function(slots, lang = c("c", "cxxIn", "cxxOut")) {
  lang <- match.arg(lang)
  .ord <- slots[order(slots$slot), ]
  c(
    # a C++ package includes Rcpp (or RcppArmadillo) before rxode2ptr.h, whose
    # rxode2.h brings in R's headers
    if (lang != "c") "#include <Rcpp.h>",
    "#include <rxode2ptr.h>",
    switch(lang, c = "iniRxode2ptr", cxxIn = c("extern \"C\" {", "iniRxode2ptr", "}"), cxxOut = "iniRxode2ptr"),
    if (lang == "c") "SEXP rxPtrProbe(SEXP p) {" else "extern \"C\" SEXP rxPtrProbe(SEXP p) {",
    sprintf("  %s = NULL;", .ord$var),
    "  rxode2PtrCount = -1;",
    "  iniRxodePtrs(p);",
    # sized by the largest slot, so a slot the header regex missed cannot write past the end
    sprintf("  SEXP set = PROTECT(Rf_allocVector(LGLSXP, %d));", max(.ord$slot) + 1L),
    sprintf("  for (int i = 0; i < %d; ++i) LOGICAL(set)[i] = NA_LOGICAL;", max(.ord$slot) + 1L),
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
    "}",
    # iniRxodePtrs(p) on the pointers as they stand, as a second load does
    if (lang == "c") "SEXP rxPtrProbeAgain(SEXP p) {" else "extern \"C\" SEXP rxPtrProbeAgain(SEXP p) {",
    "  iniRxodePtrs(p);",
    "  return Rf_ScalarInteger(rxode2PtrCount);",
    "}"
  )
}

# Compile .rxPtrProbeCode(lang = lang) as library `name` in a temporary
# directory with R CMD SHLIB, against rxode2's include directory (and Rcpp's,
# which rxode2.h includes in C++), and load it.  The library is unloaded and
# the directory removed when `envir` ends; a build that fails is an error.
# Returns the library's name, the PACKAGE of its .Call().
.rxPtrProbeBuild <- function(name, lang = "c", envir = parent.frame()) {
  .dir <- withr::local_tempdir(.local_envir = envir)
  .src <- paste0(name, if (lang == "c") ".c" else ".cpp")
  writeLines(.rxPtrProbeCode(.rxPtrHeaderSlots(), lang), file.path(.dir, .src))
  .inc <- normalizePath(
    c(system.file("include", package = "rxode2"), system.file("include", package = "Rcpp")),
    winslash = "/"
  )
  .out <- withr::with_dir(
    .dir,
    .rxWithCleanCompileEnv(withr::with_envvar(
      c(PKG_CPPFLAGS = paste(paste0("-I\"", .inc, "\""), collapse = " ")),
      suppressWarnings(tools::Rcmd(
        c("SHLIB", "-o", paste0(name, .Platform$dynlib.ext), .src),
        stdout = TRUE,
        stderr = TRUE
      ))
    ))
  )
  .dll <- file.path(.dir, paste0(name, .Platform$dynlib.ext))
  if (!is.null(attr(.out, "status")) || !file.exists(.dll)) {
    stop("building the rxode2ptr.h probe ", name, " failed:\n", paste(.out, collapse = "\n"), call. = FALSE)
  }
  dyn.load(.dll)
  withr::defer(dyn.unload(.dll), envir = envir)
  name
}
