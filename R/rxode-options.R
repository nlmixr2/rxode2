.ggplot2Fix <- function() {
  .ggplot2 <- loadNamespace("ggplot2")
  if (any(ls(.ggplot2) == "guide_none")) {
    assignInMyNamespace("guide_none", .ggplot2$guide_none)
  }
  if (compareVersion(as.character(packageVersion("ggplot2")), "3.3.6.9000") < 0) {
    assignInMyNamespace(
      "GeomAmt",
      ggplot2::ggproto(
        "GeomAmt",
        ggplot2::GeomSegment,
        required_aes = c("x", "y", "xend", "yend"),
        default_aes = ggplot2::aes(colour = "black", linetype = "dotted", size = 0.5, alpha = 1, fill = "black")
      )
    )
  } else {
    assignInMyNamespace(
      "GeomAmt",
      ggplot2::ggproto(
        "GeomAmt",
        ggplot2::GeomSegment,
        required_aes = c("x", "y", "xend", "yend"),
        default_aes = ggplot2::aes(colour = "black", linetype = "dotted", linewidth = 0.5, alpha = 1, fill = "black")
      )
    )
  }
}
.hasUnits <- FALSE
#' Get the rxode2 function pointers
#'
#' This function is used to get the function pointers for rxode2.  This is
#' used to allow rxode2 to have binary linkage to nlmixr2est.
#'
#' @return a list of function pointers
#' @family Developer API
#' @export
#' @author Matthew L. Fidler
#' @examples
#'
#' .rxode2ptrs()
.rxode2ptrs <- function() {
  .Call(`_rxode2_rxode2Ptr`, PACKAGE = "rxode2")
}

#' Compiler-environment hygiene for model builds
#'
#' Some packages permanently leak build environment variables into the
#' session -- notably `rstan::stan_model()` sets `PKG_CPPFLAGS` (with a
#' forced C++ `-include`), `PKG_LIBS` and `USE_CXX17` and never restores
#' them -- and `R CMD SHLIB` then applies them to rxode2's C model
#' compiles, which die with "compilation terminated".  At load time
#' rxode2 snapshots these variables; every model build swaps the
#' snapshot in for the duration of the compile and restores the session
#' values afterward, so rxode2 always compiles no matter what another
#' package did to the build environment.
#'
#' (If rxode2 is loaded AFTER the leak has already happened the snapshot
#' captures the leaked values; loading rxode2 before compiling Stan
#' models -- the usual order -- captures the clean state.)
#' @noRd
.rxCompileEnvVars <- c("PKG_CPPFLAGS", "PKG_CXXFLAGS", "PKG_CFLAGS", "PKG_LIBS", "PKG_FFLAGS", "USE_CXX17", "USE_CXX14")
.rxCompileEnvClean <- new.env(parent = emptyenv())

#' Evaluate `expr` with the load-time (clean) compiler environment
#' @noRd
.rxWithCleanCompileEnv <- function(expr) {
  .clean <- get0("snapshot", envir = .rxCompileEnvClean)
  if (is.null(.clean)) {
    return(force(expr))
  }
  .cur <- Sys.getenv(.rxCompileEnvVars, unset = NA_character_)
  .set <- function(vals) {
    for (.v in .rxCompileEnvVars) {
      if (is.na(vals[[.v]])) {
        Sys.unsetenv(.v)
      } else {
        do.call(Sys.setenv, stats::setNames(list(vals[[.v]]), .v))
      }
    }
  }
  .set(.clean)
  on.exit(.set(.cur), add = TRUE)
  force(expr)
}

## nocov start
.onLoad <- function(libname, pkgname) {
  # snapshot the build environment BEFORE anything can leak into it (see
  # .rxWithCleanCompileEnv)
  assign("snapshot", Sys.getenv(.rxCompileEnvVars, unset = NA_character_), envir = .rxCompileEnvClean)
  ## a worker started inside an event scope starts silent (see rxEvent.R)
  .rxEventInitDepth()
  .ver <- .rxVersion
  .ver["version"] <- as.character(utils::packageVersion("rxode2"))
  assignInMyNamespace(".rxVersion", .ver)
  ## data.table is an Imports and is used unconditionally, so keep it eager
  requireNamespace("data.table", quietly = TRUE)
  ## `.s3register()` registers immediately when the other namespace is
  ## already loaded and otherwise installs an onLoad hook, so the suggested
  ## packages must not be loaded here -- doing so made `library(rxode2)`
  ## pay for pillar/arrow/units/dplyr on every session.
  .s3register("pillar::type_sum", "rxEvid")
  .s3register("pillar::type_sum", "rxRateDur")
  .s3register("pillar::pillar_shaft", "rxEvid")
  .s3register("pillar::pillar_shaft", "rxRateDur")
  .s3register("tibble::as_tibble", "rxEt")
  .s3register("tibble::as_tibble", "rxSolveOom")
  .s3register("data.table::as.data.table", "rxEt")
  .s3register("data.table::as.data.table", "rxSolveOom")
  .s3register("arrow::as_arrow_table", "rxSolveOom")
  .s3register("dplyr::dplyr_reconstruct", "rxEt")
  .s3register("dplyr::dplyr_reconstruct", "rxEtPreview")
  .s3register("dplyr::filter", "rxEt")
  .s3register("dplyr::select", "rxEt")
  .s3register("dplyr::rename", "rxEt")
  .s3register("dplyr::mutate", "rxEt")
  .s3register("dplyr::rename", "rxUi")
  .s3register("dplyr::rename", "function")
  .s3register("nlme::fixef", "rxUi")
  .s3register("nlme::fixef", "function")
  .s3register("units::set_units", "rxEt")
  .s3register("units::set_units", "rxRateDur")
  .s3register("units::drop_units", "rxEt")
  .s3register("units::units<-", "rxEvid")
  .s3register("units::drop_units", "rxSolve")
  .s3register("digest::sha1", "rxUi")
  assignInMyNamespace(".hasUnits", nzchar(system.file(package = "units")))
  .s3register("lotri::as.lotri", "call")
  backports::import(pkgname)
  ## Setup rxode2.prefer.tbl
  .Call(`_rxode2_setRstudio`, Sys.getenv("RSTUDIO") == "1")
  rxSyncOptions("permissive")
  rxTempDir()
  if (!interactive()) {
    setProgSupported(0)
  }
  .ggplot2Fix()
  .linkAll()
  # re-link whenever rxode2lincmt's namespace is loaded again (reinstall,
  # load_all), so rxode2 never keeps addresses into an old DLL
  .rxode2lincmtRelinkHook()
  forderForceBase(FALSE)
} ## nocov end

.iniLotriPtrs <- function() {
  .Call(`_iniLotriPtr`, lotri::.lotriPointers())
}

.iniPreciseSumsPtr <- function() {
  .Call(`_iniPreciseSumsPtr`, PreciseSums::.preciseSumsPtr())
}

.iniDparserPtr <- function() {
  .Call(`_rxode2_iniDparserPtr`, dparser::.dparsePtr())
  # dparser 1.3.2 made dparse() safe to call from several threads at once (#1427)
  .Call(`_rxode2_rxDparserParallel`, utils::packageVersion("dparser") >= "1.3.1-14")
  invisible()
}

# Host table (struct offsets + host functions) first, then the linCmt
# entry points; neither side validates anything (see CLAUDE.md)
.iniRxode2lincmt <- function() {
  rxode2lincmt::.rxode2lincmtIniHost(.Call(`_rxode2_rxode2lincmtHost`))
  .Call(`_rxode2_iniRxode2lincmtPtrs`, rxode2lincmt::.rxode2lincmtPtr())
  .iniRxode2lincmtCapability()
}

# The capability level the linked rxode2lincmt offers, and the error text when
# reading it failed.  A build before the number existed has no such function,
# which counts as 0, and so does any other error reading it: a load never fails
# here, the solve of a linCmt() model does, with the text in its message.
.rxode2lincmtCapabilityLive <- function() {
  tryCatch(
    list(level = rxode2lincmt::.rxode2lincmtCapability(), note = ""),
    error = function(e) list(level = 0L, note = conditionMessage(e))
  )
}

# Records what is linked; the solve of a linCmt() model checks it against what
# this rxode2 needs (rxLcCapabilityError in src/rxode2lincmtLink.cpp).
.iniRxode2lincmtCapability <- function() {
  .live <- .rxode2lincmtCapabilityLive()
  invisible(.Call(
    `_rxode2_iniRxode2lincmtCapability`,
    .live$level,
    getNamespaceVersion("rxode2lincmt")[[1L]],
    .live$note
  ))
}

# Installs the rxode2lincmt onLoad re-link hook exactly once: a previous
# rxode2 load's hook is replaced rather than piled up, and the hook looks up
# .linkAll() in the live rxode2 namespace so it never calls an unloaded one.
.rxode2lincmtRelinkHook <- function() {
  .event <- packageEvent("rxode2lincmt", "onLoad")
  .keep <- Filter(function(h) !isTRUE(attr(h, "rxode2Relink")), getHook(.event))
  .relink <- function(...) {
    if (isNamespaceLoaded("rxode2")) {
      get(".linkAll", envir = asNamespace("rxode2"))()
    }
  }
  attr(.relink, "rxode2Relink") <- TRUE
  setHook(.event, c(.keep, list(.relink)), action = "replace")
}

.linkAll <- function() {
  .iniLotriPtrs()
  .iniPreciseSumsPtr()
  .iniDparserPtr()
  .iniRxode2lincmt()
}


.onAttach <- function(libname, pkgname) {
  .ver <- .rxVersion
  .ver["version"] <- as.character(utils::packageVersion("rxode2"))
  assignInMyNamespace(".rxVersion", .ver)
  .Call(`_rxode2_setRstudio`, Sys.getenv("RSTUDIO") == "1")
  rxSyncOptions("permissive")
  if (!interactive()) {
    setProgSupported(0)
  }
  .linkAll()

  rxTempDir()
  .ggplot2Fix()
  v <- utils::packageVersion("rxode2")
  packageStartupMessage(
    "rxode2 ",
    v,
    " using ",
    getRxThreads(verbose = FALSE),
    " threads (see ?getRxThreads)",
    ifelse(.cacheIsTemp, "\n  no cache: create with `rxCreateCache()`", "")
  )
  if (!.Call(`_rxHasOpenMp`)) {
    packageStartupMessage(
      "========================================\n",
      "rxode2 has not detected OpenMP support and will run in single-threaded mode\n",
      if (Sys.info()["sysname"] == "Darwin") {
        "This is a Mac. Please read https://mac.r-project.org/openmp/"
      } else {
        paste0("The system is ", Sys.info()["sysname"], "; To get best performance enable OpenMP")
      },
      "\n========================================\n"
    )
  }
  forderForceBase(FALSE)
}

.onUnload <- function(libpath) {
  ## nocov start
  rxUnloadAll()
  .udfEnvRelease()
  gc() # Force garbage collection finalization
  library.dynam.unload("rxode2", libpath)
  ## nocov end
}

.mkCache <- function(.tmp) {
  if (!file.exists(.tmp)) {
    dir.create(.tmp, recursive = TRUE, showWarnings = FALSE)
    writeLines("rxode2", file.path(.tmp, paste0(rxode2.md5, ".md5")))
  } else if (!file.exists(file.path(.tmp, paste0(rxode2.md5, ".md5")))) {
    if (!.cacheIsTemp) {
      packageStartupMessage("detected new version of rxode2, cleaning cache")
    }
    unlink(.tmp, recursive = TRUE, force = TRUE)
    dir.create(.tmp, recursive = TRUE, showWarnings = FALSE)
    writeLines("rxode2", file.path(.tmp, paste0(rxode2.md5, ".md5")))
  }
}

# TRUE when `.dir` may become the cache: absent, empty, or an rxode2 cache
.canBeCache <- function(.dir) {
  !dir.exists(.dir) ||
    length(list.files(.dir, all.files = TRUE, no.. = TRUE)) == 0L ||
    length(list.files(.dir, "\\.md5$")) > 0L
}

.cacheIsTemp <- TRUE
.rxTempDir0 <- NULL
.cacheDefault <- NULL
#' Get the rxode2 temporary directory
#'
#' Compiled models are kept in this directory and are found again, by the
#' md5 of the model, by any later R session that uses the same directory.  It
#' is `Sys.getenv("rxTempDir")` when set, else `options(rxode2.cache.directory=)`
#' (also when set after rxode2 was loaded), else the user cache directory made by
#' [rxCreateCache()], else a per-session temporary directory.
#'
#' @return rxode2 temporary directory.
#' @export
#' @family Utilities
#' @examples
#' rxTempDir()
rxTempDir <- function() {
  if (is.null(getFromNamespace(".rxTempDir0", "rxode2"))) {
    .tmp <- Sys.getenv("rxTempDir")
    .rxUserDir <- R_user_dir("rxode2", "cache")
    assignInMyNamespace(".cacheIsTemp", FALSE)
    if (!file.exists(.rxUserDir)) {
      .rxUserDir <- file.path(tempdir(), "rxode2")
      assignInMyNamespace(".cacheIsTemp", TRUE)
    }
    if (.tmp == "") {
      if (is.null(.cacheDefault)) {
        assignInMyNamespace(".cacheDefault", .rxUserDir)
      }
      if (getOption("rxode2.cache.directory", .cacheDefault) != ".") {
        .tmp <- getOption("rxode2.cache.directory", .cacheDefault)
      } else {
        .tmp <- .rxUserDir
      }
    }
    .mkCache(.tmp)
    .tmp <- .normalizePath(.tmp)
    Sys.setenv(rxTempDir = .tmp)
    utils::assignInMyNamespace(".rxTempDir0", .tmp)
    options(rxode2.cache.directory = .tmp)
    return(.tmp)
  } else {
    .tmp <- getFromNamespace(".rxTempDir0", "rxode2")
    .opt <- getOption("rxode2.cache.directory", .tmp)
    if (is.character(.opt) && length(.opt) == 1L && !is.na(.opt) && !(.opt %in% c("", ".")) && !identical(.opt, .tmp)) {
      # options(rxode2.cache.directory=) set after rxode2 was loaded moves the cache
      if (.canBeCache(.opt)) {
        assignInMyNamespace(".cacheIsTemp", FALSE)
        .mkCache(.opt)
        .tmp <- .normalizePath(.opt)
        Sys.setenv(rxTempDir = .tmp)
        utils::assignInMyNamespace(".rxTempDir0", .tmp)
      } else {
        warning(
          "'rxode2.cache.directory' (",
          .opt,
          ") is a non-empty directory that is not an rxode2 cache; keeping the cache in ",
          .tmp,
          call. = FALSE
        )
      }
    }
    .mkCache(.tmp)
    options(rxode2.cache.directory = .tmp)
    return(.tmp)
  }
}
#' This will create the cache directory for rxode2 to save between sessions
#'
#' When run, if the `R_user_dir` for rxode2's cache isn't present,
#' create the cache
#'
#' @return nothing
#'
#' @author Matthew Fidler
#'
#' @export
#' @family Model definition
#' @examples
#' # writes to the user cache directory, so only run interactively
#' if (interactive()) {
#'   rxCreateCache()
#' }
rxCreateCache <- function() {
  .tmp <- R_user_dir("rxode2", "cache")
  assignInMyNamespace(".cacheDefault", R_user_dir("rxode2", "cache"))
  .mkCache(.tmp)
  .tmp <- .normalizePath(.tmp)
  Sys.setenv(rxTempDir = .tmp)
  utils::assignInMyNamespace(".rxTempDir0", .tmp)
  options(rxode2.cache.directory = .tmp)
  invisible()
}

#' Clear memoise cache for rxode2
#'
#' @author Matthew L. Fidler
#' @return nothing; called for side effects
#' @keywords internal
#' @export
## Cache of memoised function names; computed once on first rxForget() call.
.rxMemoisedFns <- NULL

#' Clear memoise caches for rxode2
#'
#' @return nothing; called for side effects
#' @keywords internal
#' @export
rxForget <- function() {
  if (is.null(.rxMemoisedFns)) {
    .ns <- getNamespace("rxode2")
    .fns <- Filter(
      function(fn) {
        .v <- get(fn, envir = .ns, inherits = FALSE)
        is.function(.v) && memoise::is.memoised(.v)
      },
      ls(envir = .ns)
    )
    assignInMyNamespace(".rxMemoisedFns", .fns)
  }
  for (.fn in .rxMemoisedFns) {
    memoise::forget(getFromNamespace(.fn, "rxode2"))
  }
}

.isTestthat <- function() {
  return(regexpr("/tests/testthat/", getwd(), fixed = TRUE) != -1) # nolint
}
#' Respect suppress messages
#'
#' This turns on the silent REprintf in C when `suppressMessages()` is
#' turned on. This makes the `REprintf` act like `messages` in R,
#' they can be suppressed with `suppressMessages()`
#'
#' @return Nothing
#' @author Matthew Fidler
#' @export
#' @examples
#'
#' # rxSupressMsg() is called with rxode2()
#'
#' # Note the errors are output to the console
#'
#' try(rxode2("d/dt(matt)=/3"), silent = TRUE)
#'
#' # When using suppressMessages, the output is suppressed
#'
#' suppressMessages(try(rxode2("d/dt(matt)=/3"), silent = TRUE))
#'
#' # In rxode2, we use REprintf so that interrupted threads do not crash R
#' # if there is a user interrupt. This isn't captured by R's messages, but
#' # This interface allows the `suppressMessages()` to suppress the C printing
#' # as well
#'
#' # If you  want to suppress messages from rxode2 in other packages, you can use
#' # this function
#' @family Utilities
rxSuppressMsg <- function() {
  if (requireNamespace("knitr", quietly = TRUE)) {
    if (!is.null(knitr::opts_knit$get("rmarkdown.pandoc.to"))) {
      return(invisible(NULL))
    } else {
      rxSetSilentErr(as.integer(length(capture.output(message(" "), type = "message")) == 0L))
    }
  } else {
    rxSetSilentErr(as.integer(length(capture.output(message(" "), type = "message")) == 0L))
  }
  invisible(NULL)
}

#' Sync options with rxode2 variables
#'
#'
#' @param setDefaults This will setup rxode2's default solving options with the following options:
#'
#' - `"none"` leave the options alone
#' - `"permissive"` This is a permissive option set similar to R language specifications.
#' - `"strict"` This is a strict option set similar to the original
#'    rxode2(). It requires semicolons at the end of lines and equals for
#'    assignment
#'
#' @author Matthew L. Fidler
#' @return nothing; called for side effects
#' @family Developer API
#' @export
rxSyncOptions <- function(setDefaults = c("none", "permissive", "strict")) {
  setDefaults <- match.arg(setDefaults)
  if (setDefaults == "permissive") {
    options(rxode2.syntax.allow.ini = TRUE)
  } else if (setDefaults == "strict") {
    options(rxode2.syntax.allow.ini = FALSE)
  }
}
