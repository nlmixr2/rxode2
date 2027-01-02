#' Create a file-backed event table reference
#'
#' @param path path to the file containing the event table
#' @param format file format: "auto" (detect from extension), "parquet", "csv", "fst", or "rds"
#' @param id name of the subject ID column
#' @return An \code{rxEtFile} object
#' @export
#' @family Event tables
#' @examples
#' \donttest{
#' mod <- function() {
#'   ini({
#'     k <- 0.1
#'   })
#'   model({
#'     d/dt(A) <- -k * A
#'   })
#' }
#' f <- tempfile(fileext = ".rds")
#' saveRDS(as.data.frame(et(amt = 100) |> et(0:24) |> et(id = 1:4)), f)
#' etf <- rxEventTableFile(f)
#' s <- rxSolve(mod, etf, file = tempfile("rxChunk"), chunkSize = 2)
#' head(as.data.frame(s))
#' unlink(f)
#' }
rxEventTableFile <- function(path, format = c("auto", "parquet", "csv", "fst", "rds"), id = "id") {
  format <- match.arg(format)
  if (format == "auto") {
    .ext <- tolower(tools::file_ext(path))
    format <- switch(.ext, parquet = "parquet", csv = "csv", fst = "fst", rds = "rds", "rds")
  }
  structure(list(path = path, format = format, id_col = id), class = "rxEtFile")
}

.rxEtFileReadFull <- function(x) {
  switch(
    x$format,
    parquet = {
      if (!requireNamespace("arrow", quietly = TRUE)) {
        stop("package 'arrow' is required for parquet format")
      }
      as.data.frame(arrow::read_parquet(x$path))
    },
    csv = data.table::fread(x$path, data.table = FALSE),
    fst = {
      if (!requireNamespace("fst", quietly = TRUE)) {
        stop("package 'fst' is required for fst format")
      }
      fst::read_fst(x$path)
    },
    rds = readRDS(x$path)
  )
}

.rxEtFileReadCols <- function(x, cols) {
  switch(
    x$format,
    parquet = {
      if (!requireNamespace("arrow", quietly = TRUE)) {
        stop("package 'arrow' is required for parquet format")
      }
      as.data.frame(arrow::read_parquet(x$path, col_select = dplyr::all_of(cols)))
    },
    csv = data.table::fread(x$path, select = cols, data.table = FALSE),
    fst = {
      if (!requireNamespace("fst", quietly = TRUE)) {
        stop("package 'fst' is required for fst format")
      }
      fst::read_fst(x$path, columns = cols)
    },
    rds = {
      .d <- readRDS(x$path)
      .d[, intersect(cols, names(.d)), drop = FALSE]
    }
  )
}

.rxEtFileReadChunk <- function(x, ids) {
  .dat <- .rxEtFileReadFull(x)
  .dat[.dat[[x$id_col]] %in% ids, , drop = FALSE]
}

# First n rows without materializing the whole file (rds has no lazy read).
.rxEtFileReadHead <- function(x, n = 100L) {
  switch(
    x$format,
    parquet = {
      if (!requireNamespace("arrow", quietly = TRUE)) {
        stop("package 'arrow' is required for parquet format")
      }
      as.data.frame(utils::head(arrow::open_dataset(x$path), n))
    },
    csv = data.table::fread(x$path, nrows = n, data.table = FALSE),
    fst = {
      if (!requireNamespace("fst", quietly = TRUE)) {
        stop("package 'fst' is required for fst format")
      }
      .n <- min(as.integer(n), fst::metadata_fst(x$path)$nrOfRows)
      fst::read_fst(x$path, from = 1L, to = .n)
    },
    rds = utils::head(readRDS(x$path), n)
  )
}

rxMemSummary.rxEtFile <- function(x, ...) {
  .cols <- c(x$id_col, "evid")
  .dat <- .rxEtFileReadCols(x, .cols)
  .rxMemSummarizeDat(.dat)
}

# The per study omega/sigma draws are written by the C++ side into the shared
# `.rxModels` environment rather than returned, so a chunked solve has to read
# them in the parent -- the only process that ran the draw.  Missing is normal
# (no draw was made), so this returns NULL rather than erroring.
.rxOomDrawnList <- function(what) {
  .e <- .rxModels
  if (!is.environment(.e) || !exists(what, envir = .e, inherits = FALSE)) {
    return(NULL)
  }
  .l <- get(what, envir = .e, inherits = FALSE)
  if (is.null(.l) || length(.l) == 0L) {
    return(NULL)
  }
  .l
}

# What a solve's draws put in `.rxModels` for that solve to read: the
# residuals, the simulated thetas, the per-study theta, omega and sigma lists
# and the nested thetas and etas.  A finished solve moves each into its result
# (`rxSolve_()`, src/rxData.cpp); one that stops first leaves them behind.
.rxSolveDrawn <- c(".sigma", ".theta", ".thetaL", ".omegaL", ".sigmaL", ".nestEta", ".nestTheta")

# Drop what an earlier solve in this session left in `.rxModels`, so what the
# pre-draw reads back is what the pre-draw itself made.
.rxOomClearDrawn <- function(what) {
  .e <- .rxModels
  if (!is.environment(.e)) {
    return(invisible())
  }
  for (.w in what) {
    if (exists(.w, envir = .e, inherits = FALSE)) rm(list = .w, envir = .e)
  }
  invisible()
}

# Hand a chunk the residual draw the parent made for it.  `.sigma` is the
# per observation residual matrix `rxSimThetaOmega()` writes into `.rxModels`;
# `rxSolve()` reads it from there and consumes one row per output record, so
# assigning the chunk's slice before the solve is what stops the chunk drawing
# its own.  `rxSolve()` moves it into the solved object's environment when it
# is done, so each chunk needs its own assignment.
.rxOomSetDrawnSigma <- function(x) {
  .e <- .rxModels
  if (!is.environment(.e)) {
    return(invisible())
  }
  assign(".sigma", x, envir = .e)
  invisible()
}

# Put (or, for NULL, drop) one draw for the next `rxSolve()` in `.rxModels`.
.rxOomSetDrawn <- function(what, x) {
  if (is.null(x)) {
    return(.rxOomClearDrawn(what))
  }
  .e <- .rxModels
  if (is.environment(.e)) {
    assign(what, x, envir = .e)
  }
  invisible()
}

# The omega a chunk needs for in-model simeta()/simeta(n) redraws (#1866): the
# chunks get their etas through `params` with no `omega`, so it is handed over
# in `.rxModels$.oomOmega` (one covariance per study).  NULL when the model
# never calls simeta(), so other chunked solves draw exactly as before.
.rxOomSimetaOmega <- function(object, ctl, omegaL) {
  .obj <- if (inherits(object, c("rxode2", "rxDll"))) object else rxode2(object)
  if (!grepl("simeta(", rxNorm(.obj), fixed = TRUE)) {
    return(NULL)
  }
  .om <- ctl$omega
  if (!is.matrix(.om)) {
    return(NULL)
  }
  if (isTRUE(ctl$omegaIsChol)) {
    .om <- structure(.om %*% t(.om), dimnames = dimnames(.om))
  }
  .oms <- if (length(omegaL) > 0L) {
    lapply(omegaL, function(.o) .o[dimnames(.om)[[2]], dimnames(.om)[[2]], drop = FALSE])
  } else {
    list(.om)
  }
  list(
    omega = lapply(.oms, function(.o) {
      storage.mode(.o) <- "double"
      .o
    }),
    lower = as.double(if (is.null(ctl$omegaLower)) -Inf else ctl$omegaLower),
    upper = as.double(if (is.null(ctl$omegaUpper)) Inf else ctl$omegaUpper)
  )
}

# Records each subject contributes to the residual draw, in the order the solve
# lays the subjects out.  The residual draw is sized by the same count
# `rxSolve()` computes (`curObs` in `src/rxData.cpp`), which is taken from the
# TRANSLATED event table -- `addl` expands doses and the internal evid encoding
# is not the input one -- so this translates with the same translator rather
# than counting the input rows.  The predicate follows `addDosing`, exactly as
# the solve does: `NULL` counts observations only, `TRUE`/`NA` every record but
# `evid=8`/`9`, and `FALSE` (the default) every `isObs()` record but `evid=8`/`9`.
.rxOomObsPerSubject <- function(object, evDf, .ctl, .ids) {
  .obj <- if (inherits(object, c("rxode2", "rxDll"))) object else rxode2(object)
  .hasCmt <- tryCatch(as.logical(rxModelVars(.obj)$flags[["hasCmt"]]), error = function(e) FALSE)
  if (is.na(.hasCmt)) {
    .hasCmt <- FALSE
  }
  .tr <- etTrans(
    evDf,
    .obj,
    addCmt = .hasCmt,
    dropUnits = FALSE,
    allTimeVar = FALSE,
    keepDosingOnly = TRUE,
    combineDvid = NULL,
    keep = character(0),
    addlKeepsCov = isTRUE(.ctl$addlKeepsCov),
    addlDropSs = if (is.null(.ctl$addlDropSs)) TRUE else isTRUE(.ctl$addlDropSs),
    ssAtDoseTime = if (is.null(.ctl$ssAtDoseTime)) TRUE else isTRUE(.ctl$ssAtDoseTime)
  )
  .lvl <- attr(class(.tr), ".rxode2.lst")$idLvl
  .tr <- as.data.frame(.tr)
  .id <- as.integer(.tr[["ID"]])
  .evid <- as.integer(.tr[["EVID"]])
  .addDosing <- .ctl$addDosing
  .keep <- if (is.null(.addDosing)) {
    .evid == 0L
  } else if (is.na(.addDosing[1]) || isTRUE(.addDosing[1])) {
    # evid 8 (lagged-dose knot) and 9 are hidden records
    !(.evid %in% c(8L, 9L))
  } else {
    .evid == 0L | .evid == 2L | (.evid >= 10L & .evid <= 99L)
  }
  .n <- tabulate(.id[.keep], nbins = length(.lvl))
  .n <- .n[match(as.character(.ids), as.character(.lvl))]
  if (anyNA(.n)) NULL else .n
}

# Whether an existing manifest can be opened the way saveRDS() writes it
# (truncated), which an append-only (chattr +a) file refuses; its bytes are
# written back so the check leaves it unchanged (#2000).
.rxOomManifestTruncOk <- function(manifest) {
  .size <- file.size(manifest)
  .bytes <- if (is.na(.size)) {
    NULL
  } else {
    suppressWarnings(tryCatch(
      readBin(manifest, "raw", n = .size),
      error = function(e) NULL
    ))
  }
  # appending checks it is writable without truncating, but misses chattr +a
  .appendOk <- function() {
    suppressWarnings(tryCatch(
      {
        close(file(manifest, open = "ab"))
        TRUE
      },
      error = function(e) FALSE
    ))
  }
  if (is.null(.bytes) || length(.bytes) != .size) {
    return(.appendOk())
  }
  # kept until the bytes are back, so a failed write-back loses nothing
  .backup <- tempfile("manifest", tmpdir = dirname(manifest), fileext = ".bak")
  if (!isTRUE(suppressWarnings(file.copy(manifest, .backup)))) {
    # a partial copy (disk full) is removed, not left behind
    unlink(.backup, expand = FALSE)
    .backup <- tempfile("manifest", fileext = ".bak")
    if (!isTRUE(suppressWarnings(file.copy(manifest, .backup)))) {
      unlink(.backup, expand = FALSE)
      return(.appendOk())
    }
  }
  .con <- suppressWarnings(tryCatch(
    file(manifest, open = "wb"),
    error = function(e) NULL
  ))
  if (is.null(.con)) {
    unlink(.backup, expand = FALSE)
    return(FALSE)
  }
  .ok <- suppressWarnings(tryCatch(
    {
      writeBin(.bytes, .con)
      close(.con)
      TRUE
    },
    error = function(e) {
      try(close(.con), silent = TRUE)
      FALSE
    }
  ))
  if (.ok && identical(unname(file.size(manifest)), .size)) {
    unlink(.backup, expand = FALSE)
    return(TRUE)
  }
  stop(
    "the chunked solve's check of the manifest '",
    manifest,
    "' could not restore it; its previous contents are in '",
    .backup,
    "'",
    call. = FALSE
  )
}

# Create the directory the 'file=' manifest and chunks are written to, fail
# before solving any chunk if they cannot be written there, and return the
# absolute path the chunk file names start with.
.rxOomPrefixDir <- function(prefix) {
  # expanded, so unlink(expand = FALSE) below sees the file file.create() made
  .manifest <- path.expand(paste0(prefix, "_manifest.rds"))
  # from the manifest path, not the prefix: dirname() drops a trailing "/"
  .dir <- dirname(.manifest)
  # every directory this creates, removed again (deepest first) if the check fails
  .made <- character(0)
  .fail <- function(what) {
    for (.d in rev(.made)) {
      unlink(.d, recursive = TRUE, expand = FALSE)
    }
    stop(
      what,
      " for the chunked solve 'file=' prefix '",
      prefix,
      "'",
      call. = FALSE
    )
  }
  # one level at a time, recording each, so a ".." through a missing
  # directory cannot create one the cleanup misses
  .todo <- character(0)
  .d <- .dir
  while (!dir.exists(.d) && dirname(.d) != .d) {
    .todo <- c(.d, .todo)
    .d <- dirname(.d)
  }
  for (.d in .todo) {
    if (dir.exists(.d)) {
      next
    }
    if (!isTRUE(dir.create(.d, showWarnings = FALSE))) {
      break
    }
    .made <- c(.made, .d)
  }
  if (!dir.exists(.dir)) {
    .fail(paste0("cannot create the directory '", .dir, "'"))
  }
  if (dir.exists(.manifest)) {
    .fail(paste0("the manifest '", .manifest, "' is a directory"))
  }
  # open the manifest path itself: a sibling probe misses its name or a lock
  if (file.exists(.manifest)) {
    .ok <- .rxOomManifestTruncOk(.manifest)
  } else if (basename(.manifest) %in% list.files(.dir, all.files = TRUE, no.. = TRUE)) {
    # listed but not there: a symlink with no target (dangling, chained or
    # looped), which cannot be probed without creating or removing files
    .fail(paste0("the manifest '", .manifest, "' is a symlink with no target"))
  } else {
    .ok <- suppressWarnings(file.create(.manifest, showWarnings = FALSE))
    if (isTRUE(.ok)) {
      unlink(.manifest, expand = FALSE)
    }
  }
  if (!isTRUE(.ok)) {
    .fail(paste0("cannot write the manifest '", .manifest, "'"))
  }
  # the chunks are new files beside the manifest
  .probe <- tempfile("rxChunkProbe", tmpdir = .dir)
  if (!isTRUE(suppressWarnings(file.create(.probe, showWarnings = FALSE)))) {
    .fail(paste0("cannot write the chunk files in '", .dir, "'"))
  }
  unlink(.probe, expand = FALSE)
  # absolute, so a mirai daemon writes to the same place
  file.path(
    normalizePath(.dir, mustWork = TRUE),
    sub("_manifest\\.rds$", "", basename(.manifest))
  )
}

# -- Main OOM solve loop -------------------------------------------------------

.rxSolveOom <- function(object, params, events, inits, .ctl, .envir = parent.frame()) {
  # a chunk is written from its values, which a pointer handle would solve for again
  if (identical(as.integer(.ctl$returnType), 6L)) {
    .ctl$returnType <- 2L
  }
  .prefix <- .ctl$file
  .chunkBase <- .rxOomPrefixDir(.prefix)
  .nDaemons <- if (is.null(.ctl$parallel)) 0L else as.integer(.ctl$parallel)
  .useMirai <- .nDaemons > 0L && requireNamespace("mirai", quietly = TRUE)

  # Normalize: if events is an rxEt but params is not, events is the params; swap
  if (
    (is.rxEt(params) || rxIs(params, "rx.event") || inherits(params, "rxEtFile")) &&
      !is.rxEt(events)
  ) {
    .tmp <- events
    events <- params
    params <- .tmp
  }

  # Build memory summary from events
  .summary <- if (inherits(events, "rxEtFile")) {
    rxMemSummary.rxEtFile(events)
  } else {
    .evDf <- if (is.rxEt(events)) as.data.frame(events) else as.data.frame(events)
    .rxMemSummarizeDat(.evDf)
  }

  # Chunk size
  .chunkSize <- if (!is.null(.ctl$chunkSize)) {
    as.integer(.ctl$chunkSize)
  } else {
    .rxOomChunkSize(object, .summary, .ctl, nDaemons = if (.useMirai) .nDaemons else 0L)
  }

  # Capture or assign base seed
  .baseSeed <- rxGetSeed()
  if (.baseSeed == -1L) {
    .baseSeed <- sample.int(.Machine$integer.max, 1L)
    rxSetSeed(.baseSeed)
  }

  # Split IDs into chunks
  .allIds <- .summary$id
  .nSub <- length(.allIds)
  # each chunk sees only its own subjects, so a one-row params with an id is
  # checked against all of them here
  .msg <- .rxParamsOneRowIdMsg(params, .allIds)
  if (!is.null(.msg)) {
    stop(.msg, call. = FALSE)
  }
  # and a multi-row params' id order, once, rather than in every chunk
  if (!isFALSE(.ctl$warnIdSort)) {
    .msg <- .rxParamsIdOrderMsg(params, .allIds)
    if (!is.null(.msg)) {
      warning(.msg, call. = FALSE)
    }
  }
  # chunks are cut by subject, so a params table must be one row for all or one
  # row per subject; more rows (simulations) would come back chunk by chunk
  if ((is.data.frame(params) || is.matrix(params)) && .nSub > 1L && !(NROW(params) %in% c(1L, .nSub))) {
    stop(
      "a chunked solve ('file='/'chunkSize=') needs a 'params' with one row or ",
      "one row per subject (",
      .nSub,
      "), not ",
      NROW(params),
      "; solve without chunking.",
      call. = FALSE
    )
  }
  .nChunks <- ceiling(.nSub / .chunkSize)
  .chunkList <- split(.allIds, ceiling(seq_len(.nSub) / .chunkSize))
  .rxOomChunkDestCheck(
    .chunkBase,
    .nChunks,
    if (.rxOomHasArrow()) "parquet" else "rds",
    path.expand(paste0(.prefix, "_manifest.rds"))
  )
  # chunks are written under names unique to this solve and renamed into place
  # once all are solved, so a failed solve leaves an earlier one's files intact
  .stage <- basename(tempfile("rx"))
  on.exit(.rxOomChunkUnstage(.chunkBase, .stage), add = TRUE)
  .stagedFiles <- function(.i) {
    c(
      chunk = paste0(.rxOomChunkFile(.chunkBase, "chunk", .i), ".", .stage),
      params = paste0(.rxOomChunkFile(.chunkBase, "params", .i), ".", .stage)
    )
  }

  # `nSub` replicates a single subject event table into that many subjects.
  # The chunking cannot express it: chunks are cut by the ids the event table
  # actually has, and the pre-draw is sized the same way, so the solve came
  # back with one subject where `nSub` were asked for -- and with a `thetaMat`
  # or `omega`, that one subject's draw rather than `nSub` of them.
  if (!is.null(.ctl$nSub) && length(.ctl$nSub) == 1L && !is.na(.ctl$nSub) && .ctl$nSub > 1L && .ctl$nSub != .nSub) {
    stop(
      "a chunked solve ('file='/'chunkSize=') cannot simulate 'nSub' (",
      .ctl$nSub,
      ") subjects from an event table that has ",
      .nSub,
      "; chunks are cut by subject, so give the event table one record ",
      "set per subject ('et(id=1:",
      .ctl$nSub,
      ")'), or solve without ",
      "chunking.",
      call. = FALSE
    )
  }

  .manifest <- list(
    version = 1L,
    prefix = .prefix,
    chunks = character(.nChunks),
    nrows = integer(.nChunks),
    paramChunks = character(.nChunks),
    inits = NULL,
    seed = .baseSeed
  )
  .outFiles <- character(.nChunks)
  .paramFiles <- character(.nChunks)

  # Control args forwarded to each chunk rxSolve call (strip OOM-specific fields)
  .fwdCtlArgs <- as.list(.ctl)
  .fwdCtlArgs$file <- NULL
  .fwdCtlArgs$chunkSize <- NULL
  .fwdCtlArgs$parallel <- NULL
  .fwdCtlArgs$serializeFile <- NULL
  .fwdCtlArgs$warnIdSort <- FALSE

  # Pre-draw ALL subjects' etas once using the base seed so that chunked solves
  # reproduce the same etas as a single full rxSolve(seed=baseSeed) call.
  #
  # rxSolve_ calls seedEng(op->cores) BEFORE rxSimThetaOmega, advancing rxSeed
  # by 2.  We replicate that here with rxSeedEng() so our standalone
  # rxSimThetaOmega sees the same effective seed as the internal call in rxSolve_.
  # The pre-draw covers every study as well as every subject, so `nStud > 1`
  # draws its omega uncertainty here once rather than in each chunk -- which
  # is what makes it right: a per-chunk draw would give each chunk its own
  # study omegas, so subjects in different chunks would not share a study.
  .nStud <- if (!is.null(.ctl$nStud) && length(.ctl$nStud) == 1L && !is.na(.ctl$nStud) && .ctl$nStud > 1L) {
    as.integer(.ctl$nStud)
  } else {
    1L
  }

  .preDrawnParams <- NULL
  .preDrawnOmegaL <- NULL
  .simetaOmega <- NULL
  .preDrawnSigmaL <- NULL
  .preDrawnTheta <- NULL
  .preDrawnSigma <- NULL
  .obsPerSub <- NULL
  .obsStart <- NULL
  .nObs <- 0L

  # The pre-draw is study major: all `nSub` subjects of study 1, then of study
  # 2, and so on -- the same layout `rxSimThetaOmega()` gives the unchunked
  # solve.  A chunk holds a contiguous run of SUBJECTS, so its rows are one
  # stride per study rather than one contiguous block.  Taking the contiguous
  # block instead would hand the later chunks another study's etas.
  .preDrawnSlice <- function(.first, .n) {
    as.integer(vapply(seq_len(.nStud) - 1L, function(.s) .s * .nSub + seq.int(.first, length.out = .n), double(.n)))
  }
  # A params with one row per subject gives each chunk its subjects' rows; any
  # other params is the chunk's as given.
  .paramsPerSub <- (is.data.frame(params) || is.matrix(params)) && .nSub > 1L && NROW(params) == .nSub
  .paramsSlice <- function(.first, .n) {
    if (!.paramsPerSub) {
      return(params)
    }
    params[seq.int(.first, length.out = .n), , drop = FALSE]
  }
  # The residual draw is per OBSERVATION, so its slice is cut by the records a
  # chunk's subjects own rather than by the rows of the parameter table.
  # `.sigmaSlice()` is that cut: the drawn matrix is study major over all the
  # solve's observations, so one chunk is one contiguous run of observations
  # per study.
  .sigmaSlice <- function(.first, .n) {
    .lo <- .obsStart[.first] + 1L
    .hi <- .obsStart[.first + .n]
    if (.hi < .lo) {
      return(integer(0))
    }
    as.integer(vapply(
      as.double(seq_len(.nStud) - 1L),
      function(.s) .s * .nObs + seq.int(.lo, .hi),
      double(.hi - .lo + 1L)
    ))
  }

  # `dfObs` is what turns the sigma uncertainty draw on.  Unlike the fixed
  # sigma the pre-draw now carries, a per study sigma has to reach `simeta()`
  # and `$sigmaList` as a matrix per study, which the one drawn residual matrix
  # a chunk is handed cannot express -- so each chunk would draw its OWN per
  # study sigma and subjects in different chunks would end up with different
  # residual covariance inside the same study.  Refuse it rather than answer
  # wrongly, as a chunked solve already does for the draws it cannot share.
  if (
    !is.null(.ctl$sigma) && !is.null(.ctl$dfObs) && length(.ctl$dfObs) == 1L && !is.na(.ctl$dfObs) && .ctl$dfObs > 0
  ) {
    stop(
      "a chunked solve ('file='/'chunkSize=') cannot simulate sigma ",
      "uncertainty ('dfObs' > 0): each chunk would draw its own per study ",
      "sigma, so subjects in different chunks would not share a study.  ",
      "Solve with 'dfObs=0', or without chunking.",
      call. = FALSE
    )
  }

  # A joint (TNPRI) draw carries the omega/sigma entries in the `thetaMat` and
  # draws them with the thetas.  The pre-draw below goes through the exported
  # `rxSimThetaOmega()`, which has no argument for any of that, so the chunks
  # would come back drawn from the point estimate omega with the joint draw
  # gone and nothing to signal it.  Refuse it rather than answer wrongly.
  # `omegaSeparation`/`sigmaSeparation` are asked directly as well as through
  # the `priorOmegaEl`/`priorSigmaEl` they resolve to: `rxSolveChunked()` builds
  # its control itself and never runs `.rxTnpriApplyControl()`, so the resolved
  # form is not there to test.
  if (
    !is.null(.ctl$priorOmega) ||
      !is.null(.ctl$priorOmegaEl) ||
      !is.null(.ctl$priorSigmaEl) ||
      isTRUE(.ctl$omegaSeparation %in% c("tnpri", "invchol")) ||
      isTRUE(.ctl$sigmaSeparation %in% c("tnpri", "invchol"))
  ) {
    stop(
      "a chunked solve ('file='/'chunkSize=') cannot draw the omega/sigma ",
      "entries a 'thetaMat' carries ('omegaSeparation=\"tnpri\"'/'\"invchol\"', ",
      "'sigmaSeparation=\"tnpri\"'/'\"invchol\"', or a prior on an omega block): the ",
      "one draw every chunk shares cannot express them, so they would be ",
      "dropped without warning.  Solve without chunking.",
      call. = FALSE
    )
  }

  # `thetaMat` is drawn here for the same reason omega is, and more sharply:
  # the pre-draw hands each chunk a parameter data frame, and `rxSolve()`
  # refuses a `thetaMat` alongside one, so a forwarded `thetaMat` did not
  # merely draw the wrong thing -- it killed the solve outright.  Drawing per
  # chunk would be wrong even where it ran, since each chunk would get its own
  # thetas and subjects in different chunks would no longer share a study.
  # That is nlmixr2/rxode2#1263.
  #
  # `sigma` is drawn here too (nlmixr2/rxode2#1339).  It is not just the
  # residuals: `rxSimThetaOmega()` draws study by study, and inside one study
  # it draws that study's etas and THEN that study's residuals, so a pre-draw
  # that left the sigma out was a study short of the unchunked stream from
  # study 2 onward and every eta after that was a different (still valid)
  # draw.  Drawing it here keeps the stream identical AND gives each chunk its
  # own slice of the one residual matrix, instead of a redraw.
  .simSigma <- !is.null(.ctl$sigma) && length(.ctl$sigma) > 0L && !is.data.frame(params) && !is.matrix(params)
  if (.simSigma) {
    # The residual matrix is sized by the number of records the solve reads
    # residuals for, so the pre-draw has to know that count exactly -- the same
    # `curObs` `rxSolve()` computes -- or the stream diverges and nothing is
    # gained.
    .evDfAll <- if (inherits(events, "rxEtFile")) {
      .rxEtFileReadFull(events)
    } else {
      as.data.frame(events)
    }
    # A count that cannot be worked out is not worth failing the solve over:
    # the chunks then still draw their own residuals, which is what they did
    # before and is a valid simulation, just not the same draw.
    .obsPerSub <- tryCatch(
      .rxOomObsPerSubject(object, .evDfAll, .ctl, .allIds),
      error = function(e) NULL
    )
    # An event table with no observations at all is one `rxSolve()` adds its
    # own sampling times to (`from`/`to`/`by`/`length.out`), so the count here
    # is not the count the solve uses; leave that case alone, as well as one
    # too large for the drawn matrix to be indexed.  Say so rather than leave
    # it to be discovered: not reproducing the unchunked draw is exactly what
    # a user asking for a chunked solve would not expect.
    .nObs <- if (is.null(.obsPerSub)) 0 else sum(as.double(.obsPerSub))
    if (.nObs <= 0 || .nObs * .nStud > .Machine$integer.max) {
      .why <- if (.nObs <= 0) {
        "this event table has no sampling times of its own"
      } else {
        "this solve has more observations than one drawn matrix can index"
      }
      .nObs <- 0L
      .simSigma <- FALSE
      warning(
        "a chunked solve is drawing the residuals per chunk because ",
        .why,
        ": the result is a valid simulation but not the same ",
        "draw as the unchunked solve.",
        call. = FALSE
      )
    } else {
      .obsStart <- cumsum(c(0, as.double(.obsPerSub)))
    }
  }
  if (!is.null(.ctl$omega) || !is.null(.ctl$thetaMat) || .simSigma) {
    # The draw is made from a named parameter vector -- that is all
    # `rxSimThetaOmega()` takes, and it is what the chunks are sliced out of.
    # A per-subject parameter data frame reached it as an opaque coercion
    # error ("Not compatible with requested type"); say what happened instead.
    # `rxSolve()` refuses the `thetaMat` half of this unchunked as well.
    if (is.data.frame(params) || is.matrix(params)) {
      stop(
        "a chunked solve ('file='/'chunkSize=') cannot draw an 'omega'/",
        "'thetaMat' when the parameters are a 'data.frame'/'matrix'; the ",
        "one draw every chunk shares is made from a named parameter ",
        "vector.  Solve without chunking.",
        call. = FALSE
      )
    }
    .ncores <- if (!is.null(.ctl$cores) && .ctl$cores > 0L) {
      as.integer(.ctl$cores)
    } else {
      getRxThreads()
    }
    .rxOomClearDrawn(c(".omegaL", ".sigmaL", ".theta", ".sigma"))
    # From here on this call may leave a residual matrix in `.rxModels` -- the
    # pre-draw writes one, and each chunk is handed its slice there -- and it
    # is `rxSolve()` that takes it out again.  Anything that stops before the
    # last chunk's solve would leave one behind, where a later solve of a model
    # with the same eps would read it as its own residuals.  Clear it however
    # this call ends.
    on.exit(.rxOomClearDrawn(".sigma"), add = TRUE)
    rxSetSeed(.baseSeed)
    rxSeedEng(.ncores)
    .preDrawnParams <- rxSimThetaOmega(
      params = params,
      omega = .ctl$omega,
      omegaDf = .ctl$omegaDf,
      omegaLower = if (!is.null(.ctl$omegaLower)) .ctl$omegaLower else -Inf,
      omegaUpper = if (!is.null(.ctl$omegaUpper)) .ctl$omegaUpper else Inf,
      omegaIsChol = if (!is.null(.ctl$omegaIsChol)) .ctl$omegaIsChol else FALSE,
      omegaSeparation = if (!is.null(.ctl$omegaSeparation)) .ctl$omegaSeparation else "auto",
      omegaXform = if (!is.null(.ctl$omegaXform)) .ctl$omegaXform else 1L,
      nSub = .nSub,
      # the theta draw is one row per study, added into the parameter columns
      # it names, so it has to happen in the same call as the omega draw: it
      # is the same `params` table the chunks are sliced out of, and running
      # it separately would also take the RNG out of the order the unchunked
      # solve draws in
      thetaMat = .ctl$thetaMat,
      thetaLower = if (!is.null(.ctl$thetaLower)) .ctl$thetaLower else -Inf,
      thetaUpper = if (!is.null(.ctl$thetaUpper)) .ctl$thetaUpper else Inf,
      thetaDf = .ctl$thetaDf,
      thetaIsChol = if (!is.null(.ctl$thetaIsChol)) .ctl$thetaIsChol else FALSE,
      # the residual draw happens inside the same per study loop as the eta
      # draw, so it has to be made in this call whether or not its values are
      # used -- leaving it out takes the RNG out of the order the unchunked
      # solve draws in
      sigma = if (.simSigma) .ctl$sigma else NULL,
      sigmaLower = if (!is.null(.ctl$sigmaLower)) .ctl$sigmaLower else -Inf,
      sigmaUpper = if (!is.null(.ctl$sigmaUpper)) .ctl$sigmaUpper else Inf,
      sigmaDf = .ctl$sigmaDf,
      sigmaIsChol = if (!is.null(.ctl$sigmaIsChol)) .ctl$sigmaIsChol else FALSE,
      sigmaSeparation = if (!is.null(.ctl$sigmaSeparation)) .ctl$sigmaSeparation else "auto",
      sigmaXform = if (!is.null(.ctl$sigmaXform)) .ctl$sigmaXform else 1L,
      nObs = if (.nObs > 0) as.integer(.nObs) else 1L,
      dfObs = if (!is.null(.ctl$dfObs)) .ctl$dfObs else 0,
      # `simSubjects` is `TRUE` only where the event table holds a single
      # subject that `nSub` replicates, which is the one shape a chunked solve
      # can still ask for
      simSubjects = .nSub == 1L && !is.null(.ctl$omega),
      nCoresRV = 1L,
      nStud = .nStud,
      # `dfSub` is what turns the omega uncertainty draw on, so the pre-draw
      # has to carry it or `nStud > 1` would still come back with every study
      # sharing the point estimate omega
      dfSub = if (!is.null(.ctl$dfSub)) .ctl$dfSub else 0,
      simVariability = if (!is.null(.ctl$simVariability)) .ctl$simVariability else NA
    )
    # The drawn per study omegas live in the shared `.rxModels` environment that
    # the C++ side writes.  They are read here, in the parent, because that is
    # the only process that ran the draw -- a chunk never sees them, so without
    # this `$omegaList`/`$sigmaList`/`$thetaMat` would come back empty on a
    # chunked solve while a plain one reports them.
    .preDrawnOmegaL <- .rxOomDrawnList(".omegaL")
    .preDrawnSigmaL <- .rxOomDrawnList(".sigmaL")
    .preDrawnTheta <- .rxOomDrawnList(".theta")
    if (.simSigma) {
      .preDrawnSigma <- .rxOomDrawnList(".sigma")
      # The draw is only written out when it has more than one row, so a solve
      # with a single residual record has nothing to hand on; leave `sigma`
      # forwarded there and let the chunk draw it.
      if (
        is.null(.preDrawnSigma) ||
          nrow(.preDrawnSigma) != .nObs * .nStud
      ) {
        .preDrawnSigma <- NULL
      } else {
        # Strip sigma from forwarded args -- each chunk is handed its slice of
        # the drawn residuals instead, and a forwarded sigma would have it draw
        # its own on top of them.  The zero placeholder columns the residuals
        # are read into are already in the pre-drawn parameter table.
        .fwdCtlArgs$sigma <- NULL
        .fwdCtlArgs$sigmaDf <- NULL
        .fwdCtlArgs$sigmaLower <- NULL
        .fwdCtlArgs$sigmaUpper <- NULL
        .fwdCtlArgs$sigmaIsChol <- NULL
        .fwdCtlArgs$sigmaSeparation <- NULL
        .fwdCtlArgs$sigmaXform <- NULL
        .fwdCtlArgs$dfObs <- NULL
      }
    }
    if (!is.null(.ctl$omega)) {
      .simetaOmega <- .rxOomSimetaOmega(object, .ctl, .preDrawnOmegaL)
      # a chunk that stops before its solve reads it must not leave it behind
      on.exit(.rxOomClearDrawn(".oomOmega"), add = TRUE)
      # Strip omega from forwarded args -- etas are now baked into per-chunk params
      .fwdCtlArgs$omega <- NULL
      .fwdCtlArgs$omegaDf <- NULL
      .fwdCtlArgs$omegaLower <- NULL
      .fwdCtlArgs$omegaUpper <- NULL
      .fwdCtlArgs$omegaIsChol <- NULL
      .fwdCtlArgs$omegaSeparation <- NULL
      .fwdCtlArgs$omegaXform <- NULL
    }
    if (!is.null(.ctl$thetaMat)) {
      # Likewise for thetaMat -- the drawn thetas are baked into the per-chunk
      # parameter table, and forwarding it would have each chunk draw its own
      # on top of them (where it did not simply error out)
      .fwdCtlArgs$thetaMat <- NULL
      .fwdCtlArgs$thetaDf <- NULL
      .fwdCtlArgs$thetaLower <- NULL
      .fwdCtlArgs$thetaUpper <- NULL
      .fwdCtlArgs$thetaIsChol <- NULL
    }
  }

  .extractChunkEvents <- function(.chunkIds) {
    if (inherits(events, "rxEtFile")) {
      .rxEtFileReadChunk(events, .chunkIds)
    } else {
      .evDf <- if (is.rxEt(events)) as.data.frame(events) else as.data.frame(events)
      .idCol <- grep("^id$", names(.evDf), ignore.case = TRUE, value = TRUE)[1]
      if (is.na(.idCol)) {
        .evDf
      } else {
        .evDf[.evDf[[.idCol]] %in% .chunkIds, , drop = FALSE]
      }
    }
  }

  # One chunk's subjects, events, parameter rows and residual draws.
  .offsets <- c(0L, cumsum(lengths(.chunkList)))
  .chunkInputs <- function(.i) {
    .ids <- .chunkList[[.i]]
    .first <- .offsets[.i] + 1L
    .n <- length(.ids)
    list(
      ids = .ids,
      first = .first,
      events = .extractChunkEvents(.ids),
      params = if (!is.null(.preDrawnParams)) {
        .preDrawnParams[.preDrawnSlice(.first, .n), , drop = FALSE]
      } else {
        .paramsSlice(.first, .n)
      },
      sigma = if (!is.null(.preDrawnSigma)) {
        .preDrawnSigma[.sigmaSlice(.first, .n), , drop = FALSE]
      }
    )
  }

  if (.useMirai) {
    # Resolve the backend in the parent (where the rxode2.oom.backend option
    # lives) and forward it to the daemons: the option for faithful propagation,
    # and the already-resolved write decision.
    .modelObj <- if (inherits(object, c("rxode2", "rxDll"))) object else rxode2(object, envir = .envir)
    .udf <- .rxOomUdfForward(.modelObj, .envir)
    if (isTRUE(attr(.udf, "recompile"))) {
      # a C user function now replaces an R one, which a serial solve
      # recompiles for
      .modelObj <- rxode2(.modelObj)
      .udf <- .rxOomUdfForward(.modelObj, .envir)
    }
    .common <- list(
      .modelObj = .modelObj,
      .inits = inits,
      .fwdCtlArgs = .fwdCtlArgs,
      .simetaOmega = .simetaOmega,
      .backendOpt = .rxOomBackendOpt(),
      .useArrowWrite = .rxOomHasArrow(),
      .h = .rxOomDaemonHelpers()
    )
    .res <- .rxOomMiraiRun(
      .nChunks,
      .nDaemons,
      function(.i) {
        .in <- .chunkInputs(.i)
        c(
          .common,
          list(
            .chunkEv = .in$events,
            .chunkIds = .in$ids,
            .chunkParams = .in$params,
            .chunkSigma = .in$sigma,
            .chunkFiles = .stagedFiles(.i)
          )
        )
      },
      udf = .udf,
      cfun = .udfRegPortable()
    )
    .outFiles <- vapply(.res, function(.r) .r$file, character(1))
    .paramFiles <- vapply(
      .res,
      function(.r) if (is.null(.r$paramFile)) NA_character_ else .r$paramFile,
      character(1)
    )
    .manifest$nrows <- vapply(.res, function(.r) as.integer(.r$nrows), integer(1))
    .manifest$inits <- .rxOomFirstInits(.res)
    .rxOomWarnDropped(.res)
  } else {
    .useArrow <- .rxOomHasArrow()
    for (.i in seq_len(.nChunks)) {
      .in <- .chunkInputs(.i)
      if (is.null(.preDrawnParams)) {
        rxSetSeed(as.integer(
          (as.double(.baseSeed) + as.double(.in$first - 1L)) %% .Machine$integer.max
        ))
      }
      if (!is.null(.in$sigma)) {
        .rxOomSetDrawnSigma(.in$sigma)
      }
      .rxOomSetDrawn(".oomOmega", .simetaOmega)
      .result <- do.call(
        rxSolve,
        c(
          list(object = object, params = .in$params, events = .in$events, inits = inits, envir = .envir),
          .fwdCtlArgs
        )
      )
      .staged <- .stagedFiles(.i)
      .outFiles[.i] <- .rxOomWriteChunk(.rxOomChunkDf(.result, .in$ids), .useArrow, .staged[["chunk"]])
      .paramFiles[.i] <- .rxOomWriteChunk(
        .rxOomChunkParams(.result, .in$ids, .rxOomParamsIds),
        .useArrow,
        .staged[["params"]]
      )
      .manifest$nrows[.i] <- nrow(.result)
      if (is.null(.manifest$inits)) {
        .manifest$inits <- tryCatch(.result$inits, error = function(e) NULL)
      }
    }
  }

  .staged <- list(chunk = .outFiles, params = .paramFiles)
  .final <- .rxOomChunkFinal(.staged, .chunkBase)
  .outFiles <- .final$chunk
  .paramFiles <- .final$params
  for (.i in seq_len(.nChunks)) {
    .manifest$chunks[.i] <- .outFiles[.i]
  }
  # Drop param chunks that failed to write (NA); keep only valid files.
  .manifest$paramChunks <- .paramFiles[!is.na(.paramFiles)]

  # `$omegaList`/`$sigmaList` are what tell a user the between study
  # variability was actually simulated, so a chunked solve has to report them
  # like a plain one does
  .manifest$omegaList <- .preDrawnOmegaL
  .manifest$sigmaList <- .preDrawnSigmaL
  # `$thetaMat` is the drawn thetas, one row per study -- the same thing a
  # plain solve reports
  .manifest$thetaMat <- .preDrawnTheta

  .rxOomChunkPublish(.staged, .final, .chunkBase, .stage, function() {
    saveRDS(.manifest, paste0(.prefix, "_manifest.rds"))
  })
  .rxSolveOomFromManifest(.manifest)
}

# -- rxSolveOom return object --------------------------------------------------

.rxSolveOomFromManifest <- function(manifest) {
  structure(list(), class = "rxSolveOom", manifest = manifest)
}

.rxOomHasParquet <- function(manifest) {
  any(grepl("\\.parquet$", manifest$chunks))
}

# -- DuckDB lazy query layer over the parquet chunks --------------------------
#
# DuckDB is preferred for lazy access (head, single column, schema) because it
# pushes the LIMIT / column projection into the parquet reader instead of
# materializing whole files.  Everything is guarded so the arrow (and rds)
# fallbacks remain when duckdb/DBI are unavailable.
#
# The backend can be pinned with the `rxode2.oom.backend` option, which makes
# every code path deterministically exercisable (e.g. in tests):
#   "auto"   - duckdb if installed, else arrow, else rds (default)
#   "duckdb" - duckdb query layer over arrow-written parquet
#   "arrow"  - arrow reads/writes, no duckdb
#   "rds"    - plain rds files, no arrow or duckdb
# A requested engine that is not installed silently degrades (duckdb -> arrow
# -> rds), so the option is a preference cap, never a hard requirement.

.rxOomBackendOpt <- function() {
  match.arg(getOption("rxode2.oom.backend", "auto"), c("auto", "duckdb", "arrow", "rds"))
}

# DuckDB only for paths without glob characters, which read_parquet() expands.
.rxOomDuckOk <- function(files) {
  length(files) > 0L && !any(grepl("[*?[]", files)) && .rxOomHasDuckdb()
}

.rxOomHasDuckdb <- function() {
  if (!(.rxOomBackendOpt() %in% c("auto", "duckdb"))) {
    return(FALSE)
  }
  requireNamespace("duckdb", quietly = TRUE) &&
    requireNamespace("DBI", quietly = TRUE)
}

# Wrapper around the arrow availability check.  Pulling it out (instead of
# calling requireNamespace() inline) lets the `rxode2.oom.backend` option pin
# the rds / arrow / duckdb code paths.
.rxOomHasArrow <- function() {
  if (.rxOomBackendOpt() == "rds") {
    return(FALSE)
  }
  requireNamespace("arrow", quietly = TRUE)
}

# parquet files for a given set of paths
.rxOomParquetFiles <- function(files) {
  files[grepl("\\.parquet$", files)]
}

# Build a DuckDB SQL list literal of parquet paths: ['a.parquet','b.parquet']
.rxOomDuckFileList <- function(files) {
  paste0("[", paste0("'", gsub("'", "''", files), "'", collapse = ", "), "]")
}

# Run a SELECT against a set of parquet files via an in-memory DuckDB and return
# a data.frame.  `sql` must reference the placeholder {tbl}, which is replaced
# with read_parquet([...]).
.rxOomDuckQuery <- function(files, sql) {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  # no hive partition columns from a "key=value" directory in the path
  .tbl <- paste0("read_parquet(", .rxOomDuckFileList(files), ", hive_partitioning = false)")
  DBI::dbGetQuery(con, gsub("{tbl}", .tbl, sql, fixed = TRUE))
}

# -- parallel (mirai) chunks ---------------------------------------------------
#
# A daemon is a separate R process that loads its OWN rxode2, which need not be
# the parent's build (a source checkout under pkgload::load_all(), a library
# updated underneath a long-lived pool).  So the task and every helper it uses
# are top-level functions -- their environment is the rxode2 namespace, which
# serializes by name, where a closure made inside .rxSolveOom() would carry its
# frame (the whole event table) to every daemon -- and the helpers travel with
# the task in `.h` rather than being looked up in the daemon's rxode2.

# One parallel chunk, run in a mirai daemon.
.rxOomMiraiTask <- function(
  .modelObj,
  .chunkEv,
  .chunkIds,
  .chunkParams,
  .chunkSigma,
  .inits,
  .fwdCtlArgs,
  .chunkFiles,
  .backendOpt,
  .useArrowWrite,
  .h,
  .simetaOmega = NULL
) {
  # attach rxode2 too, as user code in the model may expect it on the path
  if (!("package:rxode2" %in% search())) {
    suppressPackageStartupMessages(library(rxode2))
  }
  options(rxode2.oom.backend = .backendOpt)
  if (!is.null(.chunkSigma)) {
    .h$setSigma(.chunkSigma)
    on.exit(.h$clearSigma(), add = TRUE)
  }
  if (!is.null(.simetaOmega)) {
    assign(".oomOmega", .simetaOmega, envir = rxModels_())
    on.exit(.h$clearOmega(), add = TRUE)
  }
  .ctl <- .h$daemonCtl(.fwdCtlArgs)
  # look R user functions up first where the parent registered them, as the
  # serial solve does from the caller, not from this frame's search path
  .udfEnvir <- .h$udfEnvir(.modelObj)
  .result <- do.call(
    rxSolve,
    c(
      list(object = .modelObj, params = .chunkParams, events = .chunkEv, inits = .inits),
      if (is.environment(.udfEnvir)) list(envir = .udfEnvir),
      .ctl$args
    )
  )
  .df <- .h$chunkDf(.result, .chunkIds)
  list(
    file = .h$write(.df, .useArrowWrite, .chunkFiles[["chunk"]]),
    nrows = nrow(.df),
    paramFile = .h$write(
      .h$chunkParams(.result, .chunkIds, .h$paramsIds),
      .useArrowWrite,
      .chunkFiles[["params"]]
    ),
    dropped = .ctl$dropped,
    rxVersion = as.character(utils::packageVersion("rxode2")),
    inits = tryCatch(.result$inits, error = function(e) NULL)
  )
}

# The helpers a daemon task uses, sent along with it.
.rxOomDaemonHelpers <- function() {
  list(
    setSigma = .rxOomDaemonSetSigma,
    clearSigma = .rxOomDaemonClearSigma,
    clearOmega = .rxOomDaemonClearOmega,
    daemonCtl = .rxOomDaemonCtl,
    chunkDf = .rxOomChunkDf,
    chunkParams = .rxOomChunkParams,
    paramsIds = .rxOomParamsIds,
    write = .rxOomWriteChunk,
    udfEnvir = .rxOomDaemonUdfEnvir
  )
}

# A model's R user functions, to register in each daemon: the functions a
# serial solve calls, found the way it finds them (.udfEnvSetUdf() then
# .setupUdf(), in the solve's scope -- which also stops here, as a serial solve
# would, when one is missing).  The compiled model names the environments they
# are looked up in by address or model key (its `udf`), which mean nothing in
# another process, and the global environment serializes as a reference rather
# than its contents, so every key gets one new environment holding just these
# functions.  Each function still carries its own enclosing environment.  NULL
# for a model without R user functions.
.rxOomUdfForward <- function(modelObj, envir) {
  .udf <- rxModelVars(modelObj)$udf
  if (length(.udf) == 0L || !anyNA(.udf)) {
    return(NULL)
  }
  .udfEnvLocal(envir)
  .udfEnvSetUdf(.udf)
  if (isTRUE(.setupUdf(.udf))) {
    return(structure(list(), recompile = TRUE))
  }
  .funs <- names(.udf)[!is.na(.udf)]
  # .setupUdf() pins every one of them or stops, so a gap here is a bug, and
  # sending fewer functions would only move the failure into a daemon
  .missing <- setdiff(.funs, names(.udfEnv$funObj))
  if (length(.missing) > 0L) {
    stop(
      sprintf("R user functions were not set up for the mirai daemons: %s", paste(.missing, collapse = ", ")),
      call. = FALSE
    )
  }
  .found <- .rxOomUdfEnv(.udfEnv$funObj[.funs])
  .addr <- names(.udf)[is.na(.udf)]
  .isModel <- startsWith(.addr, "model:")
  list(
    env = stats::setNames(rep(list(.found), sum(!.isModel)), .addr[!.isModel]),
    model = stats::setNames(rep(list(.found), sum(.isModel)), .addr[.isModel])
  )
}

# The environment .rxOomUdfForward() sends: the functions, over a copy of
# each global object a function defined in the global environment names (and
# so on, for the global functions among them), since the global environment
# serializes by reference and a daemon's is empty.  Those functions are
# enclosed in the copy, so they see the globals, not the model's functions.
.rxOomUdfEnv <- function(funs) {
  .ge <- globalenv()
  .glob <- new.env(parent = .ge)
  .ret <- new.env(parent = .glob)
  .isGlobalFun <- function(f) {
    is.function(f) && !is.primitive(f) && identical(environment(f), .ge)
  }
  # the names a function uses, less its arguments, which shadow any global
  .names <- function(f) {
    setdiff(
      unique(c(all.names(body(f)), unlist(lapply(formals(f), all.names), use.names = FALSE))),
      names(formals(f))
    )
  }
  .todo <- character(0)
  for (.n in names(funs)) {
    .f <- funs[[.n]]
    if (.isGlobalFun(.f)) {
      .todo <- c(.todo, .names(.f))
      environment(.f) <- .glob
    }
    assign(.n, .f, envir = .ret)
  }
  .seen <- character(0)
  while (length(.todo) > 0L) {
    .n <- .todo[1L]
    .todo <- .todo[-1L]
    if (.n %in% .seen) {
      next
    }
    .seen <- c(.seen, .n)
    if (!exists(.n, envir = .ge, inherits = FALSE)) {
      next
    }
    .v <- get(.n, envir = .ge, inherits = FALSE)
    if (.isGlobalFun(.v)) {
      .todo <- c(.todo, .names(.v))
      environment(.v) <- .glob
    }
    assign(.n, .v, envir = .glob)
  }
  .ret
}

# Register .rxOomUdfForward()'s R functions and the session's C user functions
# (`cfun`, from .udfRegPortable()) in every daemon of the pool, once, before any
# chunk runs: everywhere() is a synchronization point, and waits for all
# `nDaemons` to connect.
.rxOomMiraiUdf <- function(udf, nDaemons, cfun = NULL) {
  .expr <- quote(.f(.u, .c))
  .res <- mirai::everywhere(
    .expr,
    .args = list(.f = .rxOomDaemonUdfSet, .u = udf, .c = cfun),
    .min = nDaemons
  )[]
  for (.r in .res) {
    if (inherits(.r, "miraiError") || inherits(.r, "errorValue")) {
      stop(
        sprintf(
          "registering the model's user functions in a mirai daemon failed: %s",
          .miraiFailWhy(.r)
        ),
        call. = FALSE
      )
    }
  }
  invisible()
}

# Register what .rxOomUdfForward() sent under the keys the compiled model names,
# where the daemon's solve looks them up, and the C user functions `cfun`, which
# a daemon that compiles the model again needs to parse it.  This body runs in
# the daemon's rxode2, which may be older, so it calls only rxFun(), rxRmFun()
# and rxD().  Every name is removed before any is added, since removing one
# also removes its derivative functions.  The pool is the solve's own and is
# shut down after it, so nothing outlives the solve.
.rxOomDaemonUdfSet <- function(udf, cfun = NULL) {
  .ok <- vapply(cfun, function(.c) is.character(.c$code) && length(.c$eq) == 1L, logical(1))
  cfun <- cfun[.ok]
  for (.n in names(cfun)) {
    suppressWarnings(rxRmFun(.n))
  }
  for (.n in names(cfun)) {
    rxFun(.n, paste0("x", seq_len(cfun[[.n]]$eq)), cfun[[.n]]$code)
  }
  for (.n in names(cfun)) {
    if (is.list(cfun[[.n]]$d) && length(cfun[[.n]]$d) > 0L) {
      suppressWarnings(rxD(.n, cfun[[.n]]$d))
    }
  }
  for (.a in names(udf$env)) {
    if (is.environment(udf$env[[.a]])) .udfEnv$envList[[.a]] <- udf$env[[.a]]
  }
  for (.k in names(udf$model)) {
    if (is.environment(udf$model[[.k]])) .udfEnv$modelList[[.k]] <- udf$model[[.k]]
  }
  invisible()
}

# The environment .rxOomDaemonUdfSet() registered for one of the model's R
# user functions, or NULL for a model without any.
.rxOomDaemonUdfEnvir <- function(modelObj) {
  .udf <- rxModelVars(modelObj)$udf
  for (.a in names(.udf)[is.na(.udf)]) {
    .e <- .udfEnv$envList[[.a]]
    if (is.environment(.e)) {
      return(.e)
    }
  }
  NULL
}

# The parent drew the residuals for the whole solve; hand a daemon its chunk's
# slice.  `rxModels_()` is where `rxSolve()` reads `.sigma`, so assigning it
# stops the daemon drawing its own.
.rxOomDaemonSetSigma <- function(x) {
  assign(".sigma", x, envir = rxModels_())
}

# A daemon outlives one chunk and `rxSolve()` is what removes `.sigma`, so a
# chunk that errors would leave its residuals for the next chunk run there.
.rxOomDaemonClearSigma <- function() {
  .me <- rxModels_()
  if (exists(".sigma", envir = .me, inherits = FALSE)) {
    rm(list = ".sigma", envir = .me)
  }
}

# `rxSolve()` removes `.oomOmega` when it reads it; one that errors first must not
# leave it for the next chunk run there.
.rxOomDaemonClearOmega <- function() {
  .me <- rxModels_()
  if (exists(".oomOmega", envir = .me, inherits = FALSE)) {
    rm(list = ".oomOmega", envir = .me)
  }
}

# The forwarded controls the daemon's rxode2 accepts, and those it does not.
# rxSolve() rejects a control it has no formal for, which would lose the chunk
# over a setting an older daemon has no notion of, so those are dropped and
# reported.  The accepted set is asked of the daemon itself (its formals and its
# own rxControl() names) rather than reimplemented, which could drift into
# dropping a setting it would have honored.
.rxOomDaemonCtl <- function(fwdCtlArgs) {
  .accept <- union(names(formals(rxSolve)), names(rxControl()))
  .dropped <- setdiff(names(fwdCtlArgs), .accept)
  list(args = fwdCtlArgs[!(names(fwdCtlArgs) %in% .dropped)], dropped = .dropped)
}

# A chunk's solved rows; a single-subject solve drops the id column, so it is
# stamped back so the chunks concatenate.
.rxOomChunkDf <- function(result, ids) {
  .df <- as.data.frame(result)
  if (!("id" %in% names(.df))) {
    .nPerSub <- nrow(.df) %/% max(length(ids), 1L)
    .df <- cbind(id = rep(ids, each = .nPerSub), .df)
  }
  .df
}

# A chunk's per-subject parameter table (res$params) stamped with its ids, or
# NULL when the solve has none.
.rxOomChunkParams <- function(result, ids, paramsIds) {
  .pars <- tryCatch(as.data.frame(result$params), error = function(e) NULL)
  if (is.null(.pars) || nrow(.pars) == 0L) {
    return(NULL)
  }
  paramsIds(.pars, ids)
}

# `<base>_<kind>_NNNNN`, chunk i's file name without its extension.
.rxOomChunkFile <- function(base, kind, i) {
  sprintf("%s_%s_%05d", base, kind, as.integer(i))
}

# Refuse, before any chunk is solved, a chunk file name taken by a directory.
.rxOomChunkDestCheck <- function(base, nChunks, ext, manifest) {
  .f <- paste0(
    .rxOomChunkFile(base, rep(c("chunk", "params"), each = nChunks), rep(seq_len(nChunks), 2L)),
    ".",
    ext
  )
  .d <- .f[dir.exists(.f)]
  if (length(.d) > 0L) {
    stop("the chunk file '", .d[1L], "' is a directory", call. = FALSE)
  }
  # nor may the manifest, written last, be (a link to) one of them
  .e <- .f[file.exists(.f)]
  if (length(.e) > 0L && file.exists(manifest)) {
    .same <- .e[normalizePath(.e) == normalizePath(manifest)]
    if (length(.same) > 0L) {
      stop("the manifest '", manifest, "' is the chunk file '", .same[1L], "'", call. = FALSE)
    }
  }
  invisible(NULL)
}

# The directory the chunk files are in (`base` ends in "/" for a "dir/" prefix).
.rxOomChunkDir <- function(base) dirname(paste0(base, "_"))

# Whether `f` is there, a symlink with no target included.
.rxOomPathThere <- function(f) {
  .l <- Sys.readlink(f)
  file.exists(f) | (!is.na(.l) & nzchar(.l))
}

# The names the staged chunk files (a named list of vectors, one per kind, NA
# for no file) are published under, `<base>_<kind>_NNNNN.<ext>`.
.rxOomChunkFinal <- function(staged, base) {
  .final <- lapply(names(staged), function(.kind) {
    .s <- staged[[.kind]]
    .ok <- !is.na(.s)
    .r <- rep(NA_character_, length(.s))
    .r[.ok] <- paste0(.rxOomChunkFile(base, .kind, which(.ok)), ".", tools::file_ext(.s[.ok]))
    .r
  })
  names(.final) <- names(staged)
  .final
}

# The chunk files of an earlier solve at `base`.
.rxOomChunkOld <- function(base) {
  .dir <- .rxOomChunkDir(base)
  .bn <- sub(".*/", "", base)
  .f <- list.files(.dir, all.files = TRUE)
  .f <- .f[startsWith(.f, paste0(.bn, "_"))]
  .f <- .f[grepl("^(chunk|params)_[0-9]{5}\\.(parquet|rds)$", substring(.f, nchar(.bn) + 2L))]
  .f <- file.path(.dir, .f)
  .f[!dir.exists(.f)]
}

# Rename the staged chunk files to their `final` names and run `commit()`
# (saving the manifest), all or none: the earlier solve's chunk files are moved
# aside first, and moved back if a rename or `commit()` fails.  A rename
# replaces a symlink rather than writing through it.
.rxOomChunkPublish <- function(staged, final, base, stage, commit) {
  .from <- unlist(staged, use.names = FALSE)
  .to <- unlist(final, use.names = FALSE)
  .keep <- !is.na(.from)
  .from <- .from[.keep]
  .to <- .to[.keep]
  .old <- unique(c(.to[.rxOomPathThere(.to)], .rxOomChunkOld(base)))
  .bak <- paste0(.old, ".", stage, ".old")
  .moved <- 0L
  .placed <- 0L
  .undo <- function(what) {
    unlink(.to[seq_len(.placed)], expand = FALSE)
    for (.j in rev(seq_len(.moved))) {
      file.rename(.bak[.j], .old[.j])
    }
    stop(what, call. = FALSE)
  }
  for (.j in seq_along(.old)) {
    if (!isTRUE(suppressWarnings(file.rename(.old[.j], .bak[.j])))) {
      .undo(paste0("cannot replace the chunk file '", .old[.j], "'"))
    }
    .moved <- .j
  }
  for (.j in seq_along(.to)) {
    if (!isTRUE(suppressWarnings(file.rename(.from[.j], .to[.j])))) {
      .undo(paste0("cannot write the chunk file '", .to[.j], "'"))
    }
    .placed <- .j
  }
  tryCatch(commit(), error = function(e) .undo(conditionMessage(e)))
  unlink(.bak, expand = FALSE)
  invisible(NULL)
}

# Remove the staged chunk files a solve left behind.
.rxOomChunkUnstage <- function(base, stage) {
  .dir <- .rxOomChunkDir(base)
  .f <- list.files(.dir, pattern = paste0("\\.", stage, "\\.(parquet|rds)$"), all.files = TRUE)
  unlink(file.path(.dir, .f), expand = FALSE)
}

# Write one chunk table to `file` plus ".parquet" (or ".rds") and return that
# path; NA for no table.
.rxOomWriteChunk <- function(x, useArrow, file) {
  if (is.null(x)) {
    return(NA_character_)
  }
  if (useArrow) {
    .f <- paste0(file, ".parquet")
    arrow::write_parquet(x, .f)
  } else {
    .f <- paste0(file, ".rds")
    saveRDS(x, .f)
  }
  .f
}

# Submit one chunk to the mirai daemons; `.args` holds only that chunk's inputs.
.rxOomMiraiSubmit <- function(.args) {
  # a language object in a variable (mirai evaluates an inline quote()), which
  # also keeps R CMD check from seeing `.f`/`.a` as undefined globals
  .expr <- quote(do.call(.f, .a, quote = TRUE))
  mirai::mirai(.expr, .args = list(.f = .rxOomMiraiTask, .a = .args))
}

# Wait for chunk `i`'s task and return its result, or stop with the daemon's
# error.
.rxOomMiraiValue <- function(i, task) {
  .r <- task[]
  if (inherits(.r, "miraiError") || inherits(.r, "errorValue") || is.null(.r$file)) {
    stop(
      sprintf(
        "parallel chunk %d failed in a mirai daemon: %s",
        i,
        .miraiFailWhy(.r)
      ),
      call. = FALSE
    )
  }
  .r
}

# Solve `nChunks` chunks on `nDaemons` mirai daemons and return their results in
# chunk order.  `chunkArgs(i)` builds chunk i's task arguments when it is
# submitted, and at most two tasks per daemon are in flight, so neither a daemon
# nor the parent holds every chunk's inputs.  `udf`, from .rxOomUdfForward(), is
# registered in each daemon once rather than sent with every chunk, as are the
# C user functions `cfun` (from .udfRegPortable()).
.rxOomMiraiRun <- function(nChunks, nDaemons, chunkArgs, udf = NULL, cfun = NULL) {
  mirai::daemons(nDaemons)
  on.exit(mirai::daemons(0), add = TRUE)
  if (!is.null(udf) || length(cfun) > 0L) {
    .rxOomMiraiUdf(udf, nDaemons, cfun)
  }
  .window <- 2L * nDaemons
  .tasks <- vector("list", nChunks)
  .results <- vector("list", nChunks)
  .next <- 1L
  for (.i in seq_len(nChunks)) {
    .tasks[[.i]] <- .rxOomMiraiSubmit(chunkArgs(.i))
    .last <- if (.i == nChunks) nChunks else .i - .window + 1L
    while (.next <= .last) {
      .results[[.next]] <- .rxOomMiraiValue(.next, .tasks[[.next]])
      .tasks[.next] <- list(NULL)
      .next <- .next + 1L
    }
  }
  .results
}

# The first chunk's initial conditions, as the manifest reports.
.rxOomFirstInits <- function(results) {
  for (.r in results) {
    if (!is.null(.r$inits)) {
      return(.r$inits)
    }
  }
  NULL
}

# Never silent: chunks solved under different settings than were asked for
# cannot be told apart in the result.
.rxOomWarnDropped <- function(results) {
  .dropped <- unique(unlist(lapply(results, `[[`, "dropped")))
  if (length(.dropped) == 0L) {
    return(invisible())
  }
  .ver <- unique(unlist(lapply(results, `[[`, "rxVersion")))
  warning(
    sprintf(
      "parallel chunks ignored %s: the rxode2 the mirai daemons loaded (%s) does not have %s",
      paste0("'", .dropped, "'", collapse = ", "),
      paste(.ver, collapse = ", "),
      if (length(.dropped) == 1L) "it" else "them"
    ),
    call. = FALSE
  )
}

# Stamp a chunk's parameter table with its subject ids so the chunk tables
# concatenate cleanly; a one-row table is one set for every subject of the
# chunk.  Base R only: it is also sent to the mirai daemons.
.rxOomParamsIds <- function(pars, ids) {
  if ("id" %in% names(pars)) {
    return(pars)
  }
  if (nrow(pars) == 1L && length(ids) > 1L) {
    pars <- pars[rep(1L, length(ids)), , drop = FALSE]
    rownames(pars) <- NULL
  }
  if (nrow(pars) == length(ids)) {
    pars <- cbind(id = ids, pars)
  }
  pars
}

# Read the persisted per-subject parameter table (res$params).
.rxOomParams <- function(manifest) {
  .pc <- manifest$paramChunks
  .pq <- .rxOomParquetFiles(.pc)
  .ret <- if (.rxOomDuckOk(.pq)) {
    .rxOomDuckQuery(.pq, "SELECT * FROM {tbl}")
  } else if (length(.pq) > 0L && .rxOomHasArrow()) {
    do.call(rbind, lapply(.pq, function(.f) as.data.frame(arrow::read_parquet(.f))))
  } else {
    do.call(rbind, lapply(.pc, readRDS))
  }
  .rxOomOrderParams(.ret)
}

# Chunks are concatenated in chunk order, which is subject major: chunk 1 holds
# its subjects across every study, then chunk 2 does.  An unchunked solve
# reports the parameter table study major instead, so ordering here is what
# keeps `$params` the same table either way -- the rows are already identical.
.rxOomOrderParams <- function(pars) {
  if (is.null(pars) || !is.data.frame(pars) || nrow(pars) == 0L) {
    return(pars)
  }
  if (!all(c("sim.id", "id") %in% names(pars))) {
    return(pars)
  }
  .o <- order(pars[["sim.id"]], pars[["id"]])
  if (identical(.o, seq_len(nrow(pars)))) {
    return(pars)
  }
  .ret <- pars[.o, , drop = FALSE]
  rownames(.ret) <- NULL
  .ret
}

.rxOomInits <- function(manifest) manifest$inits

# Backend label for the print footer.
.rxOomBackend <- function(manifest) {
  if (.rxOomHasParquet(manifest)) {
    if (.rxOomDuckOk(.rxOomParquetFiles(manifest$chunks))) {
      return(" [DuckDB/Arrow-backed]")
    }
    if (.rxOomHasArrow()) return(" [Arrow-backed]")
  }
  ""
}

#' @export
print.rxSolveOom <- function(x, ...) {
  .m <- attr(x, "manifest")
  .args <- as.list(match.call(expand.dots = TRUE))
  .n <- if (any(names(.args) == "n")) .args$n else 6L
  .bound <- .getBound(x, parent.frame(2))

  cat(
    cli::cli_format_method({
      .h2(crayon::bold("Solved rxode2 object"))
    }),
    sep = "\n"
  )

  # Parameters (res$params)
  cat(format.boundParams(.bound), sep = "\n")
  .pars <- .rxOomParams(.m)
  if (requireNamespace("tibble", quietly = TRUE)) {
    print(tibble::as_tibble(.pars))
  } else {
    print(utils::head(.pars))
  }

  # Initial Conditions (res$inits)
  cat(format.boundInits(.bound), sep = "\n")
  print(.rxOomInits(.m))

  # First part of data (object)
  cat(
    cli::cli_format_method({
      .h2(crayon::bold("First part of data (object):"))
    }),
    sep = "\n"
  )
  .isDplyr <- requireNamespace("tibble", quietly = TRUE) &&
    getOption("rxode2.display.tbl", TRUE)
  .head <- utils::head(x, n = .n)
  if (.isDplyr) {
    print(tibble::as_tibble(.head), n = .n)
  } else {
    print(.head)
  }

  # Footer: chunk / backend note
  cat(sprintf(
    "<rxSolveOom: %d chunks, %d total rows, prefix='%s'%s>\n",
    length(.m$chunks),
    sum(.m$nrows),
    .m$prefix,
    .rxOomBackend(.m)
  ))
  invisible(x)
}

#' Convert an rxSolveOom result to an Arrow Table
#'
#' Reads all parquet chunk files and concatenates them into a single in-memory
#' Arrow Table using \code{arrow::concat_tables()}.  Requires the \code{arrow}
#' package.
#'
#' @param x An \code{rxSolveOom} object.
#' @param ... Ignored.
#' @return An \code{arrow::Table}.
#' @keywords internal
#' @noRd
as_arrow_table.rxSolveOom <- function(x, ...) {
  if (!requireNamespace("arrow", quietly = TRUE)) {
    stop("package 'arrow' is required for as_arrow_table()")
  }
  .m <- attr(x, "manifest")
  .pq <- .m$chunks[grepl("\\.parquet$", .m$chunks)]
  if (length(.pq) == 0L) {
    return(arrow::as_arrow_table(as.data.frame(x)))
  }
  # read_parquet() returns a tibble by default; concat_tables() needs Arrow
  # Tables, so read with as_data_frame = FALSE. concat_tables() also takes the
  # tables as individual `...` arguments, not a list, hence do.call().
  do.call(arrow::concat_tables, lapply(.pq, function(.f) arrow::read_parquet(.f, as_data_frame = FALSE)))
}

#' Convert an rxSolveOom result to a lazy Arrow Dataset
#'
#' Opens all parquet chunk files as a single lazy \code{arrow::Dataset} using
#' \code{arrow::open_dataset()}.  The dataset can be filtered and selected with
#' dplyr verbs before calling \code{dplyr::collect()} to materialise.  Requires
#' the \code{arrow} package.
#'
#' This is an rxode2 generic: \pkg{arrow} provides \code{open_dataset()} but no
#' lazy-dataset coercion generic to dispatch on, so rxode2 defines its own.
#'
#' @param x An \code{rxSolveOom} object.
#' @param ... Ignored.
#' @return An \code{arrow::Dataset}.
#' @export
#' @family Solving
#' @examples
#' \donttest{
#' if (requireNamespace("arrow", quietly = TRUE)) {
#' mod <- function() {
#'   ini({
#'     k <- 0.1
#'   })
#'   model({
#'     d/dt(A) <- -k * A
#'   })
#' }
#' s <- rxSolveChunked(mod, et(amt = 100) |> et(0:24) |> et(id = 1:6), chunkSize = 3)
#' as.arrow(s)
#' }
#' }
as.arrow <- function(x, ...) UseMethod("as.arrow")

#' @rdname as.arrow
#' @export
as.arrow.rxSolveOom <- function(x, ...) {
  if (!requireNamespace("arrow", quietly = TRUE)) {
    stop("package 'arrow' is required for as.arrow()")
  }
  .m <- attr(x, "manifest")
  .pq <- .m$chunks[grepl("\\.parquet$", .m$chunks)]
  if (length(.pq) == 0L) {
    stop("No parquet chunk files found. Re-run rxSolve() with the arrow package installed.")
  }
  arrow::open_dataset(.pq)
}

#' @export
as.data.frame.rxSolveOom <- function(x, ...) {
  .m <- attr(x, "manifest")
  .total <- sum(.m$nrows)
  if (.total > 1e6) {
    message(sprintf("Materializing %.0f rows into memory", .total))
  }
  if (.rxOomHasArrow() && .rxOomHasParquet(.m)) {
    return(as.data.frame(as_arrow_table.rxSolveOom(x)))
  }
  do.call(rbind, lapply(.m$chunks, readRDS))
}

as_tibble.rxSolveOom <- function(x, ...) {
  if (.rxOomHasArrow() && .rxOomHasParquet(attr(x, "manifest"))) {
    return(tibble::as_tibble(as_arrow_table.rxSolveOom(x)))
  }
  tibble::as_tibble(as.data.frame(x))
}

#' @export
as.data.table.rxSolveOom <- function(x, keep.rownames = FALSE, ...) {
  if (.rxOomHasArrow() && .rxOomHasParquet(attr(x, "manifest"))) {
    return(data.table::as.data.table(as.data.frame(as_arrow_table.rxSolveOom(x))))
  }
  data.table::as.data.table(as.data.frame(x), keep.rownames = keep.rownames)
}

#' First rows of an out-of-memory solved object
#'
#' Reads only the first \code{n} rows from the parquet (or rds) chunks,
#' preferring DuckDB (which pushes the row limit into the parquet reader) and
#' falling back to arrow / rds.
#'
#' @param x An \code{rxSolveOom} object.
#' @param n Number of rows to return.
#' @param ... Ignored.
#' @return A \code{data.frame} with the first \code{n} rows.
#' @keywords internal
#' @export
head.rxSolveOom <- function(x, n = 6L, ...) {
  .m <- attr(x, "manifest")
  .pq <- .rxOomParquetFiles(.m$chunks)
  if (.rxOomDuckOk(.pq)) {
    return(.rxOomDuckQuery(.pq, sprintf("SELECT * FROM {tbl} LIMIT %d", as.integer(n))))
  }
  if (length(.pq) > 0L && .rxOomHasArrow()) {
    # Walk chunks until we have n rows; only the first chunk(s) are read.
    .acc <- vector("list", 0L)
    .got <- 0L
    for (.f in .pq) {
      .d <- as.data.frame(arrow::read_parquet(.f))
      .acc[[length(.acc) + 1L]] <- utils::head(.d, n - .got)
      .got <- .got + nrow(.acc[[length(.acc)]])
      if (.got >= n) break
    }
    return(do.call(rbind, .acc))
  }
  .acc <- vector("list", 0L)
  .got <- 0L
  for (.f in .m$chunks) {
    .d <- readRDS(.f)
    .acc[[length(.acc) + 1L]] <- utils::head(.d, n - .got)
    .got <- .got + nrow(.acc[[length(.acc)]])
    if (.got >= n) break
  }
  do.call(rbind, .acc)
}

#' @export
`$.rxSolveOom` <- function(x, name) {
  .m <- attr(x, "manifest")
  if (name %in% c("params", "par", "pars", "param")) {
    return(.rxOomParams(.m))
  }
  if (name %in% c("inits", "init")) {
    return(.rxOomInits(.m))
  }
  ## the per study draws come off the manifest rather than the chunk files:
  ## they are one matrix per study, not a column to read back out of the rows
  if (name == "omegaList") {
    return(.m$omegaList)
  }
  if (name == "sigmaList") {
    return(.m$sigmaList)
  }
  if (name == "thetaMat" || name == "theta.mat") {
    return(.m$thetaMat)
  }
  .pq <- .rxOomParquetFiles(.m$chunks)
  if (.rxOomDuckOk(.pq)) {
    .r <- .rxOomDuckQuery(.pq, sprintf('SELECT "%s" FROM {tbl}', gsub('"', '""', name)))
    return(.r[[1L]])
  }
  if (length(.pq) > 0L && .rxOomHasArrow()) {
    .cols <- lapply(.pq, function(.f) {
      arrow::read_parquet(.f, col_select = name)[[1L]]
    })
    return(unlist(.cols, use.names = FALSE))
  }
  unlist(lapply(.m$chunks, function(.f) readRDS(.f)[[name]]), use.names = FALSE)
}

# Column count from the first chunk's schema (cheap: header-only for parquet).
.rxOomNcol <- function(manifest) {
  .pq <- .rxOomParquetFiles(manifest$chunks)
  if (.rxOomDuckOk(.pq)) {
    return(nrow(.rxOomDuckQuery(.pq[1L], "DESCRIBE SELECT * FROM {tbl}")))
  }
  if (length(.pq) > 0L && .rxOomHasArrow()) {
    return(length(arrow::open_dataset(.pq[1L])$schema$names))
  }
  if (length(manifest$chunks) > 0L) {
    return(ncol(readRDS(manifest$chunks[1L])))
  }
  NA_integer_
}

# nrow() is not an S3 generic, so a `nrow.rxSolveOom` method is never
# dispatched (and exporting it as a plain function trips an "undocumented
# code object" check).  base::nrow(x) is dim(x)[1L], and dim() *is* generic,
# so dim.rxSolveOom() below already makes nrow() return the right value.
#' @export
dim.rxSolveOom <- function(x) {
  .m <- attr(x, "manifest")
  c(sum(.m$nrows), .rxOomNcol(.m))
}

# -- User-facing convenience wrapper ------------------------------------------

#' Solve an ODE model in memory-safe chunks
#'
#' Splits subjects into chunks sized to fit in available RAM, solves each chunk,
#' and writes output to parquet (or rds) files. Returns an \code{rxSolveOom}
#' object that lazily reads chunks on demand.
#'
#' The storage/query engine used by the resulting \code{rxSolveOom} object is
#' controlled by the \code{rxode2.oom.backend} option:
#' \describe{
#'   \item{\code{"auto"}}{(default) DuckDB if installed, else arrow, else rds.}
#'   \item{\code{"duckdb"}}{lazy DuckDB SQL queries over arrow-written parquet.}
#'   \item{\code{"arrow"}}{arrow parquet reads/writes, no DuckDB.}
#'   \item{\code{"rds"}}{plain rds files, no arrow or DuckDB.}
#' }
#' A requested engine that is not installed silently degrades
#' (duckdb \eqn{\to} arrow \eqn{\to} rds).
#'
#' @param object rxode2 model
#' @param params model parameters
#' @param events event table or \code{rxEtFile}
#' @param inits initial conditions
#' @param ... additional arguments passed to \code{rxControl()}
#' @param chunkSize number of subjects per chunk (auto-computed from free RAM if
#'   omitted, shared among the `parallel` daemons)
#' @param seed random seed (sets before solving if not NULL)
#' @param parallel number of mirai daemons for parallel chunk solving (0 = serial)
#' @return An \code{rxSolveOom} object
#' @export
#' @family Solving
#' @examples
#' \donttest{
#' mod <- function() {
#'   ini({
#'     k <- 0.1
#'   })
#'   model({
#'     d/dt(A) <- -k * A
#'   })
#' }
#' # 6 subjects solved 3 at a time; chunks are written to tempdir()
#' s <- rxSolveChunked(mod, et(amt = 100) |> et(0:24) |> et(id = 1:6), chunkSize = 3)
#' dim(s)
#' head(as.data.frame(s))
#' }
rxSolveChunked <- function(
  object,
  params = NULL,
  events = NULL,
  inits = NULL,
  ...,
  chunkSize,
  seed = NULL,
  parallel = 0L
) {
  # Normalize params/events to match rxSolve convention
  if (
    (is.rxEt(params) || rxIs(params, "rx.event") || inherits(params, "rxEtFile")) &&
      !is.rxEt(events)
  ) {
    .tmp <- events
    events <- params
    params <- .tmp
  }
  if (!missing(chunkSize) && !is.null(chunkSize)) {
    .chunkSize <- as.integer(chunkSize)
  } else {
    .chunkSize <- NULL
  }
  if (!is.null(seed)) {
    rxSetSeed(seed)
  }
  .ctl <- rxControl(..., file = tempfile("rxChunk"), chunkSize = .chunkSize, parallel = as.integer(parallel))
  .rxSolveOom(object, params = params, events = events, inits = inits, .ctl = .ctl, .envir = parent.frame())
}
