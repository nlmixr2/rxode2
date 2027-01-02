#' Is the dataset a memory summary?'
#'
#' @param dat data set
#' @return TRUE if the dataset is an \code{rxMemSummary}, FALSE otherwise
#' @noRd
#' @author Matthew L. Fidler
.isRxMemSummary <- function(dat) {
  inherits(dat, "rxMemSummary") ||
    (is.data.frame(dat) &&
      all(c("nobs", "ndoses") %in% names(dat)) &&
      !("evid" %in% names(dat)))
}

#' Create a per-ID event summary for memory estimation
#'
#' @param id   Integer or character vector of subject IDs (optional).
#' @param nobs Integer vector of observation counts per ID.
#' @param ndoses Integer vector of dose event counts per ID.
#' @return A data.frame with class \code{"rxMemSummary"}.
#' @examples
#'
#' # Three subjects with known observation and dose counts
#' rxMemSummary(nobs = c(48L, 96L, 48L), ndoses = c(7L, 14L, 7L))
#'
#' # Explicit subject IDs
#' rxMemSummary(nobs = c(10L, 20L), ndoses = c(5L, 5L), id = c(101L, 102L))
#' @export
#' @family Solver options and performance
rxMemSummary <- function(nobs, ndoses, id = seq_along(nobs)) {
  .ret <- data.frame(id = id, nobs = as.integer(nobs), ndoses = as.integer(ndoses))
  class(.ret) <- c("rxMemSummary", "data.frame")
  .ret
}
#' Summarize data for memory estimation from an event-table dataset
#'
#' It will be sent rxMemSummarizeDat()
#'
#' @param dat data to summarize
#' @return An \code{rxMemSummary} data.frame with columns \code{id}, \code{nobs}, and
#'  \code{ndoses}.
#' @noRd
#' @author Matthew L. Fidler
.rxMemSummarizeDat <- function(dat) {
  evid <- . <- NULL # nolint
  .groups <- attr(dat, "rxHomGroups", exact = TRUE)
  if (is.data.frame(dat) && !is.null(.groups) && "evid" %in% names(dat)) {
    .idCol <- grep("^id$", names(dat), ignore.case = TRUE, value = TRUE)[1]
    if (!is.na(.idCol)) {
      .repIds <- suppressWarnings(as.integer(dat[[.idCol]]))
      if (!anyNA(.repIds)) {
        .ids <- vector("list", 0L)
        .nobs <- vector("list", 0L)
        .ndoses <- vector("list", 0L)
        for (.i in seq_along(.groups)) {
          .groupIds <- .groups[[.i]]
          if (length(.groupIds) == 0L) {
            next
          }
          .rows <- .repIds == .i
          .nobsGroup <- sum(dat$evid[.rows] == 0L, na.rm = TRUE)
          .ndosesGroup <- sum(dat$evid[.rows] != 0L, na.rm = TRUE)
          .ids[[length(.ids) + 1L]] <- .groupIds
          .nobs[[length(.nobs) + 1L]] <- rep.int(.nobsGroup, length(.groupIds))
          .ndoses[[length(.ndoses) + 1L]] <- rep.int(.ndosesGroup, length(.groupIds))
        }
        if (length(.ids) > 0L) {
          return(rxMemSummary(
            id = unlist(.ids, use.names = FALSE),
            nobs = unlist(.nobs, use.names = FALSE),
            ndoses = unlist(.ndoses, use.names = FALSE)
          ))
        }
      }
    }
  }
  if (is.rxEt(dat)) {
    .groups <- .etGetGroups(.rxEtEnv(dat))
    if (length(.groups) == 0L) {
      return(rxMemSummary(nobs = integer(0), ndoses = integer(0), id = integer(0)))
    }
    .ids <- vector("list", length(.groups))
    .nobs <- vector("list", length(.groups))
    .ndoses <- vector("list", length(.groups))
    for (.i in seq_along(.groups)) {
      .g <- .groups[[.i]]
      .ids[[.i]] <- as.integer(.g$ids)
      .nobs[[.i]] <- rep.int(sum(.g$data$evid == 0L, na.rm = TRUE), length(.g$ids))
      .ndoses[[.i]] <- rep.int(sum(.g$data$evid != 0L, na.rm = TRUE), length(.g$ids))
    }
    return(rxMemSummary(
      id = unlist(.ids, use.names = FALSE),
      nobs = unlist(.nobs, use.names = FALSE),
      ndoses = unlist(.ndoses, use.names = FALSE)
    ))
  }
  # only the id column and evid are summarized, so take those two rather than
  # copying every column of the data into a data.table
  .idCol <- grep("^id$", names(dat), ignore.case = TRUE, value = TRUE)[1]
  .evid <- dat[["evid"]]
  if (is.na(.idCol)) {
    .ret <- rxMemSummary(
      nobs = sum(.evid == 0L, na.rm = TRUE),
      ndoses = sum(.evid != 0L, na.rm = TRUE)
    )
  } else {
    .dt <- data.table::data.table(.rxMemSumId = dat[[.idCol]], evid = .evid)
    .agg <- .dt[,
      list(nobs = sum(evid == 0L, na.rm = TRUE), ndoses = sum(evid != 0L, na.rm = TRUE)),
      by = ".rxMemSumId"
    ]
    .ret <- rxMemSummary(id = .agg[[".rxMemSumId"]], nobs = .agg$nobs, ndoses = .agg$ndoses)
  }
  .ret
}

.rxMemSolveLayoutStats <- function(dat, control = NULL, model = NULL) {
  .solveDat <- NULL
  .modelParams <- character(0)
  if (!is.null(model)) {
    .modelParams <- rxModelVars(model)$params
  }
  if (is.rxEt(dat)) {
    .solveInput <- dat
    if (!is.null(control) && !is.null(control$iCov) && length(.etGroups(.rxEtEnv(dat))) > 0L) {
      .groupedSolve <- .etGroupedSolveDataICov(dat, control$iCov, keep = control$keep, modelParams = .modelParams)
      if (!is.null(.groupedSolve)) {
        .solveInput <- .groupedSolve$events
      }
    }
    .solveDat <- .etPrepareSolveEvents(.solveInput, control)
  } else if (is.data.frame(dat) && !is.null(attr(dat, "rxHomGroups", exact = TRUE))) {
    if (!is.null(control) && !is.null(control$iCov)) {
      .groupedSolve <- .etGroupedSolveDataFrameICov(dat, control$iCov, keep = control$keep, modelParams = .modelParams)
      if (!is.null(.groupedSolve)) {
        dat <- .groupedSolve$events
      }
    }
    .solveDat <- .etPrepareGroupedSolveData(dat, control)
  } else if (is.data.frame(dat) && "evid" %in% names(dat)) {
    .solveDat <- .etFixCmtForSolve(dat)
    if (
      nrow(.solveDat) > 0L &&
        all(.solveDat$evid != 0L, na.rm = TRUE) &&
        !is.null(control) &&
        any(vapply(control[c("from", "to", "by", "length.out")], Negate(is.null), logical(1)))
    ) {
      .solveDat <- .etAddSolveObsRows(.solveDat, .etSolveObsTimes(.solveDat, control))
    }
  }
  if (is.null(.solveDat)) {
    return(NULL)
  }
  .solveNallTotal <- nrow(.solveDat)
  if (.solveNallTotal == 0L) {
    return(list(nallTotal = 0L, maxAllTimes = 0L))
  }
  .solveMaxAllTimes <- if ("id" %in% names(.solveDat)) {
    max(tabulate(match(.solveDat$id, unique(.solveDat$id))))
  } else {
    .solveNallTotal
  }
  list(
    nallTotal = as.integer(.solveNallTotal),
    maxAllTimes = as.integer(.solveMaxAllTimes)
  )
}

.rxMemResolveInput <- function(dat, control = NULL) {
  if (inherits(dat, "rxSolve")) {
    .env <- attr(class(dat), ".rxode2.env", exact = TRUE)
    if (is.environment(.env) && exists(".args.events", envir = .env, inherits = FALSE)) {
      .events <- get(".args.events", envir = .env, inherits = FALSE)
      if (is.null(control) && exists(".args", envir = .env, inherits = FALSE)) {
        control <- get(".args", envir = .env, inherits = FALSE)
      }
      return(list(dat = .events, control = control))
    }
  }
  if (is.character(dat) && length(dat) == 1L && .rxIsSerializedSolvePath(dat)) {
    .bundle <- .rxReadStateBundle(dat)
    if (is.null(.bundle$events)) {
      stop(sprintf("Serialized solve '%s' does not contain event data for memory estimation", dat), call. = FALSE)
    }
    return(list(dat = .bundle$events, control = control))
  }
  if (is.list(dat) && !is.data.frame(dat) && !is.null(dat$events)) {
    return(list(dat = dat$events, control = control))
  }
  list(dat = dat, control = control)
}
#' Extract model dimensions from model variables
#'
#'
#' @param model model variables to extract dimensions from
#'
#' @return A list with elements \code{neq}, \code{stateSize},
#'   \code{nlhs}, \code{npars}, \code{extraCmt}, \code{linB},
#'   \code{nMtime}, \code{nLlik}, and \code{nIndSim}. All are used to
#'   calculate memory useage.
#' @noRd
#' @author Matthew L. Fidler
.rxMemExtractModel <- function(model) {
  .mv <- rxModelVars(model)
  .flags <- .mv[["flags"]]
  .adj <- .rxMemAdjDims(.mv)

  list(
    neq = length(.mv[["state"]]),
    stateSize = length(.mv[["state"]]),
    nlhs = length(.mv[["lhs"]]),
    npars = length(.mv[["params"]]),
    extraCmt = as.integer(.mv[["extraCmt"]]),
    linB = as.integer(.flags["linB"]),
    nMtime = as.integer(.mv[["nMtime"]]),
    nLlik = as.integer(.flags["nLlik"]),
    nIndSim = as.integer(.flags["nIndSim"]),
    # models compiled before #1726 have no subjConst flag
    nSubjConst = if (is.na(.flags["subjConst"])) {
      0L
    } else {
      as.integer(.flags["subjConst"])
    },
    doIndLin = .rxMemDoIndLin(.mv),
    nDelayState = .rxMemNDelayState(.mv),
    # op->indOwnAlloc defaults to this parser flag (src/rxData.cpp), so the
    # MODEL decides it unless the control says otherwise
    indOwnAlloc = as.integer(.flags["evid_"]),
    # a model calling the random-draw functions (src/parseFunsRandom.h)
    draws = isTRUE(as.integer(.flags["thread"]) == 2L),
    jointDraws = any(grepl("rxT(norm|t)Ar[(]", .mv[["model"]])),
    # crossTime()/crossValue() call sites (none in models parsed before them)
    nCross = if (is.na(.flags["nCross"])) 0L else as.integer(.flags["nCross"]),
    adjNbase = .adj[1],
    adjNp = .adj[2]
  )
}

#' Base states and sensitivity parameters of an adjoint expansion
#'
#' Mirrors `op->adjNbase`/`op->adjNp` in `src/rxData.cpp`: the
#' `rx__adjFX_*` lhs are the `nBase x nBase` Jacobian and the `rx__adjFP_*`
#' lhs the `nBase x np` parameter Jacobian.
#'
#' @param mv `rxModelVars()` of the model.
#' @return Integer `c(nBase, np)`; zeros for a model without an adjoint
#'   expansion.
#' @noRd
#' @author Matthew L. Fidler
.rxMemAdjDims <- function(mv) {
  .lhs <- mv[["lhs"]]
  .nBase <- as.integer(round(sqrt(sum(startsWith(.lhs, "rx__adjFX_")))))
  .nFp <- sum(startsWith(.lhs, "rx__adjFP_"))
  if (.nBase <= 0L || .nFp <= 0L) {
    return(c(0L, 0L))
  }
  c(.nBase, as.integer(.nFp %/% .nBase))
}
#' Whether a solve keeps the states an alag() was read with
#'
#' Mirrors `lagStateKeep()` in `inst/include/rxode2parseGetTime.h`: a
#' sensitivity model (with `rx__sens_` states, or the `rx_as_` ones of an
#' adjoint) whose `alag()` reads a state (`needSortAlagState`).
#'
#' @param mv `rxModelVars()` of the model.
#' @return `TRUE` or `FALSE`
#' @noRd
.rxMemKeepsLagState <- function(mv) {
  (length(mv[["sens"]]) > 0L || any(startsWith(mv[["state"]], "rx_as_"))) &&
    isTRUE(bitwAnd(as.integer(mv[["needSort"]]), 32L) != 0L)
}

#' How many ODE states delay() looks back on
#'
#' Mirrors the `op->nDelayState` build in `src/rxData.cpp`: the states carrying
#' the `propDelay` bit in `stateProp`, falling back to every state when
#' `hasDelay` is set but no state carried the bit.
#'
#' @param mv `rxModelVars()` of the model.
#' @return Number of dense-history columns; 0 for a model without `delay()`.
#' @noRd
#' @author Matthew L. Fidler
.rxMemNDelayState <- function(mv) {
  if (!isTRUE(as.integer(mv[["flags"]]["hasDelay"]) > 0L)) {
    return(0L)
  }
  .sp <- mv[["stateProp"]]
  if (length(.sp) == 0L) {
    return(0L)
  }
  .n <- sum(bitwAnd(as.integer(.sp), 262144L) != 0L) # propDelay, src/tran.h
  if (.n == 0L) length(.sp) else as.integer(.n)
}
#' Which matrix-exponential driver a model will run under
#'
#' Mirrors the `op$doIndLin` assignment in `src/rxData.cpp`, because what
#' `method="indLin"` costs depends entirely on which of the four it is: a pure
#' matrix exponential holds one rate matrix, while true inductive linearization
#' iterates and carries a Jacobian, `P(h)` and its inverse as well.
#'
#' @param mv `rxModelVars()` of the model.
#' @return 0 (not a `matExp()` model), 1 (pure matrix exponential), 2 (plus a
#'   state-free `indLin()` forcing), 3 or 4 (true inductive linearization,
#'   without and with a separate inhomogeneous term).
#' @noRd
#' @author Matthew L. Fidler
.rxMemDoIndLin <- function(mv) {
  .il <- mv[["indLin"]]
  if (length(.il) != 4L) {
    return(0L)
  }
  .hasF <- !is.null(.il[[2L]])
  if (isTRUE(as.logical(.il[[3L]]))) {
    if (.hasF) 4L else 3L
  } else {
    if (.hasF) 2L else 1L
  }
}
#' Whether event data have a modeled `rate()`/`dur()` dose
#'
#' Mirrors `rxModeledDoseRecords()` in `src/rxData.cpp` for data not yet
#' translated: a -1/-2 in `rate` or `dur`, or a classic evid with the modeled
#' rate (9) or duration (8) flag.
#'
#' @param dat Event data with an `evid` column.
#' @return `TRUE` or `FALSE`
#' @noRd
.rxMemHasModeledDose <- function(dat) {
  if (is.rxEt(dat)) {
    # a large event table is an empty shell: its records are in the groups
    for (.g in .etGetGroups(.rxEtEnv(dat))) {
      if (.rxMemHasModeledDose(as.data.frame(.g$data))) {
        return(TRUE)
      }
    }
    return(FALSE)
  }
  for (.col in which(tolower(names(dat)) %in% c("rate", "dur"))) {
    # unclass(): an rxRateDur or rxEvid column matches as text
    .x <- unclass(dat[[.col]])
    if (any(.x == -1 | .x == -2, na.rm = TRUE)) {
      return(TRUE)
    }
  }
  .evid <- unclass(dat[["evid"]])
  if (!is.numeric(.evid)) {
    return(FALSE)
  }
  # only a hand-encoded internal evid carries a modeled rate or duration, and
  # ordinary data has none, so test for one before decoding: the decode builds
  # a record-length temporary per operation and hashes one of them for %in%
  if (!any(.evid >= 100, na.rm = TRUE)) {
    return(FALSE)
  }
  .rateI <- (.evid[!is.na(.evid) & .evid >= 100] %/% 10000) %% 10
  any(.rateI == 8 | .rateI == 9)
}

#' Whether a model splits a bolus into a modeled infusion
#'
#' @param model Model given to `rxMemoryEstimate()`, or `NULL`.
#' @return `TRUE` with `splitInfusionBolus()` or `splitBolusInfusion()`
#' @noRd
.rxMemSplitsModeled <- function(model) {
  if (is.null(model)) {
    return(FALSE)
  }
  .mv <- rxModelVars(model)
  any(c(.mv[["splitInfusionBolus"]], .mv[["splitBolusInfusion"]]) > 0)
}

#' Own dose and time records a solve allocates
#'
#' Mirrors `rxOwnRecordsAlloc()` in `src/rxData.cpp`: only data with a modeled
#' `rate()`/`dur()` dose get them, one block per simulation after the first and
#' one for the first when its subjects share records (`et(id=)` groups, or
#' `nSub` copies).
#'
#' @param dat Data given to `rxMemoryEstimate()`.
#' @param indOwnAlloc 1 when every individual has its own arrays anyway.
#' @param nsim Number of simulations.
#' @param nSubCopies Whether `rxControl(nSub=)` copies the subjects.
#' @param blockN Records of one simulation plus a guard slot per subject.
#' @param splitModeled Whether the model turns boluses into modeled infusions.
#' @return Number of records; -1 when `dat` does not show the doses (an
#'   `rxMemSummary()`), for `nsim - 1` blocks.
#' @noRd
#' @author Matthew L. Fidler
.rxMemOwnRecords <- function(dat, indOwnAlloc, nsim, nSubCopies, blockN, splitModeled = FALSE) {
  if (indOwnAlloc) {
    return(0)
  }
  if (.isRxMemSummary(dat)) {
    return(-1)
  }
  if (!splitModeled && !.rxMemHasModeledDose(dat)) {
    return(0)
  }
  .grouped <- !is.null(attr(dat, "rxHomGroups", exact = TRUE)) ||
    (is.rxEt(dat) && any(lengths(lapply(.etGroups(.rxEtEnv(dat)), `[[`, "ids")) > 1L))
  (nsim - 1 + (.grouped || nSubCopies)) * blockN
}

#' Extract memory-relevant options from an rxControl object
#'
#' @param ctrl An \code{rxControl} object.
#' @return A list with \code{cores}, \code{nsim}, \code{neta}, \code{neps},
#'   \code{nLlikAlloc}, and \code{nSubEff} (effective subject count;
#'   0 means use the data-derived count).
#' @noRd
#' @author Matthew L. Fidler
.rxMemExtractControl <- function(ctrl) {
  .cores <- as.integer(ctrl$cores)
  if (.cores <= 0L) {
    .cores <- getRxThreads()
  }
  .nsim <- if (is.null(ctrl$nsim)) 1L else as.integer(ctrl$nsim)
  .neta <- if (is.matrix(ctrl$omega)) nrow(ctrl$omega) else 0L
  .neps <- if (is.matrix(ctrl$sigma)) nrow(ctrl$sigma) else 0L
  .nSub <- if (is.null(ctrl$nSub)) 1L else as.integer(ctrl$nSub)
  .nStud <- if (is.null(ctrl$nStud)) 1L else as.integer(ctrl$nStud)
  .stiff <- if (is.null(ctrl$method)) NA_integer_ else as.integer(ctrl$method)
  # the stiff secondary of a composite ("dop853+ros4"), 0 for none
  .stiff2 <- if (is.null(ctrl$stiff2)) 0L else as.integer(ctrl$stiff2)
  # rxControl() stores -1 for "not set"; rxSolve() then takes the model's flag
  .indOwn <- if (is.null(ctrl[["indOwnAlloc"]])) NA_integer_ else as.integer(ctrl[["indOwnAlloc"]])
  if (!is.na(.indOwn) && .indOwn < 0L) {
    .indOwn <- NA_integer_
  }
  list(
    cores = .cores,
    indOwnAlloc = .indOwn,
    sample = as.integer(!is.null(ctrl[["resample"]])),
    nsim = .nsim,
    neta = as.integer(.neta),
    neps = as.integer(.neps),
    nLlikAlloc = ctrl$nLlikAlloc,
    nSub = .nSub,
    nStud = .nStud,
    stiff = .stiff,
    stiff2 = .stiff2
  )
}
#' Detect total physical RAM in bytes
#'
#' @return Numeric bytes of total RAM, or \code{NA_real_} if unavailable.
#' @noRd
#' @author Matthew L. Fidler
.getRamBytes <- function() {
  .ram <- tryCatch(.Call(`_rxode2_rxRamBytes_`)[["total"]], error = function(e) NA_real_)
  if (!is.na(.ram) && .ram > 0) {
    return(.ram)
  }
  NA_real_
}

#' Reported components that are already part of another component
#'
#' \code{gsolve_n0} is the ODE state output matrix, which
#' \code{rxFillMemLayout()} adds INTO \code{gsolve_total}; it is reported
#' because it is normally the single largest piece of the solve, but summing it
#' alongside \code{gsolve} would double-count it.  \code{total} therefore
#' means "bytes actually allocated", not "sum of everything printed".
#'
#' Names are the sub-item; values are the parent component they belong to.
#' @noRd
#' @author Matthew L. Fidler
.rxMemSubItems <- c(gsolve_n0 = "gsolve")

.rxMemEstimateOutputData <- function(dat, summary, control, neq, nlhs, ncov, nsim, nsub, nobsTotal, nallTotal) {
  .addCov <- TRUE
  .addDosing <- FALSE
  .subsetNonmem <- TRUE
  .returnType <- "rxSolve"
  .nkeep <- 0L
  .ncov0 <- 0L
  .hasEvid2 <- FALSE
  .ptrBytes <- .Machine$sizeof.pointer

  if (!is.null(control)) {
    if (!is.null(control$addCov)) {
      .addCov <- isTRUE(control$addCov)
    }
    if ("addDosing" %in% names(control)) {
      .addDosing <- control$addDosing
    }
    if (!is.null(control$subsetNonmem)) {
      .subsetNonmem <- isTRUE(control$subsetNonmem)
    }
    if (!is.null(control$returnType) && length(control$returnType) > 0L) {
      .returnType <- control$returnType[[1L]]
    }
    if (!is.null(control$keep)) {
      .nkeep <- length(control$keep)
    }
    if (!is.null(control$iCov)) {
      .ncov0 <- ncol(control$iCov)
    }
  }

  if (is.data.frame(dat) && "evid" %in% names(dat)) {
    .hasEvid2 <- any(dat$evid == 2L, na.rm = TRUE)
  }

  .doDose0 <- 0L
  if (is.null(.addDosing)) {
    .doDose0 <- -1L
  } else if (length(.addDosing) > 0L && isTRUE(is.na(.addDosing[[1L]]))) {
    .doDose0 <- 1L
  } else if (length(.addDosing) > 0L && isTRUE(.addDosing[[1L]])) {
    .doDose0 <- if (.subsetNonmem) 3L else 2L
  }

  .doDose <- as.integer(.doDose0 > 0L)
  .nmevid <- as.integer(.doDose0 %in% c(2L, 3L))
  .doTBS <- as.integer(identical(.returnType, "data.frame.TBS"))
  .nidCols <- as.integer(nsub > 1L) + as.integer(nsim > 1L)
  .nevid2col <- as.integer(.doDose0 == 0L && .hasEvid2)

  .nr <- if (.doDose0 > 0L) {
    nallTotal * nsim
  } else {
    nobsTotal * nsim
  }

  .nIntCols <- .nidCols + .nevid2col + .doDose + 2L * .nmevid
  .nDblCols <- 1L +
    as.integer(neq) +
    as.integer(nlhs) +
    .doDose +
    3L * .nmevid +
    .doTBS * 4L +
    as.integer(.addCov) * (as.integer(ncov) + .ncov0)

  .keepBytes <- 0
  if (.nkeep > 0L) {
    .keepNames <- control$keep
    .keepBytes <- sum(vapply(
      .keepNames,
      function(.nm) {
        if (!is.data.frame(dat) || !(.nm %in% names(dat))) {
          return(.nr * 8)
        }
        .col <- dat[[.nm]]
        if (is.character(.col)) {
          .nr * .ptrBytes
        } else if (is.logical(.col) || is.factor(.col) || is.integer(.col)) {
          .nr * 4
        } else {
          .nr * 8
        }
      },
      numeric(1)
    ))
  }

  .dataBytes <- .nr * (.nIntCols * 4 + .nDblCols * 8) + .keepBytes
  .listBytes <- (.nIntCols + .nDblCols + .nkeep) * .ptrBytes * 2

  .dataBytes + .listBytes
}

#' Detect currently available memory for allocation in bytes
#'
#' Uses the allocator preflight estimate (\code{rxAvailableMemoryBytes()}),
#' which may exceed physical RAM (page file on Windows, swap on Linux).
#'
#' @return Numeric bytes of available memory, or \code{NA_real_} if
#'   unavailable.
#' @noRd
#' @author Matthew L. Fidler
.getFreeRamBytes <- function() {
  .free <- tryCatch(.Call(`_rxode2_rxRamBytes_`)[["free"]], error = function(e) NA_real_)
  if (!is.na(.free) && .free > 0) {
    return(.free)
  }
  NA_real_
}

#' Estimate memory required by rxSolve() for a given dataset and model
#'
#' Accepts either a pre-summarized per-ID table (an \code{\link{rxMemSummary}}
#' or any data.frame with \code{nobs} and \code{ndoses} columns) or a full
#' event-table data.frame with an \code{evid} column.  Model dimensions can
#' be supplied via a compiled rxode2 model object or overridden individually.
#'
#' The byte counts are computed by \code{rxMemoryComponents_()} which calls
#' the same \code{rxFillMemLayout()} used by the real allocator, so any
#' change to the allocation formulas propagates here automatically.
#'
#' @param dat A \code{\link{rxMemSummary}}, a data.frame with
#'   \code{nobs}/\code{ndoses} columns, or a full event-table
#'   data.frame with an \code{evid} column. This can also be a
#'   serialized solve state file path, a solve state bundle list
#'   containing an \code{events} element, or an \code{rxSolve}
#'   object (using its stored solve events).
#' @param model Optional rxode2 model object.  When supplied,
#'   \code{neq}, \code{nlhs}, \code{npars}, \code{extraCmt},
#'   \code{linB}, \code{nMtime}, \code{nLlik}, and \code{nIndSim} are
#'   extracted automatically.
#' @param control Optional \code{\link{rxControl}} object.  When
#'   supplied, \code{cores}, \code{nsim}, \code{neta} (from
#'   \code{omega}), \code{neps} (from \code{sigma}), and \code{nLlik}
#'   (adjusted by \code{nLlikAlloc}) are overridden automatically.
#' @param neq Number of ODE states.
#' @param stateSize Effective \code{state.size()} seen by the solver.
#'   Equals \code{neq} for pure ODE models; may differ for linCmt-only
#'   models.  Defaults to \code{neq}.
#' @param nlhs Number of LHS (calculated) output variables.
#' @param npars Number of model parameters (drives \code{gpars} size).
#' @param neta Number of random effects (etas).
#' @param neps Number of residual-error levels (epsilons).
#' @param ncov Number of time-varying covariates.
#' @param nsim Number of simulations.  \code{nStud} from \code{control} is
#'   the replicate count, so it lands here rather than in the subject count.
#' @param cores Number of parallel OMP threads.
#' @param nMtime Number of model measurement times.
#' @param extraCmt Extra compartments (0, 1 = depot, 2 =
#'   depot+central).
#' @param linB \code{TRUE}/\code{1} if using a linear-compartment
#'   model.
#' @param nLlik Number of log-likelihood terms (FOCEi use).
#' @param nIndSim Per-individual simulation count.  Defaults to
#'   \code{neta + neps} when not supplied explicitly.
#' @param numLinSens Number of linear sensitivity parameters (FOCEi +
#'   linCmt).
#' @param numLin Number of linear compartment terms (FOCEi + linCmt).
#' @param stiff Solving method as an integer (\code{\link{odeMethodToInt}});
#'   only \code{3} (\code{"indLin"}) and \code{13} (\code{"ros4"}, also as
#'   the stiff secondary \code{control} gives) allocate anything extra.  Taken from
#'   \code{control} when given, and overridden to \code{3} for any
#'   \code{matExp()} model, since \code{rxSolve()} force-selects that method
#'   for one whatever the control says.
#' @param indOwnAlloc \code{TRUE}/\code{1} when every individual gets its
#'   own event and solve arrays rather than pointing into the global
#'   buffers.  These are allocated on top of \code{gsolve}, so they are real
#'   extra memory.  Taken from the model's \code{evid_} flag when \code{model}
#'   is given, and overridden by \code{control$indOwnAlloc} when that is set.
#' @param nDelayState Number of ODE states \code{delay()} looks back on.
#'   Drives the per-individual dense-history buffer, which grows by doubling
#'   inside the solve, so it is charged as a documented bound rather than an
#'   exact mirror.  Taken from \code{model} when given.
#' @param doIndLin Which matrix-exponential driver runs: \code{0} not a
#'   \code{matExp()} model, \code{1} pure matrix exponential, \code{2} plus a
#'   state-free \code{indLin()} forcing, \code{3}/\code{4} true inductive
#'   linearization.  Taken from \code{model} when given.  These cost very
#'   different amounts, so it is worth getting right.
#' @return A named list of class \code{"rxMemoryEstimate"} whose
#'   elements are raw byte counts plus \code{outputData},
#'   \code{ramBytes}, \code{freeRamBytes}, \code{total},
#'   \code{sizeofInd}, and \code{rxLlikSaveSize}.  \code{total} is the
#'   number of bytes actually allocated, so it excludes \code{gsolve_n0}
#'   (the ODE state output matrix), which is reported separately but is
#'   already part of \code{gsolve}.
#' @export
#'
#' @examples
#'
#' \donttest{
#'
#' mod <- rxode2::rxode2({
#'   d/dt(depot)  <- -ka * depot
#'   d/dt(center) <- ka * depot - cl / v * center
#'   cp           <- center / v
#' })
#'
#' ev <- rxode2::et(amt = 100, ii = 24, until = 168) |>
#'   rxode2::et(seq(0, 168, by = 1))
#'
#' # Basic estimate from event table and model
#' rxMemoryEstimate(as.data.frame(ev), model = mod)
#'
#' # With rxControl: population simulation with omega and 4 cores
#' ctrl <- rxode2::rxControl(
#'   cores = 4L,
#'   omega = lotri::lotri(eta.ka ~ 0.09, eta.cl ~ 0.04)
#' )
#' rxMemoryEstimate(as.data.frame(ev), model = mod, control = ctrl)
#'
#' }
#' @family Solver options and performance
rxMemoryEstimate <- function(
  dat,
  model = NULL,
  control = NULL,
  neq = 1L,
  stateSize = neq,
  nlhs = 0L,
  npars = neq,
  neta = 0L,
  neps = 0L,
  ncov = 0L,
  nsim = 1L,
  cores = 1L,
  nMtime = 0L,
  extraCmt = 0L,
  linB = FALSE,
  nLlik = 0L,
  nIndSim = NULL,
  numLinSens = 0L,
  numLin = 0L,
  stiff = NA_integer_,
  doIndLin = 0L,
  indOwnAlloc = 0L,
  nDelayState = 0L
) {
  .resolved <- .rxMemResolveInput(dat, control)
  dat <- .resolved$dat
  control <- .resolved$control
  if (.isRxMemSummary(dat)) {
    .summary <- dat
    if (!inherits(.summary, "rxMemSummary")) {
      class(.summary) <- c("rxMemSummary", "data.frame")
    }
  } else if (is.data.frame(dat) && "evid" %in% names(dat)) {
    .summary <- .rxMemSummarizeDat(dat)
  } else {
    stop(
      "'dat' must be an rxMemSummary, a data.frame with 'nobs'/'ndoses' ",
      "columns, or a data.frame with an 'evid' column"
    )
  }

  if (!is.null(model)) {
    .mi <- .rxMemExtractModel(model)
    neq <- .mi$neq
    stateSize <- .mi$stateSize
    nlhs <- .mi$nlhs
    npars <- .mi$npars
    extraCmt <- .mi$extraCmt
    linB <- .mi$linB
    nMtime <- .mi$nMtime
    nLlik <- .mi$nLlik
    doIndLin <- .mi$doIndLin
    indOwnAlloc <- .mi$indOwnAlloc
    nDelayState <- .mi$nDelayState
    if (is.null(nIndSim)) nIndSim <- .mi$nIndSim
  }

  .ci <- NULL
  .sample <- 0L
  if (!is.null(control)) {
    .ci <- .rxMemExtractControl(control)
    cores <- .ci$cores
    nsim <- .ci$nsim
    if (.ci$neta > 0L) {
      neta <- .ci$neta
    }
    if (.ci$neps > 0L) {
      neps <- .ci$neps
    }
    if (!is.null(.ci$nLlikAlloc)) {
      nLlik <- max(nLlik, as.integer(.ci$nLlikAlloc))
    }
    if (!is.na(.ci$stiff)) {
      stiff <- .ci$stiff
    }
    if (!is.na(.ci$indOwnAlloc)) {
      indOwnAlloc <- .ci$indOwnAlloc
    }
    .sample <- .ci$sample
  }
  # A GPU method allocates per slot on top of the rest
  # (rxMemoryGpuComponents_()), and its solve runs with op->cores set to the
  # batch, which every per-thread component scales with
  .gpuMem <- NULL
  if (!is.null(control) && !is.null(model)) {
    .gpuMem <- tryCatch(
      {
        .gpuObj <- if (inherits(model, "rxUi")) model$simulationModel else model
        ## the subjects solved: nSub replaces the data's, nStud replicates them
        .gpuN <- nrow(.summary) * max(1, nsim)
        if (!is.null(.ci) && (.ci$nSub > 1L || .ci$nStud > 1L)) {
          .gpuN <- (if (.ci$nSub > 1L) .ci$nSub else nrow(.summary)) *
            (if (.ci$nStud > 1L) .ci$nStud else max(1, nsim))
        }
        .rxGpuSolveMem(.gpuObj, control, max(1, .gpuN))
      },
      error = function(e) NULL
    )
    if (!is.null(.gpuMem)) {
      cores <- max(as.integer(cores), attr(.gpuMem, "batch"), attr(.gpuMem, "threads"))
    }
  }
  indOwnAlloc <- as.integer(isTRUE(as.logical(indOwnAlloc)))
  if (cores <= 0L) {
    cores <- 1L
  }
  # `rxSolve()` force-selects method 3 for any matExp() model whatever the
  # caller asked for (rxSolve.default), so the MODEL settles this, not the
  # control -- a `matExp()` model with `method="liblsoda"` still solves, and
  # still allocates, as indLin.
  if (doIndLin > 0L) {
    stiff <- 3L
  } else if (is.na(stiff)) {
    stiff <- -1L
  }
  # `method="indLin"` on an ODE model: rxSolve() rewrites it with rxToIndLin()
  # before it gets here, so this only fires when rxMemoryEstimate() is called
  # directly on the unconverted model.  Cost it as the iterating driver -- that
  # is what a converted nonlinear model runs, and guessing low is the failure
  # mode this estimate exists to avoid.
  if (stiff == 3L && doIndLin == 0L) {
    doIndLin <- 3L
  }
  if (is.null(nIndSim)) {
    nIndSim <- neta + neps
  }

  # doubles throughout: integer `sum()` returns NA past 2^31, and a solve big
  # enough to overflow it is exactly the one this estimate exists to size
  .nallVec <- as.numeric(.summary$nobs) + as.numeric(.summary$ndoses)
  .nsub <- nrow(.summary)
  .nobsTotal <- sum(as.numeric(.summary$nobs))
  .nallTotal <- sum(.nallVec)
  # dose share of the events, so the dose count follows whatever rescaling the
  # solve-layout / nSub / nStud branches below do to the event count
  .doseFrac <- if (.nallTotal > 0) sum(as.numeric(.summary$ndoses)) / .nallTotal else 0
  .maxAllTimes <- max(.nallVec)
  .solveStats <- .rxMemSolveLayoutStats(dat, control, model)
  .solveNallTotal <- .nallTotal
  .solveMaxAllTimes <- .maxAllTimes

  # `nsub` and `nsim` mean to the ALLOCATOR what they mean in rxData.cpp:
  # `nsub` is the subjects of ONE simulation and `nsim` is how many times that
  # block is replicated (rx->nsim = nPopPar / rx->nsub), so `nall` is the
  # events of one simulation too.  nStud is the replicate count, so it belongs
  # in `nsim`; nSub replaces the data's subject count within a simulation.
  # `.nsub` stays the TOTAL individual count, which is what `effectiveSubs`
  # reports and what `.rxOomChunkSize()` divides by.
  .nsubPerSim <- .nsub
  if (!is.null(.ci) && (.ci$nSub > 1L || .ci$nStud > 1L)) {
    .subPerStudy <- if (.ci$nSub > 1L) .ci$nSub else .nsub
    .meanObsTimes <- .nobsTotal / .nsub
    .meanAllTimes <- .nallTotal / .nsub
    .nsubPerSim <- .subPerStudy
    nsim <- .ci$nStud
    .nsub <- .subPerStudy * .ci$nStud
    # per-simulation totals: the components multiply these back up by `nsim`
    .nobsTotal <- .meanObsTimes * .nsubPerSim
    .nallTotal <- .meanAllTimes * .nsubPerSim
    .solveNallTotal <- .nallTotal
    .solveMaxAllTimes <- .maxAllTimes
  } else if (!is.null(.solveStats)) {
    .solveNallTotal <- .solveStats$nallTotal
    .solveMaxAllTimes <- .solveStats$maxAllTimes
  }

  .raw <- rxMemoryComponents_(
    neq = as.integer(neq),
    stateSize = as.integer(stateSize),
    nlhs = as.integer(nlhs),
    npars = as.integer(npars),
    neta = as.integer(neta),
    neps = as.integer(neps),
    ncov = as.integer(ncov),
    nsim = as.integer(nsim),
    cores = as.integer(cores),
    nMtime = as.integer(nMtime),
    extraCmt = as.integer(extraCmt),
    linB = as.integer(linB),
    nLlik = as.integer(nLlik),
    nIndSim = as.integer(nIndSim),
    numLinSens = as.integer(numLinSens),
    numLin = as.integer(numLin),
    nsub = as.integer(.nsubPerSim),
    nallTotal = as.double(.solveNallTotal),
    ndosesTotal = as.double(.doseFrac * .solveNallTotal),
    maxAllTimes = as.double(.solveMaxAllTimes),
    stiff = as.integer(stiff),
    doIndLin = as.integer(doIndLin),
    indOwnAlloc = as.integer(indOwnAlloc),
    sample = as.integer(.sample),
    nDelayState = as.integer(nDelayState)
  )

  .meta <- c("sizeofInd", "rxLlikSaveSize")
  .sizes <- .raw[!names(.raw) %in% .meta]
  .own <- .rxMemOwnRecords(
    dat,
    indOwnAlloc,
    nsim,
    !is.null(.ci) && .ci$nSub > 1L,
    # the solve layout holds a group once: every subject's records, and those rxSolve() adds
    .nallTotal + .nsubPerSim * (1 + max(0, .solveMaxAllTimes - max(0, .maxAllTimes))),
    .rxMemSplitsModeled(model)
  )
  if (.own >= 0) {
    .sizes[["gall_timesS"]] <- 2 * .own * 8
  }
  # an adjoint expansion's backward-work arena, one slice per thread
  # (a companion-only expansion has no dense rx__adjFX_ lhs: its layout comes from the companion)
  # (method 0: the layout alone, whichever one-step method the solve then registers its companion for)
  .adjCo <- if (!is.null(model) && .mi$adjNp == 0L) {
    rxMemoryAdjCompanion_(rxModelVars(model), 0L)
  } else {
    c(0, 0, 0)
  }
  if (!is.null(model) && (.mi$adjNp > 0L || .adjCo[2] > 0)) {
    .sizes <- c(
      .sizes,
      rxMemoryAdjointComponents_(
        as.integer(neq),
        if (.adjCo[2] > 0) as.integer(.adjCo[1]) else .mi$adjNbase,
        if (.adjCo[2] > 0) as.integer(.adjCo[2]) else .mi$adjNp,
        as.integer(cores),
        as.double(.solveMaxAllTimes),
        as.double(.adjCo[3])
      )
    )
  }
  # ros4's per-thread stepper scratch, as the method or a composite's stiff
  # secondary ("dop853+ros4")
  # ros4s (213) runs that stepper for its own steps, over the states and nBase
  # more sensitivities, with the neq x neq Jacobian it copies them from
  .method2 <- c(stiff, if (is.null(.ci)) NA_integer_ else .ci$stiff2)
  if (any(.method2 == 213L, na.rm = TRUE)) {
    .nb <- if (is.null(model)) {
      0
    } else if (.adjCo[2] > 0) {
      .adjCo[1]
    } else {
      .mi$adjNbase
    }
    .sizes <- c(
      .sizes,
      rxMemoryRos4Components_(as.integer(neq + .nb), as.integer(cores)) +
        max(1, cores) * 8 * (as.numeric(neq)^2 + 2 * as.numeric(neq + .nb))
    )
  } else if (any(.method2 == 13L, na.rm = TRUE)) {
    .sizes <- c(.sizes, rxMemoryRos4Components_(as.integer(neq), as.integer(cores)))
  }
  # the block system of a forward-sensitivity model, for every implicit method
  .nSens <- if (is.null(model)) 0L else length(rxModelVars(model)$sens)
  if (.nSens > 0L && .nSens < neq && (rxIsImplicit(stiff) || (!is.null(.ci) && rxIsImplicit(.ci$stiff2)))) {
    .sizes <- c(
      .sizes,
      rxMemorySensBlkComponents_(as.integer(neq), as.integer(neq - .nSens), as.integer(cores))
    )
  }
  # spline/pchip covariate knot buffers (src/approx.cpp)
  .covInterp <- if (is.null(control)) NULL else control$covsInterpolation
  if (
    ncov > 0L &&
      length(.covInterp) == 1L &&
      (.covInterp %in% c(4L, 5L) || .covInterp %in% c("spline", "pchip"))
  ) {
    .sizes <- c(
      .sizes,
      rxMemorySplineCovComponents_(as.integer(ncov), as.double(.solveNallTotal))
    )
  }
  # the subject-level values at the end of gsolve and their int headers and
  # parameter kinds at the end of gon (#1726)
  if (!is.null(model)) {
    .sizes <- c(
      .sizes,
      rxMemorySubjConstComponents_(.mi$nSubjConst, as.integer(cores), as.integer(.mi$npars))
    )
  }
  # each subject's solve-pass random draws (#1812)
  if (!is.null(model) && .mi$draws) {
    .sizes <- c(
      .sizes,
      rxMemoryDrawTapeComponents_(as.integer(.nsubPerSim), as.integer(nsim), as.double(.solveNallTotal))
    )
  }
  if (!is.null(model) && .mi$jointDraws) {
    .sizes <- c(.sizes, rxMemoryJointDrawComponents_(as.double(.solveMaxAllTimes), as.integer(cores)))
  }
  # each subject's crossTime()/crossValue() state (src/cross.cpp)
  if (!is.null(model) && .mi$nCross > 0L) {
    .sizes <- c(
      .sizes,
      rxMemoryCrossComponents_(as.integer(.nsubPerSim), as.integer(nsim), .mi$nCross)
    )
  }
  # each simulated subject's tte() record copies (src/tte.cpp), when configured
  .tte <- rxMemoryTteComponents_(as.integer(.nsubPerSim), as.integer(nsim), as.double(.solveNallTotal))
  if (.tte[["tteRecords"]] > 0) {
    .sizes <- c(.sizes, .tte)
  }
  # each subject's per-record lhs rows (rxLhsStoreSet(), slot 147), when on
  .lhsStore <- rxMemoryLhsStoreComponents_(as.integer(.nsubPerSim), as.integer(nsim), as.double(.solveNallTotal))
  if (.lhsStore[["lhsStore"]] > 0) {
    .sizes <- c(.sizes, .lhsStore)
  }
  # the states an alag() was read with, for its event sensitivities
  if (!is.null(model) && .rxMemKeepsLagState(rxModelVars(model))) {
    .sizes <- c(
      .sizes,
      rxMemoryLagStateComponents_(
        as.double(.nsubPerSim) * nsim,
        as.double(.doseFrac * .solveNallTotal) * nsim,
        as.integer(neq)
      )
    )
  }
  .outputData <- .rxMemEstimateOutputData(
    dat = dat,
    summary = .summary,
    control = control,
    neq = neq,
    nlhs = nlhs,
    ncov = ncov,
    nsim = nsim,
    nsub = .nsub,
    nobsTotal = .nobsTotal,
    nallTotal = .nallTotal
  )
  .sizes <- c(.sizes, outputData = .outputData)
  if (!is.null(.gpuMem)) {
    # device buffers are not host RAM: reported, never in the total
    .sizes <- c(.sizes, .gpuMem[setdiff(names(.gpuMem), "gpuDevice")])
  }
  .wrapped <- lapply(.sizes, function(bytes) {
    structure(bytes, class = "rxRawBytes")
  })
  # Sub-items (see `.rxMemSubItems`) are still reported, but they are pieces of
  # a component that is already in the sum, so they are left out of it.
  .total <- Reduce(`+`, .wrapped[!names(.wrapped) %in% names(.rxMemSubItems)])

  .ret <- c(
    list(total = .total),
    .wrapped,
    list(
      sizeofInd = .raw[["sizeofInd"]],
      rxLlikSaveSize = .raw[["rxLlikSaveSize"]],
      ramBytes = .getRamBytes(),
      freeRamBytes = .getFreeRamBytes(),
      effectiveSubs = .nsub
    )
  )
  class(.ret) <- "rxMemoryEstimate"
  # device memory, not host RAM: an attribute, so the list keeps its shape
  if (!is.null(.gpuMem)) {
    attr(.ret, "gpuDeviceBytes") <- .gpuMem[["gpuDevice"]]
    attr(.ret, "gpuBatch") <- attr(.gpuMem, "batch")
    attr(.ret, "gpuSolves") <- .gpuN
  }
  attr(.ret, "summary") <- .summary
  .ret
}

# `nDaemons` mirai daemons each hold a chunk at once, so the free RAM is shared
# among them; each also pays `daemonOverhead` bytes (its own R session and
# loaded model) and its own fixed per-thread allocations.
.rxOomChunkSize <- function(
  model,
  summary,
  control,
  safetyFactor = 0.80,
  nDaemons = 0L,
  daemonOverhead = 200e6
) {
  .est <- rxMemoryEstimate(summary, model = model, control = control)
  if (is.na(.est$freeRamBytes) || .est$freeRamBytes <= 0 || .est$effectiveSubs <= 0) {
    return(1L)
  }
  # Per-THREAD allocations do not shrink when the chunk does: one subject at a
  # time still needs the whole per-thread exponential cache and solver scratch.
  # Dividing them by the subject count would understate the chunk, and would
  # keep understating it however small the chunks got.  Take them off the top.
  # A GPU method's per-slot buffers stop growing at gpuBatch slots, so they
  # are fixed for a chunk of at least gpuBatch subjects.
  .fixedNames <- c(
    "indLinExpCache",
    "indLinWork",
    "ros4Work",
    "sensBlkWork",
    "extraDosing",
    "gpuHostWork",
    "gpuHostState",
    "gpuSlotWork",
    "gpuStage",
    # per thread, not per subject
    "subjConst",
    "gInfusionRate",
    "covStop",
    "invCdfMemo",
    "adjointWork",
    "adjointSsState",
    "adjointSweep",
    "jointDraw",
    # per solve
    "gomega",
    "gsigma"
  )
  # bytes this process holds already (the kept adjoint records) are out of the
  # free RAM: no part of a subject's cost, and not to be taken off it again
  .heldNames <- "adjointKeep"
  # a chunk is cut by subject id and solves every study of its ids, so the
  # cost of one chunk subject is every study's copy of it
  .nStud <- if (is.null(control$nStud) || is.na(control$nStud)) 1L else max(1L, as.integer(control$nStud))
  .nProc <- max(1L, as.integer(nDaemons))
  .overhead <- if (nDaemons > 0L) daemonOverhead else 0
  # subjects that fit beside the fixed buffers of an estimate
  .fit <- function(.e) {
    .fixed <- sum(vapply(.e[intersect(names(.e), .fixedNames)], as.numeric, numeric(1)))
    .held <- sum(vapply(.e[intersect(names(.e), .heldNames)], as.numeric, numeric(1)))
    .memPerSub <- (as.numeric(.e$total) - .fixed - .held) / max(1, .e$effectiveSubs / .nStud)
    .avail <- .est$freeRamBytes * safetyFactor / .nProc - .fixed - .overhead
    if (.memPerSub <= 0 || .avail <= 0) {
      return(0)
    }
    floor(.avail / .memPerSub)
  }
  .n <- .fit(.est)
  # A chunk below gpuBatch allocates only its own slots (and threads), so the
  # slot buffers scale with it there: find the largest such chunk that fits
  # with its buffers sized for it.  Each chunk subject is `.r` solves (nsim,
  # nStud).
  .batch <- attr(.est, "gpuBatch")
  if (!is.null(.batch)) {
    .r <- max(1, attr(.est, "gpuSolves") / max(1, .est$effectiveSubs / .nStud))
    .slots <- function(.k) min(.batch, ceiling(.k * .r))
    if (.slots(.n) < .batch) {
      # .hi needs the full batch, which is known not to fit
      .lo <- 0
      .hi <- ceiling(.batch / .r)
      while (.hi - .lo > 1) {
        .mid <- (.lo + .hi) %/% 2
        .ctl <- control
        .ctl$gpuBatch <- .slots(.mid)
        if (.fit(rxMemoryEstimate(summary, model = model, control = .ctl)) >= .mid) {
          .lo <- .mid
        } else {
          .hi <- .mid
        }
      }
      .n <- .lo
    }
  }
  max(1L, as.integer(min(.n, .Machine$integer.max)))
}

#' @export
print.rxMemoryEstimate <- function(x, ...) {
  .meta <- c("total", "sizeofInd", "rxLlikSaveSize", "ramBytes", "freeRamBytes", "effectiveSubs")
  .comps <- x[!names(x) %in% .meta]

  .fmtSize <- function(v) {
    .b <- if (is.numeric(v)) v else unclass(v)
    if (.b >= 1e9) {
      sprintf("%.2f GB", .b / 1e9)
    } else if (.b >= 1e6) {
      sprintf("%.2f MB", .b / 1e6)
    } else if (.b >= 1e3) {
      sprintf("%.2f KB", .b / 1e3)
    } else {
      sprintf("%.0f B", .b)
    }
  }

  cat("rxSolve() memory estimate\n")
  cat(sprintf("  Total: %s\n\n", .fmtSize(x$total)))

  .bytes <- vapply(.comps, as.numeric, numeric(1))

  # Sub-items are not ranked by size; they are printed indented directly under
  # the component they are part of, and left out of the percentage base (they
  # are already counted inside their parent).
  .nm <- names(.comps)[order(.bytes, decreasing = TRUE)]
  .nm <- .nm[!.nm %in% names(.rxMemSubItems)]
  .tot <- sum(.bytes[.nm])
  for (.p in unique(unname(.rxMemSubItems))) {
    # insert a parent's sub-items as one block so several of them keep the
    # order they are declared in; `nomatch` keeps an orphan visible at the end
    # rather than dropping it, should its parent ever stop being reported
    .kids <- names(.rxMemSubItems)[.rxMemSubItems == .p]
    .kids <- .kids[.kids %in% names(.comps)]
    if (length(.kids) == 0L) {
      next
    }
    .nm <- append(.nm, .kids, after = match(.p, .nm, nomatch = length(.nm)))
  }
  .sz <- .bytes[.nm]

  .labels <- c(
    gsolve = "gsolve (double buffer total)",
    gsolve_n0 = "  |_ n0: ODE state output matrix",
    gon = "gon (int buffer)",
    gall_times = "gall_times (event time/dv/amt/ii/limit)",
    gevid = "gevid (event IDs)",
    gRecordLinks = "gRecordLinks (per-record links, bound)",
    gcov = "gcov (covariates)",
    gpars = "gpars (parameters)",
    gomega = "gomega (omega matrix)",
    gsigma = "gsigma (sigma matrix)",
    gall_timesS = "gall_timesS (extra sim times)",
    ordId = "ordId (subject ordering)",
    covStop = "covStop (times where covariates change, per thread)",
    gInfusionRate = "gInfusionRate (per-thread infusion)",
    inds_global = "inds_global (per-subject structs)",
    indLinExpCache = "indLinExpCache (per-thread exponential cache)",
    indLinWork = "indLinWork (per-thread indLin scratch)",
    ros4Work = "ros4Work (per-thread ros4 stepper scratch)",
    sensBlkWork = "sensBlkWork (per-thread block system of the implicit methods)",
    indOwnAlloc = "indOwnAlloc (per-individual event/solve arrays)",
    gSampleCov = "gSampleCov (resampled covariate index)",
    gEtaPre = "gEtaPre (pre-generated eta draws)",
    delayHist = "delayHist (per-individual delay() history, bound)",
    linCmtRateHist = "linCmtRateHist (per-individual linCmt rates, bound)",
    extraDosing = "extraDosing (per-thread evid_() push pools)",
    invCdfMemo = "invCdfMemo (per-thread inverse-CDF memo)",
    adjointWork = "adjointWork (per-thread adjoint backward-work arena)",
    adjointSsState = "adjointSsState (per-thread adjoint steady-state snapshot)",
    adjointSweep = "adjointSweep (seeded adjoint per-thread state, when on)",
    adjointKeep = "adjointKeep (kept forward records held now)",
    splineCov = "splineCov (spline/pchip covariate knots)",
    subjConst = "subjConst (subject-level model values, per thread)",
    drawTape = "drawTape (per-subject solve-pass random draws)",
    jointDraw = "jointDraw (rxTnormAr() and rxTtAr() joint draws, per thread)",
    crossState = "crossState (per-subject crossTime() state)",
    tteRecords = "tteRecords (per-subject tte() record copies)",
    lhsStore = "lhsStore (per-record lhs rows, when on)",
    lagState = "lagState (states read by alag(), bound)",
    gpuHostWork = "gpuHostWork (GPU round requests, per slot)",
    gpuHostState = "gpuHostState (GPU host integrator state, per slot)",
    gpuSlotWork = "gpuSlotWork (GPU per-thread workspaces)",
    gpuTimeline = "gpuTimeline (GPU timeline rows, per launch)",
    gpuStage = "gpuStage (GPU host staging buffers)",
    outputData = "outputData (estimated returned data)"
  )

  for (.i in seq_along(.nm)) {
    .n <- .nm[.i]
    .lab <- if (!is.na(.labels[.n])) .labels[.n] else .n
    .pct <- if (.tot > 0) sprintf(" (%4.1f%%)", 100 * .sz[.i] / .tot) else ""
    cat(sprintf("  %-42s %s%s\n", .lab, .fmtSize(.comps[[.n]]), .pct))
  }

  .nsub <- if (!is.null(x$effectiveSubs)) as.integer(x$effectiveSubs) else nrow(attr(x, "summary"))
  cat(sprintf("\n  Subjects: %d  |  sizeof(rx_solving_options_ind): %d B", .nsub, as.integer(x$sizeofInd)))

  .ramBytes <- x$ramBytes
  .freeRamBytes <- x$freeRamBytes
  if (!is.null(.ramBytes) && !is.na(.ramBytes) && .ramBytes > 0) {
    .totalBytes <- as.numeric(x$total)
    cat(sprintf("  |  %.1f%% of RAM (%s)", 100 * .totalBytes / .ramBytes, .fmtSize(.ramBytes)))
    if (!is.null(.freeRamBytes) && !is.na(.freeRamBytes) && .freeRamBytes > 0) {
      cat(sprintf(
        "  |  %.1f%% of available memory (%s available)",
        100 * .totalBytes / .freeRamBytes,
        .fmtSize(.freeRamBytes)
      ))
    }
    cat("\n")
  } else {
    cat("\n")
  }
  .dev <- attr(x, "gpuDeviceBytes")
  if (!is.null(.dev)) {
    cat(sprintf("  GPU device buffers: %s (device memory, not in the total)\n", .fmtSize(.dev)))
  }
  invisible(x)
}
