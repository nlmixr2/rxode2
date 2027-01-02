.isIntegerish <- function(v) {
  checkmate::testIntegerish(v)
}
#' This gives the iCov index when generating keep from iCov
#'
#'
#' @param fullData Full data index information
#'
#'  This dataset has an "id" from the input event table and idx0 a
#'  0-based index of the full dataset
#'
#' @param iCovData This dataset has an "id" from the input `iCov`
#'   dataset and "idxi" which is a zero based `iCov` index
#'
#' @return An C-based index of where each item from the `iCov`
#'   data-frame to create the keep data-est as if the `iCov` came from
#'   the first dataset
#' @author Matthew L. Fidler
#' @noRd
.getIcovIdx <- function(fullData, iCovData) {
  .m <- merge(fullData, iCovData, by = "id", all.x = TRUE)
  .m <- .m[order(.m$idx0), ]
  .m$idxi
}

.convertExtra <- function(dat, tieOrder = "evid") {
  d <- as.data.frame(dat)
  .colNames0 <- colnames(d)
  .colNames <- toupper(.colNames0)
  ## Handle DATE TIME; DAT1 TIME; DAT2 TIME and DAT3 TIME

  ## Note NONMEM handles dates of the format DAY-MONTH and DAY as
  ## well for the DATE class of objects.

  ## It is too complex to handle, and not very common so it will
  ## throw an error

  .doDate <- FALSE
  .dupDate <- gettext("dates can only be specified by one of: 'DATE', 'DAT1', 'DAT2', 'DAT3' / 'TIME'")
  .checkBad <- function(d) {
    d <- paste(d)
    if (any(unlist(lapply(strsplit(d, "[^0-9]+"), length)) != 3)) {
      stop("dates formatted as MONTH-DAY or DAY alone are not supported in this conversion", call. = FALSE)
    }
    d
  }
  if (any(.colNames == "DATE")) {
    ##  Month Day Year
    .datReg2 <- rex::rex(
      start,
      any_spaces,
      capture(numbers),
      non_numbers,
      capture(numbers),
      non_numbers,
      capture(number, number),
      any_spaces,
      end
    )
    .datReg4 <- rex::rex(
      start,
      any_spaces,
      capture(numbers),
      non_numbers,
      capture(numbers),
      non_numbers,
      capture(number, number, number, number),
      any_spaces,
      end
    )
    dt <- .checkBad(d$DATE)
    d$DATE.TIME <- as.POSIXct(NA)
    w <- which(regexpr(.datReg2, dt) != -1)
    if (length(w) > 0) {
      d$DATE.TIME[w] <- as.POSIXct(paste(gsub(.datReg2, "\\1-\\2-\\3", dt[w]), d$TIME[w]), format = "%m-%d-%y %H:%M")
    }
    w <- which(regexpr(.datReg4, dt) != -1)
    if (length(w) > 0) {
      d$DATE.TIME[w] <- as.POSIXct(paste(gsub(.datReg4, "\\1-\\2-\\3", dt[w]), d$TIME[w]), format = "%m-%d-%Y %H:%M")
    }
    d <- d[, -which(names(d) == "DATE")]
    .doDate <- TRUE
  }
  if (any(.colNames == "DAT1")) {
    if (.doDate) {
      stop(.dupDate, call. = FALSE)
    }
    ## DAT1   day month year
    .datReg2 <- rex::rex(
      start,
      any_spaces,
      capture(numbers),
      non_numbers,
      capture(numbers),
      non_numbers,
      capture(number, number),
      any_spaces,
      end
    )
    .datReg4 <- rex::rex(
      start,
      any_spaces,
      capture(numbers),
      non_numbers,
      capture(numbers),
      non_numbers,
      capture(number, number, number, number),
      any_spaces,
      end
    )
    dt <- .checkBad(d$DAT1)
    d$DATE.TIME <- as.POSIXct(NA)
    w <- which(regexpr(.datReg2, dt) != -1)
    if (length(w) > 0) {
      d$DATE.TIME[w] <- as.POSIXct(paste(gsub(.datReg2, "\\1-\\2-\\3", dt[w]), d$TIME[w]), format = "%d-%m-%y %H:%M")
    }
    w <- which(regexpr(.datReg4, dt) != -1)
    if (length(w) > 0) {
      d$DATE.TIME[w] <- as.POSIXct(paste(gsub(.datReg4, "\\1-\\2-\\3", dt[w]), d$TIME[w]), format = "%d-%m-%Y %H:%M")
    }
    d <- d[, -which(names(d) == "DAT1")]
    .doDate <- TRUE
  }
  if (any(.colNames == "DAT2")) {
    ## DAT2   year month day
    if (.doDate) {
      stop(.dupDate, call. = FALSE)
    }
    .datReg2 <- rex::rex(
      start,
      any_spaces,
      capture(number, number),
      non_numbers,
      capture(numbers),
      non_numbers,
      capture(numbers),
      any_spaces,
      end
    )
    .datReg4 <- rex::rex(
      start,
      any_spaces,
      capture(number, number, number, number),
      non_numbers,
      capture(numbers),
      non_numbers,
      capture(numbers),
      any_spaces,
      end
    )
    dt <- .checkBad(d$DAT2)
    d$DATE.TIME <- as.POSIXct(NA)
    w <- which(regexpr(.datReg2, dt) != -1)
    if (length(w) > 0) {
      d$DATE.TIME[w] <- as.POSIXct(paste(gsub(.datReg2, "\\1-\\2-\\3", dt[w]), d$TIME[w]), format = "%y-%m-%d %H:%M")
    }
    w <- which(regexpr(.datReg4, dt) != -1)
    if (length(w) > 0) {
      d$DATE.TIME[w] <- as.POSIXct(paste(gsub(.datReg4, "\\1-\\2-\\3", dt[w]), d$TIME[w]), format = "%Y-%m-%d %H:%M")
    }
    d <- d[, -which(names(d) == "DAT2")]
    .doDate <- TRUE
  }
  if (any(.colNames == "DAT3")) {
    ## DAT3   year day month
    if (.doDate) {
      stop(.dupDate, call. = FALSE)
    }
    .datReg2 <- rex::rex(
      start,
      any_spaces,
      capture(number, number),
      non_numbers,
      capture(numbers),
      non_numbers,
      capture(numbers),
      any_spaces,
      end
    )
    .datReg4 <- rex::rex(
      start,
      any_spaces,
      capture(number, number, number, number),
      non_numbers,
      capture(numbers),
      non_numbers,
      capture(numbers),
      any_spaces,
      end
    )
    dt <- .checkBad(d$DAT3)
    d$DATE.TIME <- as.POSIXct(NA)
    w <- which(regexpr(.datReg2, dt) != -1)
    if (length(w) > 0) {
      d$DATE.TIME[w] <- as.POSIXct(paste(gsub(.datReg2, "\\1-\\2-\\3", dt[w]), d$TIME[w]), format = "%y-%d-%m %H:%M")
    }
    w <- which(regexpr(.datReg4, dt) != -1)
    if (length(w) > 0) {
      d$DATE.TIME[w] <- as.POSIXct(paste(gsub(.datReg4, "\\1-\\2-\\3", dt[w]), d$TIME[w]), format = "%Y-%d-%m %H:%M")
    }
    d <- d[, -which(names(d) == "DAT3")]
    .doDate <- TRUE
  }
  if (.doDate) {
    if (any(is.na(d$DATE.TIME))) {
      stop("date/time format was not correctly specified", call. = FALSE)
    }
  }
  if (.doDate) {
    ## Sort by date/time (though this should have been done already...)
    if (!any(names(d) == "ID")) {
      d$ID <- 1L
    }
    if (!any(names(d) == "EVID")) {
      d$EVID <- 0L
    }
    ## tieOrder = "data" keeps the row order of records at the same time
    if (tieOrder == "data") {
      d <- d[order(d$ID, d$DATE.TIME), ]
    } else {
      d <- d[order(d$ID, d$DATE.TIME, -.etSortEvid(d$EVID)), ]
    }
    d$TIME <- as.vector(unlist(sapply(unique(d$ID), function(id) {
      d0 <- d[d$ID == id, ]
      as.numeric(difftime(d0$DATE.TIME, d0$DATE.TIME[1], units = "hours"))
    })))
    d <- d[, -which(names(d) == "DATE.TIME")]
  }
  if (is(d$TIME, "numeric") || is(d$TIME, "integer")) {
    return(d)
  }
  stop("cannot figure out numeric time", call. = FALSE)
}

.setLastIdLvl <- function(idLvl) {
  .etInfo$lastIdLvl <- idLvl
}
#' Get the last `idLvl`
#'
#' @return Last `idLvl`
#' @author Matthew L. Fidler
#' @keywords internal
#' @examples
#' .getLastIdLvl()
#' @export
.getLastIdLvl <- function() {
  .etInfo$lastIdLvl
}

#' @export
as.data.frame.rxEtTran <- function(x, row.names = NULL, optional = FALSE, ...) {
  .Call(`_rxode2_rxEtTransAsDataFrame_`, x)
}

#' Get the real compartment numbers based on a linCmt()
#'
#' @param mv  object where model variables can be extracted
#' @param cmt compartment numbers to translate; default is 1...nState
#' @return Translated (and named) compartment numbers
#' @noRd
#' @author Matthew L. Fidler
.getCmtNum <- function(mv, cmt) {
  .mv <- rxModelVars(mv)
  if (missing(cmt)) {
    cmt <- seq_along(.mv$state)
  }
  .cmt <- getCmtNum_(cmt, .mv)
  setNames(
    .cmt,
    vapply(
      .cmt,
      function(x) {
        .mv$state[x]
      },
      character(1),
      USE.NAMES = FALSE
    )
  )
}

#' @rdname etTrans
#' @export
etTrans <- function(
  inData,
  obj,
  addCmt = FALSE,
  dropUnits = FALSE,
  allTimeVar = FALSE,
  keepDosingOnly = FALSE,
  combineDvid = NULL,
  keep = character(0),
  addlKeepsCov = FALSE,
  addlDropSs = TRUE,
  ssAtDoseTime = TRUE,
  iCov = NULL,
  tieOrder = c("evid", "data"),
  resetCancelsPending = TRUE,
  checkModeledRateDur = TRUE,
  addlDropPastObs = FALSE
) {
  tieOrder <- match.arg(tieOrder)
  checkmate::assertLogical(addlDropPastObs, any.missing = FALSE, len = 1)
  inData <- .etTransInData(inData)
  .ret <- .Call(
    `_rxode2_etTrans`,
    inData,
    obj,
    addCmt,
    dropUnits,
    allTimeVar,
    keepDosingOnly,
    combineDvid,
    keep,
    addlKeepsCov,
    addlDropSs,
    ssAtDoseTime,
    iCov,
    tieOrder,
    resetCancelsPending,
    checkModeledRateDur,
    addlDropPastObs
  )
  # (a solve gives this warning itself)
  .rxReadFirstWarn(rxModelVars(obj), attr(class(.ret), "readFirst"))
  .ret
}

# The columns of an event table for C++; other data are returned as they are
.etTransInData <- function(inData) {
  if (is.rxEt(inData)) {
    .env <- .rxEtEnv(inData)
    .chunks <- Filter(Negate(is.null), .env$chunks)
    if (length(.chunks) > 0L) {
      .raw <- as.data.frame(data.table::rbindlist(.chunks, fill = TRUE, use.names = TRUE))
      # deSolve-style: 'value' present but no 'amt' -> drop auto-added 'evid' so C++ uses method/var
      if (!is.null(.raw[["value"]]) && is.null(.raw[["amt"]])) {
        .raw[["evid"]] <- NULL
      }
      inData <- .raw
    } else {
      inData <- as.data.frame(inData, all = TRUE)
    }
  }
  inData
}

# "sparse", "mixed" or "rich" from the mean and sd of observations per subject
.rxSparseRichType <- function(mean, sd, sparse) {
  as.character(ifelse(
    mean < sparse,
    "sparse",
    ifelse(mean - sd < sparse, "mixed", "rich")
  ))
}

#' Classify a translated dataset as sparse or rich sampling
#'
#' Uses the mean and standard deviation of the observations (`evid=0`
#' records) per subject, accumulated by Welford's method while [etTrans()]
#' builds the dataset, to label the design overall and per endpoint
#' (observation compartment): `"sparse"` when the mean is below `sparse`,
#' `"mixed"` when the mean is at least `sparse` but the mean minus one
#' standard deviation is not (a sizable share of subjects are sparsely
#' sampled), and `"rich"` otherwise.  An endpoint counts only the subjects
#' with at least one of its observations.  Estimation methods (eg the number
#' of SAEM chains) can use it to pick their defaults.
#'
#' @param x translated dataset from [etTrans()]
#' @param sparse mean number of observations per subject below which the
#'   data are sparse
#' @return list with the overall `nid` (subjects counted), `mean` and `sd`
#'   of the observations per subject and `type` (`"sparse"`, `"mixed"` or
#'   `"rich"`), and `endpoint`, a data frame with the same columns per
#'   endpoint plus its name (`endpoint`) and compartment number (`cmt`)
#' @family Developer API
#' @author Matthew L. Fidler
#' @export
rxSparseRich <- function(x, sparse = 4) {
  checkmate::assertNumber(sparse, lower = 0, finite = TRUE)
  if (!inherits(x, "rxEtTran")) {
    stop("'x' must be a translated dataset from 'etTrans()'", call. = FALSE)
  }
  .lst <- attr(class(x), ".rxode2.lst")
  .mean <- .lst$nobsMean
  .sd <- .lst$nobsSd
  .cmt <- .lst$nobsCmt
  .nid <- .lst$nobsN
  if (is.null(.mean) || is.null(.sd) || is.null(.cmt) || is.null(.nid)) {
    stop("'x' was translated without observation-density information", call. = FALSE)
  }
  .endpoint <- data.frame(
    endpoint = .cmt$endpoint,
    cmt = .cmt$cmt,
    nid = as.integer(round(.cmt$nid)),
    mean = .cmt$mean,
    sd = .cmt$sd,
    type = .rxSparseRichType(.cmt$mean, .cmt$sd, sparse),
    stringsAsFactors = FALSE
  )
  list(
    nid = as.integer(round(.nid)),
    mean = .mean,
    sd = .sd,
    type = .rxSparseRichType(.mean, .sd, sparse),
    endpoint = .endpoint
  )
}

#' Record EVIDs as `etTrans()` reads them
#'
#' Which records are observations and which are doses, decided by the code
#' `etTrans()` itself uses, for data that has not been through it.
#'
#' @param data data frame, event table or list of columns. The columns `EVID`, `MDV`,
#'   `TIME`, `DV`, `AMT`, `RATE`, `DUR`, `SS`, `II` and `CMT` are read, in any
#'   case and whichever are present.  As in `etTrans()`, `MDV`, or else a
#'   deSolve-style `METHOD`, stands in for a missing `EVID` column.
#' @return integer vector, one per record: 0 only for a record `etTrans()`
#'   keeps as an observation (one with `MDV` 1, a negative `CMT`, or neither a
#'   `DV` nor an amount is 2), 1 for a dose, `NA` for a record without a
#'   `TIME`, which `etTrans()` drops, and otherwise the `EVID` as given.  It
#'   does not check the records: one `etTrans()` stops on is returned as read.
#' @export
#' @author Matthew L. Fidler
#' @family Developer API
#' @keywords internal
#' @examples
#' etTransEvid(data.frame(TIME = 0:3, EVID = 0, AMT = c(100, 0, 0, 0), DV = c(NA, 1, NA, 2)))
etTransEvid <- function(data) {
  etTransEvid_(as.list(.etTransInData(data)))
}

## ---------------------------------------------------------------------------
## Translation cache
##
## rxSolve() translates its event table on every call, which is most of what a
## small solve spends before it starts solving.  The translation is a pure
## function of the table, the model and the flags it is called with, so a solve
## that repeats them is served from here.
##
## What is NOT cached, and why:
##
## * an `rxEt` or an already translated table -- an `rxEt` carries an
##   environment, so `identical()` on it compares that environment by
##   reference and would not see the table change underneath it;
## * a table of more than `.rxEtTransCacheMaxRow` rows -- the key comparison
##   and the stored copy both scale with it, while the translation of a table
##   that large is doing real work;
## * a translation that warns -- a hit would not warn again;
## * a solve with `options(rxode2.etTransCache = FALSE)`, which turns the cache
##   off (a test that counts translator calls sets it);
## * a solve with no `.Random.seed` yet.  `etTrans()` is an Rcpp export, so its
##   wrapper does GetRNGstate/PutRNGstate; that round trip is the identity when
##   `.Random.seed` exists and creates it when it does not, and a seeded solve's
##   stream depends on it (see rxEv1UpdateDf in src/rxData.cpp).  Skipping the
##   call once the seed exists changes nothing.
## ---------------------------------------------------------------------------
.rxEtTransCacheMaxRow <- 10000L
.rxEtTransCacheMax <- 4L
.rxEtTransCache <- new.env(parent = emptyenv())
.rxEtTransCache$keys <- list()
.rxEtTransCache$values <- list()

#' Clear the event table translation cache
#'
#' @return `NULL`, called for the side effect of emptying the cache
#' @keywords internal
#' @noRd
.rxEtTransCacheClear <- function() {
  .rxEtTransCache$keys <- list()
  .rxEtTransCache$values <- list()
  invisible(NULL)
}

## A shallow copy, so an attribute written on what a hit handed back does not
## reach the table the cache is holding
.rxEtTransCacheCopy <- function(x) {
  .out <- x
  attributes(.out) <- attributes(x)
  .out
}

.rxEtTransCacheable <- function(inData) {
  isTRUE(getOption("rxode2.etTransCache", TRUE)) &&
    is.data.frame(inData) &&
    !inherits(inData, "rxEt") &&
    !inherits(inData, "rxEtTran") &&
    NROW(inData) <= .rxEtTransCacheMaxRow &&
    exists(".Random.seed", envir = globalenv(), inherits = FALSE)
}

## The key holds deep copies of the table and of `iCov`, never the caller's
## objects: a `data.table`, or a data frame reached through
## `data.table::set()`, can be edited in place, and a key holding it by
## reference would compare the edited table against itself and serve the
## translation of what it used to be.
.rxEtTransCacheKeyData <- function(data) {
  if (is.null(data)) {
    return(NULL)
  }
  data.table::copy(data)
}

.rxEtTransCacheGet <- function(key) {
  .k <- .rxEtTransCache$keys
  for (.i in seq_along(.k)) {
    ## num.eq = FALSE: 0 and -0 are different covariate values
    if (identical(.k[[.i]], key, num.eq = FALSE)) {
      return(list(value = .rxEtTransCache$values[[.i]]))
    }
  }
  NULL
}

.rxEtTransCachePut <- function(key, value) {
  .keys <- c(list(key), .rxEtTransCache$keys)
  .values <- c(list(value), .rxEtTransCache$values)
  if (length(.keys) > .rxEtTransCacheMax) {
    .keys <- .keys[seq_len(.rxEtTransCacheMax)]
    .values <- .values[seq_len(.rxEtTransCacheMax)]
  }
  .rxEtTransCache$keys <- .keys
  .rxEtTransCache$values <- .values
  invisible(NULL)
}

## etTrans() with the cache above; the solver calls this (src/rxData.cpp) so
## every one of its translation sites goes through it.  The arguments are
## etTrans()'s, and they are the key, with the model as its model variables (an
## rxode2 object is an environment, which `identical()` compares by reference).
.rxEtTransCached <- function(
  inData,
  obj,
  addCmt = FALSE,
  dropUnits = FALSE,
  allTimeVar = FALSE,
  keepDosingOnly = FALSE,
  combineDvid = NULL,
  keep = character(0),
  addlKeepsCov = FALSE,
  addlDropSs = TRUE,
  ssAtDoseTime = TRUE,
  iCov = NULL,
  tieOrder = c("evid", "data"),
  resetCancelsPending = TRUE,
  checkModeledRateDur = TRUE,
  addlDropPastObs = FALSE
) {
  .key <- NULL
  if (.rxEtTransCacheable(inData)) {
    ## The settings after the arguments are read inside etTrans() rather than
    ## passed to it, so they belong in the key as much as the arguments do: TZ
    ## is the time zone DATE/DAT1/DAT2/DAT3 columns are read in.
    .key <- list(
      .rxEtTransCacheKeyData(inData),
      rxModelVars_(obj),
      addCmt,
      dropUnits,
      allTimeVar,
      keepDosingOnly,
      combineDvid,
      keep,
      addlKeepsCov,
      addlDropSs,
      ssAtDoseTime,
      .rxEtTransCacheKeyData(iCov),
      tieOrder,
      resetCancelsPending,
      checkModeledRateDur,
      addlDropPastObs,
      rxGetIni0(),
      etTransGetEvidIsObs(),
      etTransGetStrCmp(),
      Sys.getenv("TZ", unset = NA),
      getOption("rxode2.combine.dvid", TRUE)
    )
    .hit <- .rxEtTransCacheGet(.key)
    if (!is.null(.hit)) {
      return(.rxEtTransCacheCopy(.hit$value))
    }
  }
  .warned <- FALSE
  .ret <- withCallingHandlers(
    .rxReadFirstQuiet(etTrans(
      inData,
      obj,
      addCmt,
      dropUnits,
      allTimeVar,
      keepDosingOnly,
      combineDvid,
      keep,
      addlKeepsCov,
      addlDropSs,
      ssAtDoseTime,
      iCov,
      tieOrder,
      resetCancelsPending,
      checkModeledRateDur,
      addlDropPastObs
    )),
    warning = function(w) {
      .warned <<- TRUE
      NULL
    }
  )
  if (!is.null(.key) && !.warned) {
    .rxEtTransCachePut(.key, .rxEtTransCacheCopy(.ret))
  }
  .ret
}
