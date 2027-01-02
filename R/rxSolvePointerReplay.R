# Repeating the solve a returnType = "pointer" handle stands for, with the same
# arguments, pipeline and random state

# The pipeline state rxSolve() reads and clears
.rxSolvePointerPipe <- function() {
  .n <- c(
    "Rx",
    "Inits",
    "Events",
    "Params",
    "ICov",
    "Keep",
    "ThetaMat",
    "Omega",
    "Iov",
    "Sigma",
    "DfObs",
    "DfSub",
    "NSub",
    "NStud"
  )
  mget(paste0("pipeline", .n), envir = .etInfo)
}

# The random state a replay starts its solve from, while one is running
.rxSolvePointerReplay <- new.env(parent = emptyenv())
.rxSolvePointerReplay$seed <- NULL

# The random state a pointer solve starts from; in a replay, puts that state back
.rxSolvePointerSeed <- function(ctl) {
  .seed <- .rxSolvePointerReplay$seed
  if (!is.null(.seed)) {
    .rxSolvePointerReplay$seed <- NULL
    .rxSetSeed(.seed)
    return(NULL)
  }
  if (!identical(as.integer(ctl$returnType), 6L)) {
    return(NULL)
  }
  if (is.null(ctl$seed) && is.null(.rxGetRandomSeed())) {
    # start the session's generator, so that there is a state to replay from
    stats::runif(1L)
  }
  .rxGetSeed()
}

# A copy of an argument that the caller can change by reference
.rxSolvePointerCopy <- function(x) {
  if (is.rxEt(x)) {
    # the copy's own data frame shell is empty, so keep the one of `x`
    attr(x, ".rxEtEnv") <- .rxEtEnv(.etMethodCopy(.rxEtEnv(x)))
    x
  } else if (inherits(x, "data.table")) {
    data.table::copy(x)
  } else {
    x
  }
}

# Called as each rxSolve() generic exits, so the outermost call is what is kept:
# replaying it repeats the setup of the ui and function methods.  `frame` is the
# generic's frame, whose promises are already evaluated.
.rxSolvePointerBind <- function(x, pipe, frame) {
  if (!inherits(x, "rxSolvePointer")) {
    return(invisible())
  }
  .n <- setdiff(names(formals(rxSolve)), c("...", "envir", "returnType"))
  .n <- .n[!vapply(.n, function(n) eval(call("missing", as.name(n)), frame), logical(1))]
  .args <- c(
    mget(.n, envir = frame),
    eval(quote(list(...)), frame),
    list(returnType = "data.frame", envir = get("envir", envir = frame))
  )
  .env <- unclass(x)$env
  .env$replay <- list(
    args = lapply(.args, .rxSolvePointerCopy),
    pipe = lapply(pipe, .rxSolvePointerCopy)
  )
  invisible()
}

# The solved data frame, solved once and kept for later asks
.rxSolvePointerData <- function(x) {
  .env <- unclass(x)$env
  if (is.null(.env$data)) {
    .replay <- .env$replay
    if (is.null(.replay)) {
      stop("this solve cannot be repeated for its values; solve with 'rxSolve()'", call. = FALSE)
    }
    .pipe <- .rxSolvePointerPipe()
    .seedRestore <- .rxSeedSuspend()
    on.exit(
      {
        .rxSolvePointerReplay$seed <- NULL
        .seedRestore()
        list2env(.pipe, envir = .etInfo)
      },
      add = TRUE
    )
    .rxSolvePointerReplay$seed <- .env$seed
    list2env(.replay$pipe, envir = .etInfo)
    .env$data <- do.call(rxSolve, .replay$args, quote = TRUE)
    .env$replay <- NULL
  }
  .env$data
}
