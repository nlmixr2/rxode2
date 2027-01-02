#' Do the accumulated `ini({})` lines parse as a complete statement?
#'
#' A `; label()` may only be appended where the statement is finished; the lines
#' are wrapped in a block so completeness is judged in the context they occupy.
#'
#' @param lines `ini({})` source lines accumulated for the current statement
#' @return `TRUE` when the lines parse as complete R code
#' @author Matthew Fidler
#' @noRd
.rxIniLinesComplete <- function(lines) {
  .txt <- paste0("{\n", paste(lines, collapse = "\n"), "\n}")
  !inherits(try(parse(text = .txt, keep.source = FALSE), silent = TRUE), "try-error")
}

#' Replace comments with label()
#'
#' @param src source function
#' @return character vector with labels("") replaced in function
#' @author Matthew Fidler
#' @noRd
.rxReplaceCommentWithLabel <- function(src) {
  .env <- new.env(parent = emptyenv()) #match.call(expand.dots = TRUE)[-(1:2)]
  .env$inIni <- FALSE
  .env$convertLabel <- FALSE
  # lines of the `ini({})` statement being accumulated; a `; label()` may only be
  # appended once they parse as complete
  .env$pending <- character(0)
  .regIni <- rex::rex(boundary, or("ini", "lotri"), "(", any_spaces, "{", any_spaces)
  .regOther1 <- rex::rex(any_spaces, "}", any_spaces, ")", any_spaces)
  .regOther2 <- rex::rex(any_spaces, "model", any_spaces, "(", any_spaces, "{", any_spaces)
  # any whitespace may precede the `#`.  With spaces only, a tab-indented
  # comment-only line fell through to .regLabel, whose code group then captured
  # just the tab; the bare `; label()` that produced parses -- a leading `;` is
  # legal -- so it silently became the label of the PRECEDING parameter.
  .regCommentOnBlankLine <- "^[[:space:]]*#+ *(.*) *$"
  # `#` is excluded from the code group so it stops at the FIRST `#`.  POSIX ERE
  # is leftmost-longest, so a greedy `[^\n"]+` ran on to the LAST `#` and left
  # the earlier one in the emitted code, where it commented out the label() just
  # appended -- `x <- 1 ## Lbl` and `x <- 1 # a # b` lost their label entirely.
  # Outside a string R code cannot contain `#`, and strings are already excluded
  # by the `"` in the same bracket.
  .regLabel <- "^( *[^\n\"#]+) *#+ *(.*) *$"
  .ret <- vapply(
    src,
    function(line) {
      if (regexpr(.regIni, line, perl = TRUE) != -1) {
        assign("inIni", TRUE, envir = .env)
        assign("pending", character(0), envir = .env)
      } else if (regexpr(.regOther1, line, perl = TRUE) != -1) {
        assign("inIni", FALSE, envir = .env)
      } else if (regexpr(.regOther2, line, perl = TRUE) != -1) {
        assign("inIni", FALSE, envir = .env)
      } else if (.env$inIni) {
        assign("pending", c(.env$pending, line), envir = .env)
        .complete <- .rxIniLinesComplete(.env$pending)
        if (.complete) {
          assign("pending", character(0), envir = .env)
        }
        if (regexpr(.regCommentOnBlankLine, line) != -1) {} else if (!.complete) {
          # a comment inside an unfinished statement stays a comment; a
          # `;` here would split the statement and the re-parse below
          # would fail (rxode2 issue 1318)
        } else if (regexpr(.regLabel, line) != -1) {
          .env$convertLabel <- TRUE
          .label <- deparse1(sub(.regLabel, "\\2", line))
          # `.label` is already escaped by deparse1(); assemble the line with
          # paste0() rather than sub()'s replacement so it stays that way.
          # sub() parses backslashes in a replacement and strips one level,
          # which turned a `"` or `\` in the comment into an unparsable
          # label() (rxode2 issue 1195).
          return(paste0(sub(.regLabel, "\\1", line), "; label(", .label, ")"))
        }
      }
      line
    },
    character(1),
    USE.NAMES = FALSE
  )
  if (.env$convertLabel) {
    cli::cli_alert_info("parameter labels from comments will be replaced by 'label()'")
  }
  .ret <- deparse(eval(parse(text = paste(.ret, collapse = "\n"), keep.source = FALSE)))
  .ret
}

#' Convert rxode2/nlmixr model function to a string
#'
#' @param fun function name for parsing
#' @return Modified function
#' @author Matthew Fidler
#' @noRd
.rxFunction2string <- function(fun) {
  .srcRef <- attr(fun, "srcref")
  if (is.null(.srcRef)) {
    cli::cli_alert_info("parameter labels from comments are typically ignored in non-interactive mode")
    cli::cli_alert_info("Need to run with the source intact to parse comments")
    .ret <- deparse(fun)
  } else {
    .ret <- .rxReplaceCommentWithLabel(as.character(.srcRef, useSource = TRUE))
  }
  .ret
}
#' Rearrange function
#'
#' @param fun Function to rearrange so that `model` is at the end (if needed)
#' @return A more normalized function
#' @author Matthew L. Fidler
#' @noRd
#' Move `dist()` declarations from `ini({})` into `model({})`
#'
#' `dist()` is accepted in either block, and `model({})` is where it belongs: it
#' is a distributional statement, like the residual error, and only there can a
#' distribution parameter be an expression the model has already computed --
#' `aCl <- exp(lclm + bWT*(WT - 70))` followed by
#' `dist(cl) ~ dgamma(shape = 1/exp(lclrv), rate = 1/(exp(lclrv)*aCl))`.
#'
#' Rather than carry two code paths, the `ini({})` form is rewritten into the
#' `model({})` one here, before anything else looks at the function.  So there
#' is exactly one representation downstream, and `ini({})` is sugar.
#'
#' Two shapes ARE otherwise produced, and they are not interchangeable: the
#' model-block form emits its inverse-CDF line in place at the declaration,
#' while the ini-block form left the model untouched and had
#' `rxEtaDistExpand()` prepend that line later.  Anything reading the
#' UNEXPANDED ui therefore saw a different model depending on where the user
#' wrote the declaration -- which is how a warm start that rewrites the model
#' block came to work for one form and silently do nothing for the other.
#'
#' Placed at the TOP of the model block: an `ini({})` declaration is parsed
#' before the model exists, so its arguments can only name population
#' parameters, and those are always in scope there.
#'
#' @param fun model function
#' @return `fun`, with any `ini({})` `dist()` lines moved to the model block
#' @noRd
#' @author Matthew L. Fidler
.rxEtaDistIniToModel <- function(fun) {
  .lst <- as.list(body(fun)[-1])
  .isBlock <- function(nm) {
    which(vapply(
      seq_along(.lst),
      function(x) {
        .e <- .lst[[x]]
        is.call(.e) && length(.e) >= 1L && identical(.e[[1]], as.name(nm))
      },
      logical(1)
    ))
  }
  .wi <- .isBlock("ini")
  .wm <- .isBlock("model")
  if (length(.wi) != 1L || length(.wm) != 1L) {
    return(fun)
  }
  if (length(.lst[[.wi]]) < 2L || length(.lst[[.wm]]) < 2L) {
    return(fun)
  }
  .iniBody <- .lst[[.wi]][[2]]
  .modBody <- .lst[[.wm]][[2]]
  if (!is.call(.iniBody) || !identical(.iniBody[[1]], quote(`{`))) {
    return(fun)
  }
  if (!is.call(.modBody) || !identical(.modBody[[1]], quote(`{`))) {
    return(fun)
  }
  .iniExpr <- as.list(.iniBody)[-1]
  .isDecl <- vapply(
    .iniExpr,
    function(.e) {
      is.call(.e) &&
        identical(.e[[1]], quote(`~`)) &&
        length(.e) == 3L &&
        is.call(.e[[2]]) &&
        is.name(.e[[2]][[1]]) &&
        as.character(.e[[2]][[1]]) %in% c("dist", "etaDist")
    },
    logical(1)
  )
  if (!any(.isDecl)) {
    return(fun)
  }
  .lst[[.wi]][[2]] <- as.call(c(list(quote(`{`)), .iniExpr[!.isDecl]))
  .lst[[.wm]][[2]] <- as.call(c(list(quote(`{`)), .iniExpr[.isDecl], as.list(.modBody)[-1]))
  .fun2 <- function() {}
  body(.fun2) <- as.call(c(list(quote(`{`)), .lst))
  environment(.fun2) <- environment(fun)
  .fun2
}

.rxFunctionRearrange <- function(fun) {
  .lst <- as.list(body(fun)[-1])
  .idx <- seq_along(.lst)
  .w <- which(vapply(
    .idx,
    function(x) {
      identical(.lst[[x]][[1]], quote(`ini`))
    },
    logical(1),
    USE.NAMES = TRUE
  ))
  if (length(.w) == 0) {} else if (length(.w) != 1) {
    stop("rxode2 model function can only have one 'ini({})' block", call. = FALSE)
  }
  if (identical(.lst[[length(.lst)]][[1]], quote(`model`))) {
    return(fun)
  }
  .w <- which(vapply(
    .idx,
    function(x) {
      identical(.lst[[x]][[1]], quote(`model`))
    },
    logical(1),
    USE.NAMES = TRUE
  ))
  if (length(.w) != 1) {
    stop("rxode2 model function requires one 'model({})' block", call. = FALSE)
  }
  warning(
    "'model({})' is not on the last line of the function, rearranging; function cannot be called directly to produce model object", # nolint: line_length_linter.
    call. = FALSE
  )
  .fun2 <- function() {}
  body(.fun2) <- as.call(lapply(c(-1L, .idx[-.w], .w), function(i) {
    if (i == -1L) {
      return(quote(`{`))
    }
    .lst[[i]]
  }))
  .fun2
}

#' Make sure occasion (IOV) variables use locf interpolation
#'
#' @param iniDf ini data frame of the model
#' @param mv model variables of the model
#' @return nothing, errors when an occasion variable declares a
#'   non-locf interpolation
#' @noRd
#' @author Matthew L. Fidler
.rxUiIovLocf <- function(iniDf, mv) {
  .interp <- mv$interp
  if (!is.factor(.interp) || length(.interp) == 0L) {
    return(invisible())
  }
  .w <- which(!is.na(iniDf$condition) & is.na(iniDf$err))
  .occ <- setdiff(unique(.lotriBaseCondition(iniDf$condition[.w])), "id")
  .occ <- intersect(.occ, names(.interp))
  .bad <- .occ[!(as.character(.interp[.occ]) %in% c("default", "locf"))]
  if (length(.bad) > 0L) {
    stop(
      "occasion variable(s) ",
      paste0("'", .bad, "' (", as.character(.interp[.bad]), ")", collapse = ", "),
      " must use 'locf' interpolation",
      call. = FALSE
    )
  }
  invisible()
}

.rxFunction2ui <- function(fun) {
  .fun <- .rxEtaDistIniToModel(
    .rxFunctionRearrange(eval(parse(text = paste(.rxFunction2string(fun), collapse = "\n"))))
  )
  # `.fun` is re-created from source, so pass on where the original was defined
  .funEnv <- .udfEnv$modelFunEnv
  .udfEnv$modelFunEnv <- environment(fun)
  on.exit(.udfEnv$modelFunEnv <- .funEnv, add = TRUE)
  .ret <- .fun()
  .udfEnv$modelFunEnv <- .funEnv
  # Save $model like nlmixr UI used to...
  .ret <- rxUiDecompress(.ret)
  assign("model", fun, envir = .ret)
  rxUiCompress(.ret)
}

.rxState$lastIni <- NULL
.rxState$lastIniQ <- NULL
# token of the stashed ini(), so an error exit of its caller drops only it
.rxState$lastIniToken <- NULL
# what returnValue() gives in an on.exit() of a function exiting by error
.rxIniNoReturn <- new.env(parent = emptyenv())

#' Drop the stashed ini() when a function on its call chain errors
#'
#' Without this a model function that errors between `ini({})` and
#' `model({})` leaves its ini for the next model without one (#2703).  A
#' caller that returns with the ini still unclaimed hands the check on to
#' its own caller.
#'
#' @param value `returnValue()` of the exiting caller
#' @param token the token of the ini() the caller stashed
#' @param callers the frames above the exiting caller, innermost first
#' @return nothing, called for its side effect
#' @noRd
#' @author Matthew L. Fidler
.rxIniDropOnError <- function(value, token, callers) {
  # a nested ini() that lost its handler must not supersede this one (#2800);
  # model() warns of it, as signaling here could mask the caller's own error
  if (.rxIniPruneOrphaned()) {
    if (!is.null(.rxState$lastIniToken)) {
      .rxState$lastIniToken$lost <- TRUE
    } else if (!identical(value, .rxIniNoReturn)) {
      # nothing is left to carry it: an empty stash owned by the frames above
      # does, so it unwinds like any other
      .lostTok <- new.env(parent = emptyenv())
      .lostTok$lost <- TRUE
      .lostTok$callers <- callers
      .rxState$lastIniToken <- .lostTok
      if (length(callers) > 0L) {
        .rxIniOnExit(callers, .lostTok)
      }
    }
  }
  if (!identical(.rxState$lastIniToken, token)) {
    # superseded or claimed: no handler is left to restore it later
    token$dead <- TRUE
    return(invisible())
  }
  if (identical(value, .rxIniNoReturn)) {
    # restore the newest ini() this one replaced that still has a handler
    .prev <- token$prev
    while (!is.null(.prev) && isTRUE(.prev$dead)) {
      .prev <- .prev$prev
    }
    .rxState$lastIni <- .prev$ini
    .rxState$lastIniQ <- .prev$iniQ
    .rxState$lastIniToken <- .prev
  } else {
    # the caller returned normally: the stash belongs to the frames above it
    token$callers <- callers
    if (length(callers) > 0L) {
      .rxIniOnExit(callers, token)
    }
  }
  invisible()
}

#' Is the stashed ini() orphaned: its innermost calling frame has exited?
#'
#' An intact `on.exit()` handler drops the stash or hands it to the frames
#' above when that frame exits, so a gone innermost caller means the handler
#' was lost (user code replaced it, or an earlier handler threw), even while
#' an ancestor such as `test_that()` or `source()` is still active (#2786,
#' #2800).  Without the handler a normal return cannot be told from an error,
#' so the stash is dropped either way.  A top-level ini() has no caller frame
#' and is never orphaned.
#'
#' @param token the token of a stashed ini()
#' @return logical, `TRUE` when the innermost caller of the ini() has exited
#' @noRd
#' @author Matthew L. Fidler
.rxIniOrphaned <- function(token) {
  if (isTRUE(token$dead)) {
    return(TRUE)
  }
  .callers <- token$callers
  if (length(.callers) == 0L) {
    return(FALSE)
  }
  !any(vapply(sys.frames(), identical, logical(1), .callers[[1L]]))
}

#' Drop orphaned stashes at the head of the stash
#'
#' Restores the newest live one they replaced.
#'
#' @return logical, `TRUE` when a dropped stash lost its handler
#' @noRd
#' @author Matthew L. Fidler
.rxIniPruneOrphaned <- function() {
  .tok <- .rxState$lastIniToken
  if (is.null(.tok) || !.rxIniOrphaned(.tok)) {
    return(FALSE)
  }
  .lost <- FALSE
  while (!is.null(.tok) && .rxIniOrphaned(.tok)) {
    .lost <- .lost || !isTRUE(.tok$dead)
    .tok$dead <- TRUE
    .tok <- .tok$prev
  }
  .rxState$lastIni <- .tok$ini
  .rxState$lastIniQ <- .tok$iniQ
  .rxState$lastIniToken <- .tok
  .lost
}

#' Warn that an ini() stash which lost its handler was dropped
#'
#' Its caller may have returned normally and meant the ini() for the model.
#'
#' @param lost logical, whether a dropped stash lost its handler
#' @return nothing, called for its side effect
#' @noRd
#' @author Matthew L. Fidler
.rxIniWarnLost <- function(lost) {
  if (lost) {
    warning(
      "dropped the ini({}) of a function that exited after replacing its ",
      "on.exit() handler; use on.exit(add = TRUE) after ini({})",
      call. = FALSE
    )
  }
  invisible()
}

#' Drop orphaned stashes, restoring the newest live one it replaced
#'
#' model() warns with `.rxIniWarnLost()` only after it consumed the stash, so
#' a warning turned into an error cannot leave the stash behind.
#'
#' @return logical, `TRUE` when an ini() that lost its handler was dropped,
#'   now or by an exit handler before the stash model() is about to claim
#' @noRd
#' @author Matthew L. Fidler
.rxIniDropOrphaned <- function() {
  .lost <- .rxIniPruneOrphaned()
  .lost || isTRUE(.rxState$lastIniToken$lost)
}

#' Register `.rxIniDropOnError()` on the exit of the first of `callers`
#'
#' @param callers the frames of the call chain, innermost first
#' @param token the token of the stashed ini()
#' @return nothing, called for its side effect
#' @noRd
#' @author Matthew L. Fidler
.rxIniOnExit <- function(callers, token) {
  do.call(
    base::on.exit,
    list(
      as.call(list(
        .rxIniDropOnError,
        as.call(list(base::returnValue, .rxIniNoReturn)),
        token,
        callers[-1L]
      )),
      add = TRUE,
      # unwind the stashes of several ini() calls last in, first out
      after = FALSE
    ),
    envir = callers[[1L]]
  )
  invisible()
}

#' Ini block for rxode2/nlmixr models
#'
#' The ini block controls initial conditions for 'theta' (fixed effects),
#' 'omega' (random effects), and 'sigma' (residual error) elements of the model.
#'
#' The \code{ini()} function is used in two different ways.  The main way that
#' it is used is to set the initial conditions and associated attributes
#' (described below) in a model.  The other way that it is used is for updating
#' the initial conditions in a model, often using the pipe operator.
#'
#' 'theta' and 'sigma' can be set using either \code{<-} or \code{=} such as
#' \code{tvCL <- 1} or equivalently \code{tvCL = 1}.  'omega' can be set with a
#' \code{~} such as \code{etaCL ~ 0.1}.
#'
#' Parameters can be named or unnamed (though named parameters are preferred).
#' A named parameter is set using the name on the left of the assignment while
#' unnamed parameters are set without an assignment operator.  \code{tvCL <- 1}
#' would set a named parameter of \code{tvCL} to \code{1}.  Unnamed parameters
#' are set using just the value, such as \code{1}.
#'
#' For some estimation methods, lower and upper bounds can be set for 'theta'
#' and 'sigma' values.  To set a lower and/or upper bound, use a vector of
#' values.  The vector is \code{c(lower, estimate, upper)}.  The vector may be
#' given with just the estimate (\code{estimate}), the lower bound and
#' estimate (\code{c(lower, estimate)}), or all three (\code{c(lower, estimate,
#' upper)}).  To set an estimate and upper bound without a lower bound, set the
#' lower bound to \code{-Inf}, \code{c(-Inf, estimate, upper)}.  When an
#' estimation method does not support bounds, the bounds will be ignored with a
#' warning.
#'
#' 'omega' values can be set as a single value or as the values of a
#' lower-triangular matrix.  The values may be set as either a
#' variance-covariance matrix (the default) or as a correlation matrix
#' for the off-diagonals with the standard deviations on the
#' diagonals.  Names may be set on the left side of the \code{~}.  To
#' set a variance-covariance matrix with variance values of 2 and 3
#' and a covariance of -2.5 use \code{~c(2, 2.5, 3)}.  To set the same
#' matrix with names of \code{iivKa} and \code{iivCL}, use \code{iivKa
#' + iivCL~c(2, 2.5, 3)}.  To set a correlation matrix with standard
#' deviations on the diagonal, use \code{cor()} like \code{iivKa +
#' iivCL~cor(2, -0.5, 3)}.  As of rxode2 3.0 you can also use
#' \code{iivKa ~ 2, iivCL ~ c(2.5, 3)} for covariance matrices as
#' well.
#'
#' Values may be fixed (and therefore not estimated) using either the name
#' \code{fixed} at the end of the assignment or by calling \code{fixed()} as a
#' function for the value to fix.  For 'theta' and 'sigma', either the estimate
#' or the full definition (including lower and upper bounds) may be included in
#' the fixed setting.  For example, the following are all effectively equivalent
#' to set a 'theta' or 'sigma' to a fixed value (because the lower and upper
#' bounds are ignored for a fixed value): \code{tvCL <- fixed(1)}, \code{tvCL <-
#' fixed(0, 1)}, \code{tvCL <- fixed(0, 1, 2)}, \code{tvCL <- c(0, fixed(1),
#' 2)}, or \code{tvCL <- c(0, 1, fixed)}.  For 'omega' assignment, the full
#' block or none of the block must be set as \code{fixed}.  Examples of setting
#' an 'omega' value as fixed are: \code{iivKa~fixed(1)}, \code{iivKa +
#' iivCL~fixed(1, 2, 3)}, or \code{iivKa + iivCL~c(1, 2, 3, fixed)}.  Anywhere
#' that \code{fixed} is used, \code{FIX}, \code{FIXED}, or \code{fix} may be
#' used equivalently.
#'
#' For any value, standard mathematical operators or functions may be used to
#' define the value.  For example, \code{log(2)} and \code{24*30} may be used to
#' define a value anywhere that a number can be used (e.g. lower bound,
#' estimate, upper bound, variance, etc.).
#'
#' Values may be labeled using the \code{label()} function after the assignment.
#' Labels are are used to make reporting easier by giving a human-readable
#' description of the parameter, but the labels do not have any effect on
#' estimation.  The typical way to set a label so that the parameter \code{tvCL}
#' has a label of "Typical Value of Clearance (L/hr)" is \code{tvCL <- 1;
#' label("Typical Value of Clearance (L/hr)")}.
#'
#' Off diagonal values of 'omega' can be set to zero using the
#' \code{diag()} to remove all off-diagonals can be removed with
#' `ini(diag())`.  To remove covariances of 'omega' item with `iivKa`,
#' you can use `|> ini(diag(iivKa))`.  Or to remove covariances that
#' contain either `iivKa` or `iivCl` you can use `|> ini(diag(iivKa,
#' iivCl))`.  For finer control you can remove the covariance between
#' two items (like `iivKa` and `iivCl`) by `|> ini(-cov(iivKa, iivCl))
#'
#' \code{rxode2}/\code{nlmixr2} will attempt to determine some
#' back-transformations for the user.  For example, \code{CL <- exp(tvCL)} will
#' detect that \code{tvCL} must be back-transformed by \code{exp()} for easier
#' interpretation.  When you want to control the back-transformation, you can
#' specify the back-transformation using \code{backTransform()} after the
#' assignment.  For example, to set the
#' back-transformation to \code{exp()}, you can use \code{tvCL <- 1;
#' backTransform(exp())}.
#'
#' @param x expression
#' @param ... Other expressions for `ini()` function
#' @param envir the `environment` in which unevaluated model
#'   expressions is to be evaluated.  May also be `NULL`, a list, a
#'   data frame, a pairlist or an integer as specified to `sys.call`.
#' @inheritParams .iniHandleAppend
#' @return ini block
#' @author Matthew Fidler
#' @family Initial conditions
#' @examples
#' # Set the ini() block in a model
#' one.compartment <- function() {
#'   ini({
#'     tka <- log(1.57); label("Ka")
#'     tcl <- log(2.72); label("Cl")
#'     tv <- log(31.5); label("V")
#'     eta.ka ~ 0.6
#'     eta.cl ~ 0.3
#'     eta.v ~ 0.1
#'     add.sd <- 0.7
#'   })
#'   model({
#'     ka <- exp(tka + eta.ka)
#'     cl <- exp(tcl + eta.cl)
#'     v <- exp(tv + eta.v)
#'     d/dt(depot) = -ka * depot
#'     d/dt(center) = ka * depot - cl / v * center
#'     cp = center / v
#'     cp ~ add(add.sd)
#'   })
#' }
#'
#' # Use piping to update initial conditions
#' one.compartment |> ini(tka <- log(2))
#' one.compartment |> ini(tka <- label("Absorption rate, Ka (1/hr)"))
#' # Move the tka parameter to be just below the tv parameter (affects parameter
#' # summary table, only)
#' one.compartment |> ini(tka <- label("Absorption rate, Ka (1/hr)"), append = "tv")
#' # When programming with rxode2/nlmixr2, it may be easier to pass strings in
#' # to modify the ini
#' one.compartment |> ini("tka <- log(2)")
#' @export
ini <- function(x, ..., envir = parent.frame(), append = NULL) {
  if (is(substitute(x), "{")) {
    .ini <- eval(
      bquote(lotri::lotri(.(substitute(x)), cov = TRUE, rcm = TRUE)),
      envir = envir
    )
    .token <- new.env(parent = emptyenv())
    .token$ini <- .ini
    .token$iniQ <- bquote(.(substitute(x)))
    .token$prev <- .rxState$lastIniToken
    .rxState$lastIni <- .ini
    .rxState$lastIniQ <- .token$iniQ
    .rxState$lastIniToken <- .token
    # the frames calling ini(), innermost first
    .parents <- sys.parents()
    .callers <- list()
    .p <- .parents[sys.nframe()]
    while (.p > 0L) {
      .callers[[length(.callers) + 1L]] <- sys.frame(.p)
      # a function called through a pipe (magrittr, rlang::eval_bare()) can
      # list itself as its parent: step to the frame below so the walk ends.
      # In a lazy multi-step %>% that frame is the next step, which then holds
      # the hand-off in place of the real caller
      .p <- min(.parents[.p], .p - 1L)
    }
    # model() also checks these frames, so a handler lost to the user's own
    # on.exit() cannot leave a stash behind (#2786)
    .token$callers <- .callers
    if (length(.callers) > 0L) {
      .rxIniOnExit(.callers, .token)
    }
    return(invisible(.ini))
  }
  UseMethod("ini")
}

#' Model block for rxode2/nlmixr models
#'
#' @param x model expression
#'
#' @param ... Other arguments
#'
#' @param append This is a boolean to determine if the lines are
#'   appended in piping.  The possible values for this is:
#'
#'  - `TRUE` which is when the lines are appended to the model instead of replaced
#'  - `FALSE` when the lines are replaced in the model (default)
#'  - `NA` is when the lines are pre-pended to the model instead of replaced
#'  - `lhs expression`, which will append the lines after the last observed line of the expression `lhs`
#'
#' @param auto This boolean tells if piping automatically selects the
#'   parameters should be characterized as a population parameter,
#'   between subject variability, or a covariate.  When `TRUE` this
#'   automatic selection occurs.  When `FALSE` this automatic
#'   selection is turned off and everything is added as a covariate
#'   (which can be promoted to a parameter with the `ini` statement).
#'   By default this is `TRUE`, but it can be changed by
#'   `options(rxode2.autoVarPiping=FALSE)`.
#'
#'
#' @param cov is a character vector of variables that should be
#'   assumed to be covariates.  This will override automatic promotion
#'   to a population parameter estimate (or an eta)
#'
#' @param envir the `environment` in which unevaluated model
#'   expressions is to be evaluated.  May also be `NULL`, a list, a
#'   data frame, a pairlist or an integer as specified to `sys.call`.
#'
#' @return Model block with ini information included.  `ini` must be
#'   called before `model` block
#'
#' @author Matthew Fidler
#'
#' @export
#' @examples
#' \donttest{
#' mod <- function() {
#'   ini({
#'     tka <- log(1.1)
#'     tcl <- log(3)
#'     tv <- log(30)
#'     eta.cl ~ 0.1
#'     add.sd <- 0.7
#'   })
#'   model({
#'     ka <- exp(tka)
#'     cl <- exp(tcl + eta.cl)
#'     v <- exp(tv)
#'     d/dt(depot) <- -ka * depot
#'     d/dt(central) <- ka * depot - cl / v * central
#'     cp <- central / v
#'     cp ~ add(add.sd)
#'   })
#' }
#' # extract the model block
#' model(mod)
#' # replace a line; the new parameter tcl.wt is added to ini()
#' mod |> model(cl <- exp(tcl + eta.cl) * (WT / 70)^tcl.wt)
#' # append a line after cp
#' mod |> model(auc <- cp * 12, append = cp)
#' }
model <- function(
  x,
  ...,
  append = FALSE,
  auto = getOption("rxode2.autoVarPiping", TRUE),
  cov = NULL,
  envir = parent.frame()
) {
  if (is(substitute(x), "{")) {
    .funExpr <- try(as.list(with(envir, match.call()))[[1]], silent = TRUE)
    if (inherits(.funExpr, "try-error")) {
      .funName <- NULL
    } else {
      .funName <- try(.rxModelNameFromExpr(.funExpr, envir = envir), silent = TRUE)
      if (inherits(.funName, "try-error")) {
        .funName <- NULL
      }
      # the user function environment follows the model function itself, which
      # is only known when it was called by name
      if (
        is.symbol(.funExpr) &&
          exists(as.character(.funExpr), envir = parent.env(envir))
      ) {
        .udfEnvLocal(parent.env(envir))
      }
    }
    .iniLost <- .rxIniDropOrphaned()
    .ini <- .rxState$lastIni
    .iniQ <- .rxState$lastIniQ
    if (is.null(.ini)) {
      .ini <- data.frame(
        ntheta = integer(0),
        neta1 = numeric(0),
        neta2 = numeric(0),
        name = character(0),
        lower = numeric(0),
        est = numeric(0),
        upper = numeric(0),
        fix = logical(0),
        label = character(0),
        backTransform = character(0),
        condition = character(0),
        err = character(0)
      )
      .iniQ <- NULL
      ## stop("ini({}) block must be called before the model block",
      ##      call.=FALSE)
    }
    .rxState$lastIni <- NULL
    .rxState$lastIniQ <- NULL
    .rxState$lastIniToken <- NULL
    .rxIniWarnLost(.iniLost)
    # user functions the model function defines or encloses live in the model
    # (its meta), are found first and are converted to C for this model only
    # (#1416)
    .meta <- new.env(parent = emptyenv())
    .closure <- .udfEnv$modelFunEnv
    .udfEnv$modelFunEnv <- NULL
    if (!is.environment(.closure)) {
      .closure <- parent.env(envir)
    }
    .udfModelRebind(envir, .closure)
    .udfFuns <- .udfModelFuns(substitute(x), envir, .closure)
    for (.i in ls(.udfFuns, all.names = TRUE)) {
      assign(.i, get(.i, envir = .udfFuns), envir = .meta)
    }
    .udfModelLocal(.meta)
    # grid sizes given by fixed ini() values are resolved before parsing
    .x <- .rxPdeIniGrid(substitute(x), .ini)
    .mod <- eval(bquote(.errProcessExpression(quote(.(.x)), .ini)))
    .rxPdeIniGridTag(.mod, .x)
    .mod <- .rxMuRef(.mod)
    if (!identical(envir, globalenv())) {
      for (.i in ls(envir, all.names = TRUE)) {
        if (.i != ".simModelBase") {
          assign(.i, get(.i, envir), .meta)
        }
      }
    }
    .mod$meta <- .meta
    .mod$sticky <- character(0)
    .w <- which(!is.na(.mod$iniDf$err) & !is.na(.mod$iniDf$neta1))
    if (length(.w) > 0) {
      stop(
        "the parameter(s) '",
        paste(.mod$iniDf$name[.w], collapse = "', '"),
        "' cannot be an error and between subject variability",
        call. = FALSE
      )
    }
    .rxUiIovLocf(.mod$iniDf, .mod$mv0)
    assign("modelName", .funName, envir = .mod)
    class(.mod) <- "rxUi"
    ## let packages attach parse-time state to the freshly assembled ui.  This
    ## MUST run before rxUiCompress(): a compressed ui is a list, and
    ## rxUiDecompress() returns a fresh environment on every call, so an
    ## in-place assignment made any later is invisible to the caller.
    .rxRunUiAssembledHooks(.mod)
    return(rxUiCompress(.mod))
  }
  on.exit(
    {
      .varSelect$cov <- NULL
    },
    add = TRUE
  )
  UseMethod("model")
}

#' @export
#' @rdname model
model.default <- function(x, ..., append = FALSE, cov = NULL, envir = parent.frame()) {
  stop("rxode2 does not know how to handle this model statement")
}

#' @export
print.rxUi <- function(x, ...) {
  .md <- x$modelDesc
  cat(
    cli::cli_format_method({
      cli::cli_h1("{.md}")
    }),
    "\n"
  )
  .theta <- x$theta
  .omega <- x$omega
  if (length(x$iniDf$cond) > 0) {
    cat(
      cli::cli_format_method({
        cli::cli_h2("Initalization:")
      }),
      "\n"
    )
  }
  if (length(.theta) > 0) {
    cat(paste0(crayon::bold("Fixed Effects"), " (", crayon::bold$blue("$theta"), "):"), "\n")
    print(.theta)
  }
  if (!is.null(dim(.omega))) {
    if (dim(.omega)[1] > 0) {
      cat(paste0("\n", crayon::bold("Omega"), " (", crayon::bold$blue("$omega"), "):"), "\n")
      print(.omega)
    }
  }
  if (length(x$state) > 0) {
    cat(
      paste0(crayon::bold("\nStates"), " (", crayon::bold$blue("$state"), " or ", crayon::bold$blue("$stateDf"), "):"),
      "\n"
    )
    print(rxUiGet.stateDf(list(x, TRUE)))
  }
  # Multiple Endpoint
  .me <- x$multipleEndpoint
  if (!is.null(.me)) {
    .met <- crayon::bold("Multiple Endpoint Model")
    .med <- crayon::bold$blue("$multipleEndpoint")
    cat(
      cli::cli_format_method({
        cli::cli_h2("{.met} ({.med}):")
      }),
      "\n"
    )
    print(.me)
    if (getOption("rxode2.combine.dvid", TRUE)) {
      cat("  * If dvids are outside this range, all dvids are re-numered sequentially, ie 1,7, 10 becomes 1,2,3 etc\n")
    }
    cat("\n")
  }

  # muRefTable
  .mu <- x$muRefTable
  if (!is.null(.mu)) {
    .muU <- crayon::bold(paste0(ifelse(use.utf(), "\u03bc", "mu"), "-referencing"))
    .muR <- crayon::bold$blue("$muRefTable")
    cat(
      cli::cli_format_method({
        cli::cli_h2("{.muU} ({.muR}):")
      }),
      "\n"
    )
    print(.mu)
    cat("\n")
  }
  cat(cli::cli_format_method({
    cli::cli_h2("Model (Normalized Syntax):")
  }))
  cat("\nfunction() ")
  print(as.call(x$funPrint))
  return(invisible(x))
}

#' Compress/Decompress `rxode2` ui
#'
#'
#' @param ui rxode2 ui object
#' @return A compressed or decompressed rxui object
#' @author Matthew L. Fidler
#' @export
#' @examples
#' one.cmt <- function() {
#'   ini({
#'     ## You may label each parameter with a comment
#'     tka <- 0.45 # Log Ka
#'     tcl <- log(c(0, 2.7, 100)) # Log Cl
#'     ## This works with interactive models
#'     ## You may also label the preceding line with label("label text")
#'     tv <- 3.45; label("log V")
#'     ## the label("Label name") works with all models
#'     eta.ka ~ 0.6
#'     eta.cl ~ 0.3
#'     eta.v ~ 0.1
#'     add.sd <- 0.7
#'   })
#'   model({
#'     ka <- exp(tka + eta.ka)
#'     cl <- exp(tcl + eta.cl)
#'     v <- exp(tv + eta.v)
#'     linCmt() ~ add(add.sd) | tmp
#'   })
#' }
#'
#' f <- rxode2(one.cmt)
#' print(class(f))
#' print(is.environment(f))
#'
#' f  <- rxUiDecompress(f)
#' print(class(f))
#' print(is.environment(f))
#'
#' f  <- rxUiCompress(f)
#' print(class(f))
#' print(is.environment(f))
#'
#' @family Model UI and piping
rxUiDecompress <- function(ui) {
  if (!inherits(ui, "rxUi")) {
    return(ui)
  }
  if (is.environment(ui)) {
    return(ui)
  }
  if (inherits(ui, "raw")) {
    rxReq("qs")
    warning("decompression of an rxUi object from rxode2 < 4.0 requires qs which is not on CRAN", call. = FALSE)
    .ret <- .Call(`_rxode2_qsDes`, ui)
  } else if (is.list(ui)) {
    .ret <- list2env(ui, parent = emptyenv())
  }
  class(.ret) <- "rxUi"
  .ret
}

#' @rdname rxUiDecompress
#' @export
rxUiCompress <- function(ui) {
  if (!inherits(ui, "rxUi")) {
    return(ui)
  }
  if (is.environment(ui)) {
    .ls <- ls(ui, all.names = TRUE)
    .ret <- lapply(.ls, function(nm) {
      get(nm, ui)
    })
    names(.ret) <- .ls
    class(.ret) <- c("rxUi", "list")
    return(.ret)
  }
  ui
}
