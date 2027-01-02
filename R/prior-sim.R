## Reading the `ini({})` block priors for simulation
##
## The specification half of prior support lives in 'lotri', which parses
## `prior(name) ~ dist(...)` and stores it as the `prior` column of
## `$iniDf`.  Nothing here parses a prior; this turns the stored priors
## into the pieces `rxSolve()` needs to simulate from them:
##
## - a `thetaMat` for the population parameters (a NONMEM `$THETAPV`)
## - one degrees of freedom per omega block (a NONMEM `$OMEGAPD`)
##
## A prior must never be silently ignored, so anything this cannot turn
## into one of those is an error naming the parameter.

#' Prior distributions this can simulate from
#'
#' Normal and multivariate normal give the `thetaMat`; the Wishart family
#' gives the omega degrees of freedom.  Every other distribution 'lotri'
#' accepts is a clear error rather than a silent omission.
#'
#' @noRd
.rxPriorSimStanNames <- c(.rxNormalPriorStanNames, .rxOmegaDfStanNames)

#' Parse a stored prior into its pieces
#'
#' @param prior prior as stored in the `prior` column
#' @return list with `fn` (as written), `stanName` and `args` (a list of
#'   language objects), or `NULL` when the text is not a call
#' @noRd
#' @author Matthew L. Fidler
.rxPriorParse <- function(prior) {
  .e <- try(str2lang(prior), silent = TRUE)
  if (inherits(.e, "try-error") || !is.call(.e)) {
    return(NULL)
  }
  .fn <- as.character(.e[[1]])
  if (length(.fn) != 1L) {
    return(NULL)
  }
  list(fn = .fn, stanName = .rxPriorStanName(.fn), args = as.list(.e)[-1])
}

#' Names of the covariance a stored prior carries
#'
#' `multiNormal(mu, lotri(a + b ~ c(...)))` keeps its covariance as the
#' 'lotri' expression that built it, which names every member of the
#' block in order.  This is how the members of a block are recovered,
#' since a block prior is stored only once.
#'
#' @param prior prior as stored in the `prior` column
#' @return character vector of names, or `NULL`
#' @noRd
#' @author Matthew L. Fidler
.rxPriorCovNames <- function(prior) {
  .p <- .rxPriorParse(prior)
  if (is.null(.p)) {
    return(NULL)
  }
  for (.a in .p$args) {
    if (!(is.call(.a) && identical(.a[[1]], quote(`lotri`)))) {
      next
    }
    .b <- .a[[2]]
    if (is.call(.b) && identical(.b[[1]], quote(`{`))) {
      .b <- .b[[2]]
    }
    if (!(is.call(.b) && identical(.b[[1]], quote(`~`)))) {
      return(NULL)
    }
    return(all.vars(.b[[2]]))
  }
  NULL
}

#' Environment a stored prior's arguments are evaluated in
#'
#' A prior is data, not user code, so it is evaluated somewhere with the
#' one function it can legitimately call -- `lotri()`, which is how a
#' covariance is stored -- on top of the base environment, rather than in
#' the caller's frame.
#'
#' @return an environment
#' @noRd
#' @author Matthew L. Fidler
.rxPriorEvalEnv <- function() {
  .e <- new.env(parent = baseenv())
  assign("lotri", lotri::lotri, envir = .e)
  .e
}

#' The covariance matrix a `multiNormal()` prior carries
#'
#' @param prior prior as stored in the `prior` column
#' @return numeric matrix with dimnames, or `NULL`
#' @noRd
#' @author Matthew L. Fidler
.rxPriorCovMat <- function(prior) {
  .p <- .rxPriorParse(prior)
  if (is.null(.p)) {
    return(NULL)
  }
  for (.a in .p$args) {
    if (!(is.call(.a) && identical(.a[[1]], quote(`lotri`)))) {
      next
    }
    .m <- try(as.matrix(eval(.a, envir = .rxPriorEvalEnv())), silent = TRUE)
    if (inherits(.m, "try-error")) {
      return(NULL)
    }
    return(.m)
  }
  NULL
}

#' Complain about a prior this cannot simulate from
#'
#' @param name parameter name(s)
#' @param prior prior as stored in the `prior` column
#' @param why one line saying what is wrong
#' @return nothing, called for the error
#' @noRd
#' @author Matthew L. Fidler
.rxPriorStop <- function(name, prior, why) {
  stop(
    "cannot simulate from the prior on '",
    paste(name, collapse = "', '"),
    "' (",
    paste(prior, collapse = ", "),
    "): ",
    why,
    call. = FALSE
  )
}

#' What each name a prior can be written on is worth
#'
#' A prior's mean has to be what the model already says the entry is: the
#' initial estimate for a population parameter, and the omega value for an
#' `om.` omega element.  This is the lookup both come from.
#'
#' @param ui rxode2 ui model
#' @return named numeric, keyed by parameter name and by `om.<eta>`
#' @noRd
#' @author Matthew L. Fidler
.rxPriorEstLookup <- function(ui) {
  .iniDf <- ui$iniDf
  .ret <- setNames(.iniDf$est, .iniDf$name)
  .d <- which(!is.na(.iniDf$neta1) & .iniDf$neta1 == .iniDf$neta2)
  if (length(.d) > 0L) {
    .ret <- c(.ret, setNames(.iniDf$est[.d], paste0("om.", .iniDf$name[.d])))
  }
  .ret
}

#' Which omega element does each `om.` name address?
#'
#' `om.eta.cl` is the omega element of `eta.cl`, which is its diagonal --
#' an off diagonal has no `om.` spelling, so a joint prior covers the
#' omega variances rather than every element of the matrix.
#'
#' @param ui rxode2 ui model
#' @param nm character vector of `om.` prefixed names
#' @return data frame with `name`, `neta1` and `neta2`
#' @noRd
#' @author Matthew L. Fidler
.rxPriorOmegaElPos <- function(ui, nm) {
  .iniDf <- ui$iniDf
  .d <- which(!is.na(.iniDf$neta1) & .iniDf$neta1 == .iniDf$neta2)
  .idx <- setNames(.iniDf$neta1[.d], paste0("om.", .iniDf$name[.d]))
  .i <- unname(.idx[nm])
  if (anyNA(.i)) {
    stop("prior given for unknown omega element(s): '", paste(nm[is.na(.i)], collapse = "', '"), "'", call. = FALSE)
  }
  data.frame(name = nm, neta1 = .i, neta2 = .i, stringsAsFactors = FALSE)
}

#' Which `iniDf` rows carry a prior that goes into the `thetaMat`
#'
#' @param iniDf `ui$iniDf`
#' @return integer row indices
#' @noRd
#' @author Matthew L. Fidler
.rxPriorThetaRows <- function(iniDf) {
  if (!any(names(iniDf) == "prior")) {
    return(integer(0))
  }
  ## an omega row carrying a Wishart is degrees of freedom, not a normal
  ## prior, and is handled by `.rxPriorOmegaNu()`
  which(!is.na(iniDf$prior) & (is.na(iniDf$neta1) | .rxPriorIsNormal(iniDf$prior)))
}

#' The `thetaMat` the model's normal priors describe
#'
#' Each normal prior contributes its variance and each `multiNormal()` its
#' whole block, so the result is block diagonal over the entries that
#' carry a prior.  An `om.` name is an omega element rather than a
#' population parameter, and a block may mix the two -- that joint
#' variance over the thetas and the omega values is what NONMEM calls
#' `TNPRI`.
#'
#' The prior mean has to be what the model already says the entry is,
#' since the draw is added to that value; a prior centered anywhere else
#' is an error rather than a silently different simulation.
#'
#' @param ui rxode2 ui model
#' @return list with `thetaMat` (named matrix, or `NULL`), `theta` (the
#'   entries it covers) and `omegaEl` (the omega elements among them, or
#'   `NULL`)
#' @noRd
#' @author Matthew L. Fidler
.rxPriorThetaMat <- function(ui) {
  .iniDf <- ui$iniDf
  .w <- .rxPriorThetaRows(.iniDf)
  if (length(.w) == 0L) {
    return(list(thetaMat = NULL, theta = NULL, omegaEl = NULL))
  }
  .est <- .rxPriorEstLookup(ui)
  .blocks <- list()
  .seen <- character(0)
  for (.i in .w) {
    ## a prior on an omega row is on that row's omega *element*, which is
    ## spelled with the `om.` prefix
    .name <- .iniDf$name[.i]
    if (!is.na(.iniDf$neta1[.i])) {
      if (.iniDf$neta1[.i] != .iniDf$neta2[.i]) {
        ## a marginal prior on an omega COVARIANCE element is supported for
        ## estimation-time priors (rxPriorLogDensity()/rxPriorBuildSpec()),
        ## but not yet here: the draw this function sets up is added to the
        ## model's own initial estimate (see this function's own doc above),
        ## and .rxPriorEstLookup()/.rxPriorOmegaElPos() only ever populate a
        ## DIAGONAL "om.<eta>" key -- proceeding would silently skip the
        ## mean assertion below (the covariance element has no lookup entry)
        ## and later fail with a confusing "unknown omega element" instead
        ## of this explicit, accurate one.
        .rxPriorStop(
          .iniDf$name[.i],
          .iniDf$prior[.i],
          paste0(
            "prior simulation does not yet support a marginal ",
            "prior on an off-diagonal omega covariance element ",
            "(estimation-time priors are unaffected)"
          )
        )
      }
      .name <- paste0("om.", .name)
    }
    .prior <- .iniDf$prior[.i]
    if (.name %in% .seen) {
      next
    }
    .p <- .rxPriorParse(.prior)
    if (is.null(.p) || is.na(.p$stanName)) {
      .rxPriorStop(.name, .prior, "the distribution is not known to 'lotri'")
    }
    if (!(.p$stanName %in% .rxNormalPriorStanNames)) {
      .rxPriorStop(
        .name,
        .prior,
        paste0("only normal and multivariate normal priors can be ", "simulated on a population parameter")
      )
    }
    ## a `std_normal()` has no arguments to read, so it is a unit normal
    ## on something whose value must therefore be zero
    if (.p$stanName == "multi_normal") {
      .nm <- .rxPriorCovNames(.prior)
      .cov <- .rxPriorCovMat(.prior)
      if (is.null(.nm) || is.null(.cov)) {
        .rxPriorStop(.name, .prior, "the covariance could not be read back")
      }
      .mu <- try(eval(.p$args[[1]], envir = .rxPriorEvalEnv()), silent = TRUE)
      if (inherits(.mu, "try-error")) {
        .rxPriorStop(.nm, .prior, "the mean vector could not be read back")
      }
      .mu <- rep_len(as.double(.mu), length(.nm))
      .rxPriorAssertMean(.nm, .prior, .mu, .est)
      dimnames(.cov) <- list(.nm, .nm)
      .blocks[[length(.blocks) + 1L]] <- .cov
      .seen <- c(.seen, .nm)
    } else {
      .mu <- 0.0
      .sd <- 1.0
      if (.p$stanName == "normal") {
        .mu <- try(eval(.p$args[[1]], envir = .rxPriorEvalEnv()), silent = TRUE)
        .sd <- try(eval(.p$args[[2]], envir = .rxPriorEvalEnv()), silent = TRUE)
        if (inherits(.mu, "try-error") || inherits(.sd, "try-error")) {
          .rxPriorStop(.name, .prior, "the mean and sd could not be read back")
        }
      }
      .rxPriorAssertMean(.name, .prior, as.double(.mu), .est)
      .m <- matrix(as.double(.sd)^2, 1L, 1L, dimnames = list(.name, .name))
      .blocks[[length(.blocks) + 1L]] <- .m
      .seen <- c(.seen, .name)
    }
  }
  if (length(.blocks) == 0L) {
    return(list(thetaMat = NULL, theta = NULL, omegaEl = NULL))
  }
  .om <- .seen[grepl("^om[.].", .seen)]
  list(
    thetaMat = .rxPriorBlockDiag(.blocks),
    theta = data.frame(name = .seen, est = unname(.est[.seen]), stringsAsFactors = FALSE),
    omegaEl = if (length(.om) == 0L) NULL else .rxPriorOmegaElPos(ui, .om)
  )
}

#' The prior mean has to be the initial estimate
#'
#' @param name parameter name(s)
#' @param prior prior as stored in the `prior` column
#' @param mu numeric mean(s) the prior gives
#' @param est named numeric vector of initial estimates
#' @return nothing, called for the error
#' @noRd
#' @author Matthew L. Fidler
.rxPriorAssertMean <- function(name, prior, mu, est) {
  .e <- unname(est[name])
  .bad <- which(!is.na(.e) & abs(mu - .e) > 1e-8)
  if (length(.bad) == 0L) {
    return(invisible())
  }
  .rxPriorStop(
    name[.bad],
    prior,
    paste0(
      "the prior mean (",
      paste(mu[.bad], collapse = ", "),
      ") is not the initial estimate (",
      paste(.e[.bad], collapse = ", "),
      "); prior simulation samples around the estimate, so ",
      "either move the estimate or drop the mean from the prior"
    )
  )
}

#' Assemble named blocks into one block diagonal matrix
#'
#' @param blocks list of named square matrices
#' @return one named square matrix
#' @noRd
#' @author Matthew L. Fidler
.rxPriorBlockDiag <- function(blocks) {
  .nm <- unlist(lapply(blocks, function(b) dimnames(b)[[1]]), use.names = FALSE)
  .ret <- matrix(0.0, length(.nm), length(.nm), dimnames = list(.nm, .nm))
  for (.b in blocks) {
    .i <- dimnames(.b)[[1]]
    .ret[.i, .i] <- .b
  }
  .ret
}

#' The explicit scale matrix an inverse-Wishart prior carries
#'
#' `invWishart(nu, Sigma)` stores its scale as written: a number for a 1x1
#' block, else a matrix or `lotri()` expression.  A named scale is put in the
#' order of the block; an unnamed one is taken to be in that order already.
#'
#' @param p parsed prior from `.rxPriorParse()`
#' @param prior prior as stored in the `prior` column
#' @param names names of the omega block, in order
#' @param stopFun function of `(name, prior, why)` that raises the error
#' @return numeric matrix named by `names`, or `NULL` when the prior gives
#'   only its degrees of freedom
#' @noRd
#' @author Matthew L. Fidler
.rxPriorOmegaScale <- function(p, prior, names, stopFun = .rxPriorStop) {
  if (length(p$args) < 2L) {
    return(NULL)
  }
  .m <- try(eval(p$args[[2]], envir = .rxPriorEvalEnv()), silent = TRUE)
  if (inherits(.m, "try-error") || !is.numeric(.m) || !(is.matrix(.m) || length(.m) == 1L)) {
    stopFun(names, prior, "the scale has to be a number, a matrix or a 'lotri()' matrix")
  }
  .m <- as.matrix(.m)
  .n <- length(names)
  if (!identical(dim(.m), c(.n, .n))) {
    stopFun(
      names,
      prior,
      paste0("the scale matrix is ", nrow(.m), "x", ncol(.m), ", but the omega block is ", .n, "x", .n)
    )
  }
  .dn <- Filter(Negate(is.null), dimnames(.m))
  if (length(.dn) > 0L) {
    if (!setequal(.dn[[1]], names) || !all(vapply(.dn, identical, logical(1), .dn[[1]]))) {
      stopFun(names, prior, "the names of the scale matrix are not the names of the omega block")
    }
    .o <- match(names, .dn[[1]])
    .m <- .m[.o, .o, drop = FALSE]
  }
  .m <- matrix(as.double(.m), .n, .n, dimnames = list(names, names))
  if (!all(is.finite(.m)) || !isSymmetric(.m) || inherits(try(chol(.m), silent = TRUE), "try-error")) {
    stopFun(names, prior, "the scale matrix is not symmetric positive definite")
  }
  .m
}

#' The matrix an omega block is drawn around
#'
#' @param blk the block at its estimate
#' @param x the block's entry of `.rxPriorOmegaNu()`
#' @return the explicit prior scale in the order of `blk`, or `blk` when there
#'   is none or `cvPost()` does not draw the block (`nu <= 1`)
#' @noRd
#' @author Matthew L. Fidler
.rxPriorOmegaCenter <- function(blk, x) {
  if (is.null(x$scale) || x$nu <= 1) {
    return(blk)
  }
  .nm <- dimnames(blk)[[1]]
  x$scale[.nm, .nm, drop = FALSE]
}

#' The prior degrees of freedom of each omega block
#'
#' `prior(eta.cl, eta.v) ~ invWishart(4)` says the block itself is the
#' inverse Wishart scale matrix and 4 is its degrees of freedom, which is
#' the `$OMEGAP`/`$OMEGAPD` pair of a NONMEM `NWPRI` model; a second
#' argument gives the scale matrix instead of the block.  'lotri'
#' stores it on the first diagonal element of the block.
#'
#' @param ui rxode2 ui model
#' @return list of `list(names=, nu=, scale=)`, one entry per omega block that
#'   carries degrees of freedom (`scale` is `NULL` unless the prior gives
#'   one); empty when none do
#' @noRd
#' @author Matthew L. Fidler
.rxPriorOmegaNu <- function(ui) {
  .omega <- ui$omega
  ## a conditioned model carries the omega as a 'lotri' of nesting
  ## levels; the blocks are one level down, but a prior still names its
  ## block the same way, so flatten to blocks and treat both alike
  if (inherits(.omega, "lotri")) {
    .blks <- unlist(lapply(.omega, lotri::lotriMatInv), recursive = FALSE)
  } else if (!is.matrix(.omega) || dim(.omega)[1] == 0L) {
    return(list())
  } else {
    .blks <- lotri::lotriMatInv(.omega)
  }
  .iniDf <- ui$iniDf
  .w <- which(!is.na(.iniDf$neta1) & .iniDf$neta1 == .iniDf$neta2)
  .prior <- setNames(.iniDf$prior[.w], .iniDf$name[.w])
  .ret <- list()
  for (.blk in .blks) {
    .nm <- dimnames(.blk)[[1]]
    .p <- .prior[.nm[1]]
    if (is.na(.p)) {
      next
    }
    .info <- .rxPriorParse(.p)
    if (is.null(.info) || is.na(.info$stanName) || !(.info$stanName %in% .rxOmegaDfStanNames)) {
      next
    }
    .nu <- try(eval(.info$args[[1]], envir = .rxPriorEvalEnv()), silent = TRUE)
    if (inherits(.nu, "try-error") || length(.nu) != 1L || !is.finite(.nu)) {
      .rxPriorStop(.nm, .p, "the degrees of freedom could not be read back")
    }
    ## 'lotri' checks this when the prior is written, but a piped model
    ## can reach here with a block that grew after the prior was set
    if (.nu <= length(.nm) - 1) {
      .rxPriorStop(
        .nm,
        .p,
        paste0(
          "an inverse Wishart on a ",
          length(.nm),
          "x",
          length(.nm),
          " block needs degrees of freedom ",
          "greater than ",
          length(.nm) - 1,
          ", but ",
          .nu,
          " was given"
        )
      )
    }
    .scale <- if (identical(.info$stanName, "inv_wishart")) .rxPriorOmegaScale(.info, .p, .nm)
    .ret[[length(.ret) + 1L]] <- list(names = .nm, nu = as.double(.nu), scale = .scale)
  }
  .ret
}

#' Reject the models this cannot simulate priors for
#'
#' A prior must never be silently ignored, so a model whose priors would
#' not reach the draw is an error rather than a quietly unpriored solve.
#'
#' @param ui rxode2 ui model
#' @param ctl `rxControl` list
#' @param omegaPrior does the model put a prior on an omega block, or on
#'   omega entries carried in the `thetaMat`
#' @return nothing, called for the error
#' @noRd
#' @author Matthew L. Fidler
.rxPriorSimAssertSupported <- function(ui, ctl, omegaPrior = TRUE) {
  .iniDf <- ui$iniDf
  ## A conditioned block (`eta ~ 0.1 | id`, `| occ`) carries `$omega` as a
  ## 'lotri' of nesting levels rather than a plain matrix.  That is
  ## supported -- `.rxPriorOmegaNested()` puts each prior's degrees of
  ## freedom on its level and errors on the cases a level cannot express
  ## -- so there is nothing to reject here.
  ##
  ## A chunked solve pre-draws its parameters in `rxOom` and strips the
  ## omega from what each chunk is given.  The theta half of a prior is a
  ## `thetaMat`, which that pre-draw covers, so a prior on the population
  ## parameters alone is fine.  Its omega half rides on
  ## `priorOmega`/`priorOmegaEl`, which the exported `rxSimThetaOmega()` the
  ## pre-draw calls cannot take -- so that half would never be drawn from.
  if (omegaPrior && (!is.null(ctl$file) || !is.null(ctl$chunkSize))) {
    stop(
      "prior simulation does not yet support a prior on an omega block ",
      "under a chunked solve ('file=' or 'chunkSize='): the one draw every ",
      "chunk shares is made through 'rxSimThetaOmega()', which has no ",
      "argument for it, so it would be dropped without warning",
      call. = FALSE
    )
  }
  invisible()
}

#' Everything `rxSolve()` needs to simulate from a model's priors
#'
#' @param ui rxode2 ui model
#' @param ctl `rxControl` list
#' @param theta when `FALSE` the priors that make the `thetaMat` are
#'   skipped, so a given `thetaMat` is not blocked by them
#' @return `NULL` when the model carries no prior this uses, else a list
#'   with `thetaMat`, `theta`, `omegaNu` and `omegaEl`
#' @noRd
#' @author Matthew L. Fidler
.rxPriorSimSpec <- function(ui, ctl = NULL, theta = TRUE) {
  .iniDf <- ui$iniDf
  if (is.null(.iniDf) || !any(names(.iniDf) == "prior") || !any(!is.na(.iniDf$prior))) {
    return(NULL)
  }
  .th <- if (theta) {
    .rxPriorThetaMat(ui)
  } else {
    list(thetaMat = NULL, theta = NULL, omegaEl = NULL)
  }
  .nu <- .rxPriorOmegaNu(ui)
  ## asked after the pieces are built rather than before: only the omega
  ## half of a prior is what a chunked solve cannot carry
  .rxPriorSimAssertSupported(
    ui,
    ctl,
    omegaPrior = length(.nu) > 0L ||
      !is.null(.th$omegaEl)
  )
  if (is.null(.th$thetaMat) && length(.nu) == 0L) {
    return(NULL)
  }
  list(thetaMat = .th$thetaMat, theta = .th$theta, omegaNu = .nu, omegaEl = .th$omegaEl)
}

#' Turn the per-block prior degrees of freedom into a 'lotri' omega
#'
#' `cvPost()` already draws per-block: given a 'lotri' it ignores the
#' scalar `nu` argument and reads each block's own from
#' `attr(omega, "lotri")[[block]]$nu`, then reassembles the full matrix.
#' So the whole of the `NWPRI` omega half is handing it an omega shaped
#' that way, which is what this builds.
#'
#' @param ui rxode2 ui model
#' @param omegaNu list from `.rxPriorOmegaNu()`
#' @return a `lotri` object carrying one `nu` per block, or `NULL` when
#'   no block has degrees of freedom
#' @noRd
#' @author Matthew L. Fidler
.rxPriorOmegaLotri <- function(ui, omegaNu) {
  if (length(omegaNu) == 0L) {
    return(NULL)
  }
  .omega <- ui$omega
  if (inherits(.omega, "lotri")) {
    return(.rxPriorOmegaNested(.omega, omegaNu))
  }
  if (!is.matrix(.omega) || dim(.omega)[1] == 0L) {
    return(NULL)
  }
  ## the prior attributes would otherwise travel with the matrix and be
  ## re-read downstream as if they were the block structure
  attributes(.omega) <- attributes(.omega)[c("dim", "dimnames")]
  .nu <- setNames(vapply(omegaNu, function(x) x$nu, double(1)), vapply(omegaNu, function(x) x$names[1], character(1)))
  .blk <- lotri::lotriMatInv(.omega)
  names(.blk) <- paste0("blk", seq_along(.blk))
  ## a block with no prior keeps `nu = 1`, which is how `cvPost()` spells
  ## "leave this one at its point estimate"
  .lst <- setNames(
    lapply(.blk, function(b) {
      list(nu = unname(.nu[dimnames(b)[[1]][1]]))
    }),
    names(.blk)
  )
  .lst <- lapply(.lst, function(x) {
    if (is.na(x$nu)) list(nu = 1.0) else x
  })
  names(omegaNu) <- names(.nu)
  .ret <- lapply(.blk, function(b) .rxPriorOmegaCenter(b, omegaNu[[dimnames(b)[[1]][1]]]))
  attr(.ret, "lotri") <- .lst
  attr(.ret, "start") <- 1L
  class(.ret) <- "lotri"
  .ret
}

#' Attach the prior degrees of freedom to a nested omega
#'
#' A conditioned model (`eta ~ 0.1 | occ`) already carries its omega as a
#' 'lotri' whose elements are the nesting levels, and `expandPars_()`
#' honors a `nu` on each of those levels -- it splits the levels with
#' `lotriSep()`, which carries the attribute through, and draws each
#' level that has `nu > 1`.  So the whole job here is deciding which
#' level each prior belongs to.
#'
#' Levels are drawn whole, which is the constraint that shapes the rest.
#' `cvPost()` applies one inverse-Wishart to the entire level matrix, so
#' a level holding two independent blocks comes back *correlated* -- the
#' flat path avoids that by splitting into blocks and giving each its
#' own `nu`, but a nesting level has nowhere to put a second `nu`.  A
#' prior that would only cover part of its level is therefore an error
#' rather than a draw that quietly correlates parameters the model
#' declared independent, or that redraws blocks with no prior at all.
#'
#' @param omega `ui$omega`, a 'lotri' with one element per nesting level
#' @param omegaNu list from `.rxPriorOmegaNu()`
#' @return the same 'lotri' carrying one `nu` per level, or `NULL`
#' @noRd
#' @author Matthew L. Fidler
.rxPriorOmegaNested <- function(omega, omegaNu) {
  .cnd <- names(omega)
  if (is.null(.cnd) || length(.cnd) == 0L) {
    return(NULL)
  }
  .lst <- attr(omega, "lotri")
  if (is.null(.lst)) {
    .lst <- setNames(vector("list", length(.cnd)), .cnd)
  }
  .used <- rep(FALSE, length(omegaNu))
  for (.i in seq_along(.cnd)) {
    .nm <- dimnames(omega[[.cnd[.i]]])[[1]]
    .cur <- .lst[[.cnd[.i]]]
    if (is.null(.cur)) {
      .cur <- list()
    }
    .here <- vapply(omegaNu, function(x) any(x$names %in% .nm), logical(1))
    if (!any(.here)) {
      ## no prior at this level, so `nu = 1`: leave it at the estimate
      .cur$nu <- 1.0
      .lst[[.cnd[.i]]] <- .cur
      next
    }
    .w <- which(.here)
    for (.j in .w) {
      if (!all(omegaNu[[.j]]$names %in% .nm)) {
        stop(
          "the prior on '",
          paste(omegaNu[[.j]]$names, collapse = ", "),
          "' spans more than one nesting level, so it cannot be drawn ",
          "as one block; give each level its own prior",
          call. = FALSE
        )
      }
    }
    if (length(.w) > 1L) {
      stop(
        "the '",
        .cnd[.i],
        "' level has more than one prior ('",
        paste(vapply(omegaNu[.w], function(x) paste(x$names, collapse = ", "), character(1)), collapse = "' and '"),
        "'), but a nesting level is drawn as a whole and can carry only ",
        "one degrees of freedom; use a single prior over the level",
        call. = FALSE
      )
    }
    if (!setequal(omegaNu[[.w]]$names, .nm)) {
      stop(
        "the prior on '",
        paste(omegaNu[[.w]]$names, collapse = ", "),
        "' covers only part of the '",
        .cnd[.i],
        "' level ('",
        paste(.nm, collapse = ", "),
        "'); a nesting level is drawn as a whole, so the rest of the ",
        "level would be redrawn too -- put the prior on the whole level",
        call. = FALSE
      )
    }
    .used[.w] <- TRUE
    .cur$nu <- omegaNu[[.w]]$nu
    omega[[.cnd[.i]]] <- .rxPriorOmegaCenter(omega[[.cnd[.i]]], omegaNu[[.w]])
    .lst[[.cnd[.i]]] <- .cur
  }
  if (!all(.used)) {
    stop(
      "the prior on '",
      paste(vapply(omegaNu[!.used], function(x) paste(x$names, collapse = ", "), character(1)), collapse = "' and '"),
      "' does not match any nesting level of the omega",
      call. = FALSE
    )
  }
  attr(omega, "lotri") <- .lst
  omega
}

#' Should the model's priors drive this solve?
#'
#' The C++ side resolves `simVar = (simVariability == NA) ? (nStud > 1) :
#' simVariability`, and every gate that decides whether a drawn matrix is
#' used hangs off it.  Reproducing it here rather than testing `nStud > 1`
#' keeps the two from disagreeing: `nStud = 1, simVariability = TRUE`
#' really does simulate, and `simVariability = FALSE` really does not.
#'
#' @param ctl `rxControl` list
#' @return logical
#' @noRd
#' @author Matthew L. Fidler
.rxPriorEffSimVar <- function(ctl) {
  .sv <- ctl$simVariability
  if (is.null(.sv) || length(.sv) != 1L || is.na(.sv)) {
    return(isTRUE(ctl$nStud > 1))
  }
  isTRUE(.sv)
}

#' Did this control item come from the model's `meta` block?
#'
#' `.uiRxControl()` merges the `meta` block and the caller's arguments
#' into one list, and by the time the control exists the two look the
#' same -- `...` at that point is the whole expanded control, not what
#' the caller typed.  What still tells them apart is `meta` itself: an
#' item that matches what `meta` holds came from there, and anything else
#' non-default was given at the call site.
#'
#' @param ui rxode2 ui model
#' @param name control item name
#' @param value the value in the control
#' @return logical
#' @noRd
#' @author Matthew L. Fidler
.rxPriorFromMeta <- function(ui, name, value) {
  .meta <- try(ui$meta, silent = TRUE)
  if (!is.environment(.meta) || !exists(name, envir = .meta, inherits = FALSE)) {
    return(FALSE)
  }
  isTRUE(all.equal(get(name, envir = .meta), value))
}

#' The covariance of a fit's estimates, if it has one
#'
#' @param ui rxode2 ui model or nlmixr2 fit
#' @return the covariance matrix, or `NULL` when `ui` is not a fit with a
#'   covariance step
#' @noRd
#' @author Matthew L. Fidler
.rxPriorFitCov <- function(ui) {
  if (!inherits(ui, "nlmixr2FitCore")) {
    return(NULL)
  }
  .env <- try(ui$env, silent = TRUE)
  if (!is.environment(.env) || !exists("cov", envir = .env, inherits = FALSE)) {
    return(NULL)
  }
  .cov <- get("cov", envir = .env)
  if (!is.matrix(.cov)) {
    return(NULL)
  }
  .cov
}

#' Say which priors a winning `thetaMat` leaves without a draw
#'
#' A theta is covered by a column of its own name.  An omega element is
#' drawn from the `thetaMat` only under `omegaSeparation="tnpri"`, and then
#' under any spelling `.rxJointElNames()` knows; otherwise its column is
#' pruned before the draw.
#'
#' @param ui rxode2 ui model
#' @param thetaMat the `thetaMat` that takes precedence
#' @param ctl `rxControl` list
#' @return nothing, called for the warning
#' @noRd
#' @author Matthew L. Fidler
.rxPriorWarnThetaMatWins <- function(ui, thetaMat, ctl) {
  .iniDf <- ui$iniDf
  .w <- .rxPriorThetaRows(.iniDf)
  if (length(.w) == 0L) {
    return(invisible())
  }
  .cols <- colnames(thetaMat)
  .omega <- ui$omega
  .etaNm <- if (is.matrix(.omega)) dimnames(.omega)[[1]] else character(0)
  ## each prior entry as a name and, for an omega element, its position; a
  ## `multiNormal()` names its own members, which may include `om.`
  ## elements, and any other prior is on its own row
  .ent <- do.call(
    rbind,
    lapply(.w, function(i) {
      .cn <- .rxPriorCovNames(.iniDf$prior[i])
      if (is.null(.cn)) {
        if (is.na(.iniDf$neta1[i])) {
          return(data.frame(name = .iniDf$name[i], neta1 = NA_integer_, neta2 = NA_integer_))
        }
        .n1 <- as.integer(.iniDf$neta1[i])
        .n2 <- as.integer(.iniDf$neta2[i])
        .nm <- if (.n1 == .n2) paste0("om.", .iniDf$name[i]) else .iniDf$name[i]
        return(data.frame(name = .nm, neta1 = .n1, neta2 = .n2))
      }
      .om <- startsWith(.cn, "om.")
      .i <- match(substring(.cn, 4L), .etaNm)
      data.frame(
        name = .cn,
        neta1 = ifelse(.om, .i, NA_integer_),
        neta2 = ifelse(.om, .i, NA_integer_)
      )
    })
  )
  .theta <- !startsWith(.ent$name, "om.") & is.na(.ent$neta1)
  .miss <- setdiff(.ent$name[.theta], .cols)
  .om <- .ent[!.theta, , drop = FALSE]
  if (nrow(.om) > 0L) {
    .drawn <- rep(FALSE, nrow(.om))
    if (identical(ctl$omegaSeparation, "tnpri") && is.matrix(.omega)) {
      .pos <- .rxJointElFromNames(.omega, .cols, what = "omega")
      if (!is.null(.pos)) {
        ## either order addresses the same element of a symmetric matrix
        .key <- c(paste(.pos[, 1], .pos[, 2]), paste(.pos[, 2], .pos[, 1]))
        .drawn <- paste(.om$neta1, .om$neta2) %in% .key
      }
    }
    .miss <- c(.miss, .om$name[!.drawn])
  }
  .miss <- unique(.miss)
  if (length(.miss) > 0L) {
    warning(
      "the 'thetaMat' takes precedence over the prior distributions in ",
      "'ini({})', but does not draw '",
      paste(.miss, collapse = "', '"),
      "' from it; set 'usePrior=TRUE' to use the priors instead",
      call. = FALSE
    )
  }
  invisible()
}

#' Put the model's priors into the solve control
#'
#' @param ui rxode2 ui model
#' @param ctl `rxControl` list
#' @return the amended `rxControl` list
#' @noRd
#' @author Matthew L. Fidler
.rxPriorApplyControl <- function(ui, ctl) {
  .use <- ctl$usePrior
  if (isFALSE(.use)) {
    return(ctl)
  }
  .simVar <- .rxPriorEffSimVar(ctl)
  if (!isTRUE(.use) && !.simVar) {
    return(ctl)
  }
  ## a supplied `thetaMat` (call site, `meta`, or a fit's covariance) is
  ## the covariance of the estimates actually in `ini({})`, so in auto mode
  ## it wins and the priors are not even read: a MAP estimate is not its
  ## prior mean.  `simulate(fit)` hands its covariance in as a call site
  ## `thetaMat`, so every source is treated alike.
  .given <- ctl$thetaMat
  .fitCov <- NULL
  if (is.null(.given)) {
    ## a fit's covariance is only added to the control after this, so ask
    ## the fit for it here
    .fitCov <- .rxPriorFitCov(ui)
  }
  .thetaMatWins <- !isTRUE(.use) && (!is.null(.given) || !is.null(.fitCov))
  if (.thetaMatWins) {
    .rxPriorWarnThetaMatWins(ui, if (is.null(.given)) .fitCov else .given, ctl)
  }
  .spec <- .rxPriorSimSpec(ui, ctl, theta = !.thetaMatWins)
  if (is.null(.spec)) {
    if (isTRUE(.use)) {
      stop("'usePrior=TRUE' but the model specifies no prior distributions", call. = FALSE)
    }
    return(ctl)
  }
  if (!.simVar) {
    ## `usePrior=TRUE` got here, so say why the priors would vanish rather
    ## than passing them to a solve that draws nothing
    stop(
      "'usePrior=TRUE' but no variability would be simulated; set ",
      "'nStud' greater than 1 or 'simVariability=TRUE'",
      call. = FALSE
    )
  }
  if (!is.null(.spec$thetaMat)) {
    if (!is.null(ctl$thetaMat)) {
      ## only `usePrior=TRUE` reaches here with a `thetaMat`
      warning(
        "'usePrior=TRUE', so the prior distributions in 'ini({})' replace ",
        "the 'thetaMat' that was given",
        call. = FALSE
      )
    }
    ctl$thetaMat <- .spec$thetaMat
    ## the prior matrix is a covariance, never a Cholesky factor
    ctl$thetaIsChol <- FALSE
  }
  .omega <- .rxPriorOmegaLotri(ui, .spec$omegaNu)
  if (!is.null(.omega)) {
    ## Where the degrees of freedom have to be put depends on which path
    ## the solve takes.  A nested omega is a 'lotri', and `rxSolve()`
    ## routes exactly that to `expandPars_()`, which reads `omega` and
    ## never looks at `priorOmega` -- it splits the levels itself and
    ## draws each one carrying `nu > 1`.  A flat omega goes the other
    ## way, through `rxSimThetaOmega()`, which is the only reader of
    ## `priorOmega`.  Putting it on the wrong one is silent: the solve
    ## succeeds and simply never draws.
    ## test the model's omega, not the built one -- the flat path also
    ## returns a 'lotri' (its blocks), so testing the result would send a
    ## flat model down the nested branch
    .nested <- inherits(ui$omega, "lotri")
    .assign <- function(ctl) {
      if (.nested) {
        ctl$omega <- .omega
      } else {
        ctl$priorOmega <- .omega
      }
      ctl
    }
    if (is.null(ctl$dfSub) || ctl$dfSub == 0) {
      ctl <- .assign(ctl)
    } else if (.rxPriorFromMeta(ui, "dfSub", ctl$dfSub)) {
      warning(
        "the prior degrees of freedom in 'ini({})' replace the 'dfSub' ",
        "the model's 'meta' block carries",
        call. = FALSE
      )
      ctl <- .assign(ctl)
    } else {
      warning(
        "'dfSub' was given, so the prior degrees of freedom on the ",
        "omega block(s) were not used; drop it or set ",
        "'usePrior=FALSE' to keep it without this warning",
        call. = FALSE
      )
    }
  }
  ## the C++ side matches by row name, so a thetaMat column that gets
  ## pruned before the draw cannot shift the mapping
  if (!is.null(.spec$omegaEl)) {
    ctl$priorOmegaEl <-
      matrix(
        c(as.integer(.spec$omegaEl$neta1), as.integer(.spec$omegaEl$neta2)),
        ncol = 2L,
        dimnames = list(.spec$omegaEl$name, c("neta1", "neta2"))
      )
  }
  ctl
}

## Recognizing omega/sigma entries carried in a `thetaMat`
##
## A `thetaMat` from a real covariance step carries the omega and sigma
## entries next to the thetas, and simulating from the whole thing is
## what NONMEM calls `TNPRI`.  Every producer spells those entries
## differently, so all of the spellings in use are recognized:
##
##   nlmixr2est  `om.<eta>`            `cov.<eta1>.<eta2>`
##   nonmem2rx   `<eta>`               `omega<i>.<j>`, `omega.<i>.<j>`
##   ini({})     `om.<eta>`            --
##
## and the sigma equivalents.  An eta name contains dots of its own, so a
## name is matched by *building* the candidates for each element and
## comparing, never by splitting on dots.

#' Every spelling of the `(i, j)` entry of a named matrix
#'
#' @param nm dimnames of the omega/sigma matrix
#' @param i,j element position, 1 based
#' @param what `"omega"` or `"sigma"`
#' @return character vector of names that address that element
#' @noRd
#' @author Matthew L. Fidler
.rxJointElNames <- function(nm, i, j, what = "omega") {
  .diagPre <- if (what == "omega") "om." else "sig."
  .idxPre <- if (what == "omega") c("omega", "omega.") else c("sigma", "sigma.")
  if (i == j) {
    ## the bare name is how a covariance step names a variance; the
    ## prefixed one is what nlmixr2est and the `ini({})` block write
    return(c(nm[i], paste0(.diagPre, nm[i]), paste0(.idxPre, i, ".", i)))
  }
  ## the matrix is symmetric, so either order addresses the same entry
  c(
    paste0("cov.", nm[i], ".", nm[j]),
    paste0("cov.", nm[j], ".", nm[i]),
    paste0(.idxPre, i, ".", j),
    paste0(.idxPre, j, ".", i)
  )
}

#' Which `thetaMat` columns are entries of this matrix?
#'
#' @param mat omega/sigma matrix (named)
#' @param cols `thetaMat` column names
#' @param what `"omega"` or `"sigma"`
#' @param diagOnly when `TRUE` a bare eta name is *not* taken as an entry,
#'   which is how the existing separation strategy reads it
#' @return integer matrix of `(neta1, neta2)` with the matching column
#'   name as its row names, or `NULL` when nothing matched
#' @noRd
#' @author Matthew L. Fidler
.rxJointElFromNames <- function(mat, cols, what = "omega", bareName = TRUE) {
  if (!is.matrix(mat) || dim(mat)[1] == 0L || length(cols) == 0L) {
    return(NULL)
  }
  .nm <- dimnames(mat)[[1]]
  if (is.null(.nm)) {
    return(NULL)
  }
  .n <- length(.nm)
  .name <- character(0)
  .i1 <- integer(0)
  .i2 <- integer(0)
  for (.i in seq_len(.n)) {
    for (.j in seq_len(.i)) {
      .cand <- .rxJointElNames(.nm, .i, .j, what)
      if (!bareName && .i == .j) {
        .cand <- .cand[-1]
      }
      .w <- which(cols %in% .cand)
      if (length(.w) == 0L) {
        next
      }
      if (length(.w) > 1L) {
        stop(
          "more than one 'thetaMat' column addresses the same ",
          what,
          " entry (",
          .nm[.i],
          ", ",
          .nm[.j],
          "): '",
          paste(cols[.w], collapse = "', '"),
          "'",
          call. = FALSE
        )
      }
      .name <- c(.name, cols[.w])
      .i1 <- c(.i1, .i)
      .i2 <- c(.i2, .j)
    }
  }
  if (length(.name) == 0L) {
    return(NULL)
  }
  matrix(c(.i1, .i2), ncol = 2L, dimnames = list(.name, c("neta1", "neta2")))
}

#' Hint for `thetaMat` columns that `"tnpri"` could have used
#'
#' @param ctl `rxControl` list
#' @param ignore the `thetaMat` column names about to be ignored
#' @return a string to append to the "too many items" message, `""` when
#'   no ignored column with a nonzero variance names an omega or sigma entry
#' @noRd
#' @author Matthew L. Fidler
.rxTnpriIgnoredHint <- function(ctl, ignore) {
  .ret <- ""
  ## a zero variance column has nothing for "tnpri" to draw
  .d <- diag(ctl$thetaMat)
  ignore <- ignore[ignore %in% names(.d)[.d != 0]]
  if (length(ignore) == 0L) {
    return(.ret)
  }
  for (.w in c("omega", "sigma")) {
    .sep <- paste0(.w, "Separation")
    if (isTRUE(ctl[[.sep]] %in% c("tnpri", "invchol")) || !inherits(ctl[[.w]], "matrix")) {
      next
    }
    ## only a hint, so a name clash never turns into an error here
    .pos <- tryCatch(.rxJointElFromNames(ctl[[.w]], ignore, what = .w), error = function(e) NULL)
    if (is.null(.pos)) {
      next
    }
    .ret <- paste0(
      .ret,
      "; '",
      paste(rownames(.pos), collapse = "', '"),
      "' could be drawn with '",
      .sep,
      "=\"tnpri\"'"
    )
  }
  .ret
}

#' Resolve `omegaSeparation`/`sigmaSeparation` of `"tnpri"`
#'
#' `"tnpri"` says the omega (or sigma) entries are carried in the
#' `thetaMat` and should be drawn from it jointly with the thetas, rather
#' than having their correlations redrawn by the separation strategy.
#' That is what a covariance step from NONMEM or nlmixr2 gives, and it
#' keeps the covariances between the thetas and the omega entries that
#' the separation strategy throws away.
#'
#' Resolved in R rather than C++ so the matched column names can be kept
#' out of the pruning that drops a `thetaMat` column the model has no
#' parameter for.
#'
#' @param ctl `rxControl` list
#' @return the amended `rxControl` list
#' @noRd
#' @author Matthew L. Fidler
.rxTnpriApplyControl <- function(ctl) {
  for (.w in c("omega", "sigma")) {
    .sep <- ctl[[paste0(.w, "Separation")]]
    if (!isTRUE(.sep %in% c("tnpri", "invchol"))) {
      next
    }
    .el <- paste0("prior", if (.w == "omega") "Omega" else "Sigma", "El")
    ## a prior in the model's `ini({})` block already said which entries
    ## these are, and it is the more specific statement
    if (!is.null(ctl[[.el]])) {
      next
    }
    if (!inherits(ctl$thetaMat, "matrix")) {
      stop("'", .w, "Separation=\"", .sep, "\"' needs a 'thetaMat' carrying the ", .w, " entries", call. = FALSE)
    }
    .mat <- ctl[[.w]]
    if (!inherits(.mat, "matrix")) {
      stop(
        "'",
        .w,
        "Separation=\"",
        .sep,
        "\"' needs '",
        .w,
        "' to be a matrix, ",
        "since the drawn entries are added to it",
        call. = FALSE
      )
    }
    .pos <- .rxJointElFromNames(.mat, colnames(ctl$thetaMat), what = .w)
    if (is.null(.pos)) {
      stop(
        "'",
        .w,
        "Separation=\"",
        .sep,
        "\"' was given but no 'thetaMat' column ",
        "names a ",
        .w,
        " entry; expected one of '",
        dimnames(.mat)[[1]][1],
        "', 'om.",
        dimnames(.mat)[[1]][1],
        "' or '",
        .w,
        "1.1'",
        call. = FALSE
      )
    }
    ctl[[.el]] <- .pos
  }
  ctl
}
