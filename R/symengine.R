regIf <- rex::rex(start, any_spaces, "if", any_spaces, "(", capture(anything), ")", any_spaces, "{", any_spaces, end)
regElse <- rex::rex(start, any_spaces, "else", any_spaces, "{", any_spaces, end)
regEnd <- rex::rex(start, any_spaces, "}", any_spaces, end)
regIfOrElse <- rex::rex(or(regIf, regElse))

## first.arg second.arg and type of function
## rxode2->symengine
.rxSEsingle <- list(
  "gammafn" = c("gamma(", ")", "gamma"),
  "lgammafn" = c("lgamma(", ")", "lgamma"),
  "lgamma" = c("lgamma(", ")", "lgamma"),
  "loggamma" = c("lgamma(", ")", "lgamma"),
  "digamma" = c("polygamma(0,", ")", "psigamma"),
  "trigamma" = c("polygamma(1,", ")", "psigamma"),
  "tetragamma" = c("polygamma(2,", ")", "psigamma"),
  "pentagamma" = c("polygamma(3,", ")", "psigamma"),
  "cospi" = c("cos(pi*(", "))", "cos"),
  "sinpi" = c("sin(pi*(", "))", "sin"),
  "tanpi" = c("tan(pi*(", "))", "tan"),
  "log1p" = c("log(1+", ")", "log"),
  "expm1" = c("(exp(", ")-1)", "exp"),
  "factorial" = c("gamma(", "+1)", "gamma"),
  "lfactorial" = c("lgamma(", "+1)", "lgamma"),
  "lgamma1p" = c("lgamma(", "+1)", "lgamma"),
  "expm1" = c("(exp(", ")-1)", "exp"),
  "log10" = c("log(", ")/log(10)", "log"),
  "log2" = c("log(", ")/log(2)", "log"),
  "log1pexp" = c("log(1+exp(", "))", "log1pexp"),
  "!" = c("rxNot(", ")", ""),
  "phi" = c("0.5*(1+erf((", ")/sqrt(2)))"),
  "pnorm" = c("0.5*(1+erf((", ")/sqrt(2)))"),
  "normcdf" = c("0.5*(1+erf((", ")/sqrt(2)))"),
  "qnorm" = c("sqrt(2)*erfinv(2*(", ")-1)"),
  "fabs" = c("abs0(", ")")
)

.SEsingle <- list(
  "rxNot" = c("(!(", "))"),
  "loggamma" = c("lgamma(", ")"),
  ## abs stays symbolic as abs0() between rxToSE() and rxFromSE() (so its
  ## EXACT derivative table entry .rxD$abs0 -> dabs() drives the chain
  ## rule); on the way out it is written abs(), which every backend has
  "abs0" = c("abs(", ")")
)

.rxSEdouble <- list(
  "pow" = c("(", ")^(", ")"),
  "R_pow" = c("(", ")^(", ")"),
  "R_pow_di" = c("(", ")^(", ")"),
  "Rx_pow_di" = c("(", ")^(", ")"),
  "Rx_pow" = c("(", ")^(", ")"),
  "lbeta" = c("log(beta(", ",", "))"),
  "==" = c("rxEq(", ",", ")"),
  "!=" = c("rxNeq(", ",", ")"),
  ">=" = c("rxGeq(", ",", ")"),
  "<=" = c("rxLeq(", ",", ")"),
  "<" = c("rxLt(", ",", ")"),
  ">" = c("rxGt(", ",", ")"),
  "&&" = c("rxAnd(", ",", ")"),
  "||" = c("rxOr(", ",", ")"),
  "&" = c("rxAnd(", ",", ")"),
  "|" = c("rxOr(", ",", ")"),
  "%%" = c("rxMod(", ",", ")")
)

.SEdouble <- list(
  "lbeta" = c("lbeta(", ",", ")"),
  "rxMod" = c("(", "%%", ")"),
  "rxEq" = c("(", "==", ")"),
  "rxNeq" = c("(", "!=", ")"),
  "rxGeq" = c("(", ">=", ")"),
  "rxLeq" = c("(", "<=", ")"),
  "rxGt" = c("(", ">", ")"),
  "rxLt" = c("(", "<", ")"),
  "rxAnd" = c("(", "&&", ")"),
  "rxOr" = c("(", "||", ")"),
  # raw R comparison/logical operators map to themselves so rxFromSE() can
  # re-consume its own output; the Subs handler re-parses converted text with
  # R's parser, turning rxGt()/rxEq() back into `>`/`==` operator calls
  "==" = c("(", "==", ")"),
  "!=" = c("(", "!=", ")"),
  ">=" = c("(", ">=", ")"),
  "<=" = c("(", "<=", ")"),
  ">" = c("(", ">", ")"),
  "<" = c("(", "<", ")"),
  "&&" = c("(", "&&", ")"),
  "&" = c("(", "&&", ")"),
  "||" = c("(", "||", ")"),
  "|" = c("(", "||", ")"),
  "%%" = c("(", "%%", ")"),
  "R_pow" = c("(", ")^(", ")"),
  "R_pow_di" = c("(", ")^(", ")"),
  "Rx_pow" = c("(", ")^(", ")"),
  "Rx_pow_di" = c("(", ")^(", ")"),
  ## Bare R relational/logical operators.  These are not produced by symengine
  ## directly (it uses rxEq/rxGt/...), but a Subs() over a Derivative whose body
  ## carries a relational -- e.g. from abs() or an occasion indicator -- converts
  ## rxGt/rxEq to R `>`/`==` and then re-runs .rxFromSE(); handle those infix so
  ## the relational survives the second pass instead of tripping the unknown-user-
  ## function check.
  ">" = c("(", ">", ")"),
  "<" = c("(", "<", ")"),
  ">=" = c("(", ">=", ")"),
  "<=" = c("(", "<=", ")"),
  "==" = c("(", "==", ")"),
  "!=" = c("(", "!=", ")"),
  "&&" = c("(", "&&", ")"),
  "||" = c("(", "||", ")")
)

## atan2
.rxSEeq <- c(
  "lgamma" = 1,
  "abs" = 1,
  "acos" = 1,
  "acosh" = 1,
  "asin" = 1,
  "asinh" = 1,
  "atan" = 1,
  "atan2" = 2,
  "atanh" = 1,
  "beta" = 2,
  "cos" = 1,
  "cosh" = 1,
  "erf" = 1,
  "erfc" = 1,
  "exp" = 1,
  "gamma" = 1,
  "log" = 1,
  "polygamma" = 2,
  "rxTBS" = 5,
  "rxTBSi" = 5,
  "rxTBSd" = 5,
  "rxTBSd2" = 5,
  "rxTBSdL" = 5,
  "rxTBSdL2" = 5,
  "rxTBSdLx" = 5,
  "sin" = 1,
  "sinh" = 1,
  "sqrt" = 1,
  "tan" = 1,
  "tanh" = 1,
  "gammap" = 2,
  ## C's math.h library
  "floor" = 1,
  "round" = 1,
  "ceil" = 1,
  ## R spells it ceiling(); rxode2 accepts both, and inst/include/
  ## rxode2_model_shared.h gives the generated C a ceiling() that calls ceil()
  "ceiling" = 1,
  "trunc" = 1,
  ## Special R functions
  ## digamma/trigamma reach the FROM-symengine converter whenever a registered
  ## derivative emits them -- `.rxD$gammapDer` and `.rxD$ibetaDer` both do.
  ## Absent from this arity table they fell through to the user-function path
  ## and were rejected as "requires 0 arguments (supplied 1)", blocking every
  ## SECOND derivative through the incomplete gamma/beta shape parameter.
  ## tetragamma/pentagamma: the third and fourth derivatives of an lgamma()
  ## term, converted a second time when a registered derivative is nested.
  "digamma" = 1,
  "trigamma" = 1,
  "tetragamma" = 1,
  "pentagamma" = 1,
  "bessel_i" = 3,
  "bessel_j" = 2,
  "bessel_k" = 3,
  "bessel_y" = 2,
  "logspace_add" = 2,
  "logspace_sub" = 2,
  "fmax2" = 2,
  "fmin2" = 2,
  "sign" = 1,
  "fsign" = 2,
  "fprec" = 2,
  "fround" = 2,
  ## C's Rf_ftrunc() takes one argument
  "ftrunc" = 1,
  "transit" = NA,
  "gammaq" = 2,
  "gammapDer" = 2,
  "gammapInv" = 2,
  "gammapInva" = 2,
  "gammaqInv" = 2,
  "gammaqInva" = 2,
  "lowergamma" = 2,
  "uppergamma" = 2,
  ## inverse CDFs (and their derivative helpers) for declared non-normal
  ## random effects -- see `rxEtaDistExpand()`
  "phiU" = 1,
  "gammapDera" = 2,
  "ibeta" = 3,
  "ibetaDer" = 3,
  "ibetaInv" = 3,
  "ibetaDera" = 3,
  "ibetaDerb" = 3,
  "studentTDen" = 2,
  "studentTCdf" = 2,
  "studentTCdfDnu" = 2,
  "studentTInv" = 2,
  ## eta shape transforms (src/etaShape.cpp)
  "exprelD" = 2,
  "etaBoxCox" = 2,
  "etaJohnDraper" = 2,
  "etaYeoJohnson" = 2,
  "absPowLog" = 3,
  "etaHeavyTail" = 2,
  "etaLogit" = 3,
  "etaSinhAsinh" = 3,
  "etaTukeyGH" = 3,
  "linCmtA" = 14,
  "linCmtB" = 15,
  "max" = NA,
  "min" = NA,
  "clamp" = NA,
  "logit" = NA,
  "expit" = NA,
  "probit" = NA,
  "probitInv" = NA,
  "tlast" = NA,
  "tlast0" = NA,
  "tfirst" = NA,
  "tfirst0" = NA,
  "lag" = NA,
  "lead" = NA,
  "lag0" = NA,
  "lead0" = NA,
  "dose" = NA,
  "podo" = NA,
  "dose0" = NA,
  "podo0" = NA,
  "dabs" = 1,
  "dabs2" = 1,
  "abs1" = 1,
  "dabs1" = 1,
  "erfinv" = 1,
  "abs0" = 1,
  "dosenum" = 0,
  "tend" = 0,
  "first" = 1,
  "last" = 1,
  "diff" = 1,
  "diff0" = 1,
  "tteTime" = 1,
  "tteCount" = 1,
  "crossTime" = NA,
  "crossValue" = NA,
  "crossDot" = NA,
  "crossBefore" = NA,
  "rxTteSim" = 1,
  "rxTteH0" = 1,
  "is.nan" = 1,
  "is.na" = 1,
  "is.finite" = 1,
  "is.infinite" = 1,
  "llikPois" = 2,
  "llikPoisDlambda" = 2,
  "llikBinom" = 3,
  "llikBinomDprob" = 3,
  "llikNbinom" = 3,
  "llikNbinomDprob" = 3,
  "llikNbinomMu" = 3,
  "llikNbinomMuDmu" = 3,
  "llikBeta" = 3,
  "llikBetaDshape1" = 3,
  "llikBetaDshape2" = 3,
  "llikT" = 4,
  "llikTDdf" = 4,
  "llikTDmean" = 4,
  "llikTDsd" = 4,
  "llikChisq" = 2,
  "llikChisqDdf" = 2,
  "llikExp" = 2,
  "llikExpDrate" = 2,
  "llikF" = 3,
  "llikFDdf1" = 3,
  "llikFDdf2" = 3,
  "llikGeom" = 2,
  "llikGeomDprob" = 2,
  "llikUnif" = 3,
  "llikUnifDalpha" = 3,
  "llikUnifDbeta" = 3,
  "llikWeibull" = 3,
  "llikWeibullDshape" = 3,
  "llikWeibullDscale" = 3,
  "llikGamma" = 3,
  "llikGammaDshape" = 3,
  "llikGammaDrate" = 3,
  "llikCauchy" = 3,
  "llikCauchyDlocation" = 3,
  "llikCauchyDscale" = 3,
  "llikNorm" = 3,
  "llikNormDmean" = 3,
  "llikNormDsd" = 3,
  # Now the llikX variety for saving comp. time
  "llikXPois" = 3,
  "llikXPoisDlambda" = 3,
  "llikXBinom" = 4,
  "llikXBinomDprob" = 4,
  "llikXNbinomMu" = 4,
  "llikXNbinomMuDmu" = 4,
  "llikXNbinom" = 4,
  "llikXNbinomDprob" = 4,
  "llikXBeta" = 4,
  "llikXBetaDshape1" = 4,
  "llikXBetaDshape2" = 4,
  "llikXT" = 5,
  "llikXTDdf" = 5,
  "llikXTDmean" = 5,
  "llikXTDsd" = 5,
  "llikXChisq" = 3,
  "llikXChisqDdf" = 3,
  "llikXExp" = 3,
  "llikXExpDrate" = 3,
  "llikXF" = 4,
  "llikXFDdf1" = 4,
  "llikXFDdf2" = 4,
  "llikXGeom" = 3,
  "llikXGeomDprob" = 3,
  "llikXUnif" = 4,
  "llikXUnifDalpha" = 4,
  "llikXUnifDbeta" = 4,
  "llikXWeibull" = 4,
  "llikXWeibullDshape" = 4,
  "llikXWeibullDscale" = 4,
  "llikXGamma" = 4,
  "llikXGammaDshape" = 4,
  "llikXGammaDrate" = 4,
  "llikXCauchy" = 4,
  "llikXCauchyDlocation" = 4,
  "llikXCauchyDscale" = 4,
  "llikXNorm" = 4,
  "llikXNormDmean" = 4,
  "llikXNormDsd" = 4,
  "ReLU" = 1,
  "dReLU" = 1,
  "dnorm" = 1,
  "GELU" = 1,
  "dGELU" = 1,
  "d2GELU" = 1,
  "d3GELU" = 1,
  "d4GELU" = 1,
  "ELU" = 2,
  "dELU" = 2,
  "d2ELU" = 2,
  "d2aELU" = 2,
  "dELUa" = 2,
  "d2ELUa" = 2,
  "softplus" = 1,
  "dsoftplus" = 1,
  "d2softplus" = 1,
  "d3softplus" = 1,
  "d4softplus" = 1,
  "SELU" = 1,
  "dSELU" = 1,
  "lReLU" = 1,
  "dlReLU" = 1,
  "PReLU" = 2,
  "dPReLU" = 2,
  ## no d2PReLU: PReLU is piecewise linear, so its second x derivative is 0 and
  ## rxode2parseD() returns that literal.  The name had no C, R or derivative
  ## implementation, so the parser accepted it and then generated C that could
  ## not compile ("implicit declaration of function 'd2PReLU'")
  "dPReLUa" = 2,
  "dPReLUa1" = 2,
  "Swish" = 1,
  "dSwish" = 1
)

## Locally constant functions; their derivative is 0 almost everywhere, so the
## jumps at the breakpoints are ignored the same way abs()/rxGt() already are.
.rxSElocallyConstant <- c("floor", "ceil", "ceiling", "round", "trunc", "ftrunc", "fround", "fprec", "sign")

## Functions whose Derivative() collapses to 0 at every order: the delay family
## (delay/lag/lead and their derivative helpers) plus the locally constant ones.
## threshold-crossing functions (R/cross.R), passed through with their arguments
.rxCrossFuns <- c("crossTime", "crossValue", "crossDot", "crossBefore")

## The comparison / logical functions (if/else conditions)
.rxSEstepFun <- c("rxEq", "rxNeq", "rxGeq", "rxLeq", "rxLt", "rxGt", "rxAnd", "rxOr", "rxNot")

.rxSEzeroD <- c(
  "lead",
  "lag",
  "delay",
  "rxDelayD",
  "rxDelayD2",
  "rxDelayD3",
  "rxCovSlope",
  "crossDot",
  "crossBefore",
  "tend",
  .rxSElocallyConstant,
  .rxSEstepFun
)

## Parenthesize a sum or difference: a derivative's text is pasted into the
## product (chain rule) around its Derivative() call
.rxSEgroupSum <- function(txt) {
  .e <- try(str2lang(txt), silent = TRUE)
  if (is.call(.e) && length(.e) == 3L && as.character(.e[[1L]])[1] %in% c("+", "-")) {
    return(paste0("(", txt, ")"))
  }
  txt
}

## Derivative of lag()/lead()/first()/last()/diff() with respect to their own
## argument.  rxFromSE() takes that argument for the current value (which the
## other records do not read, so 0); with .rxSEstate$parHistD set (the
## sensitivity builds, where the argument is a parameter) a change of the
## parameter changes its value at every record, so the derivative is 1 where
## that record exists, and 0 for diff().  NULL when this rule does not apply.
.rxSEhistFun <- c("lag", "lead", "diff", "first", "last", "lag0", "lead0", "diff0")

.rxSEparHistD <- function(x) {
  if (!isTRUE(.rxSEstate$parHistD) || length(x) < 3L || !is.call(x[[2]])) {
    return(NULL)
  }
  .call <- x[[2]]
  .fun <- as.character(.call[[1L]])
  .by <- vapply(as.list(x)[-(1:2)], deparse1, character(1))
  if (!any(.fun == .rxSEhistFun) || !all(.by == deparse1(.call[[2L]]))) {
    return(NULL)
  }
  if (length(x) > 3L || .fun == "diff") {
    return("0")
  }
  if (!endsWith(.fun, "0")) {
    return("1")
  }
  # lag0()/lead0()/diff0() are 0 (the argument itself) where there is no record
  .args <- vapply(as.list(.call)[-1L], .rxFromSE, character(1))
  .rec <- paste0(if (.fun == "lead0") "lead(" else "lag(", paste(.args, collapse = ","), ")")
  paste0("ifelse(is.na(", .rec, "), ", if (.fun == "diff0") "1, 0)" else "0, 1)")
}

## symengine differentiates these itself, so rxS() must NOT shadow them with an
## opaque FunctionSymbol -- that would throw the symbolic derivative away.  Every
## OTHER .rxSEeq function with a known arity does get one (see .rxSEopaque):
## symengine's Math group generic has no method for it, so the assignment would
## store a non-Basic and the next arithmetic on it fails.  lowergamma() and
## uppergamma() are shadowed because symengine's R functions swap their two
## arguments.  abs() and atan2() are
## native but are shadowed on purpose, since rxode2parseD() registers their
## derivative chain (abs -> dabs -> dabs2 -> 0); polygamma() is bound to
## symengine::psigamma() in rxS() itself.
.rxSEnative <- c(
  "lgamma",
  "acos",
  "acosh",
  "asin",
  "asinh",
  "atan",
  "atanh",
  "beta",
  "cos",
  "cosh",
  "erf",
  "erfc",
  "exp",
  "gamma",
  "log",
  "sin",
  "sinh",
  "sqrt",
  "tan",
  "tanh",
  "polygamma"
)

## Functions loaded into the rxS() environment as opaque FunctionSymbols.  This
## is a deny list rather than an allow list so a function added to .rxSEeq is
## loadable by default; a name with an NA arity is excluded because .rxToSE()
## handles those specially (max/min/logit/tlast/...).
.rxSEopaque <- function() {
  setdiff(names(.rxSEeq)[!is.na(.rxSEeq)], .rxSEnative)
}

## The build-time known function names loaded into every rxS() environment as
## opaque FunctionSymbols; rxS() adds the run-time ones (user functions and user
## derivative tables) to these.  Evaluated once when the package is built.
.rxSEfunNames <- c(
  "linCmtA",
  "linCmtB",
  "rxEq",
  "rxNeq",
  "rxGeq",
  "rxLeq",
  "rxLt",
  "rxGt",
  "rxAnd",
  "rxOr",
  "rxNot",
  "rxTBS",
  "rxTBSd",
  "rxTBSd2",
  "rxTBSdL",
  "rxTBSdL2",
  "rxTBSdLx",
  "lag",
  "lead",
  "lag0",
  "lead0",
  "diff0",
  # every parser-known function symengine cannot handle itself -- the locally
  # constant floor()/ceil()/round()/trunc()/sign() family, the special
  # functions (bessel_*, gammaq, fmax2, logspace_add, ...) and the emitted
  # derivative helpers (llikNormDmean, dSELU, ...).  Without this the
  # assignment stores a non-Basic and the model is silently corrupted
  .rxSEopaque(),
  "delay",
  "rxDelayD",
  "rxDelayD2",
  "rxDelayD3",
  "rxCovSlope",
  "rxTBSi"
)

.rxOnly <- c(
  ## Now random number generators
  "rnorm" = NA,
  "rxnorm" = NA,
  "rxbinom" = 2,
  "rbinom" = 2,
  "rxcauchy" = NA,
  "rcauchy" = NA,
  "rchisq" = 1,
  "rxchisq" = 1,
  "rexp" = 1,
  "rxexp" = 1,
  "rbeta" = 2,
  "rxbeta" = 2,
  "rgeom" = 1,
  "rxgeom" = 1,
  "rxpois" = 1,
  "rpois" = 1,
  "rxt" = 1,
  "rt" = 1
)

#' Add/Create C functions for use in rxode2
#'
#' @inheritParams rxFunParse
#'
#' @param name This can either give the name of the user function or
#'   be a simple R function that you wish to convert to C.  If you
#'   have rxode2 convert the R function to C, the name of the function
#'   will match the function name provided and the number of arguments
#'   will match the R function provided.  Hence, if you are providing
#'   an R function for conversion to C, the rest of the arguments are
#'   implied.
#' @export
#' @examples
#' \donttest{
#' # Right now rxode2 is not aware of the function fun
#' # Therefore it cannot translate it to symengine or
#' # Compile a model with it.
#'
#' try(rxode2("a=fun(a,b,c)"))
#'
#' # Note for this approach to work, it cannot interfere with C
#' # function names or reserved rxode2 special terms.  Therefore
#' # f(x) would not work since f is an alias for bioavailability.
#'
#' fun <- "
#' double fun(double a, double b, double c) {
#'   return a*a+b*a+c;
#' }
#' " # C-code for function
#'
#' rxFun("fun", c("a", "b", "c"), fun) ## Added function
#'
#' # Now rxode2 knows how to translate this function to symengine
#'
#' rxToSE("fun(a,b,c)")
#'
#' # And will take a central difference when calculating derivatives
#'
#' rxFromSE("Derivative(fun(a,b,c),a)")
#'
#' ## Of course, you could specify the derivative table manually
#' rxD("fun", list(
#'   function(a, b, c) {
#'     paste0("2*", a, "+", b)
#'   },
#'   function(a, b, c) {
#'     return(a)
#'   },
#'   function(a, b, c) {
#'     return("0.0")
#'   }
#' ))
#'
#' rxFromSE("Derivative(fun(a,b,c),a)")
#'
#' # You can also remove the functions by `rxRmFun`
#'
#' rxRmFun("fun")
#'
#' # you can also use R functions directly in rxode2
#'
#'
#' gg <- function(x, y) {
#'   x + y
#' }
#'
#' f <- rxode2({
#'  z = gg(x, y)
#' })
#'
#'
#' e <- et(1:10) |> as.data.frame()
#'
#' e$x <- 1:10
#' e$y <- 21:30
#'
#' rxSolve(f, e)
#'
#' # Note that since it touches R, it can only run single-threaded.
#' # There are also requirements for the function:
#' #
#' # 1. It accepts one value per argument (numeric)
#' #
#' # 2. It returns one numeric value
#'
#' # If it is a simple function (like gg) you can also convert it to C
#' # using rxFun and load it into rxode2
#'
#' rxFun(gg)
#'
#' rxSolve(f, e)
#'
#' # to stop the recompile simply reassign the function
#' f <- rxode2(f)
#'
#' rxSolve(f, e)
#'
#' rxRmFun("gg")
#' rm(gg)
#' rm(f)
#'
#'
#' # You can also automatically convert a R function to R code (and
#' # calculate first derivatives)
#'
#' fun <- function(a, b, c) {
#'   a^2+b*a+c
#' }
#'
#' rxFun(fun)
#'
#' # You can see the R code if you want with rxC
#'
#' message(rxC("fun"))
#'
#' # you can also remove both the function and the
#' # derivatives with rxRmFun("fun")
#'
#' rxRmFun("fun")
#'
#' }
#' @family User functions
rxFun <- function(name, args, cCode) {
  if (missing(args) && missing(cCode)) {
    .funName <- as.character(substitute(name))
    .lst <- rxFun2c(name, name = .funName)
    .env <- new.env(parent = emptyenv())
    .env$d <- list()
    lapply(seq_along(.lst), function(i) {
      .cur <- .lst[[i]]
      do.call(rxode2::rxFunParse, .cur[1:3])
      message("converted R function '", .cur$name, "' to C (will now use in rxode2)")
      ## message(.cur$cCode)
      if (length(.cur) == 4L) {
        .env$d <- c(.env$d, list(.cur[[4]]))
      }
    })
    if (length(.env$d) > 0) {
      message("Added derivative table for '", .lst[[1]]$name, "'")
      rxD(.lst[[1]]$name, .env$d)
    }
    return(invisible())
  }
  rxFunParse(name, args, cCode)
}

#' @rdname rxFun
#' @export
rxRmFun <- function(name) {
  rxRmFunParse(name)
}

.SE1p <- c(
  "loggamma" = "lgamma1p",
  "lgamma" = "lgamma1p",
  "log" = "log1p"
)

.SE1m <- c(
  "cos" = "cospi",
  "sin" = "sinpi",
  "tan" = "tanpi"
)
## "rxTBS", "rxTBSd"
.rxSEcnt <- c(
  "M_E" = "E",
  "M_PI" = "pi",
  "M_PI_2" = "pi/2",
  "M_PI_4" = "pi/4",
  "M_1_PI" = "1/pi",
  "M_2_PI" = "2/pi",
  "M_2PI" = "2*pi",
  "M_SQRT_PI" = "sqrt(pi)",
  "M_2_SQRTPI" = "2/sqrt(pi)",
  "M_1_SQRT_2PI" = "1/sqrt(2*pi)",
  "M_SQRT2" = "sqrt(2)",
  "M_SQRT_3" = "sqrt(3)",
  "M_SQRT_32" = "sqrt(32)",
  "M_SQRT_2dPI" = "sqrt(2/pi)",
  "M_LN_SQRT_PI" = "log(sqrt(pi))",
  "M_LN_SQRT_2PI" = "log(sqrt(2*pi))",
  "M_LN_SQRT_PId2" = "log(sqrt(pi/2))",
  "M_LOG10_2" = "log(2)/log(10)",
  "M_LOG2E" = "1/log(2)",
  "M_LOG10E" = "1/log(10)",
  "M_LN2" = "log(2)",
  "M_LN10" = "log(10)"
)

## Rendered form of each .rxSEcnt constant, computed ONCE when the package is
## built (same idiom as .rxFunctionCache).  .rxFromSEnum() used to eval(parse())
## all 22 of these on every numeric leaf it saw -- ~342us per leaf, ~30% of all
## symbolic-derivative time -- purely to rediscover values that are fixed at
## build time.  NA marks a constant that did not evaluate; it never matches.
.rxSEcntStr <- local({
  .op <- options(digits = 22)
  on.exit(options(.op))
  E <- exp(1)
  vapply(
    unname(.rxSEcnt),
    function(.v) {
      .tmp <- try(paste(eval(parse(text = .v))), silent = TRUE)
      if (inherits(.tmp, "try-error") || length(.tmp) != 1L) {
        NA_character_
      } else {
        .tmp
      }
    },
    character(1),
    USE.NAMES = FALSE
  )
})
## "rxTBS", "rxTBSd"

# Hex literals parse to the same double on every platform; long decimal ones
# do not (arm64 macOS lands an ulp off), and the C table in
# src/seFromSEnames.h holds their sprintf("%.16f") text.
.rxSEreserved <- list(
  "e" = 0x1.5bf0a8b145769p+1,
  "E" = 0x1.5bf0a8b145769p+1,
  "EulerGamma" = 0x1.2788cfc6fb619p-1,
  "Catalan" = 0x1.d4f9713e8135dp-1,
  "GoldenRatio" = 0x1.0f1bbcdcbfa54p+1,
  "I" = 1i
)

## rx_SymPy_Res_<name> -> <name>, for .rxFromSE()
.rxSEreservedUnmask <- structure(
  names(.rxSEreserved),
  names = paste0("rx_SymPy_Res_", names(.rxSEreserved))
)

#' Add to rxode2's derivative tables
#'
#' @param name Function Name
#' @param derivatives A list of functions. Each function takes the
#'     same number of arguments as the original function.  The first
#'     function will construct the derivative with respect to the
#'     first argument; The second function will construct the
#'     derivative with respect to the second argument, and so on.
#' @return nothing
#' @author Matthew Fidler
#' @export
#' @examples
#' ## Add an arbitrary list of derivative functions
#' ## In this case the fun(x,y) is assumed to be 0.5*x^2+0.5*y^2
#'
#' rxD("fun", list(
#'   function(x, y) {
#'     return(x)
#'   },
#'   function(x, y) {
#'     return(y)
#'   }
#' ))
#' @family User functions
rxD <- function(name, derivatives) {
  if (!inherits(derivatives, "list") || length(derivatives) == 0L) {
    stop("derivatives must be a list of functions with at least 1 element", call. = FALSE)
  }
  if (!all(sapply(derivatives, function(x) (inherits(x, "function") || is.null(x))))) {
    stop("derivatives must be a list of functions with at least 1 element", call. = FALSE)
  }
  .rxD <- rxode2::rxode2parseD()
  if (exists(name, envir = .rxD)) {
    warning(sprintf(gettext("replacing defined derivatives for '%s'"), name), call. = FALSE)
  }
  assign(name, derivatives, envir = .rxD)
  ## the C translator caches these as templates; see .rxDtemplates()
  .rxSEinvalidate()
  return(invisible())
}

.rxToSE.envir <- new.env(parent = emptyenv())
.rxToSE.envir$envir <- NULL

## Mutable state for the rxS()/rxToSE()/rxFromSE() machinery.
##
## These were namespace variables written with assignInMyNamespace(), which
## ?assignInMyNamespace itself steers away from ("a mutable variable ... can be
## in an environment in the namespace") -- and it unlocks and relocks the
## binding on every write, which showed up on the profile because rxFromSE()
## writes one per emitted line.  An ordinary environment is a plain assignment.
##
##  promoteLinB      promote linCmtA() to linCmtB() while loading a model
##  isLhs            currently translating the left-hand side of an assignment
##  lastAssignedDdt  state of the most recent d/dt(), for podo()/tlast0()
##  fromNumDer       unknown-derivative mode: 0 error, 1 forward, 2 central
##  parHistD         lag()/first()/diff() of their argument differentiate as of a parameter
##  stepZeroD        the derivative of an estimated threshold is 0 as well
##  sumProdSum       rewrite + as a pairwise sum() (rxSumProdModel)
##  sumProdProd      rewrite * as a pairwise prod() (rxSumProdModel)
.rxSEstate <- new.env(parent = emptyenv())
.rxSEstate$promoteLinB <- FALSE
.rxSEstate$isLhs <- FALSE
.rxSEstate$lastAssignedDdt <- ""
.rxSEstate$fromNumDer <- 0L
.rxSEstate$stepZeroD <- FALSE
.rxSEstate$parHistD <- FALSE
## rxSumProdModel() (R/dsl.R) rewrites +/* as pairwise sum()/prod() while a
## model is translated; same state, same environment
.rxSEstate$sumProdSum <- FALSE
.rxSEstate$sumProdProd <- FALSE
## Derivative templates and .SEeq extracted for the C translator; see
## .rxDtemplates().  Dropped whenever the derivative table or the user function
## table changes (rxD/rxFun/rxRmFun) by .rxSEinvalidate(), which also bumps
## dGen, the generation the translation cache is keyed on.
.rxSEstate$dTemplates <- NULL
.rxSEstate$dGen <- 0L
## The linCmtB() translation cache (.rxSElinGet(), .rxSElinPut()): one environment keyed by a
## hash, its byte count, and hit / miss counters
.rxSEstate$linCache <- NULL
.rxSEstate$linBytes <- 0
.rxSEstate$linN <- 0L
.rxSEstate$linHits <- 0L
.rxSEstate$linMiss <- 0L
.rxSEstate$linNBusy <- NULL

.rxSEinvalidate <- function() {
  .rxSEstate$dTemplates <- NULL
  .rxSEstate$dGen <- (.rxSEstate$dGen + 1L) %% .Machine$integer.max
  invisible()
}

## The state a translation depends on, and the cache settings, for the C
## translators (src/seCache.h): everything but the last two entries is the
## cache key, so a change in any of them clears the cache before it is used.
.rxSEscipen <- function() {
  .s <- suppressWarnings(as.integer(getOption("scipen", 0L)))
  if (length(.s) != 1L || is.na(.s)) 0L else .s
}

.rxSEstamp <- function(numDer = .rxSEstate$fromNumDer) {
  .mb <- suppressWarnings(as.integer(getOption("rxode2.symengineCacheMB", 256L)))
  if (length(.mb) != 1L || is.na(.mb) || .mb < 1L) {
    .mb <- 256L
  }
  c(
    as.integer(numDer),
    .rxSEstate$dGen,
    as.integer(isTRUE(.rxSEstate$sumProdSum)),
    as.integer(isTRUE(.rxSEstate$sumProdProd)),
    as.integer(isTRUE(.rxSEstate$promoteLinB)),
    ## options(scipen=): as.character() writes numbers by it (SE_STAMP_SCIPEN)
    .rxSEscipen(),
    as.integer(isTRUE(getOption("rxode2.symengineCache", TRUE))),
    .mb
  )
}

## Can the R walker's translation of txt be cached?  Not when it calls a
## function rxode2 does not know, which the R walker looks up in the caller's
## environment (an R user function) -- every call is checked, since the C
## decline reason names only the FIRST thing the C walk could not do.
## linCmt() also carries session state through rxToSE().
.rxSEcallerFree <- function(txt, toSE = FALSE) {
  ## as.character() writes numbers by OutDec, which no key holds; a backtick can hide a name
  if (!identical(getOption("OutDec", "."), ".") || grepl("`", txt, fixed = TRUE)) {
    return(FALSE)
  }
  .f <- regmatches(txt, gregexpr("[A-Za-z_.][A-Za-z0-9_.]*(?=\\s*\\()", txt, perl = TRUE))[[1]]
  if (toSE && any(startsWith(.f, "linCmt"))) {
    return(FALSE)
  }
  all(.f %in% .rxDtemplates()$known)
}

## The linCmt() context of the session (.rxToSElinCmt) as one string; `which*` is
## left out, as it is always written before it is read
.rxSElinCmtCtx <- function() {
  .n <- setdiff(sort(names(.rxToSElinCmt)), c("which", "which1", "which2"))
  paste(.n, as.character(mget(.n, envir = .rxToSElinCmt)), sep = "=", collapse = ";")
}

## The R walker's linCmtB() translations are cached too (the C translator does not take that text).
## An answer depends on the translation state: the C stamp, the event-sensitivity modes (stepZeroD, parHistD),
## the linCmt() context (a second derivative goes back through rxToSE(), which reads it),
## whether a left-hand side is being written and whether the C translator is on.  The key is a hash
## of the kind, that state and the text.  The hashes are kept in a fixed number of buckets (the
## first three hex digits), each a named character vector: an environment binding per hash would
## intern an R symbol that is never freed.  Only answers that call nothing from the caller's
## environment are kept (.rxSEcallerFree()), an answer larger than the bound is not kept, and the
## cache holds at most a quarter of options(rxode2.symengineCacheMB=) in answer bytes, then is
## emptied.
.rxSElinStamp <- function() {
  c(
    .rxSElinCmtCtx(),
    .rxSEstamp(),
    as.integer(isTRUE(.rxSEstate$stepZeroD)),
    as.integer(isTRUE(.rxSEstate$parHistD)),
    as.integer(isTRUE(.rxSEstate$isLhs)),
    ## a nested translation takes the C or the R route by this option
    as.integer(isTRUE(getOption("rxode2.symengineC", TRUE)))
  )
}

## The globals a nested rxToSE()/rxFromSE() resets (the caller's environment, the derivative
## mode, the linCmt() context).  A walk that translates again restores them, so the rest of the
## walk -- and a linCmtB() node cache hit, which skips that walk -- sees the caller's.
.rxSEglobalsSave <- function() {
  list(
    fromParent = .rxFromSE.envir$parent,
    toParent = .rxToSE.envir$parent,
    st = mget(c("fromNumDer", "promoteLinB", "isLhs", "lastAssignedDdt"), envir = .rxSEstate),
    lin = as.list(.rxToSElinCmt, all.names = TRUE)
  )
}

.rxSEglobalsRestore <- function(s) {
  .rxFromSE.envir$parent <- s$fromParent
  .rxToSE.envir$parent <- s$toParent
  list2env(s$st, envir = .rxSEstate)
  rm(list = ls(.rxToSElinCmt, all.names = TRUE), envir = .rxToSElinCmt)
  list2env(s$lin, envir = .rxToSElinCmt)
  invisible()
}

.rxSElinKey <- function(kind, st, txt) {
  digest::digest(paste(c(kind, st, txt), collapse = "\001"), algo = "md5", serialize = FALSE)
}

.rxSElinClear <- function() {
  .rxSEstate$linCache <- NULL
  .rxSEstate$linBytes <- 0
  .rxSEstate$linN <- 0L
  invisible()
}

.rxSElinGet <- function(key) {
  .h <- unname(.rxSEstate$linCache[[substr(key, 1L, 3L)]][key])
  if (is.null(.h) || is.na(.h)) {
    .h <- NULL
    .rxSEstate$linMiss <- .rxSEstate$linMiss + 1L
  } else {
    .rxSEstate$linHits <- .rxSEstate$linHits + 1L
  }
  .h
}

.rxSElinPut <- function(key, val, st, txt) {
  ## the state must be what the walk started with (a nested translation may change it),
  ## and the walk must not have called anything of the caller's
  if (
    !is.character(val) ||
      length(val) != 1L ||
      !identical(.rxSElinStamp(), st) ||
      !.rxSEcallerFree(txt)
  ) {
    return(invisible())
  }
  .cap <- .rxSEstamp()[8L] * 262144
  .sz <- nchar(val, "bytes") + 200
  if (.sz > .cap) {
    return(invisible())
  }
  if (!is.environment(.rxSEstate$linCache) || .rxSEstate$linBytes + .sz > .cap || .rxSEstate$linN >= 16384L) {
    .rxSEstate$linCache <- new.env(parent = emptyenv())
    .rxSEstate$linBytes <- 0
    .rxSEstate$linN <- 0L
  }
  .rxSEstate$linBytes <- .rxSEstate$linBytes + .sz
  .rxSEstate$linN <- .rxSEstate$linN + 1L
  .bk <- substr(key, 1L, 3L)
  .b <- .rxSEstate$linCache[[.bk]]
  .b[key] <- val
  assign(.bk, .b, envir = .rxSEstate$linCache)
  invisible()
}

## decline reasons the C translators report (seWhy in src/seFromSEarena.h):
## an unknown function, which R resolves in the caller's environment
.rxSEwhyUnknownFn <- 9L
## decline reasons after which rxToSE()'s R walker answer is cached: only
## SE_WHY_OTHER, an expression shape the C walk does not write itself
.rxSEwhyToSEcache <- 11L

#' Reset the symengine translation cache
#'
#' `rxToSE()` and `rxFromSE()` remember the translations they have made, so
#' text that is translated again (as symbolic-derivative builds do, line after
#' line) is not re-parsed.  The cache is cleared automatically when a new
#' translation session starts (`rxS()`, or `rxToSE()` with an `envir`), when
#' the derivative or user-function tables change, and when it grows past
#' `getOption("rxode2.symengineCacheMB", 256)` megabytes.  Set
#' `options(rxode2.symengineCache = FALSE)` to turn it off.
#'
#' @return nothing, called for its side effect
#' @author Matthew L. Fidler
#' @export
#' @family Symbolic tools
rxSymEngineCacheReset <- function() {
  .Call(`_rxode2_seCacheResetR`)
  .rxSElinClear()
  invisible()
}

## The C translator (src/rxToSE.c) for rxode2 -> symengine text.  Returns
## NA_character_ for anything it does not reproduce exactly, and those fall
## back to the R walker below.  Shares options(rxode2.symengineC=) with
## .rxFromSEC(): both are the same translation moved to C.
.rxToSEC <- function(x) {
  .Call(`_rxode2_rxToSEChar`, as.character(x), .rxSEstamp())
}

#' rxode2 to symengine environment
#'
#' @param x expression
#'
#' @param envir default is `NULL`; Environment to put symengine
#'     variables in.
#'
#' @param progress shows progress bar if true.
#'
#' @param promoteLinSens Promote solved linear compartment systems to
#'     sensitivity-based solutions.
#'
#' @param unknownDerivatives When handling derivatives from unknown
#'     functions, the translator will translate into different types
#'     of numeric derivatives.  The currently supported methods are:
#'
#'     - `forward` for forward differences
#'     - `central` for central differences
#'     - `error` for throwing an error for unknown derivatives
#'
#' @param parent is the parent environment to look for R-based user functions
#'
#' @return An rxode2 symengine environment
#' @author Matthew L. Fidler
#' @export
#' @family Symbolic tools
#' @examples
#' if (requireNamespace("symengine", quietly = TRUE)) {
#'   # rxode2 syntax -> symengine syntax
#'   print(rxToSE("central / v * exp(-ke * t)"))
#'   # and back
#'   print(rxFromSE("exp(-ke*t)*central/v"))
#' }
rxToSE <- function(x, envir = NULL, progress = FALSE, promoteLinSens = TRUE, parent = parent.frame()) {
  if (!is.null(envir)) {
    ## loading a model into a symengine environment starts a new translation
    ## session (see rxSymEngineCacheReset())
    rxSymEngineCacheReset()
  }
  .udfEnvLocal(parent)
  .rxToSE.envir$parent <- parent
  .rxToSElinCmt$linCmt <- NULL # no linCmt() found
  .rxToSElinCmt$lag <- NULL
  if (exists("t", envir = .rxToSElinCmt, inherits = FALSE)) {
    rm("t", envir = .rxToSElinCmt)
  }
  if (!is.null(envir)) {
    ## An environment a linCmt() model was loaded into keeps that model's
    ## linear system, so an expression translated back into it later (a
    ## first derivative on its way to the second) still maps the linCmt()
    ## states (`central`, `rx__sens_central_BY_p1`, ...) to linCmtB() reads.
    .rxSErestoreLinCmt(envir)
    on.exit(.rxSEkeepLinCmt(envir), add = TRUE)
  }
  .rxSEstate$promoteLinB <- promoteLinSens
  .rxSEstate$isLhs <- FALSE
  .rxSEstate$lastAssignedDdt <- ""
  if (is(substitute(x), "character")) {
    force(x)
    ## The C emitter only accepts self-contained expressions -- no user
    ## functions, no linCmt(); when it declines it returns NA and the R walker
    ## below runs exactly as before.  With an `envir`, .rxToSEenvRhs() runs it
    ## and makes the R walker's bindings.
    if (length(x) == 1L && !is.null(envir) && !is.na(x)) {
      .e <- .rxToSEenvExpr(x)
      if (!is.null(.e)) {
        return(.rxToSEenvRhs(.e, envir))
      }
    } else if (length(x) == 1L && .rxFromSEuseC() && is.null(.rxToSElinCmt$linCmt)) {
      .c <- .rxToSEC(x)
      if (!is.na(.c)) {
        return(.c)
      }
      if (!is.na(x) && isTRUE(attr(.c, "why") %in% .rxSEwhyToSEcache) && .rxSEcallerFree(x, toSE = TRUE)) {
        ## A single expression the R walker translates without touching the
        ## caller's functions or any session state: remember its answer.
        ## Statements (a parse failure here) and calls the C side does not
        ## know (user functions, linCmt) are left alone.
        .ret <- .rxToSE(eval(parse(text = paste0("quote({", x, "})"))), envir, progress)
        if (is.character(.ret) && length(.ret) == 1L) {
          .Call(`_rxode2_seCachePutR`, 1L, x, .ret)
        }
        return(.ret)
      }
    }
  } else if (is(substitute(x), "{")) {
    x <- deparse1(substitute(x))
    if (x[1] == "{") {
      x <- x[-1]
      x <- x[-length(x)]
    }
    x <- paste(x, collapse = "\n")
  } else {
    .xc <- as.character(substitute(x))
    x <- substitute(x)
    if (length(.xc) == 1) {
      .found <- FALSE
      .frames <- seq(1, sys.nframe())
      .frames <- .frames[.frames != 0]
      for (.f in .frames) {
        .env <- parent.frame(.f)
        if (exists(.xc, envir = .env)) {
          .val2 <- try(get(.xc, envir = .env), silent = TRUE)
          if (inherits(.val2, "character")) {
            .val2 <- eval(parse(text = paste0("quote({", .val2, "})")))
            return(.rxToSE(.val2, envir = envir, progress = progress))
          } else if (inherits(.val2, "numeric") || inherits(.val2, "integer")) {
            return(sprintf("%s", .val2))
          }
        }
      }
    }
    return(.rxToSE(x, envir = envir, progress = progress))
  }
  return(.rxToSE(eval(parse(text = paste0("quote({", x, "})"))), envir, progress))
}

## adapted from URLencode
.rxStrEncode <- function(str) {
  paste0(
    "rxQ__",
    vapply(
      str,
      function(str) {
        OK <- "[^ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789]"
        x <- strsplit(str, "")[[1L]]
        z <- grep(OK, x)
        if (length(z)) {
          y <- vapply(
            x[z],
            function(x) {
              paste0("_", toupper(as.character(charToRaw(x))), collapse = "")
            },
            ""
          )
          x[z] <- y
        }
        paste(x, collapse = "")
      },
      character(1),
      USE.NAMES = FALSE
    ),
    "__rxQ"
  )
}

.rxStrDecode <- function(x) {
  .nchr <- nchar(x)
  if (.nchr > 10) {
    if (substr(x, 1, 5) == "rxQ__") {
      .x <- charToRaw(substr(x, 6, .nchr - 5))
      .pc <- charToRaw("_")
      .out <- raw(0L)
      .i <- 1L
      while (.i <= length(.x)) {
        if (.x[.i] != .pc) {
          .out <- c(.out, .x[.i])
          .i <- .i + 1L
        } else {
          .y <- as.integer(.x[.i + 1L:2L])
          .y[.y > 96L] <- .y[.y > 96L] - 32L
          .y[.y > 57L] <- .y[.y > 57L] - 7L
          .y <- sum((.y - 48L) * c(16L, 1L))
          .out <- c(.out, as.raw(as.character(.y)))
          .i <- .i + 3L
        }
      }
      return(rawToChar(.out))
    }
  }
  return(x)
}


.rxChrToSym <- function(x) {
  str2lang(.rxStrEncode(x))
}

.rxRepRxQ <- function(x) {
  .nchr <- nchar(x)
  if (.nchr > 10) {
    if (substr(x, 1, 5) == "rxQ__") {
      return(deparse1(.rxStrDecode(x)))
    }
  }
  return(x)
}

## Functions of no argument that are not also variables: symengine gives
## them back as f(NaN), which .rxFromSE() writes as f()
.rxSEnoArgFunction <- "tend"

.rxToSEDualVarFunction <- c(
  "tlast",
  "tlast0",
  "tad",
  "tad0",
  "tafd",
  "tafd0",
  "tfirst",
  "tfirst0",
  "dose",
  "podo",
  "dose0",
  "podo0",
  "dosenum",
  "dosenum0"
)

#' Change rxode2 linCmt states to `linCmtA/B` syntax
#'
#' @param x character expression
#' @param envir Current evaluating environment
#' @param progress Progress information
#' @param isEnvir Tell if this is an environment parse
#' @return Changed expression (as character), or NULL if not
#' @author Matthew L. Fidler
#' @noRd
.rxToSEtoLinCmt <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  if (is.null(.rxToSElinCmt$linCmt)) {
    return(NULL)
  }
  .linCmtB <- .rxToSElinCmt$linCmt == "linCmtB"
  .oral0 <- as.numeric(paste(.rxToSElinCmt$oral0)) == 1
  .ncmt <- as.numeric(paste(.rxToSElinCmt$ncmt))
  .which1 <- NA_integer_
  if (.oral0) {
    if (.ncmt == 1) {
      if (x == "depot") {
        .which1 <- 0L
      } else if (x == "central") {
        .which1 <- 1L
      }
      # The sensitivity equations
      if (.linCmtB) {
        if (x == "rx__sens_central_BY_p1") {
          .which1 <- 2L
        } else if (x == "rx__sens_central_BY_v1") {
          .which1 <- 3L
        } else if (x == "rx__sens_central_BY_ka") {
          .which1 <- 4L
        } else if (x == "rx__sens_depot_BY_ka") {
          .which1 <- 5L
        }
      }
    } else if (.ncmt == 2) {
      if (x == "depot") {
        .which1 <- 0L
      } else if (x == "central") {
        .which1 <- 1L
      } else if (x == "peripheral1") {
        .which1 <- 2L
      }
      if (.linCmtB) {
        if (x == "rx__sens_central_BY_p1") {
          .which1 <- 3L
        } else if (x == "rx__sens_central_BY_v1") {
          .which1 <- 4L
        } else if (x == "rx__sens_central_BY_p2") {
          .which1 <- 5L
        } else if (x == "rx__sens_central_BY_p3") {
          .which1 <- 6L
        } else if (x == "rx__sens_central_BY_ka") {
          .which1 <- 7L
        } else if (x == "rx__sens_peripheral1_BY_p1") {
          .which1 <- 8L
        } else if (x == "rx__sens_peripheral1_BY_v1") {
          .which1 <- 9L
        } else if (x == "rx__sens_peripheral1_BY_p2") {
          .which1 <- 10L
        } else if (x == "rx__sens_peripheral1_BY_p3") {
          .which1 <- 11L
        } else if (x == "rx__sens_peripheral1_BY_ka") {
          .which1 <- 12L
        } else if (x == "rx__sens_depot_BY_ka") {
          .which1 <- 13L
        }
      }
    } else {
      if (x == "depot") {
        .which1 <- 0L
      } else if (x == "central") {
        .which1 <- 1L
      } else if (x == "peripheral1") {
        .which1 <- 2L
      } else if (x == "peripheral2") {
        .which1 <- 3L
      }
      if (.linCmtB) {
        if (x == "rx__sens_central_BY_p1") {
          .which1 <- 4L
        } else if (x == "rx__sens_central_BY_v1") {
          .which1 <- 5L
        } else if (x == "rx__sens_central_BY_p2") {
          .which1 <- 6L
        } else if (x == "rx__sens_central_BY_p3") {
          .which1 <- 7L
        } else if (x == "rx__sens_central_BY_p4") {
          .which1 <- 8L
        } else if (x == "rx__sens_central_BY_p5") {
          .which1 <- 9L
        } else if (x == "rx__sens_central_BY_ka") {
          .which1 <- 10L
        } else if (x == "rx__sens_peripheral1_BY_p1") {
          .which1 <- 11L
        } else if (x == "rx__sens_peripheral1_BY_v1") {
          .which1 <- 12L
        } else if (x == "rx__sens_peripheral1_BY_p2") {
          .which1 <- 13L
        } else if (x == "rx__sens_peripheral1_BY_p3") {
          .which1 <- 14L
        } else if (x == "rx__sens_peripheral1_BY_p4") {
          .which1 <- 15L
        } else if (x == "rx__sens_peripheral1_BY_p5") {
          .which1 <- 16L
        } else if (x == "rx__sens_peripheral1_BY_ka") {
          .which1 <- 17L
        } else if (x == "rx__sens_peripheral2_BY_p1") {
          .which1 <- 18L
        } else if (x == "rx__sens_peripheral2_BY_v1") {
          .which1 <- 19L
        } else if (x == "rx__sens_peripheral2_BY_p2") {
          .which1 <- 20L
        } else if (x == "rx__sens_peripheral2_BY_p3") {
          .which1 <- 21L
        } else if (x == "rx__sens_peripheral2_BY_p4") {
          .which1 <- 22L
        } else if (x == "rx__sens_peripheral2_BY_p5") {
          .which1 <- 23L
        } else if (x == "rx__sens_peripheral2_BY_ka") {
          .which1 <- 24L
        } else if (x == "rx__sens_depot_BY_ka") {
          .which1 <- 25L
        }
      }
    }
  } else {
    if (.ncmt == 1) {
      if (x == "central") {
        .which1 <- 0L
      }
      if (.linCmtB) {
        if (x == "rx__sens_central_BY_p1") {
          .which1 <- 1L
        } else if (x == "rx__sens_central_BY_v1") {
          .which1 <- 2L
        }
      }
    } else if (.ncmt == 2) {
      if (x == "central") {
        .which1 <- 0L
      } else if (x == "peripheral1") {
        .which1 <- 1L
      }
      if (.linCmtB) {
        if (x == "rx__sens_central_BY_p1") {
          .which1 <- 2L
        } else if (x == "rx__sens_central_BY_v1") {
          .which1 <- 3L
        } else if (x == "rx__sens_central_BY_p2") {
          .which1 <- 4L
        } else if (x == "rx__sens_central_BY_p3") {
          .which1 <- 5L
        } else if (x == "rx__sens_peripheral1_BY_p1") {
          .which1 <- 6L
        } else if (x == "rx__sens_peripheral1_BY_v1") {
          .which1 <- 7L
        } else if (x == "rx__sens_peripheral1_BY_p2") {
          .which1 <- 8L
        } else if (x == "rx__sens_peripheral1_BY_p3") {
          .which1 <- 9L
        }
      }
    } else if (.ncmt == 3) {
      if (x == "central") {
        .which1 <- 0L
      } else if (x == "peripheral1") {
        .which1 <- 1L
      } else if (x == "peripheral2") {
        .which1 <- 2L
      }
      if (.linCmtB) {
        if (x == "rx__sens_central_BY_p1") {
          .which1 <- 3L
        } else if (x == "rx__sens_central_BY_v1") {
          .which1 <- 4L
        } else if (x == "rx__sens_central_BY_p2") {
          .which1 <- 5L
        } else if (x == "rx__sens_central_BY_p3") {
          .which1 <- 6L
        } else if (x == "rx__sens_central_BY_p4") {
          .which1 <- 7L
        } else if (x == "rx__sens_central_BY_p5") {
          .which1 <- 8L
        } else if (x == "rx__sens_peripheral1_BY_p1") {
          .which1 <- 9L
        } else if (x == "rx__sens_peripheral1_BY_v1") {
          .which1 <- 10L
        } else if (x == "rx__sens_peripheral1_BY_p2") {
          .which1 <- 11L
        } else if (x == "rx__sens_peripheral1_BY_p3") {
          .which1 <- 12L
        } else if (x == "rx__sens_peripheral1_BY_p4") {
          .which1 <- 13L
        } else if (x == "rx__sens_peripheral1_BY_p5") {
          .which1 <- 14L
        } else if (x == "rx__sens_peripheral2_BY_p1") {
          .which1 <- 15L
        } else if (x == "rx__sens_peripheral2_BY_v1") {
          .which1 <- 16L
        } else if (x == "rx__sens_peripheral2_BY_p2") {
          .which1 <- 17L
        } else if (x == "rx__sens_peripheral2_BY_p3") {
          .which1 <- 18L
        } else if (x == "rx__sens_peripheral2_BY_p4") {
          .which1 <- 19L
        } else if (x == "rx__sens_peripheral2_BY_p5") {
          .which1 <- 20L
        }
      }
    }
  }
  if (is.na(.which1)) {
    return(NULL)
  }
  if (!.linCmtB) {
    # linCmtA(rx__PTR__, t, linCmt, ncmt, oral0, which, trans,
    #         p1, v1, p2, p3, p4, p5, ka)
    .rxToSElinCmt$which <- .which1
    return(sprintf(
      "linCmtA(rx__PTR__, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s)",
      .rxToSElinCmt$t,
      .rxToSElinCmt$linCmtN,
      .rxToSElinCmt$ncmt,
      .rxToSElinCmt$oral0,
      .rxToSElinCmt$which,
      .rxToSElinCmt$trans,
      .rxToSElinCmt$p1,
      .rxToSElinCmt$v1,
      .rxToSElinCmt$p2,
      .rxToSElinCmt$p3,
      .rxToSElinCmt$p4,
      .rxToSElinCmt$p5,
      .rxToSElinCmt$ka
    ))
  } else {
    .rxToSElinCmt$which1 <- .which1
    .rxToSElinCmt$which2 <- -2L
    return(sprintf(
      "linCmtB(rx__PTR__, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s%s)",
      .rxToSElinCmt$t,
      .rxToSElinCmt$linCmtN,
      .rxToSElinCmt$ncmt,
      .rxToSElinCmt$oral0,
      .rxToSElinCmt$which1,
      .rxToSElinCmt$which2,
      .rxToSElinCmt$trans,
      .rxToSElinCmt$p1,
      .rxToSElinCmt$v1,
      .rxToSElinCmt$p2,
      .rxToSElinCmt$p3,
      .rxToSElinCmt$p4,
      .rxToSElinCmt$p5,
      .rxToSElinCmt$ka,
      if (is.null(.rxToSElinCmt$lag)) "" else paste0(", ", .rxToSElinCmt$lag)
    ))
  }
}

# The modeled delays of a model, as a named list (compartment -> right hand
# side), read from its alag()/lag() statements before the model is loaded: the
# delay symbol itself is only assigned after the whole model is loaded, too late
# for a linCmt() read that comes first.  Each right hand side has the earlier
# assignments substituted, so it is in terms of the parameters, wherever the
# linCmt() read is and even when a parameter is rescaled in place.
.rxSElinCmtLagScan <- function(expr) {
  .def <- list()
  .ret <- list()
  for (.e in as.list(expr)[-1]) {
    if (!is.call(.e) || !(as.character(.e[[1]])[1] %in% c("=", "<-", "~"))) {
      next
    }
    .lhs <- .e[[2]]
    .rhs <- do.call(substitute, list(.e[[3]], .def))
    .var <- .rxLinCmtDelayVar(.lhs)
    if (!is.null(.var)) {
      # a linCmt() solution stays a symbol
      .def[[.var]] <- if (!any(grepl("^linCmt", all.names(.rhs)))) .rhs
    } else if (is.call(.lhs) && as.character(.lhs[[1]])[1] %in% c("alag", "lag") && length(.lhs) == 2L) {
      .ret[[as.character(.lhs[[2]])]] <- .rhs
    }
  }
  .ret
}

# Bind each modeled delay as the symengine symbol `rx_lcDelay_<cmt>_`.  Called
# before the model is loaded into `envir`: a parameter the model reassigns
# (`WT <- WT/70`) still is the parameter here, so the assignment counts once.
.rxSElinCmtLagBind <- function(expr, envir) {
  envir$..lagRhs <- .rxSElinCmtLagScan(expr)
  for (.cmt in names(envir$..lagRhs)) {
    .rhs <- envir$..lagRhs[[.cmt]]
    .env <- new.env(parent = envir)
    for (.v in all.vars(.rhs)) {
      if (!exists(.v, envir = envir)) {
        assign(.v, symengine::Symbol(.v), envir = .env)
      }
    }
    .val <- eval(str2lang(.rxToSE(.rhs, envir = envir)), envir = .env)
    assign(paste0("rx_lcDelay_", .cmt, "_"), symengine::S(.val), envir = envir)
  }
  invisible()
}

# The delay of the linCmt() doses appended as the extra argument of linCmtB()
# when the model declares one; only its derivatives read it.  `args` is the
# linCmtB() call as a list: the function name, then its 15 arguments.  The
# delay reads hold for ONE delay: when the depot and central compartments are
# delayed differently the argument combines both (a sum of exponentials, which
# cannot cancel), so that a derivative wrt either delay emits a lag read and
# .rxLinCmtDoseTimeSensCheck() refuses the model instead of it being 0.
.rxSElinCmtAddLag <- function(args, envir) {
  if (length(args) != 16L) {
    return(args)
  }
  .cmt <- c(if (as.numeric(paste(args[[6]])) == 1) "depot", "central")
  .cmt <- intersect(.cmt, names(envir$..lagRhs))
  .cmt <- .cmt[!duplicated(unname(envir$..lagRhs[.cmt]))]
  if (length(.cmt) == 0L) {
    return(args)
  }
  .sym <- paste0("rx_lcDelay_", .cmt, "_")
  if (length(.sym) > 1L) {
    .sym <- paste0("exp(", .sym, ")", collapse = "+")
  }
  c(args, list(.sym))
}

#' Change rxode2 syntax to symengine syntax for symbols and numbers
#'
#' @param x expression
#' @param envir Current evaluating environment
#' @param progress Progress information
#' @param isEnvir Tell if this is an environment parse
#' @return Changed expression (as character)
#' @author Matthew L. Fidler
#' @noRd
.rxToSENameOrAtomic <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  .cnst <- names(.rxSEreserved)
  if (is.character(x)) {
    .ret <- .rxChrToSym(x)
    .ret2 <- as.character(.ret)
    if (isEnv) {
      .ret2 <- as.character(.ret)
      assign(.ret2, symengine::Symbol(.ret2), envir = envir)
    }
    return(.ret)
  } else {
    .ret <- as.character(x)
    if (!.rxSEstate$isLhs && isEnv && is.environment(envir)) {
      # A read of a reassigned lagged variable before its last assignment uses
      # the snapshot symbol; d/dt() is evaluated after the whole model is
      # loaded, so it cannot rely on the variable's binding (#1445).
      .n <- envir$..laggedAssignN[.ret]
      .i <- envir$..laggedAssignSeen[.ret]
      if (length(.n) == 1L && !is.na(.n) && length(.i) == 1L && !is.na(.i) && .i < .n) {
        .snap <- paste0("rx_lagv", .i, "_", .ret)
        if (!exists(.snap, envir = envir, inherits = FALSE)) {
          assign(.snap, symengine::Symbol(.snap), envir = envir)
        }
        return(.snap)
      }
    }
    if (!.rxSEstate$isLhs && isEnv && is.environment(envir) && isTRUE(envir$..inDdtRhs)) {
      .snap <- .rxSEreassignSnapName(envir, .ret)
      if (!is.null(.snap)) {
        return(.snap)
      }
    }
    if (!.rxSEstate$isLhs && .ret %in% .rxToSEDualVarFunction && !.rxSEisModelVar(envir, .ret, isEnv)) {
      ## A bare dose-history name (tad, dosenum, tlast, ...) used as a *value*
      ## expands to its functional form (e.g. tad -> (t-tlast())).  When the same
      ## name is an assignment *target* (e.g. `tad = tad()`, which FOCEi's FD model
      ## emits) it must stay a plain symbol -- otherwise the lhs is rewritten into
      ## the function body and produces an invalid assignment like
      ## `(t-tlast()) = t-tlast()`, which breaks analytic Jacobian (calcJac)
      ## generation for the model (notably delay()/DDE models, which force the
      ## Jacobian-requiring dense solver).
      .ret <- paste0(.ret, "()")
      .ret <- rxToSE(.ret)
      return(.ret)
    } else if (any(.ret == .cnst)) {
      .ret <- paste0("rx_SymPy_Res_", .ret)
      if (isEnv && is.name(x)) {
        if (substr(x, 1, 1) != ".") {
          if (!exists(.ret, envir = envir, inherits = FALSE)) {
            .rxSEassign(.ret, symengine::Symbol(.ret), envir)
          }
        }
      }
      return(.ret)
    } else {
      .lin <- .rxToSEtoLinCmt(.ret, envir = envir, progress = progress, isEnv = isEnv)
      if (!is.null(.lin)) {
        return(.lin)
      }
      .ret0 <- .rxSEcnt[.ret]
      if (is.na(.ret0)) {
        if (isEnv && is.name(x)) {
          ## message(.ret)
          if (substr(x, 1, 1) != ".") {
            ## inherits = FALSE: a global or attached object of this name is not the variable's symbol
            if (!exists(.ret, envir = envir, inherits = FALSE) && is.name(x)) {
              assign(.ret, symengine::Symbol(.ret), envir = envir)
            }
          }
        }
        return(.ret)
      }
      return(setNames(.ret0, NULL))
    }
  }
}

.rxToSECurlyBrace <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  .x2 <- x[-1]
  if (progress) {
    rxProgress(length(.x2))
    on.exit(.rxProgressExit())
    .ret <- paste(
      lapply(.x2, function(x) {
        rxTick()
        .rxToSE(x, envir = envir)
      }),
      collapse = "\n"
    )
    rxProgressStop()
  } else {
    .ret <- paste(lapply(.x2, .rxToSE, envir = envir), collapse = "\n")
  }
  ## Assign and evaluate deferred items.
  if (isEnv) {
    for (.var in names(envir$..ddt..)) {
      .expr <- envir$..ddt..[[.var]]
      .expr <- eval(parse(text = .expr))
      assign(.var, .expr, envir = envir)
      .rx <- paste0(
        rxFromSE(.var),
        "=",
        .rxSEiniText(.var, rxFromSE(.expr), envir)
      )
      assign("..ddt", c(envir$..ddt, .rx), envir = envir)
    }
    for (.var in names(envir$..sens0..)) {
      .expr <- envir$..sens0..[[.var]]
      .expr <- eval(parse(text = .expr))
      assign(.var, .expr, envir = envir)
      .rx <- paste0(
        rxFromSE(.var),
        "=",
        .rxSEiniText(.var, rxFromSE(.expr), envir)
      )
      assign("..sens0", c(envir$..sens0, .rx), envir = envir)
    }
    for (.var in names(envir$..jac0..)) {
      .expr <- envir$..jac0..[[.var]]
      .expr <- eval(parse(text = .expr))
      assign(.var, .expr, envir = envir)
      .rx <- paste0(
        rxFromSE(.var),
        "=",
        rxFromSE(.expr)
      )
      assign("..jac0", c(envir$..jac0, .rx), envir = envir)
    }
  }
  return(.ret)
}


.rxToSEArithmeticOperators <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  if (length(x) == 3) {
    if (identical(x[[1]], quote(`/`))) {
      .x2 <- x[[2]]
      .x3 <- x[[3]]
      ## df(%s)/dy(%s)
      if (
        identical(.x2, quote(`d`)) &&
          identical(.x3[[1]], quote(`dt`))
      ) {
        if (length(.x3[[2]]) == 1) {
          .state <- as.character(.x3[[2]]) # .rxToSE(.x3[[2]], envir = envir)
        } else {
          .state <- .rxToSE(.x3[[2]], envir = envir)
        }
        if (.rxSEstate$isLhs) {
          .rxSEstate$lastAssignedDdt <- .state
        }
        return(paste0("rx__d_dt_", .state, "__"))
      } else {
        if (length(.x2) == 2 && length(.x3) == 2) {
          if (
            identical(.x2[[1]], quote(`df`)) &&
              identical(.x3[[1]], quote(`dy`))
          ) {
            if (length(.x2[[2]]) == 1) {
              .state <- as.character(.x2[[2]])
            } else {
              .state <- .rxToSE(.x2[[2]], envir = envir)
            }
            if (length(.x3[[2]]) == 1) {
              .var <- as.character(.x3[[2]])
            } else {
              .var <- .rxToSE(.x3[[2]], envir = envir)
            }
            return(paste0(
              "rx__df_",
              .state,
              "_dy_",
              .var,
              "__"
            ))
          }
        }
        .ret <- paste0(
          .rxToSE(.x2, envir = envir),
          as.character(x[[1]]),
          .rxToSE(.x3, envir = envir)
        )
      }
    } else {
      .ret <- paste0(
        .rxToSE(x[[2]], envir = envir),
        as.character(x[[1]]),
        .rxToSE(x[[3]], envir = envir)
      )
    }
    return(.ret)
  } else {
    ## Unary Operators
    return(paste(
      as.character(x[[1]]),
      .rxToSE(x[[2]], envir = envir)
    ))
  }
}

## The right-hand side of an assignment being loaded into a symengine
## environment, translated by the C emitter when it can, with the bindings
## the R walker would have made along the way: every symbol leaf it reads
## (.rxToSENameOrAtomic) and the largest THETA[]/ETA[] (.rxToSESquareBracket).
## Anything whose walk has wider effects -- a lagged-variable snapshot, a
## dose-history name (whose expansion resets the translation state), linCmt(),
## a pending ..curCall -- or that C declines goes to the R walker as before.
## The single call a string parses to, or NULL for a statement, a symbol,
## several expressions or a parse error (which take the R walker).
.rxToSEenvExpr <- function(x) {
  .p <- tryCatch(str2expression(x), error = function(e) NULL)
  if (length(.p) != 1L || !is.call(.p[[1]])) {
    return(NULL)
  }
  .e <- .p[[1]]
  if (identical(.e[[1]], quote(`{`)) || as.character(.e[[1]])[1] %in% c("=", "<-", "~")) {
    return(NULL)
  }
  .e
}

.rxToSEenvRhs <- function(x, envir) {
  if (!is.call(x) || !.rxFromSEuseC() || !is.null(.rxToSElinCmt$linCmt)) {
    return(.rxToSE(x, envir = envir))
  }
  .cc <- envir$..curCall
  if (length(.cc[.cc != ""]) > 0L) {
    return(.rxToSE(x, envir = envir))
  }
  .r <- .Call(`_rxode2_rxToSEenv`, deparse1(x), .rxSEstamp())
  if (is.null(.r)) {
    return(.rxToSE(x, envir = envir))
  }
  .syms <- unique(.r[[2]])
  ## not names in R's tree: constants R writes back as.character()
  .syms <- .syms[!(.syms %in% c("TRUE", "FALSE", "NaN", "Inf", "NULL"))]
  if (
    any(.syms %in% .rxToSEDualVarFunction) ||
      any(.syms %in% names(envir$..laggedAssignN)) ||
      (isTRUE(envir$..inDdtRhs) && any(.syms %in% names(envir$..reassignN))) ||
      any(.syms %in% sub("^rx_SymPy_Res_", "", envir$..mtimeOrd)) ||
      (any(.syms == "linCmtB") && length(envir$..lagRhs) > 0L) ||
      (!isFALSE(envir$..timeSwitch) && any(all.names(x) %in% c(">=", "<=", ">", "<", "==", "!=")))
  ) {
    return(.rxToSE(x, envir = envir))
  }
  .cnst <- names(.rxSEreserved)
  for (.v in .syms) {
    if (substr(.v, 1, 1) == ".") {
      next
    }
    if (any(.v == .cnst)) {
      .v <- paste0("rx_SymPy_Res_", .v)
      if (!exists(.v, envir = envir, inherits = FALSE)) {
        .rxSEassign(.v, symengine::Symbol(.v), envir)
      }
    } else if (is.na(.rxSEcnt[.v]) && !exists(.v, envir = envir, inherits = FALSE)) {
      assign(.v, symengine::Symbol(.v), envir = envir)
    }
  }
  ## .rxToSESquareBracket(), once per THETA[]/ETA[] in walk order
  for (.k in seq_along(.r[[3]])) {
    .num <- .r[[3]][.k]
    .m <- if (exists("..maxTheta", envir = envir, inherits = FALSE)) get("..maxTheta", envir = envir) else 0
    .funs <- .r[[5]][.k]
    if (nzchar(.funs)) {
      envir$..extraTheta[[.funs]] <- unique(c(envir$..extraTheta[[.funs]], .num))
    }
    assign("..maxTheta", max(.m, .num), envir = envir)
  }
  for (.k in seq_along(.r[[4]])) {
    .num <- .r[[4]][.k]
    .m <- if (exists("..maxEta", envir = envir, inherits = FALSE)) get("..maxEta", envir = envir) else 0
    .funs <- .r[[6]][.k]
    if (nzchar(.funs)) {
      envir$..extraEta[[.funs]] <- unique(c(envir$..extraEta[[.funs]], .num))
    }
    assign("..maxEta", max(.m, .num), envir = envir)
  }
  .r[[1]]
}

## mtime(v) <- rhs: bind v to its value at this line, so smooth uses of v
## differentiate through it, and keep the declaration (rx__mtimeRhs_<v>__,
## ..mtimeOrd, ..mtimeLines) for the models generated from this environment.
## A comparison reads v itself (see .rxToSEMtimeCmp()).
.rxToSEMtime <- function(var, x, envir) {
  .val <- try(eval(parse(text = paste0("with(envir,", .rxToSE(x[[3]], envir = envir), ")"))), silent = TRUE)
  if (inherits(.val, "try-error")) {
    return(invisible(NULL))
  }
  if (is.numeric(.val)) {
    .val <- symengine::S(as.character(.val))
  }
  .rxSEassign(var, .val, envir)
  assign(paste0("rx__mtimeRhs_", var, "__"), .val, envir = envir)
  .op <- if (identical(x[[1]], quote(`~`))) "~" else "="
  .line <- paste0("mtime(", rxFromSE(var), ")", .op, rxFromSE(.val))
  # the mtime() assigns the variable: the lines that assigned it before would
  # follow it in the generated model and set the model time
  .pre <- paste0("^", gsub(".", "\\.", rxFromSE(var), fixed = TRUE), "[=~]")
  for (.l in c("..lhs", "..lhs0")) {
    .cur <- get0(.l, envir = envir, inherits = FALSE)
    assign(.l, .cur[!grepl(.pre, .cur)], envir = envir)
  }
  # a re-declared variable keeps one declaration, the last
  .w <- match(var, envir$..mtimeOrd)
  if (is.na(.w)) {
    envir$..mtimeOrd <- c(envir$..mtimeOrd, var)
    envir$..mtimeLines <- c(envir$..mtimeLines, .line)
  } else {
    envir$..mtimeLines[.w] <- .line
  }
  invisible(NULL)
}

## A comparison of time with an mtime() variable (t >= v) keeps v itself: the
## switch is an event at the modeled time, whose moving-time jump the event
## sensitivities add (.rxEventSensDerivs()), so the comparison has no
## derivative in the parameters.  A comparison of time with any other
## expression reading an mtime() variable is recorded in ..mtimeCmpExpr
## (refused for sensitivities).  Returns the two translated arguments, NULL
## for one translated as usual.
.rxToSEMtimeCmp <- function(x, envir) {
  .mt <- envir$..mtimeOrd
  .tsw <- envir$..timeSwitch
  if (length(.mt) == 0L && isFALSE(.tsw)) {
    return(list(NULL, NULL))
  }
  # ..mtimeOrd holds symengine names (e -> rx_SymPy_Res_e)
  .se <- function(n) ifelse(n %in% names(.rxSEreserved), paste0("rx_SymPy_Res_", n), n)
  ## (t) >= (tsw) is t >= tsw
  for (.i in 2:3) {
    while (is.call(x[[.i]]) && identical(x[[.i]][[1]], quote(`(`))) {
      x[[.i]] <- x[[.i]][[2]]
    }
  }
  .isT <- function(a) is.name(a) && as.character(a) %in% c("t", "time", "rx_time_pk")
  .isV <- function(a) is.name(a) && .se(as.character(a)) %in% .mt
  .frz <- function(a) {
    .n <- .se(as.character(a))
    .f <- paste0("rx__mtimeFrz_", .n, "__")
    if (!exists(.f, envir = envir, inherits = FALSE)) {
      assign(.f, symengine::Symbol(.n), envir = envir)
    }
    .f
  }
  .a <- x[[2]]
  .b <- x[[3]]
  # third order: no exact jump, the comparison's derivative is 0 (the
  # "check" time-switch pass below records it for the warning)
  .smooth <- isTRUE(.rxSEstate$mtimeSmooth)
  if (!.smooth && .isT(.a) && .isV(.b)) {
    return(list(NULL, .frz(.b)))
  }
  if (!.smooth && .isV(.a) && .isT(.b)) {
    return(list(.frz(.a), NULL))
  }
  if (!isFALSE(.tsw)) {
    return(.rxToSETimeSwitch(x, envir, record = identical(.tsw, "check")))
  }
  .v <- all.vars(x)
  if (any(.se(.v) %in% .mt) && any(.v %in% c("t", "time", "rx_time_pk"))) {
    envir$..mtimeCmpExpr <- unique(c(envir$..mtimeCmpExpr, deparse1(x)))
  }
  list(NULL, NULL)
}

## rxS(timeSwitch = TRUE): a comparison of time with an expression g of the
## parameters (t >= g) is a switch at the moving time g.  It is written as a
## comparison with an internal variable rx_tsw_<k>_ = g (..tswOrd, ..tswVal),
## declared mtime() by the sensitivity models (.rxTimeSwitchLines()), so the
## moving-time jump applies; an mtime() with the same value is reused.  Any
## other comparison reading time is recorded in ..tswRefuse with the symbols
## it depends on and kept as written (.rxTimeSwitchCheck() warns).  With
## record = TRUE nothing is rewritten.  Returns the two translated arguments.
.rxToSETimeSwitch <- function(x, envir, record = FALSE) {
  .tm <- c("t", "time", "rx_time_pk")
  .isT <- function(a) is.name(a) && as.character(a) %in% .tm
  .ta <- .rxToSE(x[[2]], envir = envir)
  .tb <- .rxToSE(x[[3]], envir = envir)
  .states <- .rxSEres(rxState(envir$..mv))
  .deps <- function(txt) {
    .v <- tryCatch(all.vars(str2lang(txt)), error = function(e) NA_character_)
    if (anyNA(.v)) {
      return(NA_character_)
    }
    unique(unlist(lapply(.v, function(.n) {
      .e <- get0(.n, envir = envir, inherits = FALSE)
      if (inherits(.e, "Basic")) {
        .rxEventSensFreeSyms(.e)
      } else if (is.numeric(.e)) {
        character(0)
      } else {
        .n
      }
    })))
  }
  .timeFun <- "(^|[^A-Za-z0-9_.])(tad|tafd|tlast|tfirst|dose|podo)0?[(]"
  .hasTime <- function(txt, deps) {
    anyNA(deps) || any(deps %in% .tm) || grepl(.timeFun, txt)
  }
  .refuse <- function(why, deps) {
    envir$..tswRefuse <- rbind(
      envir$..tswRefuse,
      data.frame(
        expr = gsub("rx_time_pk", "t", deparse1(x), fixed = TRUE),
        why = why,
        deps = paste(deps, collapse = ","),
        stringsAsFactors = FALSE
      )
    )
    list(.ta, .tb)
  }
  .side <- if (.isT(x[[2]])) {
    3L
  } else if (.isT(x[[3]])) {
    2L
  } else {
    0L
  }
  .da <- .deps(.ta)
  .db <- .deps(.tb)
  # (eventSens = "fd" has no jump at the switch: the comparison keeps the smoothed step)
  if (!record && !isTRUE(.rxSEstate$clockSmooth) && (grepl(.timeFun, .ta) || grepl(.timeFun, .tb))) {
    .clk <- .rxToSEDoseClock(.ta, .tb, envir)
    if (!is.null(.clk)) {
      return(.clk)
    }
  }
  if (.side == 0L) {
    if (.hasTime(.ta, .da) || .hasTime(.tb, .db)) {
      return(.refuse("shape", setdiff(c(.da, .db), .tm)))
    }
    return(list(.ta, .tb))
  }
  .txt <- if (.side == 3L) .tb else .ta
  .d <- if (.side == 3L) .db else .da
  if (.hasTime(.txt, .d)) {
    return(.refuse("shape", setdiff(.d, .tm)))
  }
  if (length(.d) == 0L) {
    return(list(.ta, .tb))
  }
  if (any(.d %in% .states)) {
    return(.refuse("state", .d))
  }
  if (record) {
    return(.refuse("switch", .d))
  }
  .val <- try(eval(parse(text = paste0("with(envir,", .txt, ")"))), silent = TRUE)
  if (inherits(.val, "try-error") || !inherits(.val, "Basic")) {
    return(.refuse("shape", .d))
  }
  .key <- as.character(.val)
  .nm <- NULL
  for (.v in envir$..mtimeOrd) {
    .e <- get0(paste0("rx__mtimeRhs_", .v, "__"), envir = envir, inherits = FALSE)
    if (!is.null(.e) && identical(as.character(.e), .key)) {
      .nm <- .v
      break
    }
  }
  .f <- .rxToSEFrozen(if (is.null(.nm)) .rxToSEThreshold(.val, "rx_tsw_", envir) else .nm, envir)
  if (.side == 3L) list(.ta, .f) else list(.f, .tb)
}

## The internal variable <pre><k>_ that holds the threshold g, one for each value and kind: `t > p` ("rx_tsw_", an
## mtime()) and `tad() > p` ("rx_tswc_", an event after each dose) switch at different times
.rxToSEThreshold <- function(g, pre, envir) {
  .is <- startsWith(envir$..tswOrd, pre)
  .w <- which(.is & vapply(envir$..tswVal, as.character, character(1)) == as.character(g))
  if (length(.w) > 0L) {
    return(envir$..tswOrd[.w[1L]])
  }
  .nm <- paste0(pre, sum(.is) + 1L, "_")
  envir$..tswOrd <- c(envir$..tswOrd, .nm)
  envir$..tswVal <- c(envir$..tswVal, list(g))
  .nm
}

## The name a comparison reads the time variable `nm` by: a symbol of its own, without a derivative
.rxToSEFrozen <- function(nm, envir) {
  .f <- paste0("rx__mtimeFrz_", nm, "__")
  if (!exists(.f, envir = envir, inherits = FALSE)) {
    assign(.f, symengine::Symbol(nm), envir = envir)
  }
  .f
}

## A comparison of the dose clock with an expression g of the parameters
## (tad() > exp(tp), t > tlast() + exp(tp), 2 * tad() - g > 0): the internal
## variable rx_tswc_<k>_ = g holds the threshold, so the comparison has no
## derivative; the switch itself is an event .rxClockSwitches() finds in the
## right-hand side.  NULL: the comparison is not of that shape, or g reads a state.
.rxToSEDoseClock <- function(ta, tb, envir) {
  .val <- function(txt) {
    .v <- try(eval(parse(text = paste0("with(envir,", txt, ")"))), silent = TRUE)
    if (is.numeric(.v)) symengine::S(as.character(.v)) else .v
  }
  .a <- .val(ta)
  .b <- .val(tb)
  if (!inherits(.a, "Basic") || !inherits(.b, "Basic")) {
    return(NULL)
  }
  .r <- .rxClockRoot(.a - .b)
  if (is.null(.r) || any(.rxEventSensFreeSyms(.r$g) %in% .rxSEres(rxState(envir$..mv)))) {
    return(NULL)
  }
  if (length(.rxEventSensFreeSyms(.r$g)) == 0L) {
    return(list(ta, tb))
  }
  .f <- .rxToSEFrozen(.rxToSEThreshold(.r$g, "rx_tswc_", envir), envir)
  if (.r$sign > 0) list(.r$clock, .f) else list(.f, .r$clock)
}

.rxSEindicatorFuns <- c("rxGt", "rxGeq", "rxLt", "rxLeq", "rxEq", "rxNeq", "rxAnd", "rxOr", "rxNot")

## The conditions an ifelse() condition fixes, as list(c=, v=) pairs giving
## the value of each in the `yes` branch; NULL when it is not a comparison or
## logical function (only those are 0 or 1)
.rxSEifelseKnown <- function(cond) {
  if (
    !inherits(cond, "Basic") ||
      symengine::get_type(cond) != "FunctionSymbol" ||
      !(symengine::get_name(cond) %in% .rxSEindicatorFuns)
  ) {
    return(NULL)
  }
  .ret <- list(list(c = cond, v = 1L))
  if (symengine::get_name(cond) == "rxNot") {
    .ret[[2L]] <- list(c = symengine::get_args(cond)[[1L]], v = 0L)
  }
  .ret
}

## `e` with the conditions in `known` replaced by their value (`yes` TRUE for
## the ifelse() branch the condition selects); every ifelse() or logical
## function whose arguments change is rebuilt through .rxFunction(), so it
## folds again
.rxSEknow <- function(e, known, yes, cache = new.env(parent = emptyenv())) {
  if (!inherits(e, "Basic")) {
    return(e)
  }
  for (.k in known) {
    if (isTRUE(e == .k$c)) {
      return(symengine::S(if (yes) .k$v else 1L - .k$v))
    }
  }
  .a <- symengine::get_args(e)
  if (length(.a) == 0L) {
    return(e)
  }
  .key <- symengine::get_hash(e)
  .hit <- cache[[paste0(.key, "o")]]
  if (!is.null(.hit) && isTRUE(.hit == e)) {
    return(cache[[paste0(.key, "r")]])
  }
  .a <- lapply(seq_along(.a), function(.i) .a[[.i]])
  .n <- lapply(.a, .rxSEknow, known = known, yes = yes, cache = cache)
  .chg <- !vapply(seq_along(.a), function(.i) isTRUE(.n[[.i]] == .a[[.i]]), logical(1))
  .ret <- e
  if (any(.chg)) {
    if (symengine::get_type(e) == "FunctionSymbol") {
      .ret <- do.call(.rxFunction(symengine::get_name(e)), .n)
    } else {
      for (.i in which(.chg)) {
        .ret <- symengine::subs(.ret, .a[[.i]], .n[[.i]])
      }
    }
  }
  assign(paste0(.key, "o"), e, envir = cache)
  assign(paste0(.key, "r"), .ret, envir = cache)
  .ret
}

#' Count a `~` assignment of a reassigned lagged variable
#'
#' A `~` assignment is inlined rather than emitted, so a read before the
#' variable's next assignment (eg in an earlier `d/dt()`) binds its snapshot
#' symbol to the assigned value (#2149).
#'
#' @param var symengine name of the assigned variable
#' @param value the assigned (loaded) value
#' @param envir the symengine environment
#' @return nothing
#' @author Matthew Fidler
#' @noRd
.rxSElaggedTildeSnap <- function(var, value, envir) {
  if (!length(envir$..laggedAssignN)) {
    return(invisible(NULL))
  }
  .name <- rxFromSE(var)
  .n <- envir$..laggedAssignN[.name]
  if (length(.n) != 1L || is.na(.n)) {
    return(invisible(NULL))
  }
  .seen <- envir$..laggedAssignSeen
  .i <- if (is.na(.seen[.name])) 1L else .seen[.name] + 1L
  .seen[.name] <- .i
  envir$..laggedAssignSeen <- .seen
  if (.i < .n) {
    assign(paste0("rx_lagv", .i, "_", .name), value, envir = envir)
  }
  invisible(NULL)
}

.rxToSEAssignOperators <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  .rxSEstate$isLhs <- TRUE
  .var <- .rxToSE(x[[2]], envir = envir)
  .rxSEstate$isLhs <- FALSE
  .isNum <- FALSE
  if (isEnv) {
    if (length(x[[2]]) == 2) {
      if (as.character(x[[2]][[1]]) == "mtime") {
        .mtimeVar <- .rxToSE(x[[2]][[2]], envir = envir)
        envir$..mtimeVars <- unique(c(.mtimeVar, envir$..mtimeVars))
        .rxToSEMtime(.mtimeVar, x, envir)
        return(invisible(NULL))
      }
      if (as.character(x[[2]][[1]]) == "indLin") {
        ## indLin(state) <- forcing : store the forcing as a per-state symengine
        ## variable (rx__indLinForce_<state>__) so .rxInjectMatExpOdes() can add
        ## it to the matrix-derived d/dt().  The LHS itself has no symengine
        ## variable (.rxToSE returns "" for indLin), so it must be handled here
        ## before the generic assignment below.  A named variable (not a list)
        ## is used so symengine's masked `[[<-` cannot coerce the container.
        .indLinState <- as.character(x[[2]][[2]])
        .force <- eval(parse(
          text = paste0(
            "with(envir,",
            .rxToSE(x[[3]], envir = envir),
            ")"
          )
        ))
        assign(paste0("rx__indLinForce_", .indLinState, "__"), .force, envir = envir)
        return(invisible(NULL))
      }
      if (any(as.character(x[[2]][[1]]) == c("alag", "lag", "F", "f", "rate", "dur"))) {
        envir$..eventVars <- unique(c(.var, envir$..eventVars))
      }
    }
    if (length(x[[2]]) == 3 && as.character(x[[2]][[1]]) == "past") {
      ## past(state, tau) <- expr : non-constant delay() pre-history.  Store the
      ## RHS (rx__past_<state>__, for sensitivity histories) and the delay tau
      ## text (rx__pastTau_<state>__) as per-state symengine env variables, then
      ## return: the line is retained verbatim in the normalized model and must
      ## not enter Jacobian/sensitivity differentiation here (state is the delay
      ## history, differentiated only via its own past() expression).
      .pastState <- as.character(x[[2]][[2]])
      ## Store the history RHS and tau as plain rxode2-syntax TEXT (not symengine
      ## Basics): reading Basics back out of the model env in .rxDelaySensAugment
      ## is subject to symengine's masked get/[[.  The RHS is re-parsed there with
      ## eval(parse(text=), envir=model) for differentiation (the safe pattern).
      .pastText <- function(e) {
        if (!is.character(envir$..doConst)) {
          return(paste(deparse(e), collapse = " "))
        }
        # the adjoint expansion re-emits the line, so read the variables as of
        # this statement's position
        .pe <- eval(parse(text = paste0("with(envir,", .rxToSEenvRhs(e, envir), ")")))
        rxFromSE(.pe)
      }
      assign(paste0("rx__pastRhs_", .pastState, "__"), .pastText(x[[3]]), envir = envir)
      assign(paste0("rx__pastTau_", .pastState, "__"), .pastText(x[[2]][[3]]), envir = envir)
      return(invisible(NULL))
    }
  }
  if (inherits(x[[3]], "numeric") || inherits(x[[3]], "integer")) {
    .isNum <- TRUE
    if (isEnv) {
      if (.rxSEbindConst(envir, .var)) {
        .rxSEassign(.var, x[[3]], envir)
      }
    }
    .expr <- x[[3]]
  }
  if (isEnv) {
    # a d/dt() (or dose property, initial condition, df()/dy()) is evaluated
    # after the whole model is loaded, so it reads a variable reassigned later
    # through the snapshot of its value here (#2144)
    if (
      length(envir$..reassignN) > 0L &&
        regexpr(.regSEdosing, .var) != -1
    ) {
      envir$..inDdtRhs <- TRUE
      on.exit(envir$..inDdtRhs <- FALSE, add = TRUE)
    }
    .expr <- paste0(
      "with(envir,",
      .rxToSEenvRhs(x[[3]], envir),
      ")"
    )
    envir$..inDdtRhs <- FALSE
    # A variable that is referenced inside a history function (lag/lead/diff/...)
    # must be emitted as an lhs and bound as a bare symbol, so downstream uses
    # (including the history reference) stay symbolic and the defining line is not
    # inlined or dead-code eliminated.
    # .var is the symengine name (rx_SymPy_Res_E for E): compare in that form
    if (!is.null(envir$..laggedVars) && any(.var == .rxSEres(envir$..laggedVars)) && !identical(x[[1]], quote(`~`))) {
      .val <- try(eval(parse(text = .expr)), silent = TRUE)
      if (!inherits(.val, "try-error")) {
        # A lagged variable assigned more than once is read through a snapshot
        # symbol after every assignment but the last, so an lhs that reads an
        # earlier value is not computed with the final one (#1435); lag()
        # still reads the variable itself, which holds the final value.
        .name <- rxFromSE(.var)
        .rx <- paste0(.name, "=", rxFromSE(.val))
        .sym <- symengine::Symbol(.var)
        .snap <- NULL
        .n <- envir$..laggedAssignN[.name]
        if (length(.n) == 1L && !is.na(.n)) {
          .seen <- envir$..laggedAssignSeen
          .i <- if (is.na(.seen[.name])) 1L else .seen[.name] + 1L
          .seen[.name] <- .i
          envir$..laggedAssignSeen <- .seen
          if (.i < .n) {
            .snap <- paste0("rx_lagv", .i, "_", .name)
            .rx <- c(.rx, paste0(.snap, "=", .name))
            .sym <- symengine::Symbol(.snap)
          }
        }
        assign("..lhs", c(envir$..lhs, .rx), envir = envir)
        # kept as symengine objects: symengine::S() cannot read a dotted name back
        .defName <- paste0("..laggedDef", length(envir$..laggedDef) + 1L)
        assign(.defName, if (inherits(.val, "Basic")) .val else symengine::S(.val), envir = envir)
        assign("..laggedDef", c(envir$..laggedDef, stats::setNames(.defName, .var)), envir = envir)
        # The current-time value of a lagged variable that is an ordinary
        # expression (snapshotted or final) carries its derivative chain
        # (bio <- exp(tf) must give d bio/d tf); a history read lag(bio) is a
        # separate value with its own derivative (R/lagSens.R).  A variable defined as a history call stays a
        # bare symbol.  Only the loads that differentiate the model do this
        # (rxS(bindLagged = TRUE), set by .rxLoadPrune() and pkTime): a plain
        # rxS() keeps d/dt() reading the variable by name (#1445).
        if (isTRUE(envir$..bindLagged)) {
          if (!.rxIsHistCall(x[[3]])) {
            if (!is.null(.snap)) {
              assign(.snap, .val, envir = envir)
            }
            .sym <- .val
          }
          # the value lag() reads: the last assignment
          assign(paste0("..lagVal_", .name), .sym, envir = envir)
        }
        .rxSEassign(.var, .sym, envir)
        return(invisible(NULL))
      }
    }
    if (regexpr(.regSEdosingDdt, .var) != -1) {
      if (endsWith(.var, "_ini_0__") && !.rxIsNumText(deparse1(x[[3]]))) {
        assign("..iniExpr", unique(c(envir$..iniExpr, .var)), envir = envir)
      }
      ## A d/dt(state) whose state is read by delay() is a genuine ODE, not a
      ## derivable sensitivity -- keep it in ..ddt.. even if its name matches the
      ## sensitivity convention.
      .ddtState <- if (regexpr(.regSEddt, .var) != -1) {
        sub(rex::rex(start, "rx__d_dt_", capture(anything), "__", end), "\\1", .var)
      } else {
        NA_character_
      }
      .isDelayedOde <- !is.na(.ddtState) &&
        !is.null(envir$..delayedStates) &&
        (.ddtState %in% envir$..delayedStates)
      if (
        !.isDelayedOde &&
          regexpr(.regSEsens, .var) != -1
      ) {
        .lst <- get("..sens0..", envir = envir)
        .lst[[.var]] <- .expr
        assign("..sens0..", .lst, envir = envir)
        invisible(NULL)
      } else {
        .lst <- get("..ddt..", envir = envir)
        .read <- names(.lst)
        .read <- .read[vapply(
          .read,
          function(.n) grepl(.n, .expr, fixed = TRUE),
          logical(1),
          USE.NAMES = FALSE
        )]
        if (length(.read) > 0L) {
          # a deferred d/dt() read here (its own earlier value, as rxPrune()
          # writes an if/else, or another state's) is bound to its value at
          # this statement, not to its final value
          .expr <- paste0(
            "local({ .envPrev <- new.env(parent = envir); ",
            paste0(
              "assign(\"",
              .read,
              "\", ",
              vapply(.read, function(.n) .lst[[.n]], character(1), USE.NAMES = FALSE),
              ", envir = .envPrev); ",
              collapse = ""
            ),
            gsub("with(envir,", "with(.envPrev,", .expr, fixed = TRUE),
            " })"
          )
        }
        if (is.character(envir$..doConst)) {
          # a caller that re-emits the model (the adjoint expansion) needs the
          # values at the statement's position, not after later reassignments
          .n <- if (is.null(envir$..adjNowN)) 1L else envir$..adjNowN + 1L
          assign("..adjNowN", .n, envir = envir)
          .tmp <- paste0("rxAdjNow", .n, "x")
          assign(.tmp, eval(parse(text = .expr)), envir = envir)
          .expr <- paste0("with(envir,", .tmp, ")")
        }
        .lst[[.var]] <- .expr
        assign("..ddt..", .lst, envir = envir)
        invisible(NULL)
      }
    } else if (regexpr(.regSEjac, .var) != -1) {
      .lst <- get("..jac0..", envir = envir)
      .lst[[.var]] <- .expr
      ## the list is not a value: pasting it per line is quadratic in the model size
      assign("..jac0..", .lst, envir = envir)
      invisible(NULL)
    } else if (!identical(x[[1]], quote(`~`))) {
      if (is.call(x[[3]]) && identical(as.character(x[[3]][[1]]), "linCmt")) {
        .rxSEassign(.var, symengine::Symbol(.var), envir)
        .rxSEreassignSnap(envir, x[[2]], symengine::Symbol(.var))
        .name <- rxFromSE(.var)
        .rx <- paste0(.name, "=", paste(deparse(x[[3]]), collapse = ""))
        if (regexpr("^(nlmixr|rx)_", .var) == -1) {
          assign("..lhs", c(envir$..lhs, .rx), envir = envir)
        }
        return(invisible(NULL))
      }
      .expr <- try(eval(parse(text = .expr)), silent = TRUE)
      if (inherits(.expr, "try-error")) {
        ## the try-error is a character vector, so without this it is stored as
        ## the variable's value and emitted into the model as `<var>=.expr`,
        ## which only fails later (or not at all, when nothing reads the
        ## variable) with no hint of where it came from
        stop(
          sprintf(
            gettext("could not load '%s' into symengine: %s"),
            rxFromSE(.var),
            conditionMessage(attr(.expr, "condition"))
          ),
          call. = FALSE
        )
      }
      .isNum <- (inherits(.expr, "numeric") || inherits(.expr, "integer"))
      if (
        (.isNum && (.rxSEbindConst(envir, .var) || .rxSEreassignEarly(envir, x[[2]]))) ||
          (!.isNum)
      ) {
        .rxSEassign(.var, .expr, envir)
      } else if (.rxSEisReassigned(envir, x[[2]])) {
        # the last constant of a reassigned variable stays symbolic again
        .rxSEassign(.var, symengine::Symbol(.var), envir)
      }
      .rxSEreassignSnap(envir, x[[2]], .expr)
      .name <- rxFromSE(.var)
      .rx <- paste0(
        .name,
        "=",
        rxFromSE(.expr)
      )
      if (regexpr("^(nlmixr|rx)_", .var) == -1) {
        .l <- envir$..lhs
        .inLhs <- any(startsWith(as.character(.l), paste0(.name, "=")))
        .later <- is.character(envir$..doConst) &&
          (.name %in% names(envir$..lhs0) || .inLhs)
        if (.isNum && .later) {
          # a constant after the variable's first assignment (`z <- 5;
          # if (t > 1) z <- 2; z <- 3`): for a caller that re-emits the model
          # (the adjoint expansion) it follows the statements before it
          assign("..lhs", c(.l, .rx), envir = envir)
        } else if (.isNum) {
          if (isFALSE(envir$..doConst) && .inLhs) {
            # after a non-constant assignment: ..lhs0 (emitted first) alone
            # would leave the non-constant as the final value (#2150)
            assign("..lhs", c(.l, .rx), envir = envir)
          }
          names(.rx) <- .name
          assign("..lhs0", c(envir$..lhs0, .rx), envir = envir)
        } else {
          if (any(names(envir$..lhs0) == .name)) {
            .tmp <- envir$..lhs0
            # a constant left symbolic was not substituted; keep the line for
            # callers that re-emit the model (the adjoint expansion)
            if (!.rxSEdoConst(envir, .var)) {
              assign("..lhs0Prior", c(envir$..lhs0Prior, .tmp[names(.tmp) == .name]), envir = envir)
            }
            .tmp <- .tmp[names(.tmp) != .name]
            assign("..lhs0", .tmp, envir = envir)
          }
          assign("..lhs", c(envir$..lhs, .rx), envir = envir)
        }
      }
    } else {
      # Suppressed (`~`) intermediate: never an output column, it exists only to
      # be substituted into downstream expressions.  Always bind it so references
      # resolve -- even a literal constant (e.g. `rx_expr_3 ~ 0`) with
      # doConst=FALSE, which otherwise leaks as an undefined phantom parameter.
      .expr <- eval(parse(text = .expr))
      .rxSEassign(.var, .expr, envir)
      .rxSElaggedTildeSnap(.var, .expr, envir)
      .rxSEreassignSnap(envir, x[[2]], .expr)
    }
  }
  # every line's result is pasted by .rxToSECurlyBrace() but never used; an
  # assign() result here would be the list/vector accumulated so far, making the
  # pasted text grow with the square of the number of lines
  invisible(NULL)
}

# The text of an initial condition: an expression that folds to a number stays an
# expression, since inis() applies only those again at a steady-state dose
.rxSEiniText <- function(var, txt, envir) {
  if (any(var == envir$..iniExpr) && .rxIsNumText(txt)) paste0(txt, "+0") else txt
}

.rxToSESquareBracket <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  .type <- toupper(as.character(x[[2]]))
  if (any(.type == c("THETA", "ETA"))) {
    if (is.numeric(x[[3]])) {
      .num <- x[[3]]
      if (round(.num) == .num) {
        if (.num > 0) {
          if (isEnv) {
            if (.type == "THETA") {
              if (exists("..maxTheta", envir = envir, inherits = FALSE)) {
                .m <- get("..maxTheta", envir = envir)
              } else {
                .m <- 0
              }
              .m <- max(.m, .num)
              .funs <- envir$..curCall
              .funs <- .funs[.funs != ""]
              if (length(.funs) > 0) {
                .funs <- paste(.funs, collapse = ".")
                envir$..extraTheta[[.funs]] <-
                  unique(c(
                    envir$..extraTheta[[.funs]],
                    .num
                  ))
              }
              assign("..maxTheta", .m, envir = envir)
            } else {
              if (exists("..maxEta", envir = envir, inherits = FALSE)) {
                .m <- get("..maxEta", envir = envir)
              } else {
                .m <- 0
              }
              .m <- max(.m, .num)
              .funs <- envir$..curCall
              .funs <- .funs[.funs != ""]
              if (length(.funs) > 0) {
                .funs <- paste(.funs, collapse = ".")
                envir$..extraEta[[.funs]] <-
                  unique(c(
                    envir$..extraEta[[.funs]],
                    .num
                  ))
              }
              assign("..maxEta", .m, envir = envir)
            }
          }
          return(paste0(.type, "_", .num, "_"))
        } else {
          stop("only 'THETA[#]' or 'ETA[#]' are supported", call. = FALSE)
        }
      } else {
        stop("only 'THETA[#]' or 'ETA[#]' are supported", call. = FALSE)
      }
    } else {
      stop("only 'THETA[#]' or 'ETA[#]' are supported", call. = FALSE)
    }
  } else {
    stop("only 'THETA[#]' or 'ETA[#]' are supported", call. = FALSE)
  }
}

.rxToSETad0 <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  .len <- length(x)
  if (.len == 1L) {} else if (.len == 2L) {
    if (length(x[[2]]) != 1) {
      stop(as.character(x[[1]]), "() must be used with a state", call. = FALSE)
    }
    return(paste0("tad0(", .rxSEres(as.character(x[[2]])), ")"))
  } else {
    stop(as.character(x[[1]]), "() can have 0-1 arguments", call. = FALSE)
  }
  return("tad0()")
}

.rxToSETad <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  .len <- length(x)
  if (.len == 1L) {} else if (.len == 2L) {
    if (length(x[[2]]) != 1) {
      stop(as.character(x[[1]]), "() must be used with a state", call. = FALSE)
    }
    return(paste0("(t-tlast(", .rxSEres(as.character(x[[2]])), "))"))
  } else {
    stop(as.character(x[[1]]), "() can have 0-1 arguments", call. = FALSE)
  }
  return(paste0("(t-tlast())"))
}

.rxToSELagOrLead <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  .len <- length(x)
  .fun <- as.character(x[[1]])
  # lag()/lead() reference the previous/next record value of a *variable*, so the
  # variable must stay a symbol.  In a symengine environment the assignment eval
  # (`with(envir, ...)`) would otherwise inline an lhs variable's definition and
  # break the call, so wrap the variable in symengine::Symbol("var") to keep it a raw
  # symbol; it round-trips back to the bare name in rxFromSE().
  .vref <- function(v) {
    # .rxSEres(): a variable named like a symengine constant is bound under its
    # rx_SymPy_Res_* name, and S() would read the plain name as the constant;
    # without an environment it must match the bare name's rx_SymPy_Res_*
    if (isEnv) paste0("symengine::Symbol(\"", .rxSEres(v), "\")") else .rxSEres(v)
  }
  if (.len == 1L) {
    stop(.fun, "() takes 1-2 arguments")
  } else if (.len == 2L) {
    if (length(x[[2]]) != 1) {
      stop(.fun, "() must be used with a variable", call. = FALSE)
    }
    return(paste0(.fun, "(", .vref(as.character(x[[2]])), ")"))
  } else if (.len == 3L) {
    if (length(x[[2]]) != 1) {
      stop(.fun, "() must be used with a variable", call. = FALSE)
    }
    if (length(x[[3]]) != 1) {
      stop(.fun, "(", as.character(x[[2]]), ", #) must have an integer for the number of lagged doses", call. = FALSE)
    }
    if (regexpr(rex::rex(maybe(one_of("-", "+")), regDecimalint), as.character(x[[3]]), perl = TRUE) == -1) {
      stop(.fun, "(", as.character(x[[2]]), ", #) must have an integer for the number of lagged doses", call. = FALSE)
    }
    return(paste0(.fun, "(", .vref(as.character(x[[2]])), ", ", as.character(x[[3]]), ")"))
  } else {
    stop(as.character(x[[1]]), "() can have 0-1 arguments", call. = FALSE)
  }
  return(paste0("(t-tfirst())"))
}

#' Translate diff()/diff0() to symengine
#'
#' `diff(x)` reads the current value of `x`, so when `x` is a lagged variable
#' that is reassigned later (#1435), the difference is emitted as its own lhs
#' at this point and read through that symbol.
#'
#' @inheritParams .rxToSELagOrLead
#' @return symengine text
#' @author Matthew Fidler
#' @noRd
.rxToSEDiff <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  if (length(x) == 3L && length(x[[2]]) == 1L && identical(as.character(x[[3]]), "1")) {
    x <- x[1:2]
  }
  if (length(x) == 3L) {
    # diff(x, n) is x - lag(x, n); symengine has no two-argument diff()
    .lag <- as.name(sub("diff", "lag", as.character(x[[1]])))
    return(.rxToSE(
      call("(", call("-", x[[2]], call(as.character(.lag), x[[2]], x[[3]]))),
      envir = envir,
      progress = progress
    ))
  }
  if (isEnv && is.environment(envir) && length(x) == 2L && is.name(x[[2]])) {
    .v <- as.character(x[[2]])
    .n <- envir$..laggedAssignN[.v]
    .i <- envir$..laggedAssignSeen[.v]
    if (length(.n) == 1L && !is.na(.n) && length(.i) == 1L && !is.na(.i) && .i < .n) {
      .fun <- as.character(x[[1]])
      .snap <- paste0("rx_", .fun, "v", .i, "_", .v)
      if (!any(.snap == envir$..laggedDiffSnap)) {
        envir$..laggedDiffSnap <- c(envir$..laggedDiffSnap, .snap)
        envir$..lhs <- c(envir$..lhs, paste0(.snap, "=", .fun, "(", .v, ")"))
        assign(.snap, symengine::Symbol(.snap), envir = envir)
      }
      return(.snap)
    }
  }
  .rxToSELagOrLead(x, envir = envir, progress = progress, isEnv = isEnv)
}

.rxToSETlastOrTafd <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  .len <- length(x)
  if (.len == 1L) {} else if (.len == 2L) {
    if (length(x[[2]]) != 1) {
      stop(as.character(x[[1]]), "() must be used with a state", call. = FALSE)
    }
    return(paste0("(t-tfirst(", .rxSEres(as.character(x[[2]])), "))"))
  } else {
    stop(as.character(x[[1]]), "() can have 0-1 arguments", call. = FALSE)
  }
  return(paste0("(t-tfirst())"))
}

.rxToSETlastOrTafd0 <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  .len <- length(x)
  if (.len == 1L) {} else if (.len == 2L) {
    if (length(x[[2]]) != 1) {
      stop(as.character(x[[1]]), "() must be used with a state", call. = FALSE)
    }
    return(paste0("tafd0(", .rxSEres(as.character(x[[2]])), ")"))
  } else {
    stop(as.character(x[[1]]), "() can have 0-1 arguments", call. = FALSE)
  }
  return("tafd0()")
}

.rxToSETlastOrTfirst <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  .len <- length(x)
  if (.len == 1L) {
    if (identical(x[[1]], quote(`podo`))) {
      return(paste0("podo(", .rxSEres(.rxSEstate$lastAssignedDdt), ")"))
    }
    # (podo0() is the current dose whatever the compartment; podo() alone is
    # the parser's podo of the last d/dt())
  } else if (.len == 2L) {
    if (length(x[[2]]) != 1) {
      stop(as.character(x[[1]]), "() must be used with a state", call. = FALSE)
    }
    return(paste0(as.character(x[[1]]), "(", .rxSEres(as.character(x[[2]])), ")"))
  } else {
    stop(as.character(x[[1]]), "() can have 0-1 arguments", call. = FALSE)
  }
  return(paste0(as.character(x[[1]]), "()"))
}

.rxToSEDelay <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  # delay(state, T) is the value of `state` at the past time t - T.  It is kept
  # as a function call so it round-trips back to delay() in any generated code,
  # and its derivative with respect to any variable is zero (a delayed/past
  # state does not depend on the current state); see the lag/lead handling in
  # rxFromSE().
  if (length(x) != 3L) {
    stop("'delay' takes 2 arguments 'delay(state, T)'", call. = FALSE)
  }
  if (length(x[[2]]) != 1) {
    stop("the first argument to 'delay' must be an ODE state 'delay(state, T)'", call. = FALSE)
  }
  .t <- .rxToSE(x[[3]], envir = envir)
  ## also handles rxDelayD() (the delayed time-derivative); keep the function
  ## name so it round-trips and differentiates to 0 like delay().
  paste0(as.character(x[[1]]), "(", .rxSEres(as.character(x[[2]])), ", ", .t, ")")
}

.rxToSEPsigamma <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  if (length(x) == 3) {
    if (isEnv) {
      .lastCall <- envir$..curCall
      envir$..curCall <- c(envir$..curCall, "psigamma")
    }
    .a <- .rxToSE(x[[2]], envir = envir)
    .b <- .rxToSE(x[[3]], envir = envir)
    if (isEnv) {
      envir$..curCall <- .lastCall
    }
    return(paste0("polygamma(", .b, ",", .a, ")"))
  } else {
    stop("'psigamma' takes 2 arguments", call. = FALSE)
  }
}

.rxToSELog1pmx <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  if (length(x) == 2) {
    if (isEnv) {
      .lastCall <- envir$..curCall
      envir$..curCall <- c(envir$..curCall, "log")
    }
    .a <- .rxToSE(x[[2]], envir = envir)
    if (isEnv) {
      envir$..curCall <- .lastCall
    }
    return(paste0("(log(1+", .a, ")-(", .a, "))"))
  } else {
    stop("'log1pmx' only takes 1 argument", call. = FALSE)
  }
}

.rxToSEChoose <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  if (length(x) == 3) {
    if (isEnv) {
      .lastCall <- envir$..curCall
      envir$..curCall <- c(envir$..curCall, "gamma")
    }
    .n <- .rxToSE(x[[2]], envir = envir)
    .k <- .rxToSE(x[[3]], envir = envir)
    if (isEnv) {
      envir$..curCall <- .lastCall
    }
    return(paste0(
      "gamma(",
      .n,
      "+1)/(gamma(",
      .k,
      "+1)*gamma(",
      .n,
      "-(",
      .k,
      ")+1))"
    ))
  } else {
    stop("'choose' takes 2 arguments", call. = FALSE)
  }
}

.rxToSELchoose <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  if (length(x) == 3) {
    if (isEnv) {
      .lastCall <- envir$..curCall
      envir$..curCall <- c(envir$..curCall, "lgamma")
    }
    .n <- .rxToSE(x[[2]], envir = envir)
    .k <- .rxToSE(x[[3]], envir = envir)
    if (isEnv) {
      envir$..curCall <- .lastCall
    }
    return(paste0("(lgamma(", .n, "+1)-lgamma(", .k, "+1)-lgamma(", .n, "-(", .k, ")+1))"))
  } else {
    stop("'lchoose' takes 2 arguments", call. = FALSE)
  }
}

.rxToSEPnorm <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  if (length(x) == 4) {
    ## pnorm(q, mean, sd)
    if (isEnv) {
      .lastCall <- envir$..curCall
      envir$..currCall <- c(envir$..curCall, "erf")
    }
    .q <- .rxToSE(x[[2]], envir = envir)
    .mean <- .rxToSE(x[[3]], envir = envir)
    .sd <- .rxToSE(x[[4]], envir = envir)
    return(paste0("0.5*(1+erf((((", .q, ")-(", .mean, "))/(", .sd, "))/sqrt(2)))"))
  } else if (length(x) == 3) {
    ## pnorm(q, mean)
    if (isEnv) {
      .lastCall <- envir$..curCall
      envir$..currCall <- c(envir$..curCall, "erf")
    }
    .q <- .rxToSE(x[[2]], envir = envir)
    .mean <- .rxToSE(x[[3]], envir = envir)
    return(paste0("0.5*(1+erf((((", .q, ")-(", .mean, ")))/sqrt(2)))"))
  } else if (length(x) == 2) {
    ## pnorm(q)
    if (isEnv) {
      .lastCall <- envir$..curCall
      envir$..currCall <- c(envir$..curCall, "erf")
    }
    .q <- .rxToSE(x[[2]], envir = envir)
    return(paste0("0.5*(1+erf((", .q, ")/sqrt(2)))"))
  } else {
    stop("'pnorm' can only take 1-3 arguments", call. = FALSE)
  }
}

.rxToSEQnorm <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  if (length(x) < 2 || length(x) > 4) {
    stop("'qnorm' can only take 1-3 arguments", call. = FALSE)
  }
  if (isEnv) {
    .lastCall <- envir$..curCall
    envir$..curCall <- c(envir$..curCall, "erfinv")
  }
  .ret <- paste0("sqrt(2)*erfinv(2*(", .rxToSE(x[[2]], envir = envir), ")-1)")
  if (length(x) == 4) {
    .ret <- paste0("(", .rxToSE(x[[4]], envir = envir), ")*", .ret)
  }
  if (length(x) >= 3) {
    .ret <- paste0("((", .rxToSE(x[[3]], envir = envir), ")+", .ret, ")")
  }
  if (isEnv) {
    envir$..curCall <- .lastCall
  }
  .ret
}

## dnorm() stays a symengine function of one argument (derivative in .rxD);
## dnorm(x, mean, sd) = dnorm((x-mean)/sd)/sd
.rxToSEDnorm <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  if (length(x) < 2 || length(x) > 4) {
    stop("'dnorm' can only take 1-3 arguments", call. = FALSE)
  }
  if (isEnv) {
    .lastCall <- envir$..curCall
    envir$..curCall <- c(envir$..curCall, "dnorm")
  }
  .z <- .rxToSE(x[[2]], envir = envir)
  if (length(x) >= 3) {
    .z <- paste0("(", .z, ")-(", .rxToSE(x[[3]], envir = envir), ")")
  }
  if (length(x) == 4) {
    .sd <- .rxToSE(x[[4]], envir = envir)
    .ret <- paste0("(dnorm((", .z, ")/(", .sd, "))/(", .sd, "))")
  } else {
    .ret <- paste0("dnorm(", .z, ")")
  }
  if (isEnv) {
    envir$..curCall <- .lastCall
  }
  .ret
}

.rxToSEd4GELU <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  if (length(x) == 2) {
    if (isEnv) {
      .lastCall <- envir$..curCall
      envir$..curCall <- c(envir$..curCall, "d4GELU")
    }
    .x <- .rxToSE(x[[2]], envir = envir)
    if (isEnv) {
      envir$..curCall <- .lastCall
    }
    return(
      paste0("exp(-(", .x, ")^2/2)*(7*(", .x, ")^2 - 4 - (", .x, ")^4)/sqrt(2*pi)")
    )
  } else {
    stop("'d4GELU' can only take 1 argument", call. = FALSE)
  }
}

.rxToSEd4softplus <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  if (length(x) == 2) {
    if (isEnv) {
      .lastCall <- envir$..curCall
      envir$..curCall <- c(envir$..curCall, "d4softplus")
    }
    .x <- .rxToSE(x[[2]], envir = envir)
    if (isEnv) {
      envir$..curCall <- .lastCall
    }
    .ex1 <- paste0("(1.0 + exp(-(", .x, ")))")
    return(
      paste0(
        "6.0*exp(-3.0*(",
        .x,
        "))/((",
        .ex1,
        ")^4) - 6.0*exp(-2.0*(",
        .x,
        "))/((",
        .ex1,
        ")^3) + exp(-(",
        .x,
        "))/((",
        .ex1,
        ")^2)"
      )
    )
  } else {
    stop("'d4softplus' can only take 1 argument", call. = FALSE)
  }
}

.rxToSEdSELU <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  if (length(x) == 2) {
    if (isEnv) {
      .lastCall <- envir$..curCall
      envir$..curCall <- c(envir$..curCall, "dSELU")
    }
    .x <- .rxToSE(x[[2]], envir = envir)
    if (isEnv) {
      envir$..curCall <- .lastCall
    }
    return(
      paste0(
        "(rxGt(",
        .x,
        ", 0)*1.0507009873554804934193349852946 + 1.0507009873554804934193349852946*1.6732632423543772848170429916717*exp(", # nolint: line_length_linter.
        .x,
        ")*rxLeq(",
        .x,
        ", 0))"
      )
    )
  } else {
    stop("'dSELU' can only take 1 argument", call. = FALSE)
  }
}

.rxToSEdSwish <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  if (length(x) == 2) {
    if (isEnv) {
      .lastCall <- envir$..curCall
      envir$..curCall <- c(envir$..curCall, "dSwish")
    }
    .x <- .rxToSE(x[[2]], envir = envir)
    if (isEnv) {
      envir$..curCall <- .lastCall
    }
    # x*exp(-x)/(1.0 + exp(-x))^2 + (1.0 + exp(-x))^(-1);
    return(
      paste0("((", .x, ")*exp(-(", .x, "))/(1.0 + exp(-(", .x, ")))^2 + 1.0/(1.0 + exp(-(", .x, "))))")
    )
  } else {
    stop("'dSwish' can only take 1 argument", call. = FALSE)
  }
}


# The reserved name of the k-th of n component selectors of an expanded mix().
# A bare `mixest == k` loses the component count once the mix() call is gone;
# this name keeps it, so the parser still reports the model as a mixture and
# rxode2 will take a per-individual mixest from the data or iCov.  It goes into
# symengine as an ordinary symbol -- it is constant in every eta, so it rides
# through differentiation and comes back out unchanged.
.rxMixSelName <- function(k, n) {
  paste0("rx_mixsel_", as.integer(k), "_", as.integer(n), "_")
}

# Convert the mix() expression to a if clause with mixest for symengine
.rxToSEMix <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  .expr <- vapply(
    seq_along(x),
    function(i) {
      if (i %% 2 == 0) {
        # Noting that argument 1 is the function name,
        # The even arguments are the mixture values
        .nm <- .rxMixSelName(i / 2, length(x) %/% 2)
        # the selector is generated here rather than read out of the model text,
        # so it has to be introduced to the symengine environment by hand
        if (isEnv && is.environment(envir) && !exists(.nm, envir = envir, inherits = FALSE)) {
          assign(.nm, symengine::Symbol(.nm), envir = envir)
        }
        paste0(.nm, "*(", .rxToSE(x[[i]], envir = envir, progress = progress), ")")
      } else {
        ""
      }
    },
    character(1L),
    USE.NAMES = FALSE
  )
  paste0("(", paste(.expr[nzchar(.expr)], collapse = "+"), ")")
}

.rxToSETransit <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  if (length(x) == 4) {
    ## transit(n, mtt, bio)
    if (isEnv) {
      .lastCall <- envir$..curCall
      envir$..curCall <- c(envir$..curCall, "lgamma")
    }
    .n <- .rxToSE(x[[2]], envir = envir)
    if (isEnv) {
      envir$..curCall <- .lastCall
      .lastCall <- envir$..curCall
      envir$..curCall <- c(envir$..curCall, "log")
    }
    .mtt <- .rxToSE(x[[3]], envir = envir)
    .bio <- .rxToSE(x[[4]], envir = envir)
    if (isEnv) {
      envir$..curCall <- .lastCall
    }
    return(paste0(
      "exp(log((",
      .bio,
      ")*(podo0(",
      .rxSEres(.rxSEstate$lastAssignedDdt),
      ")))+log(",
      .n,
      " + 1)-log(",
      .mtt,
      ")+(",
      .n,
      ")*((log(",
      .n,
      "+1)-log(",
      .mtt,
      "))+log(t-tlast0(",
      .rxSEres(.rxSEstate$lastAssignedDdt),
      ")))-((",
      .n,
      "+1)/(",
      .mtt,
      "))*(t-tlast0(",
      .rxSEres(.rxSEstate$lastAssignedDdt),
      "))-lgamma(1+",
      .n,
      "))"
    ))
  } else if (length(x) == 3) {
    if (isEnv) {
      .lastCall <- envir$..curCall
      envir$..curCall <- c(envir$..curCall, "lgamma")
    }
    .n <- .rxToSE(x[[2]], envir = envir)
    .mtt <- .rxToSE(x[[3]], envir = envir)
    if (isEnv) {
      envir$..curCall <- .lastCall
    }
    paste0(
      "exp(log(podo0(",
      .rxSEres(.rxSEstate$lastAssignedDdt),
      "))+(log(",
      .n,
      "+1)-log(",
      .mtt,
      "))+(",
      .n,
      ")*((log(",
      .n,
      "+1)-log(",
      .mtt,
      "))+ log(t-tlast0(",
      .rxSEres(.rxSEstate$lastAssignedDdt),
      ")))-((",
      .n,
      " + 1)/(",
      .mtt,
      "))*(t-tlast0(",
      .rxSEres(.rxSEstate$lastAssignedDdt),
      "))-lgamma(1+",
      .n,
      "))"
    )
  } else {
    stop("'transit' can only take 2-3 arguments", call. = FALSE)
  }
}

.rxToSEMax <- function(x, min = FALSE) {
  # Based on https://stackoverflow.com/questions/30738923/max-implemented-with-basic-operators
  if (length(x) == 0) {
    return("")
  }
  if (length(x) == 1) {
    return(paste0("(", x[1], ")"))
  }
  .x2 <- x[1:2]
  .xrest <- x[-(1:2)]
  .a <- paste0(.x2[1])
  .b <- paste0(.x2[2])
  .cmp <- ifelse(min, "rxLt", "rxGt")
  .av <- suppressWarnings(as.numeric(.x2[1]))
  .bv <- suppressWarnings(as.numeric(.x2[2]))
  if (identical(.av, 0)) {
    return(paste0("((", .b, ")*", .cmp, "(", .b, ",0))"))
  }
  if (identical(.bv, 0)) {
    return(paste0("((", .a, ")*", .cmp, "(", .a, ",0))"))
  }
  ## a difference compared with 0: max()/min() are continuous, not an estimated
  ## threshold (.rxSEstepZero())
  .ret <- paste0("(((", .a, ")-(", .b, "))*", .cmp, "((", .a, ")-(", .b, "),0)+(", .b, "))")
  if (length(.xrest) == 0) {
    return(.ret)
  }
  return(.rxToSEMax(c(.ret, .xrest), min = min))
}

.rxToSElinCmt <- new.env(parent = emptyenv())
.rxToSElinCmt$linCmt <- NULL

# The sensitivity-state name of a raw linCmtB() read -- which1 past the
# amounts, which2 = -2, in the carried layout (amounts, then each non-depot
# amount's row over p1..p[2*ncmt] and ka, then the depot ka entry) -- or NULL
# for anything else.  `x` is the call (rxode2 or symengine argument form).
.rxLinCmtBrawName <- function(x) {
  .nc <- .rxLinCmtBargNum(x, 5)
  .oral0 <- .rxLinCmtBargNum(x, 6)
  .w1 <- .rxLinCmtBargNum(x, 7)
  .w2 <- .rxLinCmtBargNum(x, 8)
  if (anyNA(c(.nc, .oral0, .w1, .w2)) || .w2 != -2 || .w1 < .nc + .oral0) {
    return(NULL)
  }
  .n <- 2 * .nc + .oral0
  .j <- .w1 - .nc - .oral0
  if (.j < .nc * .n) {
    .row <- .rxLinCmtBrowName(.oral0 + .j %/% .n, .oral0)
    return(paste0("rx__sens_", .row, "_BY_", .rxLinCmtBslots(.nc, .oral0)[.j %% .n + 1]))
  }
  if (.oral0 == 1 && .j == .nc * .n) {
    return("rx__sens_depot_BY_ka")
  }
  NULL
}

# argument `i` of a linCmtB() call as a number (NA when it is not one); -2
# parses as `-`(2)
.rxLinCmtBargNum <- function(x, i) {
  .v <- x[[i]]
  if (is.call(.v)) {
    .v <- tryCatch(eval(.v, baseenv()), error = function(e) NA)
  }
  if (length(.v) != 1L) {
    return(NA_real_)
  }
  suppressWarnings(as.numeric(.v))
}

# the sensitivity slots of a linCmt() system: p1..p[2*ncmt], then ka when oral
.rxLinCmtBslots <- function(nc, oral0) {
  c(c("p1", "v1", "p2", "p3", "p4", "p5")[seq_len(2 * nc)], if (oral0 == 1) "ka")
}

# The state name a raw linCmtB() sensitivity read stands for, or NULL when
# `x` is not one (see .rxLinCmtBrawName())
.rxLinCmtBrawRead <- function(x) {
  if (!identical(x[[1]], quote(`linCmtB`)) || !(length(x) %in% 16:17)) {
    return(NULL)
  }
  .rxLinCmtBrawName(x)
}

# Rewrite the solved linCmt() states in `txt` (`depot`, `central`,
# `peripheral1`, `peripheral2`, `rx__sens_<state>_BY_<slot>`) as raw reads of
# the linCmtB() call with arguments `args` (the call's 15 arguments, rxode2
# syntax): amounts are which1 = index, sensitivity columns which1 = their
# position in the carried layout (amounts, each non-depot amount's row over
# p1..p[2*ncmt] and ka, then the depot ka entry), which2 = -2.
.rxLinCmtBstatesToReads <- function(txt, args, fun = "linCmtB") {
  if (!identical(fun, "linCmtB")) {
    return(txt)
  }
  args <- unlist(args)
  .nc <- as.numeric(args[4])
  .oral0 <- as.numeric(args[5])
  if (is.na(.nc) || is.na(.oral0)) {
    return(txt)
  }
  .amt <- c(if (.oral0 == 1) "depot", "central", "peripheral1", "peripheral2")[seq_len(.nc + .oral0)]
  .slots <- .rxLinCmtBslots(.nc, .oral0)
  .names <- .amt
  for (.r in .amt[.amt != "depot"]) {
    .names <- c(.names, paste0("rx__sens_", .r, "_BY_", .slots))
  }
  if (.oral0 == 1) {
    .names <- c(.names, "rx__sens_depot_BY_ka")
  }
  .read <- function(.k) {
    .a <- args
    .a[6] <- paste(.k)
    .a[7] <- "-2"
    paste0("linCmtB(", paste(.a, collapse = ","), ")")
  }
  for (.i in order(-nchar(.names))) {
    txt <- gsub(paste0("(?<![A-Za-z0-9_.])", .names[.i], "(?![A-Za-z0-9_.])"), .read(.i - 1), txt, perl = TRUE)
  }
  txt
}

#' Drop the lhs assignments a later assignment overwrites before any read
#'
#' A backward liveness pass over the `name=expr` lines of `rxS()`'s `..lhs`:
#' a line is dead when a later line assigns the same name and no line between
#' them (nor the later line itself) reads it.  Every identifier of a right
#' hand side counts as a read, so a line that may be read is kept; a
#' `linCmt()` line reads the model's PK parameters implicitly, so it counts as
#' reading every variable.
#'
#' @param lhs character vector of `name=expr` lines
#' @return `lhs` without its dead lines
#' @author Matthew Fidler
#' @noRd
.rxDropDeadLhs <- function(lhs) {
  if (length(lhs) < 2L) {
    return(lhs)
  }
  .txt <- as.character(lhs)
  .nm <- sub("=.*$", "", .txt)
  if (!anyDuplicated(.nm)) {
    return(lhs)
  }
  .rhs <- substring(.txt, nchar(.nm) + 2L)
  .reads <- regmatches(.rhs, gregexpr("[A-Za-z_.][A-Za-z0-9_.]*", .rhs))
  .keep <- rep(TRUE, length(.txt))
  .over <- character(0)
  for (.i in rev(seq_along(.txt))) {
    if (.nm[.i] %in% .over) {
      .keep[.i] <- FALSE
      next
    }
    .over <- if (any(.reads[[.i]] == "linCmt")) {
      character(0)
    } else {
      setdiff(c(.over, .nm[.i]), .reads[[.i]])
    }
  }
  lhs[.keep]
}

# Keep / restore the linCmt() context with the symengine environment it
# belongs to (`..linCmtCtx`; hidden from ls()).
.rxSEkeepLinCmt <- function(envir) {
  if (!is.null(.rxToSElinCmt$linCmt) && exists("t", envir = .rxToSElinCmt, inherits = FALSE)) {
    assign("..linCmtCtx", as.list(.rxToSElinCmt), envir = envir)
  }
  invisible()
}

.rxSErestoreLinCmt <- function(envir) {
  if (exists("..linCmtCtx", envir = envir, inherits = FALSE)) {
    .ctx <- get("..linCmtCtx", envir = envir, inherits = FALSE)
    for (.n in names(.ctx)) {
      assign(.n, .ctx[[.n]], envir = .rxToSElinCmt)
    }
  }
  invisible()
}


#' This saves the linCmt information to the .rxToSElinCmt environment
#'
#' This is useful when trying to convert the depot and other states
#' defined by the linear compartment to `linCmtA` or `linCmtB` to the
#' function.
#'
#' @param expr language based expression to save information for.
#'
#' @return nothing, called for side effects
#'
#' @noRd
#'
#' @author Matthew L. Fidler
.rxSEsaveLinCmt <- function(expr) {
  if (is.null(.rxToSElinCmt$linCmt)) {
    stop(".rxToSElinCmt$linCmt is NULL")
  }
  if (!exists("t", envir = .rxToSElinCmt)) {
    if (.rxToSElinCmt$linCmt == "linCmtA") {
      # [[1]] == linCmtA
      # [[2]] == rx__PTR__
      .rxToSElinCmt$t <- expr[[3]]
      .rxToSElinCmt$linCmtN <- expr[[4]]
      .rxToSElinCmt$ncmt <- expr[[5]]
      .rxToSElinCmt$oral0 <- expr[[6]]
      # [[7]] = which
      .rxToSElinCmt$trans <- expr[[8]]
      .rxToSElinCmt$p1 <- expr[[9]]
      .rxToSElinCmt$v1 <- expr[[10]]
      .rxToSElinCmt$p2 <- expr[[11]]
      .rxToSElinCmt$p3 <- expr[[12]]
      .rxToSElinCmt$p4 <- expr[[13]]
      .rxToSElinCmt$p5 <- expr[[14]]
      .rxToSElinCmt$ka <- expr[[15]]
      # linCmtA(rx__PTR__, t, linCmt, ncmt, oral0, which, trans,
      #         p1, v1, p2, p3, p4, p5, ka)
    } else {
      # linCmtB(rx__PTR__, t, linCmt, ncmt, oral0, which1, which2, trans,
      #         p1, v1, p2, p3, p4, p5, ka)
      # [[1]] == linCmtB
      # [[2]] == rx__PTR__
      .rxToSElinCmt$t <- expr[[3]]
      .rxToSElinCmt$linCmtN <- expr[[4]]
      .rxToSElinCmt$ncmt <- expr[[5]]
      .rxToSElinCmt$oral0 <- expr[[6]]
      # [[7]] = which1
      # [[8]] = which2
      .rxToSElinCmt$trans <- expr[[9]]
      .rxToSElinCmt$p1 <- expr[[10]]
      .rxToSElinCmt$v1 <- expr[[11]]
      .rxToSElinCmt$p2 <- expr[[12]]
      .rxToSElinCmt$p3 <- expr[[13]]
      .rxToSElinCmt$p4 <- expr[[14]]
      .rxToSElinCmt$p5 <- expr[[15]]
      .rxToSElinCmt$ka <- expr[[16]]
      .rxToSElinCmt$lag <- if (length(expr) >= 17L) expr[[17]]
    }
  } else {
    if (.rxToSElinCmt$linCmt != expr[[1]]) {
      stop("linCmtA and linCmtB cannot be used in the same model", call. = FALSE)
    }
    if (.rxToSElinCmt$linCmt == "linCmtA") {
      # [[1]] == linCmtA
      # [[2]] == rx__PTR__
      err <- NULL
      if (!identical(.rxToSElinCmt$t, expr[[3]])) {
        err <- c(err, "t")
      }
      if (!identical(.rxToSElinCmt$linCmtN, expr[[4]])) {
        err <- c(err, "linCmtN")
      }
      if (!identical(.rxToSElinCmt$ncmt, expr[[5]])) {
        err <- c(err, "ncmt")
      }
      if (!identical(.rxToSElinCmt$oral0, expr[[6]])) {
        err <- c(err, "oral0")
      }
      if (!identical(.rxToSElinCmt$trans, expr[[8]])) {
        err <- c(err, "trans")
      }
      if (!identical(.rxToSElinCmt$p1, expr[[9]])) {
        err <- c(err, "p1")
      }
      if (!identical(.rxToSElinCmt$v1, expr[[10]])) {
        err <- c(err, "v1")
      }
      if (!identical(.rxToSElinCmt$p2, expr[[11]])) {
        err <- c(err, "p2")
      }
      if (!identical(.rxToSElinCmt$p3, expr[[12]])) {
        err <- c(err, "p3")
      }
      if (!identical(.rxToSElinCmt$p4, expr[[13]])) {
        err <- c(err, "p4")
      }
      if (!identical(.rxToSElinCmt$p5, expr[[14]])) {
        err <- c(err, "p5")
      }
      if (!identical(.rxToSElinCmt$ka, expr[[15]])) {
        err <- c(err, "ka")
      }
      if (!is.null(err)) {
        stop(paste0("linCmtA needs exactly the same arguments: ", paste(err, collapse = ", ")), call. = FALSE)
      }
    } else {
      # linCmtB(rx__PTR__, t, linCmt, ncmt, oral0, which1, which2, trans,
      #         p1, v1, p2, p3, p4, p5, ka)
      # [[1]] == linCmtB
      # [[2]] == rx__PTR__
      err <- NULL
      if (!identical(.rxToSElinCmt$t, expr[[3]])) {
        err <- c(err, "t")
      }
      if (!identical(.rxToSElinCmt$linCmtN, expr[[4]])) {
        err <- c(err, "linCmtN")
      }
      if (!identical(.rxToSElinCmt$ncmt, expr[[5]])) {
        err <- c(err, "ncmt")
      }
      if (!identical(.rxToSElinCmt$oral0, expr[[6]])) {
        err <- c(err, "oral0")
      }
      if (!identical(.rxToSElinCmt$trans, expr[[9]])) {
        err <- c(err, "trans")
      }
      if (!identical(.rxToSElinCmt$p1, expr[[10]])) {
        err <- c(err, "p1")
      }
      if (!identical(.rxToSElinCmt$v1, expr[[11]])) {
        err <- c(err, "v1")
      }
      if (!identical(.rxToSElinCmt$p2, expr[[12]])) {
        err <- c(err, "p2")
      }
      if (!identical(.rxToSElinCmt$p3, expr[[13]])) {
        err <- c(err, "p3")
      }
      if (!identical(.rxToSElinCmt$p4, expr[[14]])) {
        err <- c(err, "p4")
      }
      if (!identical(.rxToSElinCmt$p5, expr[[15]])) {
        err <- c(err, "p5")
      }
      if (!identical(.rxToSElinCmt$ka, expr[[16]])) {
        err <- c(err, "ka")
      }
      if (!is.null(err)) {
        stop(paste0("linCmtB needs exactly the same arguments: ", paste(err, collapse = ", ")), call. = FALSE)
      }
    }
  }
}

#' This is used converting the rxode2 functions to a symengine call
#'
#' @param x language object that is a call
#' @param envir environment that has information
#' @param progress boolean telling if the progress bar should be shown
#' @param isEnv boolean to indicate if the environment is a rxode2 environment
#' @return string representing the translation
#' @noRd
#' @author Matthew L. Fidler
.rxToSECall <- function(x, envir = NULL, progress = FALSE, isEnv = TRUE) {
  if (identical(x[[1]], quote(`(`))) {
    return(paste0("(", .rxToSE(x[[2]], envir = envir), ")"))
  } else if (identical(x[[1]], quote(`{`))) {
    return(.rxToSECurlyBrace(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (
    identical(x[[1]], quote(`*`)) ||
      identical(x[[1]], quote(`^`)) ||
      identical(x[[1]], quote(`+`)) ||
      identical(x[[1]], quote(`-`)) ||
      identical(x[[1]], quote(`/`))
  ) {
    return(.rxToSEArithmeticOperators(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (
    identical(x[[1]], quote(`=`)) ||
      identical(x[[1]], quote(`<-`)) ||
      identical(x[[1]], quote(`~`))
  ) {
    if (
      length(x[[2]]) == 2 &&
        identical(x[[2]][[1]], quote(`levels`))
    ) {
      return("")
    }
    return(.rxToSEAssignOperators(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (identical(x[[1]], quote(`[`))) {
    return(.rxToSESquareBracket(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (identical(x[[1]], quote(`tad`))) {
    return(.rxToSETad(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (identical(x[[1]], quote(`tad0`))) {
    return(.rxToSETad0(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (
    identical(x[[1]], quote(`lag`)) ||
      identical(x[[1]], quote(`lead`)) ||
      identical(x[[1]], quote(`lag0`)) ||
      identical(x[[1]], quote(`lead0`))
  ) {
    return(.rxToSELagOrLead(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (identical(x[[1]], quote(`diff`)) || identical(x[[1]], quote(`diff0`))) {
    .rxToSEDiff(x, envir = envir, progress = progress, isEnv = isEnv)
  } else if (
    identical(x[[1]], quote(`delay`)) ||
      identical(x[[1]], quote(`rxDelayD`)) ||
      identical(x[[1]], quote(`rxDelayD2`)) ||
      identical(x[[1]], quote(`rxDelayD3`)) ||
      identical(x[[1]], quote(`rxCovSlope`))
  ) {
    return(.rxToSEDelay(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (identical(x[[1]], quote(`tafd`))) {
    return(.rxToSETlastOrTafd(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (identical(x[[1]], quote(`tafd0`))) {
    return(.rxToSETlastOrTafd0(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (
    identical(x[[1]], quote(`tlast`)) ||
      identical(x[[1]], quote(`tfirst`)) ||
      identical(x[[1]], quote(`tlast0`)) ||
      identical(x[[1]], quote(`tfirst0`)) ||
      identical(x[[1]], quote(`dose`)) ||
      identical(x[[1]], quote(`podo`)) ||
      identical(x[[1]], quote(`dose0`)) ||
      identical(x[[1]], quote(`podo0`))
  ) {
    return(.rxToSETlastOrTfirst(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (identical(x[[1]], quote(`psigamma`))) {
    return(.rxToSEPsigamma(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (identical(x[[1]], quote(`log1pmx`))) {
    return(.rxToSELog1pmx(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (identical(x[[1]], quote(`choose`))) {
    return(.rxToSEChoose(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (identical(x[[1]], quote(`lchoose`))) {
    return(.rxToSELchoose(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (
    (identical(x[[1]], quote(`pnorm`))) ||
      (identical(x[[1]], quote(`normcdf`))) ||
      (identical(x[[1]], quote(`phi`)))
  ) {
    return(.rxToSEPnorm(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (identical(x[[1]], quote(`qnorm`))) {
    .rxToSEQnorm(x, envir = envir, progress = progress, isEnv = isEnv)
  } else if (identical(x[[1]], quote(`dnorm`))) {
    .rxToSEDnorm(x, envir = envir, progress = progress, isEnv = isEnv)
  } else if (identical(x[[1]], quote(`transit`))) {
    return(.rxToSETransit(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (identical(x[[1]], quote(`mix`))) {
    return(.rxToSEMix(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (
    identical(x[[1]], quote(`abs`)) ||
      identical(x[[1]], quote(`fabs`)) ||
      identical(x[[1]], quote(`abs0`))
  ) {
    if (length(x) != 2) {
      stop("abs only takes 1 argument", call. = FALSE)
    }
    .r <- .rxToSE(x[[2]], envir = envir)
    ## Keep abs symbolic as abs0() so its EXACT derivative table entry
    ## (.rxD$abs0 -> dabs(), the sign function) drives the chain rule.
    ## abs is continuous: its a.e.-exact derivative is what every consumer wants
    ## (nlmixr2/nlmixr2est#952).
    return(paste0("abs0(", .r, ")"))
  } else if (identical(x[[1]], quote(`d4GELU`))) {
    return(.rxToSEd4GELU(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (identical(x[[1]], quote(`d4softplus`))) {
    return(.rxToSEd4softplus(x, envir = envir, progress = progress, isEnv = isEnv))
  } else if (identical(x[[1]], quote(`dSELU`))) {
    .rxToSEdSELU(x, envir = envir, progress = progress, isEnv = isEnv)
  } else if (identical(x[[1]], quote(`dSwish`))) {
    .rxToSEdSwish(x, envir = envir, progress = progress, isEnv = isEnv)
  } else {
    if (length(x[[1]]) == 1) {
      .x1 <- as.character(x[[1]])
      .xc <- .rxSEsingle[[.x1]]
      if (!is.null(.xc)) {
        if (length(x) == 2) {
          if (isEnv) {
            .lastCall <- envir$..curCall
            envir$..curCall <- c(envir$..curCall, .xc[3])
          }
          .ret <- paste0(
            .xc[1],
            .rxToSE(x[[2]], envir = envir),
            .xc[2]
          )
          if (isEnv) {
            envir$..curCall <- .lastCall
          }
          return(.ret)
        } else {
          stop(sprintf("'%s' only accepts 1 argument", .x1), call. = FALSE)
        }
      }
      .xc <- .rxSEdouble[[.x1]]
      if (!is.null(.xc)) {
        .x1 <- as.character(x[[1]])
        if (length(x) == 3) {
          .a <- .b <- NULL
          if (isEnv && !is.null(envir) && .x1 %in% c("==", "!=", ">=", "<=", "<", ">")) {
            .ab <- .rxToSEMtimeCmp(x, envir)
            .a <- .ab[[1]]
            .b <- .ab[[2]]
          }
          .ret <- paste0(
            .xc[1],
            if (is.null(.a)) .rxToSE(x[[2]], envir = envir) else .a,
            .xc[2],
            if (is.null(.b)) .rxToSE(x[[3]], envir = envir) else .b,
            .xc[3]
          )
          return(.ret)
        } else {
          stop(sprintf("'%s' only acceps 2 arguments", .x1), call. = FALSE)
        }
      }
    }
    if (isEnv) {
      .lastCall <- envir$..curCall
      envir$..curCall <- c(
        envir$..curCall,
        as.character(x[[1]])
      )
    }
    .fun0 <- as.character(x[[1]])
    if (.fun0 %in% c("dur", "rate", "lag", "alag", "f", "F")) {
      .ret0 <- c(list(as.character(x[[1]])), lapply(x[-1], as.character, envir = envir))
    } else {
      .ret0 <- c(list(as.character(x[[1]])), lapply(x[-1], .rxToSE, envir = envir))
    }
    if (isEnv) {
      envir$..curCall <- .lastCall
    }
    .SEeq <- c(.rxSEeq, rxode2::.rxSEeqUsr())
    .curName <- paste(.ret0[[1]])
    .nargs <- .SEeq[.curName]
    if (.curName == "linCmtA") {
      # Save the information about the model so that
      # depot and the rest can be converted to the right equivalent
      # linear compartment model
      if (.rxSEstate$promoteLinB) {
        # linCmtA(rx__PTR__, t, linCmt, ncmt, oral0, which, trans,
        #         p1, v1, p2, p3, p4, p5, ka)
        # linCmtB(rx__PTR__, t, linCmt, ncmt, oral0, which1, which2, trans,
        #         p1, v1, p2, p3, p4, p5, ka)
        .which <- eval(str2lang(.ret0[[7]]))
        if (.which == -1) {
          # Linear compartment solution
          .ret0 <- c(
            list("linCmtB"),
            .ret0[2:6],
            list("-1", "-1"),
            .ret0[-c(1, 2:7)]
          )
        } else {
          # Compartment value, convert to the corresponding compartment
          # value
          .ret0 <- c(
            list("linCmtB"),
            .ret0[2:6],
            list(paste0(.which), "-2"),
            .ret0[-c(1, 2:7)]
          )
        }
        .ret0 <- .rxSElinCmtAddLag(.ret0, envir)
        .rxToSElinCmt$linCmt <- "linCmtB"
        .nargs <- length(.ret0) - 1
      } else {
        .rxToSElinCmt$linCmt <- "linCmtA"
      }
      .rxSEsaveLinCmt(.ret0)
    } else if (.curName == "linCmtB") {
      # An expanded linCmtB() -- a derivative translated back for the next
      # order -- carries the same linear system: register it so the states
      # beside it map to linCmtB() reads.
      .ret0 <- .rxSElinCmtAddLag(.ret0, envir)
      .rxToSElinCmt$linCmt <- "linCmtB"
      .nargs <- length(.ret0) - 1 # 16 with the lag argument
      .rxSEsaveLinCmt(.ret0)
    }
    if (!is.na(.nargs)) {
      if (.nargs == length(.ret0) - 1) {
        .ret <- paste0(.ret0[[1]], "(")
        .ret0 <- .ret0[-1]
        .ret <- paste0(.ret, paste(unlist(.ret0), collapse = ","), ")")
        if (.ret == "exp(1)") {
          return("E")
        }
        return(.ret)
      } else if (.curName %in% .rxSEnoArgFunction && length(.ret0) == 2L && identical(paste(.ret0[[2]]), "0")) {
        ## a state sharing the name: tend(0) is its initial value
        return(paste0("rx_", .curName, "_ini_0__"))
      } else {
        stop(
          sprintf(
            gettext("'%s' takes %s arguments (has %s)"),
            paste(.ret0[[1]]),
            .nargs,
            length(.ret0) - 1
          ),
          call. = FALSE
        )
      }
    } else {
      .fun <- paste(.ret0[[1]])
      .ret0 <- .ret0[-1]
      if (.fun == "linCmt") {
        return(paste0("linCmt(", paste(unlist(.ret0), collapse = ", "), ")"))
      }
      if (.fun == "past") {
        ## past(state, tau) <- expr : non-constant delay() pre-history.  Keyed by
        ## state (one past() per state); tau is carried separately.  Returns a
        ## flat per-state symbol so it never reaches symengine differentiation.
        return(paste0("rx_past_", .ret0[[1]], "_"))
      }
      if (length(.ret0) == 1L) {
        if (any(.fun == c("alag", "lag"))) {
          return(paste0("rx_lag_", .ret0[[1]], "_"))
        } else if (any(.fun == c("F", "f"))) {
          return(paste0("rx_f_", .ret0[[1]], "_"))
        } else if (any(.fun == c("rate", "dur"))) {
          return(paste0("rx_", .fun, "_", .ret0[[1]], "_"))
        }
      }
      .ret <- paste0("(", paste(unlist(.ret0), collapse = ","), ")")
      if (.ret == "(0)") {
        return(paste0("rx_", .fun, "_ini_0__"))
      } else if (any(.fun == c("cmt", "dvid", "mtime", "matExp", "indLin"))) {
        return("")
      } else if (.fun == "max") {
        .ret <- .rxToSEMax(unlist(.ret0), min = FALSE)
      } else if (.fun == "min") {
        .ret <- .rxToSEMax(unlist(.ret0), min = TRUE)
      } else if (.fun %in% .rxCrossFuns) {
        .ret <- paste0(.fun, "(", paste(unlist(.ret0), collapse = ","), ")")
      } else if (.fun == "clamp") {
        ## clamp(x, lo, hi) is min(max(x, lo), hi)
        if (length(.ret0) != 3L) {
          stop(
            sprintf(
              gettext("'clamp' takes 3 arguments 'clamp(x, lo, hi)' (has %s)"),
              length(.ret0)
            ),
            call. = FALSE
          )
        }
        .ret0 <- unlist(.ret0)
        .ret <- .rxToSEMax(c(.rxToSEMax(.ret0[1:2], min = FALSE), .ret0[3]), min = TRUE)
      } else if (.fun == "sum") {
        .ret <- paste0("(", paste(paste0("(", unlist(.ret0), ")"), collapse = "+"), ")")
      } else if (.fun == "prod") {
        .ret <- paste0("(", paste(paste0("(", unlist(.ret0), ")"), collapse = "*"), ")")
      } else if (.fun == "probitInv") {
        ## erf <- function(x) 2 * pnorm(x * sqrt(2)) - 1 (probitInv=pnorm)
        if (length(.ret0) == 1) {
          .ret <- paste0("0.5*(1+erf((", unlist(.ret0)[1], ")/sqrt(2)))")
        } else if (length(.ret0) == 2) {
          .ret0 <- unlist(.ret0)
          .p <- paste0("0.5*(1+erf((", .ret0[1], ")/sqrt(2)))")
          ## return (high-low)*p+low;
          .ret <- paste0(
            "(1.0-(",
            .ret0[2],
            "))*(",
            .p,
            ")+(",
            .ret0[2],
            ")"
          )
        } else if (length(.ret0) == 3) {
          .ret0 <- unlist(.ret0)
          .p <- paste0("0.5*(1+erf((", .ret0[1], ")/sqrt(2)))")
          .ret <- paste0(
            "((",
            .ret0[3],
            ")-(",
            .ret0[2],
            "))*(",
            .p,
            ")+(",
            .ret0[2],
            ")"
          )
        } else {
          stop("'probitInv' requires 1-3 arguments", call. = FALSE)
        }
      } else if (.fun == "probit") {
        ## erfinv <- function (x) qnorm((1 + x)/2)/sqrt(2) (probit=qnorm )
        if (length(.ret0) == 1) {
          .ret <- paste0("sqrt(2)*erfinv(2*(", unlist(.ret0), ")-1)")
        } else if (length(.ret0) == 2) {
          .ret0 <- unlist(.ret0)
          .p <- paste0(
            "((",
            .ret0[1],
            ")-(",
            .ret0[2],
            "))/(1.0-",
            "(",
            .ret0[2],
            "))"
          )
          .ret <- paste0("sqrt(2)*erfinv(2*(", .p, ")-1)")
        } else if (length(.ret0) == 3) {
          .ret0 <- unlist(.ret0)
          ## (x-low)/(high-low)
          .p <- paste0(
            "((",
            .ret0[1],
            ")-(",
            .ret0[2],
            "))/((",
            .ret0[3],
            ")-(",
            .ret0[2],
            "))"
          )
          .ret <- paste0("sqrt(2)*erfinv(2*(", .p, ")-1)")
        } else {
          stop("'probit' requires 1-3 arguments", call. = FALSE)
        }
      } else if (.fun == "logit") {
        if (length(.ret0) == 1) {
          .ret <- paste0("-log(1/(", unlist(.ret0), ")-1)")
        } else if (length(.ret0) == 2) {
          .ret0 <- unlist(.ret0)
          .p <- paste0(
            "((",
            .ret0[1],
            ")-(",
            .ret0[2],
            "))/(1.0-",
            "(",
            .ret0[2],
            "))"
          )
          .ret <- paste0("-log(1/(", .p, ")-1)")
        } else if (length(.ret0) == 3) {
          .ret0 <- unlist(.ret0)
          ## (x-low)/(high-low)
          .p <- paste0(
            "((",
            .ret0[1],
            ")-(",
            .ret0[2],
            "))/((",
            .ret0[3],
            ")-(",
            .ret0[2],
            "))"
          )
          .ret <- paste0("-log(1/(", .p, ")-1)")
        } else {
          stop("'logit' requires 1-3 arguments", call. = FALSE)
        }
      } else if (any(.fun == c("expit", "invLogit", "logitInv"))) {
        if (length(.ret0) == 1) {
          .ret <- paste0("1/(1+exp(-(", unlist(.ret0)[1], ")))")
        } else if (length(.ret0) == 2) {
          .ret0 <- unlist(.ret0)
          .p <- paste0("1/(1+exp(-(", .ret0[1], ")))")
          ## return (high-low)*p+low;
          .ret <- paste0(
            "(1.0-(",
            .ret0[2],
            "))*(",
            .p,
            ")+(",
            .ret0[2],
            ")"
          )
        } else if (length(.ret0) == 3) {
          .ret0 <- unlist(.ret0)
          .p <- paste0("1/(1+exp(-(", .ret0[1], ")))")
          .ret <- paste0(
            "((",
            .ret0[3],
            ")-(",
            .ret0[2],
            "))*(",
            .p,
            ")+(",
            .ret0[2],
            ")"
          )
        } else {
          stop("'expit' requires 1-3 arguments", call. = FALSE)
        }
      } else {
        if (
          .fun %in%
            c(
              "param",
              "dvid",
              "cmt",
              "locf",
              "nocb",
              "midpoint",
              "spline",
              "pchip",
              "linear",
              "splitBolus",
              "splitInfusion",
              "splitInfusionBolus",
              "splitBolusInfusion",
              "matExp",
              "indLin"
            )
        ) {
          return(NULL)
        }
        if (.fun %in% c("printf", "Rprintf", "print")) {
          return(paste(deparse(x), collapse = ""))
        }
        .udf <- .udfModelGet(.fun, .rxToSE.envir$parent)
        if (is.null(.udf)) {
          stop(sprintf(gettext("function '%s' or its derivatives are not supported in rxode2"), .fun), call. = FALSE)
        } else {
          .f <- formals(.udf)
          if (any(names(.f) == "...")) {
            stop(
              sprintf(
                gettext(
                  "R user function '%s' has variable number of arguments with'...' and is not supported in rxode2"
                ),
                .fun
              ),
              call. = FALSE
            )
          } else if (length(.ret0) == length(.f)) {
            if (is.environment(envir)) {
              assign(.fun, .rxFunction(.fun), envir = envir)
            }
            .ret0 <- unlist(.ret0)
            .ret <- paste0(.fun, "(", paste(.ret0, collapse = ", "), ")")
          } else {
            stop(
              sprintf(
                gettext("user function '%s' requires %d arguments (supplied %d)"),
                .fun,
                length(.f),
                length(.ret0)
              ),
              call. = FALSE
            )
          }
        }
      }
    }
  }
}

#' @rdname rxToSE
#' @export
.rxToSE <- function(x, envir = NULL, progress = FALSE) {
  rxReq("symengine")
  .isEnv <- inherits(envir, "rxS") || inherits(envir, "environment")
  if (is.name(x) || is.atomic(x)) {
    return(.rxToSENameOrAtomic(x, envir = envir, progress = progress, isEnv = .isEnv))
  } else if (is.call(x)) {
    return(.rxToSECall(x, envir = envir, progress = progress, isEnv = .isEnv))
  } else {
    stop("unsupported expression", call. = FALSE)
  }
}

## symengine text without the derivatives of comparisons, which are 0 (.rxSEzeroD): dropped
## in C++ (src/seStepZero.cpp) before the translation, which would otherwise convert the
## copies of the whole argument that they hold.  Only an estimated threshold (`x <= THETA_3_`)
## keeps the derivative of a smooth step there, without which it would never move.
.rxSEstepZero <- function(x) {
  if (!any(grepl("Derivative\\((rx(Eq|Neq|Geq|Leq|Lt|Gt|And|Or|Not)|ifelse)\\(", x, perl = TRUE))) {
    return(x)
  }
  .Call(`_rxode2_seStepZero`, x, !isTRUE(.rxSEstate$stepZeroD))
}

.rxUnXi <- function(x) {
  x <- .rxSEstepZero(x)
  ## IDEMPOTENT.  The bare pattern also matches INSIDE an already-renamed
  ## `rx_xi_1`, turning it into `rxrx_xi_1` -- which then leaks into the
  ## generated model as a free parameter ("the following parameter(s) are
  ## required for solving: rxrx_xi_1").  Text reaches here twice whenever a
  ## converted expression is handed back to symengine and re-converted, which is
  ## exactly what a SECOND derivative of a registered function does.
  gsub("(?<!rx)_xi_([[:digit:]]*)", "rx_xi_\\1", x, perl = TRUE)
}


.rxDelta <- (.Machine$double.eps)^(1 / 3)

.rxFromSE.envir <- new.env(parent = emptyenv())
.rxFromSE.envir$parent <- NULL


## The C emitter (src/seFromSE.c) for symengine text -> rxode2/C.  It returns
## NA_character_ for anything it does not reproduce exactly, and those fall back
## to the R walker below; falling back is always safe, guessing is not.  Set
## options(rxode2.symengineC = FALSE) to force the R walker (the differential
## fixture test runs both).
.rxFromSEuseC <- function() {
  isTRUE(getOption("rxode2.symengineC", TRUE))
}

## Does the symengine text hold a substituted derivative of a comparison / logical function or of
## ifelse()?  (With a compound argument symengine keeps Subs(Derivative(...)) tuples, and each one
## carries the whole argument.)
.rxSEhasStepD <- function(txt) {
  any(grepl("Subs\\(Derivative\\((rx(Eq|Neq|Geq|Leq|Lt|Gt|And|Or|Not)|ifelse)\\(", txt))
}

## Remove the zero terms a dropped step derivative leaves: 0*a, a+0, a-0, 0-a, (0), 0/a
.rxZeroProp <- function(e) {
  if (!is.call(e)) {
    return(e)
  }
  .z <- function(a) is.numeric(a) && length(a) == 1L && a == 0
  .f <- as.character(e[[1L]])
  .f <- if (length(.f) == 1L) .f else ""
  # (a branch is put back only when it changed: most of a long sum has no zero term)
  for (.k in seq_len(length(e) - 1L) + 1L) {
    .a <- e[[.k]]
    if (is.call(.a)) {
      .b <- .rxZeroProp(.a)
      if (!identical(.b, .a)) e[[.k]] <- .b
    }
  }
  if (length(e) == 3L) {
    if (.f == "*" && (.z(e[[2L]]) || .z(e[[3L]])) || .f == "/" && .z(e[[2L]])) {
      return(0)
    } else if (.f == "+" || .f == "-") {
      if (.z(e[[3L]])) {
        return(e[[2L]])
      } else if (.z(e[[2L]])) {
        return(if (.f == "+") e[[3L]] else call("-", e[[3L]]))
      }
    }
  } else if (length(e) == 2L && (.f == "(" || .f == "-" || .f == "+") && .z(e[[2L]])) {
    return(0)
  }
  e
}

## symengine text with step-function derivatives: they are 0 (a comparison is locally constant, and
## ifelse(c, a, b) does not change with c), so symengine's Derivative()/Subs() tuples of them go away
## before any conversion
.rxFromSEstepD <- function(txt) {
  .x <- .rxSubsTupleExpand(.rxUnXi(txt), TRUE)
  .l <- .rxZeroProp(eval(parse(text = paste0("quote({", .x, "})"))))
  .rxFromSE(.l)
}

#' Translate many symengine expressions at once
#'
#' rxFromSE() is called once per emitted line, and most of that call is fixed
#' cost: the NSE front end, `.udfEnvSet()`, and marshalling the derivative
#' templates across to C.  Handing the whole set over at once pays that once
#' instead of once per line, and lets src/seBatch.h run the translations in
#' parallel (a batch of one is never worth a thread).
#'
#' Anything the C emitter declines comes back `NA` and is routed to the R
#' walker individually, so the result is what `rxFromSE()` would have given
#' for each element.
#'
#' @param x character vector of symengine expressions
#' @return character vector of rxode2 expressions
#' @author Matthew L. Fidler
#' @noRd
#' Rewrite symengine's TUPLE-form `Subs` into nested single substitutions
#'
#' A MIXED second partial of a multi-argument registered function makes symengine
#' emit simultaneous substitution:
#'
#'   Subs(Derivative(gammapInv(rx_xi_1, rx_xi_2), rx_xi_1, rx_xi_2),
#'        (rx_xi_1, rx_xi_2), (1.0*exp(-THETA_4_), phiU(ETA_1_)))
#'
#' `(a, b)` is not a parsable R expression, so this text never even reached the
#' converter -- `parse()` failed with "unexpected ','" and the whole sensitivity
#' build was abandoned.  Semantically the substitutions are independent (the
#' replacements are expressed in the OUTER variables, not in each other), so
#' applying them one at a time is equivalent:
#'
#'   Subs(Subs(Derivative(...), rx_xi_1, 1.0*exp(-THETA_4_)), rx_xi_2, phiU(ETA_1_))
#'
#' which the existing single-variable `Subs` branch already handles.
#'
#' Paren-aware, a no-op when there is no tuple, and one pass over the text: a model with many
#' if/else branches gives a 300 KB expression with hundreds of tuple Subs, which the earlier
#' restart-from-the-top loop needed hours to expand.
#' @param txt one symengine expression string
#' @return the same string with every tuple `Subs` expanded
#' @noRd
.rxSubsTupleExpand <- function(txt, dropStepD = FALSE) {
  if (length(txt) != 1L || is.na(txt) || !grepl("Subs(", txt, fixed = TRUE)) {
    return(txt)
  }
  .chs <- strsplit(txt, "", fixed = TRUE)[[1]]
  .n <- length(.chs)
  .subsAt <- as.integer(gregexpr("Subs(", txt, fixed = TRUE)[[1]])
  .isPC <- .chs == "(" | .chs == ","
  .done <- new.env(hash = TRUE, parent = emptyenv())
  ## matching ")" of every "(" in one pass (0 = unmatched)
  .mt <- integer(.n)
  .stk <- integer(.n)
  .sp <- 0L
  for (.i in which(.chs == "(" | .chs == ")")) {
    if (.chs[.i] == "(") {
      .sp <- .sp + 1L
      .stk[.sp] <- .i
    } else if (.sp > 0L) {
      .mt[.stk[.sp]] <- .i
      .sp <- .sp - 1L
    }
  }
  .sub <- function(.a, .b) if (.b < .a) "" else substr(txt, .a, .b)
  ## top-level comma split of [.a, .b]: a list of c(start, end) ranges
  .split <- function(.a, .b) {
    .out <- list()
    .st <- .a
    # (only the "(" and "," need a look: the others are skipped as a vector)
    .cand <- if (.b >= .a) .a - 1L + which(.isPC[.a:.b]) else integer(0)
    .nc <- length(.cand)
    .j <- 1L
    while (.j <= .nc) {
      .i <- .cand[.j]
      if (.chs[.i] == "(") {
        .j <- findInterval(if (.mt[.i] > 0L && .mt[.i] <= .b) .mt[.i] else .b, .cand) + 1L
      } else {
        .out[[length(.out) + 1L]] <- c(.st, .i - 1L)
        .st <- .i + 1L
        .j <- .j + 1L
      }
    }
    c(.out, list(c(.st, .b)))
  }
  ## the pieces of a tuple "(a, b)" (or of a bare "a, b"), each expanded and trimmed
  .pieces <- function(.r) {
    .t <- .sub(.r[1], .r[2])
    .s <- .r[1] + nchar(.t) - nchar(sub("^\\s+", "", .t))
    .a <- .r[1]
    .b <- .r[2]
    if (.s <= .b && .chs[.s] == "(" && .mt[.s] > 0L && trimws(.sub(.mt[.s] + 1L, .b)) == "") {
      .a <- .s + 1L
      .b <- .mt[.s] - 1L
    }
    vapply(.split(.a, .b), function(.p) trimws(.rw(.p[1], .p[2])), character(1))
  }
  ## the first position of the text of [.a, .b] after its leading white space when the text, trimmed, starts with
  ## `what` and ends with ")", else NA
  .trimHead <- function(.a, .b, what) {
    .ws <- c(" ", "\t", "\r", "\n")
    while (.a <= .b && .chs[.a] %in% .ws) {
      .a <- .a + 1L
    }
    while (.b >= .a && .chs[.b] %in% .ws) {
      .b <- .b - 1L
    }
    if (.b - .a + 1L < nchar(what) || .chs[.b] != ")" || substr(txt, .a, .a + nchar(what) - 1L) != what) {
      return(NA_integer_)
    }
    .a
  }
  ## Is the Derivative( ... ) text of [.a, .b] one that is 0 almost everywhere: a derivative of a
  ## comparison / logical function, or of ifelse() with respect to its condition?
  .stepD <- function(.a, .b) {
    .h <- .trimHead(.a, .b, "Derivative(")
    if (is.na(.h)) {
      return(FALSE)
    }
    .o <- .h + 10L
    .p <- .split(.o + 1L, .mt[.o] - 1L)
    .fn <- sub("\\(.*$", "", trimws(.sub(.p[[1]][1], min(.p[[1]][2], .p[[1]][1] + 400L))))
    if (.fn %in% .rxSEstepFun) {
      return(TRUE)
    }
    if (.fn != "ifelse") {
      return(FALSE)
    }
    .f <- trimws(.sub(.p[[1]][1], .p[[1]][2]))
    .ia <- regexpr("(", .f, fixed = TRUE)[[1]]
    .c <- .split(.p[[1]][1] + .ia, .p[[1]][1] + nchar(.f) - 2L)[[1]]
    .cond <- trimws(.sub(.c[1], .c[2]))
    .vars <- vapply(.p[-1], function(.q) trimws(.sub(.q[1], .q[2])), character(1))
    ## ifelse() is linear in its branches: only the first derivative with respect to one is not 0
    .cond %in% .vars || length(.vars) > 1L
  }
  ## Derivative(ifelse(C, v, B), v) (or ifelse(C, A, v)) of the branch variable v, with C and the
  ## other branch free of substitution variables: ifelse(C, 1, 0) (ifelse(C, 0, 1)); else NA
  .ifelseD1 <- function(.a, .b) {
    .h <- .trimHead(.a, .b, "Derivative(ifelse(")
    if (is.na(.h)) {
      return(NA_character_)
    }
    .o <- .h + 10L
    .p <- .split(.o + 1L, .mt[.o] - 1L)
    if (length(.p) != 2L) {
      return(NA_character_)
    }
    .f <- .p[[1]]
    .ar <- .split(.f[1] + 7L, .f[2] - 1L)
    if (length(.ar) != 3L) {
      return(NA_character_)
    }
    .tx <- vapply(.ar, function(.q) trimws(.sub(.q[1], .q[2])), character(1))
    .v <- trimws(.sub(.p[[2]][1], .p[[2]][2]))
    .w <- which(.tx[2:3] == .v)
    if (length(.w) != 1L || grepl("_xi_", paste(.tx[-(.w + 1L)], collapse = " "), fixed = TRUE)) {
      return(NA_character_)
    }
    paste0("ifelse(", .tx[1], if (.w == 1L) ", 1, 0)" else ", 0, 1)")
  }
  ## text of [.a, .b] with every tuple Subs expanded
  ## the text a "Subs(" at .i with its ")" at .c is rewritten to, or NULL (it stays as it is); the text of a Subs
  ## alone decides it, and one text comes back thousands of times in a sum of derivatives (kept in .done)
  .one <- function(.i, .c) {
    # (an environment's names are limited to 10000 bytes: a longer Subs is not kept)
    .keep <- .c - .i < 5000L
    .key <- if (.keep) substr(txt, .i, .c)
    .hit <- if (.keep) .done[[.key]]
    if (!is.null(.hit)) {
      return(if (is.na(.hit)) NULL else .hit)
    }
    .args <- .split(.i + 5L, .c - 1L)
    .ret <- NULL
    if (dropStepD && length(.args) == 3L && .stepD(.args[[1]][1], .args[[1]][2])) {
      .ret <- "0"
    } else if (dropStepD && length(.args) == 3L && !is.na(.rep <- .ifelseD1(.args[[1]][1], .args[[1]][2]))) {
      .ret <- .rep
    } else if (length(.args) == 3L) {
      .vs <- .pieces(.args[[2]])
      .rs <- .pieces(.args[[3]])
      if (length(.vs) >= 2L && length(.vs) == length(.rs)) {
        .ret <- trimws(.rw(.args[[1]][1], .args[[1]][2]))
        for (.k in seq_along(.vs)) {
          .ret <- paste0("Subs(", .ret, ",(", .vs[.k], "),(", .rs[.k], "))")
        }
      }
    }
    if (.keep) {
      .done[[.key]] <- if (is.null(.ret)) NA_character_ else .ret
    }
    .ret
  }
  .rw <- function(.a, .b) {
    .out <- character(0)
    .from <- .a
    .i <- .a
    while (.i <= .b - 4L) {
      # (the next "Subs(" at or after .i, instead of a look at every character)
      .k <- findInterval(.i - 1L, .subsAt) + 1L
      if (.k > length(.subsAt) || .subsAt[.k] > .b - 4L) {
        break
      }
      .i <- .subsAt[.k]
      .c <- .mt[.i + 4L]
      .rep <- if (.c > 0L && .c <= .b) .one(.i, .c)
      if (!is.null(.rep)) {
        .out <- c(.out, .sub(.from, .i - 1L), .rep)
        .from <- .c + 1L
        .i <- .c
      }
      .i <- .i + 1L
    }
    paste(c(.out, .sub(.from, .b)), collapse = "")
  }
  .rw(1L, .n)
}

## Texts the C translator and its cache must not answer: they give the history
## of a parameter derivative 0 (see .rxSEparHistD())
.rxSEwalkHistD <- function(txt) {
  if (!isTRUE(.rxSEstate$parHistD)) {
    return(logical(length(txt)))
  }
  grepl("Derivative\\((lag|lead|diff|first|last)0?\\(", txt)
}

.rxFromSEvec <- function(x) {
  .x <- .rxSEstepZero(as.character(x))
  if (.rxFromSEuseC()) {
    .step <- vapply(.x, .rxSEhasStepD, logical(1), USE.NAMES = FALSE) | .rxSEwalkHistD(.x)
    .ret <- rep(NA_character_, length(.x))
    .ret[!.step] <- .rxFromSEC(.x[!.step])
    .na <- which(is.na(.ret))
    if (length(.na) == 0L) {
      return(.ret)
    }
  } else {
    .ret <- rep(NA_character_, length(.x))
    .na <- seq_along(.x)
  }
  for (.i in .na) {
    .ret[.i] <- .rxFromSEtxt(.x[.i])
  }
  attr(.ret, "why") <- NULL
  .ret
}

.rxFromSEC <- function(x, numDer = .rxSEstate$fromNumDer) {
  .Call(
    `_rxode2_rxFromSEChar`,
    .rxSEstepZero(as.character(x)),
    as.integer(numDer),
    .rxDtemplates(),
    .rxSEstamp(numDer)
  )
}

## Translate symengine text (one string) the way rxFromSE() does: the C
## emitter (with the cache) first, then -- only for what it declines -- the
## .rxUnXi()/tuple-Subs rewrites and the R walker, whose answer is cached too.
.rxFromSEtxt <- function(txt) {
  txt <- .rxSEstepZero(txt)
  if (.rxSEhasStepD(txt)) {
    return(.rxFromSEstepD(txt))
  }
  ## linCmtB() text goes to the R walker, which hands raw sensitivity-column
  ## reads back as their state names (see .rxLinCmtBrawName)
  .useC <- .rxFromSEuseC() && !grepl("linCmtB(", txt, fixed = TRUE) && !.rxSEwalkHistD(txt)
  .why <- 0L
  if (.useC) {
    .c <- .rxFromSEC(txt)
    if (!is.na(.c)) {
      return(.c)
    }
    .why <- attr(.c, "why")
  }
  .x <- .rxUnXi(txt)
  .x2 <- .rxSubsTupleExpand(.x)
  if (.useC && !identical(.x2, .x)) {
    .c <- .rxFromSEC(.x2)
    if (!is.na(.c)) {
      .Call(`_rxode2_seCachePutR`, 0L, txt, .c)
      return(.c)
    }
    .why <- attr(.c, "why")
  }
  .lin <- !.useC && .rxFromSEuseC() && isTRUE(getOption("rxode2.symengineCache", TRUE))
  if (.lin) {
    ## linCmtB() text only reaches the R walker, whose second derivatives round-trip
    ## through symengine: remember the answer
    .st <- .rxSElinStamp()
    .key <- .rxSElinKey("t", .st, txt)
    .hit <- .rxSElinGet(.key)
    if (!is.null(.hit)) {
      return(.hit)
    }
  }
  .stamp <- .rxSEstamp()
  .ret <- .rxFromSE(eval(parse(text = paste0("quote({", .x2, "})"))))
  if (.lin) {
    .rxSElinPut(.key, .ret, .st, txt)
  }
  if (
    .useC &&
      is.character(.ret) &&
      length(.ret) == 1L &&
      !identical(.why, .rxSEwhyUnknownFn) &&
      .rxSEcallerFree(txt) &&
      identical(.rxSEstamp(), .stamp)
  ) {
    ## the walk's nested translations may leave the cache on another state; an
    ## empty translation puts it back on ours before the answer is stored
    .rxFromSEC(character(0))
    .Call(`_rxode2_seCachePutR`, 0L, txt, .ret)
  }
  .ret
}

#' @rdname rxToSE
#' @export
rxFromSE <- function(x, unknownDerivatives = c("forward", "central", "error"), parent = parent.frame()) {
  # a symengine literal 0 (most derivatives) is "0": skip the setup below; the name is
  # looked up where the general path looks first (the caller's frame, not `parent`)
  .sx <- substitute(x)
  if (is.name(.sx)) {
    .v0 <- get0(as.character(.sx), envir = parent.frame(), inherits = TRUE)
    if (inherits(.v0, "Basic") && identical(as.character(.v0), "0")) {
      return("0")
    }
  }
  rxReq("symengine")
  .udfEnvLocal(parent)
  .rxFromSE.envir$parent <- parent
  .unknown <- c("central" = 2L, "forward" = 1L, "error" = 0L)
  .rxSEstate$fromNumDer <- .unknown[match.arg(unknownDerivatives)]
  if (is(substitute(x), "character")) {
    if (length(x) == 1L && !is.na(x)) {
      return(.rxFromSEtxt(x))
    }
    .x <- .rxUnXi(x)
    .d <- .rxSEhasStepD(.x)
    .x <- vapply(.x, .rxSubsTupleExpand, character(1), dropStepD = .d, USE.NAMES = FALSE)
    .q <- eval(parse(text = paste0("quote({", .x, "})")))
    return(.rxFromSE(if (.d) .rxZeroProp(.q) else .q))
  } else if (is(substitute(x), "{")) {
    x <- deparse1(substitute(x))
    if (x[1] == "{") {
      x <- x[-1]
      x <- x[-length(x)]
    }
    x <- .rxUnXi(paste(x, collapse = "\n"))
    .ret <- .rxFromSE(eval(parse(text = paste0("quote({", x, "})"))))
    return(.ret)
  } else {
    .xc <- as.character(substitute(x))
    x <- substitute(x)
    if (length(.xc) == 1) {
      .found <- FALSE
      .frames <- seq(1, sys.nframe())
      .frames <- .frames[.frames != 0]
      for (.f in .frames) {
        .env <- parent.frame(.f)
        if (exists(.xc, envir = .env)) {
          .val2 <- try(get(.xc, envir = .env), silent = TRUE)
          if (inherits(.val2, "character")) {
            if (length(.val2) == 1L && !is.na(.val2)) {
              return(.rxFromSEtxt(.val2))
            }
            .val2 <- eval(parse(text = paste0("quote({", .rxUnXi(.val2), "})")))
            .ret <- .rxFromSE(.val2)
            return(.ret)
          } else if (inherits(.val2, "numeric") || inherits(.val2, "integer")) {
            return(sprintf("%s", .val2))
          } else {
            if (!is.null(attr(class(.val2), "package"))) {
              if (attr(class(.val2), "package") == "symengine") {
                .txt <- as.character(.val2)
                if (length(.txt) == 1L && !is.na(.txt)) {
                  return(.rxFromSEtxt(.txt))
                }
                .txt <- .rxUnXi(.txt)
                ## Before parse(): a tuple-form Subs is not parsable R at all
                ## (see .rxSubsTupleExpand).
                .d <- .rxSEhasStepD(.txt)
                .txt <- vapply(.txt, .rxSubsTupleExpand, character(1), dropStepD = .d, USE.NAMES = FALSE)
                .val2 <- eval(parse(text = paste0("quote({", .txt, "})")))
                if (.d) {
                  .val2 <- .rxZeroProp(.val2)
                }
                .ret <- .rxFromSE(.val2)
                return(.ret)
              }
            }
          }
        }
      }
    }
    x <- eval(parse(text = paste("quote(", .rxUnXi(paste(deparse1(x), collapse = " ")), ")")))
    .ret <- .rxFromSE(x)
    return(.ret)
  }
  x <- .rxUnXi(x)
  .ret <- .rxFromSE(eval(parse(text = paste0("quote({", x, "})"))))
  return(.ret)
}

.stripP <- function(x) {
  if (is.call(x)) {
    if (length(x) == 1) {
      return(x)
    } else if (identical(x[[1]], quote(`(`))) {
      return(.stripP(x[[2]]))
    } else {
      return(x)
    }
  } else {
    return(x)
  }
}

.rxM1rmF <- function(x) {
  .env <- new.env(parent = emptyenv())
  .env$found <- FALSE
  .f <- function(x, envir) {
    if (is.call(x)) {
      if (identical(x[[1]], quote(`*`))) {
        if (length(x) == 3) {
          .x2 <- as.character(x[[2]])
          .x3 <- as.character(x[[3]])
          if (length(.x3) == 1) {
            if (.x3 == "pi") {
              envir$found <- TRUE
              return(.rxFromSE(.stripP(x[[2]])))
            }
          }
          if (length(.x2) == 1) {
            if (.x2 == "pi") {
              envir$found <- TRUE
              return(.rxFromSE(.stripP(x[[3]])))
            }
          }
          return(paste0(
            .f(x[[2]], envir),
            "*",
            .f(x[[3]], envir)
          ))
        } else {
          return(.rxFromSE(x))
        }
      } else if (identical(x[[1]], quote(`/`))) {
        .x2 <- as.character(x[[2]])
        if (length(.x2) == 1) {
          if (.x2 == "pi") {
            envir$found <- TRUE
            x[[2]] <- 1
            return(.rxFromSE(x))
          }
          return(paste0(
            .f(x[[2]], envir),
            "/",
            .rxM1rmDen(x[[3]], .f(x[[3]], envir))
          ))
        }
        ## Compound numerator (eg sin(2*(time-a)/period)): recurse into both
        ## sides so a `pi` factor buried in the numerator is still stripped and
        ## the argument is not dropped (else the whole arg became NULL -> sin()).
        ## Parenthesize the numerator unless it is already parenthesized so the
        ## `/` precedence is preserved after any pi-factor stripping.
        .num <- .f(x[[2]], envir)
        if (!identical(x[[2]][[1]], quote(`(`))) {
          .num <- paste0("(", .num, ")")
        }
        paste0(.num, "/", .rxM1rmDen(x[[3]], .f(x[[3]], envir)))
      } else {
        return(.rxFromSE(x))
      }
    } else {
      return(.rxFromSE(x))
    }
  }
  .ret <- .f(x, .env)
  return(list(.ret, .env$found))
}

.rxP1rmF <- function(x) {
  .env <- new.env(parent = emptyenv())
  .env$found <- FALSE
  .f <- function(x, envir) {
    if (is.call(x)) {
      if (identical(x[[1]], quote(`+`))) {
        if (length(x) == 3) {
          if (inherits(x[[3]], "numeric")) {
            if (x[[3]] == 1) {
              envir$found <- TRUE
              return(.rxFromSE(.stripP(x[[2]])))
            } else {
              return(paste0(
                .f(x[[2]], envir),
                "+",
                as.character(x[[3]])
              ))
            }
          }
          if (inherits(x[[2]], "numeric")) {
            if (x[[2]] == 1) {
              envir$found <- TRUE
              return(.rxFromSE(.stripP(x[[3]])))
            } else {
              return(paste0(
                as.character(x[[2]]),
                "+",
                .f(x[[3]], envir)
              ))
            }
          }
          return(paste0(
            .f(x[[2]], envir),
            "+",
            .f(x[[3]], envir)
          ))
        } else {
          return(.rxFromSE(x))
        }
      } else if (identical(x[[1]], quote(`-`))) {
        if (length(x) == 3) {
          if (inherits(x[[2]], "numeric")) {
            if (x[[2]] == 1) {
              x <- x[-2]
              envir$found <- TRUE
              return(.rxFromSE(x))
            } else {
              return(.rxFromSE(x))
            }
          } else {
            return(.rxFromSE(x))
          }
        } else {
          return(.rxFromSE(x))
        }
      } else {
        return(.rxFromSE(x))
      }
    } else {
      return(.rxFromSE(x))
    }
  }
  .ret <- .f(x, .env)
  return(list(.ret, .env$found))
}

.rxFromSEnum <- function(x) {
  .ret <- as.character(x)
  .retl <- nchar(.ret)
  if (length(.retl) == 1L && .retl > 5) {
    ## prefix match against the build-time renderings in .rxSEcntStr; first
    ## match wins, matching the original loop order over .rxSEcnt
    .m <- which(substr(.rxSEcntStr, 1L, .retl) == .ret)
    if (length(.m) > 0L) {
      return(names(.rxSEcnt)[.m[1L]])
    }
  }
  return(.ret)
}

## C's round() (a half away from zero) and fmod() (the sign of the dividend), as
## the compiled model has them; base R's round() and `%%` differ
.rxCRound <- function(x) trunc(x + sign(x) * 0.5)
.rxCFmod <- function(x, y) sign(x) * (abs(x) %% abs(y))
.rxSEfoldEnv <- list2env(list(round = .rxCRound, `%%` = .rxCFmod), parent = baseenv())

## The number translated text stands for, or NULL when it is not a constant.
## Evaluated in baseenv() so only numeric-constant subexpressions fold: the
## default frame's scope chain reaches the user's global environment, leaking
## workspace variables into the conversion (#1109).  And only when every name
## in it is pi: baseenv() also binds T, F, LETTERS, ..., and a model variable
## of that name is a variable, not R's TRUE/FALSE (#1692).
.rxSEfoldValue <- function(txt) {
  .e <- try(parse(text = txt), silent = TRUE)
  if (inherits(.e, "try-error") || !all(all.vars(.e) == "pi")) {
    return(NULL)
  }
  .v <- try(eval(.e, envir = .rxSEfoldEnv), silent = TRUE)
  if (inherits(.v, "numeric") && length(.v) == 1L) {
    return(.v)
  }
  NULL
}

## ifelse(c, a, 0) * other, other * ifelse(c, a, 0) and ifelse(c, a, 0) / other
## (and ifelse(c, 0, b), optionally negated): `other` moves into the branch
## that is not 0, so a NaN/Inf factor or a 0 denominator that belongs to the
## untaken branch never meets the 0, since d(ifelse(c, y, n))/dx has to be
## ifelse(c, dy/dx, dn/dx).  Same rule as seIfelseOp() in the C translator.
## NULL when no operand is an ifelse() with a 0 branch.
.rxIfelseParts <- function(txt) {
  .neg <- startsWith(txt, "-")
  if (.neg) {
    txt <- substring(txt, 2L)
  }
  if (nchar(txt) < 10L || !startsWith(txt, "ifelse(") || !endsWith(txt, ")")) {
    return(NULL)
  }
  .ch <- strsplit(txt, "")[[1]]
  .n <- length(.ch)
  .depth <- 1L
  .pos <- integer(0)
  for (.i in seq(8L, .n - 1L)) {
    if (.ch[.i] == "(") {
      .depth <- .depth + 1L
    }
    if (.ch[.i] == ")") {
      .depth <- .depth - 1L
    }
    if (.depth == 0L) {
      return(NULL)
    }
    if (.ch[.i] == "," && .depth == 1L) .pos <- c(.pos, .i)
  }
  if (.depth != 1L || length(.pos) != 2L) {
    return(NULL)
  }
  list(
    parts = trimws(c(
      substr(txt, 8L, .pos[1] - 1L),
      substr(txt, .pos[1] + 1L, .pos[2] - 1L),
      substr(txt, .pos[2] + 1L, .n - 1L)
    )),
    neg = .neg
  )
}

.rxIfelsePlain <- function(a) {
  grepl("^[A-Za-z0-9_.]*$", a)
}

## the branch a combined with other: mode "r" is a*other, "l" other*a, "/"
## a/other; neg negates the result
.rxIfelseMulBranch <- function(a, other, mode, neg) {
  if (a == "1" && mode != "/") {
    .r <- other
  } else {
    if (!.rxIfelsePlain(a)) {
      a <- paste0("(", a, ")")
    }
    .r <- switch(mode, l = paste0(other, "*", a), r = paste0(a, "*", other), paste0(a, "/", other))
  }
  if (!neg) {
    return(.r)
  }
  if (.rxIfelsePlain(.r)) paste0("-", .r) else paste0("-(", .r, ")")
}

.rxIfelseGuard <- function(ind, other, mode) {
  .p <- .rxIfelseParts(ind)
  if (is.null(.p)) {
    return(NULL)
  }
  .n <- .p$neg
  .p <- .p$parts
  if (.p[3] == "0") {
    return(paste0("ifelse(", .p[1], ", ", .rxIfelseMulBranch(.p[2], other, mode, .n), ", 0)"))
  }
  if (.p[2] == "0") {
    return(paste0("ifelse(", .p[1], ", 0, ", .rxIfelseMulBranch(.p[3], other, mode, .n), ")"))
  }
  NULL
}

## x2 op x3 for op * or /; only the numerator of a division is rewritten
.rxIfelseOp <- function(x2, op, x3) {
  if (op == "/") {
    return(.rxIfelseGuard(x2, x3, "/"))
  }
  .g <- .rxIfelseGuard(x3, x2, "l")
  if (is.null(.g)) {
    .g <- .rxIfelseGuard(x2, x3, "r")
  }
  .g
}

## Is x a Subs(Derivative(linCmtB(...), v...), ...) or Derivative(linCmtB(...), v...) call?
.rxFromSEnodeCacheable <- function(x) {
  .d <- x[[1]]
  if (identical(.d, quote(`Subs`))) {
    if (length(x) != 4L || !is.call(x[[2]])) {
      return(FALSE)
    }
    x <- x[[2]]
    .d <- x[[1]]
  }
  identical(.d, quote(`Derivative`)) && length(x) >= 3L && is.call(x[[2]]) && identical(x[[2]][[1]], quote(`linCmtB`))
}

## The walker's answer for such a node: it depends on the call and the translation state alone,
## and a model repeats the same few of them hundreds of times.
.rxFromSEnode <- function(x) {
  .st <- .rxSElinStamp()
  .k <- paste(
    deparse(x, width.cutoff = 500L, control = c("keepNA", "keepInteger", "niceNames", "digits17")),
    collapse = ""
  )
  .key <- .rxSElinKey("n", .st, .k)
  .hit <- .rxSElinGet(.key)
  if (!is.null(.hit)) {
    return(.hit)
  }
  .old <- .rxSEstate$linNBusy
  .rxSEstate$linNBusy <- x
  .ret <- tryCatch(.rxFromSE(x), finally = {
    .rxSEstate$linNBusy <- .old
  })
  .rxSElinPut(.key, .ret, .st, .k)
  .ret
}

## Subs() splices a replacement's parse tree where its symbol stood.  The
## grouping class of a replacement: "" for a symbol, number or call, "a" a sum
## or difference, "m" a product or quotient, "p" a power, "u" a sign, "o" any
## other operator.  seSubs() in src/seFromSEcalls.h mirrors this.
.rxSubsGroupClass <- function(w) {
  if (!is.call(w)) {
    return("")
  }
  .h <- as.character(w[[1]])[1]
  if (grepl("^[A-Za-z.][A-Za-z0-9._]*$", .h) || .h == "(") {
    return("")
  }
  if (.h %in% c("+", "-")) {
    return(if (length(w) == 2L) "u" else "a")
  }
  if (.h %in% c("*", "/")) {
    return("m")
  }
  if (.h %in% c("^", "**")) {
    return("p")
  }
  "o"
}

## Does a replacement of class cls need parentheses as element i of a call to
## p of length n (B/v with v = a*b is B/(a*b))?
.rxSubsNeedGroup <- function(cls, p, i, n) {
  if (cls == "" || !(p %in% c("+", "-", "*", "/", "^", "**"))) {
    return(FALSE)
  }
  .pow <- p %in% c("^", "**")
  switch(
    cls,
    a = n == 2L || p %in% c("*", "/") || .pow || (p == "-" && i == 3L),
    # under a sign too: its own parent may be / or ^ (x/-v)
    m = n == 2L || (p == "/" && i == 3L) || .pow,
    p = .pow,
    u = n == 2L || i == 3L || (.pow && i == 2L),
    TRUE
  )
}

#' A `.rxM1rmF()` divisor, grouped when it is a `Subs()` result
#' @noRd
.rxM1rmDen <- function(e, txt) {
  if (.rxIsSubsCall(e)) paste0("(", txt, ")") else txt
}

#' Is `e` a `Subs()` call, under any unary signs?
#' @noRd
.rxIsSubsCall <- function(e) {
  while (is.call(e) && length(e) == 2L && as.character(e[[1]])[1] %in% c("-", "+")) {
    e <- e[[2]]
  }
  is.call(e) && identical(e[[1]], quote(Subs))
}

#' @export
#' @rdname rxToSE
.rxFromSE <- function(x) {
  rxReq("symengine")
  if (
    is.call(x) &&
      isTRUE(getOption("rxode2.symengineCache", TRUE)) &&
      !identical(.rxSEstate$linNBusy, x) &&
      .rxFromSEnodeCacheable(x)
  ) {
    ## the walk calls .rxFromSE(x) again for the same x: linNBusy lets that one through
    return(.rxFromSEnode(x))
  }
  if (is.name(x) || is.atomic(x)) {
    .ret <- .rxFromSEnum(x)
    .ret <- .rxRepRxQ(.ret)
    .ret0 <- .rxSEreservedUnmask[.ret]
    if (!is.na(.ret0)) {
      return(.ret0)
    }
    .ret0 <- .rxSEreserved[[.ret]]
    if (!is.null(.ret0)) {
      if (is.character(.ret0)) {
        return(.ret0)
      } else if (is.numeric(.ret0)) {
        return(sprintf("%.16f", .ret0))
      }
    }
    if (.ret == "E") {
      return("M_E")
    }
    ## the mangled names all start with rx; THETA_n_/ETA_n_ cannot
    if (startsWith(.ret, "rx")) {
      .ret <- sub(regDDt, "d/dt(\\1)", .ret)
      .ret <- sub(regDfDyTh, "df(\\1)/dy(\\2[\\3])", .ret)
      .ret <- sub(regDfDy, "df(\\1)/dy(\\2)", .ret)
      .ret <- sub(regIni0, "\\1(0)", .ret)
      .ret <- sub(.regF, "f(\\1)", .ret)
      .ret <- sub(.regLag, "alag(\\1)", .ret)
      .ret <- sub(.regDur, "dur(\\1)", .ret)
      .ret <- sub(.regRate, "rate(\\1)", .ret)
    } else if (grepl("ETA_", .ret, fixed = TRUE)) {
      .ret <- sub(.regThEtAll, "\\1[\\2]", .ret)
    }
    .ret <- sub("(rx_SymPy_Res_", "(", .ret, fixed = TRUE)

    return(.ret)
  } else if (is.call(x)) {
    if (identical(x[[1]], quote(`(`))) {
      return(paste0("(", .rxFromSE(x[[2]]), ")"))
    } else if (identical(x[[1]], quote(`{`))) {
      .x2 <- x[-1]
      return(paste(
        lapply(.x2, function(x) {
          .ret <- .rxFromSE(x)
          return(.ret)
        }),
        collapse = "\n"
      ))
    } else if (
      identical(x[[1]], quote(`*`)) ||
        identical(x[[1]], quote(`^`)) ||
        identical(x[[1]], quote(`+`)) ||
        identical(x[[1]], quote(`-`)) ||
        identical(x[[1]], quote(`/`))
    ) {
      if (length(x) == 3) {
        .x1 <- as.character(x[[1]])
        .x2 <- x[[2]]
        .x2 <- .rxFromSE(.x2)
        .x3 <- x[[3]]
        .x3 <- .rxFromSE(.x3)
        .x3v <- .rxSEfoldValue(.x3)
        if (!is.null(.x3v)) {
          .x3 <- .rxFromSEnum(.x3v)
        }
        ## a Subs() result is grouped only when it is a sum
        if (.x1 == "/" || .x1 == "^") {
          if (.x1 == "^" && .rxIsSubsCall(x[[2]])) {
            .x2 <- paste0("(", .x2, ")")
          }
          if (.rxIsSubsCall(x[[3]])) {
            .x3 <- paste0("(", .x3, ")")
          }
        }
        if (.x1 == "^" && .x3 == "1") {
          return(.x2)
        }
        if (.x1 == "^" && .x3 == "-1") {
          return(paste0("(1/(", .x2, "))"))
        }
        ## Arithmetic identities, the same shape as the ^1 rule just above.
        ## The operand fold turns a constant right-hand side into its value
        ## first, so a/gamma(2) reaches here as a/1 -> a.  Only the right
        ## operand is folded, which is why the multiply and add rules test both
        ## sides but the divide and subtract rules test only the right: 0-x is
        ## -x, not x, and 1/x is not x.
        if (.x1 == "/" && .x3 == "1") {
          return(.x2)
        }
        if (.x1 == "*" && .x3 == "1") {
          return(.x2)
        }
        if (.x1 == "*" && .x2 == "1") {
          return(.x3)
        }
        if (.x1 == "*" || .x1 == "/") {
          .g <- .rxIfelseOp(.x2, .x1, .x3)
          if (!is.null(.g)) {
            return(.g)
          }
        }
        if (.x1 == "+" && .x3 == "0") {
          return(.x2)
        }
        if (.x1 == "+" && .x2 == "0") {
          return(.x3)
        }
        if (.x1 == "-" && .x3 == "0") {
          return(.x2)
        }
        if (.x1 == "^" && is.numeric(x[[3]])) {
          if (round(x[[3]]) == x[[3]]) {
            return(paste0("Rx_pow_di(", .x2, ",", .x3, ")"))
          }
          if (.x3 == 0.5) {
            if (any(.x2 == c("pi", "M_PI"))) {
              return("M_SQRT_PI")
            } else if (any(.x2 == c("M_2_PI", "(M_2_PI)"))) {
              return("M_SQRT_2dPI")
            } else {
              return(paste0("sqrt(", .x2, ")"))
            }
          } else {
            return(paste0("Rx_pow(", .x2, ",", .x3, ")"))
          }
        }
        .ret <- paste0(.x2, .x1, .x3)
        ## FIXME parsing to figure out if *2 or *0.5 *0.4 is in
        ## expression
        if (any(.ret == c("pi*2", "2*pi", "M_PI*2", "2*M_PI"))) {
          return("M_2PI")
        }
        if (any(.ret == c("pi/2", "pi*0.5", "0.5*pi", "M_PI/2", "M_PI*0.5", "0.5*M_PI"))) {
          return("M_PI_2")
        }
        if (any(.ret == c("pi/4", "pi*0.25", "0.25*pi", "M_PI/4", "M_PI*0.25", "0.25*M_PI"))) {
          return("M_PI_4")
        }
        if (any(.ret == c("1/pi", "1/M_PI"))) {
          return("M_1_PI")
        }
        if (any(.ret == c("2/pi", "2/M_PI"))) {
          return("M_2_PI")
        }
        if (
          any(
            .ret ==
              c(
                "(M_2_PI)^0.5",
                "(M_2_PI)^(1/2)",
                "M_2_PI^0.5",
                "M_2_PI^(1/2)",
                "sqrt((M_2_PI))"
              )
          )
        ) {
          return("M_SQRT_2dPI")
        }
        if (
          any(
            .ret ==
              c(
                "(pi)^0.5",
                "(pi)^(1/2)",
                "pi^0.5",
                "pi^(1/2)",
                "(M_PI)^0.5",
                "(M_PI)^(1/2)",
                "M_PI^0.5",
                "M_PI^(1/2)"
              )
          )
        ) {
          return("M_SQRT_PI")
        }
        if (.ret == "log(2)/log(10)") {
          return("M_LOG10_2")
        }
        if (.ret == "1/log(10)") {
          return("M_LOG10E")
        }
        if (.ret == "1/log(2)") {
          return("M_LOG2E")
        }
        if (any(.ret == c("2/M_SQRT_PI", "2/(M_SQRT_PI)"))) {
          return("M_2_SQRTPI")
        }
        if (
          any(
            .ret ==
              c(
                "1/sqrt(M_2PI)",
                "1/(sqrt((M_2PI)))",
                "1/(M_2PI^0.5)",
                "1/(M_2PI^(1/2))",
                "1/((M_2PI)^0.5)",
                "1/((M_2PI)^(1/2))"
              )
          )
        ) {
          return("M_1_SQRT_2PI")
        }
        ## if (.x1 == "^") {
        ##   return(paste0("Rx_pow(", .x2, ",", .x3, ")"))
        ## }
        ## The right operand was already folded above; do the same for the
        ## whole expression so a fully constant one collapses to its value
        ## rather than being emitted as arithmetic on constants -- 1/gamma(2)
        ## is 1, not 1/1.  Evaluated in baseenv() for the same reason as the
        ## operand fold: the default frame's scope chain reaches the user's
        ## global environment and would leak workspace variables in
        ## (nlmixr2/rxode2#1109).  Runs AFTER the constant peepholes so pi*2
        ## still comes out as M_2PI rather than 6.28...
        .retv <- .rxSEfoldValue(.ret)
        if (!is.null(.retv)) {
          return(.rxFromSEnum(.retv))
        }
        return(.ret)
      } else {
        ## Unary Operators
        .ret <- paste0(
          as.character(x[[1]]),
          .rxFromSE(x[[2]])
        )
        return(.ret)
      }
    } else if (
      identical(x[[1]], quote(`=`)) ||
        identical(x[[1]], quote(`<-`)) ||
        identical(x[[1]], quote(`~`))
    ) {
      .var <- .rxFromSE(x[[2]])
      .val <- .rxFromSE(x[[3]])
    } else if (identical(x[[1]], quote(`[`))) {
      if (any(as.character(x[[2]]) == c("THETA", "ETA"))) {
        return(paste0(x[[2]], "[", x[[3]], "]"))
      }
      stop("[...] expressions not supported", call. = FALSE)
    } else if (
      identical(x[[1]], quote(`lag`)) ||
        identical(x[[1]], quote(`lead`)) ||
        identical(x[[1]], quote(`lag0`)) ||
        identical(x[[1]], quote(`lead0`))
    ) {
      .a <- .rxFromSE(x[[2]])
      .fun <- as.character(x[[1]])
      if (length(x) == 3) {
        return(paste0(.fun, "(", .a, ",", .rxFromSE(x[[3]]), ")"))
      } else {
        return(paste0(.fun, "(", .a, ")"))
      }
    } else if (!is.null(.raw <- .rxLinCmtBrawRead(x))) {
      ## A raw sensitivity-column read (which1 past the amounts, which2 = -2)
      ## is the state rxToSE() mapped `rx__sens_<row>_BY_<slot>` to: hand the
      ## state back, which is what the model reads at run time.
      .raw
    } else if (identical(x[[1]], quote(`delay`))) {
      return(paste0("delay(", .rxFromSE(x[[2]]), ", ", .rxFromSE(x[[3]]), ")"))
    } else if (identical(x[[1]], quote(`rxDelayD`))) {
      return(paste0("rxDelayD(", .rxFromSE(x[[2]]), ", ", .rxFromSE(x[[3]]), ")"))
    } else if (identical(x[[1]], quote(`rxDelayD2`))) {
      return(paste0("rxDelayD2(", .rxFromSE(x[[2]]), ", ", .rxFromSE(x[[3]]), ")"))
    } else if (identical(x[[1]], quote(`rxDelayD3`))) {
      return(paste0("rxDelayD3(", .rxFromSE(x[[2]]), ", ", .rxFromSE(x[[3]]), ")"))
    } else if (identical(x[[1]], quote(`rxCovSlope`))) {
      return(paste0("rxCovSlope(", .rxFromSE(x[[2]]), ", ", .rxFromSE(x[[3]]), ")"))
    } else if (identical(x[[1]], quote(`polygamma`))) {
      if (length(x) == 3) {
        .a <- .rxFromSE(x[[2]])
        .b <- .rxFromSE(x[[3]])
        if (.a == "0") {
          return(paste0("digamma(", .b, ")"))
        } else if (.a == "1") {
          return(paste0("trigamma(", .b, ")"))
        } else if (.a == "2") {
          return(paste0("tetragamma(", .b, ")"))
        } else if (.a == "3") {
          return(paste0("pentagamma(", .b, ")"))
        } else {
          return(paste0(
            "psigamma(",
            .b,
            ",",
            .a,
            ")"
          ))
        }
      } else {
        stop("'polygamma' takes 2 arguments", call. = FALSE)
      }
    } else {
      if (length(x[[1]]) == 1) {
        .x1 <- as.character(x[[1]])
        .xc <- .SEsingle[[.x1]]
        if (!is.null(.xc)) {
          if (length(x) == 2) {
            .x2 <- x[[2]]
            if (length(.x2) != 1) {
              if (identical(.x2[[1]], quote(`+`))) {
                .tmp0 <- .SE1p[.x1]
                if (!is.na(.tmp0)) {
                  .ret <- .rxP1rmF(.x2)
                  if (.ret[[2]]) {
                    .r1 <- .ret[[1]]
                    return(paste0(
                      .tmp0,
                      "(",
                      .r1,
                      ")"
                    ))
                  }
                }
              }
            }
            return(paste0(.xc[1], .rxFromSE(x[[2]]), .xc[2]))
          } else {
            stop(sprintf("'%s' only acceps 1 argument", .x1), call. = FALSE)
          }
        }
        .xc <- .SEdouble[[.x1]]
        if (!is.null(.xc)) {
          if (length(x) == 3) {
            .x1 <- .rxFromSE(x[[1]])
            .a <- .rxFromSE(x[[2]])
            .b <- .rxFromSE(x[[3]])
            if (.xc[2] == "%%") {
              # `%%` binds tighter than the arithmetic around its operands
              .a <- .rxModOperand(.a)
              .b <- .rxModOperand(.b)
            }
            return(paste0(.xc[1], .a, .xc[2], .b, .xc[3]))
          } else {
            stop(sprintf("'%s' only acceps 2 arguments", .x1), call. = FALSE)
          }
        }
      }
      if (length(x) == 2) {
        .isnan <- try(is.nan(x[[2]]), silent = TRUE)
        if (inherits(.isnan, "try-error")) {
          .isnan <- FALSE
        }
        if (.isnan) {
          if (as.character(x[[1]]) %in% c(.rxToSEDualVarFunction, .rxSEnoArgFunction)) {
            return(paste0(as.character(x[[1]]), "()"))
          }
        }
        if (identical(x[[1]], quote(`log`))) {
          if (length(x[[2]]) == 3) {
            if (identical(x[[2]][[1]], quote(`beta`))) {
              .tmp <- x[[2]]
              .tmp[[1]] <- quote(`lbeta`)
              return(.rxFromSE(.tmp))
            }
          }
        }
      }
      .ret0 <- lapply(lapply(x, .stripP), .rxFromSE)
      .SEeq <- c(.rxSEeq, .rxSEeqUsr())
      .nargs <- .SEeq[paste(.ret0[[1]])]
      if (identical(paste(.ret0[[1]]), "linCmtB") && length(.ret0) == 17L) {
        .nargs <- 16 # the lag argument
      }
      if (!is.na(.nargs)) {
        if (.nargs == length(.ret0) - 1) {
          .x1 <- as.character(.ret0[[1]])
          .tmp0 <- .x1
          if (.nargs == 1) {
            .tmp0 <- .SE1p[.x1]
            .x2 <- x[[2]]
            if (!is.na(.tmp0)) {
              .ret <- .rxP1rmF(.x2)
              if (.ret[[2]]) {
                if (.tmp0 == "log1p") {
                  .tmp <- eval(parse(text = paste0("quote(", .ret[[1]], ")")))
                  if (length(.tmp) > 1) {
                    if (identical(.tmp[[1]], quote(`exp`))) {
                      .tmp <- .tmp[[-1]]
                      .tmp0 <- "log1pexp"
                      .ret[[1]] <- .rxFromSE(.tmp)
                    }
                  }
                }
                return(paste0(
                  .tmp0,
                  "(",
                  .ret[[1]],
                  ")"
                ))
              } else {
                .ret <- paste0(
                  .x1,
                  "(",
                  .ret[[1]],
                  ")"
                )
                if (.ret == "log(2)") {
                  return("M_LN2")
                }
                if (.ret == "log(10)") {
                  return("M_LN10")
                }
                if (.ret == "log(M_SQRT_PI)") {
                  return("M_LN_SQRT_PI")
                }
                if (
                  any(
                    .ret ==
                      c(
                        "log(sqrt((M_PI_2)))",
                        "log(sqrt(M_PI_2))",
                        "log((M_PI_2)^(1/2))",
                        "log((M_PI_2)^0.5)",
                        "log(M_PI_2^(1/2))",
                        "log(M_PI_2^0.5)"
                      )
                  )
                ) {
                  return("M_LN_SQRT_PId2")
                }
                if (
                  any(
                    .ret ==
                      c(
                        "log(sqrt((M_2PI)))",
                        "log(sqrt(M_2PI))",
                        "log((M_2PI)^0.5)",
                        "log((M_2PI)^(1/2))",
                        "log(M_2PI^0.5)",
                        "log(M_2PI^(1/2))"
                      )
                  )
                ) {
                  return("M_LN_SQRT_2PI")
                }
                return(.ret)
              }
            }
            .tmp0 <- .SE1m[.x1]
            if (!is.na(.tmp0)) {
              .ret <- .rxM1rmF(.x2)
              if (.ret[[2]]) {
                return(paste0(
                  .tmp0,
                  "(",
                  .ret[[1]],
                  ")"
                ))
              } else {
                return(paste0(
                  .x1,
                  "(",
                  .ret[[1]],
                  ")"
                ))
              }
            }
            .tmp0 <- .x1
          }
          .ret <- paste0(.tmp0, "(")
          .ret0 <- .ret0[-1]
          .ret <- paste0(
            .ret,
            paste(unlist(.ret0), collapse = ","),
            ")"
          )
          if (.ret == "exp(1)") {
            return("M_E")
          }
          if (.ret == "sin(pi)") {
            return("0")
          }
          if (.ret == "cos(pi)") {
            return("1")
          }
          if (.ret == "tan(pi)") {
            return("0")
          }
          if (.ret == "sqrt(3)") {
            return("M_SQRT_3")
          }
          if (.ret == "sqrt(2)") {
            return("M_SQRT2")
          }
          if (.ret == "sqrt(32)") {
            return("M_SQRT_32")
          }
          if (.ret == "sqrt(pi)") {
            return("M_SQRT_PI")
          }
          if (any(.ret == c("sqrt(M_2_PI)", "sqrt((M_2_PI))"))) {
            return("M_SQRT_2dPI")
          }
          return(.ret)
        } else {
          stop(sprintf(
            gettext("'%s' takes %s arguments"),
            paste(.ret0[[1]]),
            .nargs
          ))
        }
      } else if (identical(x[[1]], quote(`Derivative`))) {
        .hist <- .rxSEparHistD(x)
        if (!is.null(.hist)) {
          return(.hist)
        }
        ## The delay family (delay/rxDelayD/lag/lead) and the locally constant
        ## functions (floor/ceil/round/trunc/sign/...) have zero derivatives of
        ## every order, so Derivative(<fn>, ...) collapses to 0.  This also
        ## covers the higher-order (length(x) > 3) derivatives produced when the
        ## sensitivity machinery differentiates such a term more than once --
        ## symengine keeps Derivative(delay(...), v1, v2) unevaluated.
        if (length(x) >= 3 && is.call(x[[2]])) {
          .fun0 <- as.character(x[[2]][[1L]])
          if (any(.fun0 == .rxSEzeroD)) {
            return("0")
          }
          ## fsign(x, y) = abs(x)*sign(y); its first derivative (registered in
          ## rxode2parseD()) is itself locally constant, so orders 2+ are 0.
          if (length(x) > 3 && any(.fun0 == "fsign")) {
            return("0")
          }
        }
        if (length(x) == 3) {
          .fun <- as.character(x[[2]])
          .var <- .rxFromSE(x[[3]])
          if (length(.fun) == 1) {
            if (.fun == "abs0") {
              return(paste0("abs(", .var, ")"))
            }
          }
          ## Convert the differentiated function's arguments from the PARSED
          ## expressions (as.list(x[[2]])[-1]), not as.character(x[[2]])[-1]:
          ## the latter deparses each argument to a whole string, so a nested
          ## symengine name (e.g. THETA_3_ inside sqrt(THETA_3_^2)) is treated as
          ## an atomic value and the start/end-anchored THETA_n_ -> THETA[n]
          ## conversion never fires, leaking the mangled name into the derivative
          ## (e.g. llikNormDmean(DV, y, sqrt(THETA_3_^2))).  Matches the
          ## length(x) > 3 branch below.
          .args <- lapply(as.list(x[[2]])[-1], .rxFromSE)
          .with <- which(.var == .args)
          .errD <- function(force = FALSE) {
            if (!force && .rxSEstate$fromNumDer != 0L) {
              ## Can calculate forward or central
              ## difference instead.
              ## Warn
              if (.rxSEstate$fromNumDer == 1L) {
                ## Forward
                .a1 <- .args
                .fn <- .fun[1]
                .a1[.with] <- paste0("(", .a1[.with], ")+", .rxDelta)
                .a2 <- .args
                return(paste0(
                  "(",
                  .fn,
                  "(",
                  paste0(.a1, collapse = ","),
                  ")-",
                  .fn,
                  "(",
                  paste0(.a2, collapse = ","),
                  "))/",
                  .rxDelta
                ))
              } else if (.rxSEstate$fromNumDer == 2L) {
                ## Central
                .a1 <- .args
                .fn <- .fun[1]
                .a1[.with] <- paste0(.a1[.with], "+", (0.5 * .rxDelta))
                .a2 <- .args
                .a2[.with] <- paste0(.a2[.with], "-", (0.5 * .rxDelta))
                return(paste0(
                  "(",
                  .fn,
                  "(",
                  paste0(.a1, collapse = ","),
                  ")-",
                  .fn,
                  "(",
                  paste0(.a2, collapse = ","),
                  "))/",
                  .rxDelta
                ))
              } else {
                stop("only forward and central differences are supported", call. = FALSE)
              }
            } else {
              stop(sprintf(gettext("cannot figure out the '%s' derivative with respect to '%s'"), .fun[1], .var[1]))
            }
          }
          if (length(.with) != 1) {
            .errD(force = TRUE)
          }
          if (any(.fun[1] == .rxSEzeroD)) {
            return("0")
          }
          .rxD <- rxode2parseD()
          if (exists(.fun[1], envir = .rxD)) {
            .funLst <- get(.fun[1], envir = .rxD)
            if (length(.funLst) < .with) {
              return(.errD())
            }
            .derFun <- .funLst[[.with]]
            if (is.null(.derFun)) {
              return(.errD())
            }
            # the solve ignores the linCmtB() delay argument: a difference in
            # it is identically 0, so an unsupported derivative is an error
            # (so is one of a second-order lag read, whose difference leaves
            # out the recorded amounts)
            if (.fun[1] == "linCmtB" && (.with == 16L || as.numeric(.args[6]) %in% -14:-12)) {
              return(do.call(.derFun, as.list(.args)))
            }
            .ret <- try(do.call(.derFun, as.list(.args)), silent = TRUE)
            if (inherits(.ret, "try-error")) {
              warning(
                "an error occurred looking up the derivative for '",
                .fun[1],
                "' using numerical differences instead"
              )
              return(.errD())
            } else {
              return(.ret)
            }
          } else {
            if (.rxSEstate$fromNumDer == 0L) {
              stop(
                sprintf(gettext("rxode2/symengine does not know how to take a derivative of '%s'"), .fun[1]),
                call. = FALSE
              )
            } else {
              return(.errD())
            }
          }
        } else if (length(x) > 3) {
          ## symengine collapses repeated same-argument differentiation
          ## D(D(fun, v), v)... into Derivative(fun, v, v, ...).  Apply the registered
          ## derivative chain iteratively (e.g. rxTBS -> rxTBSd -> rxTBSd2), carrying the
          ## arguments through the parsed result so each step uses the correct
          ## derivative-argument order; args are converted from symengine to rxode2 syntax
          ## once (first step) and reused as-is thereafter.
          .rxD <- rxode2parseD()
          .fun <- as.character(x[[2]][[1L]])
          .args <- lapply(as.list(x[[2]])[-1], .rxFromSE)
          .vars <- lapply(x[-(1:2)], .rxFromSE)
          ## the differentiated call itself; the chain below overwrites
          ## .fun/.args with each step's result
          .fun0 <- .fun
          .args0 <- .args
          ## Without a derivative rule every order is a difference of the one
          ## below it, with the same step .rxDelta: two of them still agree to
          ## about 1e-5, the third is rounding noise.  Refuse it, by name.
          .rule <- if (exists(.fun0, envir = .rxD)) get(.fun0, envir = .rxD) else list()
          .noRule <- vapply(
            .vars,
            function(.v) {
              .w <- which(.v == unlist(.args))
              length(.w) != 1L || length(.rule) < .w || is.null(.rule[[.w]])
            },
            logical(1)
          )
          if (sum(.noRule) >= 3L) {
            stop(
              sprintf(
                gettext("cannot take a derivative of order %d of '%s': it has no derivative rule, see rxD()"),
                sum(.noRule),
                .fun0
              ),
              call. = FALSE
            )
          }
          .ok <- TRUE
          .res <- NULL
          ## Differentiate an EXPRESSION (in rxode2 syntax) once more, by handing it
          ## back to symengine.  Any registered function INSIDE it comes back as a
          ## single-variable `Derivative(...)`, which this same converter resolves
          ## from `.rxD` -- so the recursion terminates one variable at a time.
          ##
          ## This is what makes SECOND derivatives of a registered function work at
          ## all.  The chaining below only advances while each derivative is itself
          ## a BARE registered call (rxTBS -> rxTBSd -> rxTBSd2, ReLU -> dReLU).
          ## The moment a derivative is a general expression it cannot: `phiU`'s is
          ## a product, `0.3989...*exp(-0.5*q*q)`, so `which(.vars[[2]] ==
          ## unlist(.args))` searched the operands of `*` for the variable, found
          ## nothing, and the whole conversion threw.  That took out every second
          ## derivative built on `phiU`/`gammapDer` -- i.e. the entire declared
          ## non-normal random effect family (`dist(cl) ~ dgamma(...)`), whose
          ## quantile chain is `Q(phiU(z))`, and with it the analytic outer
          ## gradient for any such model (`ui$foceiOuter` returned NULL, and
          ## est="vae" nonMuTheta="grad" silently fell back).
          .numDer <- c("error", "forward", "central")[.rxSEstate$fromNumDer + 1L]
          .derivMore <- function(.txt, .var) {
            ## the nested rxToSE()/rxFromSE() below reset the walk's globals: put them back
            .glob <- .rxSEglobalsSave()
            on.exit(.rxSEglobalsRestore(.glob), add = TRUE)
            ## `rx__sens_<state>_BY_<param>` is the solved form's first-order
            ## sensitivity placeholder (`.rxLinCmtBstateGrad()`): an opaque
            ## symbol carrying no declared dependence on anything.  When the
            ## whole derivative of such an expression comes back as exactly 0
            ## that is not a derivative, it is the dependence never having been
            ## expressed -- the second-order term is fabricated away.  Refuse
            ## only THAT case (checked after the fact, below), so a caller with
            ## an error fallback takes it: nlmixr2est's `.foceiAddHdEta2()` is
            ## wrapped in `tryCatch(..., error =)` for exactly this, and a `0`
            ## gave it an inner Hessian with a literal `*0*` where the linCmt
            ## curvature belongs -- an `ll()` + `linCmt()` FOCEi fit converged
            ## to -22.4 instead of 118.5.  A genuinely non-zero derivative still
            ## converts, which is what keeps the analytic outer gradient and the
            ## mixed linCmt()/ODE models working.
            .hasSolvedSens <- any(grepl("rx__sens_[^ ()*/+-]*_BY_(?!ETA)", .txt, perl = TRUE))
            ## Differentiating a linCmtB() call: its first derivative is written
            ## over the solved states (`central`, `rx__sens_central_BY_p1`, ...),
            ## which carry no visible dependence on the call's arguments.  Spell
            ## them as reads of THAT call (its own, possibly placeholder,
            ## arguments), so the next derivative resolves through `.rxD` to the
            ## second-order reads (rxode2lincmt#17) instead of treating them as
            ## constants.
            .txt <- .rxLinCmtBstatesToReads(.txt, .args0, .fun0)
            ## The variable is converted like the expression: `.vars` came back
            ## through `.rxFromSE`, so an eta reads `ETA[1]`, which is not a
            ## symengine symbol.  (.derivMore's .rxSEglobalsRestore() puts back
            ## the linCmt() context that rxToSE() replaces.)
            .out <- .rxEtaDistD(.txt, .var, .numDer, .rxFromSE.envir$parent)
            if (is.null(.out)) {
              return(NULL)
            }
            if (.hasSolvedSens && identical(gsub("[ ()]", "", .out), "0")) {
              return(NULL)
            }
            .out
          }
          for (.k in seq_along(.vars)) {
            .with <- which(.vars[[.k]] == unlist(.args))
            .step <- NULL
            if (length(.with) == 1 && exists(.fun, envir = .rxD)) {
              .funLst <- get(.fun, envir = .rxD)
              if (length(.funLst) >= .with && !is.null(.funLst[[.with]])) {
                .step <- try(do.call(.funLst[[.with]], as.list(.args)), silent = TRUE)
                if (inherits(.step, "try-error")) .step <- NULL
              }
            }
            if (is.null(.step)) {
              ## Not a bare registered call in this variable.  Differentiate what
              ## we have symbolically instead -- the ORIGINAL function on the first
              ## step, the running expression after that.  Either way the inner
              ## single-variable `Derivative(...)` this produces goes back through
              ## the branch above, which owns the numeric-difference fallback
              ## (`.errD`) for a function with no registered derivative.  That is
              ## what lets a SECOND derivative exist at all for something like
              ## `gammapDera` (d/da of the incomplete gamma), whose own derivative
              ## has no closed form: the multi-variable branch used to just stop,
              ## so the whole conversion failed rather than degrading to a
              ## difference the way one derivative does.
              .src <- if (.k == 1L) {
                try(.rxFromSE(x[[2]]), silent = TRUE)
              } else {
                .res
              }
              if (inherits(.src, "try-error") || is.null(.src)) {
                .ok <- FALSE
                break
              }
              .step <- .derivMore(.src, .vars[[.k]])
              if (is.null(.step)) {
                .ok <- FALSE
                break
              }
            }
            .res <- .step
            .call <- try(str2lang(.res), silent = TRUE)
            if (inherits(.call, "try-error") || !is.call(.call)) {
              ## a bare symbol or number: no further chaining is possible, but the
              ## expression route still is
              .fun <- ""
              .args <- list()
            } else {
              .fun <- as.character(.call[[1L]])
              .args <- lapply(as.list(.call)[-1], function(.z) {
                if (is.character(.z)) .z else paste(deparse(.z), collapse = "")
              })
            }
          }
          if (.ok && !is.null(.res)) {
            return(.rxSEgroupSum(.res))
          }
          stop("'Derivative' conversion only takes one function and one argument", call. = FALSE)
        } else {
          stop("'Derivative' conversion only takes one function and one argument", call. = FALSE)
        }
      } else if (identical(x[[1]], quote(`Subs`))) {
        .fun <- eval(parse(text = paste0("quote(", .rxFromSE(x[[2]]), ")")))
        .what <- .stripP(x[[3]])
        .with <- .stripP(x[[4]])
        .cls <- .rxSubsGroupClass(.with)
        .subs <- function(x) {
          if (identical(x, .what)) {
            return(.with)
          } else if (is.call(x)) {
            .p <- as.character(x[[1]])[1]
            as.call(lapply(seq_along(x), function(.i) {
              if (.i > 1L && identical(x[[.i]], .what) && .rxSubsNeedGroup(.cls, .p, .i, length(x))) {
                call("(", .with)
              } else {
                .subs(x[[.i]])
              }
            }))
          } else if (is.pairlist(x)) {
            as.pairlist(lapply(x, .subs))
          } else {
            return(x)
          }
        }
        .ret <- .subs(.fun)
        .txt <- .rxFromSE(.ret)
        ## the caller splices this into a product or after a sign, so a sum or
        ## a leading minus (like the derivatives of dnorm()) keeps its grouping
        if (
          (is.call(.ret) && as.character(.ret[[1]])[1] %in% c("+", "-")) ||
            startsWith(.txt, "-")
        ) {
          paste0("(", .txt, ")")
        } else {
          .txt
        }
      } else if (any(paste(.ret0[[1]]) == .rxCrossFuns)) {
        return(paste0(paste(.ret0[[1]]), "(", paste(unlist(.ret0[-1]), collapse = ","), ")"))
      } else if (identical(paste(.ret0[[1]]), "ifelse") && length(.ret0) == 4L) {
        # rxPrune() writes if/else as ifelse(); never resolved as an R function
        return(paste0("ifelse(", paste(unlist(.ret0[-1]), collapse = ", "), ")"))
      } else if (any(paste(.ret0[[1]]) == c("max", "min", "clamp"))) {
        .x1 <- as.character(.ret0[[1]])
        .ret <- paste0(.x1, "(")
        .ret0 <- .ret0[-1]
        .ret <- paste0(
          .ret,
          paste(unlist(.ret0), collapse = ","),
          ")"
        )
        return(.ret)
      } else if (
        any(
          paste(.ret0[[1]]) ==
            c(
              "tlast",
              "tfirst",
              "dose",
              "podo",
              "tlast0",
              "tfirst0",
              "first0",
              "dose0",
              "podo0",
              "tad0",
              "tafd0"
            )
        )
      ) {
        if (length(.ret0) == 1L) {
          return(paste0(.ret0[[1]], "()"))
        } else if (length(.ret0) == 2L) {
          if (length(.ret0[[2]]) == 1L) {
            return(paste0(.ret0[[1]], "(", .ret0[[2]], ")"))
          }
        }
        stop(paste0(.ret0[[1]], "() takes 0-1 arguments"))
      } else {
        .fun <- paste(.ret0[[1]])
        .g <- .udfModelGet(.fun, .rxFromSE.envir$parent)
        if (is.null(.g)) {
          stop(sprintf(gettext("'%s' not supported in symengine->rxode2"), .fun), call. = FALSE)
        } else {
          .f <- formals(.g)
          if (any(names(.f) == "...")) {
            stop(
              sprintf(
                gettext(
                  "R user function '%s' has variable number of arguments with'...' and is not supported in rxode2"
                ),
                .fun
              ),
              call. = FALSE
            )
          } else if (length(.ret0) - 1 == length(.f)) {
            .ret <- unlist(.ret0)
            .fun <- .ret[1]
            .args <- .ret[-1]
            return(paste0(.fun, "(", paste(.args, collapse = ", "), ")"))
          } else {
            stop(
              sprintf(
                gettext("user function '%s' requires %d arguments (supplied %d)"),
                .fun,
                length(.f),
                length(.ret0) - 1
              ),
              call. = FALSE
            )
          }
        }
      }
    }
  } else {
    stop("unsupported expression", call. = FALSE)
  }
}

## Cache of the opaque FunctionSymbol closures handed to rxS().  A closure
## depends only on its name, so every symengine environment shares one closure
## per name instead of rxS() building (and R's JIT byte-compiling) a fresh set of
## ~250 of them on every call (#1283).
.rxFunctionCache <- new.env(parent = emptyenv())

## A comparison or logical function of numbers only is its value (0 or 1), so
## `4*(1-(5>1))+3*(5>1)` simplifies to 3 wherever rxS() builds it; an ifelse()
## with a numeric condition is its branch.
.rxSEfoldLogic <- list(
  rxEq = function(a, b) a == b,
  rxNeq = function(a, b) a != b,
  rxGeq = function(a, b) a >= b,
  rxLeq = function(a, b) a <= b,
  rxLt = function(a, b) a < b,
  rxGt = function(a, b) a > b,
  rxAnd = function(a, b) a != 0 && b != 0,
  rxOr = function(a, b) a != 0 || b != 0,
  rxNot = function(a) a == 0
)

## The finite numbers in args (R numbers or symengine Integer, Rational or
## RealDouble), or NULL when any argument is something else
.rxSEconstNum <- function(args) {
  if (!is.list(args)) {
    args <- as.list(args)
  }
  .ret <- numeric(length(args))
  for (.i in seq_along(args)) {
    .a <- args[[.i]]
    if (inherits(.a, "Basic")) {
      if (!(symengine::get_type(.a) %in% c("Integer", "Rational", "RealDouble"))) {
        return(NULL)
      }
      .a <- as.numeric(symengine::evalf(.a))
    }
    if (!is.numeric(.a) || length(.a) != 1L || !is.finite(.a)) {
      return(NULL)
    }
    .ret[.i] <- .a
  }
  .ret
}

## TRUE when two symengine expressions are equal, an Integer and a RealDouble
## counting as equal only when the integer is exact as a double
.rxSEsameValue <- function(b, c) {
  if (isTRUE(b == c)) {
    return(TRUE)
  }
  .t <- c(symengine::get_type(b), symengine::get_type(c))
  if (!setequal(.t, c("Integer", "RealDouble"))) {
    return(FALSE)
  }
  .n <- as.numeric(symengine::evalf(b))
  abs(.n) <= 2^53 && .n == as.numeric(symengine::evalf(c))
}

## An argument as a symengine Basic (an R number converted exactly), or NULL
## for NA/NaN or a non-number
.rxSEexactBasic <- function(x) {
  if (inherits(x, "Basic")) {
    return(if (symengine::get_type(x) == "NaN") NULL else x)
  }
  if (is.numeric(x) && length(x) == 1L && !is.na(x)) {
    return(symengine::S(x))
  }
  NULL
}

## Every opaque FunctionSymbol closure shares one body, written once here and
## byte-compiled when the package is built (the factory is compiled explicitly
## because a closure made by an interpreted factory keeps an interpreted body).
## The name is captured lexically rather than spliced into a fresh body with
## bquote(), which is what made each of these a distinct, separately
## JIT-compiled function at run time.
.rxFunctionMake <- cmpfun(function(name) {
  force(name)
  .fold <- .rxSEfoldLogic[[name]]
  function(...) {
    .args <- unlist(list(...))
    if (length(.args) == 0) {
      .args <- NaN
    }
    if (!is.null(.fold)) {
      .num <- .rxSEconstNum(.args)
      if (!is.null(.num)) {
        return(symengine::S(if (do.call(.fold, as.list(.num))) "1" else "0"))
      }
    } else if (name == "ifelse" && length(.args) == 3L) {
      .args <- as.list(.args)
      .num <- .rxSEconstNum(.args[1L])
      if (!is.null(.num)) {
        .b <- if (.num != 0) .args[[2L]] else .args[[3L]]
        return(if (inherits(.b, "Basic")) .b else symengine::S(as.character(.b)))
      }
      ## Inside a branch its condition is known (1 in `yes`, 0 in `no`), so an
      ## if/else if/else chain rxPrune() writes as nested ifelse() folds (#2002)
      .known <- .rxSEifelseKnown(.args[[1L]])
      if (!is.null(.known)) {
        .args[[2L]] <- .rxSEknow(.args[[2L]], .known, TRUE)
        .args[[3L]] <- .rxSEknow(.args[[3L]], .known, FALSE)
      }
      ## Identical branches: the condition cannot change the result (#2110)
      ## Compare exactly in symengine; a double comparison would equate
      ## distinct large integers or a rational and its rounded value
      .b <- .rxSEexactBasic(.args[[2L]])
      .c <- .rxSEexactBasic(.args[[3L]])
      if (!is.null(.b) && !is.null(.c) && .rxSEsameValue(.b, .c)) {
        return(.b)
      }
    }
    symengine::FunctionSymbol(name, .args)
  }
})

## Every function rxode2 itself knows about is built HERE, when the package is
## built, and restored from the lazy-load database, so no rxS() call -- not even
## the first of a session -- creates or compiles them.  Names registered at run
## time (rxFun()/rxD() user functions) are not known at build time and are built
## on first use by .rxFunction() below.
local({
  for (.f in c(ls(.rxD), .rxSEfunNames)) {
    assign(.f, .rxFunctionMake(.f), envir = .rxFunctionCache)
  }
})

.rxFunction <- function(name) {
  .f <- .rxFunctionCache[[name]]
  if (is.null(.f)) {
    .f <- .rxFunctionMake(name)
    assign(name, .f, envir = .rxFunctionCache)
  }
  .f
}

#' The symengine name a model variable is bound under
#'
#' A model variable called `e`, `E`, `I`, `Catalan`, `GoldenRatio` or
#' `EulerGamma` is bound under `rx_SymPy_Res_<name>` because symengine reads the
#' plain name as the matching constant (`.rxSEreserved`); everything else keeps
#' its name.  Mirrors `symengineRes()` (`src/expm.cpp`).
#'
#' Pass the result to `symengine::D()` rather than the model-side name: `D()`
#' resolves a character to a `Symbol` (so a dotted name such as `eta.cl` is
#' fine), while `symengine::S()` re-parses and reads a reserved name back as
#' the constant -- "Input is not a SYMBOL" (#1359).  A character also keeps
#' `D()`'s `stats::D` fallback working for the non-`Basic` expressions the
#' environment stores for a constant (`f(depot) <- 0.8`).
#'
#' @param name character vector of model variable names
#' @return character vector of symengine names
#' @author Matthew L. Fidler
#' @noRd
.rxSEres <- function(name) {
  .w <- name %in% names(.rxSEreserved)
  if (any(.w)) {
    name[.w] <- paste0("rx_SymPy_Res_", name[.w])
  }
  name
}

#' `symengine::S()` of a text whose variables may have a dot in their name
#'
#' The parser stops at `eta.cl`: a placeholder stands in for each such name, and its `Symbol` is put back afterwards.
#' For the name of one variable use `symengine::Symbol()`.
#'
#' @param txt text of one symengine expression
#' @return symengine expression
#' @author Matthew L. Fidler
#' @noRd
.rxSEparse <- function(txt) {
  # a name starts with a letter, or with dots and then a letter or "_"; one before "(" is a function and stays
  .re <- "(?<![A-Za-z0-9_.])(?:[A-Za-z]|\\.++[A-Za-z_])[A-Za-z0-9_.]*+(?!\\s*\\()"
  .at <- gregexpr(.re, txt, perl = TRUE)
  .names <- regmatches(txt, .at)[[1L]]
  .dots <- unique(.names[grepl(".", .names, fixed = TRUE)])
  # the placeholders must not be names of the text
  .pre <- "rxDotTmp"
  while (grepl(.pre, txt, fixed = TRUE)) {
    .pre <- paste0(.pre, "x")
  }
  .tmp <- paste0(.pre, seq_along(.dots), "x")
  if (length(.dots)) {
    .w <- match(.names, .dots)
    regmatches(txt, .at) <- list(ifelse(is.na(.w), .names, .tmp[.w]))
  }
  .ret <- symengine::S(txt)
  for (.i in seq_along(.dots)) {
    .ret <- symengine::subs(.ret, symengine::Symbol(.tmp[.i]), symengine::Symbol(.dots[.i]))
  }
  .ret
}

#' Rename every reserved name in a parsed model expression to its symengine name
#'
#' `rxFromSE()` renders an expression with model-side names, so re-parsing that
#' text with `symengine::S()` -- or evaluating it in the model environment --
#' reads a variable called `e`, `E`, `I`, ... as the matching constant (#1359).
#' Walk the expression and swap each such symbol for its `rx_SymPy_Res_*` name
#' first; `rxFromSE()` maps them back on the way out.  Function names are left
#' alone (the call head is never one of these).
#'
#' @param e a parsed model expression (`language`)
#' @return `e` with reserved symbols renamed
#' @author Matthew L. Fidler
#' @noRd
.rxSEresLang <- function(e) {
  if (is.name(e)) {
    .n <- as.character(e)
    # the empty symbol (an omitted argument) is a name that as.name() cannot
    # rebuild, so leave it be
    if (!nzchar(.n)) {
      return(e)
    }
    .m <- .rxSEres(.n)
    return(if (identical(.m, .n)) e else as.name(.m))
  }
  if (is.call(e) && length(e) > 1L) {
    for (.i in seq_along(e)[-1L]) {
      e[[.i]] <- .rxSEresLang(e[[.i]])
    }
  }
  e
}

#' The one reserved name that cannot be unshadowed
#'
#' `E` is the symengine spelling of the model language's `M_E` (`.rxSEcnt`), so
#' the environment's `E` has to keep meaning Euler's number: a model may use
#' `M_E` and a variable called `E` in the same expression.  A model variable
#' named `E` is still correct throughout -- it lives at `rx_SymPy_Res_E` and
#' `rxFromSE()` maps it back -- but code differentiating by it must ask for
#' `.rxSEres("E")` rather than reading the plain name.  No other `M_` constant
#' translates to a reserved name, so no other name has this conflict.
#'
#' @noRd
.rxSEnoUnshadow <- "E"

#' Has the model defined a variable of this name (by now)?
#'
#' A model may call a variable `tad`, `dosenum`, ...; after its assignment the
#' bare name reads that variable, not the dose-history function.
#'
#' @param envir symengine environment
#' @param name model variable name
#' @param isEnv is `envir` the model's symengine environment
#' @return `TRUE` or `FALSE`
#' @author Matthew Fidler
#' @noRd
.rxSEisModelVar <- function(envir, name, isEnv) {
  isEnv && is.environment(envir) && exists(name, envir = envir, inherits = FALSE) && !is.function(envir[[name]])
}

#' Assign a symengine variable, unshadowing a constant of the same name
#'
#' [rxS()] binds symengine's constants (`e`, `E`, `I`, `Catalan`,
#' `GoldenRatio`, `EulerGamma`; `.rxSEreserved`) into the model environment,
#' while [rxToSE()] stores a model variable of one of those names under
#' `rx_SymPy_Res_<name>`.  Reading the plain name back therefore gave the
#' constant and `D(expr, name)` errored (#1359).  Every write of a mangled name
#' goes through here so the plain name always points at the same value -- doing
#' it once after the model loads instead would leave the plain name stale as
#' soon as the environment was extended with another [rxToSE()] call.
#' `.rxSEnoUnshadow` is left alone.
#'
#' @param var symengine-side variable name
#' @param value value to store
#' @param envir symengine environment
#' @return `value`, invisibly (`envir` is modified by reference)
#' @author Matthew L. Fidler
#' @noRd
.rxSEassign <- function(var, value, envir) {
  assign(var, value, envir = envir)
  if (substr(var, 1L, 13L) == "rx_SymPy_Res_") {
    .plain <- substring(var, 14L)
    if (any(.plain == names(.rxSEreserved)) && !any(.plain == .rxSEnoUnshadow)) {
      assign(.plain, value, envir = envir)
    }
  }
  invisible(value)
}

## Is the constant assigned to `var` substituted (rxS(doConst = ))?  A character
## doConst names the constants that stay symbolic.
.rxSEdoConst <- function(envir, var) {
  .dc <- envir$..doConst
  if (is.character(.dc)) {
    return(!(var %in% .rxSEres(.dc)))
  }
  isTRUE(.dc)
}

## Is a numeric assignment to `var` substituted?  With a character doConst only
## a variable's first assignment can be a default; a later constant is bound.
.rxSEbindConst <- function(envir, var) {
  if (.rxSEdoConst(envir, var)) {
    return(TRUE)
  }
  if (!is.character(envir$..doConst)) {
    return(FALSE)
  }
  .name <- rxFromSE(var)
  .name %in% names(envir$..lhs0) || any(startsWith(as.character(envir$..lhs), paste0(.name, "=")))
}

#' Load a model into a symengine environment
#'
#' @param x rxode2 object
#' @param doConst Load constants into the environment as well; a character
#'   vector loads every constant except the named ones.
#' @param pkTime When `TRUE`, `time` in statements that do not depend on a
#'   state is loaded as `rx_time_pk`, defined by `rx_time_pk~t` in `..lhs0`,
#'   so it stays separate from the `time` in `d/dt()` after those statements
#'   are inlined; `rxSolve(..., nonmem = TRUE)` then reads it as the record
#'   time.  Only for callers that write `..lhs0` into the model they build.
#' @param linCmtLag When `TRUE`, the modeled delay of a `linCmt()` model is a
#'   trailing, solve-ignored argument of `linCmtB()`, so that its derivatives
#'   with respect to the parameters of the delay exist.  They hold for one
#'   delay per subject: a model that reads them is refused when the delay
#'   depends on time or, while solving, on a covariate that changes within a
#'   subject.  Only the lag is covered: a parameter that is also in `rate()` or
#'   `dur()` of a `linCmt()` dose gets the lag's part of its derivative.
#'   `TRUE` implies `promoteLinSens = TRUE`.
#'   `FALSE` (the default) leaves the delay out; it is right for a
#'   caller that adds the derivative of the delay itself.
#' @param timeSwitch When `TRUE`, a comparison of time with an expression of
#'   the parameters (`t >= exp(ltsw)`) is loaded as a comparison with an
#'   internal variable `rx_tsw_<k>_` holding that expression, so a sensitivity
#'   model can declare it `mtime()` and add the exact jump at the switch (see
#'   `.rxTimeSwitchLines()`).  `"check"` only records such comparisons.  Only
#'   for callers that write those declarations into the model they build.
#' @param bindLagged When `TRUE`, a variable read by `lag()`, `lead()` or
#'   `diff()` is bound to its defining expression (so a derivative through it
#'   is not lost) instead of a bare symbol.  For loads that differentiate the
#'   model; defaults to `pkTime`, which those loads set.
#' @inheritParams rxToSE
#' @return rxode2/symengine environment
#' @author Matthew Fidler
#' @export
#' @family Symbolic tools
#' @examples
#' \donttest{
#' pk <- function() {
#'   model({
#'     d/dt(depot) <- -ka * depot
#'     d/dt(central) <- ka * depot - cl / v * central
#'   })
#' }
#' s <- rxS(pk)
#' # the d/dt() lines as loaded
#' s$..ddt
#' # each derivative is a symengine expression; differentiate it in the env
#' with(s, D(rx__d_dt_central__, ka))
#' }
rxS <- function(
  x,
  doConst = TRUE,
  promoteLinSens = FALSE,
  envir = parent.frame(),
  pkTime = FALSE,
  timeSwitch = FALSE,
  linCmtLag = FALSE,
  bindLagged = isTRUE(pkTime)
) {
  ## a new model, a new translation session (see rxSymEngineCacheReset())
  rxSymEngineCacheReset()
  .udfEnvLocal(envir)
  rxReq("symengine")
  .cnst <- names(.rxSEreserved)
  .env <- new.env(parent = loadNamespace("symengine"))
  # Parse ONCE.  rxParams()/rxState()/rxNorm() each re-run the dparser C parse
  # when handed the model (text or object), so taking them off `x` cost five
  # parses of the same model per rxS() call; handed the already-parsed
  # modelVars they short-circuit and return the same values.
  .env$..mv <- rxModelVars(x)
  # crossTime() sensitivities need frozen copies of the states
  .crossMv <- .rxCrossAugment(.env$..mv)
  if (!is.null(.crossMv)) {
    .env$..mv <- .crossMv
  }
  .mv <- .env$..mv
  # States read by delay() are genuine ODEs (delay(X, T) requires d/dt(X)) even
  # when their name matches the sensitivity convention (rx__sens_<s>_BY_<v>__);
  # their d/dt() must stay in ..ddt.. and not be reclassified as a derivable
  # sensitivity that later passes strip (e.g. nlmixr2est's analytic-cov
  # augmented model supplies delayed sensitivity ODEs directly).
  .env$..delayedStates <- if (isTRUE(.env$..mv$flags[["hasDelay"]] == 1L)) {
    tryCatch(.rxDelayTerms(.env$..mv)$state, error = function(e) character(0))
  } else {
    character(0)
  }
  .env$..jac0 <- NULL
  .env$..jac0.. <- list()
  .env$..ddt <- NULL
  .env$..iniExpr <- NULL
  .env$..ddt.. <- list()
  .env$..sens0 <- NULL
  .env$..sens0.. <- list()
  .env$..lhs <- NULL
  .env$..lhs0 <- NULL
  .env$..lhs0Prior <- NULL
  .env$..doConst <- doConst
  .rxD <- rxode2parseD()
  for (.f in c(ls(.symengineFs()), ls(.rxD), .rxSEfunNames)) {
    assign(.f, .rxFunction(.f), envir = .env)
  }

  for (.v in seq_along(.rxSEreserved)) {
    assign(names(.rxSEreserved)[.v], .rxSEreserved[[.v]], envir = .env)
  }
  if (any(startsWith(rxState(.mv), "rx_crossW"))) {
    assign("crossTime", .rxCrossSE(.rxCrossStates(.mv)), envir = .env)
  }
  .env$..s0 <- symengine::S("0")
  .env$..extraTheta <- list()
  .env$..extraEta <- list()
  .env$..curCall <- character(0)
  .env$..eventVars <- NULL
  .env$..mtimeVars <- NULL
  .env$..mtimeOrd <- character(0)
  .env$..mtimeLines <- character(0)
  .env$..mtimeCmpExpr <- character(0)
  .env$..timeSwitch <- if (identical(timeSwitch, "check")) "check" else isTRUE(timeSwitch)
  .env$..tswOrd <- character(0)
  .env$..tswVal <- list()
  .env$..tswRefuse <- NULL
  .env$polygamma <- function(a, b) {
    ## symengine::subs(symengine::subs(..polygamma, ..a, a), ..b,  b)
    symengine::psigamma(b, a)
  }
  # symengine::beta() takes two symengine objects: a number such as
  # beta(x, 2.5) or lbeta(x, 2.5) (= log(beta(x, 2.5))) otherwise stops
  .env$beta <- function(a, b) {
    symengine::beta(symengine::S(a), symengine::S(b))
  }
  # "tlast"
  .pars <- c(
    rxParams(.mv),
    rxState(.mv),
    "t",
    "time",
    "rx1c",
    "rx__PTR__",
    "mixnum",
    "mixest",
    "mixunif"
  )

  ## default lambda/yj values
  .env$rx_lambda_ <- symengine::S("1")
  .env$rx_yj_ <- symengine::S("2")
  .env$rx_low_ <- symengine::S("0")
  .env$rx_hi_ <- symengine::S("1")
  if (!is.null(.rxSEeqUsr())) {
    sapply(names(.rxSEeqUsr()), function(x) {
      assign(x, .rxFunction(x), envir = .env)
    })
  }
  ## EulerGamma=0.57721566490153286060651209008240243104215933593992
  ## S("I")
  ## S("pi")
  ## S("E")
  ## S("") # EulerGamma
  ## S("Catalan") = 0.915965594177219015054603514932384110774
  ## S("GoldenRatio") = 1+sqrt(5)/2
  ## S("inf")
  ## S("nan")
  sapply(.pars, function(x) {
    if (any(.cnst == x)) {
      # .rxSEassign(): the model declares a variable of this name, so the
      # constant bound above must not shadow it (#1359)
      .rxSEassign(paste0("rx_SymPy_Res_", x), symengine::Symbol(paste0("rx_SymPy_Res_", x)), .env)
    } else {
      .tmp <- rxToSE(x, envir = .env)
      assign(.tmp, symengine::Symbol(.tmp), envir = .env)
      assign(x, symengine::Symbol(x), envir = .env)
    }
  })
  .rxSEstate$promoteLinB <- promoteLinSens || isTRUE(linCmtLag)
  .expr <- eval(parse(text = paste0("quote({", rxNorm(.mv), "})")))
  if (isTRUE(linCmtLag)) {
    .rxSElinCmtLagBind(.expr, .env)
  }
  .pkTime <- FALSE
  if (pkTime && isTRUE(.mv$flags["pkTime"] == 1L)) {
    .expr <- .rxPkTimeExpr(.expr, rxState(.mv))
    .pkTime <- isTRUE(attr(.expr, "pkTime"))
    if (.pkTime) {
      assign("rx_time_pk", symengine::Symbol("rx_time_pk"), envir = .env)
    }
  }
  # variables referenced inside lag()/lead()/diff()/first()/last() must be kept
  # as emitted lhs and bound as symbols (not inlined or dead-code eliminated), so
  # the history function still references a defined variable in the output model
  .env$..laggedVars <- .rxCollectLaggedVars(.expr)
  .env$..laggedAssignN <- .rxCountLaggedAssign(.expr, .env$..laggedVars)
  .env$..laggedAssignSeen <- integer(0)
  .env$..laggedDef <- character(0)
  .env$..bindLagged <- isTRUE(bindLagged)
  .env$..reassignN <- .rxCountReassign(.expr, .env$..laggedVars)
  .env$..reassignSeen <- integer(0)
  .env$..inDdtRhs <- FALSE
  # loads the model into .env by side effect; the returned text is not used
  .rxToSE(.expr, envir = .env)
  # keep its linCmt() system with the environment, so expressions translated
  # back into it later map the linCmt() states (see rxToSE())
  .rxSEkeepLinCmt(.env)
  # an assignment overwritten before it is read is dead (#2126); a caller that
  # re-emits the model statement by statement (character doConst) keeps them
  if (!is.character(doConst)) {
    .env$..lhs <- .rxDropDeadLhs(.env$..lhs)
  }
  if (.pkTime) {
    .env$..lhs0 <- c(c(rx_time_pk = "rx_time_pk~t"), .env$..lhs0)
  }
  class(.env) <- "rxS"
  return(.env)
}

#' Separate the time PK-type statements read
#'
#' With `rxSolve(..., nonmem = TRUE)` a statement that does not depend on a
#' state reads `time` as the record time (rxode2#1429).  Loading a model into
#' symengine inlines those statements into `d/dt()`, so their `time` is
#' written as `rx_time_pk` (defined as `t`), which keeps that meaning wherever
#' it lands.  Mirrors `pkTimeClassify()` in `src/pkTime.h`.
#'
#' @param expr a quoted model, `quote({...})`
#' @param state the model states
#' @return `expr` with `t`/`time` replaced by `rx_time_pk` in PK-type
#'   statements; attribute `pkTime` is `TRUE` when any was replaced
#' @author Matthew Fidler
#' @noRd
.rxPkTimeExpr <- function(expr, state) {
  .stmts <- as.list(expr)[-1]
  .any <- FALSE
  .isAssign <- function(e) {
    is.call(e) && is.name(e[[1]]) && as.character(e[[1]]) %in% c("=", "<-", "~")
  }
  .isBlock <- function(e) {
    is.call(e) && is.name(e[[1]]) && as.character(e[[1]]) %in% c("if", "while", "{")
  }
  .linFns <- c("linCmt", "linCmtA", "linCmtB")
  # variables a statement assigns
  .lhs <- function(e) {
    if (.isAssign(e)) {
      if (is.name(e[[2]])) {
        return(as.character(e[[2]]))
      }
      return(character(0))
    }
    if (.isBlock(e)) {
      return(unique(unlist(lapply(as.list(e)[-1], .lhs))))
    }
    character(0)
  }
  # does a statement depend on a state, given the state-dependent variables?
  .dep <- function(e, dep) {
    if (.isAssign(e)) {
      # d/dt(), indLin(), dosing properties, ...
      if (!is.name(e[[2]])) {
        return(TRUE)
      }
      .rhs <- e[[3]]
      return(any(all.vars(.rhs) %in% dep) || any(all.names(.rhs) %in% .linFns))
    }
    if (.isBlock(e)) {
      if (any(all.vars(e) %in% dep) || any(all.names(e) %in% .linFns)) {
        return(TRUE)
      }
      return(any(vapply(as.list(e)[-1], .dep, logical(1), dep = dep)))
    }
    is.call(e) && any(all.vars(e) %in% dep)
  }
  .depVars <- state
  .isDep <- rep(FALSE, length(.stmts))
  repeat {
    .isDep <- vapply(.stmts, .dep, logical(1), dep = .depVars)
    .new <- unique(c(.depVars, unlist(lapply(.stmts[.isDep], .lhs))))
    if (length(.new) == length(.depVars)) {
      break
    }
    .depVars <- .new
  }
  .sub <- function(e) {
    if (is.name(e)) {
      if (identical(e, quote(t)) || identical(e, quote(time))) {
        .any <<- TRUE
        return(quote(rx_time_pk))
      }
      return(e)
    }
    if (is.call(e)) {
      for (.i in seq_along(e)[-1]) {
        if (!is.null(e[[.i]])) e[[.i]] <- .sub(e[[.i]])
      }
    }
    e
  }
  for (.i in seq_along(.stmts)) {
    .e <- .stmts[[.i]]
    if (.isDep[.i] || !(.isAssign(.e) || .isBlock(.e))) {
      next
    }
    if (.isAssign(.e)) {
      .e[[3]] <- .sub(.e[[3]])
    } else {
      .e <- .sub(.e)
    }
    .stmts[[.i]] <- .e
  }
  .ret <- as.call(c(list(quote(`{`)), .stmts))
  attr(.ret, "pkTime") <- .any
  .ret
}

#' Collect the variables referenced inside history functions (lag/lead/diff/...)
#'
#' Only the RHS of assignments is scanned so the dosing `lag(cmt) <- ...` form
#' (a compartment property, not a history reference) is not collected.
#'
#' @param expr a quoted model (or sub-expression)
#' @return character vector of variable names used as the first argument of a
#'   history function
#' @author Matthew Fidler
#' @noRd
.rxCollectLaggedVars <- function(expr) {
  .acc <- character(0)
  .histFn <- c("lag", "lead", "diff", "first", "last", "lag0", "lead0", "diff0")
  .walk <- function(e) {
    if (is.call(e)) {
      .f <- e[[1]]
      if (
        is.name(.f) &&
          (identical(.f, quote(`<-`)) || identical(.f, quote(`=`)) || identical(.f, quote(`~`)))
      ) {
        # A variable defined directly as a history function (eg
        # rx_arEp <- lag0(rx_arE, 1)) is itself a lagged quantity: keep it
        # symbolic too (not inlined), so downstream differentiation w.r.t. it
        # stays valid (eg the AR(1) exact eta/theta gradient differentiates the
        # whitened likelihood by the previous residual).
        .rhs <- e[[3]]
        if (
          !identical(.f, quote(`~`)) &&
            is.name(e[[2]]) &&
            is.call(.rhs) &&
            is.name(.rhs[[1]]) &&
            as.character(.rhs[[1]]) %in% .histFn
        ) {
          .acc[[length(.acc) + 1L]] <<- as.character(e[[2]])
        }
        # only scan the RHS (skip dosing lag(cmt) on the lhs)
        .walkRhs(e[[3]])
      } else {
        for (.i in seq_along(e)) {
          .walk(e[[.i]])
        }
      }
    }
  }
  .walkRhs <- function(e) {
    if (is.call(e)) {
      .f <- e[[1]]
      if (is.name(.f) && as.character(.f) %in% .histFn && length(e) >= 2L && is.name(e[[2]])) {
        .acc[[length(.acc) + 1L]] <<- as.character(e[[2]])
      }
      for (.i in seq_along(e)[-1]) {
        .walkRhs(e[[.i]])
      }
    }
  }
  .walk(expr)
  unique(.acc)
}

#' Is an expression a call to a history function (lag, lead, diff, ...)?
#'
#' @param e expression
#' @return logical
#' @noRd
.rxIsHistCall <- function(e) {
  is.call(e) &&
    is.name(e[[1]]) &&
    as.character(e[[1]]) %in% c("lag", "lead", "diff", "first", "last", "lag0", "lead0", "diff0")
}

#' Count the assignments (`<-`, `=` and `~`) of each lagged variable assigned
#' more than once
#'
#' @param expr a quoted model
#' @param vars the lagged variables, from `.rxCollectLaggedVars()`
#' @return named integer of assignment counts, only for variables assigned
#'   more than once
#' @author Matthew Fidler
#' @noRd
.rxCountLaggedAssign <- function(expr, vars) {
  .acc <- character(0)
  .walk <- function(e) {
    if (!is.call(e)) {
      return(invisible())
    }
    .f <- e[[1]]
    if (is.name(.f) && (identical(.f, quote(`<-`)) || identical(.f, quote(`=`)) || identical(.f, quote(`~`)))) {
      if (is.name(e[[2]]) && any(as.character(e[[2]]) == vars)) {
        .acc[[length(.acc) + 1L]] <<- as.character(e[[2]])
      }
      return(invisible())
    }
    for (.i in seq_along(e)) {
      .walk(e[[.i]])
    }
  }
  .walk(expr)
  .u <- unique(.acc)
  .n <- vapply(.u, function(v) sum(.acc == v), integer(1), USE.NAMES = FALSE)
  names(.n) <- .u
  .n[.n > 1L]
}

#' Count the assignments of each variable assigned more than once
#'
#' @param expr a quoted model
#' @param exclude variables to skip (the lagged variables, which have their own
#'   snapshots)
#' @return named integer of assignment counts, only for variables assigned
#'   more than once
#' @author Matthew Fidler
#' @noRd
.rxCountReassign <- function(expr, exclude = character(0)) {
  .acc <- character(0)
  .walk <- function(e) {
    if (!is.call(e)) {
      return(invisible())
    }
    .f <- e[[1]]
    if (is.name(.f) && (identical(.f, quote(`<-`)) || identical(.f, quote(`=`)) || identical(.f, quote(`~`)))) {
      if (is.name(e[[2]])) {
        .acc[[length(.acc) + 1L]] <<- as.character(e[[2]])
      }
      return(invisible())
    }
    for (.i in seq_along(e)) {
      .walk(e[[.i]])
    }
  }
  .walk(expr)
  .acc <- .acc[!(.acc %in% exclude)]
  .n <- table(.acc)
  .n <- setNames(as.integer(.n), names(.n))
  .n[.n > 1L]
}

#' Record an assignment of a reassigned variable
#'
#' Binds the snapshot `rx_ddtv<i>_<var>` to the value of the i-th assignment of
#' a variable assigned more than once (all but the last), so a `d/dt()`, which
#' is evaluated after the whole model is loaded, reads the value at its own
#' position (#2144).
#'
#' @param envir the rxS() environment
#' @param lhs the assignment's lhs (only a name is recorded)
#' @param value the value assigned
#' @return nothing, called for its side effects
#' @author Matthew Fidler
#' @noRd
.rxSEreassignSnap <- function(envir, lhs, value) {
  if (!is.name(lhs)) {
    return(invisible())
  }
  .name <- as.character(lhs)
  .n <- envir$..reassignN[.name]
  if (length(.n) != 1L || is.na(.n)) {
    return(invisible())
  }
  .seen <- envir$..reassignSeen
  .i <- if (is.na(.seen[.name])) 1L else .seen[.name] + 1L
  .seen[.name] <- .i
  envir$..reassignSeen <- .seen
  if (.i < .n) {
    assign(paste0("rx_ddtv", .i, "_", .name), value, envir = envir)
  }
  invisible()
}

#' Is the lhs a variable rxS() counted as assigned more than once?
#'
#' @param envir the rxS() environment
#' @param lhs the assignment's lhs
#' @return `TRUE` or `FALSE`
#' @author Matthew Fidler
#' @noRd
.rxSEisReassigned <- function(envir, lhs) {
  if (!is.name(lhs)) {
    return(FALSE)
  }
  .n <- envir$..reassignN[as.character(lhs)]
  length(.n) == 1L && !is.na(.n)
}

#' Is this a constant assignment of a variable reassigned later?
#'
#' With `rxS(doConst = FALSE)` such a constant is bound anyway: the symbol
#' would read the last value, not this one (#2144).
#'
#' @param envir the rxS() environment
#' @param lhs the assignment's lhs
#' @return `TRUE` when the constant is bound
#' @author Matthew Fidler
#' @noRd
.rxSEreassignEarly <- function(envir, lhs) {
  if (!isFALSE(envir$..doConst) || !.rxSEisReassigned(envir, lhs)) {
    return(FALSE)
  }
  .name <- as.character(lhs)
  .n <- envir$..reassignN[.name]
  .i <- envir$..reassignSeen[.name]
  (if (is.na(.i)) 0L else .i) + 1L < .n
}

#' The snapshot a d/dt() reads for a variable reassigned after it
#'
#' @param envir the rxS() environment
#' @param name the variable read
#' @return the snapshot name, or `NULL` to read the variable itself (it is not
#'   reassigned, not yet assigned, or already at its last assignment)
#' @author Matthew Fidler
#' @noRd
.rxSEreassignSnapName <- function(envir, name) {
  .n <- envir$..reassignN[name]
  .i <- envir$..reassignSeen[name]
  if (length(.n) == 1L && !is.na(.n) && length(.i) == 1L && !is.na(.i) && .i < .n) {
    return(paste0("rx_ddtv", .i, "_", name))
  }
  NULL
}

symengineC <- new.env(parent = emptyenv())
symengineC$"**" <- .dslToPow
symengineC$"^" <- .dslToPow

symengineC$S <- function(x) {
  sprintf("%s", x)
}

for (f in names(.rxSEeq)) {
  symengineC[[f]] <- functionOp(f)
}
symengineC$"(" <- unaryOp("(", ")")
for (op in c("+", "-", "*")) {
  symengineC[[op]] <- binaryOp(paste0(" ", op, " "))
}

symengineC[["/"]] <- function(e1, e2) {
  sprintf("%s /( (%s == 0) ? %s : %s)", e1, e2, .Machine$double.eps, e2)
}

unknownCsymengine <- function(op) {
  force(op)
  function(...) {
    stop(sprintf("rxode2 doesn't support '%s' translation for 'Omega' translation", op), call. = FALSE)
  }
}

symengineCEnv <- function(expr) {
  ## Known functions
  calls <- allCalls(expr)
  callList <- setNames(lapply(calls, unknownCsymengine), calls)
  callEnv <- list2env(callList)
  rxSymPyFEnv <- cloneEnv(symengineC, callEnv)
  names <- allNames(expr)
  ## Replace time with t.
  n1 <- names
  n2 <- names
  n2 <- gsub(rex::rex("t", capture(numbers)), "REAL(theta)[\\1]", n2)
  n2 <- gsub(rex::rex("pi"), "M_PI", n2)
  n2 <- gsub(rex::rex("rx_SymPy_Res_"), "", n2)
  n2 <- gsub("None", "NA_REAL", n2)
  w <- n2[n2 == "t"]
  symbol.list <- setNames(as.list(n2), n1)
  symbol.env <- list2env(symbol.list, parent = symengineC)
  return(symbol.env)
}

seC <- function(x) {
  expr <- eval(parse(text = sprintf("quote(%s)", as.character(x))))
  .ret <- eval(expr, symengineCEnv(expr))
}


## nocov end

allNames <- function(x) {
  if (is.atomic(x)) {
    character()
  } else if (is.name(x)) {
    as.character(x)
  } else if (is.call(x) || is.pairlist(x)) {
    children <- lapply(x[-1], allNames)
    unique(unlist(children))
  } else {
    stop("do not know how to handle type ", typeof(x), call. = FALSE)
  }
}

allCalls <- function(x) {
  if (is.atomic(x) || is.name(x)) {
    character()
  } else if (is.call(x)) {
    fname <- as.character(x[[1]])
    children <- lapply(x[-1], allCalls)
    unique(c(fname, unlist(children)))
  } else if (is.pairlist(x)) {
    unique(unlist(lapply(x[-1], allCalls), use.names = FALSE))
  } else {
    stop("do not know how to handle type ", typeof(x), call. = FALSE)
  }
}

cloneEnv <- function(env, parent = parent.env(env)) {
  list2env(as.list(env), parent = parent)
}

.exists2 <- function(x, where) {
  .nc <- try(nchar(x) < 1000, silent = TRUE)
  if (inherits(.nc, "try-error")) {
    .nc <- FALSE
  }
  if (rxIs(.nc, "logical")) {
    .nc <- FALSE
  }
  if (.nc) {
    return(exists(x, where))
  } else {
    return(FALSE)
  }
}

## Start error function DSL
rxErrEnvF <- new.env(parent = emptyenv())
for (op in c(
  "+",
  "-",
  "*",
  "/",
  "^",
  "**",
  "!=",
  "==",
  "&",
  "&&",
  "|",
  "||"
)) {
  op2 <- op
  if (op == "**") {
    op2 <- "^"
  }
  rxErrEnvF[[op]] <- binaryOp(paste0(" ", op2, " "))
}
for (op in c("=", "~", "<-")) {
  rxErrEnvF[[op]] <- binaryOp(" = ")
}
rxErrEnvF$"{" <- function(...) {
  return(sprintf("{\n%s\n}", paste(unlist(list(...)), collapse = "\n")))
}
rxErrEnvF$"(" <- unaryOp("(", ")")
rxErrEnvF$"[" <- function(name, val) {
  n <- toupper(name)
  err <- gettext("rxode2 only supports THETA[#] and ETA[#] numbers")
  if (any(n == c("THETA", "ETA")) && is.numeric(val)) {
    if (round(val) == val && val > 0) {
      if (n == "THETA" && as.numeric(val) <= length(.rxErrEnv$init)) {
        return(sprintf("THETA[%s]", val))
      } else {
        return(sprintf("%s[%s]", n, val))
      }
    } else {
      stop(err)
    }
  } else {
    stop(err)
  }
}

rxErrEnvF$"if" <- function(lg, tr, fl) {
  if (missing(fl)) {
    return(sprintf("if (%s) %s", lg, tr))
  } else {
    return(sprintf("if (%s) %s else %s", lg, tr, fl))
  }
}
## State of the error-model DSL (rxErrEnvF/rxParseErr), carried between the
## handlers that build rx_r_/rx_pred_ while a model is translated.
##
## Was ten namespace variables written with assignInMyNamespace(); the same
## reasoning as .rxSEstate applies, and ?assignInMyNamespace points at an
## environment for exactly this.  Reset by .rxErrEnvInit().
.rxErrEnv <- new.env(parent = emptyenv())
.rxErrEnv$theta <- 1
.rxErrEnv$diag.est <- NULL
.rxErrEnv$ret <- "rx_r_"
.rxErrEnv$init <- NULL
.rxErrEnv$lambda <- NULL
.rxErrEnv$yj <- NULL
.rxErrEnv$combined <- "^2"
.rxErrEnv$hasAdd <- FALSE
.rxErrEnv$hi <- "1"
.rxErrEnv$low <- "0"

.rxErrEnvInit <- function() {
  .rxErrEnv$hasAdd <- FALSE
  .rxErrEnv$theta <- 1
  .rxErrEnv$diag.est <- NULL
  .rxErrEnv$ret <- "rx_r_"
  .rxErrEnv$init <- NULL
  .rxErrEnv$lambda <- NULL
  .rxErrEnv$yj <- NULL
  .rxErrEnv$combined <- "^2"
  .rxErrEnv$hi <- "1"
  .rxErrEnv$low <- "0"
}


rxErrEnvF$lnorm <- function(est) {
  if (.rxErrEnv$ret != "rx_r_") {
    stop("'lnorm' can only be in an error function", call. = FALSE)
  }
  if (!is.null(.rxErrEnv$lambda)) {
    if (.rxErrEnv$lambda != "0" && .rxErrEnv$yj != "0") {
      stop("'lnorm' cannot be used with other data transformations", call. = FALSE)
    }
  }
  if (is.na(est)) {
    .rxErrEnv$lambda <- "0"
    .rxErrEnv$yj <- "0"
    return("")
  } else {
    estN <- suppressWarnings(as.numeric(est))
    .rxErrEnv$hasAdd <- TRUE
    if (is.na(estN)) {
      ret <- (sprintf("(%s)%s", est, .rxErrEnv$combined))
      .rxErrEnv$lambda <- "0"
      .rxErrEnv$yj <- "0"
    } else {
      theta <- sprintf("THETA[%s]", .rxErrEnv$theta)
      est <- estN
      theta.est <- theta
      ret <- (sprintf("(%s)%s", theta.est, .rxErrEnv$combined))
      tmp <- .rxErrEnv$diag.est
      tmp[sprintf("THETA[%s]", .rxErrEnv$theta)] <- as.numeric(est)
      .rxErrEnv$diag.est <- tmp
      .rxErrEnv$theta <- .rxErrEnv$theta + 1
      .rxErrEnv$lambda <- "0"
      .rxErrEnv$yj <- "0"
    }
  }
  return(ret)
}

rxErrEnvF$dlnorm <- rxErrEnvF$lnorm
rxErrEnvF$logn <- rxErrEnvF$lnorm

rxErrEnvF$logitNorm <- function(est, low = "0", hi = "1") {
  if (.rxErrEnv$ret != "rx_r_") {
    stop("'logitNorm' can only be in an error function", call. = FALSE)
  }
  if (!is.null(.rxErrEnv$lambda)) {
    if (.rxErrEnv$yj != "1") {
      if (.rxErrEnv$yj != "4" && .rxErrEnv$yj != "5") {
        stop("'logitNorm' cannot be used with other data transformations", call. = FALSE)
      }
    }
  }
  if (is.na(est)) {
    if (is.null(.rxErrEnv$yj)) {
      .rxErrEnv$yj <- "4"
    } else if (.rxErrEnv$yj == "1") {
      .rxErrEnv$yj <- "5"
    } else {
      .rxErrEnv$yj <- "4"
    }
    .rxErrEnv$hi <- hi
    .rxErrEnv$low <- low
    return("")
  } else {
    estN <- suppressWarnings(as.numeric(est))
    .rxErrEnv$hasAdd <- TRUE
    if (is.na(estN)) {
      ret <- (sprintf("(%s)%s", est, .rxErrEnv$combined))
      .rxErrEnv$lambda <- "0"
      if (is.null(.rxErrEnv$yj)) {
        .rxErrEnv$yj <- "4"
      } else if (.rxErrEnv$yj == "1") {
        .rxErrEnv$yj <- "5"
      } else {
        .rxErrEnv$yj <- "4"
      }
      .rxErrEnv$hi <- hi
      .rxErrEnv$low <- low
    } else {
      theta <- sprintf("THETA[%s]", .rxErrEnv$theta)
      est <- estN
      theta.est <- theta
      ret <- (sprintf("(%s)%s", theta.est, .rxErrEnv$combined))
      tmp <- .rxErrEnv$diag.est
      tmp[sprintf("THETA[%s]", .rxErrEnv$theta)] <- as.numeric(est)
      .rxErrEnv$diag.est <- tmp
      .rxErrEnv$theta <- .rxErrEnv$theta + 1
      .rxErrEnv$lambda <- "0"
      if (is.null(.rxErrEnv$yj)) {
        .rxErrEnv$yj <- "4"
      } else if (.rxErrEnv$yj == "1") {
        .rxErrEnv$yj <- "5"
      } else {
        .rxErrEnv$yj <- "4"
      }
      .rxErrEnv$hi <- hi
      .rxErrEnv$low <- low
    }
  }
  return(ret)
}

rxErrEnvF$probitNorm <- function(est, low = "0", hi = "1") {
  if (.rxErrEnv$ret != "rx_r_") {
    stop("'probitNorm' can only be in an error function", call. = FALSE)
  }
  if (!is.null(.rxErrEnv$lambda)) {
    if (rxErrEenv.yj != "1") {
      if (.rxErrEnv$yj != "6" && .rxErrEnv$yj != "7") {
        print(.rxErrEnv$yj)
        stop("'probitNorm' cannot be used with other data transformations", call. = FALSE)
      }
    }
  }
  if (is.na(est)) {
    if (is.null(.rxErrEnv$yj)) {
      .rxErrEnv$yj <- "6"
    } else if (.rxErrEnv$yj == "1") {
      .rxErrEnv$yj <- "7"
    } else {
      .rxErrEnv$yj <- "6"
    }
    .rxErrEnv$hi <- hi
    .rxErrEnv$low <- low
    return("")
  } else {
    estN <- suppressWarnings(as.numeric(est))
    .rxErrEnv$hasAdd <- TRUE
    if (is.na(estN)) {
      ret <- (sprintf("(%s)%s", est, .rxErrEnv$combined))
      .rxErrEnv$lambda <- "0"
      if (is.null(.rxErrEnv$yj)) {
        .rxErrEnv$yj <- "6"
      } else if (.rxErrEnv$yj == "1") {
        .rxErrEnv$yj <- "7"
      } else {
        .rxErrEnv$yj <- "6"
      }
      .rxErrEnv$hi <- hi
      .rxErrEnv$low <- low
    } else {
      theta <- sprintf("THETA[%s]", .rxErrEnv$theta)
      est <- estN
      theta.est <- theta
      ret <- (sprintf("(%s)%s", theta.est, .rxErrEnv$combined))
      tmp <- .rxErrEnv$diag.est
      tmp[sprintf("THETA[%s]", .rxErrEnv$theta)] <- as.numeric(est)
      .rxErrEnv$diag.est <- tmp
      .rxErrEnv$theta <- .rxErrEnv$theta + 1
      .rxErrEnv$lambda <- "0"
      if (is.null(.rxErrEnv$yj)) {
        .rxErrEnv$yj <- "6"
      } else if (.rxErrEnv$yj == "1") {
        .rxErrEnv$yj <- "7"
      } else {
        .rxErrEnv$yj <- "6"
      }
      .rxErrEnv$hi <- hi
      .rxErrEnv$low <- low
    }
  }
  return(ret)
}

rxErrEnvF$tbs <- function(lambda) {
  if (.rxErrEnv$ret != "rx_r_") {
    stop("'boxCox' can only be in an error function", call. = FALSE)
  }
  if (!is.null(.rxErrEnv$lambda)) {
    if (.rxErrEnv$yj != "0" && .rxErrEnv$lambda != "0" && .rxErrEnv$lambda != "1") {
      stop("'boxCox' cannot be used with other data transformations", call. = FALSE)
    }
  }
  estN <- suppressWarnings(as.numeric(lambda))
  if (is.na(estN)) {
    .rxErrEnv$lambda <- lambda
    .rxErrEnv$yj <- "0"
  } else {
    tmp <- .rxErrEnv$diag.est
    tmp[sprintf("THETA[%s]", .rxErrEnv$theta)] <- estN
    .rxErrEnv$lambda <- sprintf("THETA[%s]", .rxErrEnv$theta)
    .rxErrEnv$diag.est <- tmp
    .rxErrEnv$theta <- .rxErrEnv$theta + 1
    .rxErrEnv$yj <- "0"
  }
  return("0")
}

rxErrEnvF$boxCox <- rxErrEnvF$tbs

rxErrEnvF$tbsYj <- function(lambda) {
  if (.rxErrEnv$ret != "rx_r_") {
    stop("'yeoJohnson' can only be in an error function", call. = FALSE)
  }
  if (!is.null(.rxErrEnv$lambda)) {
    if ((.rxErrEnv$yj != "1" && .rxErrEnv$yj != "4" && .rxErrEnv$yj != "6")) {
      stop("'yeoJohnson' cannot be used with other data transformations", call. = FALSE)
    }
  }
  estN <- suppressWarnings(as.numeric(lambda))
  if (is.na(estN)) {
    .rxErrEnv$lambda <- lambda
    if (is.null(.rxErrEnv$yj)) {
      .rxErrEnv$yj <- "1"
    } else if (.rxErrEnv$yj == "4") {
      .rxErrEnv$yj <- "5"
    } else if (.rxErrEnv$yj == "6") {
      .rxErrEnv$yj <- "7"
    } else {
      .rxErrEnv$yj <- "1"
    }
  } else {
    tmp <- .rxErrEnv$diag.est
    tmp[sprintf("THETA[%s]", .rxErrEnv$theta)] <- estN
    .rxErrEnv$lambda <- sprintf("THETA[%s]", .rxErrEnv$theta)
    .rxErrEnv$diag.est <- tmp
    .rxErrEnv$theta <- .rxErrEnv$theta + 1
    if (is.null(.rxErrEnv$yj)) {
      .rxErrEnv$yj <- "1"
    } else if (.rxErrEnv$yj == "4") {
      .rxErrEnv$yj <- "5"
    } else if (.rxErrEnv$yj == "6") {
      .rxErrEnv$yj <- "7"
    } else {
      .rxErrEnv$yj <- "1"
    }
  }
  return("0")
}

rxErrEnvF$yeoJohnson <- rxErrEnvF$tbsYj

rxErrEnvF$add <- function(est) {
  if (.rxErrEnv$ret != "rx_r_") {
    stop("'add' can only be in an error function", call. = FALSE)
  }
  .rxErrEnv$hasAdd <- TRUE
  estN <- suppressWarnings(as.numeric(est))
  if (is.na(estN)) {
    ret <- (sprintf("(%s)%s", est, .rxErrEnv$combined))
  } else {
    theta <- sprintf("THETA[%s]", .rxErrEnv$theta)
    est <- estN
    theta.est <- theta
    ret <- (sprintf("(%s)%s", theta.est, .rxErrEnv$combined))
    tmp <- .rxErrEnv$diag.est
    tmp[sprintf("THETA[%s]", .rxErrEnv$theta)] <- as.numeric(est)
    .rxErrEnv$diag.est <- tmp
    .rxErrEnv$theta <- .rxErrEnv$theta + 1
  }
  return(ret)
}

rxErrEnvF$norm <- rxErrEnvF$add
rxErrEnvF$dnorm <- rxErrEnvF$add

rxErrEnvF$"for" <- function(...) {
  stop("'for' is not supported", call. = FALSE)
}
rxErrEnvF$`return` <- function(est) {
  if (.rxErrEnv$ret == "") {
    stop("The PK function should not return anything", call. = FALSE)
  }
  .extra <- ""
  force(est)
  if (.rxErrEnv$ret == "rx_r_") {
    .hi <- .rxErrEnv$hi
    .low <- .rxErrEnv$low
    if (is.null(.rxErrEnv$lambda)) {
      .lambda <- "1"
    } else {
      .lambda <- .rxErrEnv$lambda
    }
    if (is.null(.rxErrEnv$yj)) {
      .yj <- "0"
    } else {
      .yj <- .rxErrEnv$yj
    }
    if (.yj == "0" && .lambda == "1") {
      .yj <- "2"
      .lambda <- "1"
    }
    if (.yj == "0" && .lambda == "0") {
      .yj <- "3"
      .lambda <- "0"
    }
    .extra <- sprintf("rx_yj_~%s;\nrx_lambda_~%s;\nrx_hi_~%s\nrx_low_~%s\n", .yj, .lambda, .hi, .low)
  }
  sprintf("%s%s=%s;", .extra, .rxErrEnv$ret, est)
}


rxErrEnvF$`|` <- binaryOp(" | ")
rxErrEnvF$`||` <- binaryOp(" || ")
rxErrEnvF$`&&` <- binaryOp(" && ")
rxErrEnvF$`<=` <- binaryOp(" <= ")
rxErrEnvF$`>=` <- binaryOp(" >= ")
rxErrEnvF$`==` <- binaryOp(" == ")

rxErrEnvF$prop <- function(est) {
  if (.rxErrEnv$ret != "rx_r_") {
    stop("'prop' can only be in an error function")
  }
  estN <- suppressWarnings(as.numeric(est))
  if (is.na(estN)) {
    ret <- (sprintf("(rx_pred_f_)%s * (%s)%s", .rxErrEnv$combined, est, .rxErrEnv$combined))
  } else {
    est <- estN
    ret <- ""
    theta <- sprintf("THETA[%s]", .rxErrEnv$theta)
    theta.est <- theta
    ret <- (sprintf("(rx_pred_f_)%s*(%s)%s", .rxErrEnv$combined, theta.est, .rxErrEnv$combined))
    tmp <- .rxErrEnv$diag.est
    tmp[sprintf("THETA[%s]", .rxErrEnv$theta)] <- as.numeric(est)
    .rxErrEnv$diag.est <- tmp
    .rxErrEnv$theta <- .rxErrEnv$theta + 1
  }
  return(ret)
}

rxErrEnvF$propT <- function(est) {
  if (.rxErrEnv$ret != "rx_r_") {
    stop("'propT' can only be in an error function")
  }
  estN <- suppressWarnings(as.numeric(est))
  if (is.na(estN)) {
    ret <- (sprintf("(rx_pred_)%s * (%s)%s", .rxErrEnv$combined, est, .rxErrEnv$combined))
  } else {
    est <- estN
    ret <- ""
    theta <- sprintf("THETA[%s]", .rxErrEnv$theta)
    theta.est <- theta
    ret <- (sprintf("(rx_pred_)%s*(%s)%s", .rxErrEnv$combined, theta.est, .rxErrEnv$combined))
    tmp <- .rxErrEnv$diag.est
    tmp[sprintf("THETA[%s]", .rxErrEnv$theta)] <- as.numeric(est)
    .rxErrEnv$diag.est <- tmp
    .rxErrEnv$theta <- .rxErrEnv$theta + 1
  }
  return(ret)
}

rxErrEnvF$pow <- function(est, pow) {
  if (.rxErrEnv$ret != "rx_r_") {
    stop("'pow' can only be in an error function", call. = FALSE)
  }
  estN <- suppressWarnings(as.numeric(est))
  if (is.na(estN)) {
    ret <- (sprintf(
      "(rx_pred_f_)^(%s%s) * (%s)%s",
      ifelse(.rxErrEnv$combined == "^2", "2*", ""),
      pow,
      est,
      .rxErrEnv$combined
    ))
  } else {
    est <- estN
    ret <- ""
    theta <- sprintf("THETA[%s]", .rxErrEnv$theta)
    theta2 <- sprintf("THETA[%s]", .rxErrEnv$theta + 1)
    theta.est <- theta
    ret <- (sprintf(
      "(rx_pred_f_)^(%s%s) * (%s)%s",
      ifelse(.rxErrEnv$combined == "^2", "2*", ""),
      theta2,
      theta.est,
      .rxErrEnv$combined
    ))
    tmp <- .rxErrEnv$diag.est
    tmp[sprintf("THETA[%s]", .rxErrEnv$theta)] <- as.numeric(est)
    tmp[sprintf("THETA[%s]", .rxErrEnv$theta + 1)] <- as.numeric(pow)
    .rxErrEnv$diag.est <- tmp
    .rxErrEnv$theta <- .rxErrEnv$theta + 2
  }
  return(ret)
}

rxErrEnvF$powT <- function(est, pow) {
  if (.rxErrEnv$ret != "rx_r_") {
    stop("'powT' can only be in an error function", call. = FALSE)
  }
  estN <- suppressWarnings(as.numeric(est))
  if (is.na(estN)) {
    ret <- (sprintf(
      "(rx_pred_)^(%s%s) * (%s)%s",
      ifelse(.rxErrEnv$combined == "^2", "2*", ""),
      pow,
      est,
      .rxErrEnv$combined
    ))
  } else {
    est <- estN
    ret <- ""
    theta <- sprintf("THETA[%s]", .rxErrEnv$theta)
    theta2 <- sprintf("THETA[%s]", .rxErrEnv$theta + 1)
    theta.est <- theta
    ret <- (sprintf(
      "(rx_pred_)^(%s%s) * (%s)%s",
      ifelse(.rxErrEnv$combined == "^2", "2*", ""),
      theta2,
      theta.est,
      .rxErrEnv$combined
    ))
    tmp <- .rxErrEnv$diag.est
    tmp[sprintf("THETA[%s]", .rxErrEnv$theta)] <- as.numeric(est)
    tmp[sprintf("THETA[%s]", .rxErrEnv$theta + 1)] <- as.numeric(pow)
    .rxErrEnv$diag.est <- tmp
    .rxErrEnv$theta <- .rxErrEnv$theta + 2
  }
  return(ret)
}

.convStr <- function(x) {
  if (is.atomic(x) || is.name(x)) {
    if (is.character(x)) {
      .rxChrToSym(x)
    } else {
      return(x)
    }
  } else if (is.call(x) || is.pairlist(x)) {
    return(as.call(lapply(x, .convStr)))
  } else {
    stop("do not know how to handle type ", typeof(x), call. = FALSE)
  }
}

rxErrEnv <- function(expr) {
  calls <- allCalls(expr)
  callList <- setNames(lapply(calls, functionOp), calls)
  callEnv <- list2env(callList)

  ## Known functions
  rxErrFEnv <- cloneEnv(rxErrEnvF, callEnv)

  ## Symbols
  names <- allNames(expr)
  n1 <- names
  n2 <- names
  n2[n2 == "time"] <- "t"
  if (any(n2 == "err")) {
    stop("use 'return' for errors", call. = FALSE)
  }
  if (any(n2 == "error")) {
    stop("use 'return' for errors", call. = FALSE)
  }
  if (any(n2 == "rx_r")) {
    stop("use 'return' for errors", call. = FALSE)
  }
  ## n2[n2 == "err"] <- "rx_r_";
  ## n2[n2 == "error"] <- "rx_r_";
  ## n2[n2 == "f"] <- "rx_pred_f_";
  symbol.list <- setNames(as.list(n2), n1)
  symbol.env <- list2env(symbol.list, parent = rxErrFEnv)
  return(symbol.env)
}

#' Parse PK function for inclusion in rxode2
#'
#' @param x PK function
#' @inheritParams rxParseErr
#' @return rxode2 transformed text.
#' @author Matthew L. Fidler
#' @keywords internal
#' @export
rxParsePk <- function(x, init = NULL) {
  return(rxParseErr(x, init = init, ret = ""))
}
#' Prepare Pred function for inclusion in rxode2
#'
#' @param x pred function
#' @inheritParams rxParseErr
#' @return rxode2 transformed text.
#' @author Matthew L. Fidler
#' @keywords internal
#' @export
rxParsePred <- function(x, init = NULL, err = NULL, addProp = c("combined2", "combined1")) {
  if (is.null(err)) {
    return(rxParseErr(x, ret = "rx_pred_", init = init, addProp = addProp))
  } else {
    .ini <- attr(err, "ini")
    .errs <- rxExpandIfElse(rxGetModel(err))
    .prd <- rxParseErr(x, ret = "rx_pred_", init = init)
    .prd <- rxExpandIfElse(rxGetModel(.prd))
    if (length(.prd) > 1) {
      if (length(.prd) == length(.errs)) {
        .prd <- .prd[names(.errs)]
        if (any(is.na(.prd))) {
          stop("errors and predictions need to have the same conditions ('if'/'then' statements)", call. = FALSE)
        }
      } else if (length(.errs) != 1) {
        stop("do not know how to handle this error/pred combination", call. = FALSE)
      }
    }
    .ret <- sapply(seq(1, max(length(.errs), length(.prd))), function(en) {
      .e <- .errs[min(length(.errs), en)]
      .p <- .prd[min(length(.prd), en)]
      .reg <- rex::rex("rx_pred_", any_spaces, "=", any_spaces, capture(except_any_of(";\n")), any_of(";\n"))
      if (regexpr(rex::rex("rx_yj_~2;\nrx_lambda_~1;\n"), .e) != -1) {
        .p <- gsub(.reg, "rx_pred_f_~\\1;\nrx_pred_ = \\1", .p)
      } else if (regexpr(rex::rex("rx_yj_~3;\nrx_lambda_~0;\n"), .e) != -1) {
        .p <- gsub(.reg, "rx_pred_f_~\\1;\nrx_pred_ = log(\\1)", .p)
      } else {
        .p <- gsub(.reg, "rx_pred_f_~\\1;\nrx_pred_ = rxTBS(\\1, rx_lambda_, rx_yj_, rx_low_, rx_hi_)", .p)
      }
      return(gsub("rx_r_", sprintf("%s\nrx_r_", .p), .e))
    })
    if (length(.ret) == 1L) {
      .ret <- setNames(.ret, NULL)
      attr(.ret, "ini") <- .ini
      return(.ret)
    } else {
      if (length(.errs) >= length(.prd)) {
        .n <- names(.errs)
      } else {
        .n <- names(.prd)
      }
      .ord <- order(sapply(.n, nchar))
      .n <- .n[.ord]
      .ret <- .ret[.ord]
      .ret <- paste(
        sapply(seq_along(.n), function(x) {
          if (x > 1) {
            if (.n[x] == sprintf("(!%s)", .n[x - 1])) {
              return(sprintf("else {\n%s\n}", .ret[x]))
            }
          }
          return(sprintf("if %s {\n%s\n}", .n[x], .ret[x]))
        }),
        collapse = "\n"
      )
      attr(.ret, "ini") <- .ini
      return(.ret)
    }
  }
}
#' Prepare Error function for inclusion in rxode2
#'
#' @param x error function
#' @param baseTheta Base theta to start numbering add(.) and prop(.) from.
#' @param ret Internal return type.  Should not be changed by the user...
#' @param init Initialization vector
#' @return rxode2 transformed text
#' @keywords internal
#' @author Matthew L. Fidler
#' @export
rxParseErr <- function(x, baseTheta, ret = "rx_r_", init = NULL, addProp = c("combined2", "combined1")) {
  addProp <- match.arg(addProp)
  if (!missing(baseTheta)) {
    .rxErrEnv$theta <- baseTheta
  }
  if (!missing(ret)) {
    .rxErrEnv$ret <- ret
  }
  if (!missing(init)) {
    .rxErrEnv$init <- init
  }
  if (!missing(init)) {
    .rxErrEnv$init <- init
  }
  if (addProp == "combined2") {
    .rxErrEnv$combined <- "^2"
  } else {
    .rxErrEnv$combined <- ""
  }
  if (is(x, "function")) {
    x <- rxAddReturn(x, ret != "")
  }
  if (is(substitute(x), "character")) {
    ret <- eval(parse(text = sprintf("rxode2:::rxParseErr(quote({%s}),addProp=\"%s\")", x, addProp)))
    ret <- substring(ret, 3, nchar(ret) - 2)
    .rxErrEnv$diag.est <- NULL
    .rxErrEnv$theta <- 1
    .rxErrEnv$ret <- "rx_r_"
    .rxErrEnv$init <- NULL
    return(ret)
  } else if (is(substitute(x), "name")) {
    ret <- eval(parse(text = sprintf("rxode2:::rxParseErr(%s, addProp=\"%s\")", deparse1(x), addProp)))
    .rxErrEnv$diag.est <- NULL
    .rxErrEnv$theta <- 1
    .rxErrEnv$ret <- "rx_r_"
    .rxErrEnv$init <- NULL
    return(ret)
  } else {
    ret <- NULL
    if (is(x, "character")) {
      ret <- eval(parse(text = sprintf("rxode2:::rxParseErr(quote({%s}))", paste(x, collapse = "\n"))))
      ret <- substring(ret, 3, nchar(ret) - 2)
    } else {
      x <- .convStr(x)
      ret <- eval(x, rxErrEnv(x))
    }
    attr(ret, "ini") <- .rxErrEnv$diag.est
    .rxErrEnv$diag.est <- NULL
    .rxErrEnv$theta <- 1
    .rxErrEnv$ret <- "rx_r_"
    .rxErrEnv$init <- NULL
    return(ret)
  }
}

rxSimpleExprP <- function(x) {
  if (is.name(x) || is.atomic(x)) {
    return(TRUE)
  } else {
    return(FALSE)
  }
}

#' This function splits a function based on + or - terms
#'
#' It uses the parser and does not disturb terms within other
#' functions.  For example:
#'
#' a*exp(b+c)+d*log(e-f)-g*f
#'
#' would return
#'
#' c("a * exp(b + c)", "d * log(e - f)", "- g * f")
#'
#' @param x Quoted R expression for splitting
#' @param level Internal level of parsing
#' @param mult boolean to split based on * and / expressions instead.
#'     By default this is turned off.
#' @return character vector of the split expressions
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
rxSplitPlusQ <- function(x, level = 0, mult = FALSE) {
  if (is(x, "character") && level == 0) {
    return(eval(parse(text = sprintf("rxSplitPlusQ(quote(%s))", x))))
  }
  if (is.name(x) || is.atomic(x)) {
    if (level == 0) {
      return(paste(deparse1(x), collapse = ""))
    } else {
      return(character())
    }
  } else if (is.call(x)) {
    # Call recurse_call recursively
    if (
      (mult &&
        ((identical(x[[1]], quote(`*`)) ||
          identical(x[[1]], quote(`/`))) &&
          level == 0)) ||
        (!mult &&
          ((identical(x[[1]], quote(`+`)) ||
            identical(x[[1]], quote(`-`))) &&
            level == 0))
    ) {
      if (length(x) == 3) {
        if (identical(x[[1]], quote(`+`))) {
          one <- paste(deparse1(x[[3]]), collapse = "")
        } else if (!mult) {
          one <- paste("-", paste(deparse1(x[[3]]), collapse = ""))
        } else if (identical(x[[1]], quote(`*`))) {
          one <- paste(deparse1(x[[3]]), collapse = "")
        } else if (mult) {
          one <- paste("1/", paste(deparse1(x[[3]]), collapse = ""))
        }
        tmp <- rxSplitPlusQ(x[[2]], level = 0, mult = mult)
        if (length(tmp) > 0) {
          return(c(tmp, one))
        } else {
          tmp <- paste(deparse1(x[[2]]), collapse = "")
          return(c(tmp, one))
        }
      } else {
        ## Unary + or -
        if (identical(x[[1]], quote(`+`))) {
          one <- paste(deparse1(x[[2]]), collapse = "")
        } else {
          one <- paste("-", paste(deparse1(x[[2]]), collapse = ""))
        }
        return(one)
      }
    } else {
      tmp <- unlist(lapply(x, rxSplitPlusQ, level = 1, mult = mult))
      if (level == 0) {
        if (length(tmp) == 0) {
          tmp <- paste(deparse1(x), collapse = "")
        }
      }
      return(tmp)
    }
  } else if (is.pairlist(x)) {
    ## Call recurse_call recursively
    tmp <- unlist(lapply(x, rxSplitPlusQ, level = level, mult = mult))
    if (level == 0) {
      if (length(tmp) == 0) {
        tmp <- paste(deparse1(x), collapse = "")
      }
    }
    return(tmp)
  } else {
    # User supplied incorrect input
    stop("Don't know how to handle type '", typeof(x), "'.", call. = FALSE)
  }
}

## Spellings that only exist between rxToSE() and rxFromSE(): .rxSEeq carries
## their arity so both directions can convert them, but there is no C
## implementation, so the parser must not advertise them -- writing one in a
## model used to generate C that could not compile ("implicit declaration of
## function 'abs0'"), which rxode2 then asked the user to report as a bug.
## abs0() is written abs()/fabs() and polygamma(n, x) is psigamma(x, n).
.rxSEinternalOnly <- c("abs0", "polygamma")

.rxSupportedFunsExtra <- FALSE
.rxSupportedFuns <- function(extra = .rxSupportedFunsExtra) {
  .udfModelPrune()
  .ret <- setdiff(
    c(
      names(.rxSEsingle),
      names(.rxSEdouble),
      names(.rxSEeq),
      "linCmt",
      names(.rxOnly),
      ls(.symengineFs())
    ),
    .rxSEinternalOnly
  )
  if (extra) {
    .ret <- c(
      .ret,
      .rxSEinternalOnly,
      c(
        "linCmtA",
        "linCmtB",
        "rxEq",
        "rxNeq",
        "rxGeq",
        "rxLeq",
        "rxLt",
        "rxGt",
        "rxAnd",
        "rxOr",
        "rxNot",
        "dabs",
        "dabs2",
        "abs0",
        "dabs1",
        "abs1"
      )
    )
  }

  .df <- rxode2parseGetTranslation()
  .w <- which(.df$package %in% c("rxode2", "rxode2ll"))
  .df <- .df[-.w, , drop = FALSE]

  .ret <- c(.ret, .df$rxFun)

  # remove operators
  .ret <- setdiff(.ret, c("==", "!=", ">=", "<=", "<", ">", "&&", "||", "&", "|", "!", "+", "-", "*", "**", "^", "/"))
  .ret
}


#' Get list of supported functions
#'
#' @return list of supported functions in rxode2
#' @examples
#' rxSupportedFuns()
#' @export
#' @family Model definition
rxSupportedFuns <- function() {
  .rxSupportedFuns(FALSE)
}

.rxFunEq <- c(
  # rxPrune() writes if/else as ifelse(); C has it (rxode2_model_shared.h)
  "ifelse" = 3,
  "Rx_pow_di" = 2,
  "Rx_pow" = 2,
  "R_pow_di" = 2,
  "R_pow" = 2,
  "lgamma" = 1,
  "abs" = 1,
  "acos" = 1,
  "acosh" = 1,
  "asin" = 1,
  "asinh" = 1,
  "atan" = 1,
  "atan2" = 2,
  "atanh" = 1,
  "beta" = 2,
  "cos" = 1,
  "cosh" = 1,
  "erf" = 1,
  "erfc" = 1,
  "exp" = 1,
  "log" = 1,
  "sin" = 1,
  "sinh" = 1,
  "sqrt" = 1,
  "tan" = 1,
  "tanh" = 1,
  ## C's math.h library
  "floor" = 1,
  "round" = 1,
  "ceil" = 1,
  "ceiling" = 1,
  "trunc" = 1,
  ## Special R functions
  "bessel_i" = 3,
  "bessel_j" = 2,
  "bessel_k" = 3,
  "bessel_y" = 2,
  "logspace_add" = 2,
  "logspace_sub" = 2,
  "fmax2" = 2,
  "fmin2" = 2,
  "sign" = 1,
  "fsign" = 2,
  "fprec" = 2,
  "fround" = 2,
  ## C's Rf_ftrunc() takes one argument
  "ftrunc" = 1,
  "transit" = NA,
  "gammaq" = 2,
  "gammapDer" = 2,
  "gammapInv" = 2,
  "gammapInva" = 2,
  "gammaqInv" = 2,
  "gammaqInva" = 2,
  "lowergamma" = 2,
  "uppergamma" = 2,
  ## inverse CDFs (and their derivative helpers) for declared non-normal
  ## random effects -- see `rxEtaDistExpand()`
  "phiU" = 1,
  "gammapDera" = 2,
  "ibeta" = 3,
  "ibetaDer" = 3,
  "ibetaInv" = 3,
  "ibetaDera" = 3,
  "ibetaDerb" = 3,
  "studentTDen" = 2,
  "studentTCdf" = 2,
  "studentTCdfDnu" = 2,
  "studentTInv" = 2,
  ## eta shape transforms (src/etaShape.cpp)
  "exprelD" = 2,
  "etaBoxCox" = 2,
  "etaJohnDraper" = 2,
  "etaYeoJohnson" = 2,
  "absPowLog" = 3,
  "etaHeavyTail" = 2,
  "etaLogit" = 3,
  "etaSinhAsinh" = 3,
  "etaTukeyGH" = 3
)

.rxOnly <- c(
  ## Now random number generators
  "rnorm" = NA,
  "rxnorm" = NA,
  "rxbinom" = 2,
  "rbinom" = 2,
  "rxcauchy" = NA,
  "rcauchy" = NA,
  "rchisq" = 1,
  "rxchisq" = 1,
  "rexp" = 1,
  "rxexp" = 1,
  "rbeta" = 2,
  "rxbeta" = 2,
  "rgeom" = 1,
  "rxgeom" = 1,
  "rxpois" = 1,
  "rpois" = 1,
  "rxt" = 1,
  "rt" = 1
)


.rxFun2cNameOrAtomic <- function(x, envir) {
  # see if it is a reserved rxode2 name/function for name clashes
  x <- as.character(x)
  if (!exists("res", envir = envir)) {
    envir$res <- c(
      rxSupportedFuns(),
      rxode2::rxReservedKeywords[, 1],
      strsplit(paste(rxode2::rxReservedKeywords[, 3], collapse = ","), "[,]+")[[1]]
    )
  }
  if (x %in% envir$funs) {
    return(paste0("_qf_", x))
  }
  x
}

.rxFun2cArithmeticOperators <- function(x, envir) {
  if (length(x) == 3) {
    if (identical(x[[1]], quote(`/`))) {
      .x2 <- x[[2]]
      .x3 <- x[[3]]
      ## df(%s)/dy(%s)
      if (
        identical(.x2, quote(`d`)) &&
          identical(.x3[[1]], quote(`dt`))
      ) {
        if (length(.x3[[2]]) == 1) {
          .state <- as.character(.x3[[2]]) # .rxToSE(.x3[[2]], envir = envir)
        } else {
          .state <- .rxFun2c(.x3[[2]], envir = envir)
        }
        stop("d/dt(", .state, ") not supported in functions for translation")
      } else {
        if (length(.x2) == 2 && length(.x3) == 2) {
          if (
            identical(.x2[[1]], quote(`df`)) &&
              identical(.x3[[1]], quote(`dy`))
          ) {
            if (length(.x2[[2]]) == 1) {
              .state <- as.character(.x2[[2]])
            } else {
              .state <- .rxFun2c(.x2[[2]], envir = envir)
            }
            if (length(.x3[[2]]) == 1) {
              .var <- as.character(.x3[[2]])
            } else {
              .var <- .rxFun2c(.x3[[2]], envir = envir)
            }
            stop("df(", .state, ")/dy(", .var, ") statements are not supported in translation", call. = FALSE)
          }
        }
        .ret <- paste0(
          .rxFun2c(.x2, envir = envir),
          as.character(x[[1]]),
          .rxFun2c(.x3, envir = envir)
        )
      }
    } else if (
      identical(x[[1]], quote(`^`)) ||
        identical(x[[1]], quote(`**`))
    ) {
      if (
        is.numeric(x[[3]]) &&
          checkmate::checkIntegerish(x[[3]])
      ) {
        return(paste0("R_pow_di(", .rxFun2c(x[[2]], envir = envir), ",", as.character(x[[3]]), ")"))
      } else {
        return(paste0("R_pow(", .rxFun2c(x[[2]], envir = envir), ",", .rxFun2c(x[[3]], envir = envir), ")"))
      }
    } else {
      .ret <- paste0(
        .rxFun2c(x[[2]], envir = envir),
        as.character(x[[1]]),
        .rxFun2c(x[[3]], envir = envir)
      )
    }
    return(.ret)
  } else {
    ## Unary Operators
    return(paste(
      as.character(x[[1]]),
      .rxFun2c(x[[2]], envir = envir)
    ))
  }
}
.rxFun2cAssignOperators <- function(x, envir = envir) {
  ## if (!envir$isRx && identical(x[[1]], quote(`~`))) {
  ##   stop("formulas or other expressions with '~` are not supported in translation",
  ##        call.=FALSE)
  ## }
  if (as.character(x[[2]]) %in% envir$args) {
    stop("cannot assign argument '", as.character(x[[2]]), "' in functions converted to C", call. = FALSE)
  }
  .lhs <- .rxFun2cNameOrAtomic(x[[2]], envir = envir)
  if (!(.lhs %in% envir$args)) {
    envir$vars <- c(envir$vars, .lhs)
  }
  envir$didAssign <- TRUE
  .pre <- paste0(rep(" ", envir$n), collapse = "")
  if (envir$isRx) {
    paste0(.lhs, " <- ", .rxFun2c(x[[3]], envir = envir), "\n", "rxLastValue <-", .lhs, "\n")
  } else {
    paste0(.pre, "_lastValue = ", .lhs, " = ", .rxFun2c(x[[3]], envir = envir), ";\n")
  }
}

.rxFun2cSquareBracket <- function(x, envir) {
  stop("bracket expressions (ie ret[3]) are not supported in translation", call. = FALSE)
}

.rxFun2cLogic <- function(x, envir) {
  if (identical(x[[1]], quote(`!`))) {
    return(paste0("!(", .rxFun2c(x[[2]], envir = envir), ")"))
  } else if (identical(x[[1]], quote(`&`))) {
    return(paste0(.rxFun2c(x[[2]], envir = envir), " && ", .rxFun2c(x[[3]], envir = envir)))
  } else if (identical(x[[1]], quote(`|`))) {
    return(paste0(.rxFun2c(x[[2]], envir = envir), " || ", .rxFun2c(x[[3]], envir = envir)))
  } else {
    return(paste0(.rxFun2c(x[[2]], envir = envir), " ", as.character(x[[1]]), " ", .rxFun2c(x[[3]], envir = envir)))
  }
}

.rxFun2cIf <- function(x, envir) {
  .logic <- .rxFun2c(x[[2]], envir = envir)
  .pre <- paste0(rep(" ", envir$n), collapse = "")
  .ret <- paste(.pre, "if (", .logic, ") ")
  .ret <- paste0(.ret, .rxFun2c(x[[3]], envir = envir))

  if (length(x) == 3) {
    envir$isExpr <- TRUE
    return(.ret)
  }
  .ret <- sub("else +if", "else if", paste0(.ret, .pre, "else ", .rxFun2c(x[[4]], envir = envir)))
  envir$isExpr <- TRUE
  return(.ret)
}

.rxFun2cCall <- function(x, envir) {
  if (identical(x[[1]], quote(`{`))) {
    .ret <- "{\n"
    envir$n <- envir$n + 2
    .ret <- paste0(
      .ret,
      paste(
        vapply(
          seq_along(x)[-1],
          function(i) {
            .cur <- x[[i]]
            .last <- envir$didAssign
            .expr <- envir$isExpr
            on.exit({
              assign("isExpr", .expr, envir = envir)
              assign("didAssign", .last, envir = envir)
            })
            envir$didAssign <- FALSE
            .cur <- .rxFun2c(.cur, envir = envir)
            if (!envir$didAssign && !envir$isExpr) {
              .pre <- paste0(rep(" ", envir$n), collapse = "")
              if (envir$isRx) {
                return(paste0(.pre, "rxLastValue <- ", .cur, "\n"))
              } else {
                return(paste0(.pre, "_lastValue = ", .cur, ";\n"))
              }
            }
            .cur
          },
          character(1),
          USE.NAMES = FALSE
        ),
        collapse = ""
      )
    )
    envir$n <- envir$n - 2
    .pre <- paste0(rep(" ", envir$n), collapse = "")
    .ret <- paste0(.ret, .pre, "}\n")
    return(.ret)
  } else if (identical(x[[1]], quote(`(`))) {
    return(paste0("(", .rxFun2c(x[[2]], envir = envir), ")"))
  } else if (
    identical(x[[1]], quote(`&`)) ||
      identical(x[[1]], quote(`&&`)) ||
      identical(x[[1]], quote(`==`)) ||
      identical(x[[1]], quote(`||`)) ||
      identical(x[[1]], quote(`|`)) ||
      identical(x[[1]], quote(`>`)) ||
      identical(x[[1]], quote(`<`)) ||
      identical(x[[1]], quote(`<=`)) ||
      identical(x[[1]], quote(`>=`)) ||
      identical(x[[1]], quote(`!=`)) ||
      identical(x[[1]], quote(`!`))
  ) {
    return(.rxFun2cLogic(x, envir = envir))
  } else if (
    identical(x[[1]], quote(`*`)) ||
      identical(x[[1]], quote(`**`)) ||
      identical(x[[1]], quote(`^`)) ||
      identical(x[[1]], quote(`+`)) ||
      identical(x[[1]], quote(`-`)) ||
      identical(x[[1]], quote(`/`))
  ) {
    return(.rxFun2cArithmeticOperators(x, envir = envir))
  } else if (
    identical(x[[1]], quote(`=`)) ||
      identical(x[[1]], quote(`<-`)) ||
      identical(x[[1]], quote(`~`))
  ) {
    return(.rxFun2cAssignOperators(x, envir))
  } else if (identical(x[[1]], quote(`[`))) {
    return(.rxFun2cSquareBracket(x, envir = envir))
  } else if (identical(x[[1]], quote(`if`))) {
    return(.rxFun2cIf(x, envir = envir))
  } else {
    # supported functions
    if (identical(x[[1]], quote(`return`))) {
      envir$hasReturn <- TRUE
      .pre <- paste0(rep(" ", envir$n), collapse = "")
      envir$didAssign <- TRUE
      return(paste0(.pre, "return (", .rxFun2c(x[[2]], envir = envir), ");\n"))
    }
    .ret0 <- lapply(x, .stripP)
    .FunEq <- c(.rxFunEq, .rxSEeqUsr())
    .curName <- paste(.ret0[[1]])
    .nargs <- .FunEq[.curName]
    if (!is.na(.nargs)) {
      if (.nargs == length(.ret0) - 1) {
        return(paste0(
          .curName,
          "(",
          paste(
            vapply(
              seq_along(.ret0)[-1],
              function(i) {
                .rxFun2c(.ret0[[i]], envir = envir)
              },
              character(1),
              USE.NAMES = FALSE
            ),
            collapse = ","
          ),
          ")"
        ))
      }
    }
    stop("cannot translate function '", .curName, "'", call. = FALSE)
  }
}

.rxFun2c <- function(x, envir) {
  if (is.name(x) || is.atomic(x)) {
    return(.rxFun2cNameOrAtomic(x, envir = envir))
  } else if (is.call(x)) {
    return(.rxFun2cCall(x, envir = envir))
  } else {
    stop("unsupported expression", call. = FALSE)
  }
}

#' Calculate derivatives/C code from a R function
#'
#' @param fun Function to convert to C
#'
#' @param name function name to convert to C, implied if needed
#'
#' @param onlyF Only calculate the C for the function, don't calculate the derivatives
#'
#' @return A list with C code and derivative information
#'
#' @keywords internal
#'
#' @noRd
rxFun2c <- function(fun, name, onlyF = FALSE) {
  .env <- new.env(parent = emptyenv())
  .env$vars <- character(0)
  if (!missing(name)) {
    .funName <- name
  } else {
    .funName <- as.character(substitute(fun))
  }
  .f <- formals(fun)
  .env$args <- names(.f)
  .env$n <- 2
  .env$isExpr <- FALSE
  .env$isRx <- FALSE
  .env$hasReturn <- FALSE
  if (any(.env$args == "...")) {
    stop("functions with ... in them are not supported", call. = FALSE)
  }
  .start <- paste0("double ", .funName, "(", paste(paste("double ", .env$args), collapse = ", "), ") {\n")
  # a body without braces is a single statement
  .funBody <- body(fun)
  if (!is.call(.funBody) || !identical(.funBody[[1]], quote(`{`))) {
    .funBody <- as.call(list(quote(`{`), .funBody))
  }
  .body <- as.list(.funBody)
  .body <- paste(
    vapply(
      seq_along(.body)[-1],
      function(i) {
        .extra <- .extra2 <- ""
        .cur <- .body[[i]]
        .env$didAssign <- FALSE
        .cur <- .rxFun2c(.cur, envir = .env)
        if (!.env$didAssign && !.env$isExpr) {
          .pre <- paste0(rep(" ", .env$n), collapse = "")
          if (.env$isRx) {
            return(paste0(.pre, "rxLastValue <- ", .cur, "\n"))
          } else {
            return(paste0(.pre, "_lastValue = ", .cur, ";\n"))
          }
        }
        .env$isExpr <- FALSE
        .cur
      },
      character(1),
      USE.NAMES = FALSE
    ),
    collapse = ""
  )

  .start <- paste0(
    .start,
    paste0("  double ", paste(paste0(c("_lastValue", unique(.env$vars)), "=NA_REAL"), collapse = ","), ";\n")
  )
  .stop <- "  return _lastValue;\n}\n"
  .cCode <- paste0(.start, .body, .stop)
  .ret <- list(name = .funName, args = .env$args, cCode = .cCode)

  if (onlyF) {
    return(.ret)
  }
  if (!.env$hasReturn) {
    # Can calculate derivatives
    # Firs create an rxode2 like model:
    .env <- new.env(parent = emptyenv())
    .env$isRx <- TRUE
    .env$args <- names(.f)
    .env$n <- 2
    .env$isExpr <- FALSE
    .env$hasReturn <- FALSE
    .body <- as.list(.funBody)
    .body <- paste(
      vapply(
        seq_along(.body)[-1],
        function(i) {
          .extra <- .extra2 <- ""
          .cur <- .body[[i]]
          .env$didAssign <- FALSE
          .cur <- .rxFun2c(.cur, envir = .env)
          if (!.env$didAssign && !.env$isExpr) {
            .pre <- paste0(rep(" ", .env$n), collapse = "")
            return(paste0(.pre, "rxLastValue = ", .cur, ";\n"))
          }
          .env$isExpr <- FALSE
          .cur
        },
        character(1),
        USE.NAMES = FALSE
      ),
      collapse = ""
    )
    # take out if/else
    .body <- rxPrune(.body)
    .s <- rxS(.body)
    .lastValue <- .s$rxLastValue
    return(c(
      list(.ret),
      lapply(.env$args, function(v) {
        .v <- symengine::D(.lastValue, .rxSEres(v))
        .v <- paste0(
          "function(",
          paste(.env$args, collapse = ", "),
          ") {\n",
          rxOptExpr(paste0("rxLastValue=", rxFromSE(.v)), msg = paste0("d(", .funName, ")/d(", v, ")")),
          "\nrxLastValue}"
        )
        .v <- eval(str2lang(.v))
        .dName <- paste0("rx_", .funName, "_d_", v)
        .v <- rxFun2c(.v, .dName, onlyF = TRUE)
        .v2 <- paste0(
          "function(",
          paste(.env$args, collapse = ", "),
          "){\n",
          "paste0(\"",
          .dName,
          "(\", ",
          paste(.env$args, collapse = ", \", \", "),
          ", \")\")",
          "}"
        )
        .v2 <- eval(str2lang(.v2))
        c(.v, list(.v2))
      })
    ))
  } else {
    message("function contains return statement; derivatives not calculated")
  }
  return(list(.ret))
}
