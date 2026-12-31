.rxD <- new.env(parent = emptyenv())
## This environment is a derivative table;
## For example:
## Derivative(f(a,b,c), a) = fa()
## Derivative(f(a,b,c), b) = fb()
## Derivative(f(a,b,c), c) = fc()
## Then
##
## .rxD$f <- list(fa(a,b,c), fb(a,b,c), fc(a,b,c))
##
##  fa translates the arguments to the derivative with respect to a
##  fb translates the arguments to the derivative with respect to b
##
## If any of the list is NULL then rxode2 won't know how to take a
## derivative with respect to the argument.
##
## If the list is shorter than the length of the arguments then the
## argument then the derivative of arguments that are not specified
## cannot be taken.

.rxD$atan2 <- list(
  function(y, x) {
    return(paste0("(", x, ")/((", x, ")^2+(", y, ")^2)"))
  },
  function(y, x) {
    return(paste0("-(", y, ")/((", x, ")^2+(", y, ")^2)"))
  }
)

## fsign(x, y) transfers the sign of y onto abs(x); it is locally constant in y,
## and abs(x) times a sign in x.  That sign is written as fsign(1, y) rather than
## sign(y) because y == 0 counts as positive (`(y >= 0) ? fabs(x) : -fabs(x)`),
## where sign(0) is 0.  The other rounding-family functions (floor/ceil/round/
## trunc/sign/fround/fprec/ftrunc) are locally constant in every argument and are
## collapsed to 0 directly in .rxFromSE() (see .rxSElocallyConstant).
.rxD$fsign <- list(
  function(x, y) {
    paste0("sign(", x, ")*fsign(1, ", y, ")")
  },
  function(x, y) {
    "0"
  }
)

.rxD$erfinv <- list(
  function(x) {
    ## http://specialfunctionswiki.org/index.php/Derivative_of_inverse_error_function
    return(paste0("sqrt(pi)/2*exp((erfinv(", x, "))^2)"))
  }
)

# FIXME should be able to be moved to rxode2ll
.rxD$llikNorm <- list(
  NULL,
  function(x, mean, sd) {
    paste0("llikNormDmean(", paste(c(x, mean, sd), collapse = ", "), ")")
  },
  function(x, mean, sd) {
    paste0("llikNormDsd(", paste(c(x, mean, sd), collapse = ", "), ")")
  }
)

.rxD$llikXNorm <- list(
  NULL,
  NULL,
  function(i, x, mean, sd) {
    paste0("llikXNormDmean(", paste(c(i, x, mean, sd), collapse = ", "), ")")
  },
  function(i, x, mean, sd) {
    paste0("llikXNormDsd(", paste(c(i, x, mean, sd), collapse = ", "), ")")
  }
)

.rxD$llikPois <- list(
  function(x, lambda) {
    "0"
  },
  function(x, lambda) {
    paste0("llikPoisDlambda(", paste(c(x, lambda), collapse = ", "), ")")
  }
)

.rxD$llikXPois <- list(
  NULL,
  function(i, x, lambda) {
    "0"
  },
  function(i, x, lambda) {
    paste0("llikXPoisDlambda(", paste(c(i, x, lambda), collapse = ", "), ")")
  }
)

.rxD$llikBinom <- list(
  function(x, size, prob) {
    "0"
  },
  function(x, size, prob) {
    "0"
  },
  function(x, size, prob) {
    paste0("llikBinomDprob(", paste(c(x, size, prob), collapse = ", "), ")")
  }
)

.rxD$llikXBinom <- list(
  NULL,
  function(i, x, size, prob) {
    "0"
  },
  function(i, x, size, prob) {
    "0"
  },
  function(i, x, size, prob) {
    paste0("llikXBinomDprob(", paste(c(i, x, size, prob), collapse = ", "), ")")
  }
)


.rxD$llikNbinom <- list(
  function(x, size, prob) {
    "0"
  },
  function(x, size, prob) {
    "0"
  },
  function(x, size, prob) {
    paste0("llikNbinomDprob(", paste(c(x, size, prob), collapse = ", "), ")")
  }
)

.rxD$llikXNbinom <- list(
  NULL,
  function(i, x, size, prob) {
    "0"
  },
  function(i, x, size, prob) {
    "0"
  },
  function(i, x, size, prob) {
    paste0("llikXNbinomDprob(", paste(c(i, x, size, prob), collapse = ", "), ")")
  }
)

.rxD$llikNbinomMu <- list(
  function(x, size, mu) {
    "0"
  },
  function(x, size, mu) {
    "0"
  },
  function(x, size, mu) {
    paste0("llikNbinomMuDmu(", paste(c(x, size, mu), collapse = ", "), ")")
  }
)

.rxD$llikXNbinomMu <- list(
  NULL,
  function(i, x, size, mu) {
    "0"
  },
  function(i, x, size, mu) {
    "0"
  },
  function(i, x, size, mu) {
    paste0("llikXNbinomMuDmu(", paste(c(i, x, size, mu), collapse = ", "), ")")
  }
)


.rxD$llikXBeta <- list(
  NULL,
  NULL,
  function(i, x, shape1, shape2) {
    paste0("llikXBetaDshape1(", paste(c(i, x, shape1, shape2), collapse = ", "), ")")
  },
  function(i, x, shape1, shape2) {
    paste0("llikXBetaDshape2(", paste(c(i, x, shape1, shape2), collapse = ", "), ")")
  }
)

.rxD$llikBeta <- list(
  NULL,
  function(x, shape1, shape2) {
    paste0("llikBetaDshape1(", paste(c(x, shape1, shape2), collapse = ", "), ")")
  },
  function(x, shape1, shape2) {
    paste0("llikBetaDshape2(", paste(c(x, shape1, shape2), collapse = ", "), ")")
  }
)

.rxD$llikT <- list(
  NULL,
  function(x, df, mean, sd) {
    paste0("llikTDdf(", paste(c(x, df, mean, sd), collapse = ", "), ")")
  },
  function(x, df, mean, sd) {
    paste0("llikTDmean(", paste(c(x, df, mean, sd), collapse = ", "), ")")
  },
  function(x, df, mean, sd) {
    paste0("llikTDsd(", paste(c(x, df, mean, sd), collapse = ", "), ")")
  }
)

.rxD$llikXT <- list(
  NULL,
  NULL,
  function(i, x, df, mean, sd) {
    paste0("llikXTDdf(", paste(c(i, x, df, mean, sd), collapse = ", "), ")")
  },
  function(i, x, df, mean, sd) {
    paste0("llikXTDmean(", paste(c(i, x, df, mean, sd), collapse = ", "), ")")
  },
  function(i, x, df, mean, sd) {
    paste0("llikXTDsd(", paste(c(i, x, df, mean, sd), collapse = ", "), ")")
  }
)

.rxD$llikChisq <- list(
  NULL,
  function(x, nu) {
    paste0("llikChisqDdf(", paste(c(x, nu), collapse = ", "), ")")
  }
)

.rxD$llikXChisq <- list(
  NULL,
  NULL,
  function(i, x, nu) {
    paste0("llikXChisqDdf(", paste(c(i, x, nu), collapse = ", "), ")")
  }
)

.rxD$llikExp <- list(
  NULL,
  function(x, rate) {
    paste0("llikExpDrate(", paste(c(x, rate), collapse = ", "), ")")
  }
)

.rxD$llikXExp <- list(
  NULL,
  NULL,
  function(i, x, rate) {
    paste0("llikXExpDrate(", paste(c(i, x, rate), collapse = ", "), ")")
  }
)

.rxD$llikF <- list(
  NULL,
  function(x, df1, df2) {
    paste0("llikFDdf1(", paste(c(x, df1, df2), collapse = ", "), ")")
  },
  function(x, df1, df2) {
    paste0("llikFDdf2(", paste(c(x, df1, df2), collapse = ", "), ")")
  }
)

.rxD$llikXF <- list(
  NULL,
  NULL,
  function(i, x, df1, df2) {
    paste0("llikXFDdf1(", paste(c(i, x, df1, df2), collapse = ", "), ")")
  },
  function(i, x, df1, df2) {
    paste0("llikXFDdf2(", paste(c(i, x, df1, df2), collapse = ", "), ")")
  }
)


.rxD$llikGeom <- list(
  function(x, p) {
    "0"
  },
  function(x, p) {
    paste0("llikGeomDprob(", paste(c(x, p), collapse = ", "), ")")
  }
)

.rxD$llikXGeom <- list(
  NULL,
  function(i, x, p) {
    "0"
  },
  function(i, x, p) {
    paste0("llikXGeomDprob(", paste(c(i, x, p), collapse = ", "), ")")
  }
)

.rxD$llikUnif <- list(
  NULL,
  function(x, alpha, beta) {
    paste0("llikUnifDalpha(", paste(c(x, alpha, beta), collapse = ", "), ")")
  },
  function(x, alpha, beta) {
    paste0("llikUnifDbeta(", paste(c(x, alpha, beta), collapse = ", "), ")")
  }
)

.rxD$llikXUnif <- list(
  NULL,
  NULL,
  function(i, x, alpha, beta) {
    paste0("llikXUnifDalpha(", paste(c(i, x, alpha, beta), collapse = ", "), ")")
  },
  function(i, x, alpha, beta) {
    paste0("llikXUnifDbeta(", paste(c(i, x, alpha, beta), collapse = ", "), ")")
  }
)

.rxD$llikWeibull <- list(
  NULL,
  function(x, shape, scale) {
    paste0("llikWeibullDshape(", paste(c(x, shape, scale), collapse = ", "), ")")
  },
  function(x, shape, scale) {
    paste0("llikWeibullDscale(", paste(c(x, shape, scale), collapse = ", "), ")")
  }
)

.rxD$llikXWeibull <- list(
  NULL,
  NULL,
  function(i, x, shape, scale) {
    paste0("llikXWeibullDshape(", paste(c(i, x, shape, scale), collapse = ", "), ")")
  },
  function(i, x, shape, scale) {
    paste0("llikXWeibullDscale(", paste(c(i, x, shape, scale), collapse = ", "), ")")
  }
)

.rxD$llikGamma <- list(
  NULL,
  function(x, shape, rate) {
    paste0("llikGammaDshape(", paste(c(x, shape, rate), collapse = ", "), ")")
  },
  function(x, shape, rate) {
    paste0("llikGammaDrate(", paste(c(x, shape, rate), collapse = ", "), ")")
  }
)

.rxD$llikXGamma <- list(
  NULL,
  NULL,
  function(i, x, shape, rate) {
    paste0("llikXGammaDshape(", paste(c(i, x, shape, rate), collapse = ", "), ")")
  },
  function(i, x, shape, rate) {
    paste0("llikXGammaDrate(", paste(c(i, x, shape, rate), collapse = ", "), ")")
  }
)

.rxD$llikCauchy <- list(
  NULL,
  function(x, location, scale) {
    paste0("llikCauchyDlocation(", paste(c(x, location, scale), collapse = ", "), ")")
  },
  function(x, location, scale) {
    paste0("llikCauchyDscale(", paste(c(x, location, scale), collapse = ", "), ")")
  }
)

.rxD$llikXCauchy <- list(
  NULL,
  NULL,
  function(i, x, location, scale) {
    paste0("llikXCauchyDlocation(", paste(c(i, x, location, scale), collapse = ", "), ")")
  },
  function(i, x, location, scale) {
    paste0("llikXCauchyDscale(", paste(c(i, x, location, scale), collapse = ", "), ")")
  }
)

.rxD$llikXGamma <- list(
  NULL,
  NULL,
  function(i, x, shape, rate) {
    paste0("llikXGammaDshape(", paste(c(i, x, shape, rate), collapse = ", "), ")")
  },
  function(i, x, shape, rate) {
    paste0("llikXGammaDrate(", paste(c(i, x, shape, rate), collapse = ", "), ")")
  }
)

## Log densities of the llik*() functions, up to terms free of the arguments
## they are differentiated by.  The registered first derivative of llikExp() is a call
## of llikExpDrate(), a compiled function: without a rule of its own its
## derivative was a finite difference with a fixed absolute step (.errD() in
## .rxFromSE()), wrong for a small parameter.  .rxDllik() writes those rules,
## llikExpDrate() -> -1/rate^2, from the log density; what follows is an
## ordinary expression that symengine differentiates to any order.
##
## The argument names are those of the registered derivatives (llik<F>D<arg>).
.rxLlikDensity <- list(
  Norm = list(c("mean", "sd"), quote(-log(sd) - 0.5 * (x - mean)^2 / sd^2)),
  Pois = list("lambda", quote(x * log(lambda) - lambda)),
  Binom = list("prob", quote(x * log(prob) + (size - x) * log(1 - prob))),
  Nbinom = list(
    "prob",
    quote(lgamma(x + size) - lgamma(size) + size * log(prob) + x * log(1 - prob))
  ),
  NbinomMu = list(
    "mu",
    quote(
      lgamma(x + size) - lgamma(size) + size * log(size) + x * log(mu) - (x + size) * log(size + mu)
    )
  ),
  Beta = list(
    c("shape1", "shape2"),
    quote(
      (shape1 - 1) * log(x) + (shape2 - 1) * log(1 - x) + lgamma(shape1 + shape2) - lgamma(shape1) - lgamma(shape2)
    )
  ),
  T = list(
    c("df", "mean", "sd"),
    quote(
      lgamma((df + 1) / 2) - lgamma(df / 2) + df / 2 * log(df) + df * log(sd) -
        (df + 1) / 2 * log(df * sd^2 + (x - mean)^2)
    )
  ),
  Chisq = list("df", quote((df / 2 - 1) * log(x) - x / 2 - df / 2 * log(2) - lgamma(df / 2))),
  Exp = list("rate", quote(log(rate) - rate * x)),
  F = list(
    c("df1", "df2"),
    quote(
      lgamma((df1 + df2) / 2) - lgamma(df1 / 2) - lgamma(df2 / 2) + df1 / 2 * log(df1) + df2 / 2 * log(df2) +
        (df1 / 2 - 1) * log(x) - (df1 + df2) / 2 * log(df2 + df1 * x)
    )
  ),
  Geom = list("prob", quote(log(prob) + x * log(1 - prob))),
  Unif = list(c("alpha", "beta"), quote(-log(beta - alpha))),
  Weibull = list(
    c("shape", "scale"),
    quote(log(shape) - log(scale) + (shape - 1) * (log(x) - log(scale)) - (x / scale)^shape)
  ),
  Gamma = list(c("shape", "rate"), quote(shape * log(rate) - lgamma(shape) + (shape - 1) * log(x) - rate * x)),
  Cauchy = list(c("location", "scale"), quote(log(scale) - log(scale^2 + (x - location)^2)))
)

## A derivative table entry returning `expr` with its arguments `args`
## parenthesized: function(x, rate) paste0("(-(1/(", rate, ")^2))").  The
## integer arguments `int` are truncated, as the compiled functions do.
.rxDexpr <- function(expr, args, int = character(0)) {
  .txt <- paste(trimws(deparse(expr, width.cutoff = 500L)), collapse = " ")
  .at <- gregexpr(paste0("\\b(", paste(args, collapse = "|"), ")\\b"), .txt, perl = TRUE)
  .piece <- regmatches(.txt, .at, invert = NA)[[1]]
  .paste <- lapply(.piece, function(.p) {
    if (.p %in% args) call("paste0", if (.p %in% int) "trunc(" else "(", as.name(.p), ")") else .p
  })
  .f <- function() NULL
  formals(.f) <- stats::setNames(rep(alist(a = ), length(args)), args)
  body(.f) <- as.call(c(quote(paste0), "(", .paste, ")"))
  environment(.f) <- topenv()
  .f
}

## Register the derivatives of llik<name>D<arg>() and llikX<name>D<arg>(), and
## the first derivatives of llik<name>() that have no compiled function: the
## observation of a continuous density and the size of the negative binomials
.rxDllik <- function(name) {
  .par <- .rxLlikDensity[[name]][[1]]
  .ld <- .rxLlikDensity[[name]][[2]]
  .discrete <- name %in% c("Pois", "Binom", "Nbinom", "NbinomMu", "Geom")
  .size <- if (name %in% c("Binom", "Nbinom", "NbinomMu")) "size"
  .args <- c("x", .size, .par)
  # integer arguments: the observation of a count and the size of the binomial
  .const <- c(if (.discrete) "x", if (name == "Binom") "size")
  .rule <- function(.e, .v) if (.v %in% .const) 0 else stats::D(.e, .v)
  .put <- function(.fun, .lst) {
    .rxD[[paste0("llik", .fun)]] <- lapply(.lst, .rxDexpr, args = .args, int = .const)
    .rxD[[paste0("llikX", .fun)]] <- c(list(NULL), lapply(.lst, .rxDexpr, args = c("i", .args), int = .const))
  }
  for (.p in .par) {
    .put(paste0(name, "D", .p), lapply(.args, .rule, .e = stats::D(.ld, .p)))
  }
  for (.v in setdiff(c("x", .size), .const)) {
    .w <- match(.v, .args)
    .rxD[[paste0("llik", name)]][[.w]] <- .rxDexpr(stats::D(.ld, .v), .args, .const)
    .rxD[[paste0("llikX", name)]][[.w + 1L]] <- .rxDexpr(stats::D(.ld, .v), c("i", .args), .const)
  }
}

for (.n in names(.rxLlikDensity)) {
  .rxDllik(.n)
}
rm(.n)

# end likelihood piece

.rxD$abs0 <- list(function(x) {
  return(paste0("dabs(", x, ")"))
})

.rxD$abs <- list(function(x) {
  return(paste0("dabs(", x, ")"))
})


.rxD$abs1 <- list(function(x) {
  return(paste0("dabs1(", x, ")"))
})

.rxD$dabs1 <- list(function(x) {
  return("0")
})

.rxD$dabs <- list(function(x) {
  return(paste0("dabs2(", x, ")"))
})

.rxD$dabs2 <- list(function(x) {
  return("0")
})


.rxD$rxTBS <- list(
  function(a, lambda, yj, hi, low) {
    paste0("rxTBSd(", a, ",", lambda, ",", yj, ",", hi, ",", low, ")")
  },
  function(a, lambda, yj, hi, low) {
    paste0("rxTBSdL(", a, ",", lambda, ",", yj, ",", hi, ",", low, ")")
  }
)

.rxD$rxTBSd <- list(
  function(a, lambda, yj, hi, low) {
    paste0("rxTBSd2(", a, ",", lambda, ",", yj, ",", hi, ",", low, ")")
  },
  function(a, lambda, yj, hi, low) {
    paste0("rxTBSdLx(", a, ",", lambda, ",", yj, ",", hi, ",", low, ")")
  }
)

.rxD$rxTBSdL <- list(
  function(a, lambda, yj, hi, low) {
    paste0("rxTBSdLx(", a, ",", lambda, ",", yj, ",", hi, ",", low, ")")
  },
  function(a, lambda, yj, hi, low) {
    paste0("rxTBSdL2(", a, ",", lambda, ",", yj, ",", hi, ",", low, ")")
  }
)

.rxD$..k <- 10

.rxD$rxMod <- list(
  # fmod(x, y) = x - y*trunc(x/y)
  # the trunc() doesn't exist at integers; this gives the derivative at non-integer values
  function(a, b) {
    paste0("1")
  },
  function(a, b) {
    paste0("(-trunc((", a, ")/(", b, ")))")
  }
)

## ifelse(cond, yes, no) differentiates like cond*yes + (1-cond)*no; the
## chain rule still multiplies each branch's own derivative.  rxFromSE() moves
## a factor or denominator into the branch (ifelse(c, 1, 0)*d ->
## ifelse(c, d, 0)), so a NaN d of the untaken branch is never multiplied by 0.
.rxD$ifelse <- list(
  function(cond, yes, no) {
    paste0("((", yes, ")-(", no, "))")
  },
  function(cond, yes, no) {
    paste0("ifelse(", cond, ", 1, 0)")
  },
  function(cond, yes, no) {
    paste0("ifelse(", cond, ", 0, 1)")
  }
)

## Approx a==b by
## (1-tanh(k*(a-b))^2) -- a bump centered at a==b
.rxD$rxEq <- list(
  function(a, b) {
    .ab <- paste0("(", a, "-", b, ")")
    return(paste0(
      "(",
      -2 * .rxD$..k,
      "*tanh(",
      .rxD$..k,
      "*",
      .ab,
      ")+",
      2 * .rxD$..k,
      "*tanh(",
      .rxD$..k,
      "*",
      .ab,
      ")^3)"
    ))
  },
  function(a, b) {
    .ab <- paste0("(", a, "-", b, ")")
    return(paste0(
      "(",
      2 * .rxD$..k,
      "*tanh(",
      .rxD$..k,
      "*",
      .ab,
      ")-",
      2 * .rxD$..k,
      "*tanh(",
      .rxD$..k,
      "*",
      .ab,
      ")^3)"
    ))
  }
)

## a!=b is 1-(a==b), so its derivative is minus that of rxEq
.rxD$rxNeq <- list(
  function(a, b) {
    paste0("(-", .rxD$rxEq[[1]](a, b), ")")
  },
  function(a, b) {
    paste0("(-", .rxD$rxEq[[2]](a, b), ")")
  }
)

## Derivative of the inequality operators (>=, <=, <, >): the smooth step
## 1/2 +/- 1/2*tanh(k*(a-b)) differentiates to the nascent-delta bump
## +/- (k/2 - (k/2)*tanh(k*(a-b))^2), which peaks at the boundary a==b and
## integrates to 1.  Do not shift the tanh (earlier versions added
## atanh(2*tol-1), moving the bump to a-b ~ +/-0.46): the forward pass emits
## the hard boolean, which jumps at a==b, so an off-center bump gives .rxSens
## consumers a spurious derivative where the value is constant.  The
## strict/non-strict distinction lives in the hard value, not the derivative.
.rxD$rxGeq <- list(
  function(a, b) {
    .ab <- paste0("(", a, "-", b, ")")
    return(paste0(
      "(",
      .rxD$..k / 2,
      "-",
      .rxD$..k / 2,
      "*tanh(",
      .rxD$..k,
      "*",
      .ab,
      ")^2)"
    ))
  },
  function(a, b) {
    .ab <- paste0("(", a, "-", b, ")")
    return(paste0(
      "(",
      -.rxD$..k / 2,
      "+",
      .rxD$..k / 2,
      "*tanh(",
      .rxD$..k,
      "*",
      .ab,
      ")^2)"
    ))
  }
)

.rxD$rxLeq <- list(
  function(a, b) {
    .ab <- paste0("(", a, "-", b, ")")
    return(paste0(
      "(",
      -.rxD$..k / 2,
      "+",
      .rxD$..k / 2,
      "*tanh(",
      .rxD$..k,
      "*",
      .ab,
      ")^2)"
    ))
  },
  function(a, b) {
    .ab <- paste0("(", a, "-", b, ")")
    return(paste0(
      "(",
      .rxD$..k / 2,
      "-",
      .rxD$..k / 2,
      "*tanh(",
      .rxD$..k,
      "*",
      .ab,
      ")^2)"
    ))
  }
)


.rxD$rxLt <- list(
  function(a, b) {
    .ab <- paste0("(", a, "-", b, ")")
    return(paste0(
      "(",
      -.rxD$..k / 2,
      "+",
      .rxD$..k / 2,
      "*tanh(",
      .rxD$..k,
      "*",
      .ab,
      ")^2)"
    ))
  },
  function(a, b) {
    .ab <- paste0("(", a, "-", b, ")")
    return(paste0(
      "(",
      .rxD$..k / 2,
      "-",
      .rxD$..k / 2,
      "*tanh(",
      .rxD$..k,
      "*",
      .ab,
      ")^2)"
    ))
  }
)


.rxD$rxGt <- list(
  function(a, b) {
    .ab <- paste0("(", a, "-", b, ")")
    return(paste0(
      "(",
      .rxD$..k / 2,
      "-",
      .rxD$..k / 2,
      "*tanh(",
      .rxD$..k,
      "*",
      .ab,
      ")^2)"
    ))
  },
  function(a, b) {
    .ab <- paste0("(", a, "-", b, ")")
    return(paste0(
      "(",
      -.rxD$..k / 2,
      "+",
      .rxD$..k / 2,
      "*tanh(",
      .rxD$..k,
      "*",
      .ab,
      ")^2)"
    ))
  }
)

.rxD$rxAnd <- list(
  function(a, b) {
    ## a*b
    return(b)
  },
  function(a, b) {
    ## a*b
    return(a)
  }
)

.rxD$rxOr <- list(
  function(a, b) {
    ## Using DeMorgan's Theorem
    ## a+b = 1-(1-a)*(1-b)
    return(paste0("(1-(", b, "))"))
  },
  function(a, b) {
    return(paste0("(1-(", a, "))"))
  }
)


.rxD$rxNot <- list(
  function(a) {
    ## 1 - a
    return("(-1)")
  }
)

.rxD$dose <- list(function(a) {
  return("0")
})

.rxD$podo <- list(function(a) {
  return("0")
})
.rxD$podo0 <- .rxD$podo
.rxD$dose0 <- .rxD$dose

.rxD$tlast <- list(function(a) {
  return("0")
})
.rxD$tfirst <- list(function(a) {
  return("0")
})

.rxD$tlast0 <- .rxD$tlast
.rxD$tfirst0 <- .rxD$tfirst
# tad0()/tafd0() stay calls in symengine: t - tlast0() would differ from
# tad0() = 0 before the first dose
.rxD$tad0 <- .rxD$tlast
.rxD$tafd0 <- .rxD$tfirst

.rxD$first <- list(function(a) {
  return("0")
})
.rxD$last <- list(function(a) {
  return("0")
})
.rxD$diff <- list(function(a) {
  return("0")
})
## crossTime(g, dir, m, gW): only gW, g on the states frozen at the crossing
## (see .rxCrossSE()), moves the crossing time: dtau/dp = -(dg/dp)/(dg/dt)
.rxD$crossTime <- list(
  function(g, dir, m, gw) "0",
  function(g, dir, m, gw) "0",
  function(g, dir, m, gw) "0",
  function(g, dir, m, gw) paste0("-1/crossDot(", g, ",", dir, ")")
)
## crossValue(g, dir) is g until the crossing, then 0
.rxD$crossValue <- list(
  function(g, dir = "0") paste0("crossBefore(", g, ",", dir, ")"),
  function(g, dir = "0") "0"
)
.rxD$is.nan <- list(function(a) {
  return("0")
})
.rxD$is.na <- list(function(a) {
  return("0")
})
.rxD$is.finite <- list(function(a) {
  return("0")
})
.rxD$is.infinite <- list(function(a) {
  "0"
})

## lowergamma(a, z) = gamma(a)*gammap(a, z) and uppergamma(a, z) =
## gamma(a)*gammaq(a, z); d/dz is +/- z^(a-1)*exp(-z), in log space since z^(a-1)
## alone can overflow
.rxIncGammaDz <- function(a, z) {
  paste0(
    "ifelse((",
    z,
    ")>0, exp(((",
    a,
    ")-1)*log(",
    z,
    ")-(",
    z,
    ")), ",
    "(",
    z,
    ")^((",
    a,
    ")-1)*exp(-(",
    z,
    ")))"
  )
}
.rxD$lowergamma <- list(
  function(a, z) {
    paste0("(lowergamma(", a, ",", z, ")*digamma(", a, ")+gamma(", a, ")*gammapDera(", a, ",", z, "))")
  },
  function(a, z) {
    .rxIncGammaDz(a, z)
  }
)
.rxD$uppergamma <- list(
  function(a, z) {
    paste0("(uppergamma(", a, ",", z, ")*digamma(", a, ")-gamma(", a, ")*gammapDera(", a, ",", z, "))")
  },
  function(a, z) {
    paste0("(-", .rxIncGammaDz(a, z), ")")
  }
)

.rxD$gammap <- list(
  ## d(P(a, z))/da has no elementary closed form; `gammapDera()` supplies
  ## it (see src/boost.cpp).  It used to be NULL, which did NOT error --
  ## rxode2's symbolic differentiation silently substituted a one sided
  ## finite difference instead, which is exactly the wrong thing in the
  ## tails, where an inverse-CDF eta transform lives.
  function(a, z) {
    paste0("gammapDera(", a, ",", z, ")")
  },
  function(a, z) {
    paste0("gammapDer(", a, ",", z, ")")
  }
)

## Inverse CDFs, differentiated by the inverse function theorem.
##
## For q = Q(p; theta) defined by F(q; theta) = p,
##
##   dq/dp       =  1 / f(q; theta)
##   dq/dtheta_j = -(dF/dtheta_j)(q; theta) / f(q; theta)
##
## The dq/dp rules below are therefore EXACT and elementary -- one over
## the density at the quantile -- and dq/dp is the only derivative the
## inner (eta) problem ever needs, because a declared random effect
## enters as `Q(phiU(eta))` and the chain is
##
##   d(eta.declared)/d(eta.latent) = (1/f(q)) * dnorm(eta.latent)
##
## The shape derivatives use the numerically differentiated dF/dtheta
## helpers, and are only reached by the analytic outer gradient and the
## analytic covariance.

.rxD$gammapInv <- list(
  function(a, p) {
    paste0("-gammapDera(", a, ",gammapInv(", a, ",", p, "))/", "gammapDer(", a, ",gammapInv(", a, ",", p, "))")
  },
  function(a, p) {
    paste0("1/gammapDer(", a, ",gammapInv(", a, ",", p, "))")
  }
)

## gammaq(a, z) = 1 - gammap(a, z), so gammaqInv(a, q) = gammapInv(a, 1-q)
.rxD$gammaq <- list(
  function(a, z) {
    paste0("-gammapDera(", a, ",", z, ")")
  },
  function(a, z) {
    paste0("-gammapDer(", a, ",", z, ")")
  }
)

.rxD$gammaqInv <- list(
  function(a, q) {
    paste0("gammapDera(", a, ",gammaqInv(", a, ",", q, "))/", "gammapDer(", a, ",gammaqInv(", a, ",", q, "))")
  },
  function(a, q) {
    paste0("-1/gammapDer(", a, ",gammaqInv(", a, ",", q, "))")
  }
)

.rxD$ibeta <- list(
  function(a, b, x) paste0("ibetaDera(", a, ",", b, ",", x, ")"),
  function(a, b, x) paste0("ibetaDerb(", a, ",", b, ",", x, ")"),
  function(a, b, x) paste0("ibetaDer(", a, ",", b, ",", x, ")")
)

.rxD$ibetaInv <- list(
  function(a, b, p) {
    paste0(
      "-ibetaDera(",
      a,
      ",",
      b,
      ",ibetaInv(",
      a,
      ",",
      b,
      ",",
      p,
      "))/",
      "ibetaDer(",
      a,
      ",",
      b,
      ",ibetaInv(",
      a,
      ",",
      b,
      ",",
      p,
      "))"
    )
  },
  function(a, b, p) {
    paste0(
      "-ibetaDerb(",
      a,
      ",",
      b,
      ",ibetaInv(",
      a,
      ",",
      b,
      ",",
      p,
      "))/",
      "ibetaDer(",
      a,
      ",",
      b,
      ",ibetaInv(",
      a,
      ",",
      b,
      ",",
      p,
      "))"
    )
  },
  function(a, b, p) {
    paste0("1/ibetaDer(", a, ",", b, ",ibetaInv(", a, ",", b, ",", p, "))")
  }
)

.rxD$studentTCdf <- list(
  function(x, nu) paste0("studentTDen(", x, ",", nu, ")"),
  function(x, nu) paste0("studentTCdfDnu(", x, ",", nu, ")")
)

.rxD$studentTInv <- list(
  function(p, nu) {
    paste0("1/studentTDen(studentTInv(", p, ",", nu, "),", nu, ")")
  },
  function(p, nu) {
    paste0(
      "-studentTCdfDnu(studentTInv(",
      p,
      ",",
      nu,
      "),",
      nu,
      ")/",
      "studentTDen(studentTInv(",
      p,
      ",",
      nu,
      "),",
      nu,
      ")"
    )
  }
)

## Densities.
##
## These are the SECOND derivative of the inverse-CDF chain, and they have
## to be here.  `d(eta)/d(latent)` is `1/density(quantile)`, so FOCEi's
## Laplace inner Hessian -- and any analytic outer gradient -- needs the
## density differentiated in turn.  Without a rule rxode2's symbolic
## differentiation does not error: it substitutes a one sided finite
## difference, and here that difference would be taken OF a function that
## is itself a finite difference, which is how a noisy objective and a
## worse optimum get in.  All three have elementary closed forms.

## gammapDer(a, z) = z^(a-1) exp(-z)/gamma(a)
.rxD$gammapDer <- list(
  function(a, z) {
    paste0("gammapDer(", a, ",", z, ")*(log(", z, ")-digamma(", a, "))")
  },
  function(a, z) {
    paste0("gammapDer(", a, ",", z, ")*((", a, "-1)/(", z, ")-1)")
  }
)

## ibetaDer(a, b, x) = x^(a-1) (1-x)^(b-1)/beta(a, b)
.rxD$ibetaDer <- list(
  function(a, b, x) {
    paste0("ibetaDer(", a, ",", b, ",", x, ")*(log(", x, ")-digamma(", a, ")+digamma((", a, ")+(", b, ")))")
  },
  function(a, b, x) {
    paste0("ibetaDer(", a, ",", b, ",", x, ")*(log(1-(", x, "))-digamma(", b, ")+digamma((", a, ")+(", b, ")))")
  },
  function(a, b, x) {
    paste0("ibetaDer(", a, ",", b, ",", x, ")*((", a, "-1)/(", x, ")-(", b, "-1)/(1-(", x, ")))")
  }
)

.rxD$studentTDen <- list(
  function(x, nu) {
    paste0("-studentTDen(", x, ",", nu, ")*((", nu, ")+1)*(", x, ")/((", nu, ")+(", x, ")*(", x, "))")
  },
  function(x, nu) {
    paste0(
      "studentTDen(",
      x,
      ",",
      nu,
      ")*0.5*(digamma(((",
      nu,
      ")+1)/2)-digamma((",
      nu,
      ")/2)-1/(",
      nu,
      ")-log1p((",
      x,
      ")*(",
      x,
      ")/(",
      nu,
      "))+((",
      nu,
      ")+1)*(",
      x,
      ")*(",
      x,
      ")/((",
      nu,
      ")*((",
      nu,
      ")+(",
      x,
      ")*(",
      x,
      "))))"
    )
  }
)

## The clamp `phiU()` puts on `phi()` is deliberately absent here: it only
## binds beyond |q| ~ 7.9, where dnorm(q) is already below 1e-14, so the
## two agree to within their own accuracy -- and reporting a hard zero
## there would stall the inner optimizer rather than protect it.
.rxD$phiU <- list(
  function(q) {
    paste0("0.3989422804014327*exp(-0.5*(", q, ")*(", q, "))")
  }
)

## Eta shape transforms (src/etaShape.cpp).  exprelD(z, n) is the n-th
## derivative of (exp(z)-1)/z, so every derivative stays finite through a
## shape of 0.  John-Draper's eta derivative is written without sign() so it
## is 1, not 0, at eta = 0.
.rxD$exprelD <- list(
  function(z, n) {
    paste0("exprelD(", z, ",(", n, ")+1)")
  },
  function(z, n) {
    "0"
  }
)

.rxD$etaBoxCox <- list(
  function(eta, lambda) {
    paste0("exp((", lambda, ")*(", eta, "))")
  },
  function(eta, lambda) {
    paste0("(", eta, ")^2*exprelD((", lambda, ")*(", eta, "),1)")
  }
)

.rxD$etaJohnDraper <- list(
  function(eta, lambda) {
    paste0("exp(((", lambda, ")-1)*log1p(abs(", eta, ")))")
  },
  function(eta, lambda) {
    paste0(
      "sign(",
      eta,
      ")*log1p(abs(",
      eta,
      "))^2*exprelD((",
      lambda,
      ")*log1p(abs(",
      eta,
      ")),1)"
    )
  }
)

## Yeo-Johnson: fsign(1, eta) is +1 at eta = 0, and both branches have slope
## 1 there
.rxD$etaYeoJohnson <- list(
  function(eta, lambda) {
    paste0("exp(fsign(1,", eta, ")*((", lambda, ")-1)*log1p(abs(", eta, ")))")
  },
  function(eta, lambda) {
    paste0(
      "log1p(abs(",
      eta,
      "))^2*exprelD((1+fsign(1,",
      eta,
      ")*((",
      lambda,
      ")-1))*log1p(abs(",
      eta,
      ")),1)"
    )
  }
)

.rxD$absPowLog <- list(
  function(x, p, k) {
    paste0(
      "sign(",
      x,
      ")*((",
      p,
      ")*absPowLog(",
      x,
      ",(",
      p,
      ")-1,",
      k,
      ")+(",
      k,
      ")*absPowLog(",
      x,
      ",(",
      p,
      ")-1,(",
      k,
      ")-1))"
    )
  },
  function(x, p, k) {
    paste0("absPowLog(", x, ",", p, ",(", k, ")+1)")
  },
  function(x, p, k) {
    "0"
  }
)

.rxD$etaHeavyTail <- list(
  function(eta, theta) {
    paste0("(1+(", theta, "))*absPowLog(", eta, ",", theta, ",0)")
  },
  function(eta, theta) {
    paste0("(", eta, ")*absPowLog(", eta, ",", theta, ",1)")
  }
)

## Logit: E = etaBoxCox(eta, 1) is expm1(eta) without cancellation
.rxD$etaLogit <- list(
  function(eta, t1, t2) {
    paste0(
      "(",
      t2,
      ")*(",
      t1,
      ")*(1-(",
      t1,
      "))*exp(",
      eta,
      ")/(1+(",
      t1,
      ")*etaBoxCox(",
      eta,
      ",1))^2"
    )
  },
  function(eta, t1, t2) {
    paste0(
      "(",
      t2,
      ")*etaBoxCox(",
      eta,
      ",1)*((1-2*(",
      t1,
      "))-(",
      t1,
      ")^2*etaBoxCox(",
      eta,
      ",1))/(1+(",
      t1,
      ")*etaBoxCox(",
      eta,
      ",1))^2"
    )
  },
  function(eta, t1, t2) {
    paste0(
      "(",
      t1,
      ")*(1-(",
      t1,
      "))*etaBoxCox(",
      eta,
      ",1)/(1+(",
      t1,
      ")*etaBoxCox(",
      eta,
      ",1))"
    )
  }
)

.rxD$etaSinhAsinh <- list(
  function(eta, eps, delta) {
    paste0(
      "cosh((",
      delta,
      ")*asinh(",
      eta,
      ")-(",
      eps,
      "))*(",
      delta,
      ")/sqrt(1+(",
      eta,
      ")^2)"
    )
  },
  function(eta, eps, delta) {
    paste0("(cosh(", eps, ")-cosh((", delta, ")*asinh(", eta, ")-(", eps, ")))")
  },
  function(eta, eps, delta) {
    paste0("cosh((", delta, ")*asinh(", eta, ")-(", eps, "))*asinh(", eta, ")")
  }
)

.rxD$etaTukeyGH <- list(
  function(eta, g, h) {
    paste0(
      "(exp((",
      g,
      ")*(",
      eta,
      "))+etaBoxCox(",
      eta,
      ",",
      g,
      ")*(",
      h,
      ")*(",
      eta,
      "))*exp((",
      h,
      ")*(",
      eta,
      ")^2/2)"
    )
  },
  function(eta, g, h) {
    paste0(
      "(",
      eta,
      ")^2*exprelD((",
      g,
      ")*(",
      eta,
      "),1)*exp((",
      h,
      ")*(",
      eta,
      ")^2/2)"
    )
  },
  function(eta, g, h) {
    paste0(
      "etaBoxCox(",
      eta,
      ",",
      g,
      ")*(",
      eta,
      ")^2/2*exp((",
      h,
      ")*(",
      eta,
      ")^2/2)"
    )
  }
)

.rxD$ReLU <- list(
  function(x) {
    paste0("dReLU(", x, ")")
  }
)

.rxD$dReLU <- list(
  function(x) {
    paste0("0")
  }
)

.rxD$dnorm <- list(
  function(x) {
    paste0("-(", x, ")*dnorm(", x, ")")
  }
)

.rxD$GELU <- list(
  function(x) {
    paste0("dGELU(", x, ")")
  }
)

.rxD$dGELU <- list(
  function(x) {
    paste0("d2GELU(", x, ")")
  }
)

.rxD$d2GELU <- list(
  function(x) {
    paste0("d3GELU(", x, ")")
  }
)

.rxD$d3GELU <- list(
  function(x) {
    paste0("d4GELU(", x, ")")
  }
)

.rxD$ELU <- list(
  function(x, alpha) {
    paste0("dELU(", x, ", ", alpha, ")")
  },
  function(x, alpha) {
    paste0("dELUa(", x, ", ", alpha, ")")
  }
)

.rxD$dELU <- list(
  function(x, alpha) {
    paste0("d2ELU(", x, ", ", alpha, ")")
  },
  function(x, alpha) {
    paste0("d2aELU(", x, ", ", alpha, ")")
  }
)

.rxD$dELUa <- list(
  function(x, alpha) {
    paste0("d2ELUa(", x, ", ", alpha, ")")
  },
  function(x, alpha) {
    paste0("0")
  }
)
.rxD$d2ELUa <- list(
  function(x, alpha) {
    paste0("d2ELUa(", x, ", ", alpha, ")")
  },
  function(x, alpha) {
    paste0("0")
  }
)

.rxD$d2ELU <- list(
  function(x, alpha) {
    paste0("d2ELU(", x, ", ", alpha, ")")
  },
  function(x, alpha) {
    paste0("d2aELU(", x, ", ", alpha, ")")
  }
)

.rxD$d2aELU <- list(
  function(x, alpha) {
    paste0("d2aELU(", x, ", ", alpha, ")")
  },
  function(x, alpha) {
    paste0("0")
  }
)

.rxD$softplus <- list(
  function(x) {
    paste0("dsoftplus(", x, ")")
  }
)

.rxD$dsoftplus <- list(
  function(x) {
    paste0("d2softplus(", x, ")")
  }
)

.rxD$d2softplus <- list(
  function(x) {
    paste0("d3softplus(", x, ")")
  }
)

.rxD$d3softplus <- list(
  function(x) {
    paste0("d4softplus(", x, ")")
  }
)

.rxD$SELU <- list(
  function(x) {
    paste0("dSELU(", x, ")")
  }
)


.rxD$lReLU <- list(
  function(x) {
    paste0("dlReLU(", x, ")")
  }
)

.rxD$dlReLU <- list(
  function(x) {
    paste0("0")
  }
)

.rxD$PReLU <- list(
  function(x, alpha) {
    paste0("dPReLU(", x, ",", alpha, ")")
  },
  function(x, alpha) {
    paste0("dPReLUa(", x, ",", alpha, ")")
  }
)

.rxD$dPReLU <- list(
  function(x, alpha) {
    paste0("0")
  },
  function(x, alpha) {
    paste0("dPReLUa1(", x, ",", alpha, ")")
  }
)

.rxD$dPReLUa <- list(
  function(x, alpha) {
    paste0("dPReLUa1(", x, ",", alpha, ")")
  },
  function(x, alpha) {
    paste0("0")
  }
)

.rxD$dPReLUa1 <- list(
  function(x, alpha) {
    paste0("0")
  },
  function(x, alpha) {
    paste0("0")
  }
)

.rxD$Swish <- list(
  function(x) {
    paste0("dSwish(", x, ")")
  }
)
# Second derivative of a linCmtB() first-order read with respect to the
# full-theta slot t (p1 0, v1 1, p2 2, p3 3, p4 4, p5 5, ka 2*ncmt): a raw
# amount-Jacobian entry (which1 >= m, which2 = -2) becomes the amount Hessian
# read which1 = -20, which2 = row*49 + slot*7 + t; a concentration-gradient
# read (which1 = -2) becomes the concentration Hessian read which1 = -21,
# which2 = slot*7 + t (rxode2lincmt#17).  Third order is not available.
.rxLinCmtBd2 <- function(args, t) {
  .nc <- as.numeric(args[4])
  .oral0 <- as.numeric(args[5])
  .w1 <- as.numeric(args[6])
  .w2 <- as.numeric(args[7])
  .m <- .nc + .oral0
  .n <- 2 * .nc + .oral0
  if (.w1 == -2 && .w2 >= 0) {
    args[6] <- "-21"
    args[7] <- paste(.w2 * 7 + t)
  } else if (.w2 == -2 && .w1 >= .m) {
    .j <- .w1 - .m
    if (.j < .nc * .n) {
      .r <- .oral0 + .j %/% .n
      .s <- .j %% .n
    } else if (.oral0 == 1 && .j == .nc * .n) {
      .r <- 0 # depot row: only its ka entry is carried
      .s <- 2 * .nc
    } else {
      return("0") # past the carried layout: not a state of this model
    }
    args[6] <- "-20"
    args[7] <- paste(.r * 49 + .s * 7 + t)
  } else {
    stop("bad 'linCmtB' derivative (third order is not supported)", call. = FALSE)
  }
  paste0("linCmtB(", paste(args, collapse = ","), ")")
}

.linCmtBgen <- function(i) {
  # Ka isn't handled
  if (i == 9) {
    .which <- 0
  } else if (i == 10) {
    .which <- 1
  } else if (i == 11) {
    .which <- 2
  } else if (i == 12) {
    .which <- 3
  } else if (i == 13) {
    .which <- 4
  } else if (i == 14) {
    .which <- 5
  }
  .fun <- function(...) {}
  body(.fun) <- bquote({
    .args <- unlist(list(...))
    .ncmt <- .args[4] # ncmt
    .args5 <- .args[5] # oral0
    .oral0 <- as.numeric(.args5)
    .args6 <- .args[6] # which1
    .args7 <- .args[7] # which2
    .w <- .(paste(.which))
    .wn <- .(.which)
    .nc <- as.numeric(.ncmt)
    if (.wn + 1 > .nc * 2) {
      return("0")
    }
    .slot <- c("p1", "v1", "p2", "p3", "p4", "p5")[.wn + 1]
    if (.args6 == "-1" && .args7 == "-1") {
      ## Derivative of the linear compartment solution with respect to the
      ## parameter slot: emit the concentration-gradient arithmetic over the
      ## sensitivity STATE columns (direct buffer read; the parser registers
      ## the slot from the symbol reference) when the trans scaling is
      ## covered; otherwise keep the call emission.
      .out <- .rxLinCmtBstateGrad(.slot, .nc, as.numeric(.args[8]), .args)
      if (!is.null(.out)) {
        return(.out)
      }
      .args[6] <- "-2"
      .args[7] <- .w
    } else if (.args7 == "-2") {
      ## Derivative of an amount read: the raw Jacobian entry IS the
      ## sensitivity state (trans-independent) -- read it directly.
      if (as.numeric(.args6) >= .oral0 + .nc) {
        return(.rxLinCmtBd2(.args, .wn))
      }
      .row <- .rxLinCmtBrowName(as.numeric(.args6), .oral0)
      if (.row == "depot") {
        return("0") # depot amounts do not depend on the p/v slots
      }
      return(paste0("rx__sens_", .row, "_BY_", .slot))
    } else {
      return(.rxLinCmtBd2(.args, .wn))
    }
    return(paste0("linCmtB(", paste(.args, collapse = ","), ")"))
  })
  return(.fun)
}

# Compartment index (zero based, depot first when oral) -> state name
.rxLinCmtBrowName <- function(ci, oral0) {
  if (oral0 == 1) {
    c("depot", "central", "peripheral1", "peripheral2")[ci + 1]
  } else {
    c("central", "peripheral1", "peripheral2")[ci + 1]
  }
}

# Concentration-gradient arithmetic over the sensitivity state columns,
# mirroring getJacCp()'s per-trans operation ORDER exactly (so the emitted
# text evaluates bitwise-identically to the linCmtB(-2, slot) read).
# Returns NULL when the trans scaling is not covered (caller keeps the
# call emission).  `slot` is "p1".."p5" or "ka"; theta expression text
# comes from args 9..15 (p1, v1, p2, p3, p4, p5, ka).
.rxLinCmtBstateGrad <- function(slot, nc, trans, args) {
  .sw <- nc * 100 + trans
  .s <- paste0("(rx__sens_central_BY_", slot, ")")
  .t1 <- paste0("(", args[10], ")") # v1 slot expression
  .t3 <- paste0("(", args[12], ")") # p3 slot expression
  .t5 <- paste0("(", args[14], ")") # p5 slot expression
  if (.sw %in% c(101, 102, 111, 201, 202, 203, 204, 205, 301, 302)) {
    # v = v1: dconc/dv1 = -central/(v*v) + J/v; others J/v
    if (slot == "v1") {
      return(paste0("(-(central)/(", .t1, "*", .t1, ")+", .s, "/", .t1, ")"))
    }
    return(paste0("(", .s, "/", .t1, ")"))
  }
  if (.sw == 110) {
    # 1-cmt, v = 1/v1
    if (slot == "v1") {
      return(paste0("((central)+", .s, "*", .t1, ")"))
    }
    return(paste0("(", .s, "*", .t1, ")"))
  }
  if (.sw == 210) {
    # 2-cmt, v = 1/(v1 + p3)
    .m <- paste0("(", .t1, "+", .t3, ")")
    if (slot %in% c("v1", "p3")) {
      return(paste0("((central)+", .s, "*", .m, ")"))
    }
    return(paste0("(", .s, "*", .m, ")"))
  }
  if (.sw == 310) {
    # 3-cmt, v = 1/(v1 + p3 + p5)
    .m <- paste0("(", .t1, "+", .t3, "+", .t5, ")")
    if (slot %in% c("v1", "p3", "p5")) {
      return(paste0("((central)+", .s, "*", .m, ")"))
    }
    return(paste0("(", .s, "*", .m, ")"))
  }
  if (.sw == 211) {
    # 2-cmt, v = 1/(1/v1 + p3)
    .m <- paste0("(1/", .t1, "+", .t3, ")")
    if (slot == "v1") {
      return(paste0("(-(central)/(", .t1, "*", .t1, ")+", .s, "*", .m, ")"))
    }
    if (slot == "p3") {
      return(paste0("((central)+", .s, "*", .m, ")"))
    }
    return(paste0("(", .s, "*", .m, ")"))
  }
  if (.sw == 311) {
    # 3-cmt, v = 1/(1/v1 + p3 + p5)
    .m <- paste0("(1/", .t1, "+", .t3, "+", .t5, ")")
    if (slot == "v1") {
      return(paste0("(-(central)/(", .t1, "*", .t1, ")+", .s, "*", .m, ")"))
    }
    if (slot %in% c("p3", "p5")) {
      return(paste0("((central)+", .s, "*", .m, ")"))
    }
    return(paste0("(", .s, "*", .m, ")"))
  }
  NULL
}

.rxD$linCmtB <- list(
  function(...) {
    # rx__PTR__
    stop("bad 'linCmtB' derivative", call. = FALSE)
  },
  function(...) {
    # t
    stop("bad 'linCmtB' derivative", call. = FALSE)
  },
  function(...) {
    # linCmt
    stop("bad 'linCmtB' derivative", call. = FALSE)
  },
  function(...) {
    # ncmt
    stop("bad 'linCmtB' derivative", call. = FALSE)
  },
  function(...) {
    # oral0
    stop("bad 'linCmtB' derivative", call. = FALSE)
  },
  function(...) {
    # which1
    stop("bad 'linCmtB' derivative", call. = FALSE)
  },
  function(...) {
    # which2
    stop("bad 'linCmtB' derivative", call. = FALSE)
  },
  function(...) {
    # trans
    stop("bad 'linCmtB' derivative", call. = FALSE)
  },
  .linCmtBgen(9), # p1
  .linCmtBgen(10), # v1
  .linCmtBgen(11), # p2
  .linCmtBgen(12), # p3
  .linCmtBgen(13), # p4
  .linCmtBgen(14), # p5
  function(...) {
    # ka
    .args <- unlist(list(...))
    .ncmt <- .args[4] # ncmt
    .nc <- as.numeric(.ncmt)
    .args5 <- .args[5] # oral0
    .oral0 <- as.numeric(.args5)
    if (.args5 != "1") {
      return("0")
    }
    .args6 <- .args[6]
    .args7 <- .args[7]
    .which <- "2"
    if (.ncmt == 3) {
      .which <- "6"
    } else if (.ncmt == 2) {
      .which <- "4"
    }
    if (.args6 == "-1" && .args7 == "-1") {
      ## This is the derivative of the linear compartment solution
      # Return the gradient with respect to ka via the state columns when
      # the trans scaling is covered; otherwise keep the call emission.
      .out <- .rxLinCmtBstateGrad("ka", .nc, as.numeric(.args[8]), .args)
      if (!is.null(.out)) {
        return(.out)
      }
      .args[6] <- "-2"
      .args[7] <- .which
    } else if (.args7 == "-2") {
      ## Derivative of an amount read with respect to ka: the raw Jacobian
      ## entry IS the sensitivity state (trans-independent).
      if (as.numeric(.args6) >= .oral0 + .nc) {
        return(.rxLinCmtBd2(.args, 2 * .nc))
      }
      .row <- .rxLinCmtBrowName(as.numeric(.args6), .oral0)
      return(paste0("rx__sens_", .row, "_BY_ka"))
    } else {
      return(.rxLinCmtBd2(.args, 2 * .nc))
    }
    return(paste0("linCmtB(", paste(.args, collapse = ","), ")"))
  }
  # linCmtB(rx__PTR__, t, linCmt, ncmt, oral0, which1, which2 ,trans,
  #         p1, v1, p2, p3, p4, p5, ka)
)


# When which1 & which2 are -1 then the function is the linear compartment solution
#
# When which2 = -2, the function is the amount in each of the saved compartments and which1
# represents the amount in the compartment (zero indexed)
#
# When which1 = -2, the function returns the gradient of the linear compartment model
#
# Otherwise which1 & which2 are returns the Jacobain of the system

#' Derivative templates for the C translator
#'
#' Every entry in the derivative table is an R function of the argument
#' STRINGS returning a string, and nearly all of them are pure `paste0()`
#' builders.  Calling one with sentinel arguments therefore hands back the
#' template it would have built, with the sentinels marking where each
#' argument goes -- so `src/seFromSE.c` can render a `Derivative()` node by
#' substitution instead of calling back into R once per node (which would also
#' put the R API back inside a walk that is deliberately free of it).
#'
#' A closure that is not a pure template is detected and left out: each is
#' called twice with different sentinels, and the two results must agree after
#' renaming.  `linCmtB` validates its argument and errors, so it fails this and
#' keeps using the R walker.
#'
#' @return list with `name`, `which` and `template`, parallel vectors
#' @author Matthew L. Fidler
#' @noRd
.rxDtemplates <- function() {
  .cached <- .rxSEstate$dTemplates
  if (!is.null(.cached)) {
    return(.cached)
  }
  .rxD <- rxode2parseD()
  .name <- character(0)
  .which <- integer(0)
  .tmpl <- character(0)
  .kind <- integer(0)
  .dNames <- ls(.rxD)
  .dLen <- integer(length(.dNames))
  ## derivative names with a function that is not rxode2's own: it may capture the
  ## caller's variables, so its answers are not caller independent
  .dClosure <- logical(length(.dNames))
  for (.i in seq_along(.dNames)) {
    .nm <- .dNames[.i]
    .lst <- get(.nm, envir = .rxD)
    .dLen[.i] <- length(.lst)
    .dClosure[.i] <- any(vapply(
      .lst,
      function(.f) {
        is.function(.f) && !identical(environment(.f), asNamespace("rxode2")) && !is.primitive(.f)
      },
      logical(1)
    ))
    for (.k in seq_along(.lst)) {
      .f <- .lst[[.k]]
      if (is.null(.f)) {
        ## a NULL entry: .rxFromSE() takes the finite difference (.errD)
        .name <- c(.name, .nm)
        .which <- c(.which, .k)
        .tmpl <- c(.tmpl, "")
        .kind <- c(.kind, 2L)
        next
      }
      if (!is.function(.f)) {
        next
      }
      .na <- length(formals(.f))
      .a <- sprintf("@@%d@@", seq_len(.na))
      .b <- sprintf("##%d##", seq_len(.na))
      .t1 <- tryCatch(do.call(.f, as.list(.a)), error = function(e) NULL)
      .t2 <- tryCatch(do.call(.f, as.list(.b)), error = function(e) NULL)
      if (!is.character(.t1) || length(.t1) != 1L || !is.character(.t2) || length(.t2) != 1L) {
        next
      }
      .conv <- .t1
      for (.j in seq_len(.na)) {
        .conv <- gsub(.a[.j], .b[.j], .conv, fixed = TRUE)
      }
      if (!identical(.conv, .t2)) {
        next
      }
      .name <- c(.name, .nm)
      .which <- c(.which, .k)
      .tmpl <- c(.tmpl, .t1)
      .kind <- c(.kind, 1L)
    }
  }
  ## .SEeq, the functions .rxFromSE() emits through its generic call branch
  .eq <- c(.rxSEeq, .rxSEeqUsr())
  ## the functions eval(parse(text = .), envir = baseenv()) can call, which is
  ## what decides whether .rxFromSE() constant-folds name(<numbers>)
  .base <- ls(baseenv(), all.names = TRUE)
  .base <- .base[grepl("^[A-Za-z._][A-Za-z0-9._]*$", .base)]
  .base <- .base[vapply(
    .base,
    function(.n) {
      is.function(get(.n, envir = baseenv()))
    },
    logical(1),
    USE.NAMES = FALSE
  )]
  .cached <- list(
    name = .name,
    which = as.integer(.which),
    template = .tmpl,
    kind = .kind,
    rxdName = .dNames,
    rxdLen = .dLen,
    eqName = names(.eq),
    eqN = suppressWarnings(as.integer(.eq)),
    baseFns = .base,
    ## functions whose translation cannot depend on the caller's environment
    ## (.rxSEcallerFree): R user functions are looked up there instead
    known = unique(c(names(.eq), .dNames[!.dClosure], .Call(`_rxode2_seFromSEfnTable`)$name))
  )
  .rxSEstate$dTemplates <- .cached
  .cached
}

#' This gives the derivative table for rxode2
#'
#' This will help allow registration of functions in `rxode2`
#'
#' @return Derivative table environment for rxode2
#' @details
#'
#' This environment is a derivative table;
#'
#' For example:
#'
#' Derivative(f(a,b,c), a) = fa()
#' Derivative(f(a,b,c), b) = fb()
#' Derivative(f(a,b,c), c) = fc()
#'
#' Then the derivative table for `f` would be:
#'
#' assign("f", list(fa(a,b,c), fb(a,b,c), fc(a,b,c)), rxode2parseD())
#'
#'  fa translates the arguments to the derivative with respect to a
#'  fb translates the arguments to the derivative with respect to b
#'
#' If any of the list is NULL then rxode2 won't know how to take a
#' derivative with respect to the argument.
#'
#' If the list is shorter than the length of the arguments then the
#' argument then the derivative of arguments that are not specified
#' cannot be taken.
#' @author Matthew L. Fidler
#' @family Developer API
#' @export
rxode2parseD <- function() {
  return(.rxD)
}
