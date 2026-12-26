## Reference values for the llik*() derivative tests (test-llik-*derivatives.R)

# value of a rxode2 derivative text at `at`; the llik<F>D<arg>() of rxode2ll are read from its R interface
.llikEval <- function(txt, at) {
  .env <- list2env(as.list(at), parent = baseenv())
  .env$Rx_pow_di <- .env$Rx_pow <- function(x, y) x^y
  .env$tetragamma <- function(x) psigamma(x, 2)
  .env$pentagamma <- function(x) psigamma(x, 3)
  eval(str2lang(txt), .env)
}

# central differences of the compiled derivative with a step relative to the argument, extrapolated
.llikRef <- function(f, at, v) {
  .d <- function(h) {
    .up <- .dn <- at
    .up[[v]] <- at[[v]] * (1 + h)
    .dn[[v]] <- at[[v]] * (1 - h)
    (f(.up) - f(.dn)) / (.up[[v]] - .dn[[v]])
  }
  (4 * .d(5e-4) - .d(1e-3)) / 3
}

.llikCases <- list(
  list(
    "Norm",
    c("mean", "sd"),
    llikNorm,
    list(c(x = 1.3, mean = 0.4, sd = 0.7), c(x = 2e-4, mean = 1e-4, sd = 3e-4))
  ),
  list("Pois", "lambda", llikPois, list(c(x = 3, lambda = 2.1), c(x = 1, lambda = 1e-5), c(x = 0, lambda = 1e-5))),
  list("Binom", "prob", llikBinom, list(c(x = 3, size = 10, prob = 0.4), c(x = 1, size = 10, prob = 1e-5))),
  list(
    "Nbinom",
    c("size", "prob"),
    llikNbinom,
    list(c(x = 3, size = 2.5, prob = 0.4), c(x = 1, size = 2.5, prob = 1e-4))
  ),
  list(
    "NbinomMu",
    c("size", "mu"),
    llikNbinomMu,
    list(c(x = 3, size = 2.5, mu = 4), c(x = 1, size = 2.5, mu = 1e-5))
  ),
  list(
    "Beta",
    c("shape1", "shape2"),
    llikBeta,
    list(c(x = 0.3, shape1 = 2, shape2 = 3), c(x = 0.3, shape1 = 1e-3, shape2 = 2))
  ),
  list(
    "T",
    c("df", "mean", "sd"),
    llikT,
    list(c(x = 1.3, df = 4, mean = 0.4, sd = 0.7), c(x = 3e-4, df = 4, mean = 1e-4, sd = 2e-4))
  ),
  list("Chisq", "df", llikChisq, list(c(x = 1.3, df = 4), c(x = 1.3, df = 1e-3))),
  list("Exp", "rate", llikExp, list(c(x = 1.3, rate = 0.8), c(x = 1e3, rate = 1e-3), c(x = 1e5, rate = 1e-5))),
  list("F", c("df1", "df2"), llikF, list(c(x = 1.3, df1 = 4, df2 = 6), c(x = 1.3, df1 = 1e-2, df2 = 6))),
  list("Geom", "prob", llikGeom, list(c(x = 3, prob = 0.3), c(x = 1e5, prob = 1e-5))),
  list(
    "Unif",
    c("alpha", "beta"),
    llikUnif,
    list(c(x = 1.3, alpha = 1, beta = 2), c(x = 2e-4, alpha = 1e-4, beta = 3e-4))
  ),
  list(
    "Weibull",
    c("shape", "scale"),
    llikWeibull,
    list(c(x = 1.3, shape = 1.5, scale = 2), c(x = 2e-4, shape = 1.5, scale = 1e-4))
  ),
  list(
    "Gamma",
    c("shape", "rate"),
    llikGamma,
    list(c(x = 1.3, shape = 2, rate = 1.5), c(x = 1e5, shape = 2, rate = 1e-5))
  ),
  list(
    "Cauchy",
    c("location", "scale"),
    llikCauchy,
    list(c(x = 1.3, location = 0.4, scale = 0.7), c(x = 3e-4, location = 1e-4, scale = 2e-4))
  )
)

# the compiled derivative with respect to `v`: rxode2ll names the column d<V>
.llikFirst <- function(fun, v) {
  function(at) {
    .r <- do.call(fun, c(unname(as.list(at)), full = TRUE))
    .r[[match(tolower(paste0("d", v)), tolower(names(.r)))]]
  }
}
