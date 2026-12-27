rxTest({
  .mod <- function(err, ini) {
    eval(str2lang(paste0(
      "function() {\n ini({\n k <- 0.1\n eta.k ~ 0.001\n s <- 20\n ",
      ini,
      "\n })\n model({\n d/dt(a) <- -k * exp(eta.k) * a\n cp <- a\n cp ~ ",
      err,
      "\n })\n}"
    )))
  }
  # M4 rows bound cp at 5
  .d <- data.frame(
    ID = rep(1:300, each = 4),
    TIME = 0:3,
    EVID = c(1, 0, 0, 0),
    AMT = c(30, 0, 0, 0),
    DV = c(30, 30, 30, 10),
    CENS = c(0, 0, 0, 1),
    LIMIT = c(NA, NA, NA, 5)
  )
  .solve <- function(mod, d = .d, ...) {
    rxSolve(mod, d, returnType = "data.frame", seed = 42, ...)
  }

  .err <- list(
    normal = c("add(s)", ""),
    t = c("add(s) + t(nu)", "nu <- 4"),
    cauchy = c("add(s) + cauchy()", ""),
    ar = c("add(s) + ar(r)", "r <- 0.5"),
    boxCox = c("add(s) + boxCox(lam)", "lam <- 0.5"),
    logit = c("logitNorm(s, 0, 100)", "")
  )
  for (.n in names(.err)) {
    test_that(paste("simulations respect LIMIT:", .n), {
      .m <- .mod(.err[[.n]][1], .err[[.n]][2])
      .s <- .solve(.m)
      .u <- .solve(.m, simBounds = FALSE)
      expect_true(all(is.finite(.s$sim) & .s$sim >= 5))
      expect_lt(min(.u$sim), 5)
      expect_equal(.s$ipredSim, .u$ipredSim)
      # data without LIMIT simulate as without bounds
      expect_identical(.solve(.m, .d[names(.d) != "LIMIT"])$sim, .u$sim)
    })
  }

  test_that("a sigma that the bounded residual ignores is a warning", {
    .m <- .mod("add(s)", "")
    .sig <- function(v) matrix(v, 1, 1, dimnames = list("rxerr.cp", "rxerr.cp"))
    expect_warning(.solve(.m, sigma = .sig(4)), "sigma")
    expect_no_warning(.solve(.m, sigma = .sig(1)))
    expect_no_warning(.solve(.m, sigma = .sig(4), simBounds = FALSE))
    expect_warning(.solve(.m, sigmaLower = 0), "sigma")
  })

  test_that("a re-solve with new events uses their bounds", {
    .f <- function() {
      ini({
        s <- 5
      })
      model({
        cp <- 10 + 0 * t
        cp ~ add(s)
      })
    }
    .d <- data.frame(ID = 1, TIME = 1:300, DV = 10, EVID = 0, CENS = c(1, rep(0, 299)), LIMIT = 5)
    .s <- suppressWarnings(rxSolve(.f, .d))
    expect_gte(min(.s$sim), 5)
    .n <- suppressWarnings(rxSolve(.s, events = transform(.d, LIMIT = 9)))
    expect_gte(min(.n$sim), 9)
    expect_gte(min(suppressWarnings(rxSolve(.n, events = transform(.d, LIMIT = 9.5)))$sim), 9.5)
    expect_lt(min(suppressWarnings(rxSolve(.s, events = .d[1:4]))$sim), 5)
    # bounds that were given stay
    .s <- suppressWarnings(rxSolve(.f, .d[1:4], params = c(rx.simLower.cp = 7)))
    expect_gte(min(suppressWarnings(rxSolve(.s, events = transform(.d, LIMIT = 9)))$sim), 7)
  })

  test_that("bounds in iCov are used instead of those of the data", {
    .d <- data.frame(ID = rep(1:2, each = 200), TIME = 1:200, DV = 10, EVID = 0, CENS = c(1, rep(0, 199)), LIMIT = 5)
    .f <- function() {
      ini({
        s <- 5
      })
      model({
        cp <- 10 + 0 * t
        cp ~ add(s)
      })
    }
    .s <- suppressWarnings(rxSolve(.f, .d, iCov = data.frame(id = 1:2, rx.simLower.cp = c(8, 12))))
    .min <- tapply(.s$sim, .s$id, min)
    expect_true(all(.min >= c(8, 12)))
    expect_lt(.min[1], 12)
  })
})
