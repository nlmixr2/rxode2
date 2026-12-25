rxTest({
  # value and the first three symbolic derivatives of the gamma family, as the
  # compiled model evaluates them, against psigamma() (closed forms)
  .psi <- function(x, k) psigamma(x, k)
  .ref <- list(
    lgamma = function(x) c(lgamma(x), .psi(x, 0:2)),
    lgammafn = function(x) c(lgamma(x), .psi(x, 0:2)),
    lgamma1p = function(x) c(lgamma(x + 1), .psi(x + 1, 0:2)),
    lfactorial = function(x) c(lgamma(x + 1), .psi(x + 1, 0:2)),
    digamma = function(x) .psi(x, 0:3),
    trigamma = function(x) .psi(x, 1:4),
    gamma = function(x) {
      g <- gamma(x)
      p <- .psi(x, 0:2)
      c(g, g * p[1], g * (p[1]^2 + p[2]), g * (p[1]^3 + 3 * p[1] * p[2] + p[3]))
    },
    lbeta = function(x) c(lbeta(x, 2.5), .psi(x, 0:2) - .psi(x + 2.5, 0:2)),
    beta = function(x) {
      b <- beta(x, 2.5)
      a <- .psi(x, 0:2) - .psi(x + 2.5, 0:2)
      c(b, b * a[1], b * (a[1]^2 + a[2]), b * (a[1]^3 + 3 * a[1] * a[2] + a[3]))
    },
    lchoose = function(x) c(lchoose(x, 2), .psi(x + 1, 0:2) - .psi(x - 1, 0:2))
  )
  .expr <- c(
    lgamma = "lgamma(x)",
    lgammafn = "lgammafn(x)",
    lgamma1p = "lgamma1p(x)",
    lfactorial = "lfactorial(x)",
    digamma = "digamma(x)",
    trigamma = "trigamma(x)",
    gamma = "gamma(x)",
    lbeta = "lbeta(x, 2.5)",
    beta = "beta(x, 2.5)",
    lchoose = "lchoose(x, 2)"
  )
  .xs <- c(1e-3, 0.1, 0.5, 1.5, 3, 10, 50, 100)
  for (.n in names(.expr)) {
    test_that(paste0(.n, " and its derivatives match psigamma to 1e-12"), {
      skip_if_not_installed("symengine")
      .s <- rxS(rxGetModel(paste0("d/dt(a)=0;\nf=", .expr[[.n]], ";\n")), TRUE)
      .s$cur <- .s$f
      .d <- character(0)
      for (.k in 1:3) {
        .s$cur <- with(.s, D(cur, x))
        .c <- .s$cur
        .d[.k] <- rxFromSE(.c)
      }
      .m <- rxode2(paste0(
        "d/dt(a)=0;\nf0=", .expr[[.n]], ";\n",
        paste0("f", 1:3, "=", .d, ";", collapse = "\n")
      ))
      .x <- if (.n == "lchoose") .xs[.xs > 2] else .xs
      # beta()/lbeta() are not thread safe: drop only that warning
      .r <- withCallingHandlers(
        rxSolve(
          .m,
          data.frame(id = seq_along(.x), x = .x),
          events = et(0) |> et(id = seq_along(.x)),
          returnType = "data.frame"
        ),
        warning = function(w) {
          if (grepl("not thread safe", conditionMessage(w))) {
            invokeRestart("muffleWarning")
          }
        }
      )
      .r <- .r[.r$time == 0, ]
      for (.i in seq_along(.x)) {
        .e <- .ref[[.n]](.x[.i])
        .g <- unlist(.r[.i, paste0("f", 0:3)])
        expect_equal(unname(.g), .e, tolerance = 1e-12, info = paste(.n, .x[.i]))
      }
    })
  }
})
