# Composite adjoint methods on a companion-only expansion (.rxAdjointExpand(jac = FALSE)): the stiff secondary reads
# its rows from the Jacobian companion; only a Rosenbrock one needs the second-derivative rows (#2735)
rxTest({
  .ccTxt <- paste(
    "param(ka, k, ke0, vm, tlag, FF)",
    "d/dt(depot) = -ka*depot",
    "d/dt(central) = ka*depot - k*central - vm*central/(5 + central)",
    "d/dt(eff) = ke0*(central - eff)",
    "alag(depot) = tlag",
    "f(depot) = FF",
    sep = "\n"
  )
  .ccCs <- c("ka", "k", "ke0", "vm", "tlag", "FF")
  .ccOut <- c("central*k", "log(1 + eff^2)")
  # the expansion's model and its registered companion; sp: with the second-derivative rows
  .ccBuild <- function(sp) {
    .x <- .rxAdjointExpand(
      .ccTxt,
      .ccCs,
      slots = FALSE,
      jac = FALSE,
      stiff = sp,
      stiffSp = sp,
      outputs1 = .ccOut
    )
    .m <- rxode2(.x$text)
    list(
      m = .m,
      np = .x$np,
      jac = c(list(model = .rxAdjointVjpModel(.m, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
    )
  }
  .ccObs <- c(0.6, 0.9, 1.4, 4, 8, 12.5, 13, 24)
  .ccEv <- function() {
    .e <- as.data.frame(et(amt = 100, cmt = "depot", ii = 12, addl = 1) |> et(.ccObs))
    .e$id <- 1L
    .e
  }
  set.seed(5)
  .ccCov <- matrix(rnorm(length(.ccObs) * 3), length(.ccObs), 3)
  .ccSeed <- matrix(rnorm(length(.ccObs) * 2), length(.ccObs), 2)
  .ccGrad <- function(b, method, p, seeds = FALSE) {
    .args <- list(b$m, p, .ccEv(), NULL, b$np, method = method, atol = 1e-9, rtol = 1e-9, jac = b$jac)
    .args$passes <- list(list(list(if (seeds) 0 * .ccCov else .ccCov)))
    if (seeds) {
      .args$pairs <- list(
        all = TRUE,
        seedCover = TRUE,
        tan = integer(0),
        par = integer(0),
        outSeed = list(list(list(.ccSeed)))
      )
    }
    .r <- suppressWarnings(do.call(.rxAdjointSeeded, .args))
    expect_equal(as.integer(.r$ok), 1L)
    .r$grad[[1]][[1]][1, ]
  }

  test_that("composite methods run companion-only text and equal the dense text", {
    skip_on_cran()
    withr::local_options(rxode2.useLinCmt = FALSE)
    .ns <- .ccBuild(FALSE)
    .sp <- .ccBuild(TRUE)
    # ke0: every interval explicit, both kinds, every interval stiff
    for (.ke0 in c(0.5, 60, 2000)) {
      .p <- c(ka = 1, k = 0.2, ke0 = .ke0, vm = 3, tlag = 0.3, FF = 0.8)
      for (.m in c("dop853s+ros4s", "dop853s+ros43s", "dop853s+radauiia5s", "dop853s+gauss6s")) {
        .lab <- paste(.ke0, .m)
        .d <- suppressWarnings(rxSolveAdjointSeeded(
          .ccTxt,
          .ccEv(),
          .p,
          .ccCs,
          list(list(.ccCov)),
          method = .m,
          atol = 1e-9,
          rtol = 1e-9
        ))$grad[[1]][1, ]
        expect_equal(.ccGrad(.sp, .m, .p), .d, tolerance = 1e-9, ignore_attr = TRUE, label = .lab)
        if (.m %in% c("dop853s+radauiia5s", "dop853s+gauss6s")) {
          expect_equal(.ccGrad(.ns, .m, .p), .d, tolerance = 1e-9, ignore_attr = TRUE, label = paste(.lab, "nonstiff"))
        }
      }
      expect_equal(
        .ccGrad(.ns, "radauiia5s", .p),
        .ccGrad(.sp, "radauiia5s", .p),
        tolerance = 1e-9,
        label = paste(.ke0, "radauiia5s nonstiff")
      )
      # output seeds: the covers come from the companion's output gradients
      .ref <- .ccGrad(.sp, "ros4s", .p, seeds = TRUE)
      for (.m in c("dop853s+ros4s", "dop853s+radauiia5s")) {
        expect_equal(.ccGrad(.sp, .m, .p, seeds = TRUE), .ref, tolerance = 1e-5, label = paste(.ke0, .m, "seeds"))
      }
    }
  })

  test_that("a Rosenbrock method without the second-derivative rows is refused, naming the method and the remedy", {
    skip_on_cran()
    withr::local_options(rxode2.useLinCmt = FALSE)
    .ns <- .ccBuild(FALSE)
    .p <- c(ka = 1, k = 0.2, ke0 = 60, vm = 3, tlag = 0.3, FF = 0.8)
    for (.m in c("ros4s", "dop853s+ros4s", "dop853s+ros43s", "dop853s+ros6s")) {
      expect_error(
        .ccGrad(.ns, .m, .p),
        paste0(
          "method='",
          sub("+", "[+]", .m, fixed = TRUE),
          "' needs the second-derivative rows of the Jacobian companion.*stiffSp = TRUE"
        ),
        label = .m
      )
    }
    # liblsodaadj takes every step itself: a secondary changes nothing
    expect_equal(.ccGrad(.ns, "liblsodaadj+ros43s", .p), .ccGrad(.ns, "liblsodaadj", .p))
  })

  test_that("a composite refuses a text whose blocks neither the lhs nor the companion carries", {
    skip_on_cran()
    .x <- .rxAdjointExpand("d/dt(x) = -k*x", "k", slots = FALSE, jac = FALSE, vjp = TRUE)
    .m <- rxode2(.x$text)
    for (.meth in c("dop853s+ros4s", "dop853s+radauiia5s", "dop853s+gauss6s")) {
      expect_error(
        rxSolve(.m, c(k = 1), et(amt = 1) |> et(1), method = .meth),
        paste0("method='", .meth, "' cannot solve a model without the adjoint expansion"),
        fixed = TRUE,
        label = .meth
      )
    }
  })
})
