# Harness of test-adjoint-one-step-moving-stop*.R: the small-block reversal of an infusion whose stop moves with an eta
# against Richardson differences.

# z = (x, dx/deta) of the model text `base` with the etas' dose tangents of an infusion
.movingStopText <- function(base, etas) {
  .l <- strsplit(rxNorm(rxode2(base, calcSens = etas)), "\n", fixed = TRUE)[[1]]
  .l <- gsub("rx__sens_(.+?)_BY_(.+?)__", "rx_as_\\1_\\2", .l[startsWith(.l, "d/dt(rx__sens_")], perl = TRUE)
  .h <- .rxAdjointDoseTangents(base, etas, function(j, k) paste0("rx_as_", j, "_", k), "infusion")
  expect_null(.h$why)
  paste(c(.h$lines, base, .l), collapse = "\n")
}
# Richardson differences of sum(cov * z) per cover set, from a tight liblsoda solve
.movingStopFd <- function(txt, ev, p0, cs, tt, covs) {
  .m <- rxode2(txt)
  .st <- rxModelVars(.m)$state
  .w <- function(k, d) {
    p0[k] <- p0[k] + d
    .s <- as.data.frame(rxSolve(
      .m,
      p0,
      ev,
      method = "liblsoda",
      atol = 1e-13,
      rtol = 1e-13,
      checkModeledRateDur = FALSE
    ))
    .y <- as.matrix(.s[.s$time %in% tt, .st])
    vapply(covs, function(.c) sum(.c * .y), 0)
  }
  vapply(
    cs,
    function(k) (-.w(k, 2e-3) + 8 * .w(k, 1e-3) - 8 * .w(k, -1e-3) + .w(k, -2e-3)) / 12e-3,
    numeric(length(covs))
  )
}
# the dense or the companion-only expansion of `txt`: list(model, np, jac), jac = NULL for the dense text
.movingStopExpand <- function(txt, cs, stiff, companion) {
  .x <- if (companion) {
    .rxAdjointExpand(txt, cs, stiff = stiff, slots = FALSE, jac = FALSE, stiffSp = stiff)
  } else {
    .rxAdjointExpand(txt, cs, stiff = stiff, slots = FALSE)
  }
  .m <- rxode2(.x$text)
  .jac <- if (companion) {
    c(list(model = .rxAdjointVjpModel(.m, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
  }
  list(model = .m, np = .x$np, jac = .jac)
}
# the seeded gradients (cover sets x parameters) of one sweep with the small-block reversal on
.movingStopGrad <- function(x, ev, p0, covs, method) {
  .old <- .rxOneStepCtl(if (method == "radauiia5s") 3L else 1L)
  on.exit(.rxOneStepCtl(.old))
  .r <- .rxAdjointSeeded(
    x$model,
    p0,
    ev,
    NULL,
    x$np,
    passes = list(covs),
    method = method,
    atol = 1e-10,
    rtol = 1e-10,
    jac = x$jac,
    checkModeledRateDur = FALSE
  )
  expect_equal(as.integer(.r$ok), 1L)
  do.call(rbind, lapply(.r$grad[[1]], function(g) g[1, ]))
}
# expects each run (list(methods, companion)) to equal the Richardson differences; `extra`: more model lines
.movingStopExpect <- function(extra, etas, rate, p0, runs) {
  withr::local_options(rxode2.useLinCmt = FALSE)
  .txt <- .movingStopText(
    paste(
      "d/dt(cent) <- -exp(tke) * cent - 0.002 * cent * a2 + 0.1 * a2",
      "d/dt(a2) <- 0.2 * cent - 0.1 * a2 - 0.005 * a2 * a3",
      "d/dt(a3) <- 0.05 * a2 - 0.1 * a3",
      "f(cent) <- exp(tF + etaF)",
      extra,
      sep = "\n"
    ),
    etas
  )
  .tt <- c(0.5, 1, 2, 3.5, 5, 8)
  .ev <- et(amt = 100, time = 0, cmt = "cent", rate = rate) |> et(.tt)
  .nz <- 3 * (1 + length(etas))
  .covs <- withr::with_seed(3, lapply(1:2, function(i) matrix(rnorm(length(.tt) * .nz), length(.tt), .nz)))
  .fd <- .movingStopFd(.txt, .ev, p0, names(p0), .tt, .covs)
  .ev$id <- 1L
  for (.r in runs) {
    .x <- .movingStopExpand(.txt, names(p0), .rxAdjointMethodStiff(.r$methods[1]), .r$companion)
    for (.m in .r$methods) {
      .g <- .movingStopGrad(.x, .ev, p0, .covs, .m)
      expect_lt(max(abs(.g - .fd)) / max(abs(.fd)), 2e-7, label = paste(.m, if (.r$companion) "companion" else "dense"))
    }
  }
}
