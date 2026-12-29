# The one-step engines against Richardson differences of a tight liblsoda solve for an eta in alag() or f() of an
# infusion, alone or next to one in its rate or duration (the tangent copies of the moving window).
rxTest({
  test_that("an eta in alag() or f() of an infusion, alone or next to one in the rate or duration: the one-step engines equal Richardson differences of a tight liblsoda solve", {
    skip_on_cran()
    withr::local_options(rxode2.useLinCmt = FALSE)
    .old <- .rxOneStepCtl(NULL)
    withr::defer(.rxOneStepCtl(.old))
    .lin <- "cl <- exp(tcl); v <- exp(tv)\n d/dt(cent) <- -cl / v * cent\n"
    .nl <- "d/dt(cent) <- -exp(tvm) * cent / (exp(tkm) + cent)\n"
    .p0 <- c(
      tcl = -1,
      tv = 1,
      tvm = log(5),
      tkm = log(30),
      tF = -0.3,
      tlag = log(0.7),
      trate = log(40),
      tdur = 0.9,
      eta.lag = 0.1,
      eta.F = 0.2,
      eta.r = 0.15,
      eta.d = -0.1
    )
    .tt <- c(0.5, 1, 2, 2.9, 4, 6.5, 7, 8.3, 12, 14.5, 17, 24)
    .mk <- function(e, amt, time = 0, ..., dose) {
      if (identical(dose, "dur")) {
        e |> et(amt = amt, time = time, cmt = "cent", dur = 2.5, ...)
      } else {
        e |>
          et(
            amt = amt,
            time = time,
            cmt = "cent",
            rate = if (identical(dose, "rate")) 40 else -1 - (dose == "mdur"),
            ...
          )
      }
    }
    # name = list(model lines, directions, dose kind, parameters, elimination, doses)
    .cases <- list(
      lagRateNl = list("alag(cent) <- exp(tlag + eta.lag)", "eta.lag", "rate", c("tlag", "eta.lag"), .nl, "addl"),
      lagDurLin = list("alag(cent) <- exp(tlag + eta.lag)", "eta.lag", "dur", c("tlag", "eta.lag"), .lin, "rep"),
      fixedFNl = list("f(cent) <- exp(tF + eta.F)", "eta.F", "rate", c("tF", "eta.F"), .nl, "rep"),
      rateFNl = list(
        "f(cent) <- exp(tF + eta.F)\n rate(cent) <- exp(trate + eta.r)",
        c("eta.F", "eta.r"),
        "mrate",
        c("tF", "trate", "eta.F", "eta.r"),
        .nl,
        "addl"
      ),
      rateFSameLin = list(
        "f(cent) <- exp(tF + eta.r)\n rate(cent) <- exp(trate + eta.r)",
        "eta.r",
        "mrate",
        c("tF", "trate", "eta.r"),
        .lin,
        "single"
      ),
      durFNl = list(
        "f(cent) <- exp(tF + eta.F)\n dur(cent) <- exp(tdur + eta.d)",
        c("eta.F", "eta.d"),
        "mdur",
        c("tF", "tdur", "eta.F", "eta.d"),
        .nl,
        "rep"
      )
    )
    for (.m in c("dop853s", "ros4s", "radauiia5s")) {
      .rxOneStepCtl(if (.m == "radauiia5s") 3L else 1L)
      for (.n in names(.cases)) {
        .c <- .cases[[.n]]
        .ev <- (if (.c[[6]] == "single") {
          .mk(et(), 100, dose = .c[[3]])
        } else if (.c[[6]] == "rep") {
          .mk(et(), 100, dose = .c[[3]]) |> .mk(60, 6, dose = .c[[3]])
        } else {
          .mk(et(), 100, dose = .c[[3]]) |> .mk(60, 6, addl = 1, ii = 8, dose = .c[[3]])
        }) |>
          et(.tt)
        .base <- paste0(.c[[5]], " ", .c[[1]], "\n")
        .cs <- c(if (identical(.c[[5]], .lin)) c("tcl", "tv") else c("tvm", "tkm"), .c[[4]])
        .mj <- rxode2(.base, calcSens = .c[[2]])
        .l <- strsplit(rxNorm(.mj), "\n", fixed = TRUE)[[1]]
        .l <- gsub("rx__sens_(.+?)_BY_(.+?)__", "rx_as_\\1_\\2", .l[startsWith(.l, "d/dt(rx__sens_")], perl = TRUE)
        .h <- .rxAdjointDoseTangents(.base, .c[[2]], function(j, k) paste0("rx_as_", j, "_", k), "infusion")
        expect_null(.h$why)
        .txt <- paste(c(.h$lines, .base, .l), collapse = "\n")
        .x <- .rxAdjointExpand(.txt, .cs, slots = FALSE)
        .mm <- rxode2(.x$text)
        .st <- rxModelVars(.mm)$state[seq_along(rxModelVars(rxode2(.txt))$state)]
        set.seed(11)
        .cov <- matrix(rnorm(length(.tt) * length(.st)), length(.tt), length(.st))
        .Y <- function(q) {
          # (the tangent copy of an eta that is not in the rate or duration has no rate() or dur(): by design)
          .s <- as.data.frame(rxSolve(
            .mm,
            q,
            .ev,
            method = "liblsoda",
            atol = 1e-13,
            rtol = 1e-13,
            maxSS = 100000L,
            checkModeledRateDur = FALSE
          ))
          as.matrix(.s[.s$time %in% .tt, .st])
        }
        .fd <- vapply(
          .cs,
          function(.k) {
            .w <- function(d) {
              .q <- .p0
              .q[.k] <- .q[.k] + d
              sum(.cov * .Y(.q))
            }
            (-.w(2e-3) + 8 * .w(1e-3) - 8 * .w(-1e-3) + .w(-2e-3)) / (12e-3)
          },
          numeric(1)
        )
        .ev$id <- 1L
        .errs <- vapply(
          c(1e-6, 1e-8, 1e-10),
          function(.tol) {
            .r <- rxSolveAdjointSeeded(
              .txt,
              .ev,
              .p0,
              .cs,
              list(list(.cov)),
              method = .m,
              atol = .tol,
              rtol = .tol,
              maxSS = 100000L,
              checkModeledRateDur = FALSE
            )
            expect_equal(as.integer(.r$ok), 1L)
            max(abs(.r$grad[[1]][1, ] - .fd)) / max(abs(.fd))
          },
          numeric(1)
        )
        expect_lt(.errs[[1]], 2e-6, label = paste(.m, .n))
        expect_lt(.errs[[2]], 2e-8, label = paste(.m, .n))
        expect_lt(.errs[[3]], 2e-9, label = paste(.m, .n))
      }
    }
  })
})
