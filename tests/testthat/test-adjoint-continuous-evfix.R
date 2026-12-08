rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # Continuous adjoint: models that read the dose history (tad(), tlast()), depend on t explicitly or on a
  # covariate that changes between dose records, against Richardson finite differences of the plain solve.
  .p0 <- c(lka = log(1.2), lcl = log(3), lv = log(30))
  .oral <- function(cl) {
    paste(
      "ka <- exp(lka); v <- exp(lv)",
      paste0("cl <- ", cl),
      "d/dt(depot) <- -ka * depot",
      "d/dt(central) <- ka * depot - cl / v * central",
      sep = "\n"
    )
  }
  .prep <- function(txt, cs) {
    .x <- .rxAdjointExpand(txt, cs, slots = FALSE, vjp = TRUE, jac = FALSE)
    .mod <- rxode2(.x$text)
    list(
      x = .x,
      mod = .mod,
      states = rxStateOde(rxode2(txt)),
      vjp = .rxAdjointVjpModel(.mod, .x$vjpText),
      txt = txt,
      cs = cs
    )
  }
  # the seeded gradient (quietly) and the finite-difference one
  .run <- function(txt, cs, prm, ev, method, tol) {
    .pp <- .prep(txt, cs)
    .no <- sum(ev$evid == 0)
    set.seed(3)
    .cv <- list(matrix(rnorm(.no * length(.pp$states)), .no, length(.pp$states)))
    .msgs <- character(0)
    .rxContAdj(1)
    on.exit(.rxContAdj(0))
    .o2 <- capture.output(
      .o1 <- capture.output(
        .r <- withCallingHandlers(
          .rxAdjointSeeded(.pp$mod, prm, ev, .cv, .pp$x$np, method = method, vjp = .pp$vjp, atol = tol, rtol = tol),
          warning = function(w) {
            .msgs <<- c(.msgs, conditionMessage(w))
            invokeRestart("muffleWarning")
          }
        ),
        type = "output"
      ),
      type = "message"
    )
    .msgs <- c(.msgs, .o1, .o2)
    .f <- suppressWarnings(.adjFd(txt, ev, prm, cs))
    .fd <- vapply(
      cs,
      function(p) {
        sum(vapply(
          seq_along(.pp$states),
          function(j) sum(.cv[[1]][, j] * .f[[paste0("rx__sens_", .pp$states[j], "_BY_", p, "__")]][seq_len(.no)]),
          0
        ))
      },
      0
    )
    list(ok = .r$ok, grad = .r$grad, fd = .fd, msgs = .msgs, rel = max(abs(.r$grad - .fd)) / max(abs(.fd)))
  }
  .obs <- c(0.5, 1, 2, 4, 6, 8, 11, 13, 16, 24)
  .ev <- as.data.frame(et(amt = 100, cmt = "depot") |> et(amt = 100, cmt = "depot", time = 12) |> et(.obs))
  .ev$id <- 1L
  .ev$FC <- ifelse(.ev$time < 12, 0, 1)
  .cs <- c(names(.p0), "lF")
  .prm <- c(.p0, lF = log(0.8))
  .one <- function(r) sum(grepl("continuous adjoint", r$msgs))

  # F that depends on a covariate that differs between dose records: each dose takes the F its own record saw
  for (.m in c("dop853", "liblsoda", "sdirk43")) {
    test_that(paste("continuous adjoint: F read from a covariate that changes between doses on", .m), {
      .r <- .run(paste0(.oral("exp(lcl)"), "\nf(depot) <- exp(lF)*FC"), .cs, .prm, .ev, .m, 1e-9)
      expect_equal(.r$ok, 1L)
      expect_lt(.r$rel, 1e-6)
    })
  }

  # a lag that depends on such a covariate is declined (one block per dose record is not carried)
  test_that("continuous adjoint: a lag read from a changing covariate declines once", {
    .e <- .ev
    .e$FC <- ifelse(.e$time < 12, 1, 2)
    .r <- .run(
      paste0(.oral("exp(lcl)"), "\nalag(depot) <- exp(llag)*FC"),
      c(names(.p0), "llag"),
      c(.p0, llag = log(0.3)),
      .e,
      "dop853",
      1e-9
    )
    expect_equal(.r$ok, 0L)
    expect_equal(.one(.r), 1L)
  })

  # an observation at the stop of an infusion whose end moves: the derivative there is one-sided
  test_that("continuous adjoint: an observation at a moving infusion stop declines once", {
    .cases <- list(
      rate = list(
        extra = "rate(central) <- exp(lR)",
        par = c(lR = log(40)),
        t = 2.5,
        ev = et(amt = 100, cmt = "central", rate = -1)
      ),
      dur = list(
        extra = "dur(central) <- exp(lD)",
        par = c(lD = log(2.5)),
        t = 2.5,
        ev = et(amt = 100, cmt = "central", rate = -2)
      )
    )
    for (.k in .cases) {
      .e <- as.data.frame(.k$ev |> et(c(0.5, 1, 2, .k$t, 4, 8)))
      .e$id <- 1L
      for (.m in c("dop853", "liblsoda", "sdirk43")) {
        .r <- .run(
          paste(.oral("exp(lcl)"), .k$extra, sep = "\n"),
          c(names(.p0), names(.k$par)),
          c(.p0, .k$par),
          .e,
          .m,
          1e-9
        )
        expect_equal(.r$ok, 0L)
        expect_equal(.one(.r), 1L)
      }
      # the same infusion with the observation off its stop stays on the engine
      .e2 <- as.data.frame(.k$ev |> et(c(0.5, 1, 2, 4, 8)))
      .e2$id <- 1L
      .r <- .run(
        paste(.oral("exp(lcl)"), .k$extra, sep = "\n"),
        c(names(.p0), names(.k$par)),
        c(.p0, .k$par),
        .e2,
        "dop853",
        1e-9
      )
      expect_equal(.r$ok, 1L)
      expect_lt(.r$rel, 1e-6)
    }
  })

  # an observation inside the last step before an event (liblsoda stops at the event, so that step ends on it and the interval between
  # the observation and the event owns no step): the carry of the Nordsieck costates must not be replaced twice
  for (.m in c("liblsoda", "dop853")) {
    test_that(paste("continuous adjoint: an observation shortly before a dose on", .m), {
      .p3 <- c(lka = log(1.2), lcl = log(3), lv = log(30))
      .txt3 <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl)*central/exp(lv)"
      for (.to in c(3.1, 3.14)) {
        .e3 <- et(amt = 100, cmt = "central") |>
          et(amt = 50, cmt = "central", time = 3.15) |>
          et(c(1, .to, 5))
        .r <- .adjSeededVsFd(.txt3, names(.p3), .p3, .e3, .m)
        expect_equal(.r$ok, 1L)
        expect_lt(.r$rel, 1e-6, label = paste("observation at", .to))
      }
    })
  }
})
