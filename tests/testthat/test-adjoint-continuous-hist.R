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
  .ev <- as.data.frame(et(amt = 100, cmt = "depot") |> et(amt = 50, cmt = "depot", time = 12) |> et(.obs))
  .ev$id <- 1L

  for (.cl in c("exp(lcl)*(1+0.1*tad(depot))", "exp(lcl)*(1+0.05*(t-tlast(depot)))", "exp(lcl)*(1+0.02*tafd(depot))")) {
    for (.m in c("dop853", "liblsoda", "rk4", "sdirk43")) {
      test_that(paste("continuous adjoint: dose-history model", .cl, "on", .m), {
        .r <- .run(.oral(.cl), names(.p0), .p0, .ev, .m, 1e-9)
        expect_equal(.r$ok, 1L)
        expect_lt(.r$rel, 1e-6)
      })
    }
  }

  # an explicit t: the history's second derivative includes df/dt, so the error shrinks with the tolerance
  .tt <- "d/dt(depot) = -exp(lka)*depot*(1+0.8*sin(3*t))\nd/dt(central) = exp(lka)*depot*(1+0.8*sin(3*t)) - exp(lcl)*(1+0.5*cos(2*t))*central/exp(lv)"
  .evT <- as.data.frame(et(amt = 100, cmt = "depot") |> et(c(0.5, 1, 2, 4, 8, 12, 24)))
  .evT$id <- 1L
  for (.m in c("rk4", "lsoda", "cvode")) {
    test_that(paste("continuous adjoint: explicit t on", .m), {
      .r <- .run(.tt, names(.p0), .p0, .evT, .m, 1e-9)
      expect_equal(.r$ok, 1L)
      expect_lt(.r$rel, 5e-8)
    })
  }

  # F that depends on a covariate that differs between dose records: the decline sees every dose
  # without the events engine the decline sees every dose; with it the gradient is exact: never ok = 1 and wrong
  test_that("continuous adjoint: a modeled F that varies between records declines once or is exact", {
    .txt <- paste0(.oral("exp(lcl)"), "\nf(depot) <- exp(lF)*FC")
    .evC <- .ev
    .evC$FC <- ifelse(.evC$time < 12, 0, 1)
    .prm <- c(.p0, lF = log(0.8))
    for (.m in c("dop853", "liblsoda", "sdirk43")) {
      .r <- .run(.txt, c(names(.p0), "lF"), .prm, .evC, .m, 1e-9)
      if (isTRUE(.r$ok == 1L)) {
        expect_lt(.r$rel, 1e-6)
      } else {
        expect_equal(sum(grepl("continuous adjoint", .r$msgs)), 1L)
      }
    }
  })

  # a seeded cvode solve keeps the user's step limit
  test_that("continuous adjoint: cvode keeps maxsteps", {
    .pp <- .prep(.tt, names(.p0))
    .rxContAdj(1)
    on.exit(.rxContAdj(0))
    expect_error(
      suppressMessages(suppressWarnings(.rxAdjointSeeded(
        .pp$mod,
        .p0,
        .evT,
        list(matrix(1, 7, 2)),
        .pp$x$np,
        method = "cvode",
        vjp = .pp$vjp,
        atol = 1e-9,
        rtol = 1e-9,
        maxsteps = 5L
      ))),
      "could not solve"
    )
  })
})
