rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # Several ss = 2 (superposition) doses of one subject.  One steady-state record serves every ss = 2 dose of the same
  # regimen; a dose of another regimen (interval, amount, compartment, rate or duration, lag) needs its own, and the
  # liblsoda adjoint declines the subject (NaN columns, one warning: the caller takes the forward gradient) instead of
  # returning the first regimen's gradient.
  .txt <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center"
  .p <- c(ka = 1.2, k = 0.2)
  .obs <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 30, 40, 55)
  .b <- function() et(amt = 50, cmt = "depot")
  .s2 <- function(e, a, i, t, cmt = "depot", ...) e |> et(amt = a, cmt = cmt, time = t, ss = 2, ii = i, ...)

  .run <- function(txt, ev, p, method = "liblsodaadj") {
    .w <- character(0)
    .m <- utils::capture.output(
      .a <- withCallingHandlers(
        rxSolveAdjointRk4(
          txt,
          ev,
          params = p,
          calcSens = names(p),
          method = method,
          atol = 1e-10,
          rtol = 1e-10,
          ssAtol = 1e-13,
          ssRtol = 1e-13,
          maxSS = 50000
        ),
        warning = function(w) {
          .w <<- c(.w, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      ),
      type = "output"
    )
    list(a = .a, warn = c(.w, .m))
  }
  .err <- function(a, fd) max(sapply(names(fd), function(c) max(abs(a[[c]] - fd[[c]])) / max(abs(fd[[c]]), 1)))

  .same <- list(
    one = .s2(.b(), 100, 24, 6) |> et(.obs),
    sameTwice = .s2(.s2(.b(), 100, 24, 6), 100, 24, 18) |> et(.obs),
    ss1Then2same = et(amt = 100, cmt = "depot", time = 6, ss = 1, ii = 24) |> .s2(100, 24, 18) |> et(.obs),
    ss2Then1same = .s2(.b(), 100, 24, 6) |> et(amt = 100, cmt = "depot", time = 18, ss = 1, ii = 24) |> et(.obs),
    sameInfusion = .s2(.s2(.b(), 100, 24, 6, rate = 25), 100, 24, 18, rate = 25) |> et(.obs),
    sameThree = .s2(.s2(.s2(.b(), 100, 24, 6), 100, 24, 14), 100, 24, 22) |> et(.obs)
  )
  for (.n in names(.same)) {
    test_that(paste("one ss = 2 regimen, repeated:", .n), {
      .fd <- .adjFd(.txt, .same[[.n]], .p)
      .r <- .run(.txt, .same[[.n]], .p)
      expect_false(any(grepl("declined", .r$warn)))
      expect_lt(.err(.r$a, .fd), 1e-7)
    })
  }

  .diff <- list(
    ii = .s2(.s2(.b(), 100, 24, 6), 100, 12, 18) |> et(.obs),
    amt = .s2(.s2(.b(), 100, 24, 6), 70, 24, 18) |> et(.obs),
    cmt = .s2(.s2(.b(), 100, 24, 6), 70, 24, 18, cmt = "center") |> et(.obs),
    infusion = .s2(.s2(.b(), 100, 24, 6), 70, 24, 18, rate = 20) |> et(.obs),
    ss1Then2 = et(amt = 100, cmt = "depot", time = 6, ss = 1, ii = 24) |> .s2(70, 12, 18) |> et(.obs),
    ss2Then1 = .s2(.b(), 100, 24, 6) |> et(amt = 70, cmt = "depot", time = 18, ss = 1, ii = 12) |> et(.obs),
    three = .s2(.s2(.s2(.b(), 100, 24, 6), 70, 12, 14), 100, 24, 22) |> et(.obs)
  )
  for (.n in names(.diff)) {
    test_that(paste("ss = 2 doses of different regimens are declined:", .n), {
      .r <- .run(.txt, .diff[[.n]], .p)
      expect_true(any(grepl("different regimens", .r$warn)))
      expect_true(all(is.na(unlist(.r$a[grep("^rx__sens_", names(.r$a))]))))
    })
  }

  test_that("ss = 2 doses that differ only in their lag are declined", {
    # alag() reads a covariate at the dose's own record: the same dose, interval and compartment, another lag
    .txtL <- paste0(.txt, "\nalag(depot) <- LG")
    .ev <- as.data.frame(.s2(.s2(.b(), 100, 24, 6), 100, 24, 18) |> et(.obs))
    .ev$LG <- ifelse(.ev$time < 18, 0.5, 1.5)
    .r <- .run(.txtL, .ev, .p)
    expect_true(any(grepl("different regimens", .r$warn)))
    expect_true(all(is.na(unlist(.r$a[grep("^rx__sens_", names(.r$a))]))))
  })
})
