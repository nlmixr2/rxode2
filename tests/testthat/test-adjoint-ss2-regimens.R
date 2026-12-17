rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # Several ss = 2 (superposition) doses of one subject: every dose of another regimen (interval, amount, compartment,
  # rate or duration, lag) has its own steady-state record, the same regimen again shares one.  So has a later
  # ss = 1 dose of another regimen.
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

  .txtL <- paste0(.txt, "\nalag(depot) <- tl")
  .pL <- c(.p, tl = 0.5)
  .s1 <- function(e, a, i, t) e |> et(amt = a, cmt = "depot", time = t, ss = 1, ii = i)

  .right <- list(
    list(.txt, .p, "one", .s2(.b(), 100, 24, 6) |> et(.obs)),
    list(.txt, .p, "same twice", .s2(.s2(.b(), 100, 24, 6), 100, 24, 18) |> et(.obs)),
    list(.txt, .p, "same three times", .s2(.s2(.s2(.b(), 100, 24, 6), 100, 24, 14), 100, 24, 22) |> et(.obs)),
    list(.txt, .p, "interval", .s2(.s2(.b(), 100, 24, 6), 100, 12, 18) |> et(.obs)),
    list(.txt, .p, "amount", .s2(.s2(.b(), 100, 24, 6), 70, 24, 18) |> et(.obs)),
    list(.txt, .p, "interval and amount", .s2(.s2(.b(), 100, 24, 6), 70, 12, 18) |> et(.obs)),
    list(.txt, .p, "compartment", .s2(.s2(.b(), 100, 24, 6), 70, 24, 18, cmt = "center") |> et(.obs)),
    list(.txt, .p, "bolus then infusion", .s2(.s2(.b(), 100, 24, 6), 70, 24, 18, rate = 20) |> et(.obs)),
    list(.txt, .p, "rate", .s2(.s2(.b(), 100, 24, 6, rate = 25), 100, 24, 18, rate = 20) |> et(.obs)),
    list(.txt, .p, "duration", .s2(.s2(.b(), 100, 24, 6, dur = 4), 100, 24, 18, dur = 3) |> et(.obs)),
    list(.txt, .p, "three regimens", .s2(.s2(.s2(.b(), 100, 24, 6), 70, 12, 14), 40, 8, 22) |> et(.obs)),
    list(.txt, .p, "A B A", .s2(.s2(.s2(.b(), 100, 24, 6), 70, 12, 14), 100, 24, 22) |> et(.obs)),
    list(
      .txt,
      .p,
      "after other doses",
      .s2(et(.b(), amt = 20, cmt = "depot", time = 3), 100, 24, 6) |>
        et(amt = 30, cmt = "depot", time = 12) |>
        .s2(70, 12, 18) |>
        et(.obs)
    ),
    list(.txt, .p, "ss = 1 then another ss = 2", .s1(.b(), 100, 24, 6) |> .s2(70, 12, 18) |> et(.obs)),
    list(.txt, .p, "ss = 1 then the same ss = 2", .s1(.b(), 100, 24, 6) |> .s2(100, 24, 18) |> et(.obs)),
    list(.txt, .p, "ss = 2 then the same ss = 1", .s2(.b(), 100, 24, 6) |> .s1(100, 24, 18) |> et(.obs)),
    list(
      .txt,
      .p,
      "ss = 1 and ss = 2 at one time",
      et(amt = 100, cmt = "depot", time = 0, ss = 1, ii = 24) |> .s2(70, 12, 0) |> et(.obs)
    ),
    list(
      .txt,
      .p,
      "ss = 2 and ss = 1 at one time",
      et(amt = 70, cmt = "depot", time = 0, ss = 2, ii = 12) |> .s1(100, 24, 0) |> et(.obs)
    ),
    list(.txt, .p, "ss = 1 and ss = 2 at one later time", .s1(.b(), 100, 24, 6) |> .s2(70, 12, 6) |> et(.obs)),
    list(
      .txt,
      .p,
      "the same infusion twice",
      .s2(.s2(.b(), 100, 24, 6, rate = 25), 100, 24, 18, rate = 25) |> et(.obs)
    ),
    list(.txtL, .pL, "lag, amount", .s2(.s2(.b(), 100, 24, 6), 70, 24, 18) |> et(.obs)),
    list(.txtL, .pL, "lag, interval", .s2(.s2(.b(), 100, 24, 6), 100, 12, 18) |> et(.obs)),
    list(.txt, .p, "then an ss = 1 dose of another regimen", .s2(.b(), 100, 24, 6) |> .s1(70, 12, 18) |> et(.obs)),
    list(.txt, .p, "two ss = 1 regimens", .b() |> .s1(100, 24, 6) |> .s1(70, 12, 18) |> et(.obs))
  )
  for (.c in .right) {
    local({
      .c <- .c
      test_that(paste("ss = 2 regimens, gradient against differences:", .c[[3]]), {
        .fd <- .adjFd(.c[[1]], .c[[4]], .c[[2]])
        .r <- .run(.c[[1]], .c[[4]], .c[[2]])
        expect_false(any(grepl("declined", .r$warn)))
        expect_lt(.err(.r$a, .fd), 1e-7)
      })
    })
  }

  # a steady-state infusion of exactly ii under equations that read the time is declined: its reason is kept
  test_that("the adjoint decline reason is kept when messages are silenced (#2604)", {
    .txtT <- paste(
      "d/dt(cent) <- -exp(lk)*cent*(1 + 0.3*sin(t)) - 0.6*cent + 0.3*per",
      "d/dt(per) <- 0.6*cent - 0.3*per",
      "f(cent) <- 0.7*exp(tf)",
      sep = "\n"
    )
    .pT <- c(lk = -2, tf = 0)
    .e <- et(time = 7, amt = 90, rate = 30, ii = 3, ss = 1, cmt = "per") |> et(c(9, 12))
    .am <- .rxAdjointModel(.txtT, names(.pT), stiff = .rxAdjointMethodStiff("liblsodaadj"))
    rxSetSilentErr(1L)
    withr::defer(rxSetSilentErr(0L))
    expect_silent(.a <- rxSolve(.am$model, .e, params = .pT, method = "liblsodaadj"))
    expect_true(all(is.na(unlist(as.data.frame(.a)[grep("^rx__sens_", names(.a))]))))
    expect_true(any(grepl("^\\[adjoint sensitivities declined: ", .rxSolveWarnLast())))
  })

  test_that("ss = 2 regimens: one and four threads give identical gradients", {
    .ev <- do.call(
      rbind,
      lapply(1:4, function(i) {
        .e <- .s2(.s2(.b(), 100, 24, 6), c(70, 60, 50, 40)[i], c(12, 24, 8, 12)[i], 18) |> et(.obs)
        .d <- as.data.frame(.e)
        .d$id <- i
        .d
      })
    )
    .g <- function(n) {
      .m <- utils::capture.output(
        .a <- rxSolveAdjointRk4(
          .txt,
          .ev,
          params = .p,
          calcSens = names(.p),
          method = "liblsodaadj",
          atol = 1e-10,
          rtol = 1e-10,
          ssAtol = 1e-13,
          ssRtol = 1e-13,
          maxSS = 50000,
          cores = n
        ),
        type = "output"
      )
      .a
    }
    .a1 <- .g(1L)
    .a4 <- .g(4L)
    expect_identical(.a1, .a4)
    expect_true(all(is.finite(unlist(.a1[grep("^rx__sens_", names(.a1))]))))
  })

  test_that("ss = 2 doses that differ only in their lag each have their own steady state", {
    # alag() reads a covariate at the dose's own record: the same dose, interval and compartment, another lag
    .txtLg <- paste0(.txt, "\nalag(depot) <- LG")
    .ev <- as.data.frame(.s2(.s2(.b(), 100, 24, 6), 100, 24, 18) |> et(.obs))
    .ev$LG <- ifelse(.ev$time < 18, 0.5, 1.5)
    .fd <- .adjFd(.txtLg, .ev, .p)
    .r <- .run(.txtLg, .ev, .p)
    expect_false(any(grepl("declined", .r$warn)))
    expect_lt(.err(.r$a, .fd), 1e-7)
  })

  # Several ss = 2 doses with different regimens: each adds its own regimen's
  # steady state, so each needs its own dY_ss_new/dtheta (issue #2266).
  .obsR <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 30, 40)

  .check <- function(ev) {
    .ref <- .adjFd(.txt, ev, .p)
    for (.m in c("rk4s", "ros4s", "radauiia5s", "dop853s", "dop853s+ros4s")) {
      .a <- rxSolveAdjointRk4(
        .txt,
        ev,
        params = .p,
        calcSens = names(.p),
        method = .m,
        atol = 1e-10,
        rtol = 1e-10,
        hmin = if (.m == "rk4s") 0.001 else 0,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 50000
      )
      expect_equal(nrow(.a), length(.ref[[1]]), label = paste(.m, "rows"))
      for (.cn in names(.ref)) {
        expect_lt(max(abs(.a[[.cn]] - .ref[[.cn]])), 1e-6, label = paste(.m, .cn))
      }
    }
  }

  test_that("two ss = 2 boluses with different regimens match central differences", {
    .check(
      et(amt = 50, cmt = "depot") |>
        et(amt = 100, cmt = "depot", time = 6, ss = 2, ii = 24) |>
        et(amt = 70, cmt = "depot", time = 18, ss = 2, ii = 12) |>
        et(.obsR)
    )
  })

  test_that("an ss = 2 bolus then an ss = 2 infusion into another compartment match central differences", {
    .check(
      et(amt = 50, cmt = "depot") |>
        et(amt = 100, cmt = "depot", time = 6, ss = 2, ii = 24) |>
        et(amt = 60, rate = 20, cmt = "center", time = 18, ss = 2, ii = 12) |>
        et(.obsR)
    )
  })

  test_that("an ss = 2 bolus then a full-interval ss = 2 infusion match central differences", {
    .check(
      et(amt = 50, cmt = "depot") |>
        et(amt = 100, cmt = "depot", time = 6, ss = 2, ii = 24) |>
        et(amt = 120, rate = 10, cmt = "center", time = 18, ss = 2, ii = 12) |>
        et(.obsR)
    )
  })

  test_that("records at the time of an ss = 2 dose that opens the solve", {
    # (the reversal takes the dose at its place: a multiply before it scales the state before it, not the added one)
    for (.r in c(0, 55)) {
      for (.x in list(c(6, 1.78), c(5, 3))) {
        .e <- data.frame(
          time = c(0, 0, 0, 5, 12),
          evid = c(1, .x[1], 1, 0, 0),
          amt = c(20, .x[2], 55, 0, 0),
          rate = c(0, 0, .r, 0, 0),
          ss = c(0, 0, 2, 0, 0),
          ii = c(0, 0, 4, 0, 0),
          cmt = "center"
        )
        .adjExpect(.txt, .e, .p, fwd = TRUE)
        .adjExpect(.txt, .e[-1, ], .p, fwd = TRUE)
      }
    }
  })

  test_that("a steady state does not bring back the initial value of a compartment that is off", {
    .txt <- "d/dt(cent) <- -exp(lk)*cent - 0.5*cent + 0.25*per\nd/dt(per) <- 0.5*cent - 0.25*per\nper(0) <- 2*exp(lv)"
    for (.ss in 1:2) {
      .e <- data.frame(
        time = c(0, 1, 2, 2, 3, 5),
        amt = c(50, 0, 0, 44, 0, 0),
        evid = c(1, 0, 2, 1, 0, 0),
        cmt = c("cent", "cent", "-per", "cent", "cent", "cent"),
        ii = c(0, 0, 0, 4, 0, 0),
        ss = c(0, 0, 0, .ss, 0, 0)
      )
      .adjExpect(.txt, .e, c(lk = -1, lv = 1), fwd = TRUE)
    }
  })

  test_that("sensitivities leave the solution of an infusion as long as ii alone, also when the equations read the time", {
    .txt <- paste(
      "d/dt(cent) <- -exp(lk)*cent*(1 + 0.3*sin(t)) - 0.6*cent + 0.3*per",
      "d/dt(per) <- 0.6*cent - 0.3*per",
      sep = "\n"
    )
    .e <- et(time = 7, amt = 90, rate = 30, ii = 3, ss = 1, cmt = "per") |> et(c(9, 12))
    for (.f in c("f(cent) <- 0.7*exp(tf)", "f(per) <- exp(tf)")) {
      .m <- paste(.txt, .f, sep = "\n")
      .p <- c(lk = -2, tf = 0)
      .s <- .adjFdSolve(rxode2(.m, calcSens = names(.p)), .e, .p)
      expect_equal(.s$per, .adjFdSolve(rxode2(.m), .e, .p)$per, tolerance = 1e-9)
      .fd <- .adjFd(.m, .e, .p, cs = "lk")
      expect_equal(.s$rx__sens_per_BY_lk__, .fd$rx__sens_per_BY_lk__, tolerance = 1e-6)
      for (.me in c("liblsodaadj", "dop853s")) {
        # no value: an error, or NA with the reason
        .a <- tryCatch(suppressWarnings(.run(.m, .e, .p, .me)$a$rx__sens_per_BY_lk__), error = function(e) NA)
        expect_true(all(is.na(.a)), label = paste(.f, .me))
      }
    }
  })
})
