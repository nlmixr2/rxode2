# The jumps of the eta tangents at the dosing records (helper-adjoint-tangent-jump.R): state blocks, declines, threads
rxTest({
  .t0 <- c("tcl", "tvm")
  .E <- c("eta.cl", "eta.F")
  .EL <- c(.E, "eta.lag")
  .FL <- c(.t0, "tF", "tlag", .EL)
  .m <- paste0(.tjOne, .tjF, .tjL)

  test_that("declared state blocks: the tangents' jumps feed the state's costate", {
    # a linear model: no equation of a tangent reads the states, and the sets seed the tangents only
    .b <- "
      cl <- exp(tcl + eta.cl); v <- exp(tv); ka <- exp(tka)
      d/dt(depot) <- -ka * depot
      d/dt(cent) <- ka * depot - cl / v * cent
    "
    .ev <- as.data.frame(.tjEv(
      et(amt = 100, cmt = "depot") |>
        et(amt = 60, time = 5, cmt = "cent") |>
        et(amt = 0.5, time = 3, cmt = "cent", evid = 6)
    ))
    .ev$id <- 1L
    for (.l in list(list(.tjF, "eta.F", "tF"), list(paste0(.tjF, .tjL), .EL[-1], c("tF", "tlag")))) {
      .txt <- .tjText(paste0(.b, .l[[1]]), .l[[2]])
      .cs <- c("tka", "tcl", .l[[3]], .l[[2]])
      .st <- rxModelVars(rxode2(.txt))$state
      .tan <- startsWith(.st, "rx_as_")
      withr::with_seed(4, .C <- matrix(rnorm(length(.tjObs) * length(.st)), length(.tjObs)))
      .C[, !.tan] <- 0
      .x <- .rxAdjointExpand(.txt, .cs, slots = FALSE, jac = FALSE)
      .z <- rxode2(.x$text)
      .jac <- c(
        list(model = .rxAdjointVjpModel(.z, .x$jacComp$text)),
        .x$jacComp[c("row", "col", "val", "h2")],
        list(
          blk = t(vapply(.l[[2]], function(e) match(paste0("rx_as_", .st, "_", e), .st, 0L) - 1L, integer(length(.st))))
        )
      )
      .run <- function(jac) {
        do.call(
          .rxAdjointSeeded,
          c(
            list(.z, .tjP, .ev, NULL, .x$np, passes = list(list(list(.C), list(2 * .C), list(.C)))),
            list(method = "liblsodaadj", jac = jac),
            .tjCtl
          )
        )
      }
      .d <- .run(.jac[names(.jac) != "blk"])
      .g <- .run(.jac)
      expect_equal(as.integer(c(.d$ok, .g$ok)), c(1L, 1L))
      for (.k in 1:3) {
        expect_lt(.tjErr(.g$grad[[1]][[.k]][1, ], .d$grad[[1]][[.k]][1, ]), 1e-10, label = paste(.l[[3]][1], .k))
      }
    }
  })

  test_that("a steady-state dose while a compartment is off", {
    .off <- et(amt = 100, cmt = "depot") |> et(amt = 0, time = 1, cmt = "-depot", evid = 2)
    for (.s in 1:2) {
      for (.d in c(0, 2)) {
        .e <- if (.d > 0) {
          et(.off, amt = 60, time = 2, cmt = "cent", dur = .d, ss = .s, ii = 6)
        } else {
          et(.off, amt = 60, time = 2, cmt = "cent", ss = .s, ii = 6)
        }
        .r <- .tjBoth(
          paste0(.tjOral, .tjF),
          .E,
          c("tka", "tcl", "tF", .E),
          .tjEv(.e),
          fd = TRUE,
          fwd2 = FALSE,
          me = c(.tjM, "ros4s", "radauiia5s"),
          ssAtol = 1e-13,
          ssRtol = 1e-13,
          maxSS = 20000L
        )
        expect_equal(as.integer(.r$ok), 1L)
        expect_lt(.tjErr(.r$grad, .r$fd), 1e-6, label = paste("ss", .s, "dur", .d))
      }
    }
  })

  test_that("steady state without an eta in a modifier", {
    .ss <- .tjEv(et(amt = 30, cmt = "cent", ss = 1, ii = 6))
    .tjExpect("theta in f()", paste0(.tjOne, "\nf(cent) <- exp(tF)"), "eta.cl", c(.t0, "tF", "eta.cl"), .ss)
    .tjExpect("no modifier", .tjOne, "eta.cl", c(.t0, "eta.cl"), .ss)
  })

  test_that("an eta that is in a modifier at some doses only is seen at each of them", {
    .cov <- function(e) {
      .d <- as.data.frame(.tjEv(e))
      .d$WT <- as.numeric(.d$time >= 4.7) # (0 at the first dose)
      .d
    }
    .f <- "\nf(cent) <- exp(tF + eta.F * WT)"
    .ft <- "\nf(cent) <- exp(tF + eta.F * WT - 0.05 * t)\nalag(cent) <- exp(tlag + eta.lag * WT)"
    .two <- .cov(et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent"))
    .ss <- .cov(et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent", ss = 1, ii = 12))
    .r <- .tjBoth(paste0(.tjOne, .ft), .EL[-1], .FL[-5], .two, fd = TRUE, fwd2 = FALSE)
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
    .r <- .tjBoth(paste0(.tjOne, .f), .E[-1], c(.t0, "tF", "eta.F"), .ss, fd = TRUE, fwd2 = FALSE)
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-6)
    .r <- .tjBoth(paste0(.tjOne, .f), .E[-1], c(.t0, "tF", "eta.F"), .two, fd = TRUE, fwd2 = FALSE)
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
  })

  test_that("a tangent state left out: declined where a dose moves the tangents, right elsewhere", {
    # (depot does not depend on eta.cl, so its tangent is zero)
    .less <- function(base, dirs) {
      .l <- strsplit(.tjText(base, dirs), "\n", fixed = TRUE)[[1]]
      .l <- .l[!startsWith(.l, "d/dt(rx_as_depot_eta.cl)")]
      gsub("rx_as_depot_eta.cl", "0", paste(.l, collapse = "\n"), fixed = TRUE)
    }
    .run <- function(txt, ev, cs, n) {
      .ev <- as.data.frame(ev)
      .ev$id <- 1L
      .C <- matrix(1, length(.tjObs), n)
      .g <- NULL
      utils::capture.output(.g <- do.call(rxSolveAdjointSeeded, c(list(txt, .ev, .tjP, cs, list(list(.C))), .tjCtl)))
      .g
    }
    .cs <- c(.t0, "eta.cl")
    .b <- et(amt = 100, cmt = "depot") |> et(amt = 30, time = 2, cmt = "cent")
    .a <- .run(.less(.tjOral, "eta.cl"), .tjEv(.b), .cs, 3)
    expect_equal(as.integer(.a$ok), 1L)
    expect_equal(.a$grad, .run(.tjText(.tjOral, "eta.cl"), .tjEv(.b), .cs, 4)$grad, tolerance = 1e-9)
    .r <- .tjEv(et(.b, amt = 20, time = 4, cmt = "cent", evid = 5))
    expect_equal(as.integer(.run(.less(.tjOral, "eta.cl"), .r, .cs, 3)$ok), 0L)
    expect_error(
      .run(.less(paste0(.tjOral, .tjF), .E), .tjEv(.b), c(.t0, "tF", .E), 5),
      "need a tangent state of every state"
    )
  })

  test_that("dosed copies of the tangents: a steady-state infusion is declined", {
    .b <- "cl <- exp(tcl + eta.cl); v <- exp(tv); d/dt(cent) <- -cl / v * cent; dur(cent) <- exp(tdur + eta.d)"
    .z <- .adjDoseZText(.b, "eta.d", "infusion")$txt
    .o <- c(3, 9, 14, 24)
    .ev <- as.data.frame(et(et(amt = 100, time = 6, cmt = "cent", rate = -2, ii = 12, ss = 2), .o))
    .ev$id <- 1L
    .C <- matrix(1, length(.o), length(rxModelVars(rxode2(.z))$state))
    .ok <- function(dur) {
      .p <- .tjP
      .p["tdur"] <- log(dur) - .p["eta.d"]
      .g <- NULL
      utils::capture.output(.g <- do.call(rxSolveAdjointSeeded, c(list(.z, .ev, .p, "tdur", list(list(.C))), .tjCtl)))
      as.integer(.g$ok)
    }
    expect_equal(.ok(3), 0L)
    expect_equal(.ok(15), 0L)
  })

  test_that("a model without a dosing modifier: plain doses, and records that still move the tangents", {
    .cs <- c(.t0, "eta.cl")
    .plain <- et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent", rate = 35)
    .tjExpect("plain", .tjOne, "eta.cl", .cs, .tjEv(.plain))
    .tjExpect("steady state", .tjOne, "eta.cl", .cs, .tjEv(et(amt = 30, cmt = "cent", ss = 1, ii = 6)))
    .tjExpect("replace", .tjOne, "eta.cl", .cs, .tjEv(et(.plain, amt = 20, time = 4, cmt = "cent", evid = 5)))
    .tjExpect("multiply", .tjOne, "eta.cl", .cs, .tjEv(et(.plain, amt = 0.4, time = 4, cmt = "cent", evid = 6)))
    .tjExpect("off", .tjOne, "eta.cl", .cs, .tjEv(et(.plain, amt = 0, time = 4, cmt = "-cent", evid = 2)))
    .tjExpect("reset", .tjOne, "eta.cl", .cs, .tjEv(et(.plain, time = 4, evid = 3)))
  })

  test_that("threads and repeated solves give identical gradients", {
    .txt <- .tjText(paste0(.m, .tjR), c(.EL, "eta.r"))
    .cs <- c(.t0, "tF", "tlag", "trate", .EL, "eta.r")
    .e <- as.data.frame(.tjEv(et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent", rate = -1)))
    .ev <- do.call(
      rbind,
      lapply(1:8, function(i) {
        .e$id <- i
        .e$amt <- .e$amt * (1 + i / 10)
        .e
      })
    )
    .C <- rep(list(matrix(1, length(.tjObs), 5)), 8)
    for (.me in .tjM) {
      .run <- function(n) {
        .old <- getRxThreads()
        on.exit(setRxThreads(.old))
        setRxThreads(n)
        do.call(rxSolveAdjointSeeded, c(list(.txt, .ev, .tjP, .cs, list(.C), method = .me), .tjCtl))
      }
      .g1 <- .run(1L)
      expect_true(all(.g1$ok == 1))
      expect_identical(.run(1L)$grad, .g1$grad)
      expect_identical(.run(4L)$grad, .g1$grad)
    }
  })

  test_that("an infusion that stops while another compartment is off", {
    .ev <- .tjEv(et(amt = 100, rate = 20, cmt = "depot") |> et(amt = 0, time = 2, cmt = "-cent", evid = 2))
    .me <- c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")
    .r <- .tjBoth(
      paste0(.tjOral, .tjFd),
      "eta.F",
      c("tka", "tcl", "tF", "eta.F"),
      .ev,
      fd = TRUE,
      fwd2 = FALSE,
      me = .me
    )
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
  })
})
