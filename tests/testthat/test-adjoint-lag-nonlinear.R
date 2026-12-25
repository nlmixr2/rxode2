rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A modeled alag() moves the dose along the time axis, so the jump of the state
  # with the lag is f(x-) - f(x+) at the landing time.  It is J*(x- - x+) only for
  # a right-hand side linear in x; with Michaelis-Menten elimination the lag
  # gradient of the discrete liblsoda adjoint was wrong.  Reference: Richardson
  # central differences of a tight dop853 solve, at times clear of the kinks.
  .lnTxt <- "d/dt(central) <- -Vm*central/(Km+central)\nalag(central) <- exp(tlag)"
  .lnP <- c(Vm = 8, Km = 5, tlag = log(0.7))
  .lnTwo <- paste(
    "d/dt(central) <- -Vm*central/(Km+central) - k12*central + k21*periph",
    "d/dt(periph) <- k12*central - k21*periph",
    "alag(central) <- exp(tlag)",
    "alag(periph) <- exp(tlag)",
    sep = "\n"
  )
  .lnTwoP <- c(Vm = 8, Km = 5, k12 = 0.3, k21 = 0.2, tlag = log(0.7))

  .lnCheck <- function(txt, ev, p, label, tol = 1e-6, methods = c("liblsodaadj", "dop853s")) {
    .fd <- .adjFd(txt, ev, p)
    for (.meth in methods) {
      .a <- rxSolveAdjointRk4(
        txt,
        ev,
        params = p,
        calcSens = names(p),
        method = .meth,
        atol = 1e-12,
        rtol = 1e-12
      )
      for (.cn in names(.fd)) {
        expect_lt(
          max(abs(.a[[.cn]] - .fd[[.cn]])) / max(abs(.fd[[.cn]]), 1),
          tol,
          label = paste(label, .meth, .cn)
        )
      }
    }
  }

  test_that("a lagged bolus into nonlinear elimination: one dose", {
    .ev <- et(amt = 100, cmt = "central") |> et(c(0.3, 1.5, 3, 6, 10))
    .lnCheck(.lnTxt, .ev, .lnP, "one dose")
  })

  test_that("a lagged bolus into nonlinear elimination: two doses", {
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 100, time = 8, cmt = "central") |>
      et(c(0.3, 1.5, 3, 6, 7, 8.4, 9.5, 12))
    .lnCheck(.lnTxt, .ev, .lnP, "two doses")
  })

  test_that("a lagged bolus into nonlinear elimination: two boluses landing together", {
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 50, cmt = "central") |>
      et(c(0.3, 1.5, 3, 6, 10))
    # (only liblsodaadj: the dop853s adjoint is off for coincident boluses)
    .lnCheck(.lnTxt, .ev, .lnP, "same cmt", methods = "liblsodaadj")
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 60, cmt = "periph") |>
      et(c(0.3, 1.5, 3, 6, 10))
    .lnCheck(.lnTwo, .ev, .lnTwoP, "two cmts", methods = "liblsodaadj")
  })

  test_that("a lagged bolus into nonlinear elimination: with a modeled f()", {
    .txt <- paste0(.lnTxt, "\nf(central) <- fd")
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 100, time = 8, cmt = "central") |>
      et(c(0.3, 1.5, 3, 6, 7, 8.4, 9.5, 12))
    .lnCheck(.txt, .ev, c(.lnP, fd = 0.8), "f and alag")
  })

  test_that("a lagged bolus into linear elimination is unchanged", {
    .txt <- "d/dt(central) <- -k*central\nalag(central) <- exp(tlag)"
    .ev <- et(amt = 100, cmt = "central") |>
      et(amt = 100, time = 8, cmt = "central") |>
      et(c(0.3, 1.5, 3, 6, 7, 8.4, 9.5, 12))
    .lnCheck(.txt, .ev, c(k = 0.2, tlag = log(0.7)), "linear")
  })

  test_that("a lagged bolus into nonlinear elimination: seeded gradient on z = (x, dx/deta), an eta in the lag", {
    skip_on_cran()
    # the tangents' equations read x nonlinearly; the lag reads the eta e1, which is also a parameter of the right-hand side
    .f <- c(
      central = "-exp(lvm+e1)*central/(exp(lkm) + central) - exp(lq)*central + 0.1*peri",
      peri = "exp(lq)*central - 0.1*peri"
    )
    .dp <- function(.e) paste(deparse(.e, width.cutoff = 500L), collapse = "")
    .ex <- lapply(.f, function(.r) parse(text = .r)[[1]])
    .l <- c("param(lvm, lkm, lq, tlag, e1)", sprintf("d/dt(%s) = %s", names(.f), .f))
    for (.c in names(.f)) {
      .t <- .dp(D(.ex[[.c]], "e1"))
      for (.j in names(.f)) {
        .t <- sprintf("%s + (%s)*rx_as_%s_e1", .t, .dp(D(.ex[[.c]], .j)), .j)
      }
      .l <- c(.l, sprintf("d/dt(rx_as_%s_e1) = %s", .c, .t))
    }
    .z <- paste(c(.l, "alag(central) = exp(tlag+e1)"), collapse = "\n")
    .zst <- c("central", "peri", "rx_as_central_e1", "rx_as_peri_e1")
    .pz <- c(lvm = log(8), lkm = log(5), lq = log(0.05), tlag = log(0.7), e1 = 0.1)
    .cs <- c("lvm", "lkm", "tlag", "e1")
    .tob <- c(1.13, 2.31, 4.07, 6.45, 9.29, 11.83, 15.61)
    .x <- .rxAdjointExpand(.z, .cs, slots = FALSE)
    .mx <- rxode2(.x$text)
    .jm <- .rxAdjointVjpModel(.mx, .x$jacComp$text)
    .jac <- list(model = .jm, row = .x$jacComp$row, col = .x$jacComp$col, val = .x$jacComp$val)
    .m <- rxode2(.z)
    .evs <- list(
      single = et(amt = 100, cmt = "central"),
      together = et(amt = 70, cmt = "central") |>
        et(amt = 30, cmt = "central") |>
        et(time = 8, amt = 50, cmt = "central") |>
        et(time = 8, amt = 20, cmt = "central")
    )
    for (.n in names(.evs)) {
      .ev <- .evs[[.n]] |> et(.tob)
      set.seed(11)
      .cv <- matrix(rnorm(length(.tob) * length(.zst)), length(.tob), length(.zst))
      .r <- .rxAdjointSeeded(
        .mx,
        .pz,
        .ev,
        NULL,
        .x$np,
        method = "liblsodaadj",
        atol = 1e-11,
        rtol = 1e-11,
        passes = list(list(.cv)),
        jac = .jac
      )
      expect_identical(as.integer(.r$ok), 1L)
      .sol <- function(q) {
        .s <- as.data.frame(rxSolve(.m, q, .ev, method = "dop853", atol = 1e-13, rtol = 1e-13))
        .s <- .s[.s$time %in% .tob, ]
        sum(.cv * as.matrix(.s[, .zst]))
      }
      .ref <- vapply(
        .cs,
        function(.c) {
          .d <- function(h) {
            .a <- .b <- .pz
            .a[[.c]] <- .a[[.c]] + h
            .b[[.c]] <- .b[[.c]] - h
            (.sol(.a) - .sol(.b)) / (2 * h)
          }
          (4 * .d(5e-4) - .d(1e-3)) / 3
        },
        0
      )
      .g <- as.numeric(.r$grad[[1]][[1]])
      expect_lt(max(abs(.g - .ref)) / max(abs(.ref)), 1e-6, label = paste(.n, "seeded z gradient"))
    }
  })
})
