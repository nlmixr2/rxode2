rxTest({
  # history 10*exp(-p*t), continuous with y(0) = 10
  .pars <- c(p = 0.5, tau = 2)
  .solve <- function(.m, .p, .ev) {
    as.data.frame(rxSolve(.m, .p, .ev, method = "dop853", atol = 1e-12, rtol = 1e-12, cores = 1L))
  }
  .sens <- function(.q) paste0("rx__sens_y2_BY_", paste(.q, collapse = "_BY_"), "__")
  # each order against central differences of the order below it
  .expectOrders <- function(.mod, .ev, .nm, .order) {
    .args <- list(.mod, calcSens = .nm, calcJac = TRUE)
    if (.order > 1L) {
      .args$calcSens2 <- .nm
    }
    if (.order > 2L) {
      .args$calcSens3 <- .nm
    }
    .m <- do.call(rxode2, .args)
    .p <- .pars[.nm]
    .s <- .solve(.m, .p, .ev)
    for (.o in seq_len(.order)) {
      .grid <- as.matrix(expand.grid(rep(list(.nm), .o), stringsAsFactors = FALSE))
      for (.i in seq_len(nrow(.grid))) {
        .q <- .grid[.i, ]
        .below <- if (.o == 1L) "y2" else .sens(.q[-.o])
        .up <- .dn <- .p
        .up[.q[.o]] <- .up[.q[.o]] + 1e-4
        .dn[.q[.o]] <- .dn[.q[.o]] - 1e-4
        .fd <- (.solve(.m, .up, .ev)[[.below]] - .solve(.m, .dn, .ev)[[.below]]) / 2e-4
        expect_equal(.s[[.sens(.q)]], .fd, tolerance = 1e-6, info = paste(.q, collapse = " "))
      }
    }
  }

  test_that("a parameter-dependent delay carries the slope of past() (#2780)", {
    .mod <- "y(0)<-10\nd/dt(y) <- -0.2*y\nd/dt(y2) <- -0.1*y2+delay(y,tau)\npast(y,tau)<-10*exp(-p*t)"
    # before and after the breaking point t = tau
    .expectOrders(.mod, et(c(0.5, 1, 1.9, 4, 8)), c("p", "tau"), 1L)
    .expectOrders(.mod, et(c(0.5, 1, 1.9)), c("p", "tau"), 2L)
  })

  test_that("f() reads past() through delay() up to third order (#2780)", {
    .mod <- "y(0)<-10\nd/dt(y) <- -0.2*y\nd/dt(y2) <- -0.1*y2\nf(y2) <- delay(y, tau+5)^2\npast(y,tau+5)<-10*exp(-p*t)"
    .nm <- c("p", "tau")
    .m <- rxode2(.mod, calcSens = .nm, calcSens2 = .nm, calcSens3 = .nm, calcJac = TRUE)
    .s <- .solve(.m, .pars, et(amt = 3, time = 5, cmt = "y2") |> et(c(4, 6, 8)))
    .decay <- c(0, exp(-0.1 * c(1, 3)))
    for (.o in 1:3) {
      .grid <- as.matrix(expand.grid(rep(list(.nm), .o), stringsAsFactors = FALSE))
      for (.i in seq_len(nrow(.grid))) {
        .d <- Reduce(stats::D, .grid[.i, ], quote(300 * exp(2 * p * tau)))
        expect_equal(
          .s[[.sens(.grid[.i, ])]],
          eval(.d, as.list(.pars)) * .decay,
          tolerance = 1e-6,
          info = paste(.grid[.i, ], collapse = " ")
        )
      }
    }
  })

  test_that("the arrival a modeled alag() moves reads the slope of past() (#2780)", {
    .mod <- "y(0)<-10\nd/dt(y) <- -0.2*y\nd/dt(y2) <- 0\nf(y2) <- delay(y, 7)\nalag(y2) <- l\npast(y,7)<-10*exp(-0.5*t)"
    .m <- rxode2(.mod, calcSens = "l", calcJac = TRUE)
    .s <- .solve(.m, c(l = 0.7), et(amt = 3, time = 5, cmt = "y2") |> et(8))
    expect_equal(.s$rx__sens_y2_BY_l__, -0.5 * 3 * 10 * exp(-0.5 * (5.7 - 7)), tolerance = 1e-8)
  })

  test_that("the slope of past() is read only where the history is defined (#2780)", {
    # not a number before t = -tau
    .mod <- "y(0)<-10+p*2^1.5\nd/dt(y) <- -0.2*y\nd/dt(y2) <- -0.1*y2+delay(y,tau)\npast(y,tau)<-10+p*(t+2)^1.5"
    .m <- rxode2(.mod, calcSens = "tau", calcJac = TRUE)
    .m0 <- rxode2(.mod)
    .ev <- et(c(0.5, 1, 1.9))
    .s <- .solve(.m, .pars, .ev)
    # only a smaller tau keeps the lookup in the history
    .y <- lapply(0:2, function(.k) .solve(.m0, .pars - c(0, .k * 1e-3), .ev)$y2)
    .fd <- (3 * .y[[1]] - 4 * .y[[2]] + .y[[3]]) / 2e-3
    expect_equal(.s$rx__sens_y2_BY_tau__, .fd, tolerance = 1e-4)
  })

  test_that("third-order sensitivities read the third derivative of past() (#2780)", {
    .mod <- "y(0)<-10\nd/dt(y) <- -0.2*y\nd/dt(y2) <- -0.1*y2+p*delay(y,2)\npast(y,2)<-10*exp(-p*t)"
    .expectOrders(.mod, et(c(0.5, 1, 1.9, 4, 8)), "p", 3L)
  })
})
