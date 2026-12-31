rxTest({
  # Initial amounts (cmt(0)) on the linCmt() compartments (#1843): a fixed
  # amount or one that depends on the parameters (an initial concentration,
  # central(0) <- c0*v), checked against the ODE twin; the per-origin reads
  # keep them out of the doses (-9/-10) and give their sensitivity (-11).

  .ip <- c(
    tcl = log(4),
    tv = log(20),
    tka = log(1.1),
    tq = log(2),
    tv2 = log(50),
    tq2 = log(1),
    tv3 = log(80),
    tc0 = log(2.5)
  )

  .ipLin <- function(ncmt, oral0) {
    .pars <- c("cl, v, 0, 0, 0, 0", "cl, v, qq, v2, 0, 0", "cl, v, qq, v2, q2, v3")[ncmt]
    .ka <- if (oral0) "ka" else "0"
    function(w1, w2) {
      sprintf("linCmtB(rx__PTR__, t, %d, %d, %d, %s, %s, 1, %s, %s)", ncmt + oral0, ncmt, oral0, w1, w2, .pars, .ka)
    }
  }

  .ipHead <- "
    cl <- exp(tcl); v <- exp(tv); qq <- exp(tq); v2 <- exp(tv2)
    q2 <- exp(tq2); v3 <- exp(tv3); ka <- exp(tka); c0 <- exp(tc0)
  "

  # the ODE twin of the linCmt() model, with the same initial amount
  .ipOde <- function(ncmt, oral0, ini) {
    .d <- c(
      if (oral0) "d/dt(depot) <- -ka*depot",
      sprintf(
        "d/dt(central) <- %s - cl/v*central%s",
        if (oral0) "ka*depot" else "0",
        c(
          "",
          " - qq/v*central + qq/v2*peripheral1",
          " - qq/v*central + qq/v2*peripheral1 - q2/v*central + q2/v3*peripheral2"
        )[ncmt]
      ),
      if (ncmt >= 2) "d/dt(peripheral1) <- qq/v*central - qq/v2*peripheral1",
      if (ncmt >= 3) "d/dt(peripheral2) <- q2/v*central - q2/v3*peripheral2"
    )
    rxode2(paste(c(.ipHead, .d, ini, "cp <- central/v"), collapse = "\n"))
  }

  .ipEv <- function(oral0) {
    et(amt = 100, ii = 12, addl = 1, cmt = if (oral0) "depot" else "central") |>
      et(c(0.5, 1, 2, 4, 8, 12, 13, 18, 24))
  }

  .ipCmts <- function(ncmt, oral0) {
    c(if (oral0) "depot", "central", if (ncmt >= 2) "peripheral1", if (ncmt >= 3) "peripheral2")
  }

  test_that("linCmt() accepts cmt(0) on depot, central and the peripherals and matches the ODE twin", {
    .skipIfNoLinCmtInits()
    for (.oral0 in 0:1) {
      for (.ncmt in 1:3) {
        .e <- .ipEv(.oral0)
        for (.cmt in .ipCmts(.ncmt, .oral0)) {
          for (.ini in c(sprintf("%s(0) <- 50", .cmt), sprintf("%s(0) <- c0*v", .cmt))) {
            .lin <- rxode2(paste(c(.ipHead, .ini, sprintf("cp <- %s", .ipLin(.ncmt, .oral0)("-1", "-1"))), collapse = "\n"))
            .ode <- .ipOde(.ncmt, .oral0, .ini)
            .a <- rxSolve(.lin, .e, params = .ip)
            .b <- rxSolve(.ode, .e, params = .ip, atol = 1e-12, rtol = 1e-12)
            expect_equal(.a$cp, .b$cp, tolerance = 1e-6, info = paste(.ncmt, .oral0, .ini))
          }
        }
      }
    }
  })

  test_that("cmt(0) also works with linCmt() and with the compartment declared first", {
    .skipIfNoLinCmtInits()
    .lin <- rxode2({
      cl <- exp(tcl)
      v <- exp(tv)
      ka <- exp(tka)
      c0 <- exp(tc0)
      central(0) <- c0 * v
      cp <- linCmt()
    })
    .ode <- .ipOde(1L, 1L, "central(0) <- c0*v")
    .e <- .ipEv(1L)
    .a <- rxSolve(.lin, .e, params = .ip)
    .b <- rxSolve(.ode, .e, params = .ip, atol = 1e-12, rtol = 1e-12)
    expect_equal(.a$cp, .b$cp, tolerance = 1e-6)
  })

  test_that("the linCmt() sensitivity states still refuse cmt(0)", {
    .out <- capture.output(
      expect_error(
        rxode2({
          cl <- 4
          v <- 20
          rx__sens_central_BY_p1(0) <- 1
          cp <- linCmtB(rx__PTR__, t, 1, 1, 0, -1, -1, 1, cl, v, 0, 0, 0, 0, 0)
        }),
        "syntax errors"
      )
    )
    expect_true(any(grepl("rx__sens_central_BY_p1(0)' are not supported in linCmt", .out, fixed = TRUE)))
  })

  test_that("the per-origin reads never book an initial amount as a dose", {
    .skipIfNoLinCmtInits()
    # the issue's case: a depot dose, central starting at 50
    for (.ncmt in 1:3) {
      .b <- .ipLin(.ncmt, 1L)
      .m <- function(ini) {
        rxode2(paste(
          c(
            .ipHead,
            ini,
            "f(depot) <- 1",
            sprintf("cp <- %s", .b("-1", "-1")),
            sprintf("dF0 <- %s", .b("-10", 7)),
            sprintf("dF1 <- %s", .b("-10", 15))
          ),
          collapse = "\n"
        ))
      }
      .e <- .ipEv(1L)
      .a <- rxSolve(.m("central(0) <- c0*v"), .e, params = .ip)
      .z <- rxSolve(.m(""), .e, params = .ip)
      expect_equal(.a$dF1, rep(0, nrow(.a)), info = paste(.ncmt))
      expect_equal(.a$dF0, .z$dF0, tolerance = 1e-10, info = paste(.ncmt))
    }
  })

  test_that("linCmtB(-11) gives the gradient of an initial concentration", {
    .skipIfNoLinCmtInits()
    # A0 = c0*v: d cp / d tv = v * (-2 read for v) + c0*v * (-11 read), and
    # d cp / d tc0 = c0*v * (-11 read)
    .fd <- function(m, e, par, h = 1e-6) {
      .p1 <- .ip
      .p1[[par]] <- .ip[[par]] + h
      .p0 <- .ip
      .p0[[par]] <- .ip[[par]] - h
      (rxSolve(m, e, params = .p1)$cp - rxSolve(m, e, params = .p0)$cp) / (2 * h)
    }
    for (.oral0 in 0:1) {
      for (.ncmt in 1:3) {
        .q <- .oral0 # central
        .b <- .ipLin(.ncmt, .oral0)
        .m <- rxode2(paste(
          c(
            .ipHead,
            "central(0) <- c0*v",
            sprintf("cp <- %s", .b("-1", "-1")),
            sprintf("dv <- %s", .b("-2", "1")),
            sprintf("dA0 <- %s", .b("-11", .q * 8 + 7))
          ),
          collapse = "\n"
        ))
        .e <- .ipEv(.oral0)
        .s <- rxSolve(.m, .e, params = .ip)
        .v <- exp(.ip[["tv"]])
        .c0 <- exp(.ip[["tc0"]])
        expect_false(anyNA(.s$dA0))
        expect_equal(.s$dA0 * .c0 * .v, .fd(.m, .e, "tc0"), tolerance = 1e-6, info = paste(.ncmt, .oral0))
        expect_equal(.s$dv * .v + .s$dA0 * .c0 * .v, .fd(.m, .e, "tv"), tolerance = 1e-6, info = paste(.ncmt, .oral0))
      }
    }
  })

  test_that("each subject's own initial amount is kept out of the dose reads", {
    .skipIfNoLinCmtInits()
    .b <- .ipLin(1L, 1L)
    .m <- rxode2(paste(
      c(
        .ipHead,
        "central(0) <- c0*v",
        "f(depot) <- 1",
        sprintf("cp <- %s", .b("-1", "-1")),
        sprintf("dF1 <- %s", .b("-10", 15)),
        sprintf("dA0 <- %s", .b("-11", 15))
      ),
      collapse = "\n"
    ))
    .e <- et(amt = 100, cmt = "depot") |>
      et(c(1, 2, 4, 8)) |>
      et(id = 1:3)
    .pp <- data.frame(id = 1:3, tc0 = log(c(0.5, 2.5, 10)))
    for (.n in names(.ip)[names(.ip) != "tc0"]) {
      .pp[[.n]] <- .ip[[.n]]
    }
    .s <- rxSolve(.m, .e, params = .pp)
    expect_equal(.s$dF1, rep(0, nrow(.s)))
    # the initial amount's own propagation does not depend on its size
    .d <- split(.s$dA0, .s$id)
    expect_equal(.d[[1]], .d[[2]])
    expect_equal(.d[[1]], .d[[3]])
  })

  test_that("an EVID 3 reset re-reads the initial amounts with the reset record's covariates", {
    .skipIfNoLinCmtInits()
    .b <- .ipLin(1L, 1L)
    .m <- rxode2(paste(
      c(
        .ipHead,
        "central(0) <- c0*wt",
        "f(depot) <- 1",
        sprintf("cp <- %s", .b("-1", "-1")),
        sprintf("dF1 <- %s", .b("-10", 15))
      ),
      collapse = "\n"
    ))
    .ode <- .ipOde(1L, 1L, "central(0) <- c0*wt")
    .d <- data.frame(
      id = 1L,
      time = c(0, 1, 2, 4, 8, 12, 12, 13, 14, 18),
      evid = c(1L, 0L, 0L, 0L, 0L, 3L, 1L, 0L, 0L, 0L),
      amt = c(100, 0, 0, 0, 0, 0, 100, 0, 0, 0),
      cmt = "depot",
      wt = c(70, 70, 70, 70, 70, 90, 90, 90, 90, 90)
    )
    .s <- rxSolve(.m, .d, params = .ip)
    .r <- rxSolve(.ode, .d, params = .ip, atol = 1e-12, rtol = 1e-12)
    expect_equal(.s$cp, .r$cp, tolerance = 1e-6)
    expect_equal(.s$dF1, rep(0, nrow(.s)))
  })
})

# A lag can make the first record of a subject later than the start of its
# solve (with addlKeepsCov=TRUE no record stays at the dose time).
rxTest({
  test_that("initial amounts are kept when a lag moves the first record", {
    .skipIfNoLinCmtInits()
    .p <- "ke <- 0.1; v <- 5; ka <- 1; alag(depot) <- 2.5; alag(central) <- 2.5; central(0) <- 7\n"
    .o <- "d/dt(depot) <- -ka*depot; d/dt(central) <- ka*depot - ke*central; cp <- central/v\n"
    .e <- "d/dt(eff) <- cp - eff"
    .lin <- rxode2(paste0(.p, "cp <- linCmt()"))
    .ode <- rxode2(paste0(.p, .o))
    .linE <- rxode2(paste0(.p, "cp <- linCmt()\n", .e))
    .odeE <- rxode2(paste0(.p, .o, .e))
    .solve <- function(m, ev, ...) {
      rxSolve(m, ev, addlKeepsCov = TRUE, method = "dop853", atol = 1e-12, rtol = 1e-12, ...)
    }
    .dose <- data.frame(
      time = c(0, 4.5, 8),
      evid = c(1, 0, 0),
      amt = c(100, 0, 0),
      cmt = c("depot", "central", "central")
    )
    .mult <- .dose
    .mult$evid[1] <- 6
    .mult$amt[1] <- 2
    .mult$cmt[1] <- "central"
    for (.ev in list(.dose, .mult)) {
      expect_equal(.solve(.lin, .ev)$cp, .solve(.ode, .ev)$cp, tolerance = 1e-8)
      expect_equal(.solve(.linE, .ev)$eff, .solve(.odeE, .ev)$eff, tolerance = 1e-8)
    }
  })
})
