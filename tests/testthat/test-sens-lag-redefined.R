rxTest({
  ## A variable that lag() reads stays a symbol in the sensitivity model, so the
  ## d/dt(), f(), alag(), rate() and dur() lines that read it must come after its
  ## definition (formerly: "redefined 'bio': 'lag', ... not legal").
  test_that("a lagged variable read by f()/alag()/rate()/dur()/d/dt() compiles in the sensitivity model", {
    skip_if_not_installed("symengine")
    skip_if_not_installed("nlmixr2est")
    skip_if_not_installed("nlmixr2data")
    .ev <- et(amt = 100, cmt = "depot") |> et(c(0.5, 1.5, 3, 6))
    .p <- c(tb = 0.2, ka = 1.1, cl = 0.8, v = 5)
    .tail <- "\nd/dt(depot) <- -ka*depot*bio\nd/dt(cen) <- ka*depot*bio - cl/v*cen\ncp <- cen/v + 0*prev"
    for (.d in c("f(depot) <- bio", "alag(depot) <- 0.1*bio", "rate(depot) <- 50*bio", "dur(depot) <- 2*bio")) {
      .m <- paste0("bio <- exp(tb)\nprev <- lag(bio, 1)\n", .d, .tail)
      .m0 <- paste0("bio <- exp(tb)\nprev <- bio\n", .d, .tail)
      .r0 <- rxSolve(.m0, .p, .ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame", checkModeledRateDur = FALSE)
      for (.pr in c(TRUE, FALSE)) {
        withr::with_options(list(rxode2.sensPrune = .pr), {
          ## the sensitivity model itself, with its plain states unchanged
          .g <- expect_no_error(rxode2(.m, calcSens = "tb"), message = .d)
          .l <- strsplit(rxNorm(.g), "\n")[[1]]
          expect_lt(grep("^bio=", .l)[1], grep("^d/dt\\(depot\\)=", .l)[1])
          .dl <- grep("^(f|alag|rate|dur)\\(depot\\)=", .l)
          expect_true(all(.dl > grep("^bio=", .l)[1]), info = .d)
        })
      }
      ## the model without sensitivities is unchanged
      .r <- rxSolve(.m, .p, .ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame", checkModeledRateDur = FALSE)
      expect_equal(.r$cen, .r0$cen, tolerance = 1e-8, info = .d)
    }
  })

  test_that("a lagged variable assigned twice and a calcJac model keep the definitions first", {
    skip_if_not_installed("symengine")
    .m <- paste0(
      "bio <- exp(tb)\nprev <- lag(bio, 1)\nbio <- bio*2\nf(depot) <- bio\n",
      "d/dt(depot) <- -ka*depot\ncp <- depot + prev"
    )
    for (.a in list(list(calcSens = "tb"), list(calcJac = TRUE))) {
      .l <- strsplit(rxNorm(do.call(rxode2, c(list(.m), .a))), "\n")[[1]]
      .f <- grep("^f\\(depot\\)=", .l)
      expect_true(all(grep("^bio=", .l) < .f))
    }
  })

  test_that("a sensitivity through the earlier value of a lagged variable assigned twice matches a finite difference", {
    skip_if_not_installed("symengine")
    .p <- c(tb = 0.2, ka = 1.1)
    .ev <- et(amt = 100, cmt = "depot") |> et(c(0.5, 1.5, 3, 6))
    .m <- "bio <- exp(tb)\nprev <- lag(bio, 1)\nbio <- bio*2\nd/dt(depot) <- -ka*depot*bio\ncp <- depot + 0*prev"
    .solve <- function(x, p = .p) {
      rxSolve(x, p, .ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    }
    .r <- .solve(rxode2(.m, calcSens = "tb"))
    .h <- 1e-5
    .fd <- (.solve(.m, .p + c(.h, 0))$depot - .solve(.m, .p - c(.h, 0))$depot) / (2 * .h)
    expect_equal(.r$rx__sens_depot_BY_tb__, .fd, tolerance = 1e-6)
  })

  ## The current-time value of a lagged variable carries its derivative chain (only
  ## lag(bio) is a separate history symbol): the sensitivities of every state match a
  ## central finite difference of the solve and are finite.
  .lagFdCase <- function(def, rate = 0, prune = FALSE, calcSens2 = FALSE) {
    .p <- c(tf = 0.2, ka = 1.1, cl = 0.8, v = 5)
    .ev <- et(amt = 100, cmt = "depot", rate = rate) |> et(c(0.5, 1.5, 3, 6))
    .body <- if (def == "ddt") {
      "d/dt(depot) <- -ka*depot*bio\nd/dt(cen) <- ka*depot*bio - cl/v*cen"
    } else {
      paste0(def, "\nd/dt(depot) <- -ka*depot\nd/dt(cen) <- ka*depot - cl/v*cen")
    }
    .m <- paste0("bio <- exp(tf)\nprev <- lag(bio, 1)\n", .body, "\ncp <- cen/v + 0*prev")
    .solve <- function(x, p = .p) {
      rxSolve(x, p, .ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame", checkModeledRateDur = FALSE)
    }
    withr::with_options(list(rxode2.sensPrune = prune), {
      .g <- if (calcSens2) rxode2(.m, calcSens = "tf", calcSens2 = "tf") else rxode2(.m, calcSens = "tf")
    })
    .r <- .solve(.g)
    .fd <- function(.x, .n) {
      .q <- .p
      .q["tf"] <- .q["tf"] + .x
      .solve(.m, .q)[[.n]]
    }
    .h <- 1e-5
    list(
      r = .r,
      cen = (.fd(.h, "cen") - .fd(-.h, "cen")) / (2 * .h),
      depot = (.fd(.h, "depot") - .fd(-.h, "depot")) / (2 * .h)
    )
  }

  test_that("sensitivities through a lagged variable match a finite difference (event parameters)", {
    skip_if_not_installed("symengine")
    .defs <- list(
      list("f(depot) <- bio", 0),
      list("f(depot) <- bio/(1 + bio)", 0),
      list("alag(depot) <- 0.1*bio", 0),
      list("alag(depot) <- 0.1*bio*exp(tf)", 0),
      list("rate(depot) <- 50*bio", -1),
      list("dur(depot) <- 2*bio", -2)
    )
    for (.d in .defs) {
      for (.s2 in c(FALSE, TRUE)) {
        .x <- .lagFdCase(.d[[1]], .d[[2]], prune = FALSE, calcSens2 = .s2)
        expect_true(all(is.finite(unlist(.x$r[, -1]))), info = .d[[1]])
        expect_equal(.x$r$rx__sens_cen_BY_tf__, .x$cen, tolerance = 1e-6, info = .d[[1]])
      }
    }
  })

  test_that("sensitivities through a lagged variable in d/dt() match a finite difference, pruned or not", {
    skip_if_not_installed("symengine")
    for (.pr in c(FALSE, TRUE)) {
      .x <- .lagFdCase("ddt", prune = .pr)
      expect_true(all(is.finite(unlist(.x$r[, -1]))), info = .pr)
      expect_equal(.x$r$rx__sens_cen_BY_tf__, .x$cen, tolerance = 1e-6, info = .pr)
      expect_equal(.x$r$rx__sens_depot_BY_tf__, .x$depot, tolerance = 1e-6, info = .pr)
    }
  })

  test_that("pruned models with a lagged variable in f()/alag()/rate()/dur() compile and solve finite", {
    skip_if_not_installed("symengine")
    for (.d in list(
      list("f(depot) <- bio", 0),
      list("alag(depot) <- 0.1*bio", 0),
      list("rate(depot) <- 50*bio", -1),
      list("dur(depot) <- 2*bio", -2)
    )) {
      .x <- .lagFdCase(.d[[1]], .d[[2]], prune = TRUE)
      expect_true(all(is.finite(unlist(.x$r[, -1]))), info = .d[[1]])
    }
  })

  test_that("a FOCEi fit with a lagged f() variable matches the unlagged model and its gradient matches a finite difference", {
    skip_on_cran()
    skip_if_not_installed("nlmixr2est")
    skip_if_not_installed("nlmixr2data")
    .mk <- function(.lag) {
      .tx <- paste0(
        "function() {\n",
        "ini({tka <- 0.2; tcl <- 1.2; tv <- 3.2; tf <- 0.1; eta.ka ~ 0.6; eta.cl ~ 0.3; eta.f ~ 0.1; add.sd <- 0.9})\n",
        "model({\nka <- exp(tka + eta.ka); cl <- exp(tcl + eta.cl); v <- exp(tv)\nbio <- exp(tf + eta.f)\n",
        "prev <- ",
        if (.lag) "lag(bio, 1)" else "bio",
        "\nf(depot) <- bio\n",
        "d/dt(depot) <- -ka * depot\nd/dt(center) <- ka * depot - cl / v * center\n",
        "cp <- center / v + 0 * prev\ncp ~ add(add.sd)\n})\n}"
      )
      eval(parse(text = .tx))
    }
    .d <- nlmixr2data::theo_sd
    .ctl <- function(fast) {
      nlmixr2est::foceiControl(
        print = 0L,
        covMethod = "",
        fast = fast,
        sigdig = 8,
        rxControl = rxode2::rxControl(atol = 1e-12, rtol = 1e-12),
        maxOuterIterations = 0L,
        maxInnerIterations = 300L
      )
    }
    .fit <- function(.lag, fast) {
      suppressMessages(suppressWarnings(nlmixr2est::nlmixr2(.mk(.lag), .d, "focei", .ctl(fast))))
    }
    .ref <- .fit(FALSE, TRUE)
    .lag <- .fit(TRUE, FALSE)
    ## the inner problem (etas, which need d/d eta.f through the lagged variable) and
    ## the objective do not change with the history read
    expect_equal(.lag$objf, .fit(FALSE, FALSE)$objf, tolerance = 1e-6)
    expect_equal(.lag$etaObf[, "eta.f"], .ref$etaObf[, "eta.f"], tolerance = 1e-5)
    .foceiGradDirect <- utils::getFromNamespace(".foceiGradDirect", "nlmixr2est")
    .g <- .foceiGradDirect(.ref)
    .base <- nlmixr2est::fixef(.ref)
    .ofv <- function(nm, val) {
      .ui <- do.call(rxode2::ini, c(list(.lag$finalUi), setNames(list(val), nm)))
      suppressMessages(suppressWarnings(nlmixr2est::nlmixr2(.ui, .d, "focei", .ctl(FALSE))))$objf
    }
    .h <- 1e-3
    .fd <- vapply(
      names(.base),
      function(nm) (.ofv(nm, .base[nm] + .h) - .ofv(nm, .base[nm] - .h)) / (2 * .h),
      numeric(1)
    )
    expect_equal(unname(.g[names(.base)]), unname(.fd), tolerance = 1e-3)
  })
})
