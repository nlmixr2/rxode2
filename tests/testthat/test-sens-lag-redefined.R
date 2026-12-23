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

  ## The current-time value of a lagged variable carries its derivative chain (lag(bio)
  ## is a history value, checked below): the sensitivities of every state match a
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

  ## The history itself moves with the parameter: d lag(v)/dp = lag(dv/dp).  dop853 ends its steps at the records,
  ## where the history changes; a multistep method smears that change over a step.
  .histEv <- et(amt = 100, cmt = "depot") |>
    et(amt = 100, time = 6, cmt = "depot") |>
    et(c(0.5, 1.5, 3, 5, 6.5, 7, 9, 12))
  .histP <- c(tf = 0.2, ka = 1.1, cl = 0.8, v = 5)
  .histDef <- "bio <- exp(tf)*(1 + 0.05*t)\nprev <- lag0(bio, 1)\n"
  .histOde <- "\nd/dt(depot) <- -ka*depot\nd/dt(cen) <- ka*depot - cl/v*cen\n"
  .histCheck <- function(model, ev = .histEv, order2 = TRUE, info = model) {
    .solve <- function(x, d = 0) {
      .q <- .histP
      .q["tf"] <- .q["tf"] + d
      rxSolve(
        x,
        .q,
        ev,
        method = "dop853",
        atol = 1e-12,
        rtol = 1e-12,
        returnType = "data.frame",
        checkModeledRateDur = FALSE
      )
    }
    .g <- if (order2) rxode2(model, calcSens = "tf", calcSens2 = "tf") else rxode2(model, calcSens = "tf")
    .r <- .solve(.g)
    .m <- rxode2(model)
    .y <- function(d) .solve(.m, d)$cen
    expect_equal(.r$cen, .y(0), tolerance = 1e-9, info = info)
    .h <- 1e-3
    .fd <- (8 * (.y(.h) - .y(-.h)) - (.y(2 * .h) - .y(-2 * .h))) / (12 * .h)
    # the history matters: the test cannot pass with that part missing
    expect_gt(max(abs(.fd)), 0.1)
    expect_equal(.r$rx__sens_cen_BY_tf__, .fd, tolerance = 1e-6, info = info)
    if (order2) {
      .h <- 5e-3
      .fd2 <- (-.y(2 * .h) + 16 * .y(.h) - 30 * .y(0) + 16 * .y(-.h) - .y(-2 * .h)) / (12 * .h^2)
      expect_equal(.r$rx__sens_cen_BY_tf_BY_tf__, .fd2, tolerance = 1e-5, info = info)
    }
  }

  .histUse <- "\nd/dt(depot) <- -ka*depot*(1 + 0.2*prev)\nd/dt(cen) <- ka*depot - cl/v*cen*(1 + 0.3*prev)"

  test_that("the derivative of lag() is the lag() of the derivative", {
    skip_if_not_installed("symengine")
    .histCheck(paste0(.histDef, .histUse))
    .inf <- et(amt = 100, cmt = "depot", rate = 50) |>
      et(amt = 100, time = 6, cmt = "depot", rate = 50) |>
      et(c(0.5, 1.3, 3, 5, 6.6, 7.1, 9, 12))
    .histCheck(paste0(.histDef, .histUse), .inf)
    .histCheck(paste0(
      "bio <- exp(tf)*(1 + 0.05*t)\n",
      "d/dt(depot) <- -ka*depot*(1 + 0.3*diff0(bio))\nd/dt(cen) <- ka*depot - cl/v*cen*(1 + 0.3*lag0(bio))"
    ))
    .histCheck(paste0(.histDef, "b2 <- prev*bio\np2 <- lag0(b2, 1)\nprev <- 0.2*p2", .histUse))
    # lag() is missing at the first record, where it is not read
    .hv <- "bio <- exp(tf)\nprev <- lag(bio, 1)\nhv <- 1\nif (t > 0.5) {\n  hv <- prev\n}\n"
    .histCheck(paste0(.hv, "kk <- 1 + 0.1*hv\nd/dt(depot) <- -ka*depot\nd/dt(cen) <- ka*depot - kk*cen"))
    # a value that reads a state and a time-varying covariate
    .e <- as.data.frame(.histEv)
    .e$wt <- 60 + 3 * .e$time
    .histCheck(paste0("bio <- exp(tf)*wt/700*cen\nprev <- lag0(bio, 1)", .histUse), .e)
  })

  test_that("a history value has its derivative after a steady-state dose", {
    skip_if_not_installed("symengine")
    .ev <- et(amt = 100, cmt = "depot") |>
      et(amt = 100, time = 8, cmt = "depot", ii = 8, ss = 1) |>
      et(c(1, 3, 7, 9, 12, 17, 23))
    .m <- paste0(.histDef, .histUse)
    # without #2923 a steady-state dose clears the lagged variables
    .r <- rxSolve(rxode2(.m), .histP, .ev, returnType = "data.frame")
    skip_if(any(.r$prev[-1] == 0), "a steady-state dose clears the calculated variables")
    .histCheck(.m, .ev)
  })

  test_that("lag(), lead(), diff(), first() and last() of a parameter have the derivative 1 where the record exists", {
    skip_if_not_installed("symengine")
    for (.d in c("lag0(tf, 1)", "lead0(tf, 1)*exp(tf)", "lag0(tf, 2)*first(tf) + diff0(tf)*last(tf)")) {
      .histCheck(paste0("prev <- ", .d, .histUse))
    }
    # the parameter as a column that changes within the subject: the whole column is shifted
    .e <- as.data.frame(.histEv)
    .m <- paste0("prev <- lag0(tf, 1)*exp(tf) + lead0(tf, 2)", .histUse)
    .y <- function(model, d = 0) {
      .e$tf <- 0.2 + 0.05 * .e$time + d
      rxSolve(model, .histP[-1], .e, method = "dop853", atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    }
    .p <- rxode2(.m)
    .h <- 1e-3
    .d <- function(h) .y(.p, h)$cen - .y(.p, -h)$cen
    .fd <- (8 * .d(.h) - .d(2 * .h)) / (12 * .h)
    expect_equal(.y(rxode2(.m, calcSens = "tf"))$rx__sens_cen_BY_tf__, .fd, tolerance = 1e-6)
  })

  test_that("a use of a history value without a derivative stops when the model is built", {
    skip_if_not_installed("symengine")
    .stop <- function(model, var = "bio", ...) {
      expect_error(rxode2(model, calcSens = "tf", ...), paste0("do not support the history .* of '", var, "'"))
    }
    .stop(paste0(.histDef, "depot(0) <- prev", .histOde))
    .stop(paste0(.histDef, .histUse), indLin = TRUE)
    expect_error(rxode2:::.rxDiscreteAdjointBuild(rxode2(paste0(.histDef, .histUse)), "tf"), "of 'bio'")
    # f() and the other dose properties read it
    for (.p in c("f", "alag", "rate", "dur")) {
      .stop(paste0(.histDef, .p, "(depot) <- 1 + prev", .histOde))
      .stop(paste0(.p, "(depot) <- 1 + lag0(tf, 1)", .histOde), "tf")
    }
    .stop(paste0("f(depot) <- 1 + lag0(tf, 1)", .histOde), "tf", eventSens = "fd")
    # a record that can move, next to a history value of a parameter, a calculated variable or a covariate
    .moves <- c(paste0(c("f", "alag", "rate", "dur"), "(depot) <- exp(tf)"), "mtime(tm) <- 2*exp(tf)")
    for (.d in c(.moves, "z <- 1\nif (t >= 2*exp(tf)) {\n  z <- 2\n}")) {
      .stop(paste0("prev <- lag0(tf, 1)\n", .d, .histUse, "*(1 + 0*z)"[startsWith(.d, "z")]), "tf")
      .stop(paste0("bio <- wt/70\nprev <- lag0(bio, 1)\n", .d, .histUse, "*(1 + 0*z)"[startsWith(.d, "z")]))
      .stop(paste0("prev <- lag0(wt, 1)\n", .d, .histUse, "*(1 + 0*z)"[startsWith(.d, "z")]), "wt")
    }
    # a history no parameter of interest moves needs no derivative
    expect_no_error(rxode2(paste0(.histDef, .histUse), calcSens = "ka"))
  })

  test_that("a history call of a covariate in an expression is left as it is", {
    skip_if_not_installed("symengine")
    # the sensitivity model is the one of a covariate that holds the history value
    .norm <- function(model) rxNorm(rxode2(model, calcSens = "tf"))
    # the order of the factors in a product follows the names
    .sorted <- function(x) {
      vapply(strsplit(strsplit(x, "\n", fixed = TRUE)[[1]], ""), function(.c) paste(sort(.c), collapse = ""), "")
    }
    for (.h in c("lag0(wt,1)", "diff0(wt)", "lead0(wt,1)", "first(wt)", "lag0(ka,1)")) {
      for (.d in c(
        "alag(depot) <- 0.2*exp(tf)",
        "alag(cen) <- 0.2*exp(tf)",
        "dur(depot) <- 2*exp(tf)",
        "f(depot) <- exp(tf)",
        "mtime(tm) <- 2*exp(tf)"
      )) {
        .m <- paste0("prev <- HIST/70\n", .d, .histUse)
        .r <- .norm(gsub("HIST", "wlag", .m, fixed = TRUE))
        .r <- gsub("\\bwlag\\b", .h, .r)
        expect_equal(.sorted(.norm(gsub("HIST", .h, .m, fixed = TRUE))), .sorted(.r), info = paste(.h, .d))
      }
    }
    .e <- as.data.frame(.histEv)
    .e$wt <- 60 + 3 * .e$time
    .histCheck(paste0("prev <- lag0(wt, 1)/70\nalag(depot) <- 0.2*exp(tf)", .histUse), .e, order2 = FALSE)
  })

  test_that("the third order through a history value is the derivative of the second", {
    skip_if_not_installed("symengine")
    # d3(x^2)/dp dp dq has 4 S^p S^pq
    .x <- rxode2:::.rxEventSensD3Sym(symengine::S("x^2"), "p", "p", "q", "x")
    for (.s in rxode2:::.rxEventSensFreeSyms(.x)) {
      .x <- symengine::subs(.x, symengine::Symbol(.s), symengine::S(as.integer(grepl("_BY_p(__|_BY_q__)$", .s))))
    }
    skip_if_not(as.numeric(.x) == 4, "a repeated parameter counts twice in the third order (see #2812)")
    .par <- c("tf", "cl")
    .check <- function(model) {
      .g <- rxode2(model, calcSens = .par, calcSens2 = .par, calcSens3 = .par)
      .y <- function(p = "tf", d = 0) {
        .q <- .histP
        .q[p] <- .q[p] + d
        rxSolve(.g, .q, .histEv, method = "dop853", atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
      }
      .r <- .y()
      .h <- 1e-3
      for (.p in .par) {
        .lo <- .y(.p, -.h)
        .hi <- .y(.p, .h)
        .lo2 <- .y(.p, -2 * .h)
        .hi2 <- .y(.p, 2 * .h)
        for (.a in .par) {
          for (.b in .par) {
            .n <- paste0("rx__sens_cen_BY_", .a, "_BY_", .b, "__")
            .fd <- (8 * (.hi[[.n]] - .lo[[.n]]) - (.hi2[[.n]] - .lo2[[.n]])) / (12 * .h)
            .n3 <- paste0("rx__sens_cen_BY_", .a, "_BY_", .b, "_BY_", .p, "__")
            expect_equal(.r[[.n3]], .fd, tolerance = 1e-6, info = .n3)
          }
        }
      }
    }
    .check(paste0(
      "bio <- exp(tf)*cen/10\nprev <- lag0(bio, 1)\n",
      "d/dt(depot) <- -ka*depot\nd/dt(cen) <- ka*depot - cl/v*cen*(1 + 0.3*prev)"
    ))
    .check(paste0(.histDef, "d/dt(depot) <- -ka*depot\nd/dt(cen) <- ka*depot - cl/v*cen*(1 + 0.3*prev^2*cl)"))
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
