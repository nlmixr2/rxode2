rxTest({
  .tgSol <- function(m, pars, ev, skip = numeric(0)) {
    .s <- as.data.frame(rxSolve(m, pars, ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame"))
    if (length(skip)) {
      .s <- .s[.s$time %in% setdiff(ev$time[ev$evid == 0L], skip), , drop = FALSE]
    }
    .s
  }
  .tgErr <- function(a, b, fl = 1e-6) max(abs(a - b)) / max(fl, max(abs(b)))
  # tangent states against the order-2 grid of rxode2 and a central difference of
  # the first-order sensitivities along each direction; returns the worst errors
  .tgCheck <- function(txt, eta, theta, ev, pars, h = 1e-5, fl = 1e-6, skip = numeric(0)) {
    .v <- c(eta, theta)
    .g <- .rxSensTangent(txt, eta, theta)
    .sT <- .tgSol(rxode2(.g$model), pars, ev, skip)
    .m1 <- rxode2(txt, calcSens = .v)
    .sF <- .tgSol(rxode2(txt, calcSens = .v, calcSens2 = .v), pars, ev, skip)
    .nm <- intersect(names(.sT), names(.sF))
    .ref <- max(vapply(.nm, function(n) .tgErr(.sT[[n]], .sF[[n]]), 0))
    .fd <- 0
    .cnt <- 0L
    .base <- rxStateOde(txt)
    for (.q in .v) {
      .pp <- pars
      .pm <- pars
      .pp[.q] <- .pp[.q] + h
      .pm[.q] <- .pm[.q] - h
      .a <- .tgSol(.m1, .pp, ev, skip)
      .b <- .tgSol(.m1, .pm, ev, skip)
      for (.x in .base) {
        .n <- sprintf("rx__sens_%s_BY_%s__", .x, .q)
        if (.n %in% names(.sT)) {
          .fd <- max(.fd, .tgErr(.sT[[.n]], (.a[[.x]] - .b[[.x]]) / (2 * h), fl))
          .cnt <- .cnt + 1L
        }
        for (.p in .v) {
          .n <- sprintf("rx__sens_%s_BY_%s_BY_%s__", .x, .p, .q)
          .c1 <- sprintf("rx__sens_%s_BY_%s__", .x, .p)
          if (.n %in% names(.sT)) {
            .fd <- max(.fd, .tgErr(.sT[[.n]], (.a[[.c1]] - .b[[.c1]]) / (2 * h), fl))
            .cnt <- .cnt + 1L
          }
        }
      }
    }
    list(ref = .ref, fd = .fd, n = .cnt, g = .g)
  }

  test_that(".rxSensTangent: bolus tangents equal the order-2 grid and central differences", {
    skip_on_cran()
    skip_if_not_installed("symengine")
    .txt <- "ka <- exp(tka); cl <- exp(tcl + eta.cl) * (WT/70)^wtcl; v <- exp(tv + eta.v)
    d/dt(depot) = -ka*depot; d/dt(center) = ka*depot - cl/v*center; cp = center/v"
    .ev <- et(amt = 100, cmt = "depot") |> et(c(0.25, 0.5, 1, 2, 4, 6, 8, 12, 24))
    .ev$WT <- 80
    .p <- c(tka = 0.45, tcl = 1, tv = 3.45, wtcl = 0.5, eta.cl = 0.1, eta.v = -0.05)
    .r <- .tgCheck(.txt, c("eta.cl", "eta.v"), c("tka", "wtcl"), .ev, .p)
    expect_lt(.r$ref, 1e-9)
    expect_lt(.r$fd, 1e-6)
    expect_gt(.r$n, 10L)
    ## pruned symmetric layout: per-state jump list registered from the state names
    expect_false(is.null(rxode2(.r$g$model)$eventSensInfo$map$pruned))
  })

  test_that(".rxSensTangent: dose jumps apply to the tangent rows", {
    skip_on_cran()
    skip_if_not_installed("symengine")
    .oral <- function(dose = "", depot = TRUE) {
      sprintf(
        "cl <- exp(tcl + eta.cl); v <- exp(tv + eta.v)
      %s %s
      d/dt(center) = %s - cl/v*center; cp = center/v",
        if (depot) "ka <- exp(tka); d/dt(depot) = -ka*depot" else "",
        dose,
        if (depot) "ka*depot" else "0"
      )
    }
    .ts <- c(0.5, 1, 2, 3, 4, 6, 8, 12.5, 13, 16, 24)
    .p <- c(tka = 0.3, tcl = -1, tv = 2.5, tdur = 0.7, tf = 0.5, eta.cl = 0.1, eta.v = -0.05, eta.dur = 0.1)
    .e <- c("eta.cl", "eta.v")
    .cases <- list(
      dur = list(
        .oral("dur(center) <- exp(tdur + eta.dur)", FALSE),
        c(.e, "eta.dur"),
        "tdur",
        et(amt = 100, cmt = "center", rate = -2) |> et(c(0.5, 1, 4, 6, 8, 12, 16, 24)),
        FALSE
      ),
      ssF = list(
        .oral("f(depot) <- 1/(1+exp(-tf))"),
        .e,
        c("tka", "tf"),
        et(amt = 100, cmt = "depot", ss = 1, ii = 12) |> et(amt = 100, time = 12, cmt = "depot") |> et(.ts),
        FALSE
      ),
      replace = list(
        .oral(),
        .e,
        "tka",
        et(amt = 100, cmt = "depot") |> et(time = 6, amt = 40, evid = 5, cmt = "center") |> et(.ts),
        TRUE
      ),
      reset = list(
        .oral(),
        .e,
        "tka",
        et(amt = 100, cmt = "depot") |> et(time = 12, evid = 3) |> et(amt = 100, time = 12, cmt = "depot") |> et(.ts),
        TRUE
      )
    )
    for (.n in names(.cases)) {
      .c <- .cases[[.n]]
      .r <- .tgCheck(.c[[1]], .c[[2]], .c[[3]], .c[[4]], .p, fl = if (.n == "ssF") 1e-2 else 1e-6)
      expect_lt(.r$ref, 1e-8, label = .n)
      ## a steady-state solve is converged to ~1e-7 only
      expect_lt(.r$fd, if (.n == "ssF") 1e-3 else 1e-5, label = .n)
      ## modeled alag/F/rate/dur: not pruned, but still the symmetric second-order grid
      expect_identical(!is.null(rxode2(.r$g$model)$eventSensInfo$map$pruned), .c[[5]], label = .n)
      .dn <- length(rxModelVars(rxode2(.c[[1]], calcSens = c(.c[[2]], .c[[3]]), calcSens2 = .c[[2]]))$state)
      expect_lt(length(.r$g$z) + length(.r$g$tangent), .dn, label = .n)
    }
  })

  test_that(".rxSensTangent: a state-dependent f() reads the kept mirror of a dropped pair", {
    skip_on_cran()
    skip_if_not_installed("symengine")
    .txt <- "ka <- exp(tka); cl <- exp(tcl + eta.cl); v <- exp(tv + eta.v)
    f(depot) <- 1/(1 + center/100)
    d/dt(depot) = -ka*depot; d/dt(center) = ka*depot - cl/v*center"
    .ev <- et(amt = 100, cmt = "depot") |> et(amt = 100, time = 6, cmt = "depot") |> et(c(1, 2, 4, 8, 12))
    .p <- c(tka = 0.3, tcl = -1, tv = 2.5, eta.cl = 0.1, eta.v = -0.05)
    .r <- .tgCheck(.txt, c("eta.cl", "eta.v"), "tka", .ev, .p)
    expect_false(any(grepl("_BY_eta.v_BY_eta.cl__", c(.r$g$z, .r$g$tangent), fixed = TRUE)))
    expect_lt(.r$ref, 1e-8)
    expect_lt(.r$fd, 1e-5)
  })

  test_that(".rxSensTangent: a time switch t >= g keeps the tangents of its parameter", {
    skip_on_cran()
    skip_if_not_installed("symengine")
    .txt <- "cl <- exp(tcl + eta.cl); v <- exp(tv + eta.v); tsw <- exp(ttsw)
    d/dt(center) = -cl/v*center*(1 + (t >= tsw))"
    .ev <- et(amt = 100, cmt = "center") |> et(c(1, 2, 3, 5, 8, 12))
    .p <- c(tcl = -1, tv = 2.5, ttsw = log(4), eta.cl = 0.1, eta.v = -0.05)
    ## the switch record itself (t = 4) is a jump: no difference quotient there
    .r <- .tgCheck(.txt, c("eta.cl", "eta.v"), "ttsw", .ev, .p, skip = 4)
    expect_true(all(c("rx__sens_center_BY_ttsw__", "rx__sens_center_BY_ttsw_BY_eta.cl__") %in% .r$g$tangent))
    expect_lt(.r$ref, 1e-8)
    expect_lt(.r$fd, 1e-5)
  })
})
