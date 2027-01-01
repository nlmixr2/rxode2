rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # Under the full Laplacian the adjoints of the Hessian rows on the model states are combinations of those that the
  # log-determinant's set has on the tangents (rxode2AdjXComb(), jac$comb of .rxAdjointSeeded()).  At a steady-state
  # dose the block vectors are fed by the contracted state within the period too: the combined sets must have the same
  # parameter sums as the sets swept by themselves.
  .etas <- c("eta.cl", "eta.v")
  .cs <- c("tka", "tcl", "tv", "th", .etas)
  .obs <- c(0.5, 1, 2, 4, 6, 8, 12, 16, 23, 30, 47)
  .weights <- matrix(c(0.45, 0.05, 0.05, 0.4), 2)
  .par <- c(tka = 0.45, tcl = 1, tv = 3.45, th = 0.1, eta.cl = 0.1, eta.v = -0.05)
  .par <- c(.par, rx_lw_1_1_ = .weights[1, 1], rx_lw_1_2_ = .weights[1, 2], rx_lw_2_2_ = .weights[2, 2])
  .made <- function(mod, ka = "exp(tka)") {
    .z <- .ctModel(
      paste(
        c(
          paste("ka <-", ka),
          "cl <- exp(tcl + eta.cl)",
          "v <- exp(tv + eta.v)",
          "d/dt(depot) <- -ka * depot",
          "d/dt(cent) <- ka * depot - cl / v * cent",
          mod
        ),
        collapse = "\n"
      ),
      .etas
    )
    .x <- .rxAdjointExpand(.z$txt, .cs, slots = FALSE)
    .m <- rxode2(.x$text)
    .blk <- matrix(-1L, 3L, .x$ns)
    .at <- match(.z$st, .x$st)
    .of <- list(.ctTan(.z$st, .etas[1]), .ctTan(.z$st, .etas[2]), .ctSg(.z$st))
    for (.b in 1:3) {
      .blk[.b, .at] <- match(.of[[.b]], .x$st) - 1L
    }
    .jac <- c(list(model = .rxAdjointVjpModel(.m, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
    list(
      m = .m,
      x = .x,
      # the sets: the tangents along each eta, the model states, the contracted state
      sets = lapply(c(.of[1:2], list(.z$st), .of[3]), match, .x$st),
      jac = c(.jac, list(blk = .blk))
    )
  }
  # dose records into depot (columns as in the data) and the observations
  .events <- function(...) {
    .d <- data.frame(...)
    for (.v in setdiff(c("time", "amt", "rate", "ii", "ss", "addl"), names(.d))) {
      .d[[.v]] <- 0
    }
    .o <- .d[rep(1L, length(.obs)), ]
    .o[] <- 0
    .o$time <- .obs
    .e <- rbind(cbind(.d, evid = 1, cmt = "depot"), cbind(.o, evid = 0, cmt = "cent"))
    cbind(id = 1L, .e[order(.e$time, .e$evid == 0), ])
  }
  .sweep <- function(S, ev, comb) {
    .c <- matrix(sin(1.3 * seq_len(2 * length(.obs))), ncol = 2)
    .cover <- lapply(S$sets, function(.s) {
      .z <- matrix(0, length(.obs), S$x$ns)
      .z[, .s] <- .c
      list(.z)
    })
    .jac <- S$jac
    if (comb) {
      .jac$comb <- matrix(solve(2 * .weights), ncol = 1)
    }
    .r <- .rxAdjointSeeded(
      S$m,
      .par,
      ev,
      NULL,
      S$x$np,
      method = "liblsodaadj",
      atol = 1e-10,
      rtol = 1e-10,
      ssAtol = 1e-10,
      ssRtol = 1e-10,
      maxSS = 100000L,
      passes = list(.cover),
      jac = .jac
    )
    expect_equal(.r$ok, 1L)
    do.call(rbind, .r$grad[[1]])
  }
  .same <- function(S, ev, label) {
    .one <- .sweep(S, ev, FALSE)
    .all <- .sweep(S, ev, TRUE)
    expect_true(all(is.finite(.one)) && max(abs(.one)) > 1, label = label)
    expect_lt(max(abs(.all - .one)) / max(abs(.one)), 1e-10, label = label)
    # (else the sets were not combined, and nothing is tested)
    expect_false(identical(.all[1:2, ], .one[1:2, ]), label = label)
  }

  test_that("combined sets equal swept ones at steady-state boluses", {
    .mods <- list(
      plain = "g <- th",
      f = "f(depot) <- exp(th)",
      `f of an eta` = "f(depot) <- exp(th + eta.cl)",
      alag = "alag(depot) <- exp(th)"
    )
    for (.n in names(.mods)) {
      .s <- .made(.mods[[.n]])
      .same(.s, .events(amt = 100), paste(.n, "no steady state"))
      .same(.s, .events(amt = 100, ii = 24, ss = 1), paste(.n, "ss = 1"))
      .same(.s, .events(amt = 100, ii = 24, ss = 1, addl = 1), paste(.n, "ss = 1, addl"))
      .same(.s, .events(amt = 100, ii = 12, ss = 1, time = 5), paste(.n, "ss = 1 inside"))
      .e <- .events(amt = c(100, 50), ii = 24, ss = c(1, 2), time = c(0, 3))
      .same(.s, .e, paste(.n, "ss = 2"))
    }
  })

  test_that("combined sets equal swept ones at steady-state infusions", {
    .mods <- list(
      list("g <- th", 20),
      list("f(depot) <- exp(th)", 20),
      list("alag(depot) <- exp(th)", 20),
      list("rate(depot) <- 50 * exp(th)", -1),
      list("dur(depot) <- exp(th)", -2)
    )
    for (.k in .mods) {
      .s <- .made(.k[[1]])
      .same(.s, .events(amt = 100, rate = .k[[2]]), paste(.k[[1]], "no steady state"))
      .same(.s, .events(amt = 100, rate = .k[[2]], ii = 24, ss = 1), paste(.k[[1]], "ss = 1"))
      .same(.s, .events(amt = 100, rate = .k[[2]], ii = 24, ss = 2, time = 3), paste(.k[[1]], "ss = 2"))
    }
    .same(.made("f(depot) <- exp(th)"), .events(amt = 0, rate = 20, ss = 1), "constant infusion")
  })

  test_that("combined sets equal swept ones when the periods are not summed", {
    # a slow state (the inverse)
    .s <- .made("f(depot) <- exp(th)", ka = "exp(tka - 8)")
    .same(.s, .events(amt = 100, ii = 24, ss = 1), "slow")
  })
})
