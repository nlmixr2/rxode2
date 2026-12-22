rxTest({
  # Pair rows of the liblsodaadj reversal across event records, against the forward sensitivities of the same
  # model and data.  The solve is the plain second-order sensitivity model (every state a recorded base state,
  # `allBase`); the seeds sit on z = (x, dx/deta); the tangents of z are the solve's own first- and second-order
  # sensitivity states, which the forward's event sensitivities carry across every record.  The reference is
  # sum_o cover_o . d2 z(t_o) / da db from the third-order forward model.
  .f <- c(
    depot = "-exp(tka+eka)*depot",
    central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))"
  )
  .st <- names(.f)
  .eta <- c("eka", "ecl")
  .dp <- function(.e) paste(deparse(.e, width.cutoff = 500L), collapse = "")
  .ex <- lapply(.f, function(.r) parse(text = .r)[[1]])
  .sn <- function(.x, ...) paste0("rx__sens_", .x, "_BY_", paste(c(...), collapse = "_BY_"), "__")
  # extra: lines of the base model after its equations (dosing modifiers)
  .base <- function(extra = character(0)) {
    paste(
      c(
        sprintf("param(%s)", paste(c("tka", "tcl", "tv", .eta), collapse = ", ")),
        sprintf("d/dt(%s) = %s", .st, .f),
        extra
      ),
      collapse = "\n"
    )
  }
  # z as plain states (x, then per eta the tangents of x), the order of the solve's leading states
  .zText <- function(extra = character(0)) {
    .l <- c(
      sprintf("param(%s)", paste(c("tka", "tcl", "tv", .eta), collapse = ", ")),
      sprintf("d/dt(%s) = %s", .st, .f)
    )
    for (.e in .eta) {
      for (.c in .st) {
        .t <- .dp(D(.ex[[.c]], .e))
        for (.j in .st) {
          .t <- sprintf("%s + (%s)*rx_as_%s_%s", .t, .dp(D(.ex[[.c]], .j)), .j, .e)
        }
        .l <- c(.l, sprintf("d/dt(rx_as_%s_%s) = %s", .c, .e, .t))
      }
    }
    paste(c(.l, extra), collapse = "\n")
  }
  .mk <- function(extra = character(0), cs = character(0)) {
    .fw <- rxode2(.base(extra), calcSens = .eta, calcSens2 = .eta)
    .fw3 <- rxode2(.base(extra), calcSens = .eta, calcSens2 = .eta, calcSens3 = .eta)
    .x <- .rxAdjointExpand(
      rxModelVars(.zText(extra)),
      cs,
      slots = FALSE,
      jac = FALSE,
      hvp = .eta,
      outputs = c(o1 = "central"),
      hess = TRUE
    )
    .fs <- rxModelVars(.fw)$state
    .zn <- c(.st, unlist(lapply(.eta, function(.e) .sn(.st, .e))))
    stopifnot(identical(.fs[seq_along(.zn)], .zn))
    # tan[d, c]: the solve's state holding the tangent of z state c along eta d
    .tan <- matrix(-1L, length(.eta), length(.zn))
    for (.d in seq_along(.eta)) {
      .tan[.d, seq_along(.st)] <- match(.sn(.st, .eta[.d]), .fs) - 1L
      for (.l in seq_along(.eta)) {
        .tan[.d, length(.st) * .l + seq_along(.st)] <- match(.sn(.st, .eta[.l], .eta[.d]), .fs) - 1L
      }
    }
    stopifnot(all(.tan >= 0L))
    list(
      fw = .fw,
      fw3 = .fw3,
      x = .x,
      tan = .tan,
      zn = .zn,
      jac = c(list(model = .rxAdjointVjpModel(.fw, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
    )
  }
  # the reference's state of z component c differentiated along (a, b)
  .d2 <- function(c, a, b) {
    .i <- (c - 1L) %/% length(.st)
    .xs <- .st[(c - 1L) %% length(.st) + 1L]
    if (.i == 0L) .sn(.xs, a, b) else .sn(.xs, .eta[.i], a, b)
  }
  .obsRows <- function(ev) {
    .e <- as.data.frame(ev)
    .e$evid == 0
  }
  # pair rows of every subject for K random cover sets; `ref`: the same contraction of the third-order forward solve
  .run <- function(M, p, ev, tol = 1e-11, cores = 1L, K = 2L, seed = 7L, np = 0L, ...) {
    .e <- as.data.frame(ev)
    .ids <- if ("id" %in% names(.e)) .e$id else rep(1L, nrow(.e))
    .ob <- split(.e$evid == 0, .ids)
    .ot <- split(.e$time[.e$evid == 0], .ids[.e$evid == 0])
    .nz <- length(M$zn)
    .ns <- length(rxModelVars(M$fw)$state)
    set.seed(seed)
    .cv <- lapply(seq_len(K), function(k) {
      lapply(.ob, function(.o) cbind(matrix(rnorm(sum(.o) * .nz), sum(.o), .nz), matrix(0, sum(.o), .ns - .nz)))
    })
    .sd <- lapply(seq_len(K), function(k) lapply(.ob, function(.o) matrix(0, sum(.o), 1)))
    .r <- .rxAdjointSeeded(
      M$fw,
      p,
      ev,
      NULL,
      np,
      method = "liblsodaadj",
      atol = tol,
      rtol = tol,
      atolSens = tol,
      rtolSens = tol,
      ssAtol = tol,
      ssRtol = tol,
      ssAtolSens = tol,
      ssRtolSens = tol,
      maxSS = 100000L,
      cores = cores,
      passes = list(.cv),
      jac = M$jac,
      pairs = list(tan = M$tan, par = seq_along(.eta) - 1L, all = TRUE, outSeed = list(.sd)),
      allBase = TRUE,
      ...
    )
    .s <- as.data.frame(rxSolve(
      M$fw3,
      p,
      ev,
      method = "liblsoda",
      atol = 1e-13,
      rtol = 1e-13,
      atolSens = 1e-13,
      rtolSens = 1e-13,
      ssAtol = 1e-13,
      ssRtol = 1e-13,
      ssAtolSens = 1e-13,
      ssRtolSens = 1e-13,
      maxSS = 100000L,
      ...
    ))
    .sid <- if ("id" %in% names(.s)) .s$id else rep(1L, nrow(.s))
    .pr <- list(c(1L, 1L), c(1L, 2L), c(2L, 2L))
    .ref <- lapply(seq_len(K), function(k) {
      t(vapply(
        seq_along(.ob),
        function(.i) {
          .si <- .s[.sid == unique(.sid)[.i], , drop = FALSE]
          # (an EVID 2 record is a row of the solve too)
          .si <- .si[match(.ot[[.i]], .si$time), , drop = FALSE]
          stopifnot(!anyNA(.si$time))
          vapply(
            .pr,
            function(.ab) {
              sum(vapply(
                seq_len(.nz),
                function(.c) sum(.cv[[k]][[.i]][, .c] * .si[[.d2(.c, .eta[.ab[1]], .eta[.ab[2]])]]),
                0
              ))
            },
            0
          )
        },
        numeric(3)
      ))
    })
    list(pair = lapply(seq_len(K), function(k) .r$pairK[[1]][[k]]), ref = .ref, ok = .r$ok)
  }
  .expectPairs <- function(r, tolerance = 1e-8) {
    for (k in seq_along(r$pair)) {
      expect_true(all(is.finite(r$pair[[k]])))
      # relative to the largest row entry of the subject
      .sc <- apply(abs(r$ref[[k]]), 1, max)
      expect_lt(max(abs(r$pair[[k]] - r$ref[[k]]) / .sc), tolerance)
    }
  }
  .p3 <- data.frame(
    tka = c(0.3, 0.1, 0.5),
    tcl = c(1, 1.2, 0.8),
    tv = 3,
    eka = c(0.1, -0.2, 0.05),
    ecl = c(-0.05, 0.15, 0.1)
  )
  # three subjects: the record at, between and before observations, and repeated
  # (`at`: the records' times per subject; the default has none at a subject's last observation)
  .ev3 <- function(rec, at = list(c(4, 12), 3, c(0.5, 7))) {
    .tm <- list(c(0.5, 1, 2, 4, 6, 8, 12, 16), c(0.25, 2, 4, 5, 9, 12, 14), c(1, 3, 4, 7, 10, 13, 20))
    .at <- at
    do.call(
      rbind,
      lapply(1:3, function(.i) {
        .d <- as.data.frame(et(amt = 100, cmt = "depot") |> et(.tm[[.i]]))
        .d <- .d[, c("time", "evid", "amt", "cmt")]
        .d$cmt <- ifelse(.d$evid == 0, "central", "depot")
        .r <- do.call(rbind, lapply(.at[[.i]], rec))
        .d <- rbind(.d, .r[, names(.d)])
        .d <- .d[order(.d$time, -.d$evid), ]
        cbind(id = .i, .d)
      })
    )
  }

  test_that("pair rows without event records beyond a bolus agree with the forward sensitivities (the harness)", {
    .M <- .mk()
    .ev <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"))
    .r <- .run(.M, .p3, .ev)
    .expectPairs(.r)
  })

  test_that("EVID 2 records (no jump, no solver restart): no pair term", {
    .M <- .mk()
    .ev <- .ev3(function(t) data.frame(time = t + c(0, 0.3), evid = 2, amt = 0, cmt = c("central", "depot")))
    .r <- .run(.M, .p3, .ev)
    .expectPairs(.r)
    # the same rows as the data without those records (they are not solver restarts)
    .ev0 <- .ev[.ev$evid != 2, ]
    .r0 <- .run(.M, .p3, .ev0)
    expect_equal(.r$pair, .r0$pair, tolerance = 1e-9)
  })

  test_that("replace (EVID 5) and multiply (EVID 6) records: the tangents' costates jump with the compartment", {
    .M <- .mk()
    .evM <- .ev3(function(t) data.frame(time = t, evid = 6, amt = 0.6, cmt = "central"))
    .expectPairs(.run(.M, .p3, .evM))
    .evR <- .ev3(function(t) data.frame(time = t, evid = 5, amt = 7, cmt = "central"))
    .expectPairs(.run(.M, .p3, .evR))
    # both, on both compartments, with a dose at the same time
    .evB <- .ev3(function(t) {
      data.frame(
        time = t,
        evid = c(6, 5, 1, 6),
        amt = c(1.5, 20, 30, 0.8),
        cmt = c("depot", "central", "depot", "central")
      )
    })
    .r <- .run(.M, .p3, .evB)
    .expectPairs(.r)
    # 1 and 4 threads: identical
    .r4 <- .run(.M, .p3, .evB, cores = 4L)
    expect_identical(.r4$pair, .r$pair)
    # at the last observation's time (no solver segment opens after it)
    .evL <- .ev3(
      function(t) data.frame(time = t, evid = c(6, 5), amt = c(0.6, 20), cmt = c("central", "depot")),
      at = list(16, 14, 20)
    )
    .expectPairs(.run(.M, .p3, .evL))
  })

  test_that("steady-state doses (ss = 1 bolus, infusion, continuous infusion): the period's pair quadrature", {
    .M <- .mk()
    .obs <- list(c(0.5, 1, 2, 4, 6, 8, 12, 16), c(0, 0.25, 2, 4, 5, 9, 12, 14), c(1, 3, 4, 7, 10, 13, 20))
    .mkEv <- function(dose) {
      do.call(
        rbind,
        lapply(1:3, function(.i) {
          .d <- as.data.frame(dose(.i) |> et(.obs[[.i]]))
          .d$cmt <- ifelse(.d$evid == 0, "central", as.character(.d$cmt))
          for (.n in setdiff(c("ii", "addl", "ss", "rate"), names(.d))) {
            .d[[.n]] <- 0
          }
          .d[is.na(.d)] <- 0
          cbind(id = .i, .d[order(.d$time, -.d$evid), c("time", "evid", "amt", "cmt", "ii", "addl", "ss", "rate")])
        })
      )
    }
    # bolus at the window start, with later doses (addl); subject 2 observes at the dose time
    .evB <- .mkEv(function(.i) et(amt = 100, cmt = "depot", ii = c(12, 8, 24)[.i], ss = 1, addl = c(1, 2, 0)[.i]))
    .rB <- .run(.M, .p3, .evB)
    .expectPairs(.rB)
    .rB4 <- .run(.M, .p3, .evB, cores = 4L)
    expect_identical(.rB4$pair, .rB$pair)
    # a steady-state dose after a first dose (between observations: the state is replaced there)
    .evI <- .mkEv(function(.i) {
      et(amt = 50, cmt = "depot") |> et(time = c(3, 4.5, 7)[.i], amt = 100, cmt = "depot", ii = 12, ss = 1)
    })
    .expectPairs(.run(.M, .p3, .evI))
    # infusion with a duration shorter than ii, into the central compartment
    .evF <- .mkEv(function(.i) et(amt = 100, rate = c(50, 25, 100)[.i], cmt = "central", ii = 12, ss = 1))
    .expectPairs(.run(.M, .p3, .evF))
    # continuous infusion (amt = 0, rate > 0)
    .evC <- .mkEv(function(.i) et(amt = 0, rate = c(10, 5, 20)[.i], cmt = "central", ss = 1))
    .expectPairs(.run(.M, .p3, .evC))
    # a steady-state dose at the last observation's time
    .evL <- .mkEv(function(.i) {
      et(amt = 50, cmt = "depot") |> et(time = c(16, 14, 20)[.i], amt = 100, cmt = "depot", ii = 12, ss = 1)
    })
    .expectPairs(.run(.M, .p3, .evL))
    # several steady states in one subject, each with its own regimen: bolus, then infusion, then continuous
    .evM <- .mkEv(function(.i) {
      et(amt = 100, cmt = "depot", ii = 12, ss = 1) |>
        et(time = c(5, 6, 8)[.i], amt = 60, rate = 30, cmt = "central", ii = 8, ss = 1) |>
        et(time = c(11, 10, 15)[.i], amt = 0, rate = 7, cmt = "central", ss = 1)
    })
    .rM <- .run(.M, .p3, .evM)
    .expectPairs(.rM)
    expect_identical(.run(.M, .p3, .evM, cores = 4L)$pair, .rM$pair)
  })

  test_that("a bioavailability that reads the directions: the bolus's second-order jump term", {
    .M <- .mk("f(depot) = exp(0.5*eka - 0.3*ecl*ecl + 0.2*eka*ecl)")
    expect_true(isTRUE(.M$x$jacComp$h2$depBolus))
    expect_true(any(.M$x$jacComp$h2$row >= 1048576L + 16L))
    # doses at, between and before observations, repeated; the first at the subject's first record
    .ev <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"))
    .r <- .run(.M, .p3, .ev)
    .expectPairs(.r)
    .r4 <- .run(.M, .p3, .ev, cores = 4L)
    expect_identical(.r4$pair, .r$pair)
    # at the last observation's time
    .evL <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"), at = list(16, 14, 20))
    .expectPairs(.run(.M, .p3, .evL))
    # a replace record sets the compartment to F amt: the same term
    .evP <- .ev3(function(t) data.frame(time = t, evid = 5, amt = 30, cmt = "depot"))
    .expectPairs(.run(.M, .p3, .evP))
    # a multiply record on a compartment whose F and lag read no direction (central) is the costate's scaling: rows
    # formed.  On the depot its factor is the bioavailability's too (multPrep): rows formed.  Not so infusions at
    # steady state
    .evR <- et(amt = 100, cmt = "depot") |> et(time = 2, evid = 6, amt = 0.5, cmt = "central") |> et(c(1, 4, 8, 12))
    .expectPairs(.run(.M, .p3[1, ], .evR))
    .evRD <- et(amt = 100, cmt = "depot") |> et(time = 2, evid = 6, amt = 0.5, cmt = "depot") |> et(c(1, 4, 8, 12))
    .expectPairs(.run(.M, .p3[1, ], .evRD))
    # with declared blocks of the model states (the tangents' jump feeds the model states' vector)
    .Mb <- .M
    .Mb$jac <- c(.Mb$jac, list(blk = cbind(.M$tan[, 1:2], matrix(-1L, 2, ncol(.M$tan) - 2))))
    .expectPairs(.run(.Mb, .p3[1, ], .evRD))
    # three subjects, two records on the depot (one before the dose has gone), and with a dose at the same time
    .evRM <- .ev3(function(t) data.frame(time = t, evid = c(6, 1), amt = c(0.6, 25), cmt = "depot"))
    .rRM <- .run(.M, .p3, .evRM)
    .expectPairs(.rRM)
    expect_identical(.run(.M, .p3, .evRM, cores = 4L)$pair, .rRM$pair)
    .expectPairs(.run(.Mb, .p3, .evRM))
    # a dose before the multiply record at one time
    .evDM <- do.call(
      rbind,
      lapply(1:3, function(.i) {
        cbind(
          id = .i,
          data.frame(
            time = c(0, 0.5, 1, 2, 3, 3, 4, 8, 12, 16),
            evid = c(1, 0, 0, 0, 1, 6, 0, 0, 0, 0),
            amt = c(100, 0, 0, 0, 25, 0.6, 0, 0, 0, 0),
            cmt = c("depot", rep("central", 3), "depot", "depot", rep("central", 4))
          )
        )
      })
    )
    .expectPairs(.run(.M, .p3, .evDM))
    .expectPairs(.run(.Mb, .p3, .evDM))
    .evR2 <- .ev3(
      function(t) data.frame(time = t, evid = 6, amt = 0.6, cmt = "depot"),
      at = list(c(0.4, 4), 1, c(0.5, 7))
    )
    .expectPairs(.run(.M, .p3, .evR2))
    # the multiply at the last observation's time
    .evRL <- .ev3(function(t) data.frame(time = t, evid = 6, amt = 0.6, cmt = "depot"), at = list(16, 14, 20))
    .expectPairs(.run(.M, .p3, .evRL))
    # a bioavailability that reads one direction only, the other a state's tangent only
    .M1 <- .mk("f(depot) = exp(0.4*ecl)")
    .expectPairs(.run(.M1, .p3, .evRM))
    .M2 <- .mk(c("f(depot) = exp(0.3*eka + 0.2*ecl)", "f(central) = exp(-0.4*eka)"))
    .evRB <- .ev3(function(t) data.frame(time = t, evid = 6, amt = c(0.6, 1.4), cmt = c("depot", "central")))
    .expectPairs(.run(.M2, .p3, .evRB))
    .evS <- et(amt = 100, rate = 50, cmt = "depot", ii = 12, ss = 1) |> et(c(1, 4, 8, 12))
    expect_true(all(is.na(.run(.M, .p3[1, ], .evS)$pair[[1]])))
    # a steady-state bolus: the period's dose term with the fixed point's costate, then later doses
    .evB <- et(amt = 100, cmt = "depot", ii = 12, ss = 1, addl = 1) |> et(c(0, 1, 4, 8, 12, 13, 20))
    .expectPairs(.run(.M, .p3[2, ], .evB))
    # a duration that reads a direction with equations that read time: no pair rows at all (the engine is not
    # asked: `dep` without `depBolus`)
    .xl <- .rxAdjointExpand(
      rxModelVars(paste0(.zText("dur(depot) = exp(eka)"), "\nd/dt(tm) = t*exp(eka)")),
      character(0),
      slots = FALSE,
      jac = FALSE,
      hvp = .eta,
      outputs = c(o1 = "central"),
      hess = TRUE
    )
    expect_true(any(.xl$jacComp$h2$dep))
    expect_false(isTRUE(.xl$jacComp$h2$depBolus))
  })

  test_that("a lag time that reads the directions (bolus): the landing time moves", {
    .lag <- "exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    # into the depot (linear in the dosed state)
    .M <- .mk(sprintf("alag(depot) = %s", .lag))
    expect_true(isTRUE(.M$x$jacComp$h2$depMove))
    .ev <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"))
    .r <- .run(.M, .p3, .ev)
    .expectPairs(.r)
    .r4 <- .run(.M, .p3, .ev, cores = 4L)
    expect_identical(.r4$pair, .r$pair)
    # into the central compartment (its equation is not linear in the dosed state)
    .Mc <- .mk(sprintf("alag(central) = %s", .lag))
    .evc <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "central"))
    .expectPairs(.run(.Mc, .p3, .evc))
    # a lag and a bioavailability, both reading the directions
    .Mb <- .mk(c(
      sprintf("alag(central) = %s", .lag),
      "f(central) = exp(0.5*eka - 0.3*ecl*ecl)",
      "f(depot) = exp(0.2*ecl)"
    ))
    .expectPairs(.run(.Mb, .p3, .evc))
    # at steady state the rows are not formed
    .evS <- et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(c(1, 4, 8, 12))
    expect_true(all(is.na(.run(.M, .p3[1, ], .evS)$pair[[1]])))
    # equations that read time: no lag rows (the second time derivative of the state would need f_t)
    .xt <- .rxAdjointExpand(
      rxModelVars(paste0(.zText(sprintf("alag(depot) = %s", .lag)), "\nd/dt(tm) = t*exp(eka)")),
      character(0),
      slots = FALSE,
      jac = FALSE,
      hvp = .eta,
      outputs = c(o1 = "central"),
      hess = TRUE
    )
    expect_false(isTRUE(.xt$jacComp$h2$depMove))
    expect_true(any(.xt$jacComp$h2$dep))
  })

  test_that("infusions whose rate, duration, bioavailability or lag time reads the directions", {
    .mod <- "exp(%s + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    # three subjects, an infusion at the first record and a second one later; `rate`, `dur` as in the data
    .evI <- function(cmt, rate = 0, dur = 0, t2 = c(6, 7.5, 9)) {
      .tm <- list(c(0.5, 1, 2, 4, 6.2, 8, 12, 16), c(0, 0.25, 2, 4, 5, 9, 12, 14), c(1, 3, 4, 7, 10, 13, 20))
      do.call(
        rbind,
        lapply(1:3, function(.i) {
          .o <- data.frame(time = .tm[[.i]], evid = 0, amt = 0, cmt = "central", rate = 0, dur = 0)
          .d <- data.frame(time = c(0, t2[.i]), evid = 1, amt = c(100, 50), cmt = cmt, rate = rate, dur = dur)
          .d <- rbind(.o, .d)
          cbind(id = .i, .d[order(.d$time, -.d$evid), ])
        })
      )
    }
    # modeled duration
    .Md <- .mk(sprintf("dur(depot) = %s", sprintf(.mod, "0.5")))
    expect_true(isTRUE(.Md$x$jacComp$h2$depMove))
    expect_identical(unname(.Md$x$jacComp$h2$depKinds), c(FALSE, FALSE, FALSE, TRUE))
    .rd <- .run(.Md, .p3, .evI("depot", rate = -2))
    .expectPairs(.rd)
    expect_identical(.run(.Md, .p3, .evI("depot", rate = -2), cores = 4L)$pair, .rd$pair)
    # modeled rate, into the central compartment
    .Mr <- .mk(sprintf("rate(central) = %s", sprintf(.mod, "3")))
    .expectPairs(.run(.Mr, .p3, .evI("central", rate = -1)))
    # a bioavailability on a fixed rate (the stop moves) and on a fixed duration (the rate scales)
    .Mf <- .mk("f(central) = exp(0.3*eka - 0.2*ecl + 0.1*eka*ecl)")
    .expectPairs(.run(.Mf, .p3, .evI("central", rate = 40)))
    .expectPairs(.run(.Mf, .p3, .evI("central", dur = 2)))
    # a lag time on an infusion (start and stop move)
    .Ml <- .mk(sprintf("alag(central) = %s", sprintf(.mod, "-0.7")))
    .expectPairs(.run(.Ml, .p3, .evI("central", rate = 40)))
    # ... reading a covariate that changes between the record and the landing
    .Mlw <- .mk(sprintf("alag(central) = %s*(1+0.05*WT)", sprintf(.mod, "-0.7")))
    .evw <- .evI("central", rate = 40)
    .evw$WT <- 60 + 3 * .evw$time
    .expectPairs(.run(.Mlw, .p3, .evw))
    # all of them: modeled duration with a bioavailability and a lag time
    .Ma <- .mk(c(
      sprintf("dur(depot) = %s", sprintf(.mod, "0.5")),
      "f(depot) = exp(0.3*eka - 0.2*ecl)",
      sprintf("alag(depot) = %s", sprintf(.mod, "-0.7"))
    ))
    .expectPairs(.run(.Ma, .p3, .evI("depot", rate = -2)))
    # and boluses under the same model (a bolus into the depot does not read its dur(): rxode2 says so)
    .expectPairs(suppressWarnings(
      .run(.Ma, .p3, .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "central")))
    ))
  })

  test_that("a lag time that reads a direction some state has no tangent along (a pruned layout): rows, not NA", {
    # the depot never reads ecl, so its tangent along (ecl, eka) is structurally zero: a pruned layout drops it
    .lag <- "exp(-0.7 + 0.4*eka)"
    .drop <- function(M) {
      M$tan[1L, match("rx__sens_depot_BY_ecl__", M$zn)] <- -1L
      M
    }
    .M <- .drop(.mk(sprintf("alag(depot) = %s", .lag)))
    expect_equal(sum(.M$tan < 0L), 1L)
    # a bolus whose landing time moves (lagPrep)
    .expectPairs(.run(.M, .p3, .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"))))
    # an infusion whose start and stop move (infPrep)
    .evI <- do.call(
      rbind,
      lapply(1:3, function(.i) {
        .o <- data.frame(time = c(0.5, 1, 2, 4, 6.2, 8, 12, 16), evid = 0, amt = 0, cmt = "central", rate = 0)
        .d <- data.frame(time = c(0, 6), evid = 1, amt = c(100, 50), cmt = "depot", rate = 40)
        .d <- rbind(.o, .d)
        cbind(id = .i, .d[order(.d$time, -.d$evid), ])
      })
    )
    .expectPairs(.run(.M, .p3, .evI))
  })

  test_that("ss = 2 doses: the added regimen's own steady state", {
    .M <- .mk()
    .obs <- list(c(0.5, 1, 2, 4, 6, 8, 12, 16), c(0.25, 2, 4, 5, 9, 12, 14), c(1, 3, 4, 7, 10, 13, 20))
    .mkEv <- function(dose) {
      do.call(
        rbind,
        lapply(1:3, function(.i) {
          .d <- as.data.frame(dose(.i) |> et(.obs[[.i]]))
          .d$cmt <- ifelse(.d$evid == 0, "central", as.character(.d$cmt))
          for (.n in setdiff(c("ii", "addl", "ss", "rate"), names(.d))) {
            .d[[.n]] <- 0
          }
          .d[is.na(.d)] <- 0
          cbind(id = .i, .d[order(.d$time, -.d$evid), c("time", "evid", "amt", "cmt", "ii", "addl", "ss", "rate")])
        })
      )
    }
    # a bolus regimen added on what a first dose left: between observations, at one, at the last one
    .evB <- .mkEv(function(.i) {
      et(amt = 100, cmt = "depot") |> et(time = c(3, 4, 20)[.i], amt = 50, cmt = "depot", ii = c(12, 8, 24)[.i], ss = 2)
    })
    .rB <- .run(.M, .p3, .evB)
    .expectPairs(.rB)
    expect_identical(.run(.M, .p3, .evB, cores = 4L)$pair, .rB$pair)
    # an infusion regimen added on a steady state (ss = 1, then ss = 2 at the same time, as NONMEM data do)
    .evI <- .mkEv(function(.i) {
      et(amt = 100, cmt = "depot", ii = 12, ss = 1) |>
        et(time = c(0, 0, 5)[.i], amt = 60, rate = 30, cmt = "central", ii = c(12, 8, 12)[.i], ss = 2)
    })
    .expectPairs(.run(.M, .p3, .evI))
  })

  test_that("records the reversal does not transpose give NA pair rows, not numbers", {
    .M <- .mk()
    # (a compartment switched off is transposed: test-adjoint-off-evid7.R)
    # ss = 2 with a bioavailability that reads a direction
    .Mf <- .mk("f(depot) = exp(0.5*eka - 0.3*ecl*ecl)")
    .ev2 <- et(amt = 100, cmt = "depot") |>
      et(time = 6, amt = 50, cmt = "depot", ii = 12, ss = 2) |>
      et(c(1, 4, 8, 12))
    expect_true(all(is.na(.run(.Mf, .p3[1, ], .ev2)$pair[[1]])))
  })
  test_that("ss = 2 infusion with an eta in a modeled rate or duration: first-order served elsewhere, pair rows NA", {
    for (.ex in c("rate(central) = 20*exp(0.2*eka)", "dur(central) = 2*exp(0.2*eka)")) {
      .Mr <- .mk(.ex)
      .evr <- et(amt = 100, cmt = "central", rate = if (startsWith(.ex, "rate")) -1 else -2, ii = 12, ss = 2) |>
        et(c(1, 4, 8, 11))
      expect_true(all(is.na(.run(.Mr, .p3[1, ], .evr)$pair[[1]])))
    }
  })
  test_that("an ss = 2 dose with parameters in the layout (np > 0) gives NA pair rows: its first-order parameter term is not formed", {
    # (the harness solves a layout of its own without parameters and refuses np > 0: here z is the expansion itself,
    # its tangents plain states)
    .x <- .rxAdjointExpand(.zText(), "tka", slots = FALSE, hvp = .eta, outputs = c(o1 = "central"), hess = TRUE)
    expect_identical(.x$np, 1L)
    .mx <- rxode2(.x$text)
    .jac <- c(list(model = .rxAdjointVjpModel(.mx, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
    .tan <- cbind(rbind(2:3, 4:5), matrix(-1L, 2, 4))
    set.seed(3)
    .cv <- cbind(matrix(rnorm(8), 4, 2), matrix(0, 4, 4))
    .go <- function(ev) {
      .rxAdjointSeeded(
        .mx,
        .p3[1, ],
        ev,
        NULL,
        1L,
        method = "liblsodaadj",
        atol = 1e-11,
        rtol = 1e-11,
        ssAtol = 1e-11,
        ssRtol = 1e-11,
        maxSS = 100000L,
        passes = list(list(.cv)),
        jac = .jac,
        pairs = list(tan = .tan, par = 0:1, all = TRUE, outSeed = list(list(matrix(0, 4, 1))))
      )
    }
    .mz <- rxode2(.zText())
    .fd <- function(ev) {
      .f <- function(h) {
        .q <- .p3[1, ]
        .q$tka <- .q$tka + h
        .s <- as.data.frame(rxSolve(
          .mz,
          .q,
          ev,
          method = "dop853",
          atol = 1e-13,
          rtol = 1e-13,
          ssAtol = 1e-13,
          ssRtol = 1e-13,
          maxSS = 100000L
        ))
        sum(.cv[, 1:2] * as.matrix(.s[, .st]))
      }
      .d <- function(h) (.f(h) - .f(-h)) / (2 * h)
      (4 * .d(5e-4) - .d(1e-3)) / 3
    }
    .evS <- et(amt = 100, cmt = "depot") |>
      et(time = 6, amt = 50, cmt = "depot", ii = 12, ss = 2) |>
      et(c(1, 4, 8, 12))
    .r <- .go(.evS)
    expect_equal(as.integer(.r$ok), 1L)
    expect_equal(as.vector(.r$grad[[1]][[1]]), .fd(.evS), tolerance = 1e-7)
    expect_true(all(is.na(.r$pairK[[1]][[1]])))
    # an ss = 1 dose on the same layout has both
    .ev1 <- et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(c(1, 4, 8, 12))
    .r1 <- .go(.ev1)
    expect_equal(as.vector(.r1$grad[[1]][[1]]), .fd(.ev1), tolerance = 1e-7)
    expect_true(all(is.finite(.r1$pairK[[1]][[1]])))
    # the same data with no parameter in the layout (np = 0) has its rows
    .r0 <- .run(.mk(), .p3[1, ], .evS)
    .expectPairs(.r0)
    # a second-order dependence of the dosing (a bioavailability that reads a direction) also gives NA
    .Mf <- .mk("f(depot) = exp(0.5*eka - 0.3*ecl*ecl)")
    expect_true(all(is.na(.run(.Mf, .p3[1, ], .evS)$pair[[1]])))
  })

  test_that("a multiply record with parameters in the layout (np > 0): the first-order gradient is exact, pair rows NA where F reads a direction", {
    # (the layout is the plain expansion: z = x and its eta tangents as plain states, the cover on x)
    # (F with and without the parameter in it: raw F_p x is the term of the replayed pre-record state)
    for (.Fd in c("f(depot) = exp(0.5*eka - 0.3*ecl)", "f(depot) = exp(0.5*eka - 0.3*ecl + 0.4*tka)")) {
      .x <- .rxAdjointExpand(.zText(.Fd), "tka", slots = FALSE, hvp = .eta, outputs = c(o1 = "central"), hess = TRUE)
      expect_identical(.x$np, 1L)
      .mx <- rxode2(.x$text)
      .jac <- c(list(model = .rxAdjointVjpModel(.mx, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
      .tan <- cbind(rbind(2:3, 4:5), matrix(-1L, 2, 4))
      set.seed(3)
      .cv <- cbind(matrix(rnorm(8), 4, 2), matrix(0, 4, 4))
      .go <- function(ev, cv = .cv) {
        .rxAdjointSeeded(
          .mx,
          .p3[1, ],
          ev,
          NULL,
          1L,
          method = "liblsodaadj",
          atol = 1e-11,
          rtol = 1e-11,
          ssAtol = 1e-11,
          ssRtol = 1e-11,
          maxSS = 100000L,
          passes = list(list(cv)),
          jac = .jac,
          pairs = list(tan = .tan, par = 0:1, all = TRUE, outSeed = list(list(matrix(0, 4, 1))))
        )
      }
      .mz <- rxode2(.zText(.Fd))
      .fd <- function(ev) {
        .f <- function(h) {
          .q <- .p3[1, ]
          .q$tka <- .q$tka + h
          .s <- as.data.frame(rxSolve(
            .mz,
            .q,
            ev,
            method = "dop853",
            atol = 1e-13,
            rtol = 1e-13,
            ssAtol = 1e-13,
            ssRtol = 1e-13,
            maxSS = 100000L
          ))
          sum(.cv[, 1:2] * as.matrix(.s[, .st]))
        }
        .d <- function(h) (.f(h) - .f(-h)) / (2 * h)
        (4 * .d(5e-4) - .d(1e-3)) / 3
      }
      .chk <- function(ev) {
        .r <- .go(ev)
        expect_equal(as.integer(.r$ok), 1L)
        expect_equal(as.vector(.r$grad[[1]][[1]]), .fd(ev), tolerance = 1e-7)
        .r
      }
      # F reads the directions (the depot): the multiply's first-order term raw F_p x (the replayed pre-record state)
      .evD <- et(amt = 100, cmt = "depot") |> et(time = 2, evid = 6, amt = 0.5, cmt = "depot") |> et(c(1, 4, 8, 12))
      expect_true(all(is.na(.chk(.evD)$pairK[[1]][[1]])))
      # seeds on the tangents too: their costates feed x_c at the record, and the jump's parameter terms are not
      # formed: NA, not a number missing them
      .cvT <- .cv
      .cvT[, 3:6] <- rnorm(16)
      expect_true(all(is.na(.go(.evD, .cvT)$grad[[1]][[1]])))
      # seeds on the depot's tangents: its jump's first-order terms are not formed, so NA rather than a wrong number
      expect_true(all(is.na(.go(.evD, matrix(rnorm(24), 4, 6))$grad[[1]][[1]])))
      # a second multiply, one before the dose has gone
      .evD2 <- et(amt = 100, cmt = "depot") |>
        et(time = 0.5, evid = 6, amt = 0.7, cmt = "depot") |>
        et(time = 2, evid = 6, amt = 0.5, cmt = "depot") |>
        et(c(1, 4, 8, 12))
      .chk(.evD2)
      # a compartment whose F reads no direction
      .evC <- et(amt = 100, cmt = "depot") |> et(time = 2, evid = 6, amt = 0.5, cmt = "central") |> et(c(1, 4, 8, 12))
      .chk(.evC)
      # an ss = 2 dose after a multiply record on the depot
      .evS <- et(amt = 100, cmt = "depot") |>
        et(time = 2, evid = 6, amt = 0.5, cmt = "depot") |>
        et(time = 6, amt = 50, cmt = "depot", ii = 12, ss = 2) |>
        et(c(1, 4, 8, 12))
      expect_true(all(is.na(.chk(.evS)$pairK[[1]][[1]])))
    }
  })

  test_that("a multiply record together with a modeled rate, duration or bioavailability of the infusions: rows formed; a lag time on its compartment: served", {
    .mod <- "exp(%s + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .evM <- function(cmt, rate = 0, dur = 0, mcmt = cmt, tm = 2.5) {
      .d <- rbind(
        data.frame(time = c(0.5, 1, 2, 4, 6.2, 8, 12, 16), evid = 0, amt = 0, cmt = "central", rate = 0, dur = 0),
        data.frame(time = 0, evid = 1, amt = 100, cmt = cmt, rate = rate, dur = dur),
        data.frame(time = tm, evid = 6, amt = 0.6, cmt = mcmt, rate = 0, dur = 0)
      )
      cbind(id = 1, .d[order(.d$time, -.d$evid), ])
    }
    .Md <- .mk(sprintf("dur(depot) = %s", sprintf(.mod, "0.5")))
    # the record inside the window, after the stop, and on the other compartment
    .expectPairs(.run(.Md, .p3[1, ], .evM("depot", rate = -2)))
    .expectPairs(.run(.Md, .p3[1, ], .evM("depot", rate = -2, tm = 9)))
    .expectPairs(.run(.Md, .p3[1, ], .evM("depot", rate = -2, mcmt = "central")))
    .Mr <- .mk(sprintf("rate(central) = %s", sprintf(.mod, "3")))
    .expectPairs(.run(.Mr, .p3[1, ], .evM("central", rate = -1)))
    .expectPairs(.run(.Mr, .p3[1, ], .evM("central", rate = -1, tm = 9)))
    .Mrf <- .mk(c(sprintf("rate(central) = %s", sprintf(.mod, "3")), "f(central) = exp(0.3*eka - 0.2*ecl)"))
    .expectPairs(.run(.Mrf, .p3[1, ], .evM("central", rate = -1)))
    .Mf <- .mk("f(central) = exp(0.3*eka - 0.2*ecl + 0.1*eka*ecl)")
    .expectPairs(.run(.Mf, .p3[1, ], .evM("central", rate = 40)))
    .expectPairs(.run(.Mf, .p3[1, ], .evM("central", dur = 2)))
    # a lag time on the infusion's compartment, the record on the other
    .Ml <- .mk(sprintf("alag(central) = %s", sprintf(.mod, "-0.7")))
    .expectPairs(.run(.Ml, .p3[1, ], .evM("central", rate = 40, mcmt = "depot")))
    .Mld <- .mk(sprintf("alag(depot) = %s", sprintf(.mod, "-0.7")))
    .expectPairs(.run(.Mld, .p3[1, ], .evM("depot", rate = 40, mcmt = "central")))
    # the lag time of the record's own compartment moves the record: its moving-time terms (K-mapped lag rows)
    .expectPairs(.run(.Ml, .p3[1, ], .evM("central", rate = 40, tm = 1.5)))
    .expectPairs(.run(.Mld, .p3[1, ], .evM("depot", rate = 40, tm = 1.5)))
    .expectPairs(.run(.Mld, .p3[1, ], .evM("depot", rate = 40, tm = 4)))
    .expectPairs(.run(.Ml, .p3[1, ], .evM("central", rate = 40, tm = 4)))
  })

  test_that("a multiply record on a lagged compartment whose lag gradient is 0 at the record (no lag rows formed), and the F-and-lag combination is declined visibly", {
    .evM <- function(cmt, mcmt = cmt, tm = 2.5) {
      .d <- rbind(
        data.frame(time = c(0.5, 1, 2, 4, 6.2, 8, 12, 16), evid = 0, amt = 0, cmt = "central"),
        data.frame(time = 0, evid = 1, amt = 100, cmt = cmt),
        data.frame(time = tm, evid = 6, amt = 0.6, cmt = mcmt)
      )
      cbind(id = 1, .d[order(.d$time, -.d$evid), ])
    }
    # the lag reads eka structurally, but its gradient is 0 at tv = 3 (the correction of the record is nothing, not stale memory)
    .M0 <- .mk("alag(depot) = 0.5 + eka*(tv - 3)")
    .expectPairs(.run(.M0, .p3[1, ], .evM("depot", tm = 1.5)))
    .expectPairs(.run(.M0, .p3[1, ], .evM("depot", tm = 4)))
    # two such records one after the other
    .ev2 <- rbind(.evM("depot", tm = 1.5), data.frame(id = 1, time = 3, evid = 6, amt = 0.8, cmt = "depot"))
    .expectPairs(.run(.M0, .p3[1, ], .ev2[order(.ev2$time, -.ev2$evid), ]))
    # a multiply record whose compartment has both a bioavailability and a lag time that read a direction: refused (NA rows)
    .Mfl <- .mk(c("alag(depot) = exp(-0.7 + 0.4*eka - 0.2*ecl)", "f(depot) = exp(0.3*eka - 0.2*ecl)"))
    .r <- .run(.Mfl, .p3[1, ], .evM("depot", tm = 4))
    expect_equal(as.integer(.r$ok), 1L)
    expect_true(all(is.na(.r$pair[[1]])))
    .Ml <- .mk("alag(depot) = exp(-0.7 + 0.4*eka - 0.2*ecl)")
    .expectPairs(.run(.Ml, .p3[1, ], .evM("depot", tm = 4)))
  })

  test_that("a replace record on a compartment whose lag time (and bioavailability) reads a direction moves with it", {
    .evR <- function(cmt, rate = 0, tm = 4, amt = 30) {
      .d <- rbind(
        data.frame(time = c(0.5, 1, 2, 4.1, 6.2, 8, 12, 16), evid = 0, amt = 0, cmt = "central", rate = 0),
        data.frame(time = 0, evid = 1, amt = 100, cmt = cmt, rate = rate),
        data.frame(time = tm, evid = 5, amt = amt, cmt = cmt, rate = 0)
      )
      cbind(id = 1, .d[order(.d$time, -.d$evid), ])
    }
    .lag <- "alag(%s) = exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .bio <- "f(%s) = exp(0.3*eka - 0.2*ecl + 0.1*eka*ecl)"
    for (.c in c("depot", "central")) {
      for (.M in list(.mk(sprintf(.lag, .c)), .mk(c(sprintf(.lag, .c), sprintf(.bio, .c))))) {
        # after a bolus, inside an infusion and after it; a replace with 0
        .expectPairs(.run(.M, .p3[1, ], .evR(.c)))
        .expectPairs(.run(.M, .p3[1, ], .evR(.c, rate = 20)))
        .expectPairs(.run(.M, .p3[1, ], .evR(.c, rate = 60)))
        .expectPairs(.run(.M, .p3[1, ], .evR(.c, amt = 0)))
      }
    }
  })

  test_that("a lag time that reads a direction with two boluses into the lagged compartment landing together", {
    .lag <- "exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .M <- .mk(sprintf("alag(depot) = %s", .lag))
    # they add up and move as one: the rows are those of the forward sensitivities
    .ev <- .ev3(function(t) data.frame(time = t, evid = 1, amt = c(40, 20), cmt = "depot"))
    .expectPairs(.run(.M, .p3, .ev))
    # with a bioavailability that reads a direction as well
    .Mf <- .mk(c(sprintf("alag(depot) = %s", .lag), "f(depot) = exp(0.5*eka - 0.3*ecl*ecl)"))
    .expectPairs(.run(.Mf, .p3, .ev))
    expect_identical(.run(.M, .p3, .ev, cores = 4L)$pair, .run(.M, .p3, .ev)$pair)
  })

  test_that("a lag time that reads a direction with another kind of event landing at the same time", {
    .lag <- "exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .M <- .mk(sprintf("alag(depot) = %s", .lag))
    # subject 1's lag, so that a record at 4 + lag lands with the lagged bolus: the bolus's moving-time term reads the
    # states right before and after it among the records there
    .l1 <- exp(-0.7 + 0.4 * .p3$eka[1] - 0.2 * .p3$ecl[1] + 0.1 * .p3$eka[1] * .p3$ecl[1])
    .ev0 <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"), at = list(4, 4, 4))
    .ev0$rate <- 0
    .evAt <- function(...) {
      .ev <- rbind(.ev0, data.frame(id = 1, ...))
      .ev[order(.ev$id, .ev$time, -.ev$evid), ]
    }
    .at <- function(M, ...) suppressWarnings(.run(M, .p3, .evAt(...)))
    # a bolus and a replace record into the central compartment
    .expectPairs(.at(.M, time = 4 + .l1, evid = 1, amt = 15, cmt = "central", rate = 0))
    .expectPairs(.at(.M, time = 4 + .l1, evid = 5, amt = 15, cmt = "central", rate = 0))
    # an infusion starting there, and one stopping there
    .expectPairs(.at(.M, time = 4 + .l1, evid = 1, amt = 20, cmt = "central", rate = 10))
    .expectPairs(.at(.M, time = 4 + .l1 - 2, evid = 1, amt = 20, cmt = "central", rate = 10))
    # an infusion into the lagged compartment, recorded at the landing time
    .expectPairs(.at(.M, time = 4 + .l1, evid = 1, amt = 20, cmt = "depot", rate = 10))
    # with a bioavailability that reads a direction as well
    .Mf <- .mk(c(sprintf("alag(depot) = %s", .lag), "f(depot) = exp(0.5*eka - 0.3*ecl*ecl)"))
    .evf <- .evAt(time = 4 + .l1, evid = 1, amt = 15, cmt = "central", rate = 0)
    .rf <- suppressWarnings(.run(.Mf, .p3, .evf))
    .expectPairs(.rf)
    expect_identical(suppressWarnings(.run(.Mf, .p3, .evf, cores = 4L))$pair, .rf$pair)
    # a multiply record on a compartment without a lag time is served under such a lag time as well
    .expectPairs(.at(.M, time = 4 + .l1, evid = 6, amt = 0.5, cmt = "central", rate = 0))
  })

  test_that("a lag time that reads a direction with a reset (EVID 3) record (#2417)", {
    .lag <- "exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .M <- .mk(sprintf("alag(depot) = %s", .lag))
    .Mf <- .mk(c(sprintf("alag(depot) = %s", .lag), "f(depot) = exp(0.5*eka - 0.3*ecl*ecl)"))
    # boluses at 4 and 8 with a reset at 6 (subject 1: at an observation; subjects 2 and 3: the reset is the next
    # record after the bolus at 4 lands)
    .ev <- .ev3(
      function(t) data.frame(time = c(4, 6, 8), evid = c(1, 3, 1), amt = c(40, 0, 40), cmt = "depot"),
      at = list(0, 0, 0)
    )
    .r <- .run(.M, .p3, .ev)
    .expectPairs(.r)
    expect_identical(.run(.M, .p3, .ev, cores = 4L)$pair, .r$pair)
    .expectPairs(.run(.Mf, .p3, .ev))
    # a bolus and a reset an hour later, at, between and before observations, repeated
    .expectPairs(.run(
      .Mf,
      .p3,
      .ev3(function(t) {
        data.frame(time = t + c(0, 1), evid = c(1, 3), amt = c(40, 0), cmt = "depot")
      })
    ))
    # a reset at the landing time of a lagged bolus: served exactly (the forward's convention, which agrees with central
    # finite differences of its first-order rows to 1e-9); it was NA rows before the reversal handled the tie
    .l <- exp(-0.7 + 0.4 * .p3$eka - 0.2 * .p3$ecl + 0.1 * .p3$eka * .p3$ecl)
    .evL <- do.call(
      rbind,
      lapply(1:3, function(.i) {
        .d <- rbind(
          data.frame(time = c(0, 4, 4 + .l[.i], 8), evid = c(1, 1, 3, 1), amt = c(100, 40, 0, 40), cmt = "depot"),
          data.frame(time = c(1, 2, 4, 6, 8, 12, 16), evid = 0, amt = 0, cmt = "central")
        )
        cbind(id = .i, .d[order(.d$time, -.d$evid), ])
      })
    )
    .expectPairs(.run(.Mf, .p3, .evL))
    .expectPairs(.run(.M, .p3, .evL))
  })

  test_that("a lag time that reads a direction with an EVID 2 record at the dose's time", {
    .lag <- "exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .M <- .mk(sprintf("alag(depot) = %s", .lag))
    .ev <- .ev3(function(t) data.frame(time = t, evid = c(1, 2), amt = c(40, 0), cmt = c("depot", "central")))
    .r <- .run(.M, .p3, .ev)
    .expectPairs(.r)
    # an EVID 2 record is no event: the rows are those of the data without it
    .ev0 <- .ev[.ev$evid != 2, ]
    expect_equal(.run(.M, .p3, .ev0)$pair, .r$pair, tolerance = 1e-9)
  })
  test_that("a lag time that reads a covariate changing between the dose record and its landing", {
    .lag <- "exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    # the forward solve reads alag() with the dose record's covariates: so do the lag's rows
    .M <- .mk(sprintf("alag(depot) = %s*(1+0.05*WT)", .lag))
    .ev0 <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"))
    for (.wt in list(
      function(t) ifelse(t < 5, 60, 90),
      function(t) 60 + 3 * t,
      function(t) ifelse(t < 0.2, 60, 90)
    )) {
      .ev <- .ev0
      .ev$WT <- .wt(.ev$time)
      .expectPairs(.run(.M, .p3, .ev))
    }
    .ev <- .ev0
    .ev$WT <- 60 + 3 * .ev$time
    .r <- .run(.M, .p3, .ev)
    expect_identical(.run(.M, .p3, .ev, cores = 4L)$pair, .r$pair)
    # the other piecewise constant interpolation; a covariate that is not piecewise constant is refused (NA rows)
    .expectPairs(.run(.M, .p3, .ev, covsInterpolation = "nocb"))
    .expectPairs(.run(.M, .p3, .ev, covsInterpolation = "midpoint"))
    # an interpolated covariate (linear): the lag's second time derivative gains the right-hand side's time derivative
    .expectPairs(.run(.M, .p3, .ev, covsInterpolation = "linear"))
    # ... but not an amount that lands (f() reads it where the lag moves the landing): NA rows, not numbers
    .Mfl <- .mk(c(sprintf("alag(depot) = %s", .lag), "f(depot) = exp(0.5*eka - 0.3*ecl*ecl)*(1+0.05*WT)"))
    expect_true(all(is.na(suppressWarnings(.run(.Mfl, .p3, .ev, covsInterpolation = "linear")$pair[[1]]))))
  })
  test_that("a lag time with the right-hand side reading a covariate interpolated in time: rows against finite differences", {
    skip_on_cran()
    .lag <- "exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)"
    .fOld <- .f
    on.exit({
      .f <<- .fOld
      .ex <<- lapply(.f, function(.r) parse(text = .r)[[1]])
    })
    # clearance scaled by the covariate: the right-hand side depends on time at a fixed state
    .f[["central"]] <<- "exp(tka+eka)*depot - exp(tcl+ecl-tv)*(1+0.01*WT)*central*(1 + central/(50 + central))"
    .ex <<- lapply(.f, function(.r) parse(text = .r)[[1]])
    .ex1 <- sprintf("alag(depot) = %s*(1+0.05*WT)", .lag)
    .M <- .mk(.ex1)
    .fw1 <- rxode2(.base(.ex1), calcSens = .eta)
    .ev <- .ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "depot"))
    .ev$WT <- 60 + 3 * .ev$time
    .r <- .run(.M, .p3, .ev, covsInterpolation = "locf")
    .expectPairs(.r)
    # the forward model's third order refuses a linear covariate in the right-hand side: the reference is the second
    # derivative of the first-order forward model's x and tangents, by central differences in the directions
    .e <- as.data.frame(.ev)
    .nz <- length(.M$zn)
    .obi <- split(.e$evid == 0, .e$id)
    set.seed(7)
    .cv <- list(lapply(.obi, function(.o) {
      cbind(matrix(rnorm(sum(.o) * .nz), sum(.o), .nz), matrix(0, sum(.o), length(rxModelVars(.M$fw)$state) - .nz))
    }))
    .rl <- .rxAdjointSeeded(
      .M$fw,
      .p3,
      .ev,
      NULL,
      0L,
      method = "liblsodaadj",
      atol = 1e-11,
      rtol = 1e-11,
      atolSens = 1e-11,
      rtolSens = 1e-11,
      passes = list(.cv),
      jac = .M$jac,
      pairs = list(
        tan = .M$tan,
        par = seq_along(.eta) - 1L,
        all = TRUE,
        outSeed = list(list(lapply(.obi, function(.o) matrix(0, sum(.o), 1))))
      ),
      allBase = TRUE,
      covsInterpolation = "linear"
    )
    expect_true(all(is.finite(.rl$pairK[[1]][[1]])))
    .h <- 2e-3
    for (.i in 1:3) {
      .ei <- .e[.e$id == .i, ]
      .ot <- .ei$time[.ei$evid == 0]
      .z <- function(da, db) {
        .q <- .p3[.i, , drop = FALSE]
        .q$eka <- .q$eka + da
        .q$ecl <- .q$ecl + db
        .s <- as.data.frame(rxSolve(
          .fw1,
          .q,
          .ei,
          atol = 1e-13,
          rtol = 1e-13,
          atolSens = 1e-13,
          rtolSens = 1e-13,
          covsInterpolation = "linear"
        ))
        as.matrix(.s[match(.ot, .s$time), .M$zn])
      }
      .f0 <- .z(0, 0)
      .d2 <- list(
        (-.z(2 * .h, 0) + 16 * .z(.h, 0) - 30 * .f0 + 16 * .z(-.h, 0) - .z(-2 * .h, 0)) / (12 * .h^2),
        (.z(.h, .h) - .z(.h, -.h) - .z(-.h, .h) + .z(-.h, -.h)) / (4 * .h^2),
        (-.z(0, 2 * .h) + 16 * .z(0, .h) - 30 * .f0 + 16 * .z(0, -.h) - .z(0, -2 * .h)) / (12 * .h^2)
      )
      .cvi <- .cv[[1]][[.i]][, seq_len(.nz), drop = FALSE]
      .ref <- vapply(.d2, function(d) sum(.cvi * d), 0)
      expect_lt(max(abs(.rl$pairK[[1]][[1]][.i, ] - .ref)) / max(abs(.ref)), 1e-4)
    }
  })

  test_that("steady-state doses in classic EVID form, which land at their lagged time as a whole (#2220)", {
    .cl <- function(rows, obs = c(1, 4, 8, 12, 20)) {
      .d <- rbind(rows, data.frame(time = obs, amt = NA, ii = NA, evid = 0))
      .d[order(.d$time, .d$evid == 0), ]
    }
    .rec <- function(evid, amt, time = 0, ii = 12) data.frame(time = time, amt = amt, ii = ii, evid = evid)
    .d110 <- .cl(.rec(110, 100))
    .d120 <- .cl(rbind(.rec(101, 100, ii = 0), .rec(120, 50, time = 5)))
    .dInf <- .cl(rbind(.rec(10210, 30), .rec(10210, -30, time = 2, ii = 0)))
    .dInf2 <- .cl(rbind(.rec(101, 100, ii = 0), .rec(10220, 30, time = 5), .rec(10220, -30, time = 7, ii = 0)))
    for (.l in c("1.5", "exp(tka)")) {
      .M <- .mk(sprintf("alag(depot) = %s", .l))
      .expectPairs(.run(.M, .p3[1, ], .d110))
      .expectPairs(.run(.M, .p3[1, ], .d120))
      .Mc <- .mk(sprintf("alag(central) = %s", .l))
      .expectPairs(.run(.Mc, .p3[1, ], .dInf))
      .expectPairs(.run(.Mc, .p3[1, ], .dInf2))
    }
    # a lag time that reads a direction moves the record: no second-order moving-time term, NA rows
    .Md <- .mk("alag(depot) = exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)")
    expect_true(all(is.na(.run(.Md, .p3[1, ], .d110)$pair[[1]])))
    expect_true(all(is.na(.run(.Md, .p3[1, ], .d120)$pair[[1]])))
    # a layout with a parameter the lag reads: the record's lag term in the gradient, the pair rows against differences
    .ex <- "alag(depot) = exp(tka)"
    .x <- .rxAdjointExpand(.zText(.ex), "tka", slots = FALSE, hvp = .eta, outputs = c(o1 = "central"), hess = TRUE)
    .mx <- rxode2(.x$text)
    .jac <- c(list(model = .rxAdjointVjpModel(.mx, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
    .tan <- cbind(rbind(2:3, 4:5), matrix(-1L, 2, 4))
    .mz <- rxode2(.zText(.ex))
    for (.ev in list(.d110, .dInf)) {
      .nob <- sum(.ev$evid == 0)
      set.seed(3)
      .cv <- cbind(matrix(rnorm(.nob * 2), .nob, 2), matrix(0, .nob, 4))
      .r <- .rxAdjointSeeded(
        .mx,
        .p3[1, ],
        .ev,
        NULL,
        1L,
        method = "liblsodaadj",
        atol = 1e-11,
        rtol = 1e-11,
        ssAtol = 1e-11,
        ssRtol = 1e-11,
        maxSS = 100000L,
        passes = list(list(.cv)),
        jac = .jac,
        pairs = list(tan = .tan, par = 0:1, all = TRUE, outSeed = list(list(matrix(0, .nob, 1))))
      )
      expect_equal(as.integer(.r$ok), 1L)
      .g <- function(dka = 0, da = 0, db = 0) {
        .q <- .p3[1, ]
        .q$tka <- .q$tka + dka
        .q$eka <- .q$eka + da
        .q$ecl <- .q$ecl + db
        .s <- as.data.frame(rxSolve(
          .mz,
          .q,
          .ev,
          method = "dop853",
          atol = 1e-13,
          rtol = 1e-13,
          ssAtol = 1e-13,
          ssRtol = 1e-13,
          maxSS = 100000L
        ))
        sum(.cv[, 1:2] * as.matrix(.s[, .st]))
      }
      .d <- function(h) (.g(h) - .g(-h)) / (2 * h)
      expect_equal(as.vector(.r$grad[[1]][[1]]), (4 * .d(5e-4) - .d(1e-3)) / 3, tolerance = 1e-7)
      .h <- 1e-3
      .g0 <- .g()
      .ref <- c(
        (.g(da = .h) - 2 * .g0 + .g(da = -.h)) / .h^2,
        (.g(da = .h, db = .h) - .g(da = .h, db = -.h) - .g(da = -.h, db = .h) + .g(da = -.h, db = -.h)) / (4 * .h^2),
        (.g(db = .h) - 2 * .g0 + .g(db = -.h)) / .h^2
      )
      expect_equal(as.vector(.r$pairK[[1]][[1]]), .ref, tolerance = 1e-5)
    }
  })
})
