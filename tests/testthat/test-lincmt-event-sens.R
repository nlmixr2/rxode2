# linCmt() sensitivities across records that change the amounts outright: reset,
# replace, multiply and switch-off, from the data, pushed and at steady state.
rxTest({
  skip_on_cran()

  # reset, replace and multiply records change the amounts outright, and with
  # them the sensitivities the solve carries (first and second order)
  .eventEv <- function(evid, amt, cmt) {
    ev <- as.data.frame(rbind(
      data.frame(time = 0, evid = 1, amt = 100, cmt = 1),
      data.frame(time = c(1, 2, 4), evid = 0, amt = 0, cmt = 2),
      data.frame(time = 6, evid = evid, amt = amt, cmt = cmt),
      data.frame(time = c(6, 9, 12), evid = 0, amt = 0, cmt = 2),
      data.frame(time = 12, evid = 1, amt = 60, cmt = 1),
      data.frame(time = c(18, 24), evid = 0, amt = 0, cmt = 2)
    ))
    ev
  }

  # the second-order part needs an rxode2lincmt whose Hessians follow the event
  # records (NA or inherited from before them otherwise)
  .lcEventHess <- function() {
    txt <- .hessModel(
      c("cl <- exp(tcl + eta.cl)", "v <- exp(tv)"),
      "cp <- linCmt(cl, v)",
      "eta.cl"
    )
    ev <- data.frame(time = c(0, 1, 2, 3), evid = c(1, 0, 3, 0), amt = c(100, 0, 0, 0))
    r <- as.data.frame(rxSolve(rxode2(txt), c(tcl = 0, tv = 3, eta.cl = 0), ev, addDosing = FALSE))
    isTRUE(r$h11[2] == 0)
  }

  .eventCheck <- function(ncmt, oral, lagF = FALSE) {
    etas <- c("eta.cl", "eta.v", if (oral) "eta.ka")
    pk <- c("cl <- exp(tcl + eta.cl)", "v <- exp(tv + eta.v)")
    args <- c("cl", "v")
    if (ncmt >= 2) {
      pk <- c(pk, "q <- exp(tq)", "v2 <- exp(tv2)")
      args <- c(args, "q", "v2")
    }
    if (ncmt >= 3) {
      pk <- c(pk, "q2 <- exp(tq2)", "v3 <- exp(tv3)")
      args <- c(args, "q2", "v3")
    }
    if (oral) {
      pk <- c(pk, "ka <- exp(tka + eta.ka)")
      args <- c(args, "ka")
    }
    lin <- paste0("cp <- linCmt(", paste(args, collapse = ", "), ")")
    if (lagF) {
      lin <- c(lin, "alag(central) <- exp(tlag)", "f(central) <- exp(tf)")
    }
    txt <- .hessModel(pk, lin, etas)
    theta <- c(
      tcl = log(2),
      tv = log(20),
      tq = log(4),
      tv2 = log(40),
      tq2 = log(1),
      tv3 = log(25),
      tka = log(0.8),
      tlag = log(0.5),
      tf = log(0.7)
    )
    m <- rxode2(txt)
    hess <- .lcEventHess()
    theta <- theta[intersect(names(theta), m$params)]
    cen <- 1 + oral
    events <- list(
      reset = c(3, 0, cen),
      replace = c(5, 30, cen),
      multiply = c(6, 0.4, cen),
      replaceFirst = c(5, 30, 1),
      multiplyFirst = c(6, 0.3, 1)
    )
    for (n in names(events)) {
      e <- events[[n]]
      ev <- .eventEv(e[1], e[2], e[3])
      ev$cmt[ev$cmt == 2 & ev$evid == 0] <- cen
      ev$cmt[ev$evid == 1] <- if (lagF) cen else 1
      eta0 <- setNames(c(0.1, -0.2, 0.15)[seq_along(etas)], etas)
      .solve <- function(eta, cores = 1L) {
        as.data.frame(rxSolve(m, c(theta, eta), ev, returnType = "data.frame", cores = cores, addDosing = FALSE))
      }
      r0 <- .solve(eta0)
      expect_equal(.solve(eta0, 2L), r0, info = n)
      for (a in seq_along(etas)) {
        d <- 1e-5
        ep <- em <- eta0
        ep[a] <- ep[a] + d
        em[a] <- em[a] - d
        up <- .solve(ep)
        dn <- .solve(em)
        g <- sprintf("g%d", a)
        fd <- (up$cp - dn$cp) / (2 * d)
        expect_lt(max(abs(r0[[g]] - fd)) / (max(abs(fd)) + 1), 1e-6, label = paste(n, g))
      }
      if (!hess) {
        next
      }
      for (a in seq_along(etas)) {
        for (b in a:length(etas)) {
          d <- 1e-5
          ep <- em <- eta0
          ep[b] <- ep[b] + d
          em[b] <- em[b] - d
          g <- sprintf("g%d", a)
          fd <- (.solve(ep)[[g]] - .solve(em)[[g]]) / (2 * d)
          an <- r0[[sprintf("h%d%d", a, b)]]
          expect_false(anyNA(an), info = n)
          expect_lt(max(abs(an - fd)) / (max(abs(fd)) + 1), 1e-6, label = paste(n, g, b))
        }
      }
    }
  }

  for (ncmt in 1:3) {
    for (oral in 0:1) {
      test_that(sprintf("sensitivities across reset/replace/multiply records: %d-cmt, oral=%d", ncmt, oral), {
        .eventCheck(ncmt, oral)
      })
    }
  }

  test_that("sensitivities across reset/replace/multiply records with alag() and f()", {
    .eventCheck(1, 1, lagF = TRUE)
  })

  # d(cp)/d(parameter) of a 2-compartment oral model against central differences;
  # extra is appended to the model
  .paramCheck <- function(ev, label, extra = "") {
    m <- rxode2(paste0(rxNorm(.linCmtTestModel(2, 1, 0:4)), "\n", extra))
    p0 <- .linCmtTestPars(2, 1)
    # tight steady state: the differenced solves may stop at different doses
    .solve <- function(p) {
      as.data.frame(rxSolve(m, p, ev, addDosing = FALSE, ssAtol = 1e-14, ssRtol = 1e-12))
    }
    r0 <- .solve(p0)
    pars <- c("cl", "v", "q", "vp", "ka")
    for (k in seq_along(pars)) {
      up <- dn <- p0
      up[pars[k]] <- up[pars[k]] + 1e-5
      dn[pars[k]] <- dn[pars[k]] - 1e-5
      fd <- (.solve(up)$cp - .solve(dn)$cp) / 2e-5
      expect_lt(max(abs(r0[[paste0("d", k - 1)]] - fd)), 1e-6, label = paste(label, pars[k]))
    }
  }

  test_that("sensitivities follow pushed replace, multiply and switch-off records", {
    ev <- et(et(amt = 100, cmt = "depot"), c(1, 2, 4, 6, 7, 9, 12))
    for (cmt in 1:3) {
      for (rec in c("5, 30, %d", "6, 0.4, %d", if (cmt < 3) "2, 0, -%d")) {
        push <- sprintf(paste0("evid_(t, ", rec, ", 0, 0, 0, 0)"), cmt)
        .paramCheck(ev, push, paste("if (t == 6)", push))
      }
    }
  })

  test_that("steady-state replace and multiply records: sensitivities, and amounts as in the ODEs", {
    lin <- rxode2("cp <- linCmt(cl, v, q, vp, ka)")
    ode <- rxode2(
      "d/dt(depot) <- -ka * depot
       d/dt(central) <- ka * depot - (cl + q) / v * central + q / vp * periph
       d/dt(periph) <- q / v * central - q / vp * periph
       cp <- central / v"
    )
    p <- .linCmtTestPars(2, 1)
    for (e in list(c(5, 30), c(6, 0.4))) {
      for (cmt in c("depot", "central")) {
        ev <- data.frame(
          time = c(0, 2, 6, 6, 9, 12),
          evid = c(1, 0, e[1], 0, 0, 0),
          amt = c(100, 0, e[2], 0, 0, 0),
          ii = c(0, 0, 12, 0, 0, 0),
          ss = c(0, 0, 1, 0, 0, 0),
          cmt = c("depot", "central", cmt, rep("central", 3))
        )
        label <- paste("ss evid", e[1], cmt)
        .paramCheck(ev, label)
        expect_equal(
          rxSolve(lin, p, ev)$cp,
          rxSolve(ode, p, ev, atol = 1e-12, rtol = 1e-12)$cp,
          tolerance = 1e-5,
          info = label
        )
      }
    }
  })
})
