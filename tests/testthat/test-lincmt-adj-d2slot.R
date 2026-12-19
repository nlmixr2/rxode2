rxTest({
  testthat::skip_if_not(
    exists(".lcAdjEig", envir = asNamespace("rxode2lincmt"), inherits = FALSE),
    "rxode2lincmt without the costate-sweep entries"
  )
  # the driver reports what its request struct serves, so nlmixr2est can decline an older driver visibly
  .Call(
    "_rxTestLinCmtAdjArm",
    list(th = 1, wPred = 0, wLane = 0, lane = integer(0), geo = c(1, 0, 1, 1, 0, 2, 0)),
    PACKAGE = "rxode2"
  )
  testthat::expect_true(all(c("nSet", "d2slot") %in% .Call("_rxTestLinCmtAdjResult", PACKAGE = "rxode2")$caps))
  # Second-order slot terms of the linCmt costate driver.  A seed on a'_l = dA_c/deta_l rides as lane weights
  # aSeed * dslot_e/deta_l; the driver adds sum_o,l aSeed[o,l] sum_s g[o,s] d2slot[s,l,m] for the derivative of those
  # weights.  Check: the driver gradient of F(cs) = sum_o,l aSeed[o,l] a'_ol(cs) against Richardson differences of F, where
  # a'_ol = sum_s g[o,s](cs) D[s,l](cs) comes from the forward slot lanes (linCmtB -2 reads) and the slot map is
  # slot_s(cs, eta_l) = cs_s * (1 + eta_l * (c[s,l] + d[s,l] * cs_next(s))).
  .mod <- function(ncmt, oral, dirs = integer(0)) {
    args <- sprintf("rx__PTR__, t, %d, %d, %d, %%d, %%d, 1, cl, v, q, vp, q2, vp2, ka", ncmt + oral, ncmt, oral)
    lines <- c(
      if (oral) c("alag(depot) <- lagd", "f(depot) <- fd"),
      sprintf("cp=linCmtB(%s)", sprintf(args, -1L, -1L)),
      vapply(dirs, function(k) sprintf("d%d=linCmtB(%s)", k, sprintf(args, -2L, k)), "")
    )
    suppressWarnings(rxode2(paste(lines, collapse = "\n")))
  }
  .recs <- function(ev) {
    .off <- ev[ev$rate > 0, , drop = FALSE]
    if (nrow(.off) > 0) {
      .off$time <- .off$time + .off$amt / .off$rate
      .off$evid <- 99L
      ev <- rbind(ev, .off)
    }
    ev[order(ev$time, ev$evid == 0), , drop = FALSE]
  }
  .evOral <- data.frame(
    id = 1L,
    time = c(0, 1.7, 3.1, 6, 7.2, 9.3, 11.9, 14.1, 30, 31.3, 36.2),
    evid = c(1L, 0L, 0L, 1L, 0L, 0L, 0L, 0L, 1L, 0L, 0L),
    cmt = c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 2L, 1L, 1L),
    amt = c(100, 0, 0, 50, 0, 0, 0, 0, 70, 0, 0),
    rate = c(0, 0, 0, 20, 0, 0, 0, 0, 0, 0, 0)
  )
  .evIv <- .evOral
  .evIv$cmt <- 1L
  .slotNames <- function(ncmt, oral) {
    c("cl", "v", if (ncmt >= 2) c("q", "vp"), if (ncmt >= 3) c("q2", "vp2"), if (oral) "ka")
  }
  .base <- c(cl = 2.1, v = 21, q = 3.3, vp = 43, q2 = 0.9, vp2 = 61, ka = 1.3, fd = 0.8, lagd = 0.45)
  .full <- function(p) {
    f <- c(cl = 2.1, v = 21, q = 0, vp = 1, q2 = 0, vp2 = 1, ka = 1.3, fd = 1, lagd = 0)
    f[names(p)] <- p
    f
  }
  for (oral in c(1L, 0L)) {
    for (ncmt in 1:3) {
      test_that(paste0("linCmt adjoint driver d2slot term, ", ncmt, " cmt, ", if (oral) "oral" else "iv"), {
        sl <- .slotNames(ncmt, oral)
        p <- .base[c(sl, if (oral) c("fd", "lagd"))]
        nSlot <- length(sl)
        ncs <- length(p)
        ev <- if (oral) .evOral else .evIv
        rec <- .recs(ev)
        dose <- rec[rec$evid == 1L, ]
        nd <- nrow(dose)
        nObs <- sum(ev$evid == 0L)
        nEta <- 2L
        cc <- outer(seq_len(nSlot), seq_len(nEta), function(s, l) 0.3 + 0.1 * s - 0.15 * l)
        dd <- outer(seq_len(nSlot), seq_len(nEta), function(s, l) 0.02 * (s - 2) + 0.01 * l)
        nxt <- c(seq_len(nSlot)[-1], 1L)
        Dm <- function(cs) {
          # D[s, l] = d slot_s / d eta_l at eta = 0
          D <- matrix(0, nSlot, nEta)
          for (s in seq_len(nSlot)) {
            D[s, ] <- cs[s] * (cc[s, ] + dd[s, ] * cs[nxt[s]])
          }
          D
        }
        d2 <- array(0, c(nSlot, nEta, ncs)) # d D[s, l] / d cs_m
        csv <- unname(p[seq_len(nSlot)])
        for (s in seq_len(nSlot)) {
          d2[s, , s] <- d2[s, , s] + cc[s, ] + dd[s, ] * csv[nxt[s]]
          d2[s, , nxt[s]] <- d2[s, , nxt[s]] + csv[s] * dd[s, ]
        }
        aS <- outer(seq_len(nObs), seq_len(nEta), function(o, l) sin(0.8 * o + 1.1 * l))
        mF <- .mod(ncmt, oral, seq_len(nSlot) - 1L)
        tol <- list(atol = 1e-14, rtol = 1e-13)
        gOf <- function(pp) {
          o <- do.call(rxSolve, c(list(mF, .full(pp), ev, cores = 1L, returnType = "data.frame"), tol))
          o <- o[o$time %in% ev$time[ev$evid == 0], ]
          # A-level lanes dA_c/dslot (the driver's lanes): A = C v1, so dA/dv1 = v1 dC/dv1 + C
          v1 <- pp[["v"]]
          do.call(cbind, lapply(seq_len(nSlot) - 1L, function(k) v1 * o[[paste0("d", k)]] + (k == 1L) * o$cp))
        }
        Fof <- function(pp) {
          g <- gOf(pp)
          D <- Dm(unname(pp[seq_len(nSlot)]))
          sum(aS * (g %*% D))
        }
        g0 <- gOf(p)
        D0 <- Dm(csv)
        wLane <- aS %*% t(D0) # [obs][lane = slot]
        spec <- list(
          th = unname(p[seq_len(nSlot)]),
          geo = c(ncmt, oral, 1, ncs, 0),
          wPred = numeric(nObs),
          dslot = as.vector(t(cbind(diag(nSlot), matrix(0, nSlot, ncs - nSlot)))),
          lane = seq_len(nSlot) - 1L,
          wLane = as.vector(t(wLane))
        )
        if (oral) {
          dep <- dose$cmt == 1L
          dA <- dL <- dD <- matrix(0, nd, ncs)
          dL[, ncs] <- as.numeric(dep)
          dA[, nSlot + 1L] <- ifelse(dose$rate > 0 | !dep, 0, dose$amt)
          dD[, nSlot + 1L] <- ifelse(dose$rate > 0 & dep, dose$amt / dose$rate, 0)
          spec$dA <- as.vector(t(dA))
          spec$dLag <- as.vector(t(dL))
          spec$dDur <- as.vector(t(dD))
        }
        r0 <- .rxLinCmtAdjGrad(.mod(ncmt, oral), .full(p), ev, spec)
        expect_identical(r0$why, 0L)
        spec2 <- spec
        spec2$geo <- c(spec$geo, 1, nEta)
        spec2$g <- as.vector(t(g0))
        spec2$d2slot <- as.vector(aperm(d2, c(3, 2, 1))) # [slot][eta][cs]
        spec2$aSeed <- as.vector(t(aS))
        r1 <- .rxLinCmtAdjGrad(.mod(ncmt, oral), .full(p), ev, spec2)
        expect_identical(r1$why, 0L)
        # the added term is exactly the contraction
        ref <- vapply(
          seq_len(ncs),
          function(m) sum(vapply(seq_len(nEta), function(l) sum(aS[, l] * as.vector(g0 %*% d2[, l, m])), 0)),
          0
        )
        expect_equal(r1$grad - r0$grad, ref, tolerance = 1e-12)
        # all of it against Richardson differences of F(cs)
        fd <- vapply(
          seq_along(p),
          function(i) {
            h <- 1e-3 * max(abs(p[i]), 0.1)
            d <- function(h) {
              up <- dn <- p
              up[i] <- up[i] + h
              dn[i] <- dn[i] - h
              (Fof(up) - Fof(dn)) / (2 * h)
            }
            (4 * d(h / 2) - d(h)) / 3
          },
          0
        )
        expect_equal(unname(r1$grad), unname(fd), tolerance = 1e-6)
        # without the d2slot term the frozen-weight gradient misses the fd
        expect_gt(max(abs(r0$grad - fd)), 1e-4 * max(abs(fd)))
        # an all-zero aSeed adds nothing: identical to the request without the new fields
        spec3 <- spec2
        spec3$aSeed <- numeric(nObs * nEta)
        r3 <- .rxLinCmtAdjGrad(.mod(ncmt, oral), .full(p), ev, spec3)
        expect_identical(r3$why, 0L)
        expect_identical(r3$grad, r0$grad)
      })
    }
  }
  test_that("linCmt adjoint driver: an aSeed without g and d2slot is refused", {
    ncmt <- 1L
    p <- .base[c("cl", "v", "ka")]
    ev <- .evOral
    nObs <- sum(ev$evid == 0L)
    spec <- list(
      th = unname(p),
      geo = c(ncmt, 1, 1, 3, 0, 1, 1),
      wPred = rep(1, nObs),
      dslot = as.vector(diag(3)),
      lane = integer(0),
      wLane = numeric(0),
      aSeed = rep(1, nObs)
    )
    r <- .rxLinCmtAdjGrad(.mod(ncmt, 1L), .full(p), ev, spec)
    expect_identical(r$why, 2L)
    expect_match(r$msg, "g and d2slot")
  })
})
