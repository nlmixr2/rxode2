# The harness of the liblsodaadj pair-row tests (test-adjoint-pairs-events.R, -dosing.R, -lag.R, -lag-cov.R,
# -ss.R, -ss-layout.R), as an environment each file imports.
# Pair rows of the liblsodaadj reversal across event records, against the forward sensitivities of the same
# model and data.  The solve is the plain second-order sensitivity model (every state a recorded base state,
# `allBase`); the seeds sit on z = (x, dx/deta); the tangents of z are the solve's own first- and second-order
# sensitivity states, which the forward's event sensitivities carry across every record.  The reference is
# sum_o cover_o . d2 z(t_o) / da db from the third-order forward model.
# f: the equations; ini: the initial values that are not zero (expressions named by their states); theta: parameters
# that are directions of the pairs but have no tangents in z, as nlmixr2est's thetas; calls: names in f that stand for
# calls that D() does not know
.adjPairsHarness <- function(
  f = c(
    depot = "-exp(tka+eka)*depot",
    central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))"
  ),
  ini = character(0),
  theta = character(0),
  calls = character(0)
) {
  .full <- function(text) {
    for (.n in names(calls)) {
      text <- gsub(paste0("\\b", .n, "\\b"), calls[[.n]], text)
    }
    text
  }
  .f <- f
  .st <- names(.f)
  .eta <- c("eka", "ecl")
  .dir <- c(.eta, theta)
  .dp <- function(.e) paste(deparse(.e, width.cutoff = 500L), collapse = "")
  .ex <- lapply(.f, function(.r) parse(text = .r)[[1]])
  .sn <- function(.x, ...) paste0("rx__sens_", .x, "_BY_", paste(c(...), collapse = "_BY_"), "__")
  .iniEx <- lapply(ini, function(.r) parse(text = .r)[[1]])
  # extra: lines of the base model after its equations (dosing modifiers)
  .base <- function(extra = character(0)) {
    paste(
      c(
        sprintf("param(%s)", paste(c("tka", "tcl", "tv", .eta), collapse = ", ")),
        .full(sprintf("d/dt(%s) = %s", .st, .f)),
        sprintf("%s(0) = %s", names(ini), ini),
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
    .l <- c(.l, sprintf("%s(0) = %s", names(ini), ini))
    for (.e in .eta) {
      for (.c in names(ini)) {
        .l <- c(.l, sprintf("rx_as_%s_%s(0) = %s", .c, .e, .dp(D(.iniEx[[.c]], .e))))
      }
    }
    paste(c(.full(.l), extra), collapse = "\n")
  }
  # zIni: the initial values of the tangents of x (the solve's own come from `extra`); third: with the third-order
  # model of the reference (else `.run(fd = TRUE)`); sym: the tangents of S_l along k and of S_k along l are one state
  .mk <- function(extra = character(0), cs = character(0), zIni = character(0), third = TRUE, sym = FALSE) {
    .fw <- rxode2(.base(extra), calcSens = .dir, calcSens2 = .dir)
    .fw3 <- if (third) rxode2(.base(extra), calcSens = .dir, calcSens2 = .dir, calcSens3 = .dir)
    .x <- .rxAdjointExpand(
      rxModelVars(.zText(c(extra, zIni))),
      cs,
      slots = FALSE,
      jac = FALSE,
      hvp = .dir,
      outputs = c(o1 = "central"),
      hess = TRUE
    )
    .fs <- rxModelVars(.fw)$state
    .zn <- c(.st, unlist(lapply(.eta, function(.e) .sn(.st, .e))))
    stopifnot(identical(.fs[seq_along(.zn)], .zn))
    # tan[d, c]: the solve's state holding the tangent of z state c along eta d
    .tan <- matrix(-1L, length(.dir), length(.zn))
    for (.d in seq_along(.dir)) {
      .tan[.d, seq_along(.st)] <- match(.sn(.st, .dir[.d]), .fs) - 1L
      for (.l in seq_along(.eta)) {
        .o <- if (sym && .d < .l) c(.d, .l) else c(.l, .d)
        .tan[.d, length(.st) * .l + seq_along(.st)] <- match(.sn(.st, .dir[.o[1]], .dir[.o[2]]), .fs) - 1L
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
  # pair rows of every subject for K random cover sets; `ref`: the same contraction of the third-order forward solve
  .run <- function(
    M,
    p,
    ev,
    tol = 1e-11,
    cores = 1L,
    K = 2L,
    seed = 7L,
    np = 0L,
    maxSS = 100000L,
    method = "liblsodaadj",
    fd = FALSE,
    ...
  ) {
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
      method = method,
      atol = tol,
      rtol = tol,
      atolSens = tol,
      rtolSens = tol,
      ssAtol = tol,
      ssRtol = tol,
      ssAtolSens = tol,
      ssRtolSens = tol,
      maxSS = maxSS,
      cores = cores,
      passes = list(.cv),
      jac = M$jac,
      pairs = list(tan = M$tan, par = seq_along(.dir) - 1L, all = TRUE, outSeed = list(.sd)),
      allBase = TRUE,
      ...
    )
    .solve <- function(model, p) {
      as.data.frame(rxSolve(
        model,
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
        maxSS = maxSS,
        ...
      ))
    }
    .s <- .solve(if (fd) M$fw else M$fw3, p)
    if (fd) {
      # the third order as central differences (two steps) of the second
      for (.b in .dir) {
        .at <- lapply(c(1, -1, 2, -2) * 2e-3, function(.h) {
          .q <- p
          .q[[.b]] <- .q[[.b]] + .h
          .solve(M$fw, .q)
        })
        for (.n in unlist(lapply(.eta, function(.l) .sn(.st, .l, .b)))) {
          for (.a in .dir) {
            .k <- sub("__$", paste0("_BY_", .a, "__"), .n)
            .m <- sub(paste0("_BY_", .b, "__$"), paste0("_BY_", .a, "__"), .n)
            .g <- lapply(.at, `[[`, .m)
            .s[[sub(paste0("_BY_", .b, "_BY_", .a, "__$"), paste0("_BY_", .a, "_BY_", .b, "__"), .k)]] <-
              (8 * (.g[[1]] - .g[[2]]) - (.g[[3]] - .g[[4]])) / (12 * 2e-3)
          }
        }
      }
    }
    .sid <- if ("id" %in% names(.s)) .s$id else rep(1L, nrow(.s))
    .pr <- do.call(c, lapply(seq_along(.dir), function(.a) lapply(.a:length(.dir), function(.b) c(.a, .b))))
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
                function(.c) sum(.cv[[k]][[.i]][, .c] * .si[[.d2(.c, .dir[.ab[1]], .dir[.ab[2]])]]),
                0
              ))
            },
            0
          )
        },
        numeric(length(.pr))
      ))
    })
    list(pair = lapply(seq_len(K), function(k) .r$pairK[[1]][[k]]), ref = .ref, ok = .r$ok)
  }
  # the pair rows of subject 1's covers on x alone (nObs x 2), from the second-order forward solve
  .xPairs <- function(cover, ev, extra = character(0)) {
    .s <- as.data.frame(rxSolve(
      rxode2(.base(extra), calcSens = .eta, calcSens2 = .eta),
      .p3[1, ],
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
      maxSS = 100000L
    ))
    vapply(
      list(c(1, 1), c(1, 2), c(2, 2)),
      function(.ab) {
        sum(cover * as.matrix(.s[, .sn(.st, .eta[.ab[1]], .eta[.ab[2]])]))
      },
      0
    )
  }
  # the dose rows d with observations of central between them
  .doseObs <- function(d, obs = c(1, 2.7, 4, 6.3, 7.7)) {
    .o <- d[rep(1L, length(obs)), ]
    .o$time <- obs
    .o[setdiff(names(d), c("time", "cmt"))] <- 0
    .o$cmt <- "central"
    .r <- rbind(d, .o)
    .r[order(.r$time), ]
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
  # steady-state data of three subjects: the dose records `dose(i)` and the observation times `obs[[i]]` (central)
  .mkEv <- function(
    dose,
    obs = list(c(0.5, 1, 2, 4, 6, 8, 12, 16), c(0.25, 2, 4, 5, 9, 12, 14), c(1, 3, 4, 7, 10, 13, 20))
  ) {
    do.call(
      rbind,
      lapply(1:3, function(.i) {
        .d <- as.data.frame(dose(.i) |> et(obs[[.i]]))
        .d$cmt <- ifelse(.d$evid == 0, "central", as.character(.d$cmt))
        for (.n in setdiff(c("ii", "addl", "ss", "rate"), names(.d))) {
          .d[[.n]] <- 0
        }
        .d[is.na(.d)] <- 0
        cbind(id = .i, .d[order(.d$time, -.d$evid), c("time", "evid", "amt", "cmt", "ii", "addl", "ss", "rate")])
      })
    )
  }
  environment()
}
