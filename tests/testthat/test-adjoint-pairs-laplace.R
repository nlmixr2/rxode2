rxTest({
  # Pair rows of several seed sets in ONE liblsodaadj sweep over the contracted second-order (Laplace) system
  # E = (x, S = dx/deta, sigma = sum_kl W_kl d2x/deta_k deta_l), W held as parameters, with the tangents of E
  # along every eta as further states (nlmixr2est's exact Laplace outer Hessian solves this system).  Each set's
  # pair row is d2/deta_a deta_b of sum_o cover_o . E(t_o) + seed_o G(E(t_o), eta); the reference is the
  # same contraction of the second-order forward sensitivities of E.
  .f <- c(
    depot = "-exp(tka+eka)*depot",
    central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))"
  )
  .st <- names(.f)
  .eta <- c("eka", "ecl")
  .w <- matrix(c("w11", "w12", "w12", "w22"), 2L)
  .out <- c(o1 = "log(1 + central^2)*exp(ecl)")
  .ex <- lapply(.f, str2lang)
  .dp <- function(.e) paste(deparse(.e, width.cutoff = 500L), collapse = "")
  .sS <- function(.c, .e) sprintf("s_%s_%s", .c, .e)
  # the tangent of state or eta v along eta e
  .tx <- function(.v, .e) {
    if (.v %in% .st) {
      .sS(.v, .e)
    } else if (.v == .e) {
      "1"
    } else {
      "0"
    }
  }
  # E: names and right-hand sides
  .en <- c(.st, vapply(.eta, function(.e) .sS(.st, .e), character(2)), sprintf("g_%s", .st))
  .rhs <- c(
    .f,
    unlist(lapply(.eta, function(.e) {
      vapply(
        .st,
        function(.c) {
          .t <- .dp(D(.ex[[.c]], .e))
          for (.j in .st) {
            .t <- sprintf("%s + (%s)*%s", .t, .dp(D(.ex[[.c]], .j)), .sS(.j, .e))
          }
          .t
        },
        ""
      )
    })),
    vapply(
      .st,
      function(.c) {
        .t <- "0"
        for (.k in seq_along(.eta)) {
          for (.l in seq_along(.eta)) {
            for (.u in c(.st, .eta)) {
              for (.r in c(.st, .eta)) {
                .d2 <- D(D(.ex[[.c]], .u), .r)
                .wa <- .tx(.u, .eta[.k])
                .wb <- .tx(.r, .eta[.l])
                if (!identical(.d2, 0) && .wa != "0" && .wb != "0") {
                  .t <- sprintf("%s + %s*(%s)*(%s)*(%s)", .t, .w[.k, .l], .dp(.d2), .wa, .wb)
                }
              }
            }
          }
        }
        for (.j in .st) {
          .t <- sprintf("%s + (%s)*g_%s", .t, .dp(D(.ex[[.c]], .j)), .j)
        }
        .t
      },
      ""
    )
  )
  names(.rhs) <- .en
  .prm <- sprintf("param(%s)", paste(c("tka", "tcl", "tv", .eta, "w11", "w12", "w22"), collapse = ", "))
  .eText <- paste(c(.prm, sprintf("d/dt(%s) = %s", .en, .rhs)), collapse = "\n")
  # the tangents of E along each eta, as states of the swept model
  .tn <- function(.v, .e) sprintf("t_%s_%s", .v, .e)
  .tText <- unlist(lapply(.eta, function(.e) {
    vapply(
      .en,
      function(.v) {
        .r <- str2lang(.rhs[[.v]])
        .t <- .dp(D(.r, .e))
        for (.j in .en) {
          .dj <- D(.r, .j)
          if (!identical(.dj, 0)) .t <- sprintf("%s + (%s)*%s", .t, .dp(.dj), .tn(.j, .e))
        }
        sprintf("d/dt(%s) = %s", .tn(.v, .e), .t)
      },
      ""
    )
  }))
  .x <- .rxAdjointExpand(
    paste(c(.eText, .tText), collapse = "\n"),
    .eta,
    slots = FALSE,
    jac = FALSE,
    hvp = .eta,
    hess = length(.en),
    outputs = .out
  )
  .m <- rxode2(.x$text)
  .jac <- c(list(model = .rxAdjointVjpModel(.m, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
  .ns <- length(.x$st)
  .tan <- t(vapply(.eta, function(.e) c(match(.tn(.en, .e), .x$st) - 1L, rep(-1L, .ns - length(.en))), integer(.ns)))
  # reference: the second-order forward sensitivities of E
  .fw <- rxode2(.eText, calcSens = .eta, calcSens2 = .eta)
  .p <- data.frame(
    tka = c(0.3, 0.1, 0.5),
    tcl = c(1, 1.2, 0.8),
    tv = 3,
    eka = c(0.1, -0.2, 0.05),
    ecl = c(-0.05, 0.15, 0.1),
    w11 = c(0.4, 0.3, 0.5),
    w12 = c(0.1, -0.05, 0.2),
    w22 = c(0.3, 0.6, 0.25)
  )
  .tObs <- list(c(0.5, 1, 2, 4, 6, 8, 12, 16), c(0.25, 2, 4, 5, 9, 12, 14), c(1, 3, 4, 7, 10, 13, 20))
  # bolus and infusion doses into both compartments, at, between and before observations
  .ev <- do.call(
    rbind,
    lapply(1:3, function(.i) {
      .d <- list(
        data.frame(time = c(0, 4), amt = c(100, 60), rate = c(0, 30), cmt = c("depot", "central")),
        data.frame(time = c(0, 6), amt = c(100, 40), rate = c(50, 0), cmt = c("depot", "depot")),
        data.frame(time = c(0, 3, 12), amt = c(100, 40, 80), rate = c(0, 20, 0), cmt = c("depot", "central", "depot"))
      )[[.i]]
      .d$evid <- 1
      .o <- data.frame(time = .tObs[[.i]], amt = 0, rate = 0, cmt = "central", evid = 0)
      .d <- rbind(.o, .d)
      cbind(id = .i, .d[order(.d$time, -.d$evid), ])
    })
  )
  .nE <- length(.en)
  .nO <- lengths(.tObs)
  .col <- function(.v) match(.v, .en)
  # q + 2 seed sets like the Laplace Hessian's: one per a_l (x and S along eta l), one on L (x), one on kappa (all
  # of E); the first three also carry an output seed
  .sets <- list(
    c(.col(.st), .col(.sS(.st, "eka"))),
    c(.col(.st), .col(.sS(.st, "ecl"))),
    .col(.st),
    seq_len(.nE)
  )
  .cv <- withr::with_seed(
    42,
    lapply(.sets, function(.j) {
      lapply(.nO, function(.n) {
        .c <- matrix(0, .n, .ns)
        .c[, .j] <- rnorm(.n * length(.j))
        .c
      })
    })
  )
  .sd <- withr::with_seed(
    43,
    lapply(seq_along(.sets), function(.k) {
      lapply(.nO, function(.n) matrix(if (.k == 4L) 0 else rnorm(.n), .n, 1L))
    })
  )
  .sweep <- function(.k, cores = 1L) {
    .rxAdjointSeeded(
      .m,
      .p,
      .ev,
      NULL,
      .x$np,
      method = "liblsodaadj",
      atol = 1e-11,
      rtol = 1e-11,
      cores = cores,
      passes = list(.cv[.k]),
      jac = .jac,
      pairs = list(tan = .tan, par = seq_along(.eta) - 1L, all = TRUE, outSeed = list(.sd[.k]), seedCover = TRUE)
    )
  }
  .s <- as.data.frame(rxSolve(
    .fw,
    .p,
    .ev,
    method = "liblsoda",
    atol = 1e-13,
    rtol = 1e-13,
    atolSens = 1e-13,
    rtolSens = 1e-13
  ))
  .sn <- function(.v, ...) paste0("rx__sens_", .v, "_BY_", paste(c(...), collapse = "_BY_"), "__")
  .pr <- list(c(1L, 1L), c(1L, 2L), c(2L, 2L))
  # sum_o cover_o . d2E/da db + seed_o d2G/da db, G = log(1 + central^2) exp(ecl)
  .ref <- function(.k) {
    t(vapply(
      1:3,
      function(.i) {
        .si <- .s[.s$id == .i, , drop = FALSE]
        .si <- .si[match(.tObs[[.i]], .si$time), , drop = FALSE]
        .c <- .si$central
        .e <- exp(.p$ecl[.i])
        .gc <- 2 * .c / (1 + .c^2) * .e
        .gcc <- (2 - 2 * .c^2) / (1 + .c^2)^2 * .e
        .g <- log(1 + .c^2) * .e
        .sc <- list(eka = .si[[.sn("central", "eka")]], ecl = .si[[.sn("central", "ecl")]])
        .sd1 <- .sd[[.k]][[.i]][, 1]
        vapply(
          .pr,
          function(.ab) {
            .a <- .eta[.ab[1]]
            .b <- .eta[.ab[2]]
            .h <- sum(vapply(.en, function(.v) sum(.cv[[.k]][[.i]][, .col(.v)] * .si[[.sn(.v, .a, .b)]]), 0))
            .d2c <- .si[[.sn("central", .a, .b)]]
            .gg <- .gcc *
              .sc[[.a]] *
              .sc[[.b]] +
              .gc * .d2c +
              (.a == "ecl") * .gc * .sc[[.b]] +
              (.b == "ecl") * .gc * .sc[[.a]] +
              (.a == "ecl" && .b == "ecl") * .g
            .h + sum(.sd1 * .gg)
          },
          0
        )
      },
      numeric(3)
    ))
  }

  # the same objective's gradient: sum_o cover_o . dE/deta + seed_o dG/deta
  .refGrad <- function(.k) {
    t(vapply(
      1:3,
      function(.i) {
        .si <- .s[.s$id == .i, , drop = FALSE]
        .si <- .si[match(.tObs[[.i]], .si$time), , drop = FALSE]
        .c <- .si$central
        .e <- exp(.p$ecl[.i])
        .gc <- 2 * .c / (1 + .c^2) * .e
        .sd1 <- .sd[[.k]][[.i]][, 1]
        vapply(
          .eta,
          function(.a) {
            sum(vapply(.en, function(.v) sum(.cv[[.k]][[.i]][, .col(.v)] * .si[[.sn(.v, .a)]]), 0)) +
              sum(.sd1 * (.gc * .si[[.sn("central", .a)]] + (.a == "ecl") * log(1 + .c^2) * .e))
          },
          0
        )
      },
      numeric(2)
    ))
  }

  test_that("the swept system is the contracted one: S = dx/deta and sigma = sum_kl W_kl d2x/deta_k deta_l", {
    .need <- c(
      .sn(.en, "eka"),
      .sn(.en, "ecl"),
      unlist(lapply(.pr, function(.ab) .sn(.en, .eta[.ab[1]], .eta[.ab[2]])))
    )
    expect_identical(setdiff(.need, names(.s)), character(0))
    for (.c in .st) {
      for (.e in .eta) {
        expect_equal(.s[[.sS(.c, .e)]], .s[[.sn(.c, .e)]], tolerance = 1e-9)
      }
      .sig <- .p$w11[.s$id] *
        .s[[.sn(.c, "eka", "eka")]] +
        2 * .p$w12[.s$id] * .s[[.sn(.c, "eka", "ecl")]] +
        .p$w22[.s$id] * .s[[.sn(.c, "ecl", "ecl")]]
      expect_equal(.s[[sprintf("g_%s", .c)]], .sig, tolerance = 1e-9)
    }
  })

  test_that("the contracted Laplace system: each seed set's pair rows of one sweep agree with the forward ones", {
    .r <- .sweep(seq_along(.sets))
    expect_equal(.r$ok, rep(1L, 3L))
    for (.k in seq_along(.sets)) {
      .pk <- .r$pairK[[1]][[.k]]
      .rf <- .ref(.k)
      expect_true(all(is.finite(.pk)))
      expect_lt(max(abs(.pk - .rf) / apply(abs(.rf), 1, max)), 1e-9)
      .rg <- .refGrad(.k)
      expect_lt(max(abs(.r$grad[[1]][[.k]] - .rg) / apply(abs(.rg), 1, max)), 1e-9)
    }
    # each set swept on its own: the same rows
    for (.k in seq_along(.sets)) {
      .r1 <- .sweep(.k)
      expect_equal(.r1$ok, .r$ok)
      expect_equal(.r1$grad[[1]][[1]], .r$grad[[1]][[.k]], tolerance = 1e-10)
      expect_equal(.r1$pairK[[1]][[1]], .r$pairK[[1]][[.k]], tolerance = 1e-10)
    }
    # 1 and 4 threads: identical
    .r4 <- .sweep(seq_along(.sets), cores = 4L)
    expect_identical(.r4$ok, .r$ok)
    expect_identical(.r4$grad, .r$grad)
    expect_identical(.r4$pairK, .r$pairK)
  })
})
