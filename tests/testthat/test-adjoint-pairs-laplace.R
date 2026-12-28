rxTest({
  # Pair rows of several seed sets in ONE liblsodaadj sweep over the contracted second-order (Laplace) system
  # E = (x, S = dx/deta, sigma = sum_kl W_kl d2x/deta_k deta_l), W held as parameters, with the tangents of E
  # along every eta as further states (nlmixr2est's exact Laplace outer Hessian solves this system).  Each set's
  # pair row is d2/deta_a deta_b of sum_o cover_o . E(t_o) + seed_o G(E(t_o), eta); the reference is the
  # same contraction of the second-order forward sensitivities of E.
  .eta <- c("eka", "ecl")
  .L <- .adjLaplaceSystem(
    c(
      depot = "-exp(tka+eka)*depot",
      central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))"
    ),
    .eta,
    c("tka", "tcl", "tv")
  )
  .st <- .L$st
  .en <- .L$en
  .sn <- .adjLaplaceSens
  .x <- .rxAdjointExpand(
    paste(c(.L$eText, .L$tText), collapse = "\n"),
    .eta,
    slots = FALSE,
    jac = FALSE,
    hvp = .eta,
    hess = length(.en),
    outputs = c(o1 = "log(1 + central^2)*exp(ecl)")
  )
  .m <- rxode2(.x$text)
  .jac <- c(list(model = .rxAdjointVjpModel(.m, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
  .ns <- length(.x$st)
  .tan <- t(vapply(
    .eta,
    function(.e) c(match(.adjLaplaceT(.en, .e), .x$st) - 1L, rep(-1L, .ns - length(.en))),
    integer(.ns)
  ))
  # reference: the second-order forward sensitivities of E
  .fw <- rxode2(.L$eText, calcSens = .eta, calcSens2 = .eta)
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
        data.frame(time = c(0, 5), amt = c(100, 40), rate = c(50, 0), cmt = c("depot", "depot")),
        data.frame(time = c(0, 3, 12), amt = c(100, 40, 80), rate = c(0, 20, 0), cmt = c("depot", "central", "depot"))
      )[[.i]]
      .d$evid <- 1
      .o <- data.frame(time = .tObs[[.i]], amt = 0, rate = 0, cmt = "central", evid = 0)
      .d <- rbind(.o, .d)
      cbind(id = .i, .d[order(.d$time, -.d$evid), ])
    })
  )
  .nO <- lengths(.tObs)
  .col <- function(.v) match(.v, .en)
  # q + 2 seed sets like the Laplace Hessian's: one per a_l (x and S along eta l), one on L (x), one on kappa (all
  # of E); the first three also carry an output seed
  .sets <- list(
    c(.col(.st), .col(.adjLaplaceS(.st, "eka"))),
    c(.col(.st), .col(.adjLaplaceS(.st, "ecl"))),
    .col(.st),
    seq_along(.en)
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
  .pr <- list(c(1L, 1L), c(1L, 2L), c(2L, 2L))
  # set k's objective sum_o cover_o . E(t_o) + seed_o G(E(t_o), eta), G = log(1 + central^2) exp(ecl): its gradient
  # and pair rows from the forward sensitivities of E (subjects x (2 + 3))
  .ref <- function(.k) {
    t(vapply(
      1:3,
      function(.i) {
        .si <- .s[.s$id == .i, , drop = FALSE]
        .si <- .si[match(.tObs[[.i]], .si$time), , drop = FALSE]
        .c <- .si$central
        .e <- exp(.p$ecl[.i])
        .g <- log(1 + .c^2) * .e
        .gc <- 2 * .c / (1 + .c^2) * .e
        .gcc <- (2 - 2 * .c^2) / (1 + .c^2)^2 * .e
        .sd1 <- .sd[[.k]][[.i]][, 1]
        # sum_o cover_o . d^n E / d(...) + seed_o G_c d^n central / d(...)
        .cov <- function(...) {
          sum(vapply(.en, function(.v) sum(.cv[[.k]][[.i]][, .col(.v)] * .si[[.sn(.v, ...)]]), 0)) +
            sum(.sd1 * .gc * .si[[.sn("central", ...)]])
        }
        .sc <- function(.a) .si[[.sn("central", .a)]]
        .gr <- vapply(.eta, function(.a) .cov(.a) + sum(.sd1 * (.a == "ecl") * .g), 0)
        .pk <- vapply(
          .pr,
          function(.ab) {
            .a <- .eta[.ab[1]]
            .b <- .eta[.ab[2]]
            .da <- .a == "ecl"
            .db <- .b == "ecl"
            .gg <- .gcc * .sc(.a) * .sc(.b) + .gc * (.da * .sc(.b) + .db * .sc(.a)) + .da * .db * .g
            .cov(.a, .b) + sum(.sd1 * .gg)
          },
          0
        )
        c(.gr, .pk)
      },
      numeric(5)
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
        expect_equal(.s[[.adjLaplaceS(.c, .e)]], .s[[.sn(.c, .e)]], tolerance = 1e-9)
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
      .rg <- .rf[, 1:2]
      .rf <- .rf[, 3:5]
      expect_true(all(is.finite(.pk)))
      expect_lt(max(abs(.pk - .rf) / apply(abs(.rf), 1, max)), 1e-9)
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

  test_that("a contracted second-order set without the tangents of its state: the pair rows of the full system", {
    # sigma's tangents are not given to the sweep (tan -1): sets 1 .. q seed dJ/deta_l, set q + 1 J, set q + 2 the
    # contraction, for J = sum_o c_o . x(t_o).  W = A^-1 / 2
    .rn <- c(.st, unlist(lapply(.eta, function(.e) .adjLaplaceS(.st, .e))), sprintf("g_%s", .st))
    expect_identical(.rn, .en)
    .xc <- .rxAdjointExpand(
      .L$eText,
      character(0),
      slots = FALSE,
      jac = FALSE,
      hvp = .eta,
      hess = TRUE,
      outputs = c(o1 = "0"),
      contract = list(sum = sprintf("g_%s", .st), skip = character(0), over = .st)
    )
    .h <- .xc$jacComp$h2
    .nE <- length(.en)
    .g <- .h$row %in% (match(sprintf("g_%s", .st), .en) - 1L)
    # sigma's rows: second derivatives over (x, eta), first ones over eta
    expect_true(all(.h$u[.g] %in% c(seq_along(.st) - 1L, .nE + seq_along(.eta) - 1L)))
    expect_true(any(.h$r[.g] == .nE + length(.eta)))
    expect_false(any(.h$r[!.g] == .nE + length(.eta)))
    .mc <- rxode2(paste(c(.L$eText, .L$tText), collapse = "\n"))
    .jc <- c(
      list(model = .rxAdjointVjpModel(.mc, .xc$jacComp$text)),
      .xc$jacComp[c("row", "col", "val", "h2")],
      list(
        blk = t(vapply(
          seq_len(3L),
          function(.b) {
            c(seq_along(.st) + .b * length(.st) - 1L, rep(-1L, .nE - length(.st)))
          },
          integer(.nE)
        ))
      )
    )
    .state <- rxModelVars(.mc)$state
    .tc <- t(vapply(.eta, function(.e) match(.adjLaplaceT(.en, .e), .state) - 1L, integer(.nE)))
    .tc[, match(sprintf("g_%s", .st), .en)] <- -1L
    .c0 <- lapply(.nO, function(.n) matrix(sin(seq_len(.n * length(.st))), .n))
    .at <- list(.adjLaplaceS(.st, "eka"), .adjLaplaceS(.st, "ecl"), .st, sprintf("g_%s", .st))
    .cs <- lapply(.at, function(.a) {
      lapply(.c0, function(.m) {
        .z <- matrix(0, nrow(.m), length(.state))
        .z[, match(.a, .state)] <- .m
        .z
      })
    })
    .A <- vapply(
      1:3,
      function(.i) {
        as.vector(solve(2 * matrix(c(.p$w11[.i], .p$w12[.i], .p$w12[.i], .p$w22[.i]), 2L)))
      },
      numeric(4)
    )
    .run <- function(cores) {
      .rxAdjointSeeded(
        .mc,
        .p,
        .ev,
        NULL,
        0L,
        method = "liblsodaadj",
        allBase = TRUE,
        atol = 1e-11,
        rtol = 1e-11,
        cores = cores,
        passes = list(.cs),
        jac = .jc,
        pairs = list(tan = .tc, par = seq_along(.eta) - 1L, all = TRUE, contract = .A)
      )
    }
    .r <- .run(1L)
    expect_equal(.r$ok, rep(1L, 3L))
    for (.k in seq_along(.at)) {
      .rf <- t(vapply(
        1:3,
        function(.i) {
          .si <- .s[.s$id == .i, , drop = FALSE]
          .si <- .si[match(.tObs[[.i]], .si$time), , drop = FALSE]
          vapply(
            .pr,
            function(.ab) {
              sum(vapply(
                seq_along(.st),
                function(.v) {
                  sum(.c0[[.i]][, .v] * .si[[.sn(.at[[.k]][.v], .eta[.ab[1]], .eta[.ab[2]])]])
                },
                0
              ))
            },
            0
          )
        },
        numeric(3)
      ))
      expect_lt(max(abs(.r$pairK[[1]][[.k]] - .rf) / apply(abs(.rf), 1, max)), 1e-8)
    }
    expect_identical(.run(4L)$pairK, .r$pairK)
  })
})
