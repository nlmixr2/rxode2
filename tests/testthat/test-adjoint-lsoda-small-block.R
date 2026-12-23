rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The small-block reversal of liblsoda (method "liblsodaadj", `jac =` the Jacobian companion): the same
  # transpose as the dense one to round-off, the seeded sweep against forward sensitivities, K sets in one
  # pass against K single calls, thread-independence, the recorded corrector kind, and both branches of the
  # step rule (implicit-function form / transposed as executed).
  # n states: depot, central and n - 2 tissues, each exchanging with central and passing on to the next one
  .tissues <- function(n) {
    .k <- seq_len(n - 2L)
    .prev <- c(n - 2L, .k[-length(.k)])
    list(
      txt = paste(
        c(
          "d/dt(depot) = -exp(lka)*depot",
          sprintf(
            "d/dt(central) = exp(lka)*depot - (exp(lcl-lv) + %s)*central + %s",
            paste0("exp(lq-lv)*", sum(.k), "/10"),
            paste(sprintf("exp(lq-lv2)*t%d", .k), collapse = " + ")
          ),
          sprintf(
            "d/dt(t%d) = exp(lq-lv)*%d/10*central - (exp(lq-lv2) + 0.%d)*t%d + 0.%d*t%d",
            .k,
            .k,
            .k,
            .k,
            .prev,
            .prev
          )
        ),
        collapse = "\n"
      ),
      cs = c("lka", "lcl", "lv"),
      p = c(lka = log(1.2), lcl = log(3), lv = log(30), lq = log(2), lv2 = log(40))
    )
  }
  .mods <- list(
    # (the step matrix has loops of compile-time size up to 8 states)
    eight = .tissues(8L),
    nine = .tissues(9L),
    # depot reads the later state periph strongly, so the step matrix needs a row swap when it is inverted
    swap = list(
      txt = paste(
        "d/dt(depot) = -exp(lka)*depot + 50*periph",
        "d/dt(central) = exp(lka)*depot - exp(lcl-lv)*central",
        "d/dt(periph) = exp(lq) - exp(lq-lv2)*periph",
        sep = "\n"
      ),
      cs = c("lka", "lcl", "lv"),
      p = c(lka = log(1.2), lcl = log(3), lv = log(30), lq = log(2), lv2 = log(40))
    ),
    oral = list(
      txt = "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl-lv)*central",
      cs = c("lka", "lcl", "lv"),
      p = c(lka = log(1.2), lcl = log(3), lv = log(30))
    ),
    three = list(
      txt = paste(
        "d/dt(depot) = -exp(lka)*depot",
        "d/dt(central) = exp(lka)*depot - (exp(lcl-lv) + exp(lq-lv))*central + exp(lq-lv2)*periph",
        "d/dt(periph) = exp(lq-lv)*central - exp(lq-lv2)*periph",
        sep = "\n"
      ),
      cs = c("lka", "lcl", "lv"),
      p = c(lka = log(1.2), lcl = log(3), lv = log(30), lq = log(2), lv2 = log(40))
    )
  )
  .obs <- c(0.5, 1, 2, 4, 6, 8, 12, 16, 24)
  .evs <- list(
    bolus = function(i) et(amt = 100 * (1 + 0.1 * i), cmt = "depot", ii = 12, addl = 1) |> et(.obs),
    infusion = function(i) et(amt = 100 * (1 + 0.1 * i), rate = 25, cmt = "central", ii = 12, addl = 1) |> et(.obs),
    ss = function(i) et(amt = 100 * (1 + 0.1 * i), cmt = "depot", ii = 12, ss = 1) |> et(.obs)
  )
  .nsub <- 3L
  .mkev <- function(f, nsub = .nsub) {
    do.call(
      rbind,
      lapply(seq_len(nsub), function(i) {
        .d <- as.data.frame(f(i))
        .d$id <- i
        .d
      })
    )
  }
  .setup <- function(md) {
    .x <- .rxAdjointExpand(md$txt, md$cs, slots = FALSE)
    .m <- rxode2(.x$text)
    .jm <- .rxAdjointVjpModel(.m, .x$jacComp$text)
    list(
      md = md,
      x = .x,
      m = .m,
      fwd = rxode2(md$txt, calcSens = md$cs),
      jl = list(model = .jm, row = .x$jacComp$row, col = .x$jacComp$col, val = .x$jacComp$val)
    )
  }
  .cov <- function(S, K, seed = 11) {
    set.seed(seed)
    lapply(seq_len(K), function(k) {
      lapply(seq_len(.nsub), function(i) matrix(rnorm(length(.obs) * S$x$ns), length(.obs), S$x$ns))
    })
  }
  .run <- function(S, ev, cov, tol, dense = FALSE, ...) {
    suppressWarnings(.rxAdjointSeeded(
      S$m,
      S$md$p,
      ev,
      NULL,
      S$x$np,
      method = "liblsodaadj",
      atol = tol,
      rtol = tol,
      passes = list(cov),
      jac = if (dense) NULL else S$jl,
      ...
    ))
  }
  # sum_o cover_o . dx(t_o)/dp from dop853 forward sensitivities at 1e-12
  .ref <- function(S, ev, cov1) {
    t(vapply(
      seq_along(cov1),
      function(i) {
        .f <- as.data.frame(rxSolve(
          S$fwd,
          S$md$p,
          ev[ev$id == i, ],
          method = "dop853",
          atol = 1e-12,
          rtol = 1e-12,
          atolSens = 1e-12,
          rtolSens = 1e-12
        ))
        .f <- .f[match(.obs, .f$time), ]
        vapply(
          S$md$cs,
          function(p) {
            sum(vapply(
              seq_along(S$x$st),
              function(k) sum(cov1[[i]][, k] * .f[[sprintf("rx__sens_%s_BY_%s__", S$x$st[k], p)]]),
              0
            ))
          },
          0
        )
      },
      numeric(length(S$md$cs))
    ))
  }
  .rel <- function(a, b) max(abs(a - b)) / max(abs(b))
  .S <- lapply(.mods, .setup)

  test_that("the small-block reversal equals the dense one to round-off (2, 3, 8, 9 states / 3 etas, row swaps, infusion, ss)", {
    for (.mn in names(.mods)) {
      for (.en in names(.evs)) {
        .ev <- .mkev(.evs[[.en]])
        .cv <- .cov(.S[[.mn]], 2L)
        .sb <- .run(.S[[.mn]], .ev, .cv, 1e-8)
        .dn <- .run(.S[[.mn]], .ev, .cv, 1e-8, dense = TRUE)
        expect_equal(.sb$ok, rep(1L, .nsub), label = paste(.mn, .en))
        for (.k in 1:2) {
          expect_lt(.rel(.sb$grad[[1]][[.k]], .dn$grad[[1]][[.k]]), 1e-10, label = paste(.mn, .en, .k))
        }
      }
    }
  })

  test_that("the seeded sweep equals forward sensitivities at a tight tolerance", {
    for (.mn in names(.mods)) {
      for (.en in names(.evs)) {
        .ev <- .mkev(.evs[[.en]])
        .cv <- .cov(.S[[.mn]], 2L)
        .r <- .run(.S[[.mn]], .ev, .cv, 1e-10)
        for (.k in 1:2) {
          .ref <- .ref(.S[[.mn]], .ev, .cv[[.k]])
          expect_lt(.rel(.r$grad[[1]][[.k]], .ref), 1e-6, label = paste(.mn, .en, .k))
        }
      }
    }
  })

  # z = (x, dx/deta_1, dx/deta_2) as plain states, the tangent blocks declared (jac = list(blk = )): the sweep carries
  # one n-vector per set and block, in two levels (the tangents' vectors, then the model states' vectors they force)
  .blockMod <- function(md) {
    .l <- strsplit(md$txt, "\n", fixed = TRUE)[[1]]
    .st <- sub("^d/dt\\(([^)]+)\\).*$", "\\1", .l)
    .rhs <- sub("^[^=]*= *", "", .l)
    .rhs <- gsub("\\blka\\b", "(lka+e1)", gsub("\\blcl\\b", "(lcl+e2)", .rhs))
    .dp <- function(.e) paste(deparse(.e, width.cutoff = 500L), collapse = "")
    .txt <- sprintf("d/dt(%s) = %s", .st, .rhs)
    for (.e in c("e1", "e2")) {
      for (.i in seq_along(.st)) {
        .ex <- str2lang(.rhs[.i])
        .t <- .dp(D(.ex, .e))
        for (.j in .st) {
          .t <- sprintf("%s + (%s)*rx_as_%s_%s", .t, .dp(D(.ex, .j)), .j, .e)
        }
        .txt <- c(.txt, sprintf("d/dt(rx_as_%s_%s) = %s", .st[.i], .e, .t))
      }
    }
    .p <- c(md$p, e1 = 0.1, e2 = -0.2)
    .s <- .setup(list(txt = paste(.txt, collapse = "\n"), cs = md$cs, p = .p))
    .blk <- matrix(-1L, 2L, .s$x$ns)
    for (.k in 1:2) {
      .blk[.k, match(.st, .s$x$st)] <- match(paste0("rx_as_", .st, "_e", .k), .s$x$st) - 1L
    }
    .s$jlBlk <- c(.s$jl, list(h2 = .s$x$jacComp$h2, blk = .blk))
    .s$jl$h2 <- .s$x$jacComp$h2
    .s
  }

  test_that("several vectors on several levels in one batch equal the single-set and dense results (3, 6, 9 states)", {
    for (.md in list(.mods$three, .tissues(6L), .mods$nine)) {
      .b <- .blockMod(.md)
      .n <- .b$x$ns / 3
      .blkS <- .b
      .blkS$jl <- .b$jlBlk
      for (.en in c("bolus", "infusion")) {
        .ev <- .mkev(.evs[[.en]])
        .cv <- .cov(.b, 3L)
        .all <- .run(.blkS, .ev, .cv, 1e-8)
        .dn <- .run(.b, .ev, .cv, 1e-8, dense = TRUE)
        expect_equal(.all$ok, rep(1L, .nsub), label = paste(.n, .en))
        for (.k in 1:3) {
          .one <- .run(.blkS, .ev, .cv[.k], 1e-8)
          expect_lt(.rel(.all$grad[[1]][[.k]], .one$grad[[1]][[1]]), 1e-11, label = paste("single", .n, .en, .k))
          expect_lt(.rel(.all$grad[[1]][[.k]], .dn$grad[[1]][[.k]]), 1e-9, label = paste("dense", .n, .en, .k))
        }
      }
    }
  })

  test_that("K cover sets in one pass equal K single calls", {
    .ev <- .mkev(.evs$bolus)
    for (.mn in names(.mods)) {
      .cv <- .cov(.S[[.mn]], 3L)
      .all <- .run(.S[[.mn]], .ev, .cv, 1e-8)
      for (.k in 1:3) {
        .one <- .run(.S[[.mn]], .ev, .cv[.k], 1e-8)
        expect_lt(.rel(.all$grad[[1]][[.k]], .one$grad[[1]][[1]]), 1e-11, label = paste(.mn, .k))
      }
    }
  })

  test_that("one and four threads give identical gradients", {
    .nsub4 <- 8L
    .ev <- .mkev(.evs$bolus, .nsub4)
    .S1 <- .S$three
    set.seed(5)
    .cv <- list(lapply(seq_len(.nsub4), function(i) matrix(rnorm(length(.obs) * .S1$x$ns), length(.obs), .S1$x$ns)))
    .g <- function(cores) {
      suppressWarnings(.rxAdjointSeeded(
        .S1$m,
        .S1$md$p,
        .ev,
        NULL,
        .S1$x$np,
        method = "liblsodaadj",
        atol = 1e-8,
        rtol = 1e-8,
        passes = list(.cv),
        jac = .S1$jl,
        cores = cores
      ))$grad[[1]][[1]]
    }
    expect_identical(.g(1L), .g(4L))
  })

  # the first dose of subject i: at 3 for the even ones.  The state is at rest (exactly 0) before it, so liblsoda's Adams
  # steps grow far past the stability limit of the formula: these subjects need the check, the odd ones do not
  .t0 <- function(i) if (i %% 2 == 0) 3 else 0
  # the fast-absorption cell (ka = 2000) at 1e-6
  .fast <- local({
    .md <- list(txt = .mods$oral$txt, cs = .mods$oral$cs, p = c(lka = log(2000), lcl = log(3), lv = log(30)))
    .s <- .setup(.md)
    .s$ev <- .mkev(
      function(i) {
        et(amt = 320 * (1 + 0.01 * i), cmt = "depot", ii = 12, addl = 1, time = .t0(i)) |>
          et(c(0.5, 1, 2, 3, 4, 6, 8, 10, 12, 16, 24))
      },
      4L
    )
    .s
  })
  .selfchk <- function(conv, id) {
    withr::local_envvar(c(RX_LSADJ_SELFCHECK = conv))
    .xs <- .rxAdjointExpand(.fast$md$txt, .fast$md$cs)
    .ms <- rxode2(.xs$text)
    .msg <- utils::capture.output(
      invisible(rxSolve(
        .ms,
        .fast$md$p,
        .fast$ev[.fast$ev$id == id, ],
        method = "liblsodaadj",
        atol = 1e-6,
        rtol = 1e-6,
        returnType = "data.frame"
      )),
      type = "message"
    )
    .l <- grep("max\\|adjoint - discrete_forward_sens\\|", .msg, value = TRUE)
    .c <- grep("chord-flagged", .msg, value = TRUE)
    list(
      adj = as.numeric(sub(".*discrete_forward_sens\\| = ([0-9.e+-]+) .*", "\\1", .l)),
      primal = as.numeric(sub(".*primal_replay_err = ([0-9.e+-]+) .*", "\\1", .l)),
      chordAdams = as.integer(sub(".*Adams steps [0-9]+ \\(chord-flagged ([0-9]+),.*", "\\1", .c))
    )
  }

  test_that("the recorded corrector kind (miter) is the one liblsoda executed", {
    # replaying the recorded passes reproduces liblsoda's states and the reversal is the exact transpose of the same
    # steps; a dose restarts liblsoda with the Adams method and functional iteration, so no Adams step has chord passes
    for (.id in 1:2) {
      .r <- .selfchk("executed", .id)
      expect_equal(.r$chordAdams, 0L)
      expect_lt(.r$primal, 1e-6)
      expect_lt(.r$adj, 1e-6)
    }
    # and the converged-corrector model of the same steps stays close to what liblsoda ran (chord passes on Adams steps
    # past their stability limit used to take it 1e-3 and more away)
    .c <- vapply(1:4, function(.id) .selfchk("converged", .id)$primal, 0)
    expect_lt(max(.c), 1e-3)
  })

  test_that("both branches of the step rule are exercised", {
    .ev <- .fast$ev
    set.seed(3)
    .cv <- list(lapply(seq_len(4), function(i) {
      matrix(rnorm(nrow(.ev[.ev$id == 1 & .ev$evid == 0, ]) * .fast$x$ns), , .fast$x$ns)
    }))
    .g <- function(conv) {
      withr::local_envvar(c(RX_LSADJ_SELFCHECK = if (nzchar(conv)) conv else NA_character_))
      .out <- utils::capture.output(
        .r <- .rxAdjointSeeded(
          .fast$m,
          .fast$md$p,
          .ev,
          NULL,
          .fast$x$np,
          method = "liblsodaadj",
          atol = 1e-6,
          rtol = 1e-6,
          passes = list(.cv),
          jac = .fast$jl,
          check = FALSE
        ),
        type = "message"
      )
      .r
    }
    .rule <- suppressWarnings(.g(""))
    # the rule transposes some steps as executed here, and the others in implicit-function form
    expect_true(any(.rule$info[, 3] > 0))
    expect_true(all(.rule$info[, 3] < .rule$info[, 1]))
    expect_true(all(is.finite(.rule$grad[[1]][[1]][.rule$ok == 1, ])))
    # a subject with no step past the limit is the implicit-function form on every step: identical to it
    .conv <- suppressWarnings(.g("converged"))
    .none <- which(.rule$info[, 3] == 0 & .rule$ok == 1 & .conv$ok == 1)
    for (.i in .none) {
      expect_equal(.rule$grad[[1]][[1]][.i, ], .conv$grad[[1]][[1]][.i, ], tolerance = 1e-12)
    }
    # the non-stiff cells never leave the implicit-function form
    .o <- .run(.S$oral, .mkev(.evs$bolus), .cov(.S$oral, 1L), 1e-8)
    expect_equal(.o$info[, 3], rep(0, .nsub))
  })

  # the a-posteriori check: a z model (x and its tangent along eta = eka) on the fast-absorption cell
  .zmod <- list(
    txt = paste(
      "d/dt(depot) = -exp(lka+eka)*depot",
      "d/dt(central) = exp(lka+eka)*depot - exp(lcl-lv)*central",
      "d/dt(s_depot) = -exp(lka+eka)*depot - exp(lka+eka)*s_depot",
      "d/dt(s_central) = exp(lka+eka)*depot + exp(lka+eka)*s_depot - exp(lcl-lv)*s_central",
      sep = "\n"
    ),
    cs = c("eka", "lcl", "lv"),
    p = c(lka = log(2000), lcl = log(3), lv = log(30), eka = 0.1)
  )
  .Z <- .setup(.zmod)
  .zcheck <- list(tan = matrix(c(2L, 3L, -1L, -1L), nrow = 1), par = 0L)
  test_that("the reversal check flags the subjects whose reversed gradient cannot be trusted and no others", {
    .nz <- 6L
    .evz <- do.call(
      rbind,
      lapply(seq_len(.nz), function(i) {
        .d <- as.data.frame(et(amt = 320 * (1 + 0.01 * i), cmt = "depot", ii = 12, addl = 1, time = .t0(i)) |> et(.obs))
        .d$id <- i
        .d
      })
    )
    set.seed(3)
    .cz <- lapply(1:2, function(k) {
      lapply(seq_len(.nz), function(i) matrix(rnorm(length(.obs) * .Z$x$ns), length(.obs), .Z$x$ns))
    })
    .zr <- function(chk, tol) {
      suppressWarnings(.rxAdjointSeeded(
        .Z$m,
        .zmod$p,
        .evz,
        NULL,
        .Z$x$np,
        method = "liblsodaadj",
        atol = tol,
        rtol = tol,
        passes = list(.cz),
        jac = .Z$jl,
        check = chk
      ))
    }
    .S6 <- .Z
    .S6$nsub <- .nz
    .ref6 <- .ref(.S6, .evz, .cz[[1]])
    .sc <- apply(abs(.ref6), 2, max)
    for (.tol in c(1e-4, 1e-6)) {
      .off <- .zr(FALSE, .tol)
      .on <- .zr(.zcheck, .tol)
      .err <- apply(abs(.off$grad[[1]][[1]] - .ref6), 1, function(v) max(v / .sc))
      # every subject whose reversed gradient is off by more than 1e-3 (scaled) is flagged ...
      expect_true(all(.on$ok[.err > 1e-3] == 0L), label = paste("flagged when wrong, tol", .tol))
      # ... a flagged subject has NA gradients and the info row says why, an unflagged one is unchanged
      expect_true(all(is.na(.on$grad[[1]][[1]][.on$ok == 0L, ])))
      expect_equal(.on$grad[[1]][[1]][.on$ok == 1L, ], .off$grad[[1]][[1]][.on$ok == 1L, ])
      expect_equal(.on$info[, 8] == 1, .on$ok == 0L)
    }
    # the tight tolerance has no gross error: nothing flagged
    expect_equal(.zr(.zcheck, 1e-10)$ok, rep(1L, .nz))
  })

  test_that("without check information a subject that needs the check is not verified", {
    .nz <- 6L
    .evz <- do.call(
      rbind,
      lapply(seq_len(.nz), function(i) {
        .d <- as.data.frame(et(amt = 320 * (1 + 0.01 * i), cmt = "depot", ii = 12, addl = 1, time = .t0(i)) |> et(.obs))
        .d$id <- i
        .d
      })
    )
    set.seed(3)
    .cz <- list(lapply(seq_len(.nz), function(i) matrix(rnorm(length(.obs) * .Z$x$ns), length(.obs), .Z$x$ns)))
    .zr <- function(chk, jac = .Z$jl) {
      .rxAdjointSeeded(
        .Z$m,
        .zmod$p,
        .evz,
        NULL,
        .Z$x$np,
        method = "liblsodaadj",
        atol = 1e-4,
        rtol = 1e-4,
        passes = list(.cz),
        jac = jac,
        check = chk
      )
    }
    expect_warning(.def <- .zr(NULL), "could not be verified")
    .need <- .def$info[, 3] > 0 & .def$info[, 5] < -100
    expect_true(any(.need))
    expect_true(all(.def$ok[.need] == 0L))
    expect_true(all(is.na(.def$grad[[1]][[1]][.need, ])))
    expect_true(all(.def$ok[!.need] == 1L))
    # the opt-out returns the unverified values, marked in info
    .raw <- expect_no_warning(.zr(FALSE))
    expect_true(all(.raw$ok == 1L))
    expect_true(all(.raw$info[.need, 8] == 2))
    expect_equal(.raw$grad[[1]][[1]][!.need, ], .def$grad[[1]][[1]][!.need, ])
    # with the check information every such subject is verified or flagged
    .chk <- suppressWarnings(.zr(.zcheck))
    expect_true(all(.chk$info[.need, 8] %in% c(0, 1)))
    expect_equal(.chk$ok == 0L, .chk$info[, 8] == 1)
    # the dense transpose (no companion) takes the same steps as executed and has the same check gate
    expect_warning(.dense <- .zr(NULL, jac = NULL), "could not be verified")
    expect_equal(.dense$ok, .def$ok)
    expect_equal(.dense$info[, c(3, 8)], .def$info[, c(3, 8)])
    expect_equal(.dense$info[, 5], .def$info[, 5], tolerance = 1e-12)
    .rawD <- suppressWarnings(.zr(FALSE, jac = NULL))
    expect_equal(.rawD$grad[[1]][[1]], .raw$grad[[1]][[1]], tolerance = 1e-8)
  })

  test_that("the per-subject outcome of the check is available to a C caller (slots 138, 139)", {
    .p <- rxode2::.rxode2ptrs()
    expect_identical(names(.p)[139:140], c("rxode2AdjCheckSet", "rxode2AdjCheckStat"))
    .nz <- 6L
    .evz <- do.call(
      rbind,
      lapply(seq_len(.nz), function(i) {
        .d <- as.data.frame(et(amt = 320 * (1 + 0.01 * i), cmt = "depot", ii = 12, addl = 1, time = .t0(i)) |> et(.obs))
        .d$id <- i
        .d
      })
    )
    set.seed(3)
    .cz <- list(lapply(seq_len(.nz), function(i) matrix(rnorm(length(.obs) * .Z$x$ns), length(.obs), .Z$x$ns)))
    .zr <- function(chk) {
      suppressWarnings(.rxAdjointSeeded(
        .Z$m,
        .zmod$p,
        .evz,
        NULL,
        .Z$x$np,
        method = "liblsodaadj",
        atol = 1e-4,
        rtol = 1e-4,
        passes = list(.cz),
        jac = .Z$jl,
        check = chk
      ))
    }
    .st <- function() .Call(`_rxode2_rxAdjLsCheckStat`, .nz, PACKAGE = "rxode2")
    .def <- .zr(NULL)
    .need <- .def$info[, 3] > 0 & .def$info[, 5] < -100
    expect_true(any(.need))
    # no check information: every subject that needs it is 3, the others 0
    expect_equal(.st(), ifelse(.need, 3L, 0L))
    # unverified values asked for: 4
    .zr(FALSE)
    expect_equal(.st(), ifelse(.need, 4L, 0L))
    # with the check: 1 verified or 2 failed, and 2 is the subject whose gradient is NA
    .chk <- .zr(.zcheck)
    expect_equal(.st() > 0L, .need)
    expect_equal(.st() == 2L, .chk$ok == 0L)
    expect_equal(.st() == 1L, .need & .chk$ok == 1L)
    # a solve of subjects that need nothing clears it
    .zr(.zcheck)
    .o <- .run(.S$oral, .mkev(.evs$bolus), .cov(.S$oral, 1L), 1e-8)
    expect_equal(.Call(`_rxode2_rxAdjLsCheckStat`, .nsub, PACKAGE = "rxode2"), rep(0L, .nsub))
  })

  # the six subjects of the check tests: a steep absorption, so some need the check
  .zev6 <- function() {
    do.call(
      rbind,
      lapply(seq_len(6L), function(i) {
        .d <- as.data.frame(et(amt = 320 * (1 + 0.01 * i), cmt = "depot", ii = 12, addl = 1, time = .t0(i)) |> et(.obs))
        .d$id <- i
        .d
      })
    )
  }
  .zcov6 <- function() {
    set.seed(3)
    lapply(seq_len(6L), function(i) matrix(rnorm(length(.obs) * .Z$x$ns), length(.obs), .Z$x$ns))
  }

  test_that("the check information and its per-subject outcome are usable through the pointer table (slots 138, 139)", {
    .p <- rxode2::.rxode2ptrs()
    .nz <- 6L
    .evz <- .zev6()
    .cz <- list(.zcov6())
    .zr <- function(chk) {
      suppressWarnings(.rxAdjointSeeded(
        .Z$m,
        .zmod$p,
        .evz,
        NULL,
        .Z$x$np,
        method = "liblsodaadj",
        atol = 1e-4,
        rtol = 1e-4,
        passes = list(.cz),
        jac = .Z$jl,
        check = chk
      ))
    }
    # the R entry: the reference
    .viaR <- .zr(.zcheck)
    .stR <- .Call(`_rxode2_rxAdjLsCheckStat`, .nz, PACKAGE = "rxode2")
    expect_true(any(.stR > 0L))
    # the same check information handed over through slot 138 (the R call does not touch it for check = NULL)
    .Call("_rxTestAdjCheckSet", .p, .zcheck$tan, .zcheck$par, PACKAGE = "rxode2")
    .viaTab <- .zr(NULL)
    .s <- .Call("_rxTestAdjCheckStat", .p, .nz, PACKAGE = "rxode2")
    .Call("_rxTestAdjCheckSet", .p, NULL, NULL, PACKAGE = "rxode2")
    expect_equal(.viaTab$ok, .viaR$ok)
    expect_equal(.viaTab$grad, .viaR$grad)
    # slot 139: the subjects that needed it, and each subject's outcome (1 verified, 2 failed)
    expect_equal(.s$status, .stR)
    expect_equal(.s$n, sum(.stR > 0L))
    expect_equal(.s$status == 2L, .viaTab$ok == 0L)
    # cleared through slot 138: no check information, so a subject that needs the check is 3
    .zr(NULL)
    .s0 <- .Call("_rxTestAdjCheckStat", .p, .nz, PACKAGE = "rxode2")
    expect_equal(.s0$status, ifelse(.stR > 0L, 3L, 0L))
  })

  test_that("a subject that returns early keeps no status from an earlier solve (slot 139)", {
    .p <- rxode2::.rxode2ptrs()
    .nz <- 6L
    .evz <- .zev6()
    .cz <- list(.zcov6())
    .flat <- as.double(unlist(lapply(.cz[[1]], function(m) as.vector(t(m)))))
    .nObs <- rep(length(.obs), .nz)
    .Call(
      `_rxode2_rxAdjJacSetModel`,
      rxModelVars(.Z$jl$model)$trans,
      length(rxModelVars(.Z$jl$model)$state),
      as.integer(.Z$jl$row),
      as.integer(.Z$jl$col),
      PACKAGE = "rxode2"
    )
    .h <- .Z$x$jacComp$h2
    .Call(
      `_rxode2_rxAdjJac2SetModel`,
      as.integer(.Z$jl$val),
      if (length(.h$row)) as.integer(rbind(.h$row, .h$u, .h$r, .h$val)) else integer(0),
      as.integer(c(if (length(.h$nb)) c(.h$nb, .h$nh, .h$nOut) else c(0L, 0L, 0L), any(.h$dep))),
      PACKAGE = "rxode2"
    )
    .Call(`_rxode2_rxAdjLsCheckSet`, .zcheck$tan, as.integer(.zcheck$par), PACKAGE = "rxode2")
    # one K-set driver for both solves: it is not set again, so nothing clears the statuses between them
    .Call(
      `_rxode2_rxAdjSeedKFixedSet`,
      .flat,
      1L,
      as.integer(cumsum(c(0L, .nObs))),
      as.integer(.Z$x$np),
      -1L,
      NULL,
      PACKAGE = "rxode2"
    )
    on.exit(
      {
        .Call(`_rxode2_rxAdjSeedKFixedGet`, PACKAGE = "rxode2")
        .Call(`_rxode2_rxAdjLsCheckSet`, NULL, NULL, PACKAGE = "rxode2")
        .Call(`_rxode2_rxAdjJacSetModel`, NULL, 0L, integer(0), integer(0), PACKAGE = "rxode2")
      },
      add = TRUE
    )
    .sv <- function(ev = .evz) {
      suppressWarnings(try(
        rxode2::rxSolve(.Z$m, .zmod$p, ev, method = "liblsodaadj", atol = 1e-4, rtol = 1e-4),
        silent = TRUE
      ))
    }
    .sv()
    .s1 <- .Call("_rxTestAdjCheckStat", .p, .nz, PACKAGE = "rxode2")$status
    expect_true(any(.s1 > 0L))
    # a second solve in which no subject takes a step (every record at time 0: the reversal returns at the initial
    # conditions): none runs the check, none needs it, and none keeps its status from the first solve
    .sv(data.frame(id = rep(seq_len(.nz), each = length(.obs)), time = 0, evid = 0, amt = 0, cmt = "central"))
    .s2 <- .Call("_rxTestAdjCheckStat", .p, .nz, PACKAGE = "rxode2")$status
    expect_equal(.s2, rep(0L, .nz))
  })

  test_that("the check does nothing on subjects whose steps are all in implicit-function form", {
    .Zo <- .Z
    .pzo <- c(lka = log(1.2), lcl = log(3), lv = log(30), eka = 0.1)
    .evo <- .mkev(.evs$bolus, 3L)
    set.seed(4)
    .cvo <- list(lapply(1:3, function(i) matrix(rnorm(length(.obs) * .Zo$x$ns), length(.obs), .Zo$x$ns)))
    .o <- suppressWarnings(.rxAdjointSeeded(
      .Zo$m,
      .pzo,
      .evo,
      NULL,
      .Zo$x$np,
      method = "liblsodaadj",
      atol = 1e-6,
      rtol = 1e-6,
      passes = list(.cvo),
      jac = .Zo$jl,
      check = .zcheck
    ))
    expect_equal(.o$ok, rep(1L, 3L))
    expect_equal(.o$info[, 3], rep(0, 3))
  })
  test_that("the forward solve of liblsodaadj is identical to liblsoda (the recording hooks change nothing)", {
    .m <- rxode2({
      d / dt(depot) <- -ka * depot
      d / dt(central) <- ka * depot - cl / v * central
      cp <- central / v
    })
    .ev <- et(amt = 320, ii = 12, addl = 2) |>
      et(c(0.5, 1, 2, 4, 8, 12, 16, 24, 30, 36)) |>
      et(id = 1:3)
    for (.tol in c(1e-4, 1e-6, 1e-10)) {
      .f <- function(me) {
        as.data.frame(suppressWarnings(rxSolve(
          .m,
          c(ka = 1.3, cl = 3, v = 30),
          .ev,
          method = me,
          atol = .tol,
          rtol = .tol,
          cores = 1
        )))
      }
      expect_identical(.f("liblsodaadj"), .f("liblsoda"))
    }
  })

  test_that("states after the companion's base states do not change the reversal (the companion covers fewer states than the solve)", {
    # The step rule's scan reads the companion's per-state diagonal over its own nB states.  A solve with trailing
    # states the companion does not cover (nlmixr2est's expanded model: 20 states, a 6-state companion) used to read
    # that table past its end (heap-buffer-overflow, found with AddressSanitizer); a decoupled trailing state with a
    # zero cover must leave every subject's gradients and diagnostics as they are without it.  (Every subject has a
    # step past the limit: the first dose is at 3; check = FALSE returns the values.)
    .nz <- 6L
    .evz <- do.call(
      rbind,
      lapply(seq_len(.nz), function(i) {
        .d <- as.data.frame(et(amt = 320 * (1 + 0.01 * i), cmt = "depot", ii = 12, addl = 1, time = 3) |> et(.obs))
        .d$id <- i
        .d
      })
    )
    .naux <- 8L # many trailing states: the old reads ran far past the table
    .x2 <- .rxAdjointExpand(
      paste0(
        .zmod$txt,
        paste0("\nd/dt(aux", seq_len(.naux), ") = -", 0.1 * seq_len(.naux), "*aux", seq_len(.naux), collapse = "")
      ),
      .zmod$cs,
      slots = FALSE
    )
    .m2 <- rxode2(.x2$text)
    .jc <- .Z$x$jacComp
    .jl2 <- list(model = .rxAdjointVjpModel(.m2, .jc$text), row = .jc$row, col = .jc$col, val = .jc$val, h2 = .jc$h2)
    set.seed(3)
    .c1 <- lapply(seq_len(.nz), function(i) matrix(rnorm(length(.obs) * .Z$x$ns), length(.obs), .Z$x$ns))
    .c2 <- lapply(.c1, function(m) cbind(m, matrix(0, nrow(m), .naux)))
    .go <- function(m, jl, np, cv, ev = .evz) {
      suppressWarnings(.rxAdjointSeeded(
        m,
        .zmod$p,
        ev,
        NULL,
        np,
        method = "liblsodaadj",
        atol = 1e-4,
        rtol = 1e-4,
        passes = list(list(cv)),
        jac = jl,
        check = FALSE
      ))
    }
    .a <- .go(.Z$m, .Z$jl, .Z$x$np, .c1)
    .b <- .go(.m2, .jl2, .x2$np, .c2)
    # the cell is stiff enough that the step rule's scan runs (steps executed past the limit)
    expect_true(any(.a$info[, 3] > 0))
    expect_equal(.b$ok, .a$ok)
    expect_equal(.b$info[, c(1, 3, 5, 8)], .a$info[, c(1, 3, 5, 8)])
    # (the increments of liblsoda's finite-difference Jacobian depend on the number of states, so the iterates of the
    # stiff steps differ by far less than the tolerance of the solve, 1e-4, but not only by round-off)
    expect_equal(.b$grad[[1]][[1]], .a$grad[[1]][[1]], tolerance = 1e-6)
    # ... and every subject alone gives its row of the joint call (the classification of its steps, its info row)
    for (.i in seq_len(.nz)) {
      .o <- .go(.m2, .jl2, .x2$np, .c2[.i], .evz[.evz$id == .i, ])
      expect_equal(.o$ok, .b$ok[.i])
      expect_equal(.o$info[1, c(1, 3, 5, 8)], .b$info[.i, c(1, 3, 5, 8)])
      expect_equal(.o$grad[[1]][[1]][1, ], .b$grad[[1]][[1]][.i, ], tolerance = 1e-10)
    }
  })

  test_that("an all-zero seed set gives a zero gradient, without a warning (no state is active)", {
    .S <- .setup(.mods$oral)
    .ev <- .mkev(.evs$bolus)
    .z <- lapply(1:2, function(k) {
      lapply(seq_len(.nsub), function(i) matrix(0, length(.obs), .S$x$ns))
    })
    expect_no_warning(
      .r <- .rxAdjointSeeded(
        .S$m,
        .S$md$p,
        .ev,
        NULL,
        .S$x$np,
        method = "liblsodaadj",
        atol = 1e-10,
        rtol = 1e-10,
        passes = list(.z),
        jac = .S$jl
      )
    )
    expect_identical(.r$ok, rep(1L, .nsub))
    for (.k in 1:2) {
      expect_identical(.r$grad[[1]][[.k]], matrix(0, .nsub, .S$x$np))
    }
  })
})
