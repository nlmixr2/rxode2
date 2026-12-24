rxTest({
  # Coverage the review of #2176 asked for, on the one-pass sweep: several passes whose cover sets are combinations
  # of the earlier sets, the per-subject check together with pair rows, pair rows on steps transposed as executed,
  # several subjects on one and four threads, and an output seed per set at unequal observation times.
  # Reference: forward second-order sensitivities of the z model (first-order sensitivities of the tangent states).
  .zm <- function() {
    .f <- c(
      depot = "-exp(tka+eka)*depot",
      central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))"
    )
    .st <- names(.f)
    .ex <- lapply(.f, function(.r) parse(text = .r)[[1]])
    .dp <- function(.e) paste(deparse(.e, width.cutoff = 500L), collapse = "")
    .eta <- c("eka", "ecl")
    .tan <- function(.v, .d) {
      if (.v %in% .st) {
        sprintf("s_%s_%s", .v, .d)
      } else if (.v == .d) {
        "1"
      } else {
        "0"
      }
    }
    .l <- sprintf("param(%s)", paste(c("tka", "tcl", "tv", .eta), collapse = ", "))
    for (.c in .st) {
      .l <- c(.l, sprintf("d/dt(%s) = %s", .c, .f[[.c]]))
    }
    for (.e in .eta) {
      for (.c in .st) {
        .t <- .dp(D(.ex[[.c]], .e))
        for (.j in .st) {
          .t <- sprintf("%s + (%s)*s_%s_%s", .t, .dp(D(.ex[[.c]], .j)), .j, .e)
        }
        .l <- c(.l, sprintf("d/dt(s_%s_%s) = %s", .c, .e, .t))
      }
    }
    paste(.l, collapse = "\n")
  }
  .eta <- c("eka", "ecl")
  .out <- c(o1 = "log(1 + central^2)*exp(ecl)")
  .x <- .rxAdjointExpand(.zm(), c(.eta, "tka"), slots = FALSE, jac = FALSE, hvp = .eta, hess = 2L, outputs = .out)
  .m <- rxode2(.x$text)
  .jac <- c(list(model = .rxAdjointVjpModel(.m, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
  .tan <- rbind(match(c("s_depot_eka", "s_central_eka"), .x$st), match(c("s_depot_ecl", "s_central_ecl"), .x$st)) - 1L
  .tan <- cbind(.tan, matrix(-1L, 2, 4))
  .fw <- rxode2(.zm(), calcSens = .eta)
  # sum_o (c1 d2 depot + c2 d2 central)[a, b] for the pairs (eka, eka), (eka, ecl), (ecl, ecl), by tight forward solves
  .ref2 <- function(cv, ev, p, tm) {
    .s <- as.data.frame(rxSolve(
      .fw,
      p,
      ev,
      method = "liblsoda",
      atol = 1e-12,
      rtol = 1e-12,
      atolSens = 1e-12,
      rtolSens = 1e-12
    ))
    .s <- .s[match(tm, .s$time), ]
    .r <- function(a, b) {
      sum(cv[, 1] * .s[[sprintf("rx__sens_s_depot_%s_BY_%s__", a, b)]]) +
        sum(cv[, 2] * .s[[sprintf("rx__sens_s_central_%s_BY_%s__", a, b)]])
    }
    c(.r("eka", "eka"), .r("eka", "ecl"), .r("ecl", "ecl"))
  }
  .run <- function(passes, ev, p, tol, sd = NULL, check = NULL, seedCover = FALSE, ...) {
    .z0 <- function(.s) if (is.list(.s)) lapply(.s, .z0) else matrix(0, nrow(.s), 1)
    if (is.null(sd)) {
      sd <- lapply(passes, function(.ps) lapply(.ps, .z0))
    }
    suppressWarnings(.rxAdjointSeeded(
      .m,
      p,
      ev,
      NULL,
      .x$np,
      method = "liblsodaadj",
      atol = tol,
      rtol = tol,
      passes = passes,
      jac = .jac,
      check = check,
      pairs = list(tan = .tan, par = 0:1, all = TRUE, outSeed = sd, seedCover = seedCover),
      ...
    ))
  }
  .tm <- c(0.5, 1, 2, 4, 8, 12.5, 16, 24)
  .ev <- et(amt = 100, cmt = "depot", ii = 12, addl = 1) |> et(.tm)
  .p <- c(tka = 0.3, tcl = 1, tv = 3, eka = 0.1, ecl = -0.05)
  .cover <- function(n) cbind(matrix(rnorm(2 * n), n, 2), matrix(0, n, 4))
  .rowsOf <- function(r, p, k) as.vector(r$pairK[[p]][[k]])

  test_that("passes with combined earlier sets: combined gradients and pair rows, equal to forward sensitivities", {
    set.seed(21)
    .s <- lapply(1:3, function(i) .cover(8))
    # pass 2: one set that is a combination of pass 1's sets; pass 3: two sets, one a pass-1 set again
    .ps <- list(.s, list(0.5 * .s[[1]] - 2 * .s[[3]]), list(.s[[2]] + .s[[3]], .s[[1]]))
    .r <- .run(.ps, .ev, .p, 1e-11)
    expect_equal(lengths(.r$pairK), c(3L, 1L, 2L))
    for (.k in 1:3) {
      expect_equal(.rowsOf(.r, 1, .k), .ref2(.s[[.k]], .ev, .p, .tm), tolerance = 1e-7)
    }
    expect_equal(.rowsOf(.r, 2, 1), 0.5 * .rowsOf(.r, 1, 1) - 2 * .rowsOf(.r, 1, 3), tolerance = 1e-9)
    expect_equal(.rowsOf(.r, 3, 1), .rowsOf(.r, 1, 2) + .rowsOf(.r, 1, 3), tolerance = 1e-9)
    expect_equal(.rowsOf(.r, 3, 2), .rowsOf(.r, 1, 1), tolerance = 1e-9)
    .g <- function(p, k) as.vector(.r$grad[[p]][[k]])
    expect_equal(.g(2, 1), 0.5 * .g(1, 1) - 2 * .g(1, 3), tolerance = 1e-9)
    expect_equal(.g(3, 1), .g(1, 2) + .g(1, 3), tolerance = 1e-9)
    expect_equal(.g(3, 2), .g(1, 1), tolerance = 1e-9)
    # each set alone in its own call (no state of an earlier pass or set) gives the same rows
    for (.k in 1:3) {
      .o <- .run(list(list(.s[[.k]])), .ev, .p, 1e-11)
      expect_equal(.rowsOf(.o, 1, 1), .rowsOf(.r, 1, .k), tolerance = 1e-9)
      expect_equal(as.vector(.o$grad[[1]][[1]]), .g(1, .k), tolerance = 1e-9)
    }
  })

  # six subjects on a steep absorption.  The first dose of the even subjects is at 3: the states are at rest (exactly 0)
  # before it, so liblsoda's steps grow far past the stability limit and these subjects need the check (steps transposed
  # as executed with h J_cc below -100)
  .nz <- 6L
  .pz <- c(tka = log(2000), tcl = 1, tv = 3, eka = 0.1, ecl = -0.05)
  .evz <- do.call(
    rbind,
    lapply(seq_len(.nz), function(i) {
      .d <- as.data.frame(
        et(amt = 320 * (1 + 0.01 * i), cmt = "depot", ii = 12, addl = 1, time = if (i %% 2 == 0) 3 else 0) |> et(.tm)
      )
      .d$id <- i
      .d
    })
  )
  .one <- function(i) .evz[.evz$id == i, names(.evz) != "id"]
  .zsets <- function(k) lapply(seq_len(k), function(s) lapply(seq_len(.nz), function(i) .cover(8)))
  .sdz <- function(k) lapply(seq_len(k), function(s) lapply(seq_len(.nz), function(i) matrix(rnorm(8), 8, 1)))

  test_that("the per-subject check with pair rows: the check changes neither the gradient nor the pair rows", {
    set.seed(5)
    .ps <- list(.zsets(2), .zsets(1))
    .sd <- list(.sdz(2), .sdz(1))
    .chk <- list(tan = .tan, par = 0:1)
    for (.tol in c(1e-3, 1e-4)) {
      .off <- .run(.ps, .evz, .pz, .tol, sd = .sd, seedCover = TRUE, check = FALSE)
      .on <- .run(.ps, .evz, .pz, .tol, sd = .sd, seedCover = TRUE, check = .chk)
      # the check ran on subjects that have steps transposed as executed and verified some of them
      .ran <- .on$info[, 3] > 0
      expect_true(any(.ran & .on$ok == 1L), label = paste("a verified subject with executed steps, tol", .tol))
      expect_true(all(.on$info[.ran & .on$ok == 1L, 6] <= .on$info[.ran & .on$ok == 1L, 7]))
      expect_equal(.on$info[, 8] == 1, .on$ok == 0L)
      .v <- .on$ok == 1L
      for (.p in 1:2) {
        for (.k in seq_along(.ps[[.p]])) {
          expect_equal(.on$grad[[.p]][[.k]][.v, ], .off$grad[[.p]][[.k]][.v, ])
          expect_equal(.on$pairK[[.p]][[.k]][.v, ], .off$pairK[[.p]][[.k]][.v, ])
          expect_true(all(is.na(.on$pairK[[.p]][[.k]][!.v, ])))
          expect_true(all(is.finite(.off$pairK[[.p]][[.k]])))
        }
      }
    }
  })

  test_that("pair rows on steps transposed as executed (stiff, loose tolerance) match forward second order", {
    set.seed(6)
    .ps <- list(.zsets(2))
    .r <- .run(.ps, .evz, .pz, 1e-4, check = FALSE)
    expect_true(sum(.r$info[, 3]) > 0)
    for (.i in seq_len(.nz)) {
      for (.k in 1:2) {
        .w <- .ref2(.ps[[1]][[.k]][[.i]], .one(.i), .pz, .tm)
        expect_equal(as.vector(.r$pairK[[1]][[.k]][.i, ]), .w, tolerance = 3e-2)
      }
    }
  })

  test_that("six subjects with different observations, with and without a subject that has none, on 1 and 4 threads", {
    set.seed(8)
    .tms <- list(.tm, c(1, 3, 12), numeric(0), c(0.25, 12, 30), c(2, 12, 12.5, 40), c(6))
    .e6 <- do.call(
      rbind,
      lapply(1:6, function(i) {
        .e <- et(amt = 100 * (1 + 0.1 * i), cmt = "depot", ii = 12, addl = 1)
        if (length(.tms[[i]])) {
          .e <- .e |> et(.tms[[i]])
        }
        .d <- as.data.frame(.e)
        .d$id <- i
        .d
      })
    )
    .nO <- lengths(.tms)
    .cs <- lapply(1:3, function(s) lapply(1:6, function(i) .cover(.nO[i])))
    .sd <- lapply(1:3, function(s) lapply(1:6, function(i) matrix(rnorm(.nO[i]), .nO[i], 1)))
    .r1 <- .run(list(.cs), .e6, .p, 1e-9, sd = list(.sd), seedCover = TRUE, cores = 1)
    .r4 <- .run(list(.cs), .e6, .p, 1e-9, sd = list(.sd), seedCover = TRUE, cores = 4)
    expect_identical(.r4$grad, .r1$grad)
    expect_identical(.r4$pairK, .r1$pairK)
    .have <- .nO > 0
    expect_true(all(.r1$ok[.have] == 1L))
    for (.i in which(.have)) {
      .o <- .run(
        list(lapply(1:3, function(s) .cs[[s]][.i])),
        .e6[.e6$id == .i, names(.e6) != "id"],
        .p,
        1e-9,
        sd = list(lapply(1:3, function(s) .sd[[s]][.i])),
        seedCover = TRUE
      )
      for (.k in 1:3) {
        expect_equal(.r1$pairK[[1]][[.k]][.i, ], .o$pairK[[1]][[.k]][1, ], tolerance = 1e-9)
        expect_equal(.r1$grad[[1]][[.k]][.i, ], .o$grad[[1]][[.k]][1, ], tolerance = 1e-9)
      }
    }
    # a subject with no observation has nothing to reverse: no pair row and no gradient
    .no <- which(!.have)
    for (.k in 1:3) {
      expect_true(all(is.na(.r1$pairK[[1]][[.k]][.no, ]) | .r1$pairK[[1]][[.k]][.no, ] == 0))
      expect_true(all(is.na(.r1$grad[[1]][[.k]][.no, ]) | .r1$grad[[1]][[.k]][.no, ] == 0))
    }
  })

  test_that("an output seed per set, unequal observation times, an observation at a dose time (jac = FALSE)", {
    set.seed(10)
    .t <- c(0.3, 1.7, 5, 12, 12.4, 19, 23.5)
    .e <- et(amt = 100, cmt = "depot", ii = 12, addl = 1) |> et(.t)
    .n <- length(.t)
    .cs <- lapply(1:3, function(s) .cover(.n))
    .sd <- lapply(1:3, function(s) matrix(rnorm(.n), .n, 1))
    .cs2 <- list(.cs[[3]], .cs[[1]])
    .sd2 <- list(.sd[[2]], .sd[[3]])
    .r <- .run(list(.cs, .cs2), .e, .p, 1e-11, sd = list(.sd, .sd2))
    .z <- as.data.frame(rxSolve(.m, .p, .e, method = "liblsoda", atol = 1e-11, rtol = 1e-11))
    expect_equal(nrow(.z), .n)
    .ev <- c(as.list(.p), as.list(.z))
    .g <- quote(log(1 + central^2) * exp(ecl))
    .gcc <- eval(D(D(.g, "central"), "central"), .ev)
    .gce <- eval(D(D(.g, "central"), "ecl"), .ev)
    .gee <- eval(D(D(.g, "ecl"), "ecl"), .ev)
    .want <- function(sd, cv) {
      c(
        sum(sd * .gcc * .z$s_central_eka^2),
        sum(sd * (.gcc * .z$s_central_eka * .z$s_central_ecl + .gce * .z$s_central_eka)),
        sum(sd * (.gcc * .z$s_central_ecl^2 + 2 * .gce * .z$s_central_ecl + .gee))
      ) +
        .ref2(cv, .e, .p, .t)
    }
    for (.k in 1:3) {
      expect_equal(.rowsOf(.r, 1, .k), .want(.sd[[.k]][, 1], .cs[[.k]]), tolerance = 1e-6)
    }
    for (.k in 1:2) {
      expect_equal(.rowsOf(.r, 2, .k), .want(.sd2[[.k]][, 1], .cs2[[.k]]), tolerance = 1e-6)
    }
  })

  test_that("per-observation interface, solve states the companion does not cover: covered rows intact, others NA", {
    .txt <- paste(
      "d/dt(depot) = -exp(lka+eka)*depot",
      "d/dt(central) = exp(lka+eka)*depot - exp(lcl-lv)*central",
      sep = "\n"
    )
    .cs <- c("eka", "lcl", "lv")
    .pp <- c(lka = log(2), lcl = log(3), lv = log(30), eka = 0.1)
    .e <- et(amt = 100, cmt = "depot", ii = 12, addl = 1) |> et(.tm)
    .f <- as.data.frame(rxSolve(
      rxode2(.txt, calcSens = .cs),
      .pp,
      .e,
      method = "dop853",
      atol = 1e-12,
      rtol = 1e-12,
      atolSens = 1e-12,
      rtolSens = 1e-12
    ))
    .xc <- .rxAdjointExpand(.txt, .cs)
    .jc <- .xc$jacComp
    .h <- .jc$h2
    .reg <- function(m) {
      .Call(
        `_rxode2_rxAdjJacSetModel`,
        rxModelVars(m)$trans,
        length(rxModelVars(m)$state),
        as.integer(.jc$row),
        as.integer(.jc$col),
        PACKAGE = "rxode2"
      )
      .Call(
        `_rxode2_rxAdjJac2SetModel`,
        as.integer(.jc$val),
        if (length(.h$row)) as.integer(rbind(.h$row, .h$u, .h$r, .h$val)) else integer(0),
        as.integer(c(if (length(.h$nb)) c(.h$nb, .h$nh, .h$nOut) else c(0L, 0L, 0L), any(.h$dep))),
        PACKAGE = "rxode2"
      )
    }
    for (.naux in c(0L, 3L)) {
      .t2 <- paste0(
        .txt,
        if (.naux) {
          paste0("\n", paste0("d/dt(aux", 1:.naux, ") = -", 0.1 * (1:.naux), "*aux", 1:.naux, collapse = "\n"))
        } else {
          ""
        }
      )
      .x2 <- .rxAdjointExpand(.t2, .cs)
      .m2 <- rxode2(.x2$text)
      .reg(.rxAdjointVjpModel(.m2, .jc$text))
      .s <- tryCatch(
        as.data.frame(rxSolve(.m2, .pp, .e, method = "liblsodaadj", atol = 1e-10, rtol = 1e-10)),
        finally = .Call(`_rxode2_rxAdjJacSetModel`, NULL, 0L, integer(0), integer(0), PACKAGE = "rxode2")
      )
      for (.st in c("depot", "central")) {
        for (.p in .cs) {
          .n <- sprintf("rx__sens_%s_BY_%s__", .st, .p)
          .sc <- max(abs(.f[[.n]]), 1e-12)
          expect_lt(max(abs(.s[[.n]] - .f[[.n]])) / .sc, 1e-6, label = paste(.n, "with", .naux, "trailing states"))
        }
      }
      for (.a in seq_len(.naux)) {
        for (.p in .cs) {
          expect_true(all(is.na(.s[[sprintf("rx__sens_aux%d_BY_%s__", .a, .p)]])))
        }
      }
    }
  })
})
