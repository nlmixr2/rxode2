rxTest({
  # the model, the solves and the reference: helper-adjoint-pairs.R (its functions read the model from .harness)
  .harness <- .adjPairsHarness()
  list2env(as.list(.harness, all.names = TRUE), environment())

  test_that("steady-state doses (ss = 1 bolus, infusion, continuous infusion): the period's pair quadrature", {
    .M <- .mk()
    .obs <- list(c(0.5, 1, 2, 4, 6, 8, 12, 16), c(0, 0.25, 2, 4, 5, 9, 12, 14), c(1, 3, 4, 7, 10, 13, 20))
    .mkEvO <- function(dose) .mkEv(dose, .obs) # (subject 2 also observed at 0)
    # bolus at the window start, with later doses (addl); subject 2 observes at the dose time
    .evB <- .mkEvO(function(.i) et(amt = 100, cmt = "depot", ii = c(12, 8, 24)[.i], ss = 1, addl = c(1, 2, 0)[.i]))
    .rB <- .run(.M, .p3, .evB)
    .expectPairs(.rB)
    .rB4 <- .run(.M, .p3, .evB, cores = 4L)
    expect_identical(.rB4$pair, .rB$pair)
    # a steady-state dose after a first dose (between observations: the state is replaced there)
    .evI <- .mkEvO(function(.i) {
      et(amt = 50, cmt = "depot") |> et(time = c(3, 4.5, 7)[.i], amt = 100, cmt = "depot", ii = 12, ss = 1)
    })
    .expectPairs(.run(.M, .p3, .evI))
    # infusion with a duration shorter than ii, into the central compartment
    .evF <- .mkEvO(function(.i) et(amt = 100, rate = c(50, 25, 100)[.i], cmt = "central", ii = 12, ss = 1))
    .expectPairs(.run(.M, .p3, .evF))
    # continuous infusion (amt = 0, rate > 0)
    .evC <- .mkEvO(function(.i) et(amt = 0, rate = c(10, 5, 20)[.i], cmt = "central", ss = 1))
    .expectPairs(.run(.M, .p3, .evC))
    # a steady-state dose at the last observation's time
    .evL <- .mkEvO(function(.i) {
      et(amt = 50, cmt = "depot") |> et(time = c(16, 14, 20)[.i], amt = 100, cmt = "depot", ii = 12, ss = 1)
    })
    .expectPairs(.run(.M, .p3, .evL))
    # several steady states in one subject, each with its own regimen: bolus, then infusion, then continuous
    .evM <- .mkEvO(function(.i) {
      et(amt = 100, cmt = "depot", ii = 12, ss = 1) |>
        et(time = c(5, 6, 8)[.i], amt = 60, rate = 30, cmt = "central", ii = 8, ss = 1) |>
        et(time = c(11, 10, 15)[.i], amt = 0, rate = 7, cmt = "central", ss = 1)
    })
    .rM <- .run(.M, .p3, .evM)
    .expectPairs(.rM)
    expect_identical(.run(.M, .p3, .evM, cores = 4L)$pair, .rM$pair)
  })

  test_that("steady-state doses into a lagged compartment: the period from the state before the dose lands", {
    # an infusion into the lagged compartment: it runs on [lag, lag + dur) of the period (and wraps past ii)
    .Mc <- .mk("alag(central) = 0.8")
    .evF <- .mkEv(function(.i) et(amt = 100, rate = c(50, 25, 100)[.i], cmt = "central", ii = 12, ss = 1))
    .rF <- suppressWarnings(.run(.Mc, .p3, .evF))
    .expectPairs(.rF)
    expect_identical(suppressWarnings(.run(.Mc, .p3, .evF, cores = 4L))$pair, .rF$pair)
    .expectPairs(suppressWarnings(.run(
      .Mc,
      .p3,
      .mkEv(function(.i) et(amt = 115, rate = 10, cmt = "central", ii = 12, ss = 1))
    )))
    .expectPairs(suppressWarnings(.run(
      .Mc,
      .p3,
      .mkEv(function(.i) {
        et(amt = 50, cmt = "depot") |>
          et(time = c(3, 4.5, 7)[.i], amt = 100, rate = 40, cmt = "central", ii = 12, ss = 1)
      })
    )))
    .expectPairs(suppressWarnings(.run(
      .Mc,
      .p3,
      .mkEv(function(.i) et(amt = 0, rate = c(10, 5, 20)[.i], cmt = "central", ss = 1))
    )))
    # a bolus into the lagged compartment: flow lag, the dose, flow ii - lag
    .Md <- .mk("alag(depot) = 0.5")
    .expectPairs(suppressWarnings(.run(
      .Md,
      .p3,
      .mkEv(function(.i) {
        et(amt = 100, cmt = "depot", ii = c(12, 8, 24)[.i], ss = 1, addl = c(1, 2, 0)[.i])
      })
    )))
    .expectPairs(suppressWarnings(.run(
      .Md,
      .p3,
      .mkEv(function(.i) {
        et(amt = 50, cmt = "depot") |> et(time = c(3, 4.5, 7)[.i], amt = 100, cmt = "depot", ii = 12, ss = 1)
      })
    )))
    .expectPairs(suppressWarnings(.run(
      .Md,
      .p3,
      .mkEv(function(.i) et(amt = 100, rate = 50, cmt = "depot", ii = 12, ss = 1))
    )))
  })

  test_that("ss = 2 doses: the added regimen's own steady state", {
    .M <- .mk()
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

  test_that("a multiply record with parameters in the layout (np > 0): the first-order gradient is exact, pair rows formed", {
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
      expect_true(all(is.finite(.chk(.evD)$pairK[[1]][[1]])))
      # seeds on the depot's tangents: its jump's first-order terms are not formed, and its rows need the second-order
      # tangents this layout does not carry, so NA rather than a wrong number
      .rS <- .go(.evD, matrix(rnorm(24), 4, 6))
      expect_true(all(is.na(.rS$grad[[1]][[1]])))
      expect_true(all(is.na(.rS$pairK[[1]][[1]])))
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

  test_that("a multiply record with parameters in the layout (np > 0): the pair rows agree with the forward sensitivities (#2963)", {
    # z = (x, S) or (x, S, T) as plain states: T, the tangents of S, are what a seed on S needs.  No event sensitivity
    # reaches a plain state, so the records' jumps of S and T are records of their own (numbers at this parameter set)
    .p <- .p3[1, ]
    .z1 <- c(.st, as.vector(outer(.st, .eta, function(.x, .l) paste("rx_as", .x, .l, sep = "_"))))
    .z2 <- c(.z1, as.vector(outer(.z1[-seq_along(.st)], .eta, paste, sep = "_")))
    # tan(z state) along an eta: the state's name, or NA past `z`
    .tn <- function(.v, .d, z) {
      .t <- paste0(if (.v %in% .st) "rx_as_", .v, "_", .d)
      if (.t %in% z) .t else NA_character_
    }
    .text2 <- function(.F) {
      .l <- strsplit(.zText(.F), "\n", fixed = TRUE)[[1]]
      .rhs <- stats::setNames(sub("^[^=]*= ", "", .l[startsWith(.l, "d/dt")]), .z1)
      .t <- unlist(lapply(.eta, function(.d) {
        vapply(
          .z1[-seq_along(.st)],
          function(.v) {
            .e <- parse(text = .rhs[[.v]])[[1]]
            .r <- .dp(D(.e, .d))
            for (.j in intersect(all.vars(.e), .z1)) {
              .r <- sprintf("%s + (%s)*%s", .r, .dp(D(.e, .j)), .tn(.j, .d, .z2))
            }
            sprintf("d/dt(%s) = %s", .tn(.v, .d, .z2), .r)
          },
          ""
        )
      }))
      paste(c(.l[!startsWith(.l, "f(")], .t, .F), collapse = "\n")
    }
    .obs <- c(1, 2, 4, 8, 12)
    .rows <- function(time, evid, amt, cmt) data.frame(time = time, evid = evid, amt = amt, cmt = cmt)
    # the records `d` with those of the tangents after each: `M$fw` gives x and S before a multiply
    .jumps <- function(M, .F, d, z) {
      .fe <- lapply(stats::setNames(.st, .st), function(.c) {
        .w <- grep(paste0("^f\\(", .c, "\\)"), .F, value = TRUE)
        parse(text = if (length(.w)) sub("^[^=]*= ", "", .w) else "1")[[1]]
      })
      do.call(
        rbind,
        lapply(seq_len(nrow(d)), function(.i) {
          .c <- d$cmt[.i]
          .v <- function(...) {
            .e <- .fe[[.c]]
            for (.w in c(...)) {
              .e <- D(.e, .w)
            }
            d$amt[.i] * eval(.e, .p)
          }
          .mul <- d$evid[.i] == 6
          .x <- if (.mul) {
            .s <- as.data.frame(rxSolve(
              M$fw,
              .p,
              rbind(d[seq_len(.i - 1L), ], .rows(d$time[.i], 0, 0, "central")),
              method = "liblsoda",
              atol = 1e-13,
              rtol = 1e-13,
              atolSens = 1e-13,
              rtolSens = 1e-13
            ))
            .s[nrow(.s), ]
          }
          # a multiply: S+ = m S + m_l X, T+ = m T + m_l S_d + m_d S_l + m_ld X; a bolus: S+ = S + b_l, T+ = T + b_ld
          .one <- function(.n, .add) {
            if (is.na(.n)) {
              return(NULL)
            }
            rbind(if (.mul) .rows(d$time[.i], 6, .v(), .n), .rows(d$time[.i], 1, .add, .n))
          }
          .X <- if (.mul) .x[[.c]] else 1
          .S <- function(.l) if (.mul) .x[[.sn(.c, .l)]] else 0
          .r <- d[.i, ]
          for (.l in .eta) {
            .r <- rbind(.r, .one(.tn(.c, .l, z), .v(.l) * .X))
            for (.d in .eta) {
              .r <- rbind(
                .r,
                .one(.tn(.tn(.c, .l, z), .d, z), .v(.l, .d) * .X + .v(.l) * .S(.d) + .v(.d) * .S(.l))
              )
            }
          }
          .r
        })
      )
    }
    .go <- function(M, .F, z, d, on) {
      .x <- .rxAdjointExpand(
        if (length(z) > length(.z1)) .text2(.F) else .zText(.F),
        "tka",
        slots = FALSE,
        jac = FALSE,
        hvp = .eta,
        outputs = c(o1 = "central"),
        hess = TRUE
      )
      expect_identical(.x$np, 1L)
      expect_identical(.x$st, z)
      .mx <- rxode2(.x$text)
      .jac <- c(list(model = .rxAdjointVjpModel(.mx, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
      .tan <- t(vapply(
        .eta,
        function(.d) match(vapply(z, .tn, "", .d = .d, z = z), z, nomatch = 0L) - 1L,
        integer(length(z))
      ))
      lapply(d, function(.d) {
        .ev <- .jumps(M, .F, .d, z)
        .ev <- rbind(.ev, .rows(.obs, 0, 0, "central"))
        .ev <- .ev[order(.ev$time, .ev$evid == 0), ]
        lapply(on, function(.on) {
          .cv <- withr::with_seed(5, matrix(rnorm(length(.obs) * length(z)), length(.obs)))
          .cv[, !(z %in% .on)] <- 0
          .r <- .rxAdjointSeeded(
            .mx,
            .p,
            .ev,
            NULL,
            1L,
            method = "liblsodaadj",
            atol = 1e-11,
            rtol = 1e-11,
            passes = list(list(.cv)),
            jac = .jac,
            pairs = list(
              tan = .tan,
              par = seq_along(.eta) - 1L,
              all = TRUE,
              outSeed = list(list(matrix(0, length(.obs), 1)))
            )
          )
          .s <- as.data.frame(rxSolve(
            M$fw3,
            .p,
            {
              .e <- rbind(.d, .rows(.obs, 0, 0, "central"))
              .e[order(.e$time, .e$evid == 0), ]
            },
            method = "liblsoda",
            atol = 1e-13,
            rtol = 1e-13,
            atolSens = 1e-13,
            rtolSens = 1e-13
          ))
          .ref <- vapply(
            list(c(1L, 1L), c(1L, 2L), c(2L, 2L)),
            function(.ab) {
              sum(vapply(
                seq_along(.z1),
                function(.c) sum(.cv[, .c] * .s[[.d2(.c, .eta[.ab[1]], .eta[.ab[2]])]]),
                0
              ))
            },
            0
          )
          # the gradient: finite differences over tka of the forward sensitivities
          .f <- function(h) {
            .q <- .p
            .q$tka <- .q$tka + h
            .e <- rbind(.d, .rows(.obs, 0, 0, "central"))
            .s <- as.data.frame(rxSolve(
              M$fw,
              .q,
              .e[order(.e$time, .e$evid == 0), ],
              method = "liblsoda",
              atol = 1e-13,
              rtol = 1e-13,
              atolSens = 1e-13,
              rtolSens = 1e-13
            ))
            sum(.cv[, seq_along(.z1)] * as.matrix(.s[, M$zn]))
          }
          .fd <- function(h) (.f(h) - .f(-h)) / (2 * h)
          list(
            grad = as.vector(.r$grad[[1]][[1]]),
            fd = (4 * .fd(5e-4) - .fd(1e-3)) / 3,
            pair = list(matrix(.r$pairK[[1]][[1]], 1)),
            ref = list(matrix(.ref, 1))
          )
        })
      })
    }
    .d1 <- .rows(c(0, 2), c(1, 6), c(100, 0.5), "depot")
    .d <- list(
      .d1,
      # two multiplies, the second with a dose at its time; one on each compartment
      .rows(c(0, 0.5, 3, 3), c(1, 6, 6, 1), c(100, 0.7, 0.5, 40), "depot"),
      .rows(c(0, 0.5, 3), c(1, 6, 6), c(100, 0.7, 0.6), c("depot", "depot", "central")),
      # at the last observation
      .rows(c(0, 12), c(1, 6), c(100, 0.5), c("depot", "central"))
    )
    .Fs <- list(
      "f(depot) = exp(0.5*eka - 0.3*ecl + 0.1*eka*ecl)",
      c("f(depot) = exp(0.5*eka - 0.3*ecl + 0.4*tka*eka)", "f(central) = exp(0.2*ecl + 0.1*eka*ecl)")
    )
    .ok <- function(.r) {
      .expectPairs(.r)
      expect_equal(.r$grad, .r$fd, tolerance = 1e-7)
    }
    .none <- function(.r) {
      expect_true(is.na(.r$grad))
      expect_true(all(is.na(.r$pair[[1]])))
    }
    # F reads the directions alone: seeds on the model states, on either layout, and on their tangents too
    .M <- .mk(.Fs[[1]])
    for (.r in .go(.M, .Fs[[1]], .z1, .d, list(.st))) {
      .ok(.r[[1]])
    }
    for (.r in .go(.M, .Fs[[1]], .z2, .d, list(.st, .z1))) {
      .ok(.r[[1]])
      .ok(.r[[2]])
    }
    # F reads the parameter as well: the tangents' first-order terms are not formed, so only seeds on the model states
    .M <- .mk(.Fs[[2]])
    for (.r in .go(.M, .Fs[[2]], .z1, .d, list(.st))) {
      .ok(.r[[1]])
    }
    .r <- .go(.M, .Fs[[2]], .z2, list(.d1), list(.z1, "rx_as_depot_eka_ecl"))[[1]]
    .none(.r[[1]])
    .none(.r[[2]]) # (a seed on a second-order tangent of the multiplied compartment)
  })

  test_that("a multiply record together with a modeled rate, duration or bioavailability of the infusions: rows formed; a lag time on its compartment: NA", {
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
    # the lag time of the record's own compartment moves the record: its second-order terms are not formed
    expect_true(all(is.na(.run(.Ml, .p3[1, ], .evM("central", rate = 40))$pair[[1]])))
    expect_true(all(is.na(.run(.Mld, .p3[1, ], .evM("depot", rate = 40))$pair[[1]])))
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
