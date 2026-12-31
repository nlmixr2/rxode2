rxTest({
  # the model, the solves and the reference: helper-adjoint-pairs.R (its functions read the model from .harness)
  .harness <- .adjPairsHarness()
  list2env(as.list(.harness, all.names = TRUE), environment())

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
    paste(c(.l[!grepl("^(f|alag)\\(", .l)], .t, .F), collapse = "\n")
  }
  .obs <- c(1, 2, 4, 8, 12)
  .rows <- function(time, evid, amt, cmt) data.frame(time = time, evid = evid, amt = amt, cmt = cmt)
  .withObs <- function(d) {
    .e <- rbind(d, .rows(.obs, 0, 0, "central"))
    .e[order(.e$time, .e$evid == 0), ]
  }
  .fwd <- function(m, p, ev) {
    .tol <- list(atol = 1e-13, rtol = 1e-13, atolSens = 1e-13, rtolSens = 1e-13)
    as.data.frame(do.call(rxSolve, c(list(m, p, ev, method = "liblsoda"), .tol)))
  }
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
          d$amt[.i] * eval(Reduce(D, c(...), .e), .p)
        }
        .mul <- d$evid[.i] == 6
        .x <- if (.mul) {
          .s <- .fwd(M$fw, .p, rbind(d[seq_len(.i - 1L), ], .rows(d$time[.i], 0, 0, "central")))
          .s[nrow(.s), ]
        }
        # a multiply: S+ = m S + m_l X, T+ = m T + m_l S_d + m_d S_l + m_ld X; a bolus: S+ = S + b_l, T+ = T + b_ld
        .one <- function(.n, .add) {
          .r <- rbind(if (.mul) .rows(d$time[.i], 6, .v(), .n), .rows(d$time[.i], 1, .add, .n))
          if (!is.na(.n)) .r
        }
        .X <- if (.mul) .x[[.c]] else 1
        .S <- function(.l) if (.mul) .x[[.sn(.c, .l)]] else 0
        .r <- d[.i, ]
        for (.l in .eta) {
          .r <- rbind(.r, .one(.tn(.c, .l, z), .v(.l) * .X))
          for (.d in .eta) {
            .a <- .v(.l, .d) * .X + .v(.l) * .S(.d) + .v(.d) * .S(.l)
            .r <- rbind(.r, .one(.tn(.tn(.c, .l, z), .d, z), .a))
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
      .ev <- .withObs(.jumps(M, .F, .d, z))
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
        .s <- .fwd(M$fw3, .p, .withObs(.d))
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
          .s <- .fwd(M$fw, .q, .withObs(.d))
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
  .ok <- function(.r) {
    .expectPairs(.r)
    expect_equal(.r$grad, .r$fd, tolerance = 1e-7)
  }
  .none <- function(.r) {
    expect_true(is.na(.r$grad))
    expect_true(all(is.na(.r$pair[[1]])))
  }

  test_that("a multiply record with parameters in the layout (np > 0): pair rows and gradient (#2963)", {
    # F reads the directions alone: seeds on the model states, on either layout, and on their tangents too
    .F <- "f(depot) = exp(0.5*eka - 0.3*ecl + 0.1*eka*ecl)"
    .M <- .mk(.F)
    lapply(.go(.M, .F, .z1, .d, list(.st)), function(.r) .ok(.r[[1]]))
    for (.r in unlist(.go(.M, .F, .z2, .d, list(.st, .z1)), recursive = FALSE)) {
      .ok(.r)
    }
  })

  test_that("a multiply record whose F reads a direction and a parameter of the layout (#2963)", {
    # (the tangents' first-order terms are not formed, so only seeds on the model states)
    .F <- c("f(depot) = exp(0.5*eka - 0.3*ecl + 0.4*tka*eka)", "f(central) = exp(0.2*ecl + 0.1*eka*ecl)")
    .M <- .mk(.F)
    lapply(.go(.M, .F, .z1, .d, list(.st)), function(.r) .ok(.r[[1]]))
    .r <- .go(.M, .F, .z2, list(.d1), list(.z1, "rx_as_depot_eka_ecl"))[[1]]
    .none(.r[[1]])
    .none(.r[[2]]) # (a seed on a second-order tangent of the multiplied compartment)
    # two multiplies at one time: the boluses of the first one's jump of the tangents sort after both
    .r <- .go(.M, .F, .z1, list(.rows(c(0, 2, 2), c(1, 6, 6), c(100, 0.5, 0.7), "depot")), list(.st))[[1]][[1]]
    expect_true(all(is.na(.r$pair[[1]])))
    # the same for a lag time that reads the parameter, on any compartment
    .F <- c("f(depot) = exp(0.5*eka - 0.3*ecl)", "alag(central) = 0.2*exp(tka)")
    .r <- .go(.mk(.F), .F, .z2, list(.d1), list(.st, .z1))[[1]]
    expect_true(is.finite(.r[[1]]$grad))
    .none(.r[[2]])
  })

  test_that("the gradient of a record before one that has no pair rows", {
    .F <- "f(depot) = exp(0.5*eka)"
    # (the pair rows end at the two multiplies at 5; both feed the costates of the model states)
    .d2 <- .rows(c(0, 2, 5, 5), c(1, 6, 6, 6), c(100, 0.5, 0.7, 0.6), "depot")
    .r <- .go(.mk(.F), .F, .z2, list(.d2), list(.z1, "rx_as_depot_eka_ecl"))[[1]]
    expect_true(all(is.na(.r[[1]]$pair[[1]])))
    expect_equal(.r[[1]]$grad, .r[[1]]$fd, tolerance = 1e-5)
    # a costate on a second-order tangent: what it gives the others is not formed
    .none(.r[[2]])
  })

  test_that("a set without a pair row leaves the others theirs (every state a base state)", {
    .F <- "f(depot) = exp(0.5*eka)"
    .M <- .mk(.F)
    .mx <- rxode2(.text2(.F))
    .x <- .rxAdjointExpand(
      .text2(.F),
      character(0),
      slots = FALSE,
      jac = FALSE,
      hvp = .eta,
      outputs = c(o1 = "central"),
      hess = TRUE
    )
    .jac <- c(list(model = .rxAdjointVjpModel(.mx, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
    .tan <- t(vapply(
      .eta,
      function(.d) match(vapply(.z2, .tn, "", .d = .d, z = .z2), .z2, nomatch = 0L) - 1L,
      integer(length(.z2))
    ))
    .one <- function(.s) list(outer(rep(1, length(.obs)), as.numeric(.z2 == .s)))
    .a <- .one("rx_as_depot_eka_ecl")
    .b <- .one("central")
    .s <- .fwd(.M$fw, .p, .withObs(.d1))
    .ref <- vapply(
      list(c("eka", "eka"), c("eka", "ecl"), c("ecl", "ecl")),
      function(.ab) sum(.s[[.sn("central", .ab[1], .ab[2])]]),
      0
    )
    for (.m in c("liblsodaadj", "dop853s")) {
      .pair <- function(passes) {
        suppressWarnings(.rxAdjointSeeded(
          .mx,
          .p,
          .withObs(.jumps(.M, .F, .d1, .z2)),
          NULL,
          0L,
          method = .m,
          atol = 1e-11,
          rtol = 1e-11,
          passes = passes,
          jac = .jac,
          pairs = list(
            tan = .tan,
            par = seq_along(.eta) - 1L,
            all = TRUE,
            outSeed = lapply(passes, lapply, function(.q) list(matrix(0, length(.obs), 1)))
          ),
          allBase = TRUE
        ))$pairK
      }
      .r <- .pair(list(list(.a, .b)))[[1]]
      expect_true(all(is.na(.r[[1]])))
      expect_equal(as.vector(.r[[2]]), .ref, tolerance = 1e-7)
      expect_equal(as.vector(.pair(list(list(.a), list(.b)))[[2]][[1]]), .ref, tolerance = 1e-7)
    }
  })
})
