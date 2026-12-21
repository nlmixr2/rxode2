rxTest({
  # Pair rows of steady-state doses with parameters in the layout, or in classic EVID form
  # (the model, the solves and the reference: helper-adjoint-pairs.R)
  .harness <- .adjPairsHarness()
  list2env(as.list(.harness, all.names = TRUE), environment())

  test_that("an ss = 2 dose with parameters in the layout (np > 0): gradient and pair rows", {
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
    expect_equal(as.vector(.r$pairK[[1]][[1]]), .xPairs(.cv[, 1:2], .evS), tolerance = 1e-8)
    # an ss = 1 dose on the same layout has both
    .ev1 <- et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(c(1, 4, 8, 12))
    .r1 <- .go(.ev1)
    expect_equal(as.vector(.r1$grad[[1]][[1]]), .fd(.ev1), tolerance = 1e-7)
    expect_true(all(is.finite(.r1$pairK[[1]][[1]])))
    # the same data with no parameter in the layout (np = 0) has its rows
    .r0 <- .run(.mk(), .p3[1, ], .evS)
    .expectPairs(.r0)
    # also with a bioavailability that reads a direction
    .Mf <- .mk("f(depot) = exp(0.5*eka - 0.3*ecl*ecl)")
    .expectPairs(.run(.Mf, .p3[1, ], .evS))
  })

  test_that("a multiply record with parameters in the layout (np > 0): gradient and pair rows", {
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
      expect_equal(as.vector(.chk(.evD)$pairK[[1]][[1]]), .xPairs(.cv[, 1:2], .evD, .Fd), tolerance = 1e-8)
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
      expect_equal(as.vector(.chk(.evS)$pairK[[1]][[1]]), .xPairs(.cv[, 1:2], .evS, .Fd), tolerance = 1e-8)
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
    # a lag time that reads a direction moves the record
    .Md <- .mk("alag(depot) = exp(-0.7 + 0.4*eka - 0.2*ecl + 0.1*eka*ecl)")
    .expectPairs(.run(.Md, .p3[1, ], .d110))
    # (the forward third order of an ss = 2 record is not that of its second: differences)
    .expectPairs(.run(.Md, .p3[1, ], .d120, fd = TRUE), 1e-7)
    .expectPairs(.run(.Md, .p3[1, ], .d120, fd = TRUE, method = "dop853s"), 1e-7)
    # a modeled rate and duration
    for (.k in list(c("rate", 90000, "30*exp(0.2*eka)"), c("dur", 80000, "2.5*exp(0.2*ecl)"))) {
      .Mm <- .mk(c("alag(central) = exp(-0.7 + 0.4*eka - 0.2*ecl)", sprintf("%s(central) = %s", .k[1], .k[3])))
      .w <- as.numeric(.k[2])
      for (.s in c(10, 20)) {
        .e <- .cl(rbind(.rec(101, 40, ii = 0), .rec(.w + 200 + .s, 80, 3, 7), .rec(.w - 20000 + 201, 80, 3, 0)))
        .expectPairs(.run(.Mm, .p3[1, ], .e, fd = TRUE), 1e-7)
        .expectPairs(.run(.Mm, .p3[1, ], .e, fd = TRUE, method = "dop853s"), 1e-7)
      }
    }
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
