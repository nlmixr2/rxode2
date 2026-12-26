rxTest({
  .rxAdjDoseRow <- utils::getFromNamespace(".rxAdjDoseRow", "rxode2")
  .rxAdjointGate <- utils::getFromNamespace(".rxAdjointGate", "rxode2")
  # companion-only expansions (liblsodaadj): the dose / initial-condition blocks and the output gradients are
  # rows of the Jacobian companion, not lhs of the model
  .txt <- paste(
    "param(tka, tcl, tv, tf, tlag, tb)",
    "d/dt(depot) = -exp(tka)*depot",
    "d/dt(central) = exp(tka)*depot - exp(tcl - tv)*central*(1 + central/(50 + central))",
    "f(depot) = 1/(1 + exp(-tf))",
    "alag(depot) = exp(tlag)",
    "central(0) = exp(tb)",
    sep = "\n"
  )
  .cs <- c("tka", "tcl", "tv", "tf", "tlag", "tb")
  .p <- c(tka = 0.3, tcl = 1, tv = 3, tf = 0.4, tlag = -1, tb = 0.5)
  .jac <- function(m, x) c(list(model = .rxAdjointVjpModel(m, x$jacComp$text)), x$jacComp[c("row", "col", "val", "h2")])

  test_that("a parameter name with a dot, in an expansion with second derivatives", {
    .base <- "d/dt(a) = -exp(tXk)*a - vm*a/(3 + a)\nf(a) = exp(tXf)\nalag(a) = exp(tXl)"
    .dot <- function(x) gsub("tX", "t.", x, fixed = TRUE)
    .one <- function(txt, cs, ...) {
      .x <- .rxAdjointExpand(rxode2(txt), cs, slots = FALSE, hvp = cs[c(1, 3, 4)], ...)
      c(.x$text, .x$vjpText, .x$jacComp$text)
    }
    .cs <- c("tXk", "vm", "tXf", "tXl")
    for (.a in list(list(vjp = TRUE), list(jac = FALSE))) {
      expect_equal(do.call(.one, c(list(.dot(.base), .dot(.cs)), .a)), .dot(do.call(.one, c(list(.base, .cs), .a))))
    }
  })

  test_that("a companion-only expansion has one adjoint lhs and its dose blocks as companion rows", {
    .x <- .rxAdjointExpand(.txt, .cs, slots = FALSE, jac = FALSE, outputs1 = c("central/exp(tv)", "log(1 + central^2)"))
    .l <- strsplit(.x$text, "\n", fixed = TRUE)[[1]]
    # f (1), alag (2) and the initial condition (8)
    expect_equal(grep("^rx__adj", .l, value = TRUE), "rx__adjVjp_6_11__=0")
    expect_equal(.x$spMask, 11L)
    expect_equal(c(.x$dfOff, .x$dlagOff, .x$drateOff, .x$dx0Off), rep(-1L, 4))
    .h <- .x$jacComp$h2
    .d <- .h$row >= .rxAdjDoseRow
    expect_equal(.h$row[.d] - .rxAdjDoseRow, c(0L, 1L, 3L))
    expect_equal(.h$u[.d], c(0L, 0L, 1L))
    expect_equal(.h$r[.d] - 2L, c(3L, 4L, 5L))
    # the dose rows' states precede the output gradients', which sit in the if block
    expect_true(all(.h$val[.d] < min(.h$val[!.d])))
    .g <- grep("^if \\(rx__h2_[0-9]+__>0\\.5\\) \\{$", .x$jacComp$text)
    expect_length(.g, 1L)
    expect_equal(.x$jacComp$text[.g], sprintf("if (rx__h2_%d__>0.5) {", min(.h$val[!.d])))
    expect_equal(.h$nOutAll, 2L)
    # the compiled companion keeps the block and its states
    .m <- rxode2(.x$text)
    .c <- .rxAdjointVjpModel(.m, .x$jacComp$text)
    expect_equal(length(rxModelVars(.c)$state), 2L + max(.x$jacComp$val) + 1L + max(.h$val) + 1L)
    expect_true(grepl("if (rx__h2_", rxNorm(.c), fixed = TRUE))
    # without dose rows every second-table state is on request
    .x0 <- .rxAdjointExpand("d/dt(y) = -k*y", "k", slots = FALSE, jac = FALSE, outputs1 = "y*k")
    expect_equal(tail(.x0$jacComp$text, 4), c("if (rx__h2_0__>0.5) {", "d/dt(rx__h2_0__)=k", "d/dt(rx__h2_1__)=y", "}"))
    expect_equal(grep("^rx__adj", strsplit(.x0$text, "\n", fixed = TRUE)[[1]], value = TRUE), "rx__adjVjp_1_0__=0")
    # the dense expansion (other engines) keeps its lhs blocks
    .xd <- .rxAdjointExpand(.txt, .cs, slots = FALSE)
    expect_equal(.xd$spMask, 0L)
    expect_true(all(c(.xd$dfOff, .xd$dlagOff, .xd$dx0Off) >= 0L))
    # a method without the companion route refuses the marker
    expect_error(rxSolve(.m, .p, et(amt = 100, cmt = "depot") |> et(1), method = "dop853s"))
  })

  test_that("liblsodaadj reads the dose blocks from the companion: same gradient as the dense expansion", {
    .ev <- et(amt = 100, cmt = "depot", ii = 12, addl = 1) |>
      et(amt = 50, cmt = "depot", time = 30, rate = 10) |>
      et(c(0.5, 1, 2, 4, 8, 12.5, 16, 24, 31, 36, 40))
    set.seed(7)
    .cv <- lapply(1:2, function(k) matrix(rnorm(22), 11, 2))
    .xd <- .rxAdjointExpand(.txt, .cs, slots = FALSE)
    .md <- rxode2(.xd$text)
    .rd <- .rxAdjointSeeded(
      .md,
      .p,
      .ev,
      NULL,
      .xd$np,
      method = "liblsodaadj",
      atol = 1e-9,
      rtol = 1e-9,
      passes = list(.cv)
    )
    .x <- .rxAdjointExpand(.txt, .cs, slots = FALSE, jac = FALSE)
    .m <- rxode2(.x$text)
    .r <- .rxAdjointSeeded(
      .m,
      .p,
      .ev,
      NULL,
      .x$np,
      method = "liblsodaadj",
      atol = 1e-9,
      rtol = 1e-9,
      passes = list(.cv),
      jac = .jac(.m, .x)
    )
    .gd <- do.call(rbind, .rd$grad[[1]])
    .g <- do.call(rbind, .r$grad[[1]])
    expect_true(all(is.finite(.g)))
    # every parameter moves the gradient (bioavailability, lag and initial condition included)
    expect_true(all(colSums(abs(.g)) > 0))
    expect_equal(.g, .gd, tolerance = 1e-9)
  })

  test_that("steady-state doses run on the companion (no dense Jacobian lhs)", {
    set.seed(9)
    .cv <- list(matrix(rnorm(12), 6, 2))
    .plain <- rxode2(.txt)
    .xd <- .rxAdjointExpand(.txt, .cs, slots = FALSE)
    .md <- rxode2(.xd$text)
    .x <- .rxAdjointExpand(.txt, .cs, slots = FALSE, jac = FALSE)
    .m <- rxode2(.x$text)
    for (.ev in list(
      et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(c(0.5, 1, 2, 4, 8, 11)),
      et(amt = 100, cmt = "central", ii = 12, ss = 1, rate = 20) |> et(c(0.5, 1, 2, 4, 8, 11)),
      et(amt = 0, cmt = "central", ss = 1, rate = 5) |> et(c(0.5, 1, 2, 4, 8, 11))
    )) {
      .rd <- .rxAdjointSeeded(
        .md,
        .p,
        .ev,
        NULL,
        .xd$np,
        method = "liblsodaadj",
        atol = 1e-9,
        rtol = 1e-9,
        passes = list(.cv)
      )
      .r <- .rxAdjointSeeded(
        .m,
        .p,
        .ev,
        NULL,
        .x$np,
        method = "liblsodaadj",
        atol = 1e-9,
        rtol = 1e-9,
        passes = list(.cv),
        jac = .jac(.m, .x)
      )
      expect_true(all(is.finite(.r$grad[[1]][[1]])))
      expect_equal(.r$grad[[1]][[1]], .rd$grad[[1]][[1]], tolerance = 1e-9)
      # and both are the derivative of the plain model's objective (the lagged ss bolus included), by central differences
      .f <- function(p) {
        .s <- as.data.frame(rxSolve(
          .plain,
          p,
          .ev,
          atol = 1e-12,
          rtol = 1e-12,
          ssAtol = 1e-12,
          ssRtol = 1e-12,
          maxSS = 100000L
        ))
        sum(.cv[[1]] * as.matrix(.s[, c("depot", "central")]))
      }
      .fdg <- vapply(
        .cs,
        function(.n) {
          .d <- function(h) {
            .a <- .p
            .b <- .p
            .a[.n] <- .a[.n] + h
            .b[.n] <- .b[.n] - h
            (.f(.a) - .f(.b)) / (2 * h)
          }
          (4 * .d(5e-4) - .d(1e-3)) / 3
        },
        numeric(1)
      )
      expect_equal(as.numeric(.rd$grad[[1]][[1]]), unname(.fdg), tolerance = 1e-5)
    }
  })

  test_that(".rxAdjointGate() moves the on-request rows and their own definitions into the block", {
    .l <- c(
      "d/dt(a)=0",
      "rx_expr_0~exp(a)",
      "d/dt(rx__jac_0__)=rx_expr_0*k",
      "rx_expr_1~log(a)",
      "rx_expr_2~rx_expr_1*rx_expr_0",
      "d/dt(rx__h2_0__)=rx_expr_2",
      "d/dt(rx__h2_1__)=rx_expr_0+rx_expr_1"
    )
    .o <- .rxAdjointGate(.l, "if (rx__h2_0__>0.5) {", c("rx__h2_0__", "rx__h2_1__"))
    expect_equal(.o, c(.l[1:3], "if (rx__h2_0__>0.5) {", .l[4:7], "}"))
    # a line that does not parse: nothing is gated
    expect_equal(.rxAdjointGate(c(.l, "d/dt(z)=)("), "if (rx__h2_0__>0.5) {", "rx__h2_0__"), c(.l, "d/dt(z)=)("))
  })
})
