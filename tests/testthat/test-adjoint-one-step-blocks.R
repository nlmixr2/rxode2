# One-step discrete-adjoint methods (dop853s, ros4s, radauiia5s) on the final stack: the model text without derivative
# tables as lhs (rows of the Jacobian companion, adjoint = 2) and the small-block reversal.
test_that("one-step adjoint: companion-only text, small blocks", {
  skip_on_cran()
  .old <- options(rxode2.useLinCmt = FALSE)
  on.exit(options(.old))
  .sn <- function(s, e) sprintf("rx_as_%s_%s", s, e)
  # z = (x, dx/deta): 3 states, 2 etas
  .st <- c("depot", "central", "eff")
  .rhs <- c(
    "-exp(tka+etaka)*depot",
    "exp(tka+etaka)*depot - exp(tcl+etacl-tv)*central",
    "exp(tke)*(central/exp(tv) - eff)"
  )
  .et <- c("etaka", "etacl")
  .ex <- lapply(.rhs, function(r) parse(text = r)[[1]])
  .lines <- c("param(tka, tcl, tv, tke, etaka, etacl)", sprintf("d/dt(%s) = %s", .st, .rhs))
  for (.l in seq_along(.et)) {
    for (.c in seq_along(.st)) {
      .t <- deparse(D(.ex[[.c]], .et[.l]), width.cutoff = 500L)
      for (.j in seq_along(.st)) {
        .dj <- deparse(D(.ex[[.c]], .st[.j]), width.cutoff = 500L)
        if (.dj != "0") .t <- c(.t, sprintf("(%s)*%s", .dj, .sn(.st[.j], .et[.l])))
      }
      .lines <- c(.lines, sprintf("d/dt(%s) = %s", .sn(.st[.c], .et[.l]), paste(.t, collapse = " + ")))
    }
  }
  .txt <- paste(.lines, collapse = "\n")
  .cs <- c(.et, "tka")
  .p <- c(tka = 0.1, tcl = 1, tv = 3, tke = -0.9, etaka = 0.1, etacl = -0.05)
  .obs <- c(0.5, 1, 2, 4, 8, 12, 24)
  .ev <- do.call(
    rbind,
    lapply(1:2, function(i) {
      .d <- as.data.frame(et(amt = 200 * (1 + 0.1 * i), cmt = "depot", ii = 12, addl = 1) |> et(.obs))
      .d$id <- i
      .d
    })
  )
  .nz <- length(.st) * (1 + length(.et))
  set.seed(5)
  .cov <- list(lapply(1:2, function(i) matrix(rnorm(length(.obs) * .nz), length(.obs), .nz)))
  .run <- function(m, sp, tol, cores = 1L) {
    .stf <- .rxAdjointMethodStiff(m)
    .x <- if (sp) {
      .rxAdjointExpand(.txt, .cs, stiff = .stf, slots = FALSE, jac = FALSE, stiffSp = .stf)
    } else {
      .rxAdjointExpand(.txt, .cs, stiff = .stf, slots = FALSE)
    }
    .mod <- rxode2(.x$text)
    .jl <- if (sp) {
      list(
        model = .rxAdjointVjpModel(.mod, .x$jacComp$text),
        row = .x$jacComp$row,
        col = .x$jacComp$col,
        val = .x$jacComp$val,
        h2 = .x$jacComp$h2
      )
    }
    list(
      x = .x,
      nlhs = length(rxModelVars(.mod)$lhs),
      r = suppressWarnings(.rxAdjointSeeded(
        .mod,
        .p,
        .ev,
        NULL,
        .x$np,
        passes = list(.cov),
        method = m,
        atol = tol,
        rtol = tol,
        cores = cores,
        jac = .jl
      ))
    )
  }
  .rel <- function(a, b) max(abs(a - b)) / max(abs(b))
  # tight forward-sensitivity reference
  .fz <- rxode2(.txt, calcSens = .cs)
  .zs <- rxModelVars(rxode2(.txt))$state
  .ref <- t(vapply(
    1:2,
    function(i) {
      .f <- as.data.frame(rxSolve(
        .fz,
        .p,
        .ev[.ev$id == i, ],
        method = "dop853",
        atol = 1e-13,
        rtol = 1e-13,
        atolSens = 1e-13,
        rtolSens = 1e-13
      ))
      .f <- .f[match(.obs, .f$time), ]
      vapply(
        .cs,
        function(p) {
          sum(vapply(
            seq_along(.zs),
            function(k) sum(.cov[[1]][[i]][, k] * .f[[sprintf("rx__sens_%s_BY_%s__", .zs[k], p)]]),
            0
          ))
        },
        0
      )
    },
    numeric(length(.cs))
  ))
  for (.m in c("dop853s", "ros4s", "radauiia5s")) {
    .tol <- 1e-8
    .d <- .run(.m, FALSE, .tol)
    .s <- .run(.m, TRUE, .tol)
    # no derivative table is an output line of the companion-only text (its two: the model's and the mark of its tangents)
    expect_equal(.s$nlhs, 2L, label = paste(.m, "output lines"))
    expect_gt(.d$nlhs, 100L)
    expect_false(any(grepl("rx__adj(FX|FP|Jp|Jy)_", .s$x$text)), label = paste(.m, "text"))
    expect_equal(.s$r$ok, c(1L, 1L), label = paste(.m, "ok"))
    # the same reversal as the dense text: to round-off with the same steps.  dop853s tests the sensitivity of the plain
    # states only where the text gives it the blocks, so its steps differ: compared where neither solve has an error left
    .same <- if (.m == "dop853s") lapply(c(TRUE, FALSE), function(b) .run(.m, b, 1e-12)) else list(.s, .d)
    expect_lt(.rel(.same[[1]]$r$grad[[1]][[1]], .same[[2]]$r$grad[[1]][[1]]), 1e-10, label = paste(.m, "vs dense text"))
    if (.m == "dop853s") {
      for (.k in 1:2) {
        # (the reference is solved at 1e-13)
        expect_lt(.rel(.same[[.k]]$r$grad[[1]][[1]], .ref), 1e-10, label = paste(.m, "vs forward at 1e-12", .k))
      }
    }
    # and the forward sensitivities
    expect_lt(.rel(.s$r$grad[[1]][[1]], .ref), 1e-5, label = paste(.m, "vs forward"))
    # threads: identical
    .s4 <- .run(.m, TRUE, .tol, cores = 2L)
    expect_identical(.s4$r$grad, .s$r$grad)
  }
  # a companion-only text built for a non-stiff method has no dJ/dtheta, dJ/dy rows (mask bit 4): a stiff method, as
  # primary or as the secondary of a composite, refuses it for that reason; the Jacobian companion is registered, so
  # the refusal is not the missing-companion one
  .xn <- .rxAdjointExpand(.txt, .cs, slots = FALSE, jac = FALSE)
  .jn <- list(
    model = .rxAdjointVjpModel(rxode2(.xn$text), .xn$jacComp$text),
    row = .xn$jacComp$row,
    col = .xn$jacComp$col,
    val = .xn$jacComp$val,
    h2 = .xn$jacComp$h2
  )
  for (.m in c("ros4s", "dop853s+ros4s")) {
    expect_error(
      suppressWarnings(.rxAdjointSeeded(
        rxode2(.xn$text),
        .p,
        .ev,
        NULL,
        .xn$np,
        passes = list(.cov),
        method = .m,
        jac = .jn
      )),
      "needs the second-derivative rows of the Jacobian companion",
      label = .m
    )
  }
  # the nonstiff primary alone runs it
  expect_equal(
    suppressWarnings(.rxAdjointSeeded(
      rxode2(.xn$text),
      .p,
      .ev,
      NULL,
      .xn$np,
      passes = list(.cov),
      method = "dop853s",
      jac = .jn
    ))$ok,
    c(1L, 1L)
  )
})

test_that("the Jacobian lines of an adjoint expansion are the whole Jacobian", {
  skip_on_cran()
  # its sensitivity states have d/dt() = 0: not the plain states' part of a forward-sensitivity model's
  .x <- .rxAdjointExpand("d/dt(a) <- -exp(lk)*a\nd/dt(b) <- exp(lk)*a - b*b", calcSens = "lk", stiff = TRUE)
  expect_equal(rxModelVars(.x$text)$trans[["jac"]], "fulluser")
})

test_that("dop853s: a plain state that reads a state named as a tangent keeps the whole sensitivity", {
  skip_on_cran()
  # at rest every step passes the states' error test: only the sensitivity chooses them
  .txt <- "param(kin, s0)
    d/dt(a) = kin - 0.1*a + (rx_as_a_e - s0)
    d/dt(b) = 0.1*a - 0.1*b
    d/dt(rx_as_a_e) = 3*(s0 - rx_as_a_e)
    d/dt(rx_as_b_e) = 0.1*rx_as_a_e - 0.1*rx_as_b_e
    a(0) = 10
    b(0) = 10
    rx_as_a_e(0) = 2
    rx_as_b_e(0) = 2"
  .obs <- c(5, 10)
  .ev <- as.data.frame(et(.obs))
  .ev$id <- 1L
  .cov <- matrix(0, 2, 4)
  .cov[, 1] <- 1
  .x <- .rxAdjointExpand(.txt, c("kin", "s0"), slots = FALSE, jac = FALSE)
  .mod <- rxode2(.x$text)
  .jl <- list(
    model = .rxAdjointVjpModel(.mod, .x$jacComp$text),
    row = .x$jacComp$row,
    col = .x$jacComp$col,
    val = .x$jacComp$val,
    h2 = .x$jacComp$h2
  )
  .r <- .rxAdjointSeeded(
    .mod,
    c(kin = 1, s0 = 2),
    .ev,
    NULL,
    .x$np,
    passes = list(list(list(.cov))),
    method = "dop853s",
    atol = 1e-8,
    rtol = 1e-8,
    jac = .jl
  )
  expect_equal(.r$ok, 1L)
  .exact <- c(sum((1 - exp(-0.1 * .obs)) / 0.1), -sum(exp(-0.1 * .obs) - exp(-3 * .obs)) / 2.9)
  expect_lt(max(abs(.r$grad[[1]][[1]][1, ] - .exact)), 1e-8)
})

test_that("one-step adjoints: blocks that differ within a step are not reversed as blocks", {
  skip_on_cran()
  # the blocks are equal at t = 0 and differ at the later stages of the only step (rk4s: 0.01)
  .txt <- "param(k, q)
    d/dt(a) = -k*a
    d/dt(b) = k*a - q*b
    d/dt(rx_as_a_e) = -k*(1 + 100*t)*rx_as_a_e + q*a
    d/dt(rx_as_b_e) = k*rx_as_a_e - q*rx_as_b_e
    a(0) = 10
    rx_as_a_e(0) = 3"
  .ev <- as.data.frame(et(0.01))
  .ev$id <- 1L
  .cov <- matrix(c(0.3, -0.2, 1, 0.7), 1)
  for (.m in c("rk4s", "dop853s", "ros4s")) {
    .stf <- .rxAdjointMethodStiff(.m)
    .grad <- function(sp) {
      .x <- .rxAdjointExpand(.txt, c("k", "q"), stiff = .stf, slots = FALSE, jac = !sp, stiffSp = sp && .stf)
      .mod <- rxode2(.x$text)
      .jl <- if (sp) {
        list(
          model = .rxAdjointVjpModel(.mod, .x$jacComp$text),
          row = .x$jacComp$row,
          col = .x$jacComp$col,
          val = .x$jacComp$val,
          h2 = .x$jacComp$h2
        )
      }
      .r <- .rxAdjointSeeded(
        .mod,
        c(k = 1, q = 0.4),
        .ev,
        NULL,
        .x$np,
        passes = list(list(list(.cov))),
        method = .m,
        atol = 1e-10,
        rtol = 1e-10,
        jac = .jl
      )
      expect_equal(.r$ok, 1L, label = .m)
      .r$grad[[1]][[1]][1, ]
    }
    .d <- .grad(FALSE)
    expect_lt(max(abs(.grad(TRUE) - .d)) / max(abs(.d)), 1e-9, label = .m)
  }
})
