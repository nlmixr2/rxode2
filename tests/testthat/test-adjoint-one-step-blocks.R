# One-step discrete-adjoint methods (dop853s, ros4s, radauiia5s) on the final stack: the model text without derivative
# tables as lhs (rows of the Jacobian companion, adjoint = 2), the small-block reversal and the plain solvers' step
# control (.rxOneStepCtl), both off by default.
test_that("one-step adjoint: companion-only text, small blocks and step control", {
  skip_on_cran()
  skip_if_not(exists(".rxOneStepCtl"))
  .old <- options(rxode2.useLinCmt = FALSE)
  .ctl0 <- .rxOneStepCtl()
  on.exit({
    .rxOneStepCtl(.ctl0)
    options(.old)
  })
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
    .ctlOpt <- if (.m == "dop853s") 0L else 1L
    .rxOneStepCtl(.ctlOpt)
    .tol <- 1e-8
    .d <- .run(.m, FALSE, .tol)
    .s <- .run(.m, TRUE, .tol)
    # no derivative table is an output line of the companion-only text (its two: the model's and the mark of its tangents)
    expect_equal(.s$nlhs, 2L, label = paste(.m, "output lines"))
    expect_gt(.d$nlhs, 100L)
    expect_false(any(grepl("rx__adj(FX|FP|Jp|Jy)_", .s$x$text)), label = paste(.m, "text"))
    expect_equal(.s$r$ok, c(1L, 1L), label = paste(.m, "ok"))
    # the same reversal as the dense text (to round-off)
    expect_lt(.rel(.s$r$grad[[1]][[1]], .d$r$grad[[1]][[1]]), 1e-10, label = paste(.m, "vs dense text"))
    # and the forward sensitivities
    expect_lt(.rel(.s$r$grad[[1]][[1]], .ref), 1e-5, label = paste(.m, "vs forward"))
    # threads: identical
    .s4 <- .run(.m, TRUE, .tol, cores = 2L)
    expect_identical(.s4$r$grad, .s$r$grad)
  }
  # with the option off the stiff methods keep their fixed step and the dense sums: the result does not depend on a
  # previous option value
  .rxOneStepCtl(0L)
  .a <- .run("ros4s", TRUE, 1e-6)$r$grad
  .rxOneStepCtl(1L)
  .rxOneStepCtl(0L)
  expect_identical(.run("ros4s", TRUE, 1e-6)$r$grad, .a)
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
      "cannot solve a model without the adjoint expansion",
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

test_that(".rxOneStepCtl returns the previous mode, so save and restore keeps modes 2 and 3", {
  skip_if_not(exists(".rxOneStepCtl"))
  .ctl0 <- .rxOneStepCtl()
  on.exit(.rxOneStepCtl(.ctl0))
  for (.m in 0:3) {
    .rxOneStepCtl(.m)
    .old <- .rxOneStepCtl(0L)
    expect_identical(.old, .m)
    .rxOneStepCtl(.old)
    expect_identical(.rxOneStepCtl(), .m)
  }
})
