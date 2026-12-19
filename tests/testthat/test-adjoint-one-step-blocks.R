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
    # no derivative table is an output line of the companion-only text
    expect_equal(.s$nlhs, 1L, label = paste(.m, "output lines"))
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
        rxode2(.xn$text), .p, .ev, NULL, .xn$np, passes = list(.cov), method = .m, jac = .jn
      )),
      "cannot solve a model without the adjoint expansion",
      label = .m
    )
  }
  # the nonstiff primary alone runs it
  expect_equal(
    suppressWarnings(.rxAdjointSeeded(
      rxode2(.xn$text), .p, .ev, NULL, .xn$np, passes = list(.cov), method = "dop853s", jac = .jn
    ))$ok,
    c(1L, 1L)
  )
})

test_that("one-step adjoint: several cover sets share one pass per stage (option on, n = 2 and n = 3)", {
  skip_on_cran()
  skip_if_not(exists(".rxOneStepCtl"))
  .old <- options(rxode2.useLinCmt = FALSE)
  .ctl0 <- .rxOneStepCtl()
  on.exit({
    .rxOneStepCtl(.ctl0)
    options(.old)
  })
  .sn <- function(s, e) sprintf("rx_as_%s_%s", s, e)
  .zModel <- function(st, rhs, et, pars) {
    .ex <- lapply(rhs, function(r) parse(text = r)[[1]])
    .lines <- c(sprintf("param(%s)", paste(c(pars, et), collapse = ", ")), sprintf("d/dt(%s) = %s", st, rhs))
    for (.l in seq_along(et)) {
      for (.c in seq_along(st)) {
        .t <- deparse(D(.ex[[.c]], et[.l]), width.cutoff = 500L)
        for (.j in seq_along(st)) {
          .dj <- deparse(D(.ex[[.c]], st[.j]), width.cutoff = 500L)
          if (.dj != "0") .t <- c(.t, sprintf("(%s)*%s", .dj, .sn(st[.j], et[.l])))
        }
        .lines <- c(.lines, sprintf("d/dt(%s) = %s", .sn(st[.c], et[.l]), paste(.t, collapse = " + ")))
      }
    }
    paste(.lines, collapse = "\n")
  }
  .cells <- list(
    n2 = list(
      st = c("depot", "central"),
      rhs = c("-exp(tka+etaka)*depot", "exp(tka+etaka)*depot - exp(tcl+etacl-tv)*central"),
      et = c("etaka", "etacl"),
      pars = c("tka", "tcl", "tv"),
      p = c(tka = 0.2, tcl = 1, tv = 3, etaka = 0.1, etacl = -0.05)
    ),
    n3 = list(
      st = c("depot", "central", "eff"),
      rhs = c(
        "-exp(tka+etaka)*depot",
        "exp(tka+etaka)*depot - exp(tcl+etacl-tv)*central",
        "exp(tke)*(central/exp(tv) - eff)"
      ),
      et = c("etaka", "etacl"),
      pars = c("tka", "tcl", "tv", "tke"),
      p = c(tka = 0.1, tcl = 1, tv = 3, tke = -0.9, etaka = 0.1, etacl = -0.05)
    )
  )
  .obs <- c(0.5, 1, 2, 4, 8, 12, 24)
  .rel <- function(a, b) max(abs(a - b)) / max(abs(b))
  for (.cn in names(.cells)) {
    .c <- .cells[[.cn]]
    .txt <- .zModel(.c$st, .c$rhs, .c$et, .c$pars)
    .cs <- c(.c$et, .c$pars[1])
    .ev <- do.call(
      rbind,
      lapply(1:2, function(i) {
        .d <- as.data.frame(et(amt = 200 * (1 + 0.1 * i), cmt = "depot", ii = 12, addl = 1) |> et(.obs))
        .d$id <- i
        .d
      })
    )
    .nz <- length(.c$st) * (1 + length(.c$et))
    .nx <- length(.c$st)
    set.seed(11)
    # three cover sets: two on every state of z, one on the plain states only (the sensitivity blocks carry no costate)
    .sets <- lapply(1:3, function(k) {
      lapply(1:2, function(i) {
        .m <- matrix(rnorm(length(.obs) * .nz), length(.obs), .nz)
        if (k == 3) {
          .m[, -seq_len(.nx)] <- 0
        }
        .m
      })
    })
    .fz <- rxode2(.txt, calcSens = .cs)
    .zs <- rxModelVars(rxode2(.txt))$state
    .refSet <- function(k) {
      t(vapply(
        1:2,
        function(i) {
          .f <- as.data.frame(rxSolve(
            .fz,
            .c$p,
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
                function(j) sum(.sets[[k]][[i]][, j] * .f[[sprintf("rx__sens_%s_BY_%s__", .zs[j], p)]]),
                0
              ))
            },
            0
          )
        },
        numeric(length(.cs))
      ))
    }
    .ref <- lapply(1:3, .refSet)
    for (.m in c("dop853s", "ros4s", "radauiia5s")) {
      .rxOneStepCtl(1L)
      .stf <- .rxAdjointMethodStiff(.m)
      .x <- .rxAdjointExpand(.txt, .cs, stiff = .stf, slots = FALSE, jac = FALSE, stiffSp = .stf)
      .mod <- rxode2(.x$text)
      .jl <- list(
        model = .rxAdjointVjpModel(.mod, .x$jacComp$text),
        row = .x$jacComp$row,
        col = .x$jacComp$col,
        val = .x$jacComp$val,
        h2 = .x$jacComp$h2
      )
      .run <- function(sets, cores = 1L) {
        suppressWarnings(.rxAdjointSeeded(
          .mod,
          .c$p,
          .ev,
          NULL,
          .x$np,
          passes = list(sets),
          method = .m,
          atol = 1e-8,
          rtol = 1e-8,
          cores = cores,
          jac = .jl
        ))
      }
      .r <- .run(.sets)
      expect_equal(.r$ok, c(1L, 1L), label = paste(.cn, .m, "ok"))
      for (.k in 1:3) {
        expect_lt(.rel(.r$grad[[1]][[.k]], .ref[[.k]]), 1e-5, label = paste(.cn, .m, "set", .k, "vs forward"))
      }
      # a set alone gives the same gradient as inside the batch (round-off): the sets are independent
      for (.k in 1:3) {
        .one <- .run(list(.sets[[.k]]))
        expect_lt(.rel(.r$grad[[1]][[.k]], .one$grad[[1]][[1]]), 1e-12, label = paste(.cn, .m, "set", .k, "alone"))
      }
      expect_identical(.run(.sets, cores = 2L)$grad, .r$grad)
    }
  }
})

test_that("one-step adjoint: a modeled bioavailability on a fixed-rate infusion, companion-only text against the dense text (option on)", {
  skip_on_cran()
  skip_if_not(exists(".rxOneStepCtl"))
  .old <- options(rxode2.useLinCmt = FALSE)
  .ctl0 <- .rxOneStepCtl(1L)
  on.exit({
    .rxOneStepCtl(.ctl0)
    options(.old)
  })
  .sn <- function(s, e) sprintf("rx_as_%s_%s", s, e)
  .st <- c("depot", "central", "eff")
  .et <- c("etaka", "etacl")
  .rhs <- c(
    "-exp(tka+etaka)*depot",
    "exp(tka+etaka)*depot - exp(tcl+etacl-tv)*central",
    "exp(tke)*(central/exp(tv) - eff)"
  )
  .ex <- lapply(.rhs, function(r) parse(text = r)[[1]])
  .lines <- c(
    "param(tka, tcl, tv, tke, fd, etaka, etacl)",
    sprintf("d/dt(%s) = %s", .st, .rhs),
    "f(depot) <- fd"
  )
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
  .cs <- c(.et, "fd")
  .p <- c(tka = 0.1, tcl = 1, tv = 3, tke = -0.9, fd = 0.8, etaka = 0.1, etacl = -0.05)
  .obs <- c(0.5, 1, 2, 4, 8, 12, 24)
  .ev <- do.call(
    rbind,
    lapply(1:2, function(i) {
      .d <- as.data.frame(et(amt = 200 * (1 + 0.1 * i), rate = 40, cmt = "depot", ii = 12, addl = 1) |> et(.obs))
      .d$id <- i
      .d
    })
  )
  .nz <- length(.st) * (1 + length(.et))
  set.seed(5)
  .sets <- lapply(1:3, function(k) {
    lapply(1:2, function(i) {
      .m <- matrix(rnorm(length(.obs) * .nz), length(.obs), .nz)
      if (k == 3) {
        .m[, -seq_along(.st)] <- 0
      }
      .m
    })
  })
  for (.m in c("dop853s", "ros4s", "radauiia5s")) {
    .stf <- .rxAdjointMethodStiff(.m)
    .xd <- .rxAdjointExpand(.txt, .cs, stiff = .stf, slots = FALSE)
    .xs <- .rxAdjointExpand(.txt, .cs, stiff = .stf, slots = FALSE, jac = FALSE, stiffSp = .stf)
    .ms <- rxode2(.xs$text)
    .jl <- list(
      model = .rxAdjointVjpModel(.ms, .xs$jacComp$text),
      row = .xs$jacComp$row,
      col = .xs$jacComp$col,
      val = .xs$jacComp$val,
      h2 = .xs$jacComp$h2
    )
    .rd <- suppressWarnings(.rxAdjointSeeded(
      rxode2(.xd$text),
      .p,
      .ev,
      NULL,
      .xd$np,
      passes = list(.sets),
      method = .m,
      atol = 1e-8,
      rtol = 1e-8
    ))
    .rs <- suppressWarnings(.rxAdjointSeeded(
      .ms,
      .p,
      .ev,
      NULL,
      .xs$np,
      passes = list(.sets),
      method = .m,
      atol = 1e-8,
      rtol = 1e-8,
      jac = .jl
    ))
    expect_equal(.rs$ok, c(1L, 1L), label = paste(.m, "ok"))
    for (.k in 1:3) {
      expect_lt(
        max(abs(.rs$grad[[1]][[.k]] - .rd$grad[[1]][[.k]])) / max(abs(.rd$grad[[1]][[.k]])),
        1e-10,
        label = paste(.m, "set", .k, "companion-only vs dense text")
      )
    }
  }
})

test_that("the adjoint method map names the solver each plain method reverses", {
  .m <- .rxAdjointMethodMap()
  expect_equal(.m$adjoint[.m$method == "dop853"], "dop853s")
  expect_equal(.m$adjoint[.m$method == "ros4"], "ros4s")
  expect_equal(.m$adjoint[.m$method == "radauiia5"], "radauiia5s")
  expect_equal(.m$adjoint[.m$method == "liblsoda"], "liblsodaadj")
  expect_true(all(.m$exact))
  expect_equal(.m$steps[.m$method == "dop853"], "plain")
  expect_true(.m$stiff[.m$method == "ros4"])
  expect_false(.m$stiff[.m$method == "dop853"])
  expect_true(.m$companion[.m$method %in% c("dop853", "ros4", "radauiia5", "liblsoda")] |> all())
})

# A request for pair quadratures through a one-step engine used to return NaN pair rows with ok = 1: the R entry
# stops for an explicit one-step method and the C entry declines (ok = 0) when the method is reached by a plain name.
test_that("one-step adjoint methods decline pair quadratures", {
  skip_on_cran()
  withr::local_options(rxode2.useLinCmt = FALSE)
  .txt <- paste(
    c(
      "param(tka, tcl, tv, etacl, etav)",
      "d/dt(depot) = -exp(tka)*depot",
      "d/dt(center) = exp(tka)*depot - exp(tcl+etacl-tv-etav)*center",
      "d/dt(s_depot_1) = -exp(tka)*s_depot_1",
      "d/dt(s_depot_2) = -exp(tka)*s_depot_2",
      "d/dt(s_center_1) = exp(tka)*s_depot_1 - exp(tcl+etacl-tv-etav)*(center + s_center_1)",
      "d/dt(s_center_2) = exp(tka)*s_depot_2 + exp(tcl+etacl-tv-etav)*(center - s_center_2)"
    ),
    collapse = "\n"
  )
  .eta <- c("etacl", "etav")
  .prm <- c(tka = 0.3, tcl = 1, tv = 3, etacl = 0.1, etav = -0.05)
  .ev <- et(amt = 320, cmt = "depot") |> et(c(0.5, 1, 2, 4, 8, 12, 24))
  .x0 <- c("depot", "center")
  .x <- .rxAdjointExpand(.txt, c(.eta, "tka"), slots = FALSE, vjp = TRUE, jac = FALSE, hvp = .eta)
  .m <- rxode2(.x$text)
  .tan <- matrix(-1L, 2L, .x$ns)
  for (.l in 1:2) {
    for (.c in 1:2) {
      .tan[.l, .c] <- match(sprintf("s_%s_%d", .x0[.c], .l), .x$st) - 1L
    }
  }
  .v <- .rxAdjointVjpModel(.m, .x$vjpText)
  set.seed(3)
  .cov <- cbind(matrix(rnorm(2 * 7), 7, 2), matrix(0, 7, 4))
  .run <- function(method) {
    .rxAdjointSeeded(
      .m,
      .prm,
      .ev,
      .cov,
      .x$np,
      vjp = .v,
      pairs = list(tan = .tan, par = 0:1, hess = FALSE),
      method = method,
      atol = 1e-10,
      rtol = 1e-10
    )
  }
  for (.meth in c("dop853s", "ros4s", "radauiia5s")) {
    expect_error(.run(.meth), .meth, fixed = TRUE)
  }
  # reached by its plain name (the discrete engine is substituted): the C entry declines
  .r <- suppressWarnings(.run("dop853"))
  expect_identical(.r$ok, 0L)
  expect_true(all(is.na(.r$pair)))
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
